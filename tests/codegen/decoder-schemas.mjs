import assert from 'node:assert/strict';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import * as Aff from '../../output/Effect.Aff/index.js';
import { Left } from '../../output/Data.Either/index.js';
import { fromFoldable } from '../../output/Data.List/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { buildModules } from '../../output/PureScript.Backend.Optimizer.Builder/index.js';
import { decoderSchemaDirectives, specializeDecoderSchemas } from '../../output/Purust.Opt.DecoderSchemas/index.js';
import { sanitizeIdent } from '../../output/Purust.CodeGen/index.js';
import { empty, insert, lookup } from '../../output/Data.Map/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import * as T from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import * as S from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import * as Sem from '../../output/PureScript.Backend.Optimizer.Semantics/index.js';

const owner = 'AnotherDecoder';
const global = (module, name) => new S.Var(new T.Qualified(new Just(module), name));
const standard = name => global('Data.Argonaut.Decode.Class', name);
const call = (fn, ...args) => new S.App(fn, args);
const marker = 'Data_Argonaut_Decode_Internal_Record_schemaDecoderABI3';
const arities = insert(ordString)(marker)(T.Int.value)(empty);
const dictionaryRef = name => new Sem.EvalExtern(new T.Qualified(new Just('Data.Argonaut.Decode.Class'), name));
function inlineDirective(directives, name, accessor = Sem.InlineRef.value) {
  const entry = Sem.lookupDirective(dictionaryRef(name))(directives);
  return entry instanceof Just ? lookup(Sem.ordInlineAccessor)(accessor)(entry.value0) : Nothing.value;
}
const preserved = decoderSchemaDirectives(true)(arities)(empty);
for (const name of ['decodeFieldId', 'decodeFieldMaybe', 'decodeJsonMaybe', 'decodeArray',
  'decodeForeignObject', 'nativeFieldMaybe', 'nativeFieldArray', 'nativeFieldRecord']) {
  assert.ok(inlineDirective(preserved, name).value0 instanceof Sem.InlineNever, name);
}
assert.equal(inlineDirective(preserved, 'decodeJson'), Nothing.value, 'ordinary method projection remains optimizable');
assert.equal(decoderSchemaDirectives(false)(arities)(empty), empty, 'disabled schemas preserve the ordinary policy');
assert.equal(decoderSchemaDirectives(true)(empty)(empty), empty, 'old ports preserve the ordinary policy');
for (const explicit of [Sem.InlineAlways.value, Sem.InlineDefault.value, new Sem.InlineArity(1)]) {
  const configured = Sem.insertDirective(dictionaryRef('decodeArray'))(Sem.InlineRef.value)(explicit)(empty);
  assert.equal(inlineDirective(decoderSchemaDirectives(true)(arities)(configured), 'decodeArray').value0, explicit,
    'explicit reference directives take precedence over backend defaults');
}
const methodAccessor = new Sem.InlineProp('decodeJson');
const methodDirective = Sem.insertDirective(dictionaryRef('decodeArray'))(methodAccessor)(Sem.InlineAlways.value)(empty);
assert.equal(inlineDirective(decoderSchemaDirectives(true)(arities)(methodDirective), 'decodeArray', methodAccessor).value0,
  Sem.InlineAlways.value, 'method directives are retained when adding a reference default');
const label = name => new S.Lit(new T.LitRecord([new T.Prop('reflectSymbol',
  new S.Abs([new Tuple(Nothing.value, 0)], new S.Lit(new T.LitString(name))))]));
const row = (native = 'nativeFieldInt') => call(standard('gDecodeJsonCons'),
  call(standard('decodeFieldId'), standard('decodeJsonInt')), standard(native),
  standard('gDecodeJsonNil'), label('quantity'), S.PrimUndefined.value, S.PrimUndefined.value);
const dictionary = native => call(standard('decodeRecord'), row(native), S.PrimUndefined.value);
function compile(expr, signatures = arities, extra = []) {
  const mod = { name: owner, bindings: [{ recursive: false, bindings: [...extra, new Tuple('read', expr)] }] };
  const before = JSON.stringify(mod);
  const result = specializeDecoderSchemas(true)(true)(_ => 'unused')(sanitizeIdent)(signatures)({ name: owner, dataDecls: [] })(mod);
  assert.equal(JSON.stringify(mod), before, 'recognition must not mutate source IR');
  return result;
}
const expression = call(standard('decodeJson'), dictionary());
assert.match(compile(expression).code, /SchemaInput/);
assert.match(compile(expression).code, /"quantity"/);
assert.equal(compile(expression, empty).code, '', 'old ports cannot receive new workers');
assert.equal(compile(expression, insert(ordString)('Data_Argonaut_Decode_Internal_Record_schemaDecoderABI2')(T.Int.value)(empty)).code,
  '', 'ABI2 ports lack borrowed discriminator predicates');
assert.equal(compile(call(standard('decodeJson'), dictionary('nativeFieldNumber'))).code, '',
  'NativeField is a real second dictionary, not disposable type metadata');
const requiredMaybe = call(standard('gDecodeJsonCons'),
  call(standard('decodeFieldId'), call(standard('decodeJsonMaybe'), standard('decodeJsonInt'))),
  call(standard('nativeFieldMaybe'), standard('nativeFieldInt')),
  standard('gDecodeJsonNil'), label('requiredMaybe'), S.PrimUndefined.value, S.PrimUndefined.value);
assert.equal(compile(call(standard('decodeJson'), call(standard('decodeRecord'), requiredMaybe, S.PrimUndefined.value))).code, '',
  'the result type Maybe does not prove that a missing field is accepted');
const shadow = new S.Lit(new T.LitRecord([new T.Prop('decodeJson',
  new S.Abs([new Tuple(Nothing.value, 0)], new S.Local(Nothing.value, 17)))]));
assert.equal(compile(call(standard('decodeJson'), call(standard('decodeArray'), shadow))).code, '',
  'a custom decoder with a captured local has no closed schema proof');
const reserved = insert(ordString)(`${owner}___purust_json_0_worker`)(T.Int.value)(arities);
assert.match(compile(expression, reserved).code, /AnotherDecoder___purust_json_1_worker/,
  'generated helper families must avoid foreign names too');
const renamed = compile(call(standard('decodeJson'), global(owner, 'alias')), arities,
  [new Tuple('alias', dictionary())]);
assert.match(renamed.code, /SchemaInput/, 'local nonrecursive aliases retain dictionary provenance');

// Exercise the real optimizer: a module-local user directive must still win
// after the backend has supplied its dictionary-preservation defaults.
const ann = { span: T.emptySpan, type: new Just(T.Int.value), meta: Nothing.value, sourceUsage: Nothing.value };
const moduleOf = (name, ident, expression, comments = []) => ({ name, path: `${name}.purs`, span: T.emptySpan,
  imports: [], exports: [ident], reExports: [], dataDecls: [], classDecls: [], foreign: empty, comments,
  decls: [new T.NonRec(new T.Binding(ann, ident, expression))] });
const cwd = process.cwd(), scratch = mkdtempSync(join(tmpdir(), 'purust-schema-directives-'));
process.chdir(scratch);
try {
  for (const explicit of [false, true]) {
    const modules = fromFoldable(foldableArray)([
      moduleOf('Data.Argonaut.Decode.Class', 'decodeArray', new T.ExprLit(ann, new T.LitInt(7))),
      moduleOf('Consumer', 'read', new T.ExprVar(ann,
        new T.Qualified(new Just('Data.Argonaut.Decode.Class'), 'decodeArray')),
      explicit ? [new T.LineComment('@inline Data.Argonaut.Decode.Class.decodeArray always')] : []),
    ]);
    let result;
    const action = buildModules(Aff.monadEffectAff)({
      directives: preserved, rewriteLimit: 10000, analyzeCustom: _ => _ => Nothing.value,
      foreignSemantics: empty, traceIdents: emptySet,
      onPrepareModule: _ => mod => Aff.applicativeAff.pure(mod),
      onSkipModule: _ => _ => Aff.applicativeAff.pure(Nothing.value),
      onCodegenModule: _ => core => backend => _ => Aff.monadEffectAff.liftEffect(() => {
        if (core.name === 'Consumer') result = backend.bindings[0].bindings[0].value1;
      }),
    })(modules);
    await new Promise((resolve, reject) => Aff.runAff(value => () =>
      value instanceof Left ? reject(value.value0) : resolve(value.value0))(action)());
    while (result instanceof S.Typed || result instanceof S.TypeApp)
      result = result instanceof S.Typed ? result.value1 : result.value0;
    assert.ok(explicit ? result instanceof S.Lit : result instanceof S.Var,
      'module-local inline directives override backend dictionary defaults');
  }
} finally {
  process.chdir(cwd);
  rmSync(scratch, { recursive: true });
}
