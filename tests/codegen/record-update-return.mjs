import assert from 'node:assert/strict';
import { codegenModuleWithOptions } from '../../output/Purust.CodeGen/index.js';
import { empty, insert } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton } from '../../output/Data.Set/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { ADT, Func, Int, LitInt, Prop, Record, Row } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { Abs, Accessor, App, GetProp, Lit, Local, Typed, Update } from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

// The companion unboxes the incoming state and returns a tuple. A different
// record produced by a callback must remain a Value until its update finishes.
const name = 'UpdateReturn';
const tag = new ADT('Tag', [name, 'Tag'], []);
const state = new Record(new Row([new Tuple('tag', tag), new Tuple('x', Int.value)], Nothing.value));
const callback = new Func([Int.value], state);
const signature = new Func([callback, state], state);
const args = [new Tuple(new Just('f'), 0), new Tuple(new Just('p'), 1)];
const f = new Typed(callback, new Local(new Just('f'), 0));
const p = new Typed(state, new Local(new Just('p'), 1));
const x = new Typed(Int.value, new Accessor(p, new GetProp('x')));
const base = new Typed(state, new App(f, [x]));
const update = (key, value) => new Typed(state, new Update(base, [new Prop(key, value)]));
const bindings = [
  new Tuple('scalar', new Typed(signature, new Abs(args, update('x', new Lit(new LitInt(1)))))),
  new Tuple('nested', new Typed(signature, new Abs(args, update('tag', new Typed(tag, new Accessor(p, new GetProp('tag'))))))),
];
const core = { name, classDecls: [], dataDecls: [{ name: 'Tag', vars: [], constructors: [
  { name: 'A', fields: [] }, { name: 'B', fields: [Int.value] },
] }] };
const arities = bindings.reduce((acc, binding) => insert(ordString)(name + '_' + binding.value0)(signature)(acc), empty);
const generated = codegenModuleWithOptions({
  threaded: false, moduleValues: emptySet, moduleExports: emptySet, fieldRenames: empty,
  knownRecordShapes: singleton('tag,x'), jsonSchemas: true, jsonLayouts: true,
  jsonArrays: true, uncurriedFns: emptySet, externalStrBorrowFns: empty,
})(emptySet)(arities)(empty)(core)({ name, bindings: [{ recursive: false, bindings }] });
for (const binding of bindings) {
  const part = generated.split('pub fn ' + name + '_' + binding.value0 + '__urec(')[1];
  assert.ok(part, binding.value0 + ' has an unboxed state companion');
  const body = part.split('pub fn ')[0];
  assert.match(body, /let mut _base = /);
  assert.match(body, /let _record_update_0 = /);
  assert.equal(body.match(/let __ub_r = /g)?.length, 1, 'only the completed update is converted to the return tuple');
}
