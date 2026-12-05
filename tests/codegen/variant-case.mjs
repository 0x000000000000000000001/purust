import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { codegenExprType, codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { ADT, Boolean as BooleanType, Char, Func, Int, Number as NumberType, Qualified, String as StringType, Unit }
  from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { Abs, Local, Typed, Var } from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const adt = (module, name) => new ADT(name, [...module.split('.'), name], []);
for (const current of ['Data_Variant_Internal', 'Consumer']) {
  const type = (module, name) => codegenExprType(current)(false)(adt(module, name));
  assert.equal(type('Data.Variant.Internal', 'VariantCase'), 'crate::UnknownType');
  assert.equal(type('Data.Variant.Internal', 'VariantFCase'), 'crate::UnknownType');
  // Only the heterogeneous case payload is a Value, not every foreign type
  // or class in Variant, nor a namesake from an unrelated module.
  for (const [module, name] of [
    ['Other', 'VariantFCase'], ['Data.Variant.Internal', 'VariantTags'],
    ['Data.Variant', 'VariantShows'], ['Other', 'VariantCase'], ['Data.Variant.Internal.Other', 'VariantCase'],
    ['Data.Variant.Internal', 'VariantCaseAliasProbe'],
  ]) {
    const prefix = module.replaceAll('.', '_') === current ? 'crate' : `Purs_${module.replaceAll('.', '_')}`;
    assert.equal(type(module, name), `std::rc::Rc<${prefix}::${name}>`);
  }
}

// An incompatible nominal argument still needs a well-typed adapter. It must
// keep the runtime tag and fail on use, without reinterpreting Rc/Arc payloads.
const name = 'VariantCoercions';
const handle = adt(name, 'Handle');
const carrier = adt('Data.Variant.Internal', 'VariantCase');
const scalars = [Int.value, NumberType.value, BooleanType.value, Char.value, StringType.value, Unit.value];
const bindings = scalars.flatMap((type, index) => {
  const native = new Func([type], type);
  const global = new Var(new Qualified(new Just(name), `native${index}`));
  return [
    new Tuple(`native${index}`, new Typed(native,
      new Abs([new Tuple(new Just('value'), 0)], new Local(new Just('value'), 0)))),
    new Tuple(`adapter${index}`, new Typed(new Func([handle], type), global)),
    new Tuple(`carrier${index}`, new Typed(new Func([carrier], type), global)),
  ];
});
const generated = codegenModule(emptyMap)(emptyMap)({ name, classDecls: [], dataDecls: [] })
  ({ name, bindings: [{ recursive: false, bindings }] });
const nativeValues = ['42', '1.5', 'true', "'x'", 'String::from("ok")', '()'];
const boxedValues = ['Value::Int(42)', 'Value::Number(1.5)', 'Value::Bool(true)',
  "Value::Char('x')", 'Value::String(String::from("ok"))', 'Value::Unit'];
const checks = scalars.map((_, index) => `
    assert_eq!(VariantCoercions_carrier${index}(${boxedValues[index]}), ${nativeValues[index]});
    let adapter = VariantCoercions_adapter${index};
    assert!(std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| adapter(handle.clone()))).is_err());
    assert_eq!(std::rc::Rc::strong_count(&handle), 1);`).join('\n');
const main = `
pub type Handle = Value;
fn main() {
    let handle = std::rc::Rc::new(Value::Int(42));
    let hook = std::panic::take_hook();
    std::panic::set_hook(Box::new(|_| {}));
    ${checks}
    std::panic::set_hook(hook);
}`;
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const directory = mkdtempSync(join(tmpdir(), 'purust-variant-coercions-'));
try {
  for (const threaded of [false, true]) {
    const prelude = codegenPrelude(emptySet);
    const path = join(directory, 'main.rs');
    const binary = join(directory, threaded ? 'threaded' : 'local');
    writeFileSync(path, `${threaded ? threadedPrelude(prelude) : prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${threaded ? threadedRust(generated + main) : generated + main}`);
    const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    const build = spawnSync('rustc', ['--edition=2021', '-Awarnings', ...flags, path, '-o', binary], { encoding: 'utf8' });
    assert.equal(build.status, 0, build.stderr);
    const run = spawnSync(binary, [], { encoding: 'utf8', timeout: 10000 });
    assert.equal(run.status, 0, run.stderr);
  }
} finally { rmSync(directory, { recursive: true, force: true }); }
console.log('Variant coercions: native carriers adapt all scalars; nominal aliases retain checked tags in Rc and Arc.');
