// Run after npm run build. Saturated calls to polymorphic top-level functions
// (whose Rust return type is Value) must unbox their result when the call site
// instantiates the callee with a concrete ADT or scalar return type.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, insert as insertMap } from '../../output/Data.Map/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Func, Int, LitInt, Qualified,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, Let, Lit, Local,
  Op1, OpIsTag, Pair, PrimOp, TypeApp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const mod = 'PolyReturn';
const eitherType = new ADT('Either', [mod, 'Either'], []);
const q = name => new Qualified(new Just(mod), name);
const param = (name, level) => new Tuple(new Just(name), level);
const local = (name, level) => new Local(new Just(name), level);

// polyWrap :: forall a. a -> a  (compiled as fn(Value) -> Value)
const polyWrapTy = new Func([Any.value], Any.value);
const leftTy = new Func([Int.value], eitherType);
const rightTy = new Func([Int.value], eitherType);

let arities = emptyMap;
arities = insertMap(ordString)(`${mod}_polyWrap`)(polyWrapTy)(arities);
arities = insertMap(ordString)(`${mod}_Left`)(leftTy)(arities);
arities = insertMap(ordString)(`${mod}_Right`)(rightTy)(arities);

const dataDecls = [{
  name: 'Either',
  typeParams: ['a', 'b'],
  constructors: [
    { name: 'Left', fields: [Int.value] },
    { name: 'Right', fields: [Int.value] },
  ],
}];

const bindings = [
  new Tuple('polyWrap', new Typed(polyWrapTy, new Abs([param('x', 0)], local('x', 0)))),
  // Call polyWrap saturated with a Typed wrapper instantiating its return as Either,
  // bind it in a Let, then test its tag and extract its field.
  new Tuple('unwrapEither', new Typed(new Func([eitherType], Int.value),
    new Abs([param('e', 0)],
      new Let(new Just('res'), 1,
        new Typed(eitherType,
          new App(
            new Typed(new Func([eitherType], eitherType),
              new TypeApp(new Var(q('polyWrap')), eitherType)),
            [local('e', 0)],
          )),
        new Branch([
          new Pair(
            new PrimOp(new Op1(new OpIsTag(q('Right')), local('res', 1))),
            new Accessor(local('res', 1), new GetCtorField(q('Right'), 'Either', 'Either', 'Right', 'value0', 0)),
          ),
          new Pair(
            new PrimOp(new Op1(new OpIsTag(q('Left')), local('res', 1))),
            new Lit(new LitInt(-1)),
          ),
        ], new Fail('unreachable')))))),
  // Call polyWrap saturated with a Typed wrapper instantiating its return as Int.
  new Tuple('unwrapInt', new Typed(new Func([Int.value], Int.value),
    new Abs([param('n', 0)],
      new Typed(Int.value,
        new App(
          new Typed(new Func([Int.value], Int.value),
            new TypeApp(new Var(q('polyWrap')), Int.value)),
          [local('n', 0)],
        ))))),
  // Call polyWrap over-saturated (m = 2 > n = 1) when its return type is instantiated to a function.
  new Tuple('oversaturatedFn', new Typed(new Func([new Func([Int.value], Int.value), Int.value], Int.value),
    new Abs([param('f', 0), param('n', 1)],
      new Typed(Int.value,
        new App(
          new Typed(new Func([new Func([Int.value], Int.value), Int.value], Int.value),
            new TypeApp(new Var(q('polyWrap')), new Func([Int.value], Int.value))),
          [local('f', 0), local('n', 1)],
        ))))),
];

const generated = codegenModule(arities)(emptyMap)(
  { name: mod, dataDecls, classDecls: [] },
)({ name: mod, bindings: [{ recursive: false, bindings }] });

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rust = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;
${generated}
fn main() {
    let r = std::rc::Rc::new(Either::Right(42));
    let l = std::rc::Rc::new(Either::Left(7));
    assert_eq!(PolyReturn_unwrapEither(r), 42);
    assert_eq!(PolyReturn_unwrapEither(l), -1);
    assert_eq!(PolyReturn_unwrapInt(99), 99);
    let inc = Func1::Static(|x: i64| x + 1);
    assert_eq!(PolyReturn_oversaturatedFn(inc, 41), 42);
}
`;

const dir = mkdtempSync(join(tmpdir(), 'purust-poly-ret-'));
try {
  const source = join(dir, 'poly_ret.rs');
  const binary = join(dir, 'poly_ret');
  writeFileSync(source, rust);
  for (const [command, args] of [['rustc', [source, '-o', binary]], [binary, []]]) {
    const result = spawnSync(command, args, { encoding: 'utf8' });
    assert.equal(result.status, 0, `${command}: ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  }
  console.log('Saturated polymorphic top-level calls unbox ADT and scalar returns.');
} finally {
  rmSync(dir, { recursive: true, force: true });
}
