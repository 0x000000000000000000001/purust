// After helper inlining, a fused callback can reuse the Rust name of a borrowed
// capture. Its parameter and local lets own their values, even in this case.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { codegenExpr_ } from '../../output/Purust.CodeGen.Expr/index.js';
import { emitArrayMapMaybe } from '../../output/Purust.CodeGen.Array.EmitMapMaybe/index.js';
import { emitArrayTraverseOrFoldM } from '../../output/Purust.CodeGen.Array.TraverseEmit/index.js';
import { emptyReuseContext } from '../../output/Purust.CodeGen.ReuseContextOps/index.js';
import { ArrayMonadEither, ArrayMonadMaybe, MapMaybeArray, TraverseArray } from '../../output/Purust.CodeGen.Types/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { empty, insert } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton } from '../../output/Data.Set/index.js';
import { ADT, Array as Arr, Func, Int, Qualified, SumType } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { Abs, CtorSaturated, Let, Local, Typed } from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const cell = new ADT('Cell', ['Check', 'Cell'], []);
const list = new Arr(cell);
const param = (name, level) => new Tuple(new Just(name), level);
const local = (name, level) => new Local(new Just(name), level);
const ctx = { ...emptyReuseContext, borrowedRcAdtVars: singleton('outer') };
const bind = insert(ordString);
const bound = bind('items')(list)(bind('outer')(cell)(empty));
const examples = [];

for (const mode of ['mapMaybe', 'traverse', 'traverseWithIndex']) {
  const indexed = mode === 'traverseWithIndex';
  const [type, tag] = indexed ? ['Either', 'Right'] : ['Maybe', 'Just'];
  const wrap = t => new ADT(type, ['Data', type, type], indexed ? [cell, t] : [t]);
  const success = value => new CtorSaturated(new Qualified(new Just('Data.' + type), tag),
    SumType.value, type, tag, [new Tuple('value0', value)]);
  const arg = indexed ? 3 : 2;
  const shadow = rhs => new Let(new Just('outer'), arg + 1, rhs, success(local('outer', arg + 1)));
  for (const [name, body, expected] of [
    ['value', success(local('outer', 0)), 'captured'],
    ['outer', success(local('outer', arg)), 'element'],
    ['value', shadow(local('value', arg)), 'element'],
    ['value', shadow(local('outer', 0)), 'captured'],
  ]) {
    const params = indexed ? [param('i', 2), param(name, arg)] : [param(name, arg)];
    const fn = new Typed(new Func(indexed ? [Int.value, cell] : [cell], wrap(cell)), new Abs(params, body));
    const args = { fn, arr: local('items', 1) };
    const map = mode === 'mapMaybe';
    const emit = map ? emitArrayMapMaybe : emitArrayTraverseOrFoldM;
    const kind = indexed ? ArrayMonadEither.value : ArrayMonadMaybe.value;
    const spec = map ? new MapMaybeArray(args) : new TraverseArray({ ...args, kind, withIndex: indexed });
    const expression = emit(codegenExpr_)(empty)(emptySet)('Check')(emptySet)(ctx)(Nothing.value)
      (empty)(empty)(bound)(emptySet)(map ? list : wrap(list))(spec);
    const result = map ? '&out' : `match out.as_ref() { Purs_Data_${type}::${type}::${tag}(xs) => xs }`;
    examples.push(`{
        let items = mk_array(vec![Value::box_shared(element.clone())]);
        let out = ${expression};
        let xs = ${result};
        let first = xs.array_iter().next().unwrap().into_class_shared::<Cell>();
        assert!(Rc::ptr_eq(&first, &${expected}));
    }`);
  }
}

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rust = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
struct Cell;
mod Purs_Data_Maybe { pub enum Maybe { Just(crate::Value) } }
mod Purs_Data_Either { pub enum Either { Right(crate::Value) } }
fn main() {
    use std::rc::Rc;
    let element = Rc::new(Cell);
    let captured = Rc::new(Cell);
    let outer = &captured;
    ${examples.join('\n')}
}`;
const dir = mkdtempSync(join(tmpdir(), 'purust-array-shadow-'));
try {
  const source = join(dir, 'shadow.rs'), binary = join(dir, 'shadow');
  writeFileSync(source, rust);
  for (const [command, args] of [['rustc', [source, '-o', binary]], [binary, []]]) {
    const run = spawnSync(command, args, { encoding: 'utf8' });
    assert.equal(run.status, 0, `${run.error ?? ''}\n${run.stderr}`);
  }
} finally {
  rmSync(dir, { recursive: true, force: true });
}
