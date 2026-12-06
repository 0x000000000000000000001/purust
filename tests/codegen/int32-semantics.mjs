// PureScript Int is a signed 32-bit integer whose arithmetic and bitwise
// operators match JavaScript's 32-bit semantics, including (a * b) | 0.
import assert from 'node:assert/strict';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { Func, Int, LitInt } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Let, Lit, Local, Op1, Op2, OpAdd, OpDivide, OpIntBitAnd, OpIntBitNot,
  OpIntBitOr, OpIntBitShiftLeft, OpIntBitShiftRight, OpIntBitXor,
  OpIntBitZeroFillShiftRight, OpIntNegate, OpIntNum, OpMultiply, OpSubtract,
  PrimOp, Typed,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const local = (name, level) => new Local(new Just(name), level);
const param = (name, level) => new Tuple(new Just(name), level);
const intLit = n => new Lit(new LitInt(n));
const bin2 = (op, a, b) => new PrimOp(new Op2(op, a, b));
const un1 = (op, a) => new PrimOp(new Op1(op, a));
const binIntType = new Func([Int.value, Int.value], Int.value);
const unIntType = new Func([Int.value], Int.value);

const bindings = [
  new Tuple('add', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(new OpIntNum(OpAdd.value), local('a', 0), local('b', 1))))),
  new Tuple('sub', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(new OpIntNum(OpSubtract.value), local('a', 0), local('b', 1))))),
  new Tuple('mul', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(new OpIntNum(OpMultiply.value), local('a', 0), local('b', 1))))),
  new Tuple('div', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(new OpIntNum(OpDivide.value), local('a', 0), local('b', 1))))),
  new Tuple('neg', new Typed(unIntType, new Abs([param('a', 0)], un1(OpIntNegate.value, local('a', 0))))),
  new Tuple('bnot', new Typed(unIntType, new Abs([param('a', 0)], un1(OpIntBitNot.value, local('a', 0))))),
  new Tuple('shl', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(OpIntBitShiftLeft.value, local('a', 0), local('b', 1))))),
  new Tuple('shr', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(OpIntBitShiftRight.value, local('a', 0), local('b', 1))))),
  new Tuple('zshr', new Typed(binIntType, new Abs([param('a', 0), param('b', 1)], bin2(OpIntBitZeroFillShiftRight.value, local('a', 0), local('b', 1))))),
  new Tuple('mix32', new Typed(binIntType, new Abs([param('h', 0), param('x', 1)],
    new Let(new Just('h1'), 2,
      new Typed(Int.value, bin2(new OpIntNum(OpMultiply.value), bin2(OpIntBitXor.value, local('h', 0), local('x', 1)), intLit(16777619))),
      new Let(new Just('h2'), 3,
        new Typed(Int.value, bin2(OpIntBitOr.value,
          bin2(OpIntBitShiftLeft.value, local('h1', 2), intLit(13)),
          bin2(OpIntBitZeroFillShiftRight.value, local('h1', 2), intLit(19)))),
        new Typed(Int.value, bin2(OpIntBitXor.value,
          bin2(new OpIntNum(OpAdd.value), bin2(new OpIntNum(OpMultiply.value), local('h2', 3), intLit(5)), intLit(386429219)),
          bin2(OpIntBitZeroFillShiftRight.value, local('h2', 3), intLit(16))))))))),
];

const generated = codegenModule(emptyMap)(emptyMap)(
  { name: 'Int32Check', dataDecls: [], classDecls: [] },
)({ name: 'Int32Check', bindings: [{ recursive: false, bindings }] });

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const source = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${generated}
fn main() {
  assert_eq!(Int32Check_add(2147483647, 1), -2147483648);
  assert_eq!(Int32Check_sub(-2147483648, 1), 2147483647);
  assert_eq!(Int32Check_neg(-2147483648), -2147483648);
  assert_eq!(Int32Check_div(-2147483648, -1), 2147483648);
  assert_eq!(Int32Check_bnot(0), -1);
  assert_eq!(Int32Check_bnot(-1), 0);
  assert_eq!(Int32Check_shl(1, 31), -2147483648);
  assert_eq!(Int32Check_shl(1, 33), 2);
  assert_eq!(Int32Check_shr(-2147483648, 31), -1);
  assert_eq!(Int32Check_zshr(-1, 16), 65535);
  assert_eq!(Int32Check_zshr(-1, 0), -1);
  assert_eq!(Int32Check_zshr(-8, 0), -8);
  assert_eq!(Int32Check_zshr(-8, 32), -8);
  assert_eq!(Int32Check_zshr(-1, 1), 2147483647);
  // Large Int multiplication follows JS (a * b) | 0 float64 rounding semantics.
  assert_eq!(Int32Check_mul(2147483647, 2147483647), 0);
  assert_eq!(Int32Check_mul(1000000, 1000000), -727379968);
  let mut h: i64 = -2128831035;
  for i in 0..10000_i64 {
    let x = Int32Check_mul(i, -1640531535) ^ Int32Check_add(Int32Check_mul(i, 31), 17);
    h = Int32Check_mix32(h, x);
  }
  assert_eq!(h & 2147483647, 1440583287);
}
`;

const directory = mkdtempSync(join(tmpdir(), 'purust-int32-'));
try {
  const path = join(directory, 'int32.rs');
  const binary = join(directory, 'int32');
  writeFileSync(path, source);
  for (const [command, args] of [['rustc', ['--edition=2021', path, '-o', binary]], [binary, []]]) {
    const result = spawnSync(command, args, { encoding: 'utf8' });
    assert.equal(result.status, 0, `${command}: ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
  }
  console.log('32-bit PureScript Int arithmetic and bitwise semantics verified.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
