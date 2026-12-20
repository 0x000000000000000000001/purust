// Multi-path & Unicode/UTF-16 edge-case tests (Rc + Arc/--threaded) for fused string-search
// intrinsics: OptStrIndexOf, OptStrIndexOfStartingAt, OptStrLastIndexOf, OptStrLastIndexOfStartingAt.
// Verifies:
// 1. Codegen lowers CU.indexOf / CU.indexOf' / CU.lastIndexOf / CU.lastIndexOf' (and their
//    underscore FFI forms) to purust_core::purust_str_*_opt with borrowed &str / known-ASCII
//    propagation and zero Data_String_CodeUnits__* calls.
// 2. Compiled Rust matches PureScript/JS UTF-16 code-unit semantics across ASCII, empty pattern,
//    overlapping matches, negative/OOB starts, BMP Unicode, CJK, and non-ASCII/ASCII mixes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithOptions, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet, fromFoldable as setFromFoldable } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, GetCtorField, Let, LetRec, Lit, Local,
  Op1, OpIsTag, Pair, PrimOp, Typed, UncurriedApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import {
  ADT, Any, Boolean as BoolTy, Func, Int, LitInt, LitString, Qualified, String as StrTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const M = 'StrSearchOpt';
const iTy = Int.value;
const sTy = StrTy.value;
const maybeIntTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [iTy]);

const q = (mod, name) => new Qualified(new Just(mod), name);
const v = (mod, name) => new Var(q(mod, name));
const typed = (t, e) => new Typed(t, e);
const p = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (t, name, lvl) => typed(t, new Local(new Just(name), lvl));

const makeIndexOf = typed(
  new Func([sTy, sTy], maybeIntTy),
  new Abs([p('pat', 0), p('s', 1)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', 'indexOf'), [loc(sTy, 'pat', 0), loc(sTy, 's', 1)])),
  ),
);

const makeIndexOfAt = typed(
  new Func([sTy, iTy, sTy], maybeIntTy),
  new Abs([p('pat', 10), p('start', 11), p('s', 12)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', "indexOf'"), [loc(sTy, 'pat', 10), loc(iTy, 'start', 11), loc(sTy, 's', 12)])),
  ),
);

const makeLastIndexOf = typed(
  new Func([sTy, sTy], maybeIntTy),
  new Abs([p('pat', 20), p('s', 21)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', 'lastIndexOf'), [loc(sTy, 'pat', 20), loc(sTy, 's', 21)])),
  ),
);

const makeLastIndexOfAt = typed(
  new Func([sTy, iTy, sTy], maybeIntTy),
  new Abs([p('pat', 30), p('start', 31), p('s', 32)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', "lastIndexOf'"), [loc(sTy, 'pat', 30), loc(iTy, 'start', 31), loc(sTy, 's', 32)])),
  ),
);

const justFn = v('Data.Maybe', 'Just');
const nothingVal = typed(maybeIntTy, new CtorSaturated(q('Data.Maybe', 'Nothing'), 'SumType', 'Maybe', 'Nothing', []));

const makeIndexOfAtRaw = typed(
  new Func([sTy, iTy, sTy], maybeIntTy),
  new Abs([p('pat', 40), p('start', 41), p('s', 42)],
    typed(maybeIntTy, new UncurriedApp(v('Data.String.CodeUnits', '_indexOfStartingAt'), [justFn, nothingVal, loc(sTy, 'pat', 40), loc(iTy, 'start', 41), loc(sTy, 's', 42)])),
  ),
);

const makeLastIndexOfAtRaw = typed(
  new Func([sTy, iTy, sTy], maybeIntTy),
  new Abs([p('pat', 50), p('start', 51), p('s', 52)],
    typed(maybeIntTy, new UncurriedApp(v('Data.String.CodeUnits', '_lastIndexOfStartingAt'), [justFn, nothingVal, loc(sTy, 'pat', 50), loc(iTy, 'start', 51), loc(sTy, 's', 52)])),
  ),
);

const makeIndexOfAtVal = typed(
  new Func([sTy, iTy, Any.value], maybeIntTy),
  new Abs([p('pat', 60), p('start', 61), p('s', 62)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', "indexOf'"), [loc(sTy, 'pat', 60), loc(iTy, 'start', 61), loc(Any.value, 's', 62)])),
  ),
);

const makeLastIndexOfAtVal = typed(
  new Func([sTy, iTy, Any.value], maybeIntTy),
  new Abs([p('pat', 70), p('start', 71), p('s', 72)],
    typed(maybeIntTy, new App(v('Data.String.CodeUnits', "lastIndexOf'"), [loc(sTy, 'pat', 70), loc(iTy, 'start', 71), loc(Any.value, 's', 72)])),
  ),
);

// TCO loop slicing a borrowed &'__ps str via CU.lastIndexOf + CU.take (zero-alloc path walk)
const tcoWalkDots = typed(
  new Func([sTy], sTy),
  new Abs([p('root', 80)],
    typed(sTy, new LetRec(81, [
      new Tuple('go', typed(
        new Func([sTy], sTy),
        new Abs([p('cur', 82)],
          typed(sTy, new Let(new Just('mb'), 83,
            typed(maybeIntTy, new App(v('Data.String.CodeUnits', 'lastIndexOf'), [
              typed(sTy, new Lit(new LitString('.'))),
              loc(sTy, 'cur', 82),
            ])),
            new Branch([
              new Pair(
                typed(BoolTy.value, new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), loc(maybeIntTy, 'mb', 83)))),
                new Let(new Just('sub'), 84,
                  typed(sTy, new App(v('Data.String.CodeUnits', 'take'), [
                    typed(iTy, new Accessor(loc(maybeIntTy, 'mb', 83), new GetCtorField(q('Data.Maybe', 'Just'), 'SumType', 'Maybe', 'Just', 'value0', 0))),
                    loc(sTy, 'cur', 82),
                  ])),
                  typed(sTy, new App(loc(new Func([sTy], sTy), 'go', 81), [loc(sTy, 'sub', 84)])),
                ),
              ),
            ], loc(sTy, 'cur', 82)),
          )),
        ),
      )),
    ], typed(sTy, new App(loc(new Func([sTy], sTy), 'go', 81), [loc(sTy, 'root', 80)])))),
  ),
);

const arities = mapFromFoldable(ordString)(foldableArray)([
  new Tuple(`${M}_idxOf`, new Func([sTy, sTy], maybeIntTy)),
  new Tuple(`${M}_idxOfAt`, new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple(`${M}_lastIdxOf`, new Func([sTy, sTy], maybeIntTy)),
  new Tuple(`${M}_lastIdxOfAt`, new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple(`${M}_idxOfAtRaw`, new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple(`${M}_lastIdxOfAtRaw`, new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple(`${M}_idxOfAtVal`, new Func([sTy, iTy, Any.value], maybeIntTy)),
  new Tuple(`${M}_lastIdxOfAtVal`, new Func([sTy, iTy, Any.value], maybeIntTy)),
  new Tuple(`${M}_tcoWalkDots`, new Func([sTy], sTy)),
  new Tuple('Data_Maybe_Just', new Func([Any.value], maybeIntTy)),
  new Tuple('Data_Maybe_Nothing', maybeIntTy),
  new Tuple('Data_String_CodeUnits_take', new Func([iTy, sTy], sTy)),
  new Tuple('Data_String_CodeUnits_indexOf', new Func([sTy, sTy], maybeIntTy)),
  new Tuple('Data_String_CodeUnits_indexOf_prime', new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple('Data_String_CodeUnits__indexOfStartingAt', new Func([Any.value, maybeIntTy, sTy, iTy, sTy], maybeIntTy)),
  new Tuple('Data_String_CodeUnits_lastIndexOf', new Func([sTy, sTy], maybeIntTy)),
  new Tuple('Data_String_CodeUnits_lastIndexOf_prime', new Func([sTy, iTy, sTy], maybeIntTy)),
  new Tuple('Data_String_CodeUnits__lastIndexOfStartingAt', new Func([Any.value, maybeIntTy, sTy, iTy, sTy], maybeIntTy)),
]);

const coreMod = {
  name: M,
  decls: [],
  dataDecls: [],
  classDecls: [],
  imports: [],
  exports: [],
  reExports: emptyMap,
  foreign: [],
  comments: [],
  path: `${M}.purs`,
  span: { start: { line: 1, column: 1 }, end: { line: 1, column: 1 } },
};

const rustCode = codegenModuleWithOptions({
  threaded: false,
  moduleValues: emptySet,
  moduleExports: setFromFoldable(foldableArray)(ordString)([
    'idxOf', 'idxOfAt', 'lastIdxOf', 'lastIdxOfAt',
    'idxOfAtRaw', 'lastIdxOfAtRaw', 'idxOfAtVal', 'lastIdxOfAtVal', 'tcoWalkDots',
  ]),
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  jsonSchemas: false,
  jsonLayouts: false,
  jsonArrays: false,
  uncurriedFns: setFromFoldable(foldableArray)(ordString)([
    'Data_String_CodeUnits__indexOfStartingAt',
    'Data_String_CodeUnits__lastIndexOfStartingAt',
  ]),
  externalStrBorrowFns: emptyMap,
})(emptyMap)(arities)(emptyMap)(coreMod)({
  name: M,
  foreign: emptySet,
  bindings: [
    { recursive: false, bindings: [new Tuple('idxOf', makeIndexOf)] },
    { recursive: false, bindings: [new Tuple('idxOfAt', makeIndexOfAt)] },
    { recursive: false, bindings: [new Tuple('lastIdxOf', makeLastIndexOf)] },
    { recursive: false, bindings: [new Tuple('lastIdxOfAt', makeLastIndexOfAt)] },
    { recursive: false, bindings: [new Tuple('idxOfAtRaw', makeIndexOfAtRaw)] },
    { recursive: false, bindings: [new Tuple('lastIdxOfAtRaw', makeLastIndexOfAtRaw)] },
    { recursive: false, bindings: [new Tuple('idxOfAtVal', makeIndexOfAtVal)] },
    { recursive: false, bindings: [new Tuple('lastIdxOfAtVal', makeLastIndexOfAtVal)] },
    { recursive: false, bindings: [new Tuple('tcoWalkDots', tcoWalkDots)] },
  ],
});

test('structural assertions: fused string-search intrinsics', () => {
  assert.match(rustCode, /purust_str_index_of_(ascii_)?opt/, 'expected fused indexOf intrinsic');
  assert.match(rustCode, /purust_str_index_of_at_(ascii_)?opt/, 'expected fused indexOfAt intrinsic');
  assert.match(rustCode, /purust_str_last_index_of_(ascii_)?opt/, 'expected fused lastIndexOf intrinsic');
  assert.match(rustCode, /purust_str_last_index_of_at_(ascii_)?opt/, 'expected fused lastIndexOfAt intrinsic');
  assert.match(rustCode, /purust_str_index_of_at_val_opt/, 'expected Value-path indexOfAt intrinsic');
  assert.match(rustCode, /purust_str_last_index_of_at_val_opt/, 'expected Value-path lastIndexOfAt intrinsic');
  assert.doesNotMatch(rustCode, /Data_String_CodeUnits__indexOfStartingAt/, 'must not call slow owned _indexOfStartingAt');
  assert.doesNotMatch(rustCode, /Data_String_CodeUnits__lastIndexOfStartingAt/, 'must not call slow owned _lastIndexOfStartingAt');
});

function runMode(threaded) {
  const tmp = mkdtempSync(join(tmpdir(), `purust-strsearch-${threaded ? 'arc' : 'rc'}-`));
  try {
    const preludeRaw = codegenPrelude(emptySet);
    const preludeSrc = threaded ? threadedPrelude(preludeRaw) : preludeRaw;
    const modSrc = threaded ? threadedRust(rustCode) : rustCode;
    const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
    const ptr = threaded ? 'std::sync::Arc' : 'std::rc::Rc';
    const mainRs = `${preludeSrc}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(purust_core::Value),
    }
    impl Maybe { pub fn __purust_ctor_Nothing() -> ${ptr}<Self> { ${ptr}::new(Self::Nothing) } }
    pub fn Data_Maybe_Nothing() -> ${ptr}<Maybe> { ${ptr}::new(Maybe::Nothing) }
    pub fn Data_Maybe_Just(x: purust_core::Value) -> ${ptr}<Maybe> { ${ptr}::new(Maybe::Just(x)) }
}

${modSrc}

fn unwrap_m(m: ${ptr}<Purs_Data_Maybe::Maybe>) -> Option<i64> {
    match m.as_ref() {
        Purs_Data_Maybe::Maybe::Nothing => None,
        Purs_Data_Maybe::Maybe::Just(v) => Some(v.unwrap_int()),
    }
}
fn main() {
    let ps = |x: &str| PursString::from_std_string(x.to_string());
    // 1. ASCII + empty + boundary cases
    assert_eq!(unwrap_m(StrSearchOpt_idxOf(ps("bc"), ps("abcd"))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_idxOf(ps(""), ps("abc"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_idxOf(ps("xyz"), ps("abc"))), None);

    // 2. indexOf' (start < 0, start == 0, start == len, start > len, overlapping)
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("a"), -1, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps(""), -1, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps(""), 3, ps("abc"))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps(""), 4, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("aba"), 0, ps("ababa"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("aba"), 1, ps("ababa"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("aba"), 2, ps("ababa"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("aba"), 3, ps("ababa"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAtRaw(ps("aba"), 1, ps("ababa"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAtVal(ps("aba"), 1, mk_string("ababa".into()))), Some(2));

    // 3. lastIndexOf
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps("ab"), ps("abab"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps(""), ps("abc"))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps(""), ps(""))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps("z"), ps("abc"))), None);

    // 4. lastIndexOf' (clamped start < 0, start > len, overlapping, empty pat)
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("a"), -5, ps("abc"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("b"), -5, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps(""), -5, ps("abc"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps(""), 100, ps("abc"))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("bc"), 1, ps("abc"))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("bc"), 0, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("aba"), 1, ps("ababa"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("aba"), 2, ps("ababa"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("aba"), 99, ps("ababa"))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAtRaw(ps("aba"), 1, ps("ababa"))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAtVal(ps("aba"), 1, mk_string("ababa".into()))), Some(0));

    // 5. Non-ASCII BMP Unicode + CJK + ASCII/non-ASCII mixes
    let u = "aébéc";
    assert_eq!(unwrap_m(StrSearchOpt_idxOf(ps("é"), ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("é"), 0, ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("é"), 1, ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("é"), 2, ps(u))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("c"), 2, ps(u))), Some(4));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps(""), 5, ps(u))), Some(5));
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps(""), 6, ps(u))), None);
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAtVal(ps("é"), 2, mk_string(u.into()))), Some(3));

    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps("é"), ps(u))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOf(ps(""), ps(u))), Some(5));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("é"), 0, ps(u))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("é"), 1, ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("é"), 2, ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("é"), 3, ps(u))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("éb"), 1, ps(u))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("b"), 1, ps(u))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("b"), 2, ps(u))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps(""), 2, ps(u))), Some(2));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps(""), 99, ps(u))), Some(5));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("é"), 2, ps("abc"))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAtVal(ps("é"), 2, mk_string(u.into()))), Some(1));

    // CJK 3-byte chars (char boundary clamping check when limit_byte + pat.len() lands mid-char)
    let cjk = "漢a字b漢";
    assert_eq!(unwrap_m(StrSearchOpt_idxOfAt(ps("漢"), 1, ps(cjk))), Some(4));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("a"), 0, ps(cjk))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("漢"), 0, ps(cjk))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("a"), 1, ps(cjk))), Some(1));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("b"), 2, ps(cjk))), None);
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("b"), 3, ps(cjk))), Some(3));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("漢"), 3, ps(cjk))), Some(0));
    assert_eq!(unwrap_m(StrSearchOpt_lastIdxOfAt(ps("漢"), 4, ps(cjk))), Some(4));

    // Direct ascii fast path checks
    assert_eq!(purust_str_index_of_at_ascii_opt("bc", 1, "abcd", true), Some(1));
    assert_eq!(purust_str_last_index_of_at_ascii_opt("aba", 1, "ababa", true), Some(0));
    assert_eq!(purust_str_last_index_of_at_ascii_opt("aba", 2, "ababa", true), Some(2));
    assert_eq!(purust_str_last_index_of_at_ascii_opt("é", 2, "abcd", true), None);

    // TCO borrowed &'__ps str loop with lastIndexOf + take subslice
    assert_eq!(StrSearchOpt_tcoWalkDots(ps("a.b.c.d")).as_str(), "a");
    assert_eq!(StrSearchOpt_tcoWalkDots(ps("plain")).as_str(), "plain");
    assert_eq!(StrSearchOpt_tcoWalkDots(ps("é.漢.end")).as_str(), "é");
}
`;
    const rsPath = join(tmp, 'main.rs');
    const binPath = join(tmp, 'test_bin');
    writeFileSync(rsPath, mainRs);
    const rustcArgs = ['-O', '--edition', '2021', ...(threaded ? ['--cfg', 'feature="threaded"'] : []), rsPath, '-o', binPath];
    const compile = spawnSync('rustc', rustcArgs, { encoding: 'utf8' });
    assert.equal(compile.status, 0, `rustc failed (threaded=${threaded}):\n${compile.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `test_bin failed (threaded=${threaded}):\n${run.stderr}`);
  } finally {
    rmSync(tmp, { recursive: true, force: true });
  }
}

test('string search intrinsics (Rc)', () => runMode(false));
test('string search intrinsics (Arc/--threaded)', () => runMode(true));
