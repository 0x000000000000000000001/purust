// Regression test: borrowed constructor string projections inside
// OpStringAppend (`showStringImpl` chains), OpStringOrd (`PrimOp2`), and
// `Data.Ord.ordStringImpl` (`FusedOptEmit`) must respect `unboxedVars`
// (`UnboxedMaybe Any`, `UnboxedMaybe String`, `UnboxedMaybeRef`,
// `UnboxedEither`, and `UnboxedTuple`) instead of matching an `Option`/`Result`/
// tuple local against the boxed `Rc` ADT enum (`Purs_Data_Maybe::Maybe::Just`).
// Tested across String, Int, Number (including -0.0/NaN), Boolean, and boxed
// `Maybe` fallback in both Rc and Arc (`--threaded`) modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModuleWithValueEnums, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { threadedRust, threadedPrelude } from '../../src/Purust/Threading.js';
import { empty as emptyMap, insert } from '../../output/Data.Map/index.js';
import { empty as emptySet, singleton as singletonSet } from '../../output/Data.Set/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrayType, Boolean as BoolType, Func, Int, LitInt,
  LitString, Number as NumType, Qualified, String as StrType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, Fail, GetCtorField, Let, LetRec,
  Lit, Local, Op1, Op2, OpEq, OpIntNum, OpIntOrd, OpIsTag, OpLt,
  OpStringAppend, OpStringOrd, OpSubtract, Pair, PrimOp, Typed, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const M = 'UnboxedCtorStringBorrows';
const iTy = Int.value;
const nTy = NumType.value;
const bTy = BoolType.value;
const sTy = StrType.value;
const anyTy = Any.value;
const arrAny = new ArrayType(anyTy);
const maybeAnyTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [anyTy]);
const maybeStrTy = new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [sTy]);
const eitherAnyTy = new ADT('Either', ['Data', 'Either', 'Either'], [anyTy, anyTy]);
const eitherStrTy = new ADT('Either', ['Data', 'Either', 'Either'], [sTy, sTy]);
const tupleStrIntTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [sTy, iTy]);
const tupleAnyTy = new ADT('Tuple', ['Data', 'Tuple', 'Tuple'], [anyTy, anyTy]);
const ordTy = new ADT('Ordering', ['Data', 'Ordering', 'Ordering'], []);

const q = (mod, name) => new Qualified(mod === null ? Nothing.value : new Just(mod), name);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const loc = (name, lvl) => new Local(new Just(name), lvl);
const litS = s => new Lit(new LitString(s));
const litI = n => new Lit(new LitInt(n));
const strAppend = (a, b) => new PrimOp(new Op2(OpStringAppend.value, a, b));
const strEq = (a, b) => new PrimOp(new Op2(new OpStringOrd(OpEq.value), a, b));
const intEq = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpEq.value), a, b));
const intLt = (a, b) => new PrimOp(new Op2(new OpIntOrd(OpLt.value), a, b));
const intSub = (a, b) => new PrimOp(new Op2(new OpIntNum(OpSubtract.value), a, b));

const showStr = e => new App(new Var(q('Data.Show', 'showStringImpl')), [e]);
const showInt = e => new App(new Var(q('Data.Show', 'showIntImpl')), [e]);
const showNum = e => new App(new Var(q('Data.Show', 'showNumberImpl')), [e]);

const isJust = e => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Just')), e));
const isNothing = e => new PrimOp(new Op1(new OpIsTag(q('Data.Maybe', 'Nothing')), e));
const justVal = e => new Accessor(e, new GetCtorField(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', 'value0', 0));
const mkJust = (ty, v) => new Typed(ty, new CtorSaturated(q('Data.Maybe', 'Just'), 0, 'Maybe', 'Just', [new Tuple('value0', v)]));
const mkNothing = ty => new Typed(ty, new CtorSaturated(q('Data.Maybe', 'Nothing'), 0, 'Maybe', 'Nothing', []));

const isLeft = e => new PrimOp(new Op1(new OpIsTag(q('Data.Either', 'Left')), e));
const isRight = e => new PrimOp(new Op1(new OpIsTag(q('Data.Either', 'Right')), e));
const leftVal = e => new Accessor(e, new GetCtorField(q('Data.Either', 'Left'), 0, 'Either', 'Left', 'value0', 0));
const rightVal = e => new Accessor(e, new GetCtorField(q('Data.Either', 'Right'), 0, 'Either', 'Right', 'value0', 0));
const mkLeft = (ty, v) => new Typed(ty, new CtorSaturated(q('Data.Either', 'Left'), 0, 'Either', 'Left', [new Tuple('value0', v)]));
const mkRight = (ty, v) => new Typed(ty, new CtorSaturated(q('Data.Either', 'Right'), 0, 'Either', 'Right', [new Tuple('value0', v)]));

const tupFst = e => new Accessor(e, new GetCtorField(q('Data.Tuple', 'Tuple'), 1, 'Tuple', 'Tuple', 'value0', 0));
const tupSnd = e => new Accessor(e, new GetCtorField(q('Data.Tuple', 'Tuple'), 1, 'Tuple', 'Tuple', 'value1', 1));
const mkTuple = (ty, a, b) => new Typed(
  ty,
  new CtorSaturated(q('Data.Tuple', 'Tuple'), 1, 'Tuple', 'Tuple', [new Tuple('value0', a), new Tuple('value1', b)]),
);

const ltCtor = new CtorSaturated(q('Data.Ordering', 'LT'), 0, 'Ordering', 'LT', []);
const eqCtor = new CtorSaturated(q('Data.Ordering', 'EQ'), 0, 'Ordering', 'EQ', []);
const gtCtor = new CtorSaturated(q('Data.Ordering', 'GT'), 0, 'Ordering', 'GT', []);
const cmpStr = (a, b) => new App(new Var(q('Data.Ord', 'ordStringImpl')), [ltCtor, eqCtor, gtCtor, a, b]);

// 1. UnboxedMaybe Any (Option<Value> from Foreign.Object.lookup / Array.indexImpl)
//    used inside OpStringAppend (`showStringImpl`) while still alive for a subsequent `==` check.
const formatAndCheckMaybeAny = new Tuple(
  'formatAndCheckMaybeAny',
  new Typed(
    new Func([arrAny, iTy, sTy], sTy),
    new Abs(
      [param('arr', 0), param('idx', 1), param('expected', 2)],
      new Let(
        new Just('mb'),
        3,
        new Typed(
          maybeAnyTy,
          new App(new Var(q('Data.Array', 'indexImpl')), [
            new Var(q('Data.Maybe', 'Just')),
            new Var(q('Data.Maybe', 'Nothing')),
            loc('arr', 0),
            loc('idx', 1),
          ]),
        ),
        new Let(
          new Just('mismatchMsg'),
          4,
          strAppend(
            new Branch(
              [
                new Pair(
                  isJust(loc('mb', 3)),
                  strAppend(
                    strAppend(litS('(Just '), showStr(justVal(loc('mb', 3)))),
                    litS(') != (Just '),
                  ),
                ),
                new Pair(isNothing(loc('mb', 3)), litS('Nothing != (Just ')),
              ],
              new Fail('exhausted'),
            ),
            strAppend(showStr(loc('expected', 2)), litS(')')),
          ),
          new Branch(
            [
              new Pair(
                isJust(loc('mb', 3)),
                new Branch(
                  [new Pair(strEq(justVal(loc('mb', 3)), loc('expected', 2)), litS('OK'))],
                  loc('mismatchMsg', 4),
                ),
              ),
            ],
            loc('mismatchMsg', 4),
          ),
        ),
      ),
    ),
  ),
);

// 2. UnboxedMaybe String (Option<PursString> from constructor Branch) used in
//    OpStringAppend (`showStringImpl`) AND `ordStringImpl` (`FusedOptEmit`) while alive.
const formatAndCompareMaybeStr = new Tuple(
  'formatAndCompareMaybeStr',
  new Typed(
    new Func([iTy, sTy, sTy], sTy),
    new Abs(
      [param('flag', 0), param('s', 1), param('other', 2)],
      new Let(
        new Just('mb'),
        3,
        new Branch(
          [new Pair(intEq(loc('flag', 0), litI(0)), mkNothing(maybeStrTy))],
          mkJust(maybeStrTy, loc('s', 1)),
        ),
        new Let(
          new Just('formatted'),
          4,
          new Branch(
            [
              new Pair(
                isJust(loc('mb', 3)),
                strAppend(litS('Just '), showStr(justVal(loc('mb', 3)))),
              ),
            ],
            litS('Nothing'),
          ),
          new Branch(
            [
              new Pair(
                isJust(loc('mb', 3)),
                new Let(
                  new Just('ordRes'),
                  5,
                  cmpStr(justVal(loc('mb', 3)), loc('other', 2)),
                  strAppend(
                    loc('formatted', 4),
                    new Branch(
                      [
                        new Pair(new PrimOp(new Op1(new OpIsTag(q('Data.Ordering', 'LT')), loc('ordRes', 5))), litS(':LT')),
                        new Pair(new PrimOp(new Op1(new OpIsTag(q('Data.Ordering', 'EQ')), loc('ordRes', 5))), litS(':EQ')),
                      ],
                      litS(':GT'),
                    ),
                  ),
                ),
              ),
            ],
            loc('formatted', 4),
          ),
        ),
      ),
    ),
  ),
);

// 3. UnboxedMaybeRef (Option<&Value> from boxed-array slice loop indexing) inside
//    OpStringAppend (`showStringImpl`) + OpStringOrd (`==`).
const formatArraySliceStrings = new Tuple(
  'formatArraySliceStrings',
  new Typed(
    new Func([arrAny, iTy, sTy], sTy),
    new Abs(
      [param('arr', 0), param('n', 1), param('skip', 2)],
      new LetRec(
        3,
        [
          new Tuple(
            'go',
            new Typed(
              new Func([iTy, sTy], sTy),
              new Abs(
                [param('idx', 4), param('acc', 5)],
                new Branch(
                  [
                    new Pair(
                      intLt(litI(0), loc('idx', 4)),
                      new Let(
                        new Just('el'),
                        6,
                        new Typed(
                          maybeAnyTy,
                          new App(new Var(q('Data.Array', 'indexImpl')), [
                            new Var(q('Data.Maybe', 'Just')),
                            new Var(q('Data.Maybe', 'Nothing')),
                            loc('arr', 0),
                            intSub(loc('idx', 4), litI(1)),
                          ]),
                        ),
                        new Let(
                          new Just('tag'),
                          7,
                          new Branch(
                            [
                              new Pair(
                                isJust(loc('el', 6)),
                                strAppend(
                                  strAppend(loc('acc', 5), litS('[')),
                                  strAppend(showStr(justVal(loc('el', 6))), litS(']')),
                                ),
                              ),
                            ],
                            loc('acc', 5),
                          ),
                          new Branch(
                            [
                              new Pair(
                                isJust(loc('el', 6)),
                                new Branch(
                                  [
                                    new Pair(
                                      strEq(justVal(loc('el', 6)), loc('skip', 2)),
                                      new App(loc('go', 3), [intSub(loc('idx', 4), litI(1)), loc('acc', 5)]),
                                    ),
                                  ],
                                  new App(loc('go', 3), [intSub(loc('idx', 4), litI(1)), loc('tag', 7)]),
                                ),
                              ),
                            ],
                            loc('acc', 5),
                          ),
                        ),
                      ),
                    ),
                  ],
                  loc('acc', 5),
                ),
              ),
            ),
          ),
        ],
        new App(loc('go', 3), [loc('n', 1), litS('')]),
      ),
    ),
  ),
);

// 4. UnboxedEither String String (Result<PursString, PursString>) in OpStringAppend + OpStringOrd
const formatEitherStr = new Tuple(
  'formatEitherStr',
  new Typed(
    new Func([iTy, sTy, sTy, sTy], sTy),
    new Abs(
      [param('flag', 0), param('l', 1), param('r', 2), param('target', 3)],
      new Let(
        new Just('ev'),
        4,
        new Branch(
          [new Pair(intEq(loc('flag', 0), litI(0)), mkLeft(eitherStrTy, loc('l', 1)))],
          mkRight(eitherStrTy, loc('r', 2)),
        ),
        new Let(
          new Just('label'),
          5,
          new Branch(
            [
              new Pair(
                isLeft(loc('ev', 4)),
                strAppend(strAppend(litS('(Left '), showStr(leftVal(loc('ev', 4)))), litS(')')),
              ),
              new Pair(
                isRight(loc('ev', 4)),
                strAppend(strAppend(litS('(Right '), showStr(rightVal(loc('ev', 4)))), litS(')')),
              ),
            ],
            new Fail('exhausted'),
          ),
          new Branch(
            [
              new Pair(
                isLeft(loc('ev', 4)),
                new Branch(
                  [new Pair(strEq(leftVal(loc('ev', 4)), loc('target', 3)), strAppend(loc('label', 5), litS('=hit')))],
                  strAppend(loc('label', 5), litS('=miss')),
                ),
              ),
              new Pair(
                isRight(loc('ev', 4)),
                new Branch(
                  [new Pair(strEq(rightVal(loc('ev', 4)), loc('target', 3)), strAppend(loc('label', 5), litS('=hit')))],
                  strAppend(loc('label', 5), litS('=miss')),
                ),
              ),
            ],
            new Fail('exhausted'),
          ),
        ),
      ),
    ),
  ),
);

// 5. UnboxedEither Any Any (Result<Value, Value>) in OpStringAppend + ordStringImpl
const formatEitherAny = new Tuple(
  'formatEitherAny',
  new Typed(
    new Func([iTy, anyTy, anyTy, sTy], sTy),
    new Abs(
      [param('flag', 0), param('l', 1), param('r', 2), param('other', 3)],
      new Let(
        new Just('ev'),
        4,
        new Branch(
          [new Pair(intEq(loc('flag', 0), litI(0)), mkLeft(eitherAnyTy, loc('l', 1)))],
          mkRight(eitherAnyTy, loc('r', 2)),
        ),
        new Let(
          new Just('prefix'),
          5,
          new Branch(
            [
              new Pair(
                isLeft(loc('ev', 4)),
                strAppend(strAppend(litS('L:'), showStr(leftVal(loc('ev', 4)))), litS('!')),
              ),
              new Pair(
                isRight(loc('ev', 4)),
                strAppend(strAppend(litS('R:'), showStr(rightVal(loc('ev', 4)))), litS('!')),
              ),
            ],
            new Fail('exhausted'),
          ),
          new Branch(
            [
              new Pair(
                isLeft(loc('ev', 4)),
                new Branch(
                  [new Pair(new PrimOp(new Op1(new OpIsTag(q('Data.Ordering', 'EQ')), cmpStr(leftVal(loc('ev', 4)), loc('other', 3)))), strAppend(loc('prefix', 5), litS('eq')))],
                  strAppend(loc('prefix', 5), litS('ne')),
                ),
              ),
              new Pair(
                isRight(loc('ev', 4)),
                new Branch(
                  [new Pair(new PrimOp(new Op1(new OpIsTag(q('Data.Ordering', 'EQ')), cmpStr(rightVal(loc('ev', 4)), loc('other', 3)))), strAppend(loc('prefix', 5), litS('eq')))],
                  strAppend(loc('prefix', 5), litS('ne')),
                ),
              ),
            ],
            new Fail('exhausted'),
          ),
        ),
      ),
    ),
  ),
);

// 6. UnboxedTuple (String, Int) formatted alongside Number (-0.0, NaN, finite) and Int
const formatPairStrInt = new Tuple(
  'formatPairStrInt',
  new Typed(
    new Func([sTy, iTy, nTy], sTy),
    new Abs(
      [param('s', 0), param('n', 1), param('x', 2)],
      new Let(
        new Just('pr'),
        3,
        new Branch(
          [new Pair(intLt(loc('n', 1), litI(0)), mkTuple(tupleStrIntTy, loc('s', 0), loc('n', 1)))],
          mkTuple(tupleStrIntTy, loc('s', 0), loc('n', 1)),
        ),
        strAppend(
          strAppend(litS('('), showStr(tupFst(loc('pr', 3)))),
          strAppend(
            strAppend(litS(','), showInt(tupSnd(loc('pr', 3)))),
            strAppend(strAppend(litS(','), showNum(loc('x', 2))), litS(')')),
          ),
        ),
      ),
    ),
  ),
);

// 7. UnboxedTuple (Any, Any) formatted via showStringImpl + compared via ordStringImpl
const formatPairAny = new Tuple(
  'formatPairAny',
  new Typed(
    new Func([iTy, anyTy, anyTy], sTy),
    new Abs(
      [param('flag', 0), param('a', 1), param('b', 2)],
      new Let(
        new Just('pr'),
        3,
        new Branch(
          [new Pair(intEq(loc('flag', 0), litI(0)), mkTuple(tupleAnyTy, loc('b', 2), loc('a', 1)))],
          mkTuple(tupleAnyTy, loc('a', 1), loc('b', 2)),
        ),
        new Let(
          new Just('joined'),
          4,
          strAppend(
            strAppend(showStr(tupFst(loc('pr', 3))), litS('/')),
            showStr(tupSnd(loc('pr', 3))),
          ),
          new Branch(
            [
              new Pair(
                new PrimOp(new Op1(new OpIsTag(q('Data.Ordering', 'LT')), cmpStr(tupFst(loc('pr', 3)), tupSnd(loc('pr', 3))))),
                strAppend(loc('joined', 4), litS(':LT')),
              ),
            ],
            strAppend(loc('joined', 4), litS(':GE')),
          ),
        ),
      ),
    ),
  ),
);

// 8. Boxed Rc<Maybe> parameter (non-unboxed control case, kept alive across append)
const formatBoxedMaybe = new Tuple(
  'formatBoxedMaybe',
  new Typed(
    new Func([maybeStrTy, sTy], sTy),
    new Abs(
      [param('m', 0), param('other', 1)],
      new Let(
        new Just('txt'),
        2,
        new Branch(
          [
            new Pair(
              isJust(loc('m', 0)),
              strAppend(strAppend(litS('(Just '), showStr(justVal(loc('m', 0)))), litS(')')),
            ),
          ],
          litS('Nothing'),
        ),
        new Branch(
          [
            new Pair(
              isJust(loc('m', 0)),
              new Branch(
                [new Pair(strEq(justVal(loc('m', 0)), loc('other', 1)), strAppend(loc('txt', 2), litS('=ok')))],
                strAppend(loc('txt', 2), litS('=no')),
              ),
            ),
          ],
          loc('txt', 2),
        ),
      ),
    ),
  ),
);

const bindings = [
  formatAndCheckMaybeAny,
  formatAndCompareMaybeStr,
  formatArraySliceStrings,
  formatEitherStr,
  formatEitherAny,
  formatPairStrInt,
  formatPairAny,
  formatBoxedMaybe,
];

let arities = emptyMap;
arities = insert(ordString)('Data_Maybe_Just')(new Func([anyTy], maybeAnyTy))(arities);
arities = insert(ordString)('Data_Maybe_Nothing')(maybeAnyTy)(arities);
arities = insert(ordString)('Data_Either_Left')(new Func([anyTy], eitherAnyTy))(arities);
arities = insert(ordString)('Data_Either_Right')(new Func([anyTy], eitherAnyTy))(arities);
arities = insert(ordString)('Data_Tuple_Tuple')(new Func([anyTy, anyTy], tupleAnyTy))(arities);
arities = insert(ordString)('Data_Ordering_LT')(ordTy)(arities);
arities = insert(ordString)('Data_Ordering_EQ')(ordTy)(arities);
arities = insert(ordString)('Data_Ordering_GT')(ordTy)(arities);
arities = insert(ordString)('Data_Show_showStringImpl')(new Func([sTy], sTy))(arities);
arities = insert(ordString)('Data_Show_showIntImpl')(new Func([iTy], sTy))(arities);
arities = insert(ordString)('Data_Show_showNumberImpl')(new Func([nTy], sTy))(arities);
arities = insert(ordString)('Data_Ord_ordStringImpl')(
  new Func([ordTy, ordTy, ordTy, sTy, sTy], ordTy),
)(arities);
arities = insert(ordString)('Data_Array_indexImpl')(
  new Func([new Func([anyTy], maybeAnyTy), maybeAnyTy, arrAny, iTy], maybeAnyTy),
)(arities);

const valueEnums = singletonSet(new Tuple('Data_Ordering', 'Ordering'));
const generated = codegenModuleWithValueEnums(valueEnums)(arities)(emptyMap)({ name: M, dataDecls: [], classDecls: [] })({
  name: M,
  imports: [],
  exports: bindings.map(b => b.value0),
  reExports: emptyMap,
  foreign: [],
  bindings: [{ recursive: false, bindings }],
  dataDecls: [],
});

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const rustHarness = `extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}]
mod perceus_ptr;

#[allow(non_snake_case)]
mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(crate::UnknownType),
    }
    impl Maybe {
        pub fn __purust_ctor_Nothing() -> std::rc::Rc<Maybe> { std::rc::Rc::new(Maybe::Nothing) }
        #[inline(always)]
        pub fn __purust_take(&mut self) -> Option<Self> { None }
    }
    pub fn Data_Maybe_Just(v: crate::UnknownType) -> std::rc::Rc<Maybe> {
        std::rc::Rc::new(Maybe::Just(v))
    }
    pub fn Data_Maybe_Nothing() -> std::rc::Rc<Maybe> {
        std::rc::Rc::new(Maybe::Nothing)
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Either {
    #[derive(Clone)]
    pub enum Either {
        Left(crate::UnknownType),
        Right(crate::UnknownType),
    }
    impl Either {
        #[inline(always)]
        pub fn __purust_take(&mut self) -> Option<Self> { None }
    }
    pub fn Data_Either_Left(v: crate::UnknownType) -> std::rc::Rc<Either> {
        std::rc::Rc::new(Either::Left(v))
    }
    pub fn Data_Either_Right(v: crate::UnknownType) -> std::rc::Rc<Either> {
        std::rc::Rc::new(Either::Right(v))
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Tuple {
    #[derive(Clone)]
    pub enum Tuple {
        Tuple(crate::UnknownType, crate::UnknownType),
    }
    impl Tuple {
        #[inline(always)]
        pub fn __purust_take(&mut self) -> Option<Self> { None }
    }
    pub fn Data_Tuple_Tuple(a: crate::UnknownType, b: crate::UnknownType) -> std::rc::Rc<Tuple> {
        std::rc::Rc::new(Tuple::Tuple(a, b))
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Ordering {
    #[derive(Clone, Copy, PartialEq, Eq, Debug)]
    pub enum Ordering { LT, EQ, GT }
}
#[allow(non_snake_case)]
mod Purs_Data_Array {
    pub fn Data_Array_indexImpl(
        just: purust_core::Func1<crate::UnknownType, std::rc::Rc<crate::Purs_Data_Maybe::Maybe>>,
        nothing: std::rc::Rc<crate::Purs_Data_Maybe::Maybe>,
        arr: crate::UnknownType,
        idx: i64,
    ) -> std::rc::Rc<crate::Purs_Data_Maybe::Maybe> {
        match arr.array_get_opt(idx) {
            Some(v) => just.invoke(v),
            None => nothing,
        }
    }
}
#[allow(non_snake_case)]
mod Purs_Data_Show {
    pub fn Data_Show_showStringImpl(s: purust_core::PursString) -> purust_core::PursString {
        let mut buf = String::with_capacity(s.len() + 2);
        purust_core::purust_show_string_into(&mut buf, s.as_str());
        purust_core::PursString::from_std_string(buf)
    }
}
use Purs_Data_Maybe::*;
use Purs_Data_Either::*;
use Purs_Data_Tuple::*;
use Purs_Data_Ordering::*;
use Purs_Data_Array::*;
use Purs_Data_Show::*;

${generated}

fn ps(s: &str) -> purust_core::PursString {
    purust_core::PursString::from_str_slice(s)
}

fn main() {
    // 1. UnboxedMaybe Any (Option<Value>)
    let arr1 = mk_array(vec![
        mk_shared_string("alpha".to_string()),
        mk_shared_string("beta\\"x".to_string()),
    ]);
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCheckMaybeAny(arr1.clone(), 0, ps("alpha")).as_str(),
        "OK",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCheckMaybeAny(arr1.clone(), 1, ps("alpha")).as_str(),
        "(Just \\"beta\\\\\\"x\\") != (Just \\"alpha\\")",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCheckMaybeAny(arr1, 9, ps("alpha")).as_str(),
        "Nothing != (Just \\"alpha\\")",
    );

    // 2. UnboxedMaybe String (Option<PursString>) + ordStringImpl
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCompareMaybeStr(1, ps("apple"), ps("banana")).as_str(),
        "Just \\"apple\\":LT",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCompareMaybeStr(1, ps("hi\\"q"), ps("hi\\"q")).as_str(),
        "Just \\"hi\\\\\\"q\\":EQ",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCompareMaybeStr(1, ps("zeta"), ps("alpha")).as_str(),
        "Just \\"zeta\\":GT",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatAndCompareMaybeStr(0, ps("unused"), ps("alpha")).as_str(),
        "Nothing",
    );

    // 3. UnboxedMaybeRef (Option<&Value> in boxed array slice loop)
    let arr3 = mk_array(vec![
        mk_shared_string("first".to_string()),
        mk_shared_string("skipme".to_string()),
        mk_shared_string("sec\\"ond".to_string()),
    ]);
    assert_eq!(
        UnboxedCtorStringBorrows_formatArraySliceStrings(arr3, 3, ps("skipme")).as_str(),
        "[\\"sec\\\\\\"ond\\"][\\"first\\"]",
    );

    // 4. UnboxedEither String String (Result<PursString, PursString>)
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherStr(0, ps("err"), ps("ok"), ps("err")).as_str(),
        "(Left \\"err\\")=hit",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherStr(0, ps("err"), ps("ok"), ps("other")).as_str(),
        "(Left \\"err\\")=miss",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherStr(1, ps("err"), ps("ok"), ps("ok")).as_str(),
        "(Right \\"ok\\")=hit",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherStr(1, ps("err"), ps("ok"), ps("miss")).as_str(),
        "(Right \\"ok\\")=miss",
    );

    // 5. UnboxedEither Any Any (Result<Value, Value>) + ordStringImpl
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherAny(0, mk_shared_string("left".to_string()), mk_shared_string("right".to_string()), ps("left")).as_str(),
        "L:\\"left\\"!eq",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatEitherAny(1, mk_shared_string("left".to_string()), mk_shared_string("right".to_string()), ps("other")).as_str(),
        "R:\\"right\\"!ne",
    );

    // 6. UnboxedTuple (String, Int) with Number edge cases (-0.0, NaN, finite)
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairStrInt(ps("k"), 42, 1.5).as_str(),
        "(\\"k\\",42,1.5)",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairStrInt(ps("negz"), -7, -0.0).as_str(),
        "(\\"negz\\",-7,0.0)",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairStrInt(ps("neginf"), 1, 1.0_f64 / -0.0_f64).as_str(),
        "(\\"neginf\\",1,-Infinity)",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairStrInt(ps("inf"), 2, f64::INFINITY).as_str(),
        "(\\"inf\\",2,Infinity)",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairStrInt(ps("nan"), 0, f64::NAN).as_str(),
        "(\\"nan\\",0,NaN)",
    );

    // 7. UnboxedTuple (Any, Any) + ordStringImpl
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairAny(
            1,
            mk_shared_string("alpha".to_string()),
            mk_shared_string("beta".to_string()),
        ).as_str(),
        "\\"alpha\\"/\\"beta\\":LT",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatPairAny(
            0,
            mk_shared_string("alpha".to_string()),
            mk_shared_string("zeta".to_string()),
        ).as_str(),
        "\\"zeta\\"/\\"alpha\\":GE",
    );

    // 8. Boxed Rc<Maybe> control case
    assert_eq!(
        UnboxedCtorStringBorrows_formatBoxedMaybe(Data_Maybe_Just(mk_shared_string("boxed".to_string())), ps("boxed")).as_str(),
        "(Just \\"boxed\\")=ok",
    );
    assert_eq!(
        UnboxedCtorStringBorrows_formatBoxedMaybe(Data_Maybe_Nothing(), ps("boxed")).as_str(),
        "Nothing",
    );
}
`;

test('unboxed Maybe/Either/Tuple string borrows emit native Option/Result/tuple matches in Rc and Arc modes', () => {
  // Confirm every unboxed representation emits native Rust Option/Result/tuple borrows.
  assert.ok(
    generated.includes('match &purs_local_3 { std::option::Option::Some(ref __f) => __f.unwrap_string_ref()'),
    `expected UnboxedMaybe Any borrow in generated Rust:\n${generated}`,
  );
  assert.ok(
    generated.includes('match &purs_local_3 { std::option::Option::Some(ref __f) => __f.as_str()'),
    `expected UnboxedMaybe String borrow in generated Rust:\n${generated}`,
  );
  assert.ok(
    generated.includes('match purs_local_6 { std::option::Option::Some(__f) => __f.unwrap_string_ref()'),
    `expected UnboxedMaybeRef borrow in generated Rust:\n${generated}`,
  );
  assert.ok(
    generated.includes('match &purs_local_4 { std::result::Result::Err(ref __f) => __f.as_str()') &&
      generated.includes('match &purs_local_4 { std::result::Result::Ok(ref __f) => __f.as_str()'),
    `expected UnboxedEither String borrows in generated Rust:\n${generated}`,
  );
  assert.ok(
    generated.includes('match &purs_local_4 { std::result::Result::Err(ref __f) => __f.unwrap_string_ref()') &&
      generated.includes('match &purs_local_4 { std::result::Result::Ok(ref __f) => __f.unwrap_string_ref()'),
    `expected UnboxedEither Any borrows in generated Rust:\n${generated}`,
  );
  assert.ok(
    generated.includes('(purs_local_3).0.as_str()') && generated.includes('(purs_local_3).0.unwrap_string_ref()'),
    `expected UnboxedTuple borrows in generated Rust:\n${generated}`,
  );
  assert.ok(
    !generated.includes('compile_error!'),
    `unexpected compile_error! in generated Rust:\n${generated}`,
  );

  const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-ctor-str-'));
  try {
    const source = join(dir, 'test.rs');
    const binary = join(dir, 'test');
    for (const threaded of [false, true]) {
      const prelude = codegenPrelude(emptySet);
      writeFileSync(
        source,
        (threaded ? threadedPrelude(prelude) : prelude) + '\n' + (threaded ? threadedRust(rustHarness) : rustHarness),
      );
      const flags = threaded ? ['--cfg', 'feature="threaded"'] : [];
      for (const [command, args] of [['rustc', ['--edition=2021', ...flags, source, '-o', binary]], [binary, []]]) {
        const result = spawnSync(command, args, { encoding: 'utf8', timeout: 30000 });
        assert.equal(result.status, 0, `${command} (threaded=${threaded}): ${result.error ?? ''}\n${result.stdout}\n${result.stderr}`);
      }
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
