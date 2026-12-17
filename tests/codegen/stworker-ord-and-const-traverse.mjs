// Regression tests for:
// 1. STWorkerAnalysis recognizing pure primitive Data.Ord.ord*Impl calls (min/max/compare)
//    so STArray worker loops specialize to unboxed slices/Vecs.
// 2. EmitConstTraverse resolving outer Let-bound pure Apply/Applicative dictionaries
//    shared across branches (and respecting variable shadowing).
import assert from 'node:assert/strict';
import test from 'node:test';
import { fromFoldable as mapFromFoldable, empty as emptyMap, lookup as mapLookup } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable, empty as emptySet, singleton as setSingleton } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as TyArray, Boolean as TyBool, Func, Int,
  LitInt, LitRecord, Prop, Qualified, SumType, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, Accessor, App, Branch, CtorSaturated, EffectBind, EffectDefer, EffectPure,
  GetProp, Let, Lit, Local, Op1, Op2, OpAdd, OpIntNum, OpIsTag, Pair, PrimOp, Typed,
  UncurriedEffectApp, Var,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { analyzeSTWorkerGroup } from '../../output/Purust.CodeGen.Array.STWorkerAnalysis/index.js';
import { codegenExpr_ } from '../../output/Purust.CodeGen.Expr/index.js';
import { emptyReuseContext } from '../../output/Purust.CodeGen.ReuseContextOps/index.js';

const qVar = (mod, name) => new Var(new Qualified(new Just(mod), name));
const ordCtor = (name) =>
  new CtorSaturated(
    new Qualified(new Just('Data.Ordering'), name),
    SumType.value,
    'Ordering',
    name,
    [],
  );

const ordAdt = new ADT('Ordering', ['Data', 'Ordering', 'Ordering'], []);
const stArrIntTy = new ADT('STArray', ['Data', 'Array', 'ST', 'STArray'], [Any.value, Int.value]);

test('STWorkerAnalysis specializes STArray workers using Data.Ord.ordIntImpl (min/max)', () => {
  const idx = new Local(new Just('idx'), 0);
  const a = new Local(new Just('a'), 1);
  const b = new Local(new Just('b'), 2);
  const arr = new Local(new Just('arr'), 3);
  const cmp = new Local(new Just('cmp'), 4);

  const ordCall = new Typed(
    ordAdt,
    new App(qVar('Data.Ord', 'ordIntImpl'), [ordCtor('LT'), ordCtor('EQ'), ordCtor('GT'), a, b]),
  );
  const minExpr = new Let(
    new Just('cmp'),
    4,
    ordCall,
    new Branch(
      [new Pair(new PrimOp(new Op1(new OpIsTag(new Qualified(new Just('Data.Ordering'), 'LT')), cmp)), a)],
      b,
    ),
  );
  const pokeBody = new EffectDefer(
    new EffectBind(
      new Just('_'),
      5,
      new UncurriedEffectApp(qVar('Data.Array.ST', 'pokeImpl'), [idx, minExpr, arr]),
      new EffectPure(new Lit(new LitInt(0))),
    ),
  );

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Maybe_Just', new Func([Any.value], Any.value)),
    new Tuple('Data_Maybe_Nothing', Any.value),
    new Tuple('Data_Ord_ordIntImpl', new Func([Any.value, Any.value, Any.value, Int.value, Int.value], ordAdt)),
  ]);

  const specs = analyzeSTWorkerGroup(emptyMap)('Test_STOrd')(arities)(emptyMap)(emptyMap)(emptyMap)(emptyMap)([
    {
      name: 'pokeMin',
      workerName: 'pokeMin__st',
      captures: [],
      params: ['idx', 'a', 'b', 'arr'],
      argTypes: [Int.value, Int.value, Int.value, stArrIntTy],
      outerBound: emptyMap,
      body: pokeBody,
    },
  ]);

  const spec = mapLookup(ordString)('pokeMin')(specs);
  assert.ok(spec instanceof Just, 'expected STWorkerSpec to be inferred despite Data_Ord_ordIntImpl');
  assert.equal(spec.value0.stParams.length, 1);
  assert.equal(spec.value0.stParams[0].paramIdx, 3);
  assert.equal(spec.value0.stParams[0].readOnly, false);
});

test('EmitConstTraverse fuses traversableArray.traverse when Apply dict is bound in an outer Let', () => {
  const flag = new Local(new Just('flag'), 0);
  const xs = new Local(new Just('xs'), 1);
  const apDict = new Local(new Just('apDict'), 2);
  const x0 = new Local(new Just('x'), 3);
  const y0 = new Local(new Just('y'), 4);
  const elA = new Local(new Just('el'), 5);
  const elB = new Local(new Just('el'), 6);

  const apRecord = new Lit(
    new LitRecord([
      new Prop(
        'apply',
        new Abs(
          [new Tuple(new Just('x'), 3), new Tuple(new Just('y'), 4)],
          new PrimOp(new Op2(new OpIntNum(OpAdd.value), x0, y0)),
        ),
      ),
      new Prop(
        'Functor0',
        new Abs([new Tuple(Nothing.value, 10)], qVar('Bench', 'functorConst')),
      ),
    ]),
  );

  const mkTraverseCall = (stepFn) =>
    new App(
      new Accessor(qVar('Data.Traversable', 'traversableArray'), new GetProp('traverse')),
      [
        new Lit(
          new LitRecord([
            new Prop('pure', new Abs([new Tuple(Nothing.value, 11)], new Lit(new LitInt(0)))),
            new Prop('Apply0', new Abs([new Tuple(Nothing.value, 12)], apDict)),
          ]),
        ),
        stepFn,
        xs,
      ],
    );

  const body = new Let(
    new Just('apDict'),
    2,
    apRecord,
    new Branch(
      [
        new Pair(
          flag,
          mkTraverseCall(new Abs([new Tuple(new Just('el'), 5)], elA)),
        ),
      ],
      mkTraverseCall(
        new Abs(
          [new Tuple(new Just('el'), 6)],
          new PrimOp(new Op2(new OpIntNum(OpAdd.value), elB, new Lit(new LitInt(1)))),
        ),
      ),
    ),
  );

  const arities = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Traversable_traversableArray', Any.value),
    new Tuple('Bench_functorConst', Any.value),
  ]);
  const bound = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('flag', TyBool.value),
    new Tuple('xs', new TyArray(Int.value)),
  ]);
  const ctx = { ...emptyReuseContext, phantomFunctors: setSingleton('Bench_functorConst') };

  const rust = codegenExpr_(emptyMap)(emptyMap)('Test_ConstTrav')(emptySet)(ctx)(Nothing.value)(arities)(emptyMap)(bound)(emptySet)(false)(body);
  assert.doesNotMatch(rust, /Data_Traversable_traversableArray/, 'expected both Const-applicative traverses to fuse');
  assert.doesNotMatch(rust, /let mut apDict\b/, 'expected dead hoisted Apply dictionary Let to be omitted');
  assert.match(rust, /__ct_acc/, 'expected direct associative accumulator loop');
});
