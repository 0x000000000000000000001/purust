import assert from 'node:assert/strict';
import { codegenModule } from '../../output/Purust.CodeGen/index.js';
import { empty } from '../../output/Data.Map/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  Array as ArrayType,
  Boolean as BooleanType,
  Func,
  Int,
  LitInt,
  LitNumber,
  LitRecord,
  LitString,
  Number as NumberType,
  Prop,
  Record,
  Row,
  String as StringType,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs,
  Accessor,
  GetProp,
  Lit,
  Local,
  Op2,
  OpAdd,
  OpIntNum,
  OpNumberNum,
  PrimOp,
  Typed,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';

const int = Int.value;
const num = NumberType.value;
const bool = BooleanType.value;
const str = StringType.value;
const arrStr = new ArrayType(str);
const rec = fields => new Record(new Row(fields.map(([k, t]) => new Tuple(k, t)), Nothing.value));

const stateInt = rec([['nextId', int], ['items', arrStr], ['label', str]]);
const outInt = rec([['st', stateInt], ['expr', str]]);

const stateNum = rec([['score', num], ['active', bool], ['items', arrStr], ['note', str]]);
const outNum = rec([['st', stateNum], ['extra', num]]);

const local = (name, lvl) => new Local(new Just(name), lvl);
const param = (name, lvl) => new Tuple(new Just(name), lvl);
const get = (base, field) => new Accessor(base, new GetProp(field));

const st0 = new Typed(stateInt, local('st', 0));
const st1 = new Typed(stateNum, local('st', 0));

const bindings = [
  new Tuple(
    'nestedIntState',
    new Typed(
      new Func([stateInt], outInt),
      new Abs(
        [param('st', 0)],
        new Typed(
          outInt,
          new Lit(
            new LitRecord([
              new Prop(
                'st',
                new Typed(
                  stateInt,
                  new Lit(
                    new LitRecord([
                      new Prop('nextId', new PrimOp(new Op2(new OpIntNum(OpAdd.value), get(st0, 'nextId'), new Lit(new LitInt(1))))),
                      new Prop('items', get(st0, 'items')),
                      new Prop('label', get(st0, 'label')),
                    ]),
                  ),
                ),
              ),
              new Prop('expr', new Lit(new LitString('done'))),
            ]),
          ),
        ),
      ),
    ),
  ),
  new Tuple(
    'nestedNumberBoolState',
    new Typed(
      new Func([stateNum], outNum),
      new Abs(
        [param('st', 0)],
        new Typed(
          outNum,
          new Lit(
            new LitRecord([
              new Prop(
                'st',
                new Typed(
                  stateNum,
                  new Lit(
                    new LitRecord([
                      new Prop('score', new PrimOp(new Op2(new OpNumberNum(OpAdd.value), get(st1, 'score'), new Lit(new LitNumber(0.5))))),
                      new Prop('active', get(st1, 'active')),
                      new Prop('items', get(st1, 'items')),
                      new Prop('note', get(st1, 'note')),
                    ]),
                  ),
                ),
              ),
              new Prop('extra', get(st1, 'score')),
            ]),
          ),
        ),
      ),
    ),
  ),
];

const generated = codegenModule(empty)(empty)({ name: 'DeadRecordNestedLit', dataDecls: [], classDecls: [] })({
  name: 'DeadRecordNestedLit',
  bindings: [{ recursive: false, bindings }],
});

const bodies = new Map(
  generated.split(/^pub fn /m).slice(1).map(body => [body.match(/^DeadRecordNestedLit_(\w+)\(/)?.[1], body]),
);

for (const name of ['nestedIntState', 'nestedNumberBoolState']) {
  const body = bodies.get(name);
  assert.ok(body, `missing generated function ${name}`);
  // When an outer dead record literal detaches fields from _base and keeps
  // drop(_base) at the end, nested record literals must not move _base into
  // _base_1 (which caused rustc E0382 use-after-move).
  if (body.includes('drop(_base);')) {
    assert.doesNotMatch(body, /let mut _base_\d+\s*=\s*_base\s*;/, `${name} moved _base before drop(_base)`);
  }
}

console.log('Dead record nested literal liveness guard checked across Int, Number, Boolean, String, Array fields.');
