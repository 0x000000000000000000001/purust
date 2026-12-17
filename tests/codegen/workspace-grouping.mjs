// Unit tests for acyclic DAG crate grouping, Cargo dep conflict isolation,
// and zero-rewrite submodule source wrapping.
import assert from 'node:assert/strict';
import test from 'node:test';
import * as Map from '../../output/Data.Map/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import {
  partitionWorkspaceGroups,
  partitionWorkspaceGroupsFor,
  wrapGroupedModuleSource,
  crateRefFor,
} from '../../output/Purust.Workspace.Grouping/index.js';
import { renderCrateWorkspaceDeps } from '../../output/Purust.Cargo.Deps/index.js';
import { transitiveImports } from '../../output/Purust.Dependencies/index.js';
import { directRustDeps } from '../../output/Purust.Threading/index.js';
import * as Set_ from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';

const mapFrom = entries =>
  entries.reduce((acc, [k, v]) => Map.insert(ordString)(k)(v)(acc), Map.empty);

const mapLookup = (m, k) => {
  const res = Map.lookup(ordString)(k)(m);
  return res.value0;
};

const node = (deps = [], codeSize = 10_000) => ({
  deps,
  codeSize,
});

function assertAcyclic(nodesObj, plan) {
  const groups = plan.groupOrder;
  const gdeps = new globalThis.Map(groups.map(g => [g, new Set()]));
  for (const [m, n] of Object.entries(nodesObj)) {
    const mg = mapLookup(plan.modToGroup, m);
    assert.ok(mg, `module ${m} must be assigned to a group`);
    for (const d of n.deps) {
      const dg = mapLookup(plan.modToGroup, d);
      if (dg && dg !== mg) gdeps.get(mg).add(dg);
    }
  }
  // Kahn topological check
  const indeg = new globalThis.Map(groups.map(g => [g, gdeps.get(g).size]));
  const rdeps = new globalThis.Map(groups.map(g => [g, []]));
  for (const [g, ds] of gdeps.entries()) {
    for (const d of ds) rdeps.get(d).push(g);
  }
  const q = groups.filter(g => indeg.get(g) === 0);
  let visited = 0;
  while (q.length > 0) {
    const u = q.shift();
    visited++;
    for (const v of rdeps.get(u)) {
      indeg.set(v, indeg.get(v) - 1);
      if (indeg.get(v) === 0) q.push(v);
    }
  }
  assert.equal(visited, groups.length, 'grouped crate DAG must be acyclic');
}

test('keeps main module solo and produces acyclic star-split groups', () => {
  // Build a star graph: Hub (level 1, 20 KB) -> 10 heavy leaves (level 2, 150 KB each) -> Main (level 3)
  const nodesObj = { Hub: node([], 20_000) };
  const leaves = [];
  for (let i = 0; i < 10; i++) {
    const name = `Feat_Leaf_${i}`;
    leaves.push(name);
    nodesObj[name] = node(['Hub'], 150_000);
  }
  nodesObj.App_Main = node(leaves, 5_000);
  const nodesMap = mapFrom(Object.entries(nodesObj));
  const plan = partitionWorkspaceGroups('App_Main')(nodesMap);

  assertAcyclic(nodesObj, plan);
  assert.equal(mapLookup(plan.modToGroup, 'App_Main'), 'Purs_App_Main');
  // Star-splitting must split the 1.5 MB level-2 fanout into multiple parallel crates
  assert.ok(plan.groupOrder.length >= 4, `expected >= 4 groups, got ${plan.groupOrder.length}`);
  assert.equal(crateRefFor(plan.modToGroup)('App_Main'), 'Purs_App_Main');
  assert.match(crateRefFor(plan.modToGroup)('Hub'), /^purs_g\d+::Purs_Hub$/);
});

test('group crates share workspace dependencies cleanly and deduplicate crate keys', () => {
  const nodesObj = {
    A_One: node([], 10_000),
    A_Two: node([], 10_000),
    A_Same: node([], 10_000),
    Main: node(['A_One', 'A_Two', 'A_Same'], 1_000),
  };
  const plan = partitionWorkspaceGroups('Main')(mapFrom(Object.entries(nodesObj)));
  assertAcyclic(nodesObj, plan);
  const cargoKeyByIdent = mapFrom([
    ['uuid', 'uuid'],
    ['fancy_regex', 'fancy-regex'],
    ['tokio', 'tokio'],
  ]);
  const rendered = renderCrateWorkspaceDeps(cargoKeyByIdent)(['uuid', 'tokio', 'uuid', 'fancy_regex', 'tokio']);
  assert.equal(
    rendered,
    'fancy-regex = { workspace = true }\ntokio = { workspace = true }\nuuid = { workspace = true }\n',
    'group workspace dependencies must be sorted and deduplicated',
  );
});

test('wrapGroupedModuleSource preserves __purust_ffi body while injecting aliases and rewriting crate:: outside FFI', () => {
  const modToGroup = mapFrom([
    ['Data_Maybe', 'purs_g000'],
    ['Util_Router', 'purs_g001'],
    ['Util_Sibling', 'purs_g001'],
  ]);
  const raw = [
    '#! [allow(warnings)]',
    '#![allow(warnings)]',
    'use perceus_ptr::PerceusPtr;',
    'use purust_core::*;',
    'use Purs_Data_Maybe::*;',
    'pub fn router_val() -> crate::RouterHandle { crate::RouterHandle }',
    'mod __purust_ffi {',
    '    pub struct RouterHandle;',
    '    pub fn f(x: crate::UnknownType) -> Purs_Data_Maybe::Maybe { let _ = x; unimplemented!() }',
    '} // __purust_ffi_end',
    '',
    'pub fn Util_Router_bridge(x: crate::RouterHandle) -> crate::RouterHandle { x }',
  ].join('\n');

  const wrapped = wrapGroupedModuleSource('Util_Router')('purs_g001')(true)(['Data_Maybe', 'Util_Sibling'])(modToGroup)(raw);
  assert.ok(!wrapped.includes('#![allow(warnings)]'), 'inner crate attributes stripped from submodule');
  assert.ok(wrapped.includes('use self as Purs_Util_Router;'), 'self alias injected at module top');
  assert.ok(wrapped.includes('use purs_g000::Purs_Data_Maybe;'), 'cross-group alias injected');
  assert.ok(wrapped.includes('use crate::Purs_Util_Sibling;'), 'intra-group alias uses crate::');
  assert.ok(wrapped.includes('pub fn router_val() -> self::RouterHandle { self::RouterHandle }'), 'crate:: rewritten outside FFI');
  assert.ok(wrapped.includes('pub fn Util_Router_bridge(x: self::RouterHandle) -> self::RouterHandle'), 'crate:: rewritten after __purust_ffi_end');
  // Inside mod __purust_ffi: user `crate::UnknownType` preserved verbatim, and `super as Purs_Util_Router` + dep aliases injected!
  const ffiSection = wrapped.slice(wrapped.indexOf('mod __purust_ffi {'), wrapped.indexOf('} // __purust_ffi_end'));
  assert.ok(ffiSection.includes('use super as Purs_Util_Router;'), 'mod __purust_ffi gets super alias');
  assert.ok(ffiSection.includes('use purs_g000::Purs_Data_Maybe;'), 'mod __purust_ffi gets dep aliases');
  assert.ok(ffiSection.includes('x: crate::UnknownType'), 'user crate:: inside mod __purust_ffi stays untouched');
});

test('stratifies fanout tiers without mixing high/mid/low blast radii and isolates heavy hubs', () => {
  // 20 modules total:
  // - Core_Base: depended on by 18/20 modules (>= 45% -> tier 2)
  // - Shared_Util: depends on Core_Base, depended on by 6/20 modules (30% -> tier 1)
  // - Heavy_Hub: depends on Core_Base and Shared_Util, 800 KB (>= soloModBytes) -> solo crate
  // - 16 Leaf_* modules: low fanout (< 15% -> tier 0), some depend on Heavy_Hub and some on Core_Base
  const nodesObj = {
    Core_Base: node([], 20_000),
    Shared_Util: node(['Core_Base'], 25_000),
    Heavy_Hub: node(['Core_Base', 'Shared_Util'], 800_000),
  };
  const leaves = [];
  for (let i = 0; i < 16; i++) {
    const name = `Leaf_${i}`;
    leaves.push(name);
    const deps = i < 5 ? ['Heavy_Hub', 'Shared_Util', 'Core_Base'] : ['Core_Base'];
    nodesObj[name] = node(deps, 40_000 + i * 2_000);
  }
  nodesObj.App_Main = node(leaves, 5_000);
  const nodesMap = mapFrom(Object.entries(nodesObj));

  for (const devMode of [false, true]) {
    const plan = partitionWorkspaceGroupsFor(devMode)('App_Main')(nodesMap);
    assertAcyclic(nodesObj, plan);
    assert.equal(mapLookup(plan.modToGroup, 'App_Main'), 'Purs_App_Main');
    const coreGrp = mapLookup(plan.modToGroup, 'Core_Base');
    const sharedGrp = mapLookup(plan.modToGroup, 'Shared_Util');
    const heavyGrp = mapLookup(plan.modToGroup, 'Heavy_Hub');
    const leafGrp = mapLookup(plan.modToGroup, 'Leaf_0');
    assert.notEqual(coreGrp, sharedGrp, `devMode=${devMode}: tier 2 Core_Base must stay separate from tier 1 Shared_Util`);
    assert.notEqual(sharedGrp, leafGrp, `devMode=${devMode}: tier 1 Shared_Util must stay separate from tier 0 Leaf_0`);
    const heavyMembers = mapLookup(plan.groupMembers, heavyGrp);
    assert.deepEqual(heavyMembers, ['Heavy_Hub'], `devMode=${devMode}: 800 KB Heavy_Hub must stay solo`);
  }
});

test('bitset transitiveImports matches exact reachability across chains, diamonds, and 70+ vertices', () => {
  // Build > 64 vertices to exercise multi-word 32-bit/64-bit bitset paths cleanly.
  const setFrom = xs => Set_.fromFoldable(foldableArray)(ordString)(xs);
  const entries = [];
  for (let i = 0; i < 72; i++) {
    const deps = i === 0 ? [] : i % 7 === 0 ? [`M_${i - 1}`, `M_${i - 2}`] : [`M_${i - 1}`];
    entries.push([`M_${i}`, setFrom(deps)]);
  }
  const closed = transitiveImports(mapFrom(entries));
  const m71 = mapLookup(closed, 'M_71');
  const m0 = mapLookup(closed, 'M_0');
  assert.equal(Set_.size(m0), 0, 'leaf M_0 has empty transitive imports');
  assert.equal(Set_.size(m71), 71, 'chain head M_71 reaches all 71 upstream nodes across >64 bitset words');
  assert.ok(Set_.member(ordString)('M_0')(m71), 'M_71 transitively reaches M_0');
  assert.ok(!Set_.member(ordString)('M_71')(m71), 'non-cyclic vertex does not include itself');
});

test('wrapGroupedModuleSource never rewrites crate:: inside string literals, raw strings, lifetimes, or comments', () => {
  const modToGroup = mapFrom([['Mod_A', 'purs_g000']]);
  const rawSrc = [
    'use purust_core::*;',
    'pub fn f<\'a>(x: &\'a crate::UnknownType) -> crate::UnknownType {',
    '    // comment mentioning crate::UnknownType',
    '    /* block /* nested */ crate::Value */',
    '    let s1 = "crate::UnknownType and \\"crate::Value\\"";',
    '    let s2 = r#"use crate::*; crate::Foo"#;',
    '    let ch = \'c\';',
    '    let my_crate_ref = my_crate::keep_me();',
    '    let real_ref = crate::helper(x);',
    '    real_ref',
    '}',
  ].join('\n');
  const wrapped = wrapGroupedModuleSource('Mod_A')('purs_g000')(true)([])(modToGroup)(rawSrc);
  assert.ok(wrapped.includes('x: &\'a self::UnknownType) -> self::UnknownType'), 'rewrites crate:: types after lifetime');
  assert.ok(wrapped.includes('let real_ref = self::helper(x);'), 'rewrites real crate:: path');
  assert.ok(wrapped.includes('let s1 = "crate::UnknownType and \\"crate::Value\\"";'), 'preserves quoted string literal');
  assert.ok(wrapped.includes('let s2 = r#"use crate::*; crate::Foo"#;'), 'preserves raw string literal');
  assert.ok(wrapped.includes('// comment mentioning crate::UnknownType'), 'preserves line comment');
  assert.ok(wrapped.includes('/* block /* nested */ crate::Value */'), 'preserves nested block comment');
  assert.ok(wrapped.includes('my_crate::keep_me()'), 'preserves identifier suffix crate::');
});

test('directRustDeps respects word boundaries and skips use Purs_ import lines', () => {
  const allowed = ['Effect', 'Data_Array', 'Control_Extend'];
  const src = [
    'use Purs_Effect::*;',
    'pub fn tryEffect_helper(x: i64) -> i64 { let isEffect_flag = x; Data_Array_length(isEffect_flag) }',
  ].join('\n');
  assert.deepEqual(directRustDeps(allowed)(src), ['Data_Array']);
});
