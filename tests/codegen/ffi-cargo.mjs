import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { test } from 'node:test';
import * as Map from '../../output/Data.Map/index.js';
import { Just, Nothing } from '../../output/Data.Maybe/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { parseCargoToml, renderCargoDepLine } from '../../output/Purust.Cargo.Toml/index.js';
import {
  checkLegacyCargoSidecar,
  emptyCargoCatalog,
  loadCargoCatalog,
  renderCrateWorkspaceDeps,
  resolveWorkspaceCargo,
  scanRustExternalCrates,
  stdlibCargoDeps,
} from '../../output/Purust.Cargo.Deps/index.js';

const unwrapRight = res => {
  assert.equal(res.constructor.name, 'Right', `Expected Right, got Left: ${res.value0}`);
  return res.value0;
};

const unwrapLeft = res => {
  assert.equal(res.constructor.name, 'Left', `Expected Left, got Right`);
  return res.value0;
};

const mapLookup = (m, k) => {
  const res = Map.lookup(ordString)(k)(m);
  return res.constructor.name === 'Just' ? res.value0 : undefined;
};

test('Cargo.toml parser handles strings, inline tables, subtables, workspace inheritance, path rebasing, and patches', () => {
  const toml = `
# Project Cargo.toml
[package]
name = "demo"
version = "0.1.0"
description = """
multi-line [description] with {braces}
"""

[workspace.dependencies]
shared-crate = { version = "1.2.3", features = ["base"] }

[dependencies]
serde_json = "=1.0.150"
lapin = {
  version = "=4.11.0",
  default-features = false,
  features = [
    "tokio",
  ],
}
local_helper = { path = "../helpers/local_helper" }
shared-crate = { workspace = true, features = ["extra"] }
my_alias = { package = "real-crate", version = "2.0" }

[dependencies.xxhash-rust]
version = "=0.8.15"
default-features = false
features = ["xxh64"]

[dev-dependencies]
ignored_dev_crate = "0.1.0"

[patch.crates-io]
patched_dep = { path = "./vendor/patched_dep" }
`;

  const manifest = unwrapRight(parseCargoToml('Cargo.toml')('/work/project')(toml));
  assert.equal(renderCargoDepLine(mapLookup(manifest.dependencies, 'serde_json')), 'serde_json = "=1.0.150"');
  assert.equal(
    renderCargoDepLine(mapLookup(manifest.dependencies, 'lapin')),
    'lapin = { version = "=4.11.0", default-features = false, features = ["tokio"] }',
  );
  assert.equal(
    renderCargoDepLine(mapLookup(manifest.dependencies, 'local_helper')),
    'local_helper = { path = "/work/helpers/local_helper" }',
  );
  assert.equal(
    renderCargoDepLine(mapLookup(manifest.dependencies, 'shared_crate')),
    'shared-crate = { version = "1.2.3", features = ["base", "extra"] }',
  );
  assert.equal(
    renderCargoDepLine(mapLookup(manifest.dependencies, 'my_alias')),
    'my_alias = { package = "real-crate", version = "2.0" }',
  );
  assert.equal(
    renderCargoDepLine(mapLookup(manifest.dependencies, 'xxhash_rust')),
    'xxhash-rust = { version = "=0.8.15", default-features = false, features = ["xxh64"] }',
  );
  assert.equal(mapLookup(manifest.dependencies, 'ignored_dev_crate'), undefined);
  assert.equal(manifest.patchSections.length, 1);
  assert.match(manifest.patchSections[0], /patched_dep = \{ path = "\/work\/project\/vendor\/patched_dep" \}/);
});

test('Cargo.toml parser rejects reserved workspace names, colliding keys, and malformed TOML', () => {
  for (const name of ['purust_core', 'purust-core', 'perceus-ptr', 'perceus_ptr', 'purs_example', 'Purs_Example']) {
    const err = unwrapLeft(parseCargoToml('Cargo.toml')('/work')(`[dependencies]\n${name} = "1.0"\n`));
    assert.match(err, /Reserved purust workspace dependency/);
  }
  const collision = unwrapLeft(parseCargoToml('Cargo.toml')('/work')('[dependencies]\nsome-crate = "1.0"\nsome_crate = "1.0"\n'));
  assert.match(collision, /Colliding Cargo dependencies/);

  const unclosed = unwrapLeft(parseCargoToml('Cargo.toml')('/work')('[dependencies]\nfoo = { version = "1.0"\n'));
  assert.match(unclosed, /unclosed/i);

  const badBool = unwrapLeft(parseCargoToml('Cargo.toml')('/work')('[dependencies]\nfoo = { version = "1.0", default-features = "nope" }\n'));
  assert.match(badBool, /Expected boolean/);
});

test('scanRustExternalCrates detects external crates while ignoring comments, strings, builtins, primitives, locals, and imported leaves', () => {
  const rs = `
// use fake_in_comment::Thing;
/* nested /* fake_block::Item */ */
use tokio::sync::{mpsc, oneshot, Notify};
use tokio_postgres::{Client, Config};
use serde_json::{self, Value as JsonValue};
use ::bytes::BytesMut;
use {futures_util::StreamExt, lapin::types};
use Purs_Data_Traversable as traversable;
extern crate ulid as my_ulid;

mod local_helper {
    pub fn run() {}
}

#[allow(clippy::too_many_arguments)]
#[derive(serde::Serialize)]
pub struct Wrapper(pub String);

pub fn rand() -> f64 {
    let s = "fake_in_string::Nope";
    let r = r#"fake_in_raw::Nope"#;
    let _ = (s, r, u32::MAX, f64::NAN, str::from_utf8(b"ok"), std::mem::size_of::<usize>());
    let _ = (mpsc::channel::<i32>, oneshot::channel::<()>);
    let _ = (local_helper::run(), types::FieldTable::default(), traversable::foo());
    let _ = (my_ulid::Ulid::new(), purust_core::Value::Unit, microtasks::run_main);
    let _ = (libc::getpid(), ryu_js::Buffer::new(), uuid::Uuid::new_v4());
    let _ = tokio::select! { _ = async {} => {} };
    rand::random()
}
`;
  const crates = scanRustExternalCrates(rs);
  assert.deepEqual(crates, [
    'bytes',
    'futures_util',
    'lapin',
    'libc',
    'rand',
    'ryu_js',
    'serde',
    'serde_json',
    'tokio',
    'tokio_postgres',
    'ulid',
    'uuid',
  ]);
});

test('resolveWorkspaceCargo uses built-in stdlib catalog, respects user overrides, unions tokio features, and reports missing crates', () => {
  // 1. Zero-config stdlib resolution
  const stdResolved = unwrapRight(resolveWorkspaceCargo(emptyCargoCatalog)(true)([
    { modKey: 'Data_UUID', ffiPath: new Just('src/Data/UUID.rs'), crates: ['uuid'] },
    { modKey: 'Effect_Aff', ffiPath: new Just('src/Effect/Aff.rs'), crates: ['tokio'] },
  ]));
  assert.match(stdResolved.workspaceDepsToml, /tokio = \{ version = "1\.53\.1", features = \["rt-multi-thread", "time", "sync", "macros", "net", "io-util"\] \}/);
  assert.match(stdResolved.workspaceDepsToml, /uuid = \{ version = "1\.26\.1", features = \["v3", "v4", "v5"\] \}/);
  assert.equal(renderCrateWorkspaceDeps(stdResolved.cargoKeyByIdent)(['uuid']), 'uuid = { workspace = true }\n');

  // 2. User override + tokio feature union
  const userManifest = unwrapRight(parseCargoToml('Cargo.toml')('/work')(`
[dependencies]
tokio = { version = "=1.54.1", features = ["fs"] }
uuid = "=1.29.3"
serde_json = "=1.0.150"
`));
  const userCatalog = {
    manifestPath: new Just('/work/Cargo.toml'),
    lockPath: Nothing.value,
    userDeps: userManifest.dependencies,
    stdlibDeps: stdlibCargoDeps,
    patchSections: [],
  };
  const overrideResolved = unwrapRight(resolveWorkspaceCargo(userCatalog)(true)([
    { modKey: 'App', ffiPath: new Just('src/App.rs'), crates: ['serde_json', 'tokio', 'uuid'] },
  ]));
  assert.match(overrideResolved.workspaceDepsToml, /serde_json = "=1\.0\.150"/);
  assert.match(overrideResolved.workspaceDepsToml, /uuid = "=1\.29\.3"/);
  assert.match(overrideResolved.workspaceDepsToml, /tokio = \{ version = "=1\.54\.1", features = \["fs", "rt-multi-thread", "time", "sync", "macros", "net", "io-util"\] \}/);

  // 3. Missing dependency diagnostic
  const missingErr = unwrapLeft(resolveWorkspaceCargo(emptyCargoCatalog)(false)([
    { modKey: 'My_Client', ffiPath: new Just('src/My/Client.rs'), crates: ['tokio_postgres'] },
  ]));
  assert.match(missingErr, /Missing Cargo dependency `tokio_postgres` \(or `tokio-postgres`\) referenced by src\/My\/Client\.rs/);
  assert.match(missingErr, /cargo add tokio-postgres/);
});

test('checkLegacyCargoSidecar rejects removed .rs.cargo.json files and loadCargoCatalog rejects missing --cargo-toml', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-cargo-deps-'));
  try {
    const ffi = join(dir, 'Legacy.rs');
    writeFileSync(ffi, 'pub fn ok() -> i64 { 1 }\n');
    unwrapRight(checkLegacyCargoSidecar(ffi)());

    writeFileSync(`${ffi}.cargo.json`, '{"schema":1,"dependencies":{}}');
    const legacyErr = unwrapLeft(checkLegacyCargoSidecar(ffi)());
    assert.match(legacyErr, /Legacy FFI Cargo manifest is no longer supported/);

    const missingManifest = unwrapLeft(loadCargoCatalog(new Just(join(dir, 'NoSuchCargo.toml')))());
    assert.match(missingManifest, /Cargo manifest not found/);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
