import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import { ADT, Char, Func, Int, LitChar, LitString, String as StringType, Unit } from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { Lit, Typed } from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { adaptFfi } from '../../output/Purust.IdiomaticFfi/index.js';
import { showStringImpl, showCharImpl } from '../../../purust-prelude/src/Data/Show.js';

const samples = ['a\udc00\ud800\ud800\u{16805}\u{16a06}z\ue000\uffff', '\0' + '9',
  '\x01\x07\b\t\n\v\f\r\x7f"\\', '😀\ue000\ud800'];
const characters = ['\ud800', '\udc00', '\ue000', '\uffff', '\0', '\n', "'", '\\'];
const units = value => Array.from({ length: value.length }, (_, i) => value.charCodeAt(i));
const binding = (name, ty, value) => new Tuple(name, new Typed(ty, new Lit(value)));
const bindings = samples.flatMap((value, i) => [
  binding(`sample${i}`, StringType.value, new LitString(value)),
  binding(`shown${i}`, StringType.value, new LitString(showStringImpl(value))),
]);
characters.forEach((value, i) => bindings.push(
  binding(`char${i}`, Char.value, new LitChar(value)),
  binding(`shownChar${i}`, StringType.value, new LitString(showCharImpl(value))),
));
const generated = codegenModule(emptyMap)(emptyMap)(
  { name: 'Utf16Values', dataDecls: [], classDecls: [] },
)({ name: 'Utf16Values', bindings: [{ recursive: false, bindings }] });
const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const ffi = [
  '../../../purust-prelude/src/Data/Show.rs', '../../../purust-prelude/src/Data/Bounded.rs',
].map(path => readFileSync(new URL(path, import.meta.url), 'utf8')).join('\n');
const enumFfi = adaptFfi({
  modName: 'Data_Enum', modPrefix: 'Data_Enum_', threaded: false,
  valueEnums: emptyMap, fieldRenames: emptyMap, knownRecordShapes: emptySet, foreignDataNames: [],
})(mapFromFoldable(ordString)(foldableArray)([
  new Tuple('toCharCode', new Just(new Func([Char.value], Int.value))),
  new Tuple('fromCharCode', new Just(new Func([Int.value], Char.value))),
]))(readFileSync(new URL('../../../purust-enums/src/Data/Enum.rs', import.meta.url), 'utf8')).code;
const consoleFfi = adaptFfi({
  modName: 'Effect_Console', modPrefix: 'Effect_Console_', threaded: false,
  valueEnums: emptyMap, fieldRenames: emptyMap, knownRecordShapes: emptySet, foreignDataNames: [],
})(mapFromFoldable(ordString)(foldableArray)([
  new Tuple('log', new Just(new Func([StringType.value], new ADT('Effect', ['Effect', 'Effect'], [Unit.value])))),
]))(readFileSync(new URL('../../../purust-console/src/Effect/Console.rs', import.meta.url), 'utf8')).code;
const source = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
mod foreign { use super::*; ${ffi} mod enum_mod { use super::*; ${enumFfi} } pub use enum_mod::{Data_Enum_toCharCode, Data_Enum_fromCharCode}; ${consoleFfi} }
${generated}
fn main() {
    use foreign::*;
    ${samples.map((value, i) => `assert_eq!(purust_string_to_utf16(&Utf16Values_sample${i}()), vec![${units(value)}]);
    assert_eq!(Data_Show_showStringImpl(Utf16Values_sample${i}().into_std_string()), Utf16Values_shown${i}());`).join('\n')}
    ${characters.map((value, i) => `assert_eq!(Data_Enum_toCharCode(Utf16Values_char${i}()), ${value.charCodeAt(0)});
    assert_eq!(Data_Show_showCharImpl(Utf16Values_char${i}()), Utf16Values_shownChar${i}());`).join('\n')}
    for unit in 0u16..=u16::MAX {
        let character = Data_Enum_fromCharCode(unit as i64);
        assert_eq!(Data_Enum_toCharCode(character), unit as i64);
        if unit < u16::MAX { assert!(character < Data_Enum_fromCharCode(unit as i64 + 1)); }
    }
    assert_eq!(Data_Enum_toCharCode(Data_Bounded_bottomChar()), 0);
    assert_eq!(Data_Enum_toCharCode(Data_Bounded_topChar()), 65535);
    assert_eq!(Data_Enum_toCharCode(Data_Enum_fromCharCode(-1)), 65535);
    assert_eq!(Data_Enum_toCharCode(Data_Enum_fromCharCode(65536)), 0);
    assert_ne!(Utf16Values_char0(), Utf16Values_char2(), "surrogates never collide with PUA");
    let joined = purust_string_from_utf16(&[0xd83d]) + &purust_string_from_utf16(&[0xde00]);
    assert_eq!(purust_string_to_utf8_lossy(&joined), "😀");
    let native = "😀é\\u{e000}";
    assert_eq!(purust_string_to_utf8_lossy(&purust_string_from_utf8(native)), native);
    // PursString::from_utf16 and purust_string_{from,to}_utf16 round-trip across
    // empty, inline ASCII (<=15), heap ASCII (>=16), and non-ASCII/surrogate slices.
    let utf16_cases: &[&[u16]] = &[
        &[],
        &[b'x' as u16],
        &[b'a' as u16, b'b' as u16, b'c' as u16, b'd' as u16, b'e' as u16,
          b'f' as u16, b'g' as u16, b'h' as u16, b'i' as u16, b'j' as u16,
          b'k' as u16, b'l' as u16, b'm' as u16, b'n' as u16, b'o' as u16],
        &[b'a' as u16, b'b' as u16, b'c' as u16, b'd' as u16, b'e' as u16,
          b'f' as u16, b'g' as u16, b'h' as u16, b'i' as u16, b'j' as u16,
          b'k' as u16, b'l' as u16, b'm' as u16, b'n' as u16, b'o' as u16, b'p' as u16],
        &[b'a' as u16, 0x00e9, b'z' as u16],
        &[b'a' as u16, b'b' as u16, b'c' as u16, b'd' as u16, b'e' as u16,
          b'f' as u16, b'g' as u16, b'h' as u16, b'i' as u16, b'j' as u16,
          b'k' as u16, b'l' as u16, b'm' as u16, b'n' as u16, b'o' as u16,
          0xd83d, 0xde00, 0xd800, 0xdc00, 0xe000, 0xffff],
    ];
    for case in utf16_cases {
        let ps = PursString::from_utf16(case);
        let raw = purust_string_from_utf16(case);
        assert_eq!(ps.as_str(), raw.as_str());
        assert_eq!(purust_string_to_utf16(ps.as_str()), *case);
        assert_eq!(ps.cu_len(), case.len() as i64);
        assert_eq!(ps.is_ascii_fast(), case.iter().all(|&u| u < 0x80));
    }
    // Scoped concatenations can stay in a StackStr when CodeUnits.length
    // borrows the result. A supplementary character contributes two units.
    let mut buffer = StackStr::<64>::new();
    assert_eq!(buffer.cu_len(), 0_i64);
    buffer.push('x');
    assert_eq!(buffer.cu_len(), 1);
    let piece = purust_string_from_utf8("é😀\\u{ffff}");
    buffer.push_str(&piece);
    assert!(matches!(buffer, StackStr::Inline { .. }));
    assert_eq!(buffer.len(), 1 + piece.len());
    assert_eq!(buffer.cu_len(), 5);
    assert_eq!(StackStr::<4>::from_str_inline(buffer.as_str()).cu_len(), 5);
    buffer.push(purust_char_from_code_unit(0xd800));
    assert_eq!(buffer.cu_len(), 6);
    buffer.push_str(&piece.repeat(8));
    assert!(matches!(buffer, StackStr::Heap(_)));
    assert_eq!(buffer.cu_len(), 38);
    assert_eq!(buffer.cu_len(), buffer.to_purs_string().cu_len());
    buffer.clear();
    assert_eq!(buffer.cu_len(), 0);
    let action = Effect_Console_log(Utf16Values_sample3());
    action.unwrap_func1()(Value::Unit);
}
`;
const directory = mkdtempSync(join(tmpdir(), 'purust-utf16-values-'));
try {
  const path = join(directory, 'utf16-values.rs');
  const binary = join(directory, 'utf16-values');
  writeFileSync(path, source);
  const compile = spawnSync('rustc', ['--edition=2021', path, '-o', binary], { encoding: 'utf8' });
  assert.equal(compile.status, 0, `${compile.error ?? ''}\n${compile.stdout}\n${compile.stderr}`);
  const run = spawnSync(binary, [], { encoding: 'utf8' });
  assert.equal(run.status, 0, `${run.error ?? ''}\n${run.stdout}\n${run.stderr}`);
  assert.equal(run.stdout, Buffer.from(samples[3], 'utf8').toString('utf8') + '\n');
  assert.equal(run.stderr, '');
  console.log('UTF-16 literals, all Char units and order, Show, PUA separation and UTF-8 console boundaries passed.');
} finally {
  rmSync(directory, { recursive: true, force: true });
}
