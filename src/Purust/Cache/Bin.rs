use purust_core::Value;
use rustc_hash::{FxHashMap, FxHashSet};
use sha2::{Digest, Sha256};
use std::fs::OpenOptions;
use std::io::{Read, Seek, SeekFrom, Write};
use std::path::Path;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex, OnceLock, RwLock};
use std::time::UNIX_EPOCH;

const CACHE_V1_MAGIC: &[u8] = b"PURUST-CACHE-V1\n";
const BIN_BLOB_MAGIC: &[u8] = b"PURUST-BINBLOB1\n";

struct TypeHashCacheInner {
    ptrs: FxHashMap<usize, (Value, i32)>,
    hashes: Vec<[u8; 32]>,
}

#[derive(Clone)]
pub struct TypeHashCache {
    inner: Arc<Mutex<TypeHashCacheInner>>,
}

struct BinWriterInner {
    buf: Vec<u8>,
    str_idx: FxHashMap<String, i32>,
    is_type_node: bool,
    parent: Option<Arc<Mutex<BinWriterInner>>>,
    hash_cache: Option<Arc<Mutex<TypeHashCacheInner>>>,

    type_ptrs: FxHashMap<usize, (Value, i32)>,
    type_bytes: FxHashMap<Vec<u8>, i32>,
    type_strs: Vec<String>,
    type_str_idx: FxHashMap<String, i32>,
    type_defs: Vec<u8>,
    type_count: i32,
    node_w: Option<Arc<Mutex<BinWriterInner>>>,
}

#[derive(Clone)]
pub struct BinWriter {
    inner: Arc<Mutex<BinWriterInner>>,
}

struct BinReaderInner {
    data: Vec<u8>,
    pos: usize,
    ok: bool,
    strings: Vec<String>,
    preset_strings: Option<Vec<String>>,
    type_count: usize,
    type_reader: Option<Arc<Mutex<BinReaderInner>>>,
}

#[derive(Clone)]
pub struct BinReader {
    inner: Arc<Mutex<BinReaderInner>>,
}

#[derive(Clone)]
pub struct BinBytes {
    ok: bool,
    data: Arc<Vec<u8>>,
}

struct LiveStateInner {
    impls: FxHashMap<String, FxHashMap<String, String>>,
    ifaces: FxHashMap<String, String>,
    hits: FxHashSet<String>,
}

#[derive(Clone)]
pub struct LiveState {
    frozen: Arc<AtomicBool>,
    inner: Arc<RwLock<LiveStateInner>>,
}

enum MemoSlotState {
    Loading,
    Ready(Value),
    Failed(String),
}

struct MemoSlot {
    state: Mutex<MemoSlotState>,
    cond: Condvar,
}

#[derive(Clone)]
pub struct ImplMemo {
    slots: Arc<Mutex<FxHashMap<String, Arc<MemoSlot>>>>,
}

fn append_uvarint(buf: &mut Vec<u8>, mut u: u64) {
    while u >= 0x80 {
        buf.push((u as u8) | 0x80);
        u >>= 7;
    }
    buf.push(u as u8);
}

fn read_uvarint(r: &mut BinReaderInner) -> u64 {
    if !r.ok || r.pos >= r.data.len() {
        r.ok = false;
        return 0;
    }
    let mut x: u64 = 0;
    let mut s: u32 = 0;
    for i in 0..10 {
        if r.pos + i >= r.data.len() {
            r.ok = false;
            return 0;
        }
        let b = r.data[r.pos + i];
        if b < 0x80 {
            if i == 9 && b > 1 {
                r.ok = false;
                return 0;
            }
            r.pos += i + 1;
            return x | ((b as u64) << s);
        }
        x |= ((b & 0x7f) as u64) << s;
        s += 7;
    }
    r.ok = false;
    0
}

fn sha256_bytes(data: &[u8]) -> [u8; 32] {
    let mut hasher = Sha256::new();
    hasher.update(data);
    hasher.finalize().into()
}

pub fn newWriter() -> BinWriter {
    BinWriter {
        inner: Arc::new(Mutex::new(BinWriterInner {
            buf: Vec::with_capacity(256),
            str_idx: FxHashMap::with_capacity_and_hasher(32, Default::default()),
            is_type_node: false,
            parent: None,
            hash_cache: None,
            type_ptrs: FxHashMap::default(),
            type_bytes: FxHashMap::default(),
            type_strs: Vec::new(),
            type_str_idx: FxHashMap::default(),
            type_defs: Vec::new(),
            type_count: 0,
            node_w: None,
        })),
    }
}

pub fn newTypeHashCache() -> TypeHashCache {
    TypeHashCache {
        inner: Arc::new(Mutex::new(TypeHashCacheInner {
            ptrs: FxHashMap::with_capacity_and_hasher(64, Default::default()),
            hashes: Vec::with_capacity(64),
        })),
    }
}

pub fn newHashWriter(cache: &TypeHashCache) -> BinWriter {
    BinWriter {
        inner: Arc::new(Mutex::new(BinWriterInner {
            buf: Vec::with_capacity(256),
            str_idx: FxHashMap::with_capacity_and_hasher(32, Default::default()),
            is_type_node: false,
            parent: None,
            hash_cache: Some(cache.inner.clone()),
            type_ptrs: FxHashMap::default(),
            type_bytes: FxHashMap::default(),
            type_strs: Vec::new(),
            type_str_idx: FxHashMap::default(),
            type_defs: Vec::new(),
            type_count: 0,
            node_w: None,
        })),
    }
}

pub fn writeU8(w: &BinWriter, v: i64) {
    w.inner.lock().unwrap().buf.push(v as u8);
}

pub fn writeVarInt(w: &BinWriter, v: i64) {
    let u = ((v << 1) ^ (v >> 63)) as u64;
    let mut g = w.inner.lock().unwrap();
    append_uvarint(&mut g.buf, u);
}

pub fn writeF64(w: &BinWriter, v: f64) {
    let mut g = w.inner.lock().unwrap();
    g.buf.extend_from_slice(&v.to_bits().to_le_bytes());
}

pub fn writeStr(w: &BinWriter, s: &str) {
    let mut g = w.inner.lock().unwrap();
    if g.is_type_node {
        let parent_arc = g.parent.clone().unwrap();
        let mut p = parent_arc.lock().unwrap();
        if p.hash_cache.is_some() {
            append_uvarint(&mut g.buf, s.len() as u64);
            g.buf.extend_from_slice(s.as_bytes());
            return;
        }
        let idx = if let Some(&i) = p.type_str_idx.get(s) {
            i
        } else {
            let i = p.type_strs.len() as i32;
            p.type_strs.push(s.to_owned());
            p.type_str_idx.insert(s.to_owned(), i);
            i
        };
        drop(p);
        append_uvarint(&mut g.buf, idx as u64);
        return;
    }
    if let Some(&idx) = g.str_idx.get(s) {
        append_uvarint(&mut g.buf, (idx as u64) << 1);
        return;
    }
    let idx = g.str_idx.len() as i32;
    g.str_idx.insert(s.to_owned(), idx);
    append_uvarint(&mut g.buf, ((s.len() as u64) << 1) | 1);
    g.buf.extend_from_slice(s.as_bytes());
}

pub fn writeTypeRef(w: &BinWriter, idx: i64) {
    let mut g = w.inner.lock().unwrap();
    let hc_opt = if let Some(ref hc) = g.hash_cache {
        Some(hc.clone())
    } else if let Some(ref parent_arc) = g.parent {
        parent_arc.lock().unwrap().hash_cache.clone()
    } else {
        None
    };
    if let Some(hc_arc) = hc_opt {
        let hc = hc_arc.lock().unwrap();
        if idx >= 0 && (idx as usize) < hc.hashes.len() {
            g.buf.extend_from_slice(&hc.hashes[idx as usize]);
        }
        return;
    }
    let u = ((idx << 1) ^ (idx >> 63)) as u64;
    append_uvarint(&mut g.buf, u);
}

pub fn lookupTypePtr(w: &BinWriter, ty: Value) -> i64 {
    let Some(ptr) = ty.ptr_identity() else {
        return -1;
    };
    let g = w.inner.lock().unwrap();
    if let Some(ref hc_arc) = g.hash_cache {
        let hc = hc_arc.lock().unwrap();
        return hc.ptrs.get(&ptr).map(|&(_, idx)| idx as i64).unwrap_or(-1);
    }
    g.type_ptrs.get(&ptr).map(|&(_, idx)| idx as i64).unwrap_or(-1)
}

pub fn beginTypeNode(w: &BinWriter) -> BinWriter {
    let mut g = w.inner.lock().unwrap();
    let node_arc = if let Some(ref nw) = g.node_w {
        nw.clone()
    } else {
        if g.hash_cache.is_none() {
            g.type_bytes.reserve(32);
            g.type_str_idx.reserve(32);
            g.type_defs.reserve(256);
        }
        let nw = Arc::new(Mutex::new(BinWriterInner {
            buf: Vec::with_capacity(64),
            str_idx: FxHashMap::default(),
            is_type_node: true,
            parent: Some(w.inner.clone()),
            hash_cache: None,
            type_ptrs: FxHashMap::default(),
            type_bytes: FxHashMap::default(),
            type_strs: Vec::new(),
            type_str_idx: FxHashMap::default(),
            type_defs: Vec::new(),
            type_count: 0,
            node_w: None,
        }));
        g.node_w = Some(nw.clone());
        nw
    };
    drop(g);
    node_arc.lock().unwrap().buf.clear();
    BinWriter { inner: node_arc }
}

pub fn commitTypeNode(w: &BinWriter, ty: Value) -> i64 {
    let ptr_opt = ty.ptr_identity();
    let mut g = w.inner.lock().unwrap();
    let node_arc = g.node_w.clone().unwrap();
    let raw = node_arc.lock().unwrap().buf.clone();
    if let Some(ref hc_arc) = g.hash_cache {
        let sum = sha256_bytes(&raw);
        let mut hc = hc_arc.lock().unwrap();
        let idx = hc.hashes.len() as i32;
        hc.hashes.push(sum);
        if let Some(ptr) = ptr_opt {
            hc.ptrs.insert(ptr, (ty, idx));
        }
        return idx as i64;
    }
    if let Some(&idx) = g.type_bytes.get(&raw) {
        if let Some(ptr) = ptr_opt {
            g.type_ptrs.insert(ptr, (ty, idx));
        }
        return idx as i64;
    }
    let idx = g.type_count;
    g.type_count += 1;
    g.type_defs.extend_from_slice(&raw);
    g.type_bytes.insert(raw, idx);
    if let Some(ptr) = ptr_opt {
        g.type_ptrs.insert(ptr, (ty, idx));
    }
    idx as i64
}

pub fn finishWriter(w: &BinWriter) -> BinBytes {
    let g = w.inner.lock().unwrap();
    if g.type_count == 0 {
        let mut out = Vec::with_capacity(1 + g.buf.len());
        out.push(0);
        out.extend_from_slice(&g.buf);
        return BinBytes {
            ok: true,
            data: Arc::new(out),
        };
    }
    let est = 16 + g.type_defs.len() + g.buf.len() + g.type_strs.len() * 12;
    let mut out = Vec::with_capacity(est);
    append_uvarint(&mut out, g.type_count as u64);
    append_uvarint(&mut out, g.type_strs.len() as u64);
    for s in &g.type_strs {
        append_uvarint(&mut out, s.len() as u64);
        out.extend_from_slice(s.as_bytes());
    }
    append_uvarint(&mut out, g.type_defs.len() as u64);
    out.extend_from_slice(&g.type_defs);
    out.extend_from_slice(&g.buf);
    BinBytes {
        ok: true,
        data: Arc::new(out),
    }
}

pub fn newReader(b: &BinBytes) -> BinReader {
    if !b.ok {
        return BinReader {
            inner: Arc::new(Mutex::new(BinReaderInner {
                data: Vec::new(),
                pos: 0,
                ok: false,
                strings: Vec::new(),
                preset_strings: None,
                type_count: 0,
                type_reader: None,
            })),
        };
    }
    let mut r = BinReaderInner {
        data: (*b.data).clone(),
        pos: 0,
        ok: true,
        strings: Vec::new(),
        preset_strings: None,
        type_count: 0,
        type_reader: None,
    };
    let tc = read_uvarint(&mut r);
    if !r.ok || tc == 0 {
        return BinReader {
            inner: Arc::new(Mutex::new(r)),
        };
    }
    let str_count = read_uvarint(&mut r);
    if !r.ok || str_count > (r.data.len() - r.pos) as u64 {
        r.ok = false;
        return BinReader {
            inner: Arc::new(Mutex::new(r)),
        };
    }
    let mut strs = Vec::with_capacity(str_count as usize);
    for _ in 0..(str_count as usize) {
        let slen = read_uvarint(&mut r);
        if !r.ok || slen > (r.data.len() - r.pos) as u64 {
            r.ok = false;
            return BinReader {
                inner: Arc::new(Mutex::new(r)),
            };
        }
        let end = r.pos + slen as usize;
        let s = String::from_utf8_lossy(&r.data[r.pos..end]).into_owned();
        r.pos = end;
        strs.push(s);
    }
    let defs_len = read_uvarint(&mut r);
    if !r.ok || defs_len > (r.data.len() - r.pos) as u64 {
        r.ok = false;
        return BinReader {
            inner: Arc::new(Mutex::new(r)),
        };
    }
    let defs_end = r.pos + defs_len as usize;
    r.type_count = tc as usize;
    r.type_reader = Some(Arc::new(Mutex::new(BinReaderInner {
        data: r.data[r.pos..defs_end].to_vec(),
        pos: 0,
        ok: true,
        strings: Vec::new(),
        preset_strings: Some(strs),
        type_count: 0,
        type_reader: None,
    })));
    r.pos = defs_end;
    BinReader {
        inner: Arc::new(Mutex::new(r)),
    }
}

pub fn readerTypeCount(r: &BinReader) -> i64 {
    let g = r.inner.lock().unwrap();
    if !g.ok {
        return 0;
    }
    g.type_count as i64
}

pub fn readerTypeStream(r: &BinReader) -> BinReader {
    let g = r.inner.lock().unwrap();
    if let Some(ref tr) = g.type_reader {
        return BinReader { inner: tr.clone() };
    }
    BinReader {
        inner: Arc::new(Mutex::new(BinReaderInner {
            data: Vec::new(),
            pos: 0,
            ok: false,
            strings: Vec::new(),
            preset_strings: None,
            type_count: 0,
            type_reader: None,
        })),
    }
}

pub fn checkTypeStreamEnd(r: &BinReader) {
    let mut g = r.inner.lock().unwrap();
    if !g.ok {
        return;
    }
    let bad = g.type_reader.as_ref().is_some_and(|tr_arc| {
        let tr = tr_arc.lock().unwrap();
        !tr.ok || tr.pos != tr.data.len()
    });
    if bad {
        g.ok = false;
    }
}

pub fn readU8(r: &BinReader) -> i64 {
    let mut g = r.inner.lock().unwrap();
    if !g.ok || g.pos >= g.data.len() {
        g.ok = false;
        return 0;
    }
    let v = g.data[g.pos];
    g.pos += 1;
    v as i64
}

pub fn readVarInt(r: &BinReader) -> i64 {
    let mut g = r.inner.lock().unwrap();
    let u = read_uvarint(&mut g);
    if !g.ok {
        return 0;
    }
    ((u >> 1) as i64) ^ -((u & 1) as i64)
}

pub fn readF64(r: &BinReader) -> f64 {
    let mut g = r.inner.lock().unwrap();
    if !g.ok || g.pos + 8 > g.data.len() {
        g.ok = false;
        return 0.0;
    }
    let mut arr = [0u8; 8];
    arr.copy_from_slice(&g.data[g.pos..g.pos + 8]);
    g.pos += 8;
    f64::from_bits(u64::from_le_bytes(arr))
}

pub fn readStr(r: &BinReader) -> String {
    let mut g = r.inner.lock().unwrap();
    if g.preset_strings.is_some() {
        let idx = read_uvarint(&mut g);
        let len = g.preset_strings.as_ref().unwrap().len();
        if !g.ok || idx >= len as u64 {
            g.ok = false;
            return String::new();
        }
        return g.preset_strings.as_ref().unwrap()[idx as usize].clone();
    }
    let code = read_uvarint(&mut g);
    if !g.ok {
        return String::new();
    }
    if (code & 1) == 0 {
        let idx = code >> 1;
        if idx >= g.strings.len() as u64 {
            g.ok = false;
            return String::new();
        }
        return g.strings[idx as usize].clone();
    }
    let slen = code >> 1;
    if slen > (g.data.len() - g.pos) as u64 {
        g.ok = false;
        return String::new();
    }
    let end = g.pos + slen as usize;
    let s = String::from_utf8_lossy(&g.data[g.pos..end]).into_owned();
    g.pos = end;
    g.strings.push(s.clone());
    s
}

pub fn readerOk(r: &BinReader) -> bool {
    r.inner.lock().unwrap().ok
}

pub fn readerAtEnd(r: &BinReader) -> bool {
    let g = r.inner.lock().unwrap();
    g.ok && g.pos == g.data.len()
}

pub fn failReader(r: &BinReader) {
    r.inner.lock().unwrap().ok = false;
}

pub fn binBytesOk(b: &BinBytes) -> bool {
    b.ok
}

fn valid_hex64(s: &str) -> bool {
    let b = s.as_bytes();
    if b.len() != 64 {
        return false;
    }
    b.iter().all(|&c| matches!(c, b'0'..=b'9' | b'a'..=b'f'))
}

fn cache_file_path(dir: &str, key: &str) -> Option<std::path::PathBuf> {
    if !valid_hex64(key) {
        return None;
    }
    Some(Path::new(dir).join("v1").join(format!("{key}.bin")))
}

static TMP_SEQ: AtomicU64 = AtomicU64::new(0);
static CREATED_DIRS: OnceLock<Mutex<FxHashSet<String>>> = OnceLock::new();

fn random_tmp_suffix() -> String {
    let pid = std::process::id();
    let seq = TMP_SEQ.fetch_add(1, Ordering::Relaxed) + 1;
    format!("{pid}.{seq:x}")
}

fn abs_dir_key(dir: &Path) -> String {
    if dir.is_absolute() {
        dir.to_string_lossy().into_owned()
    } else if let Ok(cwd) = std::env::current_dir() {
        cwd.join(dir).to_string_lossy().into_owned()
    } else {
        dir.to_string_lossy().into_owned()
    }
}

fn ensure_cache_dir(dir: &Path) -> std::io::Result<()> {
    let key = abs_dir_key(dir);
    let set = CREATED_DIRS.get_or_init(|| Mutex::new(FxHashSet::default()));
    {
        if set.lock().unwrap().contains(&key) {
            return Ok(());
        }
    }
    std::fs::create_dir_all(dir)?;
    set.lock().unwrap().insert(key);
    Ok(())
}

fn recreate_cache_dir(dir: &Path) -> std::io::Result<()> {
    let key = abs_dir_key(dir);
    let set = CREATED_DIRS.get_or_init(|| Mutex::new(FxHashSet::default()));
    set.lock().unwrap().remove(&key);
    std::fs::create_dir_all(dir)?;
    set.lock().unwrap().insert(key);
    Ok(())
}

pub fn saveCacheFile(
    dir: &str,
    key: &str,
    mod_name: &str,
    meta: &BinBytes,
    code: &BinBytes,
    impl_b: &BinBytes,
) -> bool {
    let Some(file) = cache_file_path(dir, key) else {
        return false;
    };
    if !meta.ok || !code.ok || !impl_b.ok {
        return false;
    }
    if mod_name.len() > 0xffff
        || meta.data.len() > 0x7fff_ffff
        || code.data.len() > 0x7fff_ffff
        || impl_b.data.len() > 0x7fff_ffff
    {
        return false;
    }
    if let Some(parent) = file.parent() {
        if ensure_cache_dir(parent).is_err() {
            return false;
        }
    }
    let meta_sum = sha256_bytes(&meta.data);
    let code_sum = sha256_bytes(&code.data);
    let impl_sum = sha256_bytes(&impl_b.data);

    let header_len = CACHE_V1_MAGIC.len() + 64 + 4 + mod_name.len() + 12 + 96;
    let mut buf = Vec::with_capacity(header_len + meta.data.len() + code.data.len() + impl_b.data.len());
    buf.extend_from_slice(CACHE_V1_MAGIC);
    buf.extend_from_slice(key.as_bytes());
    buf.extend_from_slice(&(mod_name.len() as u32).to_le_bytes());
    buf.extend_from_slice(mod_name.as_bytes());
    buf.extend_from_slice(&(meta.data.len() as u32).to_le_bytes());
    buf.extend_from_slice(&(code.data.len() as u32).to_le_bytes());
    buf.extend_from_slice(&(impl_b.data.len() as u32).to_le_bytes());
    buf.extend_from_slice(&meta_sum);
    buf.extend_from_slice(&code_sum);
    buf.extend_from_slice(&impl_sum);
    buf.extend_from_slice(&meta.data);
    buf.extend_from_slice(&code.data);
    buf.extend_from_slice(&impl_b.data);

    let tmp = file.with_extension(format!("bin.{}.tmp", random_tmp_suffix()));
    let mut f = match OpenOptions::new().write(true).create_new(true).open(&tmp) {
        Ok(f) => f,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            if let Some(parent) = file.parent() {
                if recreate_cache_dir(parent).is_err() {
                    return false;
                }
            }
            match OpenOptions::new().write(true).create_new(true).open(&tmp) {
                Ok(f) => f,
                Err(_) => return false,
            }
        }
        Err(_) => return false,
    };
    if f.write_all(&buf).is_err() {
        drop(f);
        let _ = std::fs::remove_file(&tmp);
        return false;
    }
    drop(f);
    if std::fs::rename(&tmp, &file).is_err() {
        let _ = std::fs::remove_file(&tmp);
        return false;
    }
    true
}

struct ParsedHeader {
    header_len: u64,
    meta_len: u64,
    code_len: u64,
    impl_len: u64,
    meta_sha: [u8; 32],
    code_sha: [u8; 32],
    impl_sha: [u8; 32],
}

fn read_and_check_header(f: &mut std::fs::File, key: &str, mod_name: &str) -> Option<ParsedHeader> {
    let info = f.metadata().ok()?;
    if !info.is_file() {
        return None;
    }
    let expected_header_len = (CACHE_V1_MAGIC.len() + 64 + 4 + mod_name.len() + 12 + 96) as u64;
    if info.len() < expected_header_len {
        return None;
    }
    let mut hdr = vec![0u8; expected_header_len as usize];
    f.read_exact(&mut hdr).ok()?;
    let mut off = 0;
    if &hdr[off..off + CACHE_V1_MAGIC.len()] != CACHE_V1_MAGIC {
        return None;
    }
    off += CACHE_V1_MAGIC.len();
    if &hdr[off..off + 64] != key.as_bytes() {
        return None;
    }
    off += 64;
    let name_len = u32::from_le_bytes(hdr[off..off + 4].try_into().ok()?) as usize;
    off += 4;
    if name_len != mod_name.len() || &hdr[off..off + name_len] != mod_name.as_bytes() {
        return None;
    }
    off += name_len;
    let meta_len = u32::from_le_bytes(hdr[off..off + 4].try_into().ok()?) as u64;
    let code_len = u32::from_le_bytes(hdr[off + 4..off + 8].try_into().ok()?) as u64;
    let impl_len = u32::from_le_bytes(hdr[off + 8..off + 12].try_into().ok()?) as u64;
    off += 12;
    let mut meta_sha = [0u8; 32];
    let mut code_sha = [0u8; 32];
    let mut impl_sha = [0u8; 32];
    meta_sha.copy_from_slice(&hdr[off..off + 32]);
    code_sha.copy_from_slice(&hdr[off + 32..off + 64]);
    impl_sha.copy_from_slice(&hdr[off + 64..off + 96]);
    if expected_header_len + meta_len + code_len + impl_len != info.len() {
        return None;
    }
    Some(ParsedHeader {
        header_len: expected_header_len,
        meta_len,
        code_len,
        impl_len,
        meta_sha,
        code_sha,
        impl_sha,
    })
}

fn bad_bytes() -> BinBytes {
    BinBytes {
        ok: false,
        data: Arc::new(Vec::new()),
    }
}

fn load_section(dir: &str, key: &str, mod_name: &str, which: u8) -> BinBytes {
    let Some(file) = cache_file_path(dir, key) else {
        return bad_bytes();
    };
    let Ok(mut f) = std::fs::File::open(&file) else {
        return bad_bytes();
    };
    let Some(h) = read_and_check_header(&mut f, key, mod_name) else {
        return bad_bytes();
    };
    let (offset, length, expected) = match which {
        0 => (h.header_len, h.meta_len, h.meta_sha),
        1 => (h.header_len + h.meta_len, h.code_len, h.code_sha),
        _ => (h.header_len + h.meta_len + h.code_len, h.impl_len, h.impl_sha),
    };
    if offset != h.header_len && f.seek(SeekFrom::Start(offset)).is_err() {
        return bad_bytes();
    }
    let mut buf = vec![0u8; length as usize];
    if f.read_exact(&mut buf).is_err() {
        return bad_bytes();
    }
    if sha256_bytes(&buf) != expected {
        return bad_bytes();
    }
    BinBytes {
        ok: true,
        data: Arc::new(buf),
    }
}

pub fn loadCacheMeta(dir: &str, key: &str, mod_name: &str) -> BinBytes {
    load_section(dir, key, mod_name, 0)
}

pub fn loadCacheCode(dir: &str, key: &str, mod_name: &str) -> BinBytes {
    load_section(dir, key, mod_name, 1)
}

pub fn loadCacheImpl(dir: &str, key: &str, mod_name: &str) -> BinBytes {
    load_section(dir, key, mod_name, 2)
}

pub fn removeCacheFile(dir: &str, key: &str) {
    if let Some(file) = cache_file_path(dir, key) {
        let _ = std::fs::remove_file(file);
    }
}

pub fn readBinFile(path: &str) -> BinBytes {
    let Ok(data) = std::fs::read(path) else {
        return bad_bytes();
    };
    let hdr_len = BIN_BLOB_MAGIC.len() + 32;
    if data.len() < hdr_len || &data[..BIN_BLOB_MAGIC.len()] != BIN_BLOB_MAGIC {
        return bad_bytes();
    }
    let payload = &data[hdr_len..];
    if sha256_bytes(payload) != data[BIN_BLOB_MAGIC.len()..hdr_len] {
        return bad_bytes();
    }
    BinBytes {
        ok: true,
        data: Arc::new(payload.to_vec()),
    }
}

pub fn writeBinFileAtomic(file: &str, b: &BinBytes) -> bool {
    if !b.ok {
        return false;
    }
    let path = Path::new(file);
    if let Some(parent) = path.parent() {
        if !parent.as_os_str().is_empty() && std::fs::create_dir_all(parent).is_err() {
            return false;
        }
    }
    let sum = sha256_bytes(&b.data);
    let mut buf = Vec::with_capacity(BIN_BLOB_MAGIC.len() + 32 + b.data.len());
    buf.extend_from_slice(BIN_BLOB_MAGIC);
    buf.extend_from_slice(&sum);
    buf.extend_from_slice(&b.data);
    let tmp = format!("{file}.{}.tmp", random_tmp_suffix());
    let mut f = match OpenOptions::new().write(true).create_new(true).open(&tmp) {
        Ok(f) => f,
        Err(_) => return false,
    };
    if f.write_all(&buf).is_err() {
        drop(f);
        let _ = std::fs::remove_file(&tmp);
        return false;
    }
    drop(f);
    if std::fs::rename(&tmp, path).is_err() {
        let _ = std::fs::remove_file(&tmp);
        return false;
    }
    true
}

pub fn fileMatchesSha256(path: &str, expected_hex: &str) -> bool {
    if !valid_hex64(expected_hex) {
        return false;
    }
    let Ok(info) = std::fs::symlink_metadata(path) else {
        return false;
    };
    if !info.is_file() {
        return false;
    }
    let Ok(data) = std::fs::read(path) else {
        return false;
    };
    hex::encode(sha256_bytes(&data)) == expected_hex
}

pub fn sha256Utf8(s: &str) -> String {
    hex::encode(sha256_bytes(s.as_bytes()))
}

pub fn sha256BinBytes(b: &BinBytes) -> String {
    if !b.ok {
        return String::new();
    }
    hex::encode(sha256_bytes(&b.data))
}

pub fn exeFingerprint() -> String {
    let Ok(mut exe) = std::env::current_exe() else {
        return String::new();
    };
    if let Ok(resolved) = std::fs::canonicalize(&exe) {
        exe = resolved;
    }
    let exe_str = exe.to_string_lossy().into_owned();
    let Ok(info) = std::fs::metadata(&exe) else {
        return exe_str;
    };
    let mtime_ns = info
        .modified()
        .ok()
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    format!("{exe_str}:{}:{mtime_ns}", info.len())
}

pub fn fileStamp(path: &str) -> String {
    let Ok(info) = std::fs::metadata(path) else {
        return String::new();
    };
    if !info.is_file() {
        return String::new();
    }
    let mtime_ns = info
        .modified()
        .ok()
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    format!("{}:{mtime_ns}", info.len())
}

pub fn newLiveState() -> LiveState {
    LiveState {
        frozen: Arc::new(AtomicBool::new(false)),
        inner: Arc::new(RwLock::new(LiveStateInner {
            impls: FxHashMap::with_capacity_and_hasher(256, Default::default()),
            ifaces: FxHashMap::with_capacity_and_hasher(256, Default::default()),
            hits: FxHashSet::with_capacity_and_hasher(256, Default::default()),
        })),
    }
}

pub fn freezeLiveState(st: &LiveState) {
    let _g = st.inner.write().unwrap();
    st.frozen.store(true, Ordering::Release);
}

pub fn setOwnerImplHashes(st: &LiveState, owner: &str, keys: &[String], hashes: &[String]) {
    let n = keys.len().min(hashes.len());
    let mut m = FxHashMap::with_capacity_and_hasher(n, Default::default());
    for i in 0..n {
        m.insert(keys[i].clone(), hashes[i].clone());
    }
    st.inner.write().unwrap().impls.insert(owner.to_owned(), m);
}

pub fn lookupImplHash(st: &LiveState, owner: &str, ident: &str) -> String {
    let g = st.inner.read().unwrap();
    g.impls
        .get(owner)
        .and_then(|m| m.get(ident))
        .cloned()
        .unwrap_or_default()
}

pub fn setOwnerIfaceHash(st: &LiveState, owner: &str, hash: &str) {
    st.inner
        .write()
        .unwrap()
        .ifaces
        .insert(owner.to_owned(), hash.to_owned());
}

pub fn lookupIfaceHash(st: &LiveState, owner: &str) -> String {
    st.inner
        .read()
        .unwrap()
        .ifaces
        .get(owner)
        .cloned()
        .unwrap_or_default()
}

pub fn recordHit(st: &LiveState, mod_name: &str) {
    st.inner.write().unwrap().hits.insert(mod_name.to_owned());
}

pub fn wasHit(st: &LiveState, mod_name: &str) -> bool {
    st.inner.read().unwrap().hits.contains(mod_name)
}

pub fn newImplMemo() -> ImplMemo {
    ImplMemo {
        slots: Arc::new(Mutex::new(FxHashMap::with_capacity_and_hasher(
            64,
            Default::default(),
        ))),
    }
}

pub fn getOrLoadImpl(m: &ImplMemo, key: &str, loader: impl Fn(()) -> Value) -> Value {
    let (slot, is_owner) = {
        let mut map = m.slots.lock().unwrap();
        if let Some(existing) = map.get(key) {
            (existing.clone(), false)
        } else {
            let s = Arc::new(MemoSlot {
                state: Mutex::new(MemoSlotState::Loading),
                cond: Condvar::new(),
            });
            map.insert(key.to_owned(), s.clone());
            (s, true)
        }
    };
    if !is_owner {
        let mut st = slot.state.lock().unwrap();
        loop {
            match &*st {
                MemoSlotState::Loading => st = slot.cond.wait(st).unwrap(),
                MemoSlotState::Ready(v) => return v.clone(),
                MemoSlotState::Failed(msg) => panic!("{msg}"),
            }
        }
    }
    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| loader(())));
    match res {
        Ok(val) => {
            *slot.state.lock().unwrap() = MemoSlotState::Ready(val.clone());
            slot.cond.notify_all();
            val
        }
        Err(payload) => {
            let msg = if let Some(s) = payload.downcast_ref::<&str>() {
                (*s).to_owned()
            } else if let Some(s) = payload.downcast_ref::<String>() {
                s.clone()
            } else {
                "impl loader panicked".to_owned()
            };
            m.slots.lock().unwrap().remove(key);
            *slot.state.lock().unwrap() = MemoSlotState::Failed(msg.clone());
            slot.cond.notify_all();
            panic!("{msg}");
        }
    }
}

