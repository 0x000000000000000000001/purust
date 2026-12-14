export const runtime = String.raw`
// A concrete record owns its complete fields before entering UnknownType.
// Primitive projections copy scalars; compound values retain eager shared
// carriers. No deferred record/array construction or materialization cache.
pub trait NativeRecord: std::any::Any + 'static {
    fn get(&self, name: &str) -> Option<std::borrow::Cow<'_, Value>>;
    fn keys(&self) -> &'static [&'static str];
    fn fields(&self) -> RecordFields {
        let mut fields = RecordFields::with_capacity(self.keys().len());
        for &key in self.keys() {
            fields.push(key, self.get(key).expect("native record key").into_owned());
        }
        fields
    }
}

#[derive(Clone)]
pub enum FieldKey {
    Static(&'static str),
    Inline(u8, [u8; 22]),
    Shared(std::rc::Rc<str>),
}

impl FieldKey {
    #[inline(always)]
    pub fn from_str_inline(s: &str) -> Self {
        let bytes = s.as_bytes();
        if bytes.len() <= 22 {
            let mut buf = [0u8; 22];
            buf[..bytes.len()].copy_from_slice(bytes);
            FieldKey::Inline(bytes.len() as u8, buf)
        } else {
            FieldKey::Shared(std::rc::Rc::from(s))
        }
    }
    #[inline(always)]
    pub fn as_str(&self) -> &str {
        match self {
            FieldKey::Static(s) => s,
            FieldKey::Inline(len, buf) => unsafe { std::str::from_utf8_unchecked(&buf[..(*len as usize)]) },
            FieldKey::Shared(s) => s,
        }
    }
}

impl std::ops::Deref for FieldKey {
    type Target = str;
    #[inline(always)]
    fn deref(&self) -> &str { self.as_str() }
}

impl std::borrow::Borrow<str> for FieldKey {
    #[inline(always)]
    fn borrow(&self) -> &str { self.as_str() }
}

impl std::fmt::Display for FieldKey {
    #[inline(always)]
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl PartialEq for FieldKey {
    #[inline(always)]
    fn eq(&self, other: &Self) -> bool { self.as_str() == other.as_str() }
}

impl Eq for FieldKey {}

impl std::hash::Hash for FieldKey {
    #[inline(always)]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) { self.as_str().hash(state) }
}

impl From<&'static str> for FieldKey {
    #[inline(always)]
    fn from(s: &'static str) -> Self { FieldKey::Static(s) }
}

impl From<String> for FieldKey {
    #[inline(always)]
    fn from(s: String) -> Self {
        if s.len() <= 22 {
            FieldKey::from_str_inline(&s)
        } else {
            FieldKey::Shared(std::rc::Rc::from(s))
        }
    }
}

impl From<std::rc::Rc<str>> for FieldKey {
    #[inline(always)]
    fn from(s: std::rc::Rc<str>) -> Self { FieldKey::Shared(s) }
}

#[derive(Default)]
pub struct PurustFxHasher(u64);

impl std::hash::Hasher for PurustFxHasher {
    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        const K: u64 = 0x517cc1b727220a95;
        let len = bytes.len();
        let mut h = self.0 ^ (len as u64);
        if len >= 8 {
            let a = u64::from_ne_bytes([
                bytes[0], bytes[1], bytes[2], bytes[3],
                bytes[4], bytes[5], bytes[6], bytes[7],
            ]);
            let b = u64::from_ne_bytes([
                bytes[len - 8], bytes[len - 7], bytes[len - 6], bytes[len - 5],
                bytes[len - 4], bytes[len - 3], bytes[len - 2], bytes[len - 1],
            ]);
            h = (h ^ a).wrapping_mul(K);
            h = (h.rotate_left(27) ^ b).wrapping_mul(K);
            if len > 16 {
                let mut rest = &bytes[8..len - 8];
                while rest.len() >= 8 {
                    let c = u64::from_ne_bytes([
                        rest[0], rest[1], rest[2], rest[3],
                        rest[4], rest[5], rest[6], rest[7],
                    ]);
                    h = (h.rotate_left(5) ^ c).wrapping_mul(K);
                    rest = &rest[8..];
                }
                for &x in rest {
                    h = (h.rotate_left(5) ^ (x as u64)).wrapping_mul(K);
                }
            }
        } else if len >= 4 {
            let a = u32::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]) as u64;
            let b = u32::from_ne_bytes([bytes[len - 4], bytes[len - 3], bytes[len - 2], bytes[len - 1]]) as u64;
            h = (h ^ (a | (b << 32))).wrapping_mul(K);
        } else if len > 0 {
            let x = (bytes[0] as u64) | ((bytes[len >> 1] as u64) << 8) | ((bytes[len - 1] as u64) << 16);
            h = (h ^ x).wrapping_mul(K);
        }
        self.0 = h ^ (h >> 32);
    }

    #[inline(always)]
    fn write_u8(&mut self, i: u8) {
        const K: u64 = 0x517cc1b727220a95;
        let h = (self.0 ^ (i as u64)).wrapping_mul(K);
        self.0 = h ^ (h >> 32);
    }

    #[inline(always)]
    fn write_u32(&mut self, i: u32) {
        const K: u64 = 0x517cc1b727220a95;
        let h = (self.0 ^ (i as u64)).wrapping_mul(K);
        self.0 = h ^ (h >> 32);
    }

    #[inline(always)]
    fn write_u64(&mut self, i: u64) {
        const K: u64 = 0x517cc1b727220a95;
        let h = (self.0 ^ i).wrapping_mul(K);
        self.0 = h ^ (h >> 32);
    }

    #[inline(always)]
    fn write_i64(&mut self, i: i64) {
        self.write_u64(i as u64);
    }

    #[inline(always)]
    fn write_usize(&mut self, i: usize) {
        self.write_u64(i as u64);
    }

    #[inline(always)]
    fn finish(&self) -> u64 {
        self.0
    }
}

pub type PurustFxBuildHasher = std::hash::BuildHasherDefault<PurustFxHasher>;
type PurustFieldMap = std::collections::HashMap<FieldKey, usize, PurustFxBuildHasher>;

// Own properties retain insertion order. Enumeration puts array indices first,
// as JS Object.keys does; replacing a value never moves its property. Static
// labels stay zero-alloc (FieldKey::Static); dynamic keys share one Rc<str>.
// Once a record grows to 16+ keys, a lazy FxHashMap index avoids O(N^2) lookups
// and updates on large Foreign.Object maps while keeping small records lean.
#[derive(Clone, Default)]
pub struct RecordFields {
    entries: Vec<(FieldKey, Value)>,
    index: Option<PurustFieldMap>,
    has_array_index: bool,
}

impl RecordFields {
    const INDEX_THRESHOLD: usize = 16;

    #[inline]
    fn is_array_index_key(key: &str) -> bool {
        if !key.as_bytes().first().is_some_and(|b| b.is_ascii_digit()) {
            return false;
        }
        key.parse::<u32>()
            .ok()
            .filter(|n| *n != u32::MAX && n.to_string() == key)
            .is_some()
    }

    pub fn new() -> Self { Self::default() }
    pub fn with_capacity(capacity: usize) -> Self {
        Self {
            entries: Vec::with_capacity(capacity),
            index: None,
            has_array_index: false,
        }
    }
    pub fn with_capacity_indexed(capacity: usize) -> Self {
        let index = if capacity >= Self::INDEX_THRESHOLD {
            Some(PurustFieldMap::with_capacity_and_hasher(
                capacity,
                PurustFxBuildHasher::default(),
            ))
        } else {
            None
        };
        Self {
            entries: Vec::with_capacity(capacity),
            index,
            has_array_index: false,
        }
    }
    #[inline]
    pub fn len(&self) -> usize { self.entries.len() }
    #[inline]
    pub fn is_empty(&self) -> bool { self.entries.is_empty() }

    fn build_index(&mut self) {
        let mut map = PurustFieldMap::with_capacity_and_hasher(
            self.entries.len() * 2,
            PurustFxBuildHasher::default(),
        );
        for (i, (key, _)) in self.entries.iter().enumerate() {
            map.insert(key.clone(), i);
        }
        self.index = Some(map);
    }

    #[inline]
    pub fn ensure_index(&mut self) {
        if self.index.is_none() && self.entries.len() >= Self::INDEX_THRESHOLD {
            self.build_index();
        }
    }

    #[inline]
    pub fn clone_without_index(&self) -> Self {
        Self {
            entries: self.entries.clone(),
            index: None,
            has_array_index: self.has_array_index,
        }
    }

    // The caller guarantees the name is absent; used by native construction
    // plans whose rows are duplicate-free.
    #[inline]
    pub fn push(&mut self, name: impl Into<FieldKey>, value: Value) {
        let key: FieldKey = name.into();
        if !self.has_array_index && Self::is_array_index_key(&key) {
            self.has_array_index = true;
        }
        let idx = self.entries.len();
        if let Some(ref mut map) = self.index {
            map.insert(key.clone(), idx);
        }
        self.entries.push((key, value));
        if self.index.is_none() && self.entries.len() >= Self::INDEX_THRESHOLD {
            self.build_index();
        }
    }
    #[inline]
    pub fn get(&self, name: &str) -> Option<&Value> {
        if let Some(ref map) = self.index {
            return map.get(name).map(|&i| &self.entries[i].1);
        }
        self.entries.iter().find(|(key, _)| key.as_str() == name).map(|(_, value)| value)
    }
    #[inline]
    pub fn get_indexed(&self, name: &str) -> Option<&Value> {
        if let Some(ref map) = self.index {
            return map.get(name).map(|&i| unsafe { &self.entries.get_unchecked(i).1 });
        }
        self.entries.iter().find(|(key, _)| key.as_str() == name).map(|(_, value)| value)
    }
    #[inline]
    pub fn get_mut_indexed(&mut self, name: &str) -> Option<&Value> {
        self.ensure_index();
        self.get(name)
    }
    #[inline]
    pub fn insert(&mut self, name: String, value: Value) -> Option<Value> {
        self.ensure_index();
        if let Some(ref mut map) = self.index {
            if name.len() <= 22 {
                let key = FieldKey::from_str_inline(&name);
                match map.entry(key) {
                    std::collections::hash_map::Entry::Occupied(e) => {
                        let i = *e.get();
                        return Some(std::mem::replace(&mut self.entries[i].1, value));
                    }
                    std::collections::hash_map::Entry::Vacant(e) => {
                        let key_copy = e.key().clone();
                        if !self.has_array_index && Self::is_array_index_key(&name) {
                            self.has_array_index = true;
                        }
                        let idx = self.entries.len();
                        e.insert(idx);
                        self.entries.push((key_copy, value));
                        return None;
                    }
                }
            }
            if let Some(&i) = map.get(name.as_str()) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(key, _)| key.as_str() == name.as_str()) {
            return Some(std::mem::replace(old, value));
        }
        self.push(FieldKey::from(name), value);
        None
    }
    #[inline]
    pub fn insert_str(&mut self, name: &str, value: Value) -> Option<Value> {
        self.ensure_index();
        if let Some(ref mut map) = self.index {
            if name.len() <= 22 {
                let key = FieldKey::from_str_inline(name);
                match map.entry(key) {
                    std::collections::hash_map::Entry::Occupied(e) => {
                        let i = *e.get();
                        return Some(std::mem::replace(&mut self.entries[i].1, value));
                    }
                    std::collections::hash_map::Entry::Vacant(e) => {
                        let key_copy = e.key().clone();
                        if !self.has_array_index && Self::is_array_index_key(name) {
                            self.has_array_index = true;
                        }
                        let idx = self.entries.len();
                        e.insert(idx);
                        self.entries.push((key_copy, value));
                        return None;
                    }
                }
            }
            if let Some(&i) = map.get(name) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(key, _)| key.as_str() == name) {
            return Some(std::mem::replace(old, value));
        }
        self.push(FieldKey::from_str_inline(name), value);
        None
    }
    #[inline]
    pub fn insert_static(&mut self, name: &'static str, value: Value) -> Option<Value> {
        self.ensure_index();
        if let Some(ref map) = self.index {
            if let Some(&i) = map.get(name) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(key, _)| key.as_str() == name) {
            return Some(std::mem::replace(old, value));
        }
        self.push(FieldKey::Static(name), value);
        None
    }
    #[inline]
    pub fn insert_shared(&mut self, name: impl Into<FieldKey>, value: Value) -> Option<Value> {
        self.ensure_index();
        let key: FieldKey = name.into();
        if let Some(ref map) = self.index {
            if let Some(&i) = map.get(key.as_str()) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(k, _)| k.as_str() == key.as_str()) {
            return Some(std::mem::replace(old, value));
        }
        self.push(key, value);
        None
    }
    #[inline]
    pub fn modify_in_place(&mut self, name: &str, f: impl FnOnce(Value) -> Value) -> bool {
        self.ensure_index();
        let pos = if let Some(ref map) = self.index {
            map.get(name).copied()
        } else {
            self.entries.iter().position(|(key, _)| key.as_str() == name)
        };
        if let Some(i) = pos {
            let old = std::mem::replace(&mut self.entries[i].1, Value::Unit);
            self.entries[i].1 = f(old);
            true
        } else {
            false
        }
    }
    pub fn remove(&mut self, name: &str) -> Option<Value> {
        self.ensure_index();
        let pos = if let Some(ref map) = self.index {
            map.get(name).copied()
        } else {
            self.entries.iter().position(|(key, _)| key.as_str() == name)
        };
        let i = pos?;
        let removed = self.entries.remove(i).1;
        if let Some(ref mut map) = self.index {
            map.remove(name);
            if self.entries.len() < Self::INDEX_THRESHOLD {
                self.index = None;
            } else {
                for (j, (key, _)) in self.entries.iter().enumerate().skip(i) {
                    map.insert(key.clone(), j);
                }
            }
        }
        Some(removed)
    }
    // Keep the internal order. Used where enumeration order is irrelevant.
    pub fn into_entries(self) -> Vec<(String, Value)> {
        self.entries.into_iter().map(|(key, value)| (key.to_string(), value)).collect()
    }
    pub fn into_entries_shared(self) -> Vec<(FieldKey, Value)> { self.entries }
    pub fn entries_unsorted(&self) -> Vec<(String, Value)> {
        self.entries.iter().map(|(key, value)| (key.to_string(), value.clone())).collect()
    }
    pub fn entries_unsorted_shared(&self) -> Vec<(FieldKey, Value)> { self.entries.clone() }
    pub fn entries_shared(&self) -> Vec<(FieldKey, Value)> {
        let mut entries = self.entries.clone();
        if self.has_array_index {
            entries.sort_by_key(|(key, _)| {
                key.parse::<u32>().ok().filter(|n| *n != u32::MAX && n.to_string() == key.as_str())
                    .map(|n| (0, n)).unwrap_or((1, 0))
            });
        }
        entries
    }
    pub fn keys_shared(&self) -> Vec<FieldKey> {
        let mut keys: Vec<FieldKey> = self.entries.iter().map(|(k, _)| k.clone()).collect();
        if self.has_array_index {
            keys.sort_by_key(|key| {
                key.parse::<u32>().ok().filter(|n| *n != u32::MAX && n.to_string() == key.as_str())
                    .map(|n| (0, n)).unwrap_or((1, 0))
            });
        }
        keys
    }
    pub fn entries(&self) -> Vec<(String, Value)> {
        let mut entries: Vec<(String, Value)> = self
            .entries
            .iter()
            .map(|(key, value)| (key.to_string(), value.clone()))
            .collect();
        if self.has_array_index {
            entries.sort_by_key(|(key, _)| {
                key.parse::<u32>().ok().filter(|n| *n != u32::MAX && n.to_string() == *key)
                    .map(|n| (0, n)).unwrap_or((1, 0))
            });
        }
        entries
    }
    pub fn extend_from(&mut self, other: &RecordFields) {
        for (k, v) in &other.entries {
            self.insert_shared(k.clone(), v.clone());
        }
    }
    pub fn from_unique_shared(entries: Vec<(FieldKey, Value)>, has_array_index: bool) -> Self {
        // Index is built lazily on first lookup/mutation when len >= INDEX_THRESHOLD.
        Self {
            entries,
            index: None,
            has_array_index,
        }
    }
}

// Shared mutable own-property storage used by native object FFI. Uses
// perceus_ptr::CellLock (zero-syscall RefCell in local Rc mode, Mutex in
// --threaded Arc mode).
pub struct SharedRecord(perceus_ptr::CellLock<RecordFields>);
impl SharedRecord {
    #[inline]
    pub fn empty() -> Self { Self(perceus_ptr::CellLock::new(RecordFields::new())) }
    #[inline]
    pub fn with_capacity(capacity: usize) -> Self {
        Self(perceus_ptr::CellLock::new(RecordFields::with_capacity(capacity)))
    }
    #[inline]
    pub fn from_fields(fields: RecordFields) -> Self {
        Self(perceus_ptr::CellLock::new(fields))
    }
    pub fn from_entries(entries: Vec<(String, Value)>) -> Self {
        let mut fields = RecordFields::with_capacity_indexed(entries.len());
        for (key, value) in entries { fields.insert(key, value); }
        Self(perceus_ptr::CellLock::new(fields))
    }
    pub fn from_entries_shared<K: Into<FieldKey>>(entries: Vec<(K, Value)>) -> Self {
        let mut fields = RecordFields::with_capacity_indexed(entries.len());
        for (key, value) in entries { fields.insert_shared(key, value); }
        Self(perceus_ptr::CellLock::new(fields))
    }
    #[inline]
    pub fn len(&self) -> usize { self.lock().len() }
    #[inline]
    pub fn is_empty(&self) -> bool { self.lock().is_empty() }
    #[inline]
    pub fn snapshot(&self) -> Self { Self(perceus_ptr::CellLock::new(self.lock().clone_without_index())) }
    #[inline]
    pub fn snapshot_fields(&self) -> RecordFields { self.lock().clone_without_index() }
    #[inline]
    pub fn get(&self, key: &str) -> Option<Value> { self.lock().get_mut_indexed(key).cloned() }
    #[inline]
    pub fn lock_indexed(&self) -> perceus_ptr::CellLockGuard<'_, RecordFields> {
        let mut fields = self.lock();
        fields.ensure_index();
        fields
    }
    // Snapshot selected fields under one lock. Generated read-only decoders
    // release it before descending into children, including aliased objects.
    pub fn get_many<const N: usize>(&self, keys: [&str; N]) -> [Option<Value>; N] {
        let mut fields = self.lock();
        fields.ensure_index();
        std::array::from_fn(|index| fields.get(keys[index]).cloned())
    }
    pub fn entries(&self) -> Vec<(String, Value)> { self.lock().entries() }
    pub fn entries_shared(&self) -> Vec<(FieldKey, Value)> { self.lock().entries_shared() }
    pub fn keys_shared(&self) -> Vec<FieldKey> { self.lock().keys_shared() }
    pub fn has_array_index(&self) -> bool { self.lock().has_array_index }
    pub fn entries_unsorted(&self) -> Vec<(String, Value)> { self.lock().entries_unsorted() }
    pub fn entries_unsorted_shared(&self) -> Vec<(FieldKey, Value)> { self.lock().entries_unsorted_shared() }
    #[inline]
    pub fn fold_entries<B>(&self, mut acc: B, mut f: impl FnMut(B, &FieldKey, &Value) -> B) -> B {
        let fields = self.lock();
        if !fields.has_array_index {
            for (k, v) in &fields.entries {
                acc = f(acc, k, v);
            }
            acc
        } else {
            let sorted = fields.entries_shared();
            drop(fields);
            for (k, v) in &sorted {
                acc = f(acc, k, v);
            }
            acc
        }
    }
    #[inline]
    pub fn map_entries(&self, mut f: impl FnMut(&FieldKey, &Value) -> Value) -> Self {
        let fields = self.lock();
        let has_arr_idx = fields.has_array_index;
        if !has_arr_idx {
            let mut mapped = Vec::with_capacity(fields.entries.len());
            for (k, v) in &fields.entries {
                mapped.push((k.clone(), f(k, v)));
            }
            drop(fields);
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(mapped, false)))
        } else {
            let sorted = fields.entries_shared();
            drop(fields);
            let mut mapped = Vec::with_capacity(sorted.len());
            for (k, v) in sorted {
                let res = f(&k, &v);
                mapped.push((k, res));
            }
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(mapped, true)))
        }
    }
    #[inline]
    pub fn filter_entries(&self, mut f: impl FnMut(&FieldKey, &Value) -> bool) -> Self {
        let fields = self.lock();
        let has_arr_idx = fields.has_array_index;
        if !has_arr_idx {
            let mut kept = Vec::with_capacity(fields.entries.len());
            for (k, v) in &fields.entries {
                if f(k, v) {
                    kept.push((k.clone(), v.clone()));
                }
            }
            drop(fields);
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(kept, false)))
        } else {
            let sorted = fields.entries_shared();
            drop(fields);
            let mut kept = Vec::with_capacity(sorted.len());
            for (k, v) in sorted {
                if f(&k, &v) {
                    kept.push((k, v));
                }
            }
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(kept, true)))
        }
    }
    #[inline]
    pub fn filter_map_entries(&self, mut f: impl FnMut(&FieldKey, &Value) -> Option<Value>) -> Self {
        let fields = self.lock();
        let has_arr_idx = fields.has_array_index;
        if !has_arr_idx {
            let mut kept = Vec::with_capacity(fields.entries.len());
            for (k, v) in &fields.entries {
                if let Some(res) = f(k, v) {
                    kept.push((k.clone(), res));
                }
            }
            drop(fields);
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(kept, false)))
        } else {
            let sorted = fields.entries_shared();
            drop(fields);
            let mut kept = Vec::with_capacity(sorted.len());
            for (k, v) in sorted {
                if let Some(res) = f(&k, &v) {
                    kept.push((k, res));
                }
            }
            Self(perceus_ptr::CellLock::new(RecordFields::from_unique_shared(kept, true)))
        }
    }
    #[inline]
    pub fn insert(&self, key: String, value: Value) -> Option<Value> { self.lock().insert(key, value) }
    #[inline]
    pub fn insert_shared(&self, key: impl Into<FieldKey>, value: Value) -> Option<Value> { self.lock().insert_shared(key, value) }
    #[inline]
    pub fn remove(&self, key: &str) -> Option<Value> { self.lock().remove(key) }
    pub fn extend_into_mut(&self, target: &mut SharedRecord) {
        if std::ptr::eq(self, target) {
            return;
        }
        let left = self.lock();
        let mut right = target.lock();
        right.extend_from(&left);
    }
    pub fn union_with(&self, right: &SharedRecord) -> Self {
        if std::ptr::eq(self, right) {
            return Self(perceus_ptr::CellLock::new(right.lock().clone_without_index()));
        }
        let mut r = right.lock();
        let l = self.lock();
        let total = r.entries.len() + l.entries.len();
        if total < RecordFields::INDEX_THRESHOLD {
            let mut fields = r.clone_without_index();
            fields.extend_from(&l);
            return Self(perceus_ptr::CellLock::new(fields));
        }
        // Left entries are pairwise distinct; probing right's index is exact and
        // avoids allocating or rehashing a new HashMap unless looked up later.
        r.ensure_index();
        let mut entries = Vec::with_capacity(total);
        entries.extend_from_slice(&r.entries);
        let has_array_index = r.has_array_index || l.has_array_index;
        if let Some(ref r_map) = r.index {
            for (k, v) in &l.entries {
                if let Some(&i) = r_map.get(k.as_str()) {
                    entries[i].1 = v.clone();
                } else {
                    entries.push((k.clone(), v.clone()));
                }
            }
        } else {
            for (k, v) in &l.entries {
                if let Some((_, old)) = entries.iter_mut().find(|(rk, _)| rk.as_str() == k.as_str()) {
                    *old = v.clone();
                } else {
                    entries.push((k.clone(), v.clone()));
                }
            }
        }
        Self(perceus_ptr::CellLock::new(RecordFields {
            entries,
            index: None,
            has_array_index,
        }))
    }
    #[inline]
    fn lock(&self) -> perceus_ptr::CellLockGuard<'_, RecordFields> {
        self.0.lock()
    }
}

impl Value {
    // Immutable PureScript records can enter Foreign.Object through Foreign
    // readers. Keep existing object handles shared; materialize own fields
    // only when crossing from a native immutable record representation.
    pub fn __purust_foreign_object(&self) -> std::rc::Rc<SharedRecord> {
        if let Value::Class(native) = self.resolve() {
            return native.downcast_ref::<std::rc::Rc<SharedRecord>>()
                .expect("Expected a Foreign.Object handle").clone();
        }
        let fields = self.__purust_record_fields().expect("Expected an object or record");
        std::rc::Rc::new(SharedRecord::from_fields(fields))
    }
    #[inline]
    pub fn __purust_foreign_object_into(self) -> std::rc::Rc<SharedRecord> {
        let mut this = std::mem::ManuallyDrop::new(self);
        if let Value::Class(native) = &mut *this {
            let owned = unsafe { std::ptr::read(native) };
            match owned.downcast::<std::rc::Rc<SharedRecord>>() {
                Ok(boxed_rc) => match std::rc::Rc::try_unwrap(boxed_rc) {
                    Ok(inner) => return inner,
                    Err(shared) => return (*shared).clone(),
                },
                Err(other) => return Value::Class(other).__purust_foreign_object(),
            }
        }
        std::mem::ManuallyDrop::into_inner(this).__purust_foreign_object()
    }
}
`;
