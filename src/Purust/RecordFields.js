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

// Own properties retain insertion order. Enumeration puts array indices first,
// as JS Object.keys does; replacing a value never moves its property. Keys are
// shared: construction plans and repeated record shapes reuse one allocation.
// Once a record grows to 16+ keys, a lazy HashMap index avoids O(N^2) lookups
// and updates on large Foreign.Object maps while keeping small records lean.
#[derive(Clone, Default)]
pub struct RecordFields {
    entries: Vec<(std::rc::Rc<str>, Value)>,
    index: Option<std::collections::HashMap<std::rc::Rc<str>, usize>>,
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
    #[inline]
    pub fn len(&self) -> usize { self.entries.len() }
    #[inline]
    pub fn is_empty(&self) -> bool { self.entries.is_empty() }

    fn build_index(&mut self) {
        let mut map = std::collections::HashMap::with_capacity(self.entries.len() * 2);
        for (i, (key, _)) in self.entries.iter().enumerate() {
            map.insert(key.clone(), i);
        }
        self.index = Some(map);
    }

    // The caller guarantees the name is absent; used by native construction
    // plans whose rows are duplicate-free.
    pub fn push(&mut self, name: impl Into<std::rc::Rc<str>>, value: Value) {
        let key: std::rc::Rc<str> = name.into();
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
    pub fn get(&self, name: &str) -> Option<&Value> {
        if let Some(ref map) = self.index {
            return map.get(name).map(|&i| &self.entries[i].1);
        }
        self.entries.iter().find(|(key, _)| &**key == name).map(|(_, value)| value)
    }
    pub fn insert(&mut self, name: String, value: Value) -> Option<Value> {
        if let Some(ref map) = self.index {
            if let Some(&i) = map.get(name.as_str()) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(key, _)| &**key == name.as_str()) {
            return Some(std::mem::replace(old, value));
        }
        self.push(std::rc::Rc::<str>::from(name), value);
        None
    }
    pub fn insert_shared(&mut self, name: std::rc::Rc<str>, value: Value) -> Option<Value> {
        if let Some(ref map) = self.index {
            if let Some(&i) = map.get(&name) {
                return Some(std::mem::replace(&mut self.entries[i].1, value));
            }
        } else if let Some((_, old)) = self.entries.iter_mut().find(|(key, _)| **key == *name) {
            return Some(std::mem::replace(old, value));
        }
        self.push(name, value);
        None
    }
    pub fn remove(&mut self, name: &str) -> Option<Value> {
        let pos = if let Some(ref map) = self.index {
            map.get(name).copied()
        } else {
            self.entries.iter().position(|(key, _)| &**key == name)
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
    pub fn into_entries_shared(self) -> Vec<(std::rc::Rc<str>, Value)> { self.entries }
    pub fn entries_unsorted(&self) -> Vec<(String, Value)> {
        self.entries.iter().map(|(key, value)| (key.to_string(), value.clone())).collect()
    }
    pub fn entries_unsorted_shared(&self) -> Vec<(std::rc::Rc<str>, Value)> { self.entries.clone() }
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
}

// Shared mutable own-property storage used by native object FFI. Keeping the
// carrier here lets Foreign readers inspect it without a library dependency cycle.
pub struct SharedRecord(std::sync::Mutex<RecordFields>);
impl SharedRecord {
    pub fn empty() -> Self { Self(std::sync::Mutex::new(RecordFields::new())) }
    pub fn from_entries(entries: Vec<(String, Value)>) -> Self {
        let mut fields = RecordFields::with_capacity(entries.len());
        for (key, value) in entries { fields.insert(key, value); }
        Self(std::sync::Mutex::new(fields))
    }
    pub fn from_entries_shared(entries: Vec<(std::rc::Rc<str>, Value)>) -> Self {
        let mut fields = RecordFields::with_capacity(entries.len());
        for (key, value) in entries { fields.insert_shared(key, value); }
        Self(std::sync::Mutex::new(fields))
    }
    pub fn len(&self) -> usize { self.lock().len() }
    pub fn is_empty(&self) -> bool { self.lock().is_empty() }
    pub fn snapshot(&self) -> Self { Self(std::sync::Mutex::new(self.lock().clone())) }
    pub fn get(&self, key: &str) -> Option<Value> { self.lock().get(key).cloned() }
    // Snapshot selected fields under one lock. Generated read-only decoders
    // release it before descending into children, including aliased objects.
    pub fn get_many<const N: usize>(&self, keys: [&str; N]) -> [Option<Value>; N] {
        let fields = self.lock();
        std::array::from_fn(|index| fields.get(keys[index]).cloned())
    }
    pub fn entries(&self) -> Vec<(String, Value)> { self.lock().entries() }
    pub fn entries_unsorted(&self) -> Vec<(String, Value)> { self.lock().entries_unsorted() }
    pub fn entries_unsorted_shared(&self) -> Vec<(std::rc::Rc<str>, Value)> { self.lock().entries_unsorted_shared() }
    pub fn insert(&self, key: String, value: Value) -> Option<Value> { self.lock().insert(key, value) }
    pub fn remove(&self, key: &str) -> Option<Value> { self.lock().remove(key) }
    fn lock(&self) -> std::sync::MutexGuard<'_, RecordFields> {
        self.0.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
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
        std::rc::Rc::new(SharedRecord::from_entries(fields.entries()))
    }
}
`;
