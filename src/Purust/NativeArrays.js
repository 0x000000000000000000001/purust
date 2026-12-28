export const runtime = String.raw`
// All elements are constructed eagerly in a concrete Vec. Escaping elements
// carry an owning reference to that Vec and an index, not a borrowed cursor or
// a deferred decoding closure. Neither indexing nor cloning a record/class
// element allocates a per-element wrapper.
pub enum NativeItem<'a> {
    Scalar(Value),
    Record(&'a dyn NativeRecord),
    Class(&'a dyn std::any::Any),
}

pub trait NativeArray: std::any::Any + 'static {
    fn len(&self) -> usize;
    fn item(&self, index: usize) -> NativeItem<'_>;
    fn field(&self, index: usize, name: &str) -> Option<std::borrow::Cow<'_, Value>> {
        match self.item(index) { NativeItem::Record(value) => value.get(name), _ => panic!("Expected record") }
    }
}

pub trait LazyInt32Backing: std::any::Any + Send + Sync + 'static {
    fn as_any(&self) -> &dyn std::any::Any;
    fn materialize(&self) -> &[i32];
    fn try_fold_i32(&self, _op: u8, _init: i32) -> Option<i32> { None }
    fn try_slice(&self, _start: i64, _end: i64) -> Option<Value> { None }
    fn try_reverse(&self) -> Option<Value> { None }
    fn try_concat_pair(&self, _other: &Value, _self_is_left: bool) -> Option<Value> { None }
    fn try_concat_many(&self, _outer: &[Value]) -> Option<Value> { None }
}

pub trait LazyFloat32Backing: std::any::Any + Send + Sync + 'static {
    fn as_any(&self) -> &dyn std::any::Any;
    fn materialize(&self) -> &[f32];
}

pub trait LazyValuesBacking: std::any::Any + 'static {
    fn as_any(&self) -> &dyn std::any::Any;
    fn materialize(&self) -> &[Value];
    fn try_slice(&self, _start: i64, _end: i64) -> Option<Value> { None }
}

pub trait FlatRecordElem: Clone + 'static {
    fn into_val(self) -> Value;
    fn from_val_opt(v: &Value) -> Option<Self>;
}

pub struct FlatRecVTable {
    pub type_id: std::any::TypeId,
    pub get_value: unsafe fn(*const u8, usize) -> Value,
    pub set_value_in_place: unsafe fn(*mut u8, usize, &Value) -> bool,
    pub set_value_cloned: unsafe fn(*const u8, usize, usize, &Value) -> Option<Value>,
    pub slice_flat: unsafe fn(*const u8, usize, usize) -> Value,
    pub reverse_flat: unsafe fn(*const u8, usize) -> Value,
    pub drop_vec: unsafe fn(*mut u8, usize, usize),
}

// Inline type-erased contiguous Vec<R> storage embedded directly in NativeArrayOwner
// (zero extra Box allocation, zero indirection on typed slice borrow, preserves
// size_of::<Value>() == 24). In --multicore mode, Threading rewrites FlatRecordElem's
// '+ 'static' bound to '+ Send + Sync + 'static', so every stored R is Send + Sync.
pub struct FlatRecStorage {
    ptr: *mut u8,
    len: usize,
    cap: usize,
    vtable: &'static FlatRecVTable,
}
unsafe impl Send for FlatRecStorage {}
unsafe impl Sync for FlatRecStorage {}

impl Drop for FlatRecStorage {
    #[inline]
    fn drop(&mut self) {
        unsafe { (self.vtable.drop_vec)(self.ptr, self.len, self.cap) }
    }
}

impl FlatRecStorage {
    #[inline(always)]
    pub fn from_vec<R: FlatRecordElem>(v: Vec<R>) -> Self {
        unsafe fn get_v<R: FlatRecordElem>(ptr: *const u8, index: usize) -> Value {
            let sl = std::slice::from_raw_parts(ptr as *const R, index + 1);
            sl[index].clone().into_val()
        }
        unsafe fn set_ip<R: FlatRecordElem>(ptr: *mut u8, index: usize, val: &Value) -> bool {
            if let Some(r) = R::from_val_opt(val) {
                let sl = std::slice::from_raw_parts_mut(ptr as *mut R, index + 1);
                sl[index] = r;
                true
            } else {
                false
            }
        }
        unsafe fn set_cl<R: FlatRecordElem>(ptr: *const u8, len: usize, index: usize, val: &Value) -> Option<Value> {
            let r = R::from_val_opt(val)?;
            let mut next = std::slice::from_raw_parts(ptr as *const R, len).to_vec();
            next[index] = r;
            Some(mk_flat_records(next))
        }
        unsafe fn sl_flat<R: FlatRecordElem>(ptr: *const u8, start: usize, end: usize) -> Value {
            let sl = std::slice::from_raw_parts(ptr as *const R, end);
            mk_flat_records(sl[start..end].to_vec())
        }
        unsafe fn rev_flat<R: FlatRecordElem>(ptr: *const u8, len: usize) -> Value {
            let mut next = std::slice::from_raw_parts(ptr as *const R, len).to_vec();
            next.reverse();
            mk_flat_records(next)
        }
        unsafe fn drop_v<R: FlatRecordElem>(ptr: *mut u8, len: usize, cap: usize) {
            drop(Vec::from_raw_parts(ptr as *mut R, len, cap));
        }
        let vtable: &'static FlatRecVTable = const {
            &FlatRecVTable {
                type_id: std::any::TypeId::of::<R>(),
                get_value: get_v::<R>,
                set_value_in_place: set_ip::<R>,
                set_value_cloned: set_cl::<R>,
                slice_flat: sl_flat::<R>,
                reverse_flat: rev_flat::<R>,
                drop_vec: drop_v::<R>,
            }
        };
        let mut md = std::mem::ManuallyDrop::new(v);
        Self { ptr: md.as_mut_ptr() as *mut u8, len: md.len(), cap: md.capacity(), vtable }
    }
    #[inline(always)]
    pub fn len(&self) -> usize { self.len }
    #[inline(always)]
    pub fn as_slice<R: FlatRecordElem>(&self) -> Option<&[R]> {
        if self.vtable.type_id == std::any::TypeId::of::<R>() {
            Some(unsafe { std::slice::from_raw_parts(self.ptr as *const R, self.len) })
        } else { None }
    }
    #[inline(always)]
    pub fn as_slice_mut<R: FlatRecordElem>(&mut self) -> Option<&mut [R]> {
        if self.vtable.type_id == std::any::TypeId::of::<R>() {
            Some(unsafe { std::slice::from_raw_parts_mut(self.ptr as *mut R, self.len) })
        } else { None }
    }
    #[inline]
    pub fn get_value(&self, index: usize) -> Value {
        assert!(index < self.len, "Array index out of bounds");
        unsafe { (self.vtable.get_value)(self.ptr, index) }
    }
    #[inline]
    pub fn set_value_in_place(&mut self, index: usize, val: &Value) -> bool {
        if index >= self.len { return false; }
        unsafe { (self.vtable.set_value_in_place)(self.ptr, index, val) }
    }
    #[inline]
    pub fn set_value_cloned(&self, index: usize, val: &Value) -> Option<Value> {
        if index >= self.len { return None; }
        unsafe { (self.vtable.set_value_cloned)(self.ptr, self.len, index, val) }
    }
    #[inline]
    pub fn slice_flat(&self, start: usize, end: usize) -> Value {
        let e = end.min(self.len);
        let s = start.min(e);
        unsafe { (self.vtable.slice_flat)(self.ptr, s, e) }
    }
    #[inline]
    pub fn reverse_flat(&self) -> Value {
        unsafe { (self.vtable.reverse_flat)(self.ptr, self.len) }
    }
}

// A thin shared owner keeps (owner, index) within 16 bytes, so adding an
// element view does not enlarge every Value (including the input JSON DOM).
// Scalar Vecs live directly here. A generated record/class Vec needs one
// extra type-erasure box per array, never one box per element.
pub enum NativeArrayOwner {
    Empty,
    Numbers(Vec<f64>),
    Booleans(Vec<bool>),
    Strings(Vec<String>),
    // Lazy device-resident Int32 buffer (e.g. GPU wgpu::Buffer) materialized on first CPU read.
    LazyInt32 { values: Box<dyn LazyInt32Backing>, len: usize },
    // Lazy device-resident Float32 buffer (e.g. GPU wgpu::Buffer) materialized on first CPU read.
    LazyFloat32 { values: Box<dyn LazyFloat32Backing>, len: usize },
    // Lazy device-resident fixed-stride word buffer (flat Record/ADT/Tuple) materialized on demand.
    LazyValues { values: Box<dyn LazyValuesBacking>, len: usize },
    // Only record/class vectors enter this branch. Cache the length beside
    // the erased vector so indexing needs no virtual call or temporary item.
    Elements { values: Box<dyn NativeArray>, len: usize },
    // Flat contiguous typed record Vec<R> preserving size_of::<Value>() == 24 (zero extra Box).
    FlatRecords(FlatRecStorage),
}
impl NativeArrayOwner {
    pub fn len(&self) -> usize {
        match self { Self::Empty => 0, Self::Numbers(v) => v.len(), Self::Booleans(v) => v.len(), Self::Strings(v) => v.len(), Self::LazyInt32 { len, .. } => *len, Self::LazyFloat32 { len, .. } => *len, Self::LazyValues { len, .. } => *len, Self::Elements { len, .. } => *len, Self::FlatRecords(s) => s.len() }
    }
    pub fn item(&self, index: usize) -> NativeItem<'_> {
        match self {
            Self::Empty => panic!("Array index out of bounds"),
            Self::Numbers(v) => NativeItem::Scalar(Value::Number(v[index])),
            Self::Booleans(v) => NativeItem::Scalar(Value::Bool(v[index])),
            Self::Strings(v) => NativeItem::Scalar(Value::String(v[index].clone())),
            Self::LazyInt32 { values, .. } => NativeItem::Scalar(Value::Int(values.materialize()[index] as i64)),
            Self::LazyFloat32 { values, .. } => NativeItem::Scalar(Value::Float32(values.materialize()[index])),
            Self::LazyValues { values, .. } => NativeItem::Scalar(values.materialize()[index].clone()),
            Self::Elements { values, .. } => values.item(index),
            Self::FlatRecords(s) => NativeItem::Scalar(s.get_value(index)),
        }
    }
    #[inline]
    pub fn lazy_i32_any(&self) -> Option<&(dyn std::any::Any)> {
        match self { Self::LazyInt32 { values, .. } => Some(values.as_any()), _ => None }
    }
    #[inline]
    pub fn lazy_f32_any(&self) -> Option<&(dyn std::any::Any)> {
        match self { Self::LazyFloat32 { values, .. } => Some(values.as_any()), _ => None }
    }
    #[inline]
    pub fn lazy_values_any(&self) -> Option<&(dyn std::any::Any)> {
        match self { Self::LazyValues { values, .. } => Some(values.as_any()), _ => None }
    }
    #[inline]
    pub fn lazy_i32_slice(&self) -> Option<&[i32]> {
        match self { Self::LazyInt32 { values, .. } => Some(values.materialize()), _ => None }
    }
    #[inline]
    pub fn lazy_f32_slice(&self) -> Option<&[f32]> {
        match self { Self::LazyFloat32 { values, .. } => Some(values.materialize()), _ => None }
    }
    #[inline]
    pub fn try_fold_lazy_i32(&self, op: u8, init: i32) -> Option<i32> {
        match self { Self::LazyInt32 { values, .. } => values.try_fold_i32(op, init), _ => None }
    }
    pub fn record(&self, index: usize) -> Option<&dyn NativeRecord> {
        match self.item(index) { NativeItem::Record(value) => Some(value), _ => None }
    }
    pub fn field(&self, index: usize, name: &str) -> Option<std::borrow::Cow<'_, Value>> {
        match self { Self::Elements { values, .. } => values.field(index, name), _ => panic!("Expected record") }
    }
    pub fn class(&self, index: usize) -> &dyn std::any::Any {
        match self.item(index) { NativeItem::Class(value) => value, _ => panic!("Expected Class element") }
    }
}

#[inline]
pub fn mk_lazy_int32_array(values: Box<dyn LazyInt32Backing>, len: usize) -> Value {
    Value::NativeArray(std::rc::Rc::new(NativeArrayOwner::LazyInt32 { values, len }))
}

#[inline]
pub fn mk_lazy_float32_array(values: Box<dyn LazyFloat32Backing>, len: usize) -> Value {
    Value::NativeArray(std::rc::Rc::new(NativeArrayOwner::LazyFloat32 { values, len }))
}

#[inline]
pub fn mk_lazy_values_array(values: Box<dyn LazyValuesBacking>, len: usize) -> Value {
    Value::NativeArray(std::rc::Rc::new(NativeArrayOwner::LazyValues { values, len }))
}

#[inline(always)]
pub fn mk_flat_records<R: FlatRecordElem>(values: Vec<R>) -> Value {
    Value::NativeArray(std::rc::Rc::new(NativeArrayOwner::FlatRecords(FlatRecStorage::from_vec(values))))
}

#[inline]
pub fn try_native_slice(start: i64, end: i64, arr: &Value) -> Option<Value> {
    match arr.resolve() {
        Value::NativeArray(na) => match na.as_ref() {
            NativeArrayOwner::LazyInt32 { values, .. } => values.try_slice(start, end),
            NativeArrayOwner::LazyValues { values, .. } => values.try_slice(start, end),
            NativeArrayOwner::FlatRecords(s) => {
                let n = s.len() as i64;
                let s_idx = if start < 0 { (n + start).max(0) } else { start.min(n) } as usize;
                let e_idx = if end < 0 { (n + end).max(0) } else { end.min(n) } as usize;
                Some(if s_idx >= e_idx { s.slice_flat(0, 0) } else { s.slice_flat(s_idx, e_idx) })
            }
            _ => None,
        },
        _ => None,
    }
}

#[inline]
pub fn try_native_reverse(arr: &Value) -> Option<Value> {
    match arr.resolve() {
        Value::NativeArray(na) => match na.as_ref() {
            NativeArrayOwner::LazyInt32 { values, .. } => values.try_reverse(),
            NativeArrayOwner::FlatRecords(s) => Some(s.reverse_flat()),
            _ => None,
        },
        _ => None,
    }
}

#[inline]
pub fn try_native_concat_pair(a: &Value, b: &Value) -> Option<Value> {
    if let Value::NativeArray(na) = a.resolve() {
        if let NativeArrayOwner::LazyInt32 { values, .. } = na.as_ref() {
            return values.try_concat_pair(b, true);
        }
    }
    if let Value::NativeArray(na) = b.resolve() {
        if let NativeArrayOwner::LazyInt32 { values, .. } = na.as_ref() {
            return values.try_concat_pair(a, false);
        }
    }
    None
}

#[inline]
pub fn try_native_concat_many(outer: &Value) -> Option<Value> {
    let slice = outer.boxed_array_slice_now()?;
    for item in slice.iter() {
        if let Value::NativeArray(na) = item.resolve() {
            if let NativeArrayOwner::LazyInt32 { values, .. } = na.as_ref() {
                return values.try_concat_many(slice);
            }
        }
    }
    None
}

pub struct NativeRecords<T: NativeRecord>(pub Vec<T>);
impl<T: NativeRecord> From<NativeRecords<T>> for NativeArrayOwner {
    fn from(value: NativeRecords<T>) -> Self { if value.0.is_empty() { Self::Empty } else { let len = value.0.len(); Self::Elements { values: Box::new(value), len } } }
}
impl<T: NativeRecord> NativeArray for NativeRecords<T> {
    fn len(&self) -> usize { self.0.len() }
    fn item(&self, index: usize) -> NativeItem<'_> { NativeItem::Record(&self.0[index]) }
    // One virtual call projects directly from the concrete element. Returning
    // a dyn NativeRecord first would require another virtual call per field.
    fn field(&self, index: usize, name: &str) -> Option<std::borrow::Cow<'_, Value>> { self.0[index].get(name) }
}

pub struct NativeClasses<T>(pub Vec<T>);
impl<T: std::any::Any + 'static> From<NativeClasses<T>> for NativeArrayOwner {
    fn from(value: NativeClasses<T>) -> Self { if value.0.is_empty() { Self::Empty } else { let len = value.0.len(); Self::Elements { values: Box::new(value), len } } }
}
impl<T: std::any::Any + 'static> NativeArray for NativeClasses<T> {
    fn len(&self) -> usize { self.0.len() }
    fn item(&self, index: usize) -> NativeItem<'_> { NativeItem::Class(&self.0[index]) }
}

pub trait NativeScalar: Clone + 'static { fn value(&self) -> Value; }
impl NativeScalar for f64 { fn value(&self) -> Value { Value::Number(*self) } }
impl NativeScalar for bool { fn value(&self) -> Value { Value::Bool(*self) } }
impl NativeScalar for String { fn value(&self) -> Value { Value::String(self.clone()) } }
pub struct NativeScalars<T: NativeScalar>(pub Vec<T>);
impl From<NativeScalars<f64>> for NativeArrayOwner {
    fn from(value: NativeScalars<f64>) -> Self { Self::Numbers(value.0) }
}
impl From<NativeScalars<bool>> for NativeArrayOwner {
    fn from(value: NativeScalars<bool>) -> Self { Self::Booleans(value.0) }
}
impl From<NativeScalars<String>> for NativeArrayOwner {
    fn from(value: NativeScalars<String>) -> Self { Self::Strings(value.0) }
}
impl<T: NativeScalar> NativeArray for NativeScalars<T> {
    fn len(&self) -> usize { self.0.len() }
    fn item(&self, index: usize) -> NativeItem<'_> { NativeItem::Scalar(self.0[index].value()) }
}

#[inline]
pub fn native_array_item(owner: &std::rc::Rc<NativeArrayOwner>, index: usize) -> Value {
    match owner.as_ref() {
        NativeArrayOwner::Elements { len, .. } => {
            assert!(index < *len, "Array index out of bounds");
            Value::NativeElement(owner.clone(), index)
        }
        _ => match owner.item(index) {
            NativeItem::Scalar(value) => value,
            _ => unreachable!("record/class vectors have an erased owner"),
        },
    }
}

// The common FFI traversal view preserves the backing representation. Only
// callers explicitly requesting unwrap_array allocate a Vec of Value views.
enum ArrayItemsBacking {
    Empty,
    Boxed(perceus_ptr::PerceusPtr<Vec<UnknownType>>),
    Bytes(perceus_ptr::PerceusPtr<Vec<u8>>),
    Ints32(perceus_ptr::PerceusPtr<Vec<i32>>),
    Ints(perceus_ptr::PerceusPtr<Vec<i64>>),
    Numbers(perceus_ptr::PerceusPtr<Vec<f64>>),
    Float32s(perceus_ptr::PerceusPtr<Vec<f32>>),
    Native(std::rc::Rc<NativeArrayOwner>),
}
impl ArrayItemsBacking {
    #[inline]
    fn from_value(xs: &Value) -> Self {
        match xs {
            Value::EmptyArray => Self::Empty,
            Value::Array(v) => Self::Boxed(v.clone()),
            Value::ByteArray(v) => Self::Bytes(v.clone()),
            Value::Int32Array(v) => Self::Ints32(v.clone()),
            _ => Self::from_value_slow(xs),
        }
    }
    #[cold]
    #[inline(never)]
    fn from_value_slow(xs: &Value) -> Self {
        match xs.resolve() {
            Value::EmptyArray => Self::Empty,
            Value::Array(v) => Self::Boxed(v.clone()),
            Value::ByteArray(v) => Self::Bytes(v.clone()),
            Value::Int32Array(v) => Self::Ints32(v.clone()),
            Value::IntArray(v) => Self::Ints(v.clone()),
            Value::NumberArray(v) => Self::Numbers(v.clone()),
            Value::Float32Array(v) => Self::Float32s(v.clone()),
            Value::NativeArray(v) => Self::Native(v.clone()),
            _ => panic!("Expected Array"),
        }
    }
    #[inline]
    fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::Boxed(v) => v.len(),
            Self::Bytes(v) => v.len(),
            Self::Ints32(v) => v.len(),
            Self::Ints(v) => v.len(),
            Self::Numbers(v) => v.len(),
            Self::Float32s(v) => v.len(),
            Self::Native(v) => v.len(),
        }
    }
    #[inline(always)]
    fn raw(&self, index: usize) -> UnknownType {
        match self {
            Self::Boxed(v) => unsafe { v.get_unchecked(index) }.clone(),
            _ => self.raw_slow(index),
        }
    }
    #[cold]
    #[inline(never)]
    fn raw_slow(&self, index: usize) -> UnknownType {
        match self {
            Self::Boxed(v) => v[index].clone(),
            Self::Bytes(v) => Value::Int(v[index] as i64),
            Self::Ints32(v) => Value::Int(v[index] as i64),
            Self::Ints(v) => Value::Int(v[index]),
            Self::Numbers(v) => Value::Number(v[index]),
            Self::Float32s(v) => Value::Float32(v[index]),
            Self::Native(v) => native_array_item(v, index),
            Self::Empty => panic!("Array index out of bounds"),
        }
    }
}
pub struct ArrayItems { value: ArrayItemsBacking, front: usize, back: usize }
impl std::iter::Iterator for ArrayItems {
    type Item = Value;
    #[inline]
    fn next(&mut self) -> Option<Value> {
        if self.front == self.back { return None; }
        let value = self.value.raw(self.front);
        self.front += 1;
        Some(value)
    }
    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let length = self.back - self.front;
        (length, Some(length))
    }
    #[inline]
    fn fold<B, F>(self, mut init: B, mut f: F) -> B
    where F: FnMut(B, Value) -> B {
        if self.front == self.back { return init; }
        match &self.value {
            ArrayItemsBacking::Boxed(v) => {
                for item in &v[self.front..self.back] { init = f(init, item.clone()); }
                init
            }
            _ => {
                for i in self.front..self.back { init = f(init, self.value.raw_slow(i)); }
                init
            }
        }
    }
}
impl std::iter::DoubleEndedIterator for ArrayItems {
    #[inline]
    fn next_back(&mut self) -> Option<Value> {
        if self.front == self.back { return None; }
        self.back -= 1;
        Some(self.value.raw(self.back))
    }
}
impl std::iter::ExactSizeIterator for ArrayItems {}
impl Value {
    #[inline]
    pub fn array_iter(&self) -> ArrayItems {
        let value = ArrayItemsBacking::from_value(self);
        let back = value.len();
        ArrayItems { value, front: 0, back }
    }
}
`;
