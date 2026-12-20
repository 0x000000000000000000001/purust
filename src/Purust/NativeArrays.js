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
    // Only record/class vectors enter this branch. Cache the length beside
    // the erased vector so indexing needs no virtual call or temporary item.
    Elements { values: Box<dyn NativeArray>, len: usize },
}
impl NativeArrayOwner {
    pub fn len(&self) -> usize {
        match self { Self::Empty => 0, Self::Numbers(v) => v.len(), Self::Booleans(v) => v.len(), Self::Strings(v) => v.len(), Self::LazyInt32 { len, .. } => *len, Self::Elements { len, .. } => *len }
    }
    pub fn item(&self, index: usize) -> NativeItem<'_> {
        match self {
            Self::Empty => panic!("Array index out of bounds"),
            Self::Numbers(v) => NativeItem::Scalar(Value::Number(v[index])),
            Self::Booleans(v) => NativeItem::Scalar(Value::Bool(v[index])),
            Self::Strings(v) => NativeItem::Scalar(Value::String(v[index].clone())),
            Self::LazyInt32 { values, .. } => NativeItem::Scalar(Value::Int(values.materialize()[index] as i64)),
            Self::Elements { values, .. } => values.item(index),
        }
    }
    #[inline]
    pub fn lazy_i32_any(&self) -> Option<&(dyn std::any::Any)> {
        match self { Self::LazyInt32 { values, .. } => Some(values.as_any()), _ => None }
    }
    #[inline]
    pub fn lazy_i32_slice(&self) -> Option<&[i32]> {
        match self { Self::LazyInt32 { values, .. } => Some(values.materialize()), _ => None }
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
pub struct ArrayItems { value: IntItems, front: usize, back: usize }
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
        let value = IntItems::from(self);
        let back = value.len();
        ArrayItems { value, front: 0, back }
    }
}
`;
