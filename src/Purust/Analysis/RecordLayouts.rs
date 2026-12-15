struct PurustTypeVisitSet {
    normal: std::collections::HashSet<usize>,
    foreign: std::collections::HashSet<usize>,
    keep_alive: Vec<std::rc::Rc<Purs_PureScript_Backend_Optimizer_CoreFn::ExprType>>,
}

pub fn Purust_Analysis_RecordLayouts_newTypeVisitSet(cap_hint: i64) -> purust_core::Value {
    let cap = if cap_hint > 64 { cap_hint as usize } else { 64 };
    purust_core::Value::box_shared(std::rc::Rc::new(perceus_ptr::CellLock::new(
        PurustTypeVisitSet {
            normal: std::collections::HashSet::with_capacity(cap),
            foreign: std::collections::HashSet::with_capacity(64),
            keep_alive: Vec::with_capacity(cap),
        },
    )))
}

pub fn Purust_Analysis_RecordLayouts_markVisitedType(
    set: purust_core::Value,
    in_foreign: bool,
    ty: std::rc::Rc<Purs_PureScript_Backend_Optimizer_CoreFn::ExprType>,
) -> bool {
    let ptr = std::rc::Rc::as_ptr(&ty) as usize;
    let cell = set.unwrap_class::<perceus_ptr::CellLock<PurustTypeVisitSet>>();
    let mut guard = cell.lock();
    let inserted = if in_foreign {
        guard.foreign.insert(ptr)
    } else {
        guard.normal.insert(ptr)
    };
    if inserted {
        guard.keep_alive.push(ty);
    }
    !inserted
}
