pub fn Purust_Parallel_isNative() -> bool { false }

pub fn Purust_Parallel_defaultJobs() -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(|_| Value::Int(1))))
}

pub fn Purust_Parallel_newJobPool(_jobs: i64) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(|_| {
        Value::Class(std::rc::Rc::new(std::cell::RefCell::new(std::collections::VecDeque::<Result<Value, String>>::new())))
    })))
}

pub fn Purust_Parallel_forkRaw(_pool: Value, action: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        let _ = action.unwrap_func1()(Value::Unit);
        Value::Unit
    })))
}

pub fn Purust_Parallel_completeJobImpl(pool: Value, val: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        pool.unwrap_class::<std::cell::RefCell<std::collections::VecDeque<Result<Value, String>>>>().borrow_mut().push_back(Ok(val.clone()));
        Value::Unit
    })))
}

pub fn Purust_Parallel_failJob(pool: Value, msg: String) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        pool.unwrap_class::<std::cell::RefCell<std::collections::VecDeque<Result<Value, String>>>>().borrow_mut().push_back(Err(msg.clone()));
        Value::Unit
    })))
}

pub fn Purust_Parallel_awaitJobImpl(pool: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        match pool.unwrap_class::<std::cell::RefCell<std::collections::VecDeque<Result<Value, String>>>>().borrow_mut().pop_front() {
            Some(Ok(v)) => v,
            Some(Err(e)) => panic!("{}", e),
            None => panic!("JobPool queue is empty"),
        }
    })))
}

pub fn Purust_Parallel_spawnFutureImpl(_pool: Value, thunk: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        let eff = thunk.unwrap_func1()(Value::Unit);
        eff.unwrap_func1()(Value::Unit)
    })))
}

pub fn Purust_Parallel_awaitFutureImpl(fut: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| fut.clone())))
}

pub fn Purust_Parallel_parMapEffectImpl(_jobs: i64, f: Value, xs: Value) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        let arr = xs.unwrap_array();
        let func = f.unwrap_func1();
        let mut out = Vec::with_capacity(arr.len());
        for x in arr.iter() {
            let eff = func(x.clone());
            out.push(eff.unwrap_func1()(Value::Unit));
        }
        mk_array(out)
    })))
}
