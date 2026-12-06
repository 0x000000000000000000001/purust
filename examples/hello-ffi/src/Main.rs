use std::rc::Rc;

pub fn Main_greet(name: String) -> String {
    format!("Hello from {}", name)
}

pub fn Main_addInts(a: i64, b: i64) -> i64 {
    ((a as i32).wrapping_add(b as i32)) as i64
}

pub fn Main_printLine(message: String) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        println!("{}", purust_core::purust_string_to_utf8_lossy(&message));
        crate::Value::Unit
    })))
}
