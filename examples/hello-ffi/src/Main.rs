pub fn greet(name: &str) -> String {
    format!("Hello from {name}")
}

pub fn addInts(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn printLine(message: &str) {
    println!("{message}");
}
