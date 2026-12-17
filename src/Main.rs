pub fn cliArgs() -> Vec<String> {
    std::env::args().skip(1).collect()
}

pub fn startCpuProfile() {}

pub fn stopCpuProfile() {}

pub fn exitFailure() {
    use std::io::Write as _;
    let _ = std::io::stdout().flush();
    let _ = std::io::stderr().flush();
    std::process::exit(1);
}

pub fn exitSuccess() {
    use std::io::Write as _;
    let _ = std::io::stdout().flush();
    let _ = std::io::stderr().flush();
    std::process::exit(0);
}

