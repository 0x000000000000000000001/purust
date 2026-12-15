pub fn cliArgs() -> Vec<String> {
    std::env::args().skip(1).collect()
}

pub fn startCpuProfile() {}

pub fn stopCpuProfile() {}

pub fn exitFailure() {
    std::process::exit(1);
}

