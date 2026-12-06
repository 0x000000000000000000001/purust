// Handwritten FFI for Purust.Host.Cargo (Rust host).
pub fn Purust_Host_Cargo_buildCargoBinary(
    out_dir: String,
    bin_name: String,
    release: bool,
    output_path: String,
    quiet: bool,
) -> Value {
    Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        let manifest_path = std::path::Path::new(&out_dir).join("Cargo.toml");
        let mut cmd = std::process::Command::new("cargo");
        cmd.arg("build")
            .arg("--manifest-path")
            .arg(&manifest_path)
            .arg("--bin")
            .arg(&bin_name);
        if release {
            cmd.arg("--release");
        }
        if quiet {
            cmd.arg("--quiet");
        }
        let output = match cmd.output() {
            Ok(o) => o,
            Err(e) => return Value::String(format!("failed to execute cargo: {}", e)),
        };
        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr).trim().to_string();
            let stdout = String::from_utf8_lossy(&output.stdout).trim().to_string();
            let detail = if !stderr.is_empty() { stderr } else { stdout };
            let msg = if !detail.is_empty() {
                format!("cargo build failed:\n{}", detail)
            } else {
                format!("cargo build failed with status {}", output.status)
            };
            return Value::String(msg);
        }
        let profile_dir = if release { "release" } else { "debug" };
        let target_dir = match std::env::var("CARGO_TARGET_DIR") {
            Ok(v) if !v.is_empty() => std::path::PathBuf::from(v),
            _ => std::path::Path::new(&out_dir).join("target"),
        };
        let exe_name = if cfg!(windows) {
            format!("{}.exe", bin_name)
        } else {
            bin_name.clone()
        };
        let built_path = target_dir.join(profile_dir).join(exe_name);
        if !built_path.exists() {
            return Value::String(format!(
                "cargo succeeded but expected binary was not found at {}",
                built_path.display()
            ));
        }
        let dest = std::path::PathBuf::from(&output_path);
        if let Some(parent) = dest.parent() {
            if !parent.as_os_str().is_empty() {
                if let Err(e) = std::fs::create_dir_all(parent) {
                    return Value::String(format!(
                        "failed to create directory {}: {}",
                        parent.display(),
                        e
                    ));
                }
            }
        }
        if let Err(e) = std::fs::copy(&built_path, &dest) {
            return Value::String(format!(
                "failed to install executable at {}: {}",
                output_path, e
            ));
        }
        Value::String(String::new())
    })))
}
