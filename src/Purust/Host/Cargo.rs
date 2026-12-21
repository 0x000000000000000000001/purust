// Handwritten FFI for Purust.Host.Cargo (Rust host).
pub fn buildCargoBinary(
    out_dir: &str,
    bin_name: &str,
    release: bool,
    output_path: &str,
    quiet: bool,
) -> String {
    let manifest_path = std::path::Path::new(out_dir).join("Cargo.toml");
    let mut cmd = std::process::Command::new("cargo");
    cmd.arg("build")
        .arg("--manifest-path")
        .arg(&manifest_path)
        .arg("--bin")
        .arg(bin_name);
    if release {
        cmd.arg("--release");
    }
    if quiet {
        cmd.arg("--quiet");
    }
    if std::env::var_os("RUST_MIN_STACK").is_none() {
        cmd.env("RUST_MIN_STACK", "33554432");
    }
    let resolve_abs = |raw: &str| -> String {
        let p = std::path::Path::new(raw);
        let abs = if p.is_absolute() {
            p.to_path_buf()
        } else {
            std::env::current_dir().map(|cwd| cwd.join(p)).unwrap_or_else(|_| p.to_path_buf())
        };
        abs.to_string_lossy().into_owned()
    };
    let append_flag = |var: &str, extra: &str| -> String {
        match std::env::var(var) {
            Ok(cur) if !cur.trim().is_empty() => format!("{} {}", cur.trim(), extra),
            _ => extra.to_owned(),
        }
    };
    let pgo_gen = std::env::var("PURUST_PGO_GENERATE").unwrap_or_default();
    let pgo_use = std::env::var("PURUST_PGO_USE").unwrap_or_default();
    if !pgo_gen.trim().is_empty() {
        let flag = format!("-Cprofile-generate={}", resolve_abs(pgo_gen.trim()));
        cmd.env("RUSTFLAGS", append_flag("RUSTFLAGS", &flag));
        if cfg!(target_os = "macos") {
            cmd.env("CFLAGS", append_flag("CFLAGS", "-fno-profile-generate"));
        }
    } else if !pgo_use.trim().is_empty() {
        let flag = format!(
            "-Cprofile-use={} -Cllvm-args=-pgo-warn-missing-function",
            resolve_abs(pgo_use.trim())
        );
        cmd.env("RUSTFLAGS", append_flag("RUSTFLAGS", &flag));
        if cfg!(target_os = "macos") {
            cmd.env("CFLAGS", append_flag("CFLAGS", "-fno-profile-use"));
        }
    }
    let output = match cmd.output() {
        Ok(o) => o,
        Err(e) => return format!("failed to execute cargo: {}", e),
    };
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr).trim().to_string();
        let stdout = String::from_utf8_lossy(&output.stdout).trim().to_string();
        let detail = if !stderr.is_empty() { stderr } else { stdout };
        return if !detail.is_empty() {
            format!("cargo build failed:\n{}", detail)
        } else {
            format!("cargo build failed with status {}", output.status)
        };
    }
    if !pgo_use.trim().is_empty() && !quiet {
        let stderr = String::from_utf8_lossy(&output.stderr);
        let missing: Vec<&str> = stderr
            .lines()
            .filter(|l| l.contains("no profile data available"))
            .collect();
        eprintln!("[purust] pgo: {} missing-function warnings", missing.len());
        for line in missing.iter().take(5) {
            eprintln!("[purust] pgo: {}", line.trim());
        }
    }
    let profile_dir = if release { "release" } else { "debug" };
    let target_dir = match std::env::var("CARGO_TARGET_DIR") {
        Ok(v) if !v.is_empty() => std::path::PathBuf::from(v),
        _ => std::path::Path::new(out_dir).join("target"),
    };
    let exe_name = if cfg!(windows) {
        format!("{}.exe", bin_name)
    } else {
        bin_name.to_owned()
    };
    let built_path = target_dir.join(profile_dir).join(exe_name);
    if !built_path.exists() {
        return format!(
            "cargo succeeded but expected binary was not found at {}",
            built_path.display()
        );
    }
    let dest = std::path::PathBuf::from(output_path);
    if let Some(parent) = dest.parent() {
        if !parent.as_os_str().is_empty() {
            if let Err(e) = std::fs::create_dir_all(parent) {
                return format!(
                    "failed to create directory {}: {}",
                    parent.display(),
                    e
                );
            }
        }
    }
    if let Err(e) = std::fs::copy(&built_path, &dest) {
        return format!("failed to install executable at {}: {}", output_path, e);
    }
    String::new()
}
