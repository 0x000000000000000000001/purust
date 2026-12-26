// Handwritten FFI for Purust.Host.Cargo (Rust host).
fn detect_rustc_host_triple() -> Option<String> {
    let out = std::process::Command::new("rustc").arg("-vV").output().ok()?;
    if !out.status.success() {
        return None;
    }
    let stdout = String::from_utf8_lossy(&out.stdout);
    for line in stdout.lines() {
        if let Some(rest) = line.strip_prefix("host:") {
            let trimmed = rest.trim();
            if !trimmed.is_empty() {
                return Some(trimmed.to_owned());
            }
        }
    }
    None
}

pub fn buildCargoBinary(
    out_dir: &str,
    bin_name: &str,
    release: bool,
    output_path: &str,
    quiet: bool,
    locked: bool,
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
    if locked {
        cmd.arg("--locked");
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
    let target_triple = if !pgo_gen.trim().is_empty() || !pgo_use.trim().is_empty() {
        let triple = detect_rustc_host_triple();
        if let Some(ref t) = triple {
            cmd.arg("--target").arg(t);
        }
        triple
    } else {
        None
    };
    let mut extra_rustflags: Vec<String> = Vec::new();
    if !pgo_gen.trim().is_empty() {
        extra_rustflags.push(format!("-Cprofile-generate={}", resolve_abs(pgo_gen.trim())));
        let cur_flags = std::env::var("RUSTFLAGS").unwrap_or_default();
        let has_lto = cur_flags.contains("-Clto") || cur_flags.contains("-C lto");
        let lto_env = std::env::var("PURUST_RELEASE_LTO").unwrap_or_default();
        let gen_lto_env = std::env::var("PURUST_PGO_GEN_LTO").unwrap_or_default();
        if target_triple.is_some()
            && lto_env.trim() == "fat"
            && gen_lto_env.trim() != "fat"
            && !has_lto
        {
            extra_rustflags.push("-Clto=thin".to_owned());
        }
        if cfg!(target_os = "macos") {
            cmd.env("CFLAGS", append_flag("CFLAGS", "-fno-profile-generate"));
        }
    } else if !pgo_use.trim().is_empty() {
        extra_rustflags.push(format!(
            "-Cprofile-use={} -Cllvm-args=-pgo-warn-missing-function",
            resolve_abs(pgo_use.trim())
        ));
        if cfg!(target_os = "macos") {
            cmd.env("CFLAGS", append_flag("CFLAGS", "-fno-profile-use"));
        }
    }
    let release_strip = std::env::var("PURUST_RELEASE_STRIP").unwrap_or_default();
    let release_strip = release_strip.trim();
    if release
        && pgo_gen.trim().is_empty()
        && matches!(release_strip, "symbols" | "debuginfo" | "none")
    {
        let cur_flags = std::env::var("RUSTFLAGS").unwrap_or_default();
        if !cur_flags.contains("-Cstrip") && !cur_flags.contains("-C strip") {
            extra_rustflags.push(format!("-Cstrip={}", release_strip));
        }
    }
    if !extra_rustflags.is_empty() {
        cmd.env("RUSTFLAGS", append_flag("RUSTFLAGS", &extra_rustflags.join(" ")));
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
    let built_path = match target_triple {
        Some(ref t) => target_dir.join(t).join(profile_dir).join(exe_name),
        None => target_dir.join(profile_dir).join(exe_name),
    };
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
