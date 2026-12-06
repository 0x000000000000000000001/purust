# Security policy

## Supported versions

During `0.x`, security fixes target the latest development revision on `edge` /
`main`. There is no LTS branch before `1.0.0`. Old checkouts, generated Cargo
workspaces, and caches are not supported after a superseding release.

## Reporting a vulnerability

Report suspected vulnerabilities privately through GitHub's security advisory
form:

<https://github.com/0x000000000000000000001/purust/security/advisories/new>

Do not open a public issue, discussion, or pull request before the maintainers
have had a chance to assess the report.

Please include, when possible:

- affected `purust` version or commit SHA;
- host (`native`, `js`, or `rust`) and platform;
- `rustc` / `cargo` and Node.js versions;
- a minimal reproduction, generated Rust output, or corpus hash;
- expected and actual impact;
- whether the issue affects the compiler, generated Rust code, runtime crate
  (`perceus_ptr` / `purust_core`), FFI integration, or packaged artifacts.

## Scope

Examples of in-scope reports:

- arbitrary code execution or unexpected file writes caused by the compiler;
- memory safety violations (`unsafe` misuse, use-after-free, data races in
  `--threaded` mode) in generated Rust or the runtime crates;
- incorrect FFI bridging or runtime behavior with a security impact;
- vulnerabilities in the published npm package or bootstrap artifacts;
- supply-chain issues in pinned build inputs (`bootstrap-sources.json`).

General performance, compatibility, and missing-FFI reports are normal bugs and
can use the public issue tracker. Do not include secrets, private keys, or
personal data in any report.

## Response

Reports are handled on a best-effort basis. Maintainers will acknowledge the
report, reproduce it, agree on a disclosure timeline where practical, and credit
the reporter unless anonymity is requested. No response-time SLA is offered for
the `0.x` series.

## Safe harbor

Good-faith research that respects user privacy, avoids destructive testing, and
does not access data beyond what is needed to demonstrate the issue is welcome.
Do not test against systems or data you do not own or have permission to use.
