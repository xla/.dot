# Frozen package portability

Run from this directory with a trusted snapshot named `xla-rust-style`. Both drivers check [the frozen manifest](../manifest.sha256) before executing package code.

## Native Rust 2021 replay

[native.py](native.py) needs Python 3.9+, `rustc`, `rustfmt` and a working native linker. Use the following command in Windows PowerShell with a configured Rust toolchain and linker.

```powershell
py -3 native.py --out native-results.json
```

On Linux or macOS use the same script with Python 3.

```sh
python3 native.py --out native-results.json
```

The default package is the frozen sibling if present, otherwise the repository's `.agents/skills/xla-rust-style`. To use another matching installation, append `--skill PATH`. The runner invokes only Rust tools and test executables directly. It requires no shell utilities, Cargo, Git, downloaded crates or patch executable.

The script pins the manifest and all three fixture hashes. It checks the package file list, then applies each exact patch in memory and compiles verified source copies in a temporary path containing spaces. It accepts consistently CRLF-encoded text by normalizing to LF before hashing and records the number of files normalized. Mixed endings are rejected. Compiler outputs remain in the temporary directory.

The JSON report includes platform, versions, checksums, formatter status, external contract counts and unit-test counts. Exit 0 means all three fixtures passed, 1 indicates a failed case, and 2 indicates blocked setup or an integrity error. This independent replay covers the original trusted examples. It does not grade arbitrary submissions or establish native support for the POSIX shell checker.

On macOS with Rust 1.99.0, all three format checks, six contract tests and six unit tests passed. The same checks passed in a simulated installation with all 26 pinned inputs converted to CRLF. Separate controls rejected a modified manifest, entry point, contract, patch, mixed line endings and an extra package file before compilation. The simulation provides no direct Linux or Windows runtime evidence.

## POSIX checker replay

```sh
python3 run.py --skill "$HOME/.agents/skills/xla-rust-style" --out results.json
```

For an individual CI job, append `--toolchain stable` or repeat that flag with additional installed toolchain names. The default selects all installed rustup toolchains. A local compiler, linker, Python 3.9+, Git, POSIX `patch` and the Unix tools used by the public checker are required. `--jobs 1` serializes execution. Run only trusted packages and fixtures. The checker compiles and executes Rust test binaries.

## What runs

- **Package integrity** checks every file hash, exact name, all seven prompt files and all eleven local links, before and after the runs. The package is copied alone. The driver and archived answer patches remain external.
- **Installations** use an isolated copy, a path with spaces in both installation and submission, a directory symlink, a clean Git clone of a one-commit snapshot, a read-only skill plus read-only submission, and an executable allowlist. The read-only profile verifies denied writes. It needs a normal non-root account. A separate writable scratch area receives compiler outputs. Each run gets an empty home. The checks reject modified candidate contents and leftover checker scratch directories.
- **Public checker** runs the original unchanged `evals/check.sh` from all six profiles against the three compiled cases. The reference patches come from `updated/gpt-6.3-astra/low/{case}/change.diff` in the external evidence archive `gpt-6-evidence.zip`. This is deterministic replay, independent of any new live model scores. The script uses the toolchain's own rustfmt and never silently substitutes an installed formatter from a different toolchain.
- **Edition probes** compile and execute the same three reference submissions and external contract tests using `rustc` directly, once per toolchain, edition and case. The unchanged checker specifies 2021. Edition probes do not claim that the checker supports other editions. For the 2018 shelf case the runner preserves the compiler error and, only on a missing `TryFrom`, imports the trait explicitly in a temporary module, unit tests and contract copy. A passing adapted probe records `source_adapted: true`. Other supported combinations use the original files. These probes do not run rustfmt.
- **Restricted shell** separately exercises genuine Bash restricted mode on the first selected toolchain when Bash is present. The narrower PATH profile uses ordinary POSIX sh with a command allowlist. This limits command lookup and is not a security sandbox.
- **Offline** runs execute only local builds and clones with `CARGO_NET_OFFLINE=true`. The recorded macOS run also inherited disabled network access from its host sandbox. A new CI job must supply its own network isolation to prove this property independently.

## Reading the results

The POSIX evidence file `results.json` records installed compiler and formatter versions, all case outcomes, adaptation flags and diagnostics. Columns with no toolchain support are reported explicitly. The default exit code is nonzero for any unexpected failure, manifest mismatch or absence of a passing public checker. `--strict` also fails on blocked or unsupported profiles and edition adaptations. A successful replay does not validate a fresh response, automatic skill selection, subjective code quality or a different operating system.

## Original host coverage

All six installation profiles preserved 22 files, seven prompts and eleven links. Of 111 unique execution probes, 83 passed unchanged, four passed after edition adaptation, 18 were blocked and six were unsupported.

| Probe | Pass | Exception |
| --- | ---: | --- |
| Unmodified 2021 checker | 54 | 18 blocked on 2026-04-13 nightly, which lacked rustfmt |
| Direct compilation and tests | 29 unchanged, 4 adapted | 2018 shelf required explicit TryFrom imports in all four toolchains. 1.81 rejected all three edition 2024 probes. |
| Restricted Bash | 0 | The shell forbade the checker's directory change in all three cases. The allowlisted POSIX shell passed on all three complete toolchains. |

The 17 December 2026 run used Apple Silicon macOS. Docker Desktop’s configured Unix socket did not exist and `docker info` returned an error. No Windows VM, native Windows host or Wine runtime was available. Linux and Windows remain **unverified**. No services were started, packages installed or images fetched. The run covered local shell access with inherited network isolation. It did not test an unrestricted network-enabled host.

The bundled patches matched the prior evidence archive byte for byte. Separate negative controls changed the entry point, an individual reference and the shell checker in turn. The manifest check rejected each modification.

## Pinned formatter retry

All 18 initially blocked 2021 checker cases passed with the matching nightly formatter in a temporary directory. The retry covered precisely the original six profiles and three cases. It used the installed `rustc 1.97.0-nightly (14196dbfa)` and the official `rustfmt 1.9.0-nightly (14196dbfa3)`. Across both runs, all 72 checker combinations passed. Counting each combination once, 101 of 111 probes passed unchanged, four required the edition adaptation and six remained unsupported. The original records are preserved separately.

To reproduce on Apple Silicon macOS with this pinned compiler already installed, supply the [official formatter archive](https://static.rust-lang.org/dist/2026-04-13/rustfmt-nightly-aarch64-apple-darwin.tar.xz) to [retry_pinned.py](retry_pinned.py).

```sh
python3 retry_pinned.py --archive /path/to/rustfmt-nightly-aarch64-apple-darwin.tar.xz \
    --out retry-pinned.json
```

The retry checks SHA-256 against the installed distribution manifest and the pinned digest in the script. It extracts only the formatter executable using `tar` and checks the compiler and formatter revisions. The archive was downloaded separately. The replay ran with network access disabled. The installed Rust toolchains were unchanged.
