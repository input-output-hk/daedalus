# Implementation plan

Use the existing DRT Rust application and `nix develop .#release-cli`.
Add a small `windows` module using `std::process::Command` and `tempfile` (already
dependencies), with a Clap command group and explicit file/environment options.
Delegate Authenticode and RFC3161 to pinned osslsigncode 2.13 and libp11's engine.
Use OpenSC for public discovery, never `--test`, `--change-pin` or token setup.

Create candidate output in a destination-local temporary directory, run
osslsigncode verification with the selected leaf's SHA-256 fingerprint, then use
no-clobber persistence. In streaming mode buffer stdin/output in private temporary
files; keep subprocess output off binary stdout. Child failure aborts immediately.
Recognize PIN expiry in diagnostics and tell the operator to handle it externally.

Make local Windows signing the only Windows backend for `drt sign`; forward a
dedicated local signer path into the installer builder. The builder executes `drt windows sign-stream`
for each binary. DRT passes its own executable path so recursive invocations use
the same binary. Remove the `--windows` flag and WIN_SIGN_HOST/SSH path. Direct
builder invocation uses `drt` from PATH if no explicit signer path is supplied.
Retain the revision protocol gate and sequential token operations.

The pre-tag 11.6.4 workflow now uses feature 006's required `--version` revision
or tag, direct Nix acquisition and generated meta.json. No Windows-only flake
override or manual metadata edit is needed.

Extend release-cli/ops Nix environments with signing executables and configure
the engine path on the packaged DRT wrapper. The vendor derivation accepts an
explicit external library directory only in impure evaluation and filters it to
top-level shared libraries before copying to the store. It must never copy PIN
files, .p12 files, SSH configuration or the containing safeclient checkout.
Build OpenSSL 1.1 using a narrowly scoped package-set exception, only for this
optional module. Do not change the global project OpenSSL or insecure policy.

Constitution: spec/plan/tasks precede implementation; release identities stay
unchanged; Rust/Nix retained; hardware/private material stays external; meaningful
boundary tests required. This user-authorized feature includes disposable local
signing tests, not publication or production installer signing.

Checks: cargo fmt/check, module and integration tests, clippy for changed code,
Nix formatting/evaluation, real public discovery and a disposable signing smoke.
If a check fails, explain and ask before implementing a different approach.

The operator additionally requested a companion flake in their existing
`daedalus-signing` repository (the user moved it up from `drt`). Re-export this checkout's ops shell as the
default and ops devshells and its DRT package as default/drt, without duplicating
the ops tool list or banner. Use an absolute local path input for now, as
requested. Path snapshots include ignored files, so keep all credentials outside
the Daedalus input tree (verified absent during setup).
Update only the `use flake` destination in the existing direnv credential loader.
Validate the lock, shell/tool availability and DRT local-signing help. The user
explicitly deferred changing the input to remote master until this works.
