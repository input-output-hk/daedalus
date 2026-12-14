# Local Windows HSM signing in DRT

## Scope and user stories

1. As a release operator on Linux, I can inspect a locally attached PKCS#11
   token and sign one Windows PE file without SSH or exporting its private key.
   Given the mounted host PC/SC socket and vendor module, token inspection lists
   public certificates without logging in. Signing uses an explicitly selected
   certificate/key and PIN file, SHA-256 and an RFC3161 timestamp.
2. As a release operator, `drt sign` uses local Windows signing by default.
   Every bundled EXE/DLL/NODE, the uninstaller and final NSIS installer pass
   through the same local signer. There is no Windows SSH backend or mode flag.
3. As an operator, I retain control of credentials and PIN lifecycle. No command
   changes, resets, initializes or rotates a PIN. Expiry or authentication failure
   stops the operation without a retry. Files are published only after verification.

## Requirements

- FR-001: expose `drt windows inspect`, `sign` and a binary stdin/stdout adapter.
- FR-002: runtime configuration selects module, key URI, certificate PEM, PIN file,
  optional chain, timestamp URL and optional verification CA bundle. No embedded
  credential paths, PIN values, vendor blobs or macOS keys in Git/Nix sources.
- FR-003: use maintained pinned Nix osslsigncode/libp11/OpenSSL for Authenticode;
  provide an opt-in vendor-library derivation with its own OpenSSL 1.1 dependency.
- FR-004: never overwrite an input or existing output; verify the completed
  signature before atomically publishing output. Stream mode reserves stdout for
  signed binary bytes and reports errors on stderr.
- FR-005: installer signing uses the local signer by default, unless Windows or
  code signing is skipped. Remove the Windows mode flag and SSH signing path.
- FR-006: report expired PINs without changing them or falling back to another
  backend. Do not automatically repeat a failed hardware operation.
- FR-008: select the release source explicitly before tagging, using the required
  git revision/tag interface in feature 006. No metadata edit or separate
  Windows-only source override is required.
- FR-007: provide a companion `flake.nix` in the operator's existing
  `/home/sam/work/se7en/daedalus-signing` repository (moved up from `drt` by the
  user during setup). Its local Daedalus
  worktree input supplies DRT and the ops devshell, with a later switch to master.
  Keep its credential loader and private files outside the Nix source snapshot.

## Acceptance and limits

Validate CLI parsing, failure preservation, binary stream integrity and builder
routing with isolated mock commands. Exercise read-only discovery against the
real token; perform a disposable PE signing smoke if the configured PIN works.
Document independently whether live signing and complete installer packaging
were tested. macOS signing, native Windows trust/UI acceptance, PIN management,
vendor client upgrade and release publication are outside this feature.

## Worktree decision

The user explicitly chose the current `001-macos-local-release` worktree after
allocation of sibling branch 005. Feature artifacts therefore use 005 here;
the unused sibling has no implementation changes. No automatic commit or push.
