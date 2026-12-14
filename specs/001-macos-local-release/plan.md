# Implementation plan: local macOS signing from unsigned CI packages

The operator requested one `drt sign DIR --version REV --env CLUSTER` workflow,
no remote signing, no required Hydra fetch, and a branch ready for their first
full Windows/macOS test. This supersedes the earlier separate Hydra app-export
and explicit backend-mode design. Feature 006 owns source resolution/acquisition;
feature 005 owns Windows signing. Existing research remains useful evidence.

## Source and packaging

Resolve one source commit/NAR hash. For both Darwin architectures, locate its
exact revision in Hydra, wait for the requested installer job if unfinished,
and download its unsigned native PKG with mandatory SHA-256 verification. No eval
means an error; failed jobs stop. Do not build via Nix/SSH as a fallback.
Use its PKG as the template: preserve Installer scripts,
identifiers, install location, Distribution, minimum OS and unrelated metadata.
Never execute imported scripts or application code on the release host.

`macos/package.rs` validates and streams the XAR entries into a private workspace.
`macos/cpio.rs` handles bounded odc/newc payload extraction and odc emission,
rejecting traversal, colliding paths, external links and special files. Preserve
modes, empty directories, safe links, hardlinks, timestamps and uniform ownership.
Restore original payload permissions and explicitly normalize newly generated
signature directories/files to 0755/0644 so restrictive operator umasks do not
make installed CodeResources unreadable. Test the emitted archive after simulating
restrictive workspace modes, without changing the test process's global umask.
Drop only the native signing script's existing `Contents/Resources/app/result`
symlink cleanup. Mixed ownership and unsupported payload formats fail explicitly.

Sign the standalone app with apple-codesign 0.29.0, hardened runtime and the selected
source's entitlements for the launcher, all Mach-O executables in Contents/MacOS
(including Electron Frontend and the backends), and nested Electron child apps.
This preserves installers/codesign.sh's executable policy. Verify every Mach-O
signature after signing. Regenerate Payload/Bom and payload size/count metadata.
Sign the isolated extracted app in place: nested bundle signature files created
under Resources must exist during the outer resource walk. Signing to a different
tree can omit newly generated CodeResources from the outer seal.
Use pinned open-source libarchive for XAR assembly and bomutils for native BOMs.
Disable XAR member compression: the gzip cpio Payload and Scripts streams must
be stored as application/octet-stream, matching native pkgbuild. Extra XAR
compression passes generic extraction but fails PackageKit's BOMCopier.
Validate this encoding before accepting a rebuilt/existing release package.
The bomutils override fixes its zero-length link allocation write, hidden-file
omission and symlink target whitespace parsing; keep compiler hardening enabled.
Sign the outer PKG with the Installer identity and apply the independently tested
native prehashed XAR RSA correction. Verify container signatures and payload hashes.

Pilot remains explicitly unsupported until its compact shared-code layout and
profile seals have native acceptance evidence. This feature does not replace it
with copies or silently sign incomplete profile shells.

## Credentials and state

Runtime-only settings: `APPLE_TEAM_ID`, `APPLE_CODESIGN_P12`/`APPLE_CODESIGN`,
`APPLE_SIGN_P12`/`APPLE_SIGN`, and the operator's existing
`APPLE_NOTARY_USER`/`APPLE_NOTARY_PASS` (Apple ID/app-specific password).
Use Apple's `/notary/v2/asp` token exchange documented in upstream
apple-platform-rs PR 310, then the same Notary v2 submission/status/log API and
temporary-credential S3 upload. The pinned library has no password constructor,
so use a small Rust adapter rather than vendoring the signing libraries or
requiring a Mac. Cache short-lived tokens in memory, never persist credentials,
disable HTTP redirects, redact HTTP errors and never send bearer credentials to
the separate log-download URL. Test this protocol with a local mock server.
A partial user/password pair is an error; a complete pair takes precedence.
`APPLE_NOTARY_KEY_FILE` remains an optional alternative (the library's unified
App Store Connect JSON key). `drt macos encode-notary-key` converts an existing
.p8/issuer/key ID into a new mode-0600 JSON file. Passwords are never CLI arguments,
Nix inputs or checkpoint data. Check certificate roles, validity, Apple chain,
team and private/public key matching before signing. Do not access the operator's
private signing checkout or connect to their Mac.

Use `.drt-macos/SYSTEM/` under the locked release directory. Atomically persist
input/policy/certificate bindings, the completed signed-package digest, upload
intent, submission ID, Accepted/rejected result and final stapled digest. Work
before the signed-package checkpoint can be safely rebuilt; no upload has begun.
Validate checkpoint outputs on resume. Persist intent before upload and the
public submission ID before S3 upload, for both authentication modes. A failed
upload with a known ID requires APPLE_NOTARY_RETRY_UPLOAD=1 to authorize a new
submission of unchanged signed bytes; retain all previous IDs. If a crash
loses the submission ID, refuse another upload: the operator supplies
`APPLE_NOTARY_SUBMISSION_ID` and DRT verifies Apple's log against these exact bytes.
Timeout resumes polling the known ID. Rejection retains diagnostics and never
staples. Ticket propagation retries reuse the Accepted submission. Keep submitted
and stapled package hashes distinct. Never enroll intermediates in installer discovery.

## Verification and operator test

Use `nix develop .#release-cli`, Rust tests, denied-warning Clippy, targeted
formatting and `nix build .#drt`. Test both architectures with synthetic nested
apps, native XAR signing and corrected RSA/CMS verification, payload/BOM/metadata
preservation, bounded extraction, and failure injection for upload/poll/stapling.
Those tests establish readiness for the operator test, not native Apple acceptance.

The operator signs the actual release on their provisioned Linux host, then runs
`drt macos validate-package --input PKG --sha256 SHA --output NEWDIR` on their Mac.
An explicit `--install --installed-app PATH` checks installation and nested app
signatures after successful signature/Gatekeeper/stapler checks. Launch, upgrade,
offline/quarantine and receipts/ownership checks remain part of native acceptance.
Do not publish or tag based only on synthetic tests. Commits are now explicitly
authorized; pushing remains the operator's action.
