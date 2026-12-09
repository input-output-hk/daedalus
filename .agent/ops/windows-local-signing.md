# Local Windows signing with DRT

DRT can sign PE files on Linux with a locally attached PKCS#11 token. It uses
Rust for orchestration, osslsigncode 2.13/OpenSSL 3 for Authenticode and RFC3161,
and libp11 to reach the vendor module. The private key stays on the token.
No DRT command rotates, changes, resets or initializes a PIN. A failed hardware
operation is not retried automatically; an expired PIN must be handled by the
operator outside DRT.

## Nix and jail setup

The tested hardware is a USB SafeNet eToken 5110 SC / ID Prime MD, using SAC
10.7.77 `libeToken.so.10.7.77`. It is not a Luna network HSM and needs no NTLS
setup. The vendor module requires OpenSSL 1.0/1.1 even when the signing program
uses OpenSSL 3. The optional package confines OpenSSL 1.1 to the module's RPATH;
it does not change DRT's default crypto dependencies. Upgrade/revalidate the
vendor client separately to remove this end-of-life dependency.

On the host, start `pcscd.socket`. For a Bubblewrap jail use:

```sh
--ro-bind /run/pcscd /run/pcscd \
--setenv PCSCLITE_CSOCK_NAME /run/pcscd/pcscd.comm
```

Read-only mounting permits bidirectional Unix-socket connections. Host pcscd
handles the USB device; direct USB passthrough was not needed in the live test.

Supply the existing vendor-library directory explicitly. The build copies only
an allowlist of top-level shared libraries, never the whole safeclient checkout,
PIN files, SSH config or .p12 files. Vendor binaries are not committed here.
The unfree opt-in below applies to this build; the legacy OpenSSL exception is
scoped to the optional module's dependency package set.

```sh
export SAFENET_LIB_DIR="$HOME/work/se7en/safeclient-nix/new-token"
NIXPKGS_ALLOW_UNFREE=1 nix build --impure .#safenet-pkcs11 \
  --out-link "$HOME/work/se7en/daedalus-signing/safenet-pkcs11"
export WIN_PKCS11_MODULE="$HOME/work/se7en/daedalus-signing/safenet-pkcs11/lib/libeToken.so.10.7.77"
nix develop .#release-cli
cargo build --manifest-path release-cli/Cargo.toml
export PATH="$PWD/release-cli/target/debug:$PATH"
drt windows inspect
```

The release-cli shell supplies signing tools and `WIN_PKCS11_ENGINE`. The Nix
packaged DRT wrapper supplies those dependencies too, including when used from
the ops shell. An independently installed vendor module can instead be selected
directly with `WIN_PKCS11_MODULE`; it must have its own dependencies available.

## Certificate, key and PIN selection

Choose the exact token and private key ID from the public certificate listing.
Do not select the first available key. Use a PKCS#11 URI, for example:

```sh
export WIN_PKCS11_KEY='pkcs11:token=IOG%20Singapore%20PTE%20Ltd;id=%c8%8c%ab%45%56%b9%2d%37%40%c7%f0%6a%7d%59%f2%27%32%cc%b4%c7;type=private'
export WIN_SIGN_CERT=/absolute/path/to/signing-certificate.pem
export WIN_SIGN_CHAIN=/absolute/path/to/intermediate-certificates.pem
export WIN_SIGN_PIN_FILE=/absolute/path/to/existing-pin-file
```

`WIN_SIGN_CERT` is a public PEM leaf certificate, optionally followed by its
intermediates; `WIN_SIGN_CHAIN` is optional when the chain is already included.
Existing safeclient public certificate PEMs can be reused. To export an
intermediate from the token without logging in:

```sh
pkcs11-tool --module "$WIN_PKCS11_MODULE" --slot 0 --read-object --type cert \
  --id 7b0f360b775f76c94a12ca48445aa2d2a875701c --output-file intermediate.der
openssl x509 -inform DER -in intermediate.der -out intermediate.pem
```

The key URI must include token and ID and cannot contain PIN attributes. DRT
passes the PIN **file path** to osslsigncode, never the PIN value. Keep the file
outside the checkout and store. `WIN_TIMESTAMP_URL` overrides the required
RFC3161 service (default `http://timestamp.digicert.com`). `WIN_SIGN_CA_FILE`
optionally supplies custom trust roots for signer and timestamp verification;
otherwise the system trust bundle is used. Certificate validity and the exact
leaf fingerprint are checked; verification failure leaves no published output.
`WIN_SIGN_DESCRIPTION` and `WIN_SIGN_URL` configure the signature description
and publisher URL (defaults: `IOG signed file`, `https://iog.io`). The matching
CLI options are `--description` and `--publisher-url`.
Pilot code signing is refused before token access. `sign-stream` reserves stdout
for verified binary bytes; logs, including those enabled by `RUST_LOG`, use stderr.

## File and installer commands

```sh
drt windows sign --input unsigned.dll --output signed.dll
drt windows sign-stream < unsigned.exe > signed.exe
drt sign installers/preprod --version <gitrev-or-tag> --env preprod --skip-gpg \
  --skip-darwin --skip-darwin-legacy
```

File mode preserves the input and refuses to overwrite an existing output. It
publishes the output only after signature/chain/timestamp verification. Stream
mode emits no stdout bytes on failure, but the caller's shell redirection will
still create/truncate its output file. Keep diagnostics separate from binary
stdout. The installer builder uses temporary `.signed` files and replaces each
input only after success.

`drt sign` creates the directory and resolves the requested Daedalus revision or
tag through Nix. It writes `meta.json`, obtains the selected payload through the
Nix cache or a build, signs bundled EXEs/DLLs/NODEs and the uninstaller, runs NSIS,
then signs the final installer. No Hydra download is required. The selected
revision must contain the local signing builder integration; a tag is not needed.
Use the commit hash while testing before tagging. An existing signed installer
is verified against WIN_SIGN_CERT and retained; an unsigned/invalid one is
replaced only after a complete signed candidate is ready. Stale GPG signatures
are removed when their artifact is replaced. Existing release metadata must match
the requested source and environment. There is no Windows mode flag or SSH backend.
Add `--skip-linux` for a Windows-only run. `--skip-windows` skips obtaining Windows
entirely; `--skip-code-sign` obtains unsigned installers through Nix instead.

For GPG signing with this checkout's dedicated `GNUPGHOME`, a missing pinentry
is avoided by DRT's `--pinentry-mode loopback` invocation. Set
`export GPG_TTY="$(tty)"` in the interactive signing shell. GPG prompts in the
terminal. Keep its passphrase separate from the HSM PIN.

## Validation evidence (2026-12-04)

- Full Rust suite and Nix-packaged DRT checks passed: 62 tests, one existing
  ignored test. Clippy passed with warnings denied. Nix tests receive the exact
  Windows builder source explicitly, outside the filtered Rust source tree.
- The companion flake at `~/work/se7en/daedalus-signing` uses this local worktree
  as a path input and re-exports its ops shell. Validated the default shell,
  packaged Windows commands and ops tool availability. Private operator files
  remain ignored; the Daedalus path input itself includes ignored build caches.
- Isolated tests cover output preservation, verification failure, expired-PIN
  diagnostics, binary streams, public-only inspection, source protocol gating,
  direct Nix assembly, signature-based reruns and local-only builder routing.
- Built the filtered SafeNet module and inspected the real IOG token through
  the read-only PC/SC mount using `drt windows inspect`.
- Signed a disposable copy of `liteFirewall.dll` with the token using the
  existing PIN file. Verified signer fingerprint, certificate chain and DigiCert
  RFC3161 timestamp with osslsigncode. The input still matched the repository
  DLL byte for byte. No PIN change was attempted; no expired PIN was reported.
- Smoke artifact: `/tmp/drt-windows-smoke.128abs/signed.dll` (ephemeral).
- Complete Daedalus installer reconstruction and native Windows trust/UI
  acceptance were not exercised. No release artifacts were uploaded/published.

## Rust library investigation

`cryptoki` can load this PKCS#11 module directly and sign data. Its current
0.12.1 API differs from older examples. `authenticode` 0.6.0 supplies PE hashing
and signature parsing, not a complete external-key signing/timestamp pipeline.
Those crates alone do not replace osslsigncode's format/verification work.
This implementation adds no Rust dependencies and does not export the token key.
