# Research and Decision Record

**Date**: 2026-11-06 | **Checkout**: `8d961fa48`

## Local evidence

- `flake/lib/builders/darwin.nix` downloads upstream Darwin Electron archives,
  builds native modules, bundles backend executables/dylibs, and creates an
  `Applications/<name>.app` package output. It also performs ad-hoc signing.
- `perSystem/darwin.nix` exports `daedalus-<cluster>`, `installer-<cluster>` and
  `makeSignedInstaller-<cluster>` only on native Darwin systems.
- `flake.nix` publishes native Darwin installer jobs for both architectures;
  `supportedSystems` does not include `aarch64-linux`.
- `release-cli/src/sign.rs::code_sign_macos` invokes a pinned flake's
  `makeSignedInstaller` over SSH; it does not upload the fetched unsigned `.pkg`
  as the source of app signing. It calls remote `notarytool`/`stapler` and downloads
  the final result. The new flow must consume the fetched payload directly.
- `release-cli/src/fetch.rs` selects installers by Hydra job and file extension.
  New payload types need explicit selection and mandatory hashes, not just another
  accepted extension. `installers.rs` infers final platforms from filenames.
- `release-cli/src/main.rs` and `installers.rs` use unsigned-companion/file
  heuristics for existing signing recovery. New macOS readiness requires explicit
  digest-bound stages; do not generalize that heuristic to payload archives.
- Standalone packaging invokes `pkgbuild --component` and `productbuild --product`
  and includes a preinstall script removing the previous product app. Effective
  generated metadata needs a baseline; source flags alone are not the full format.
- `perSystem/pilot-darwin.nix` exports `daedalus-pilot-layout` with `Shared` and
  three app shells. Its package disables bundle relocation and postinstall
  materializes shared files using `packaging/darwin/pilot-hardlink-payload.sh`.
  Signing the empty shells alone is insufficient to prove the installed views.
- `installers/entitlements.xml` enables executable-memory/JIT and dyld environment
  settings. Preserve intentional policy; evaluate per-code applicability.
- `installers/data/plist` lists historical macOS releases. Preserve the current
  effective policy pending baseline review; this feature does not expand OS support.

## Decisions

1. Keep compilation native on existing Darwin Hydra builders. Cross-compilation
   and replacement SDK work are potential follow-ups outside this feature.
2. Release on the existing Linux DRT host, with runtime secrets kept away from
   Hydra/Nix derivations. Use Rust library APIs rather than a second CLI service.
3. Export full product payloads using tar.gz plus a separately hashed manifest.
   A standalone product contains one app; Pilot contains the complete shared tree.
4. Keep final `.pkg` names and update platform mappings. Input archives never
   become public installer entries. Finalize GPG signatures/hashes after stapling.
5. Initial backend selection is explicit; keep the legacy path while equivalence
   and installed-artifact evidence is collected. No silent fallback.
6. Library/writer compatibility and Pilot signed views require early proofs.
   Experimental DRT inspection/signing commands now implement the operator side
   of those proofs. Production integration remains gated on the findings below.

## External evidence and limits

The agentic-nix MCP is working after the store configuration migration and client
restart. Exact sources for `apple-codesign` 0.29.0, `apple-xar` 0.20.0,
`apple-flat-package` 0.20.0, `embala-pkg` 0.0.1 and `x509-certificate` 0.24.0
were indexed and inspected. Compiled API usage is in `release-cli/src/macos.rs`.

- [`apple-codesign` 0.29.0](https://docs.rs/apple-codesign/0.29.0/apple_codesign/)
  documents direct Rust signing APIs and explicitly recommends validating output
  against Apple tooling. Its verifier does not reproduce all macOS execution rules.
- [`notarization`](https://docs.rs/apple-codesign/0.29.0/apple_codesign/notarization/)
  exposes `Notarizer`; [`stapling`](https://docs.rs/apple-codesign/0.29.0/apple_codesign/stapling/)
  exposes `Stapler` and XAR ticket support. This does not prove DRT's async/runtime
  or dependency compatibility.
- [Apple's Notary API](https://developer.apple.com/documentation/NotaryAPI)
  supports submission/upload credentials, status and logs without a macOS client.
- [`apple-flat-package` 0.20.0](https://docs.rs/apple-flat-package/0.20.0/apple_flat_package/)
  documents the XAR, cpio, BOM and metadata layers; its public surface is primarily
  readers/metadata, not a complete installer authoring API.
- [`embala-pkg` 0.0.1](https://docs.rs/embala-pkg/0.0.1/embala_pkg/)
  advertises cross-platform product package writing and lower-level BOM/XAR
  writers. Its documentation notes writer deficiencies in upstream primitives.
  Inspection found its high-level builder does not preserve symlinks, hardlinks,
  installer scripts or empty directories; its public BOM helper also skips links
  and empty directories. It buffers archive data in memory. It has not been
  adopted: a package writer choice remains open pending the compatibility proofs.

## Implementation evidence — 2026-11-07

`apple-codesign =0.29.0` and `apple-xar =0.20.0` are pinned in DRT's Cargo
manifest/lock. Both use MPL-2.0 and declare Rust 1.81. The project's Nix Rust
toolchain compiles them alongside the existing AWS SDK. `embala-pkg` is MIT,
edition 2021 with no declared MSRV; it is not a dependency. The lock adds the
Apple signing/notary dependency graph; the notary API has not been exercised.

`drt macos inspect-package` verifies the source digest when supplied, bounds the
XAR TOC before parsing, checks its checksum and signature integrity, and extracts
only metadata into generated safe filenames. It never unpacks Payload or runs
installer scripts. `drt macos sign-probe` signs a separate copy using the Rust
library, checks Developer ID role/team/validity/Apple chain, uses Apple's timestamp
service and verifies the resulting Mach-O or XAR signatures. Entitlements require
an explicit per-path policy. PKCS#12 bytes/password buffers are zeroized on drop.
Probe outputs are marked non-release-ready and rejected by installer discovery.
Neither command is the production release backend.

Synthetic Intel and ARM Mach-O fixtures exercise nested helpers, native addons,
resource seals, symlink preservation and unchanged inputs using a self-signed
test certificate. They establish library operation, not native execution,
Gatekeeper acceptance, valid package authoring or Developer ID notarization.
The full Rust suite including the RSA compatibility regression cases passes
54 unit tests and one integration test; one existing privileged pacman test
remains ignored. Clippy with denied warnings, targeted treefmt and Spec Kit
prerequisite checks pass. The updated Nix DRT package and documentation builds
also pass. The RSA correction rejects a mismatched private key without modifying
the native reference. No release secrets or live notary submissions were used.

### Native Hydra baseline

Evaluation <https://ci.iog.io/eval/129485> uses source
`8d961fa48ded99b752743b04cc2003cf15794c7d`, matching this feature's base.
Inspected ARM packages:

| Product | Build | SHA-256 |
| --- | --- | --- |
| Mainnet | 15521038 | `7852dc63d89e81e59643738c5794b9951839a4436a3bff638a4a85ec0c7eb564` |
| Pilot | 15521040 | `cf4da4e9b72d30be53ae2f2903571d29a35b8ec516e4557180b0c07d529df3f1` |

Mainnet is a product XAR containing a component package plus Distribution. The
component identifier is `org.Daedalusmainnet.pkg`, receipt version `0`, bundle ID
`com.electron.daedalus-mainnet`, bundle version `11.6.2`, install-location
`/Applications`, auth `root`, overwrite-permissions true and relocatable false.
It also contains bundle upgrade/strict-identifier/relocate entries; preserve the
effective behavior rather than inferring it only from the relocatable flag.
Preinstall timeout is 600 seconds. Distribution allows both x86_64 and arm64,
disables customization, and retains the existing historical OS requirement ranges.

Pilot is a component XAR without a Distribution wrapper. Its identifier is
`org.daedalus.pilot.prototype`, receipt version `11.6.2`, install-location `/`,
auth `root`, overwrite-permissions true and relocatable false. PackageInfo includes
all three profile bundles, their helpers and shared bundles. Installed ownership,
receipts, lifecycle and shared-file seals still require native checks.

### Old signed Mainnet reference and compatibility failure

Operator reference:
<https://update-cardano-mainnet.iohk.io/daedalus-11.6.2-88427-mainnet-8d961fa48-aarch64-darwin.pkg>

Downloaded SHA-256:
`6639dc9d9f3f7dd69d1cce37237369b7232d8aec5b836312bb009aca3b8b77b0`.
The checksum records the downloaded reference; it is not an independently
authenticated expected checksum. It matches the package/bundle identities,
receipt version, installation location and Distribution choices above. Decoded
preinstall script bytes are identical. PackageInfo differs in generator version
(`InstallCmds-858 (24A348)`), payload count (42427 versus 42409), and installed
size (1965391 versus 1952202 KiB); Distribution differs only in installed size.
Do not treat the full payload as byte-equivalent without further comparison.

The original strict Rust inspector failed on this reference at
`XarReader::verify_rsa_checksum_signature`, with
`x509 certificate error: certificate signature verification failed`. Its TOC
checksum passed. No verification bypass was implemented, and no conclusion about
Apple/native acceptance followed from the library failure. Source inspection shows
that the verifier calls `CapturedX509Certificate::verify_signed_data` on the stored
TOC digest, deriving the signature algorithm from the certificate. Independent
OpenSSL-backed Node crypto verification succeeds for SHA-1 over the compressed
TOC, while SHA-1 and SHA-256 over the stored checksum both fail. Raw RSA recovery
contains the SHA-1 DigestInfo and the exact stored TOC checksum. The reference
also contains a separate `x-signature` CMS entry. An initial diagnostic regex
missed it and the first prefix fixture omitted its bytes; the new heap range check
caught the truncated fixture. The corrected fixture preserves the first 14073
bytes, including both signature blocks, TOC/checksum and public certificates, under
`release-cli/tests/fixtures/macos/`. It intentionally omits all payload data.

Following operator approval, `release-cli/src/macos/xar.rs` now verifies the stored
TOC digest directly with RSA PKCS#1 v1.5 using the checksum's SHA-1, SHA-256 or
SHA-512 algorithm, instead of hashing it again or deriving it from the certificate.
It requires RSA keys of 2048–8192 bits. MD5/absent/unknown RSA digest algorithms
are rejected. `rsa` 0.9.10 is pinned directly (already in the dependency graph,
MIT/Apache-2.0, Rust 1.65); SHA-1/SHA-2 digest OID features are enabled. `ring` 0.17.14 is a
direct dev dependency for independent test verification.

The library's writer has the same mismatch: `XarSigner::sign` calls `try_sign` on
the already-computed digest. DRT retains the library's CMS/timestamp generation
and corrects only the fixed-size raw RSA signature slot in isolated package
output, using a blinded private-key operation over the precomputed TOC digest.
The certificate/key match and slot length are checked first. Tests compare all
bytes outside that slot, verify CMS before/after, recover the unchanged payload,
and verify the corrected signature over the compressed TOC with ring for all
three supported digest algorithms. No source input is modified.

The complete downloaded native reference now passes `drt macos inspect-package`
with `rsaSignatureVerified: true` and `cmsSignatureVerified: true`. This establishes
signature integrity against the embedded certificates, not native trust,
revocation, notarization, payload-wide integrity or Installer/Gatekeeper acceptance.

### API selection

Compiled signing/inspection calls use `SigningSettings`, `SettingsScope`,
`UnifiedSigner::sign_path`, `parse_pfx_data`, `MachFile` and `verify_macho_data`,
plus `XarReader`'s metadata, TOC, RSA and CMS readers. Library notarization exposes
`Notarizer::from_api_key`, `notarize_path`, `get_submission`,
`wait_on_notarization` and `fetch_notarization_log`; ticket handling uses
`Stapler::staple_path`. Those service calls remain unexercised. Package submission
streams a file, while app ZIP construction buffers the bundle; the production
plan therefore submits the final package. A lost upload response needs explicit
reconciliation because library submission creation is private.

`embala-pkg`'s public `write_bom` skips symlinks/empty directories and its
`write_xar` buffers heap data; the high-level builder cannot preserve this
installer's links/scripts. `apple-flat-package` supplies readers/metadata, not a
complete authoring interface. No production package writer has been selected.

## Required implementation findings

Record source revisions, licenses, MSRV, selected APIs, memory behavior and
dependency lock changes. Demonstrate native-valid package receipts/scripts and
Pilot resource seals. Document any deviations between native and Rust-generated
metadata with their behavioral impact. Failures require the working-agreement
discussion before implementing a different approach.

## Implementation update (2026-12-04)

The direct-Nix design now uses the existing native unsigned PKG as its template,
Rust odc/newc payload handling, pinned libarchive for XAR assembly, and bomutils
0.2 with narrow fixes for its empty-link write, hidden files and link targets
with spaces. These replace the earlier candidate writers above. Native
acceptance is still operator-run; synthetic Intel/ARM package/signature tests
do not establish Apple installation or Gatekeeper acceptance.

The operator has APPLE_NOTARY_USER/APPLE_NOTARY_PASS, not an API key. The pinned
apple-codesign 0.29.0 supports only API-key constructors. The local password
adapter follows the ASP token-exchange flow in
[upstream PR 310](https://github.com/indygreg/apple-platform-rs/pull/310)
(open when inspected): GET `/notary/v2/asp` with team and sensitive Basic-auth
headers, then bearer-authenticated Notary v2 requests and an upload authorized
by Apple's temporary S3 credentials. It does not require upstream library
vendoring or a Mac. API-key authentication remains an optional alternative.

Credentials/tokens stay in memory. Authentication preflight precedes signing and
upload intent, redirects are disabled, and log downloads carry no authentication
headers. Mock HTTP tests cover request/digest binding, token reuse/refresh,
failed authentication, redirects and credential-safe log errors. Live password
authentication/notarization remains part of the operator's first full test.
