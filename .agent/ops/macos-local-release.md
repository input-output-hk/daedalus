# macOS local release compatibility probes

The feature worktree currently provides experimental Rust DRT probes. The local
production backend, Hydra app exports, package authoring, notarization/resume and
stapling integration are still pending. Existing release commands retain their
current behavior. Cross-compilation is an out-of-scope potential follow-up.

Run from `001-macos-local-release`:

```bash
nix develop .#release-cli
cargo build --locked --manifest-path release-cli/Cargo.toml
DRT="$PWD/release-cli/target/debug/drt"
"$DRT" macos --help
```

## Inspect a native package

This records package metadata and verifies available RSA/CMS signatures without
extracting or running the application or installer scripts. An unsigned package
reports both signature checks as false. An invalid/unverifiable signature is an
error. Integrity verification does not establish Apple trust or native acceptance.

```bash
curl --fail --location --output mainnet-arm.pkg \
  https://ci.iog.io/build/15521038/download/1
"$DRT" macos inspect-package --input mainnet-arm.pkg \
  --sha256 7852dc63d89e81e59643738c5794b9951839a4436a3bff638a4a85ec0c7eb564 \
  --output mainnet-arm-baseline
```

Output must be a new directory with an existing parent. The report records the
input digest, archive paths, sizes and evidence filenames. Extracted metadata uses
generated names; archive paths are never used as filesystem destinations.

The old signed reference supplied by the operator verifies with both RSA and CMS
checks. DRT uses native XAR's prehashed RSA format to work around a mismatch in
the pinned library; see [research](../../specs/001-macos-local-release/research.md).
The report checks the TOC's signature integrity, not every payload file or Apple's
certificate trust, revocation, notarization or Installer policy.

## Sign an isolated compatibility artifact

Run on the Linux host that already holds the secrets. Supply a PKCS#12 identity
and a password file whose first line contains its password. The password is never
an argument. DRT checks certificate role, validity, Apple chain and expected team,
then signs a copy using the Rust library and Apple's timestamp service.

The existing Mac builder reads identity/keychain locations from
`/var/lib/buildkite-agent-default/code-signing-config.json` and
`signing-config.json`. Its keychain unlock password is the `KEYCHAIN` variable
loaded from `/var/lib/buildkite-agent-default/signing.sh`. Export only the selected
Developer ID identity, including its private key, from each configured keychain.
The `.p12` export password is chosen during export and is independent of the
source keychain's unlock password. If a keychain has multiple identities, the
`security export -t identities` CLI exports all of them; select the desired one
in Keychain Access instead. The Linux probes consume the exports, not the keychain
databases or the Mac signing shell script.

For the identities confirmed on `ms-arm2-signing`, a one-time native export helper
is available at
[`release-cli/scripts/export-macos-identities.sh`](../../release-cli/scripts/export-macos-identities.sh).
Copy this single file to the Mac and run it with Bash. It prompts for the old CI
keychain password and a new password (with confirmation), selects the two exact
certificate fingerprints, and exports both identities into a new mode-0700
directory. Both `.p12` files use the new password. Passwords travel to the embedded
Swift/Security-framework helper over stdin rather than process arguments; unlock,
lookup and export happen in one native process. Xcode Command Line Tools with
Swift are required. The helper is type-checked against the Mac's SDK before any
password prompts. Fingerprints must be reviewed when certificates rotate.
Use the existing `KEYCHAIN` value for the CI password prompt. The helper requests
System's normal automatic unlock without supplying the unrelated CI password.
`SIGNING` and `CODESIGNING` are not referenced by the current builder; their
meaning must be checked against the original credential provisioning workflow.
This is a one-time Mac credential migration helper, not a Linux release dependency.
Its shell syntax/help have been checked on Linux; native compilation/export still
needs to be run on the Mac. It does not change key ACLs and cannot satisfy a
GUI-only export authorization over SSH. On failure it removes its new partial
export directory and reports the native error.

For an outer installer signature test:

```bash
"$DRT" macos sign-probe --input mainnet-arm.pkg \
  --output installer-signing-probe \
  --p12-file /private/keys/developer-id-installer.p12 \
  --p12-password-file /private/keys/installer-password \
  --team-id YOURTEAMID
```

For package outputs DRT corrects the library's RSA signature to sign the TOC digest
directly. Only that fixed-size RSA slot changes; CMS/timestamp and payload data
are preserved and both signatures are verified before promoting output.

This signs the package container only. It does not sign the enclosed app or
notarize/staple the package. The original package is preserved. Signing the
unsigned Hydra package this way does not create a distributable release.

For app signing, supply a complete standalone `.app` tree and a reviewed policy:

```bash
"$DRT" macos sign-probe --input '/data/Daedalus Mainnet.app' \
  --output app-signing-probe \
  --p12-file /private/keys/developer-id-application.p12 \
  --p12-password-file /private/keys/application-password \
  --team-id YOURTEAMID --policy /data/mainnet-signing-policy.json
```

The JSON policy has `schemaVersion: 1` and `entitlements`, mapping app-relative
paths to entitlement XML files. Empty scope means the outer app. XML paths are
relative to the policy file unless absolute. Missing targets, escaping paths and
unknown JSON fields fail. For example, the native Mainnet helper scopes are:

```json
{
  "schemaVersion": 1,
  "entitlements": {
    "": "entitlements.xml",
    "Contents/Frameworks/Daedalus Mainnet Helper.app": "entitlements.xml",
    "Contents/Frameworks/Daedalus Mainnet Helper (GPU).app": "entitlements.xml",
    "Contents/Frameworks/Daedalus Mainnet Helper (Renderer).app": "entitlements.xml",
    "Contents/Frameworks/Daedalus Mainnet Helper (Plugin).app": "entitlements.xml"
  }
}
```

This illustrates the mapping format, not an accepted entitlement policy. Review
`installers/entitlements.xml` and applicability to helpers, backends, addons and
frameworks before using it. Pilot needs a separate materialization/sealing proof;
signing its empty profile shells is insufficient.

Probe output includes the artifact and `signing-probe.json` with
`releaseReady: false`. DRT installer discovery rejects that directory. Keep this
marker with the output. Nothing is uploaded or published by these commands.

## Native evidence to collect

Copy the exact probe artifact to a matching macOS host and record the probe report,
artifact SHA-256, OS version and full command output. For a signed package:

```bash
pkgutil --check-signature /path/to/probe.pkg
spctl --assess --type install --verbose=4 /path/to/probe.pkg
```

For an app:

```bash
codesign --verify --deep --strict --verbose=4 '/path/to/Daedalus Mainnet.app'
codesign --display --verbose=4 '/path/to/Daedalus Mainnet.app'
spctl --assess --type execute --verbose=4 '/path/to/Daedalus Mainnet.app'
```

These probes do not notarize, so Gatekeeper assessment may reject them. Record
the reason; a digest/signature check is not a substitute for notarization. Full
acceptance later also requires installation, receipts, ownership, upgrade behavior,
startup/backends, quarantine/offline ticket behavior and Pilot hardlink checks on
both supported architectures. Do not enroll probe output in the release pipeline.
