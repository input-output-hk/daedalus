# Local macOS signing and native acceptance

`drt sign DIR --version GITREV_OR_TAG --env CLUSTER` obtains unsigned native
installers from Hydra by exact Git revision, signs app and package code locally on Linux, notarizes
with Apple and staples the accepted ticket. The same command signs Windows with
the local token. There is no extra local mode and no SSH signing. The backend is
ready for operator acceptance testing; native installation/Gatekeeper/launch
acceptance must still be established using actual release artifacts.

## Credentials on the release host

In the operator checkout's ignored, private `.envrc.local`:

```sh
export APPLE_TEAM_ID='YOURTEAMID'
export APPLE_CODESIGN_P12="$HOME/.config/daedalus-signing/iohk-codesign.p12"
export APPLE_SIGN_P12="$HOME/.config/daedalus-signing/iohk-sign.p12"
export APPLE_CODESIGN='your-application-p12-export-password'
export APPLE_SIGN='your-installer-p12-export-password'
export APPLE_NOTARY_USER='your-apple-id'
export APPLE_NOTARY_PASS='your-app-specific-password'
export GPG_TTY="$(tty)"
```

Passwords are .p12 export passwords, independent of old Mac keychain unlock
passwords. Environment values are used in full without trimming. DRT checks the
Application/Installer roles, validity, Apple chain, team and key matching. It uses
Rust cryptography; the old RC2 .p12 format does not require the system OpenSSL
legacy provider in DRT. For a separate password check using OpenSSL:

```sh
openssl pkcs12 -legacy -in "$APPLE_CODESIGN_P12" -info -noout -passin env:APPLE_CODESIGN
openssl pkcs12 -legacy -in "$APPLE_SIGN_P12" -info -noout -passin env:APPLE_SIGN
```

For notarization, DRT uses your existing `APPLE_NOTARY_USER`,
`APPLE_NOTARY_PASS` and `APPLE_TEAM_ID`. No key file is required. It exchanges the
Apple ID/app-specific password for a short-lived Notary API token in memory,
then uploads the signed package using Apple's temporary upload credentials.
Keep the password out of command arguments, Git and the Nix store. A complete
user/password pair takes precedence; a partial pair is an error.

Alternatively, DRT still accepts an App Store Connect team API key authorized
for the Notary API (.p8, issuer ID and key ID). Encode an existing key once:

```sh
mkdir -p -m 700 "$HOME/.config/daedalus-signing"
drt macos encode-notary-key \
  --issuer-id YOUR_ISSUER_UUID --key-id YOUR_KEY_ID \
  --private-key-file /private/path/AuthKey_YOUR_KEY_ID.p8 \
  --output "$HOME/.config/daedalus-signing/notary-key.json"
export APPLE_NOTARY_KEY_FILE="$HOME/.config/daedalus-signing/notary-key.json"
```

The command creates a new mode-0600 file and refuses existing destinations. The
JSON contains `issuer_id`, `key_id`, and base64 DER `private_key`; it is itself a
secret. Neither it nor the .p12 files/passwords belong in Git, flake inputs or the
Nix store. Use this alternative when neither APPLE_NOTARY_USER nor
APPLE_NOTARY_PASS is set. Existing export helpers/probes remain optional.

## Combined signing test

After pushing the chosen Daedalus source revision, enter your updated ops shell:

```sh
drt sign ./installers/mainnet \
  --version FULL_PUSHED_GITREV --env mainnet --skip-linux
```

This signs Windows and ARM/Intel macOS and creates `meta.json` for later release.
Add `--skip-darwin-legacy` for Windows plus ARM only. Omit `--skip-linux` to also
obtain/GPG-sign Linux packages. `--skip-gpg` omits GPG; normal GPG signing uses a
terminal loopback prompt. Workers launch in Windows, macOS ARM, macOS Intel,
then Linux order and run concurrently. Both macOS architectures sign, notarize
and staple independently. DRT waits for all selected workers to succeed before
GPG, then pauses for Enter so you can retrieve the passphrase from your vault.
Paste the passphrase only when GPG prompts. `--no-gpg-pause` bypasses the
checkpoint for unattended use; a verification-only rerun does not pause.
Worker progress and verbose diagnostics use one coordinated stdout stream.
The selected commit's package.json controls the actual
application version; `--version` selects source, not a version-label override.
See the [Windows setup](windows-local-signing.md) for token variables.

For both ARM and Intel, DRT finds the exact source revision in Hydra's Daedalus
evaluation history and downloads the matching unsigned installer, verifying its
SHA-256 and filename provenance. No evaluation means an error. If the requested
installer job is queued or running, DRT reports waiting for CI and polls every
30 seconds; a failed build stops the command. No Darwin builder or SSH is needed
on the release host. Network access is required for Hydra and Apple
timestamps, the notary upload/status/log and ticket services.

The unsigned PKG supplies its original scripts, Distribution, PackageInfo,
identifiers and minimum OS. DRT replaces the signed payload/Bom and updates size
metadata. It never executes package scripts on Linux. Existing signed/stapled
packages are verified and retained. Failed signing/notarization does not replace
an existing installer. Pilot is explicitly gated pending its shared-code seal
proof; standalone clusters are the supported test target.

## Recovery and evidence

Keep `.drt-macos/SYSTEM/` under the release directory. It holds non-secret input,
policy/certificate hashes, signed/final packages, atomic checkpoints and Apple's
submission log. It is excluded from normal installer discovery. It can require
several package sizes of free disk during signing. Do not edit checkpoints.

- Rerun the same command after a poll timeout: it resumes the recorded submission.
  `APPLE_NOTARY_TIMEOUT_SECONDS` changes the per-run wait (default 1800 seconds).
- After Accepted but before a ticket propagates, rerun to retry stapling without
  rebuilding, re-signing or uploading again.
- Both authentication modes save and print Apple's submission ID before S3
  upload. If upload fails after that checkpoint, retain the evidence and rerun
  with `APPLE_NOTARY_RETRY_UPLOAD=1` to explicitly submit the same signed bytes
  under a new ID. Previous IDs remain in `notary.json`; temporary credentials
  are never persisted. Unset the variable afterward. Changed bytes are refused.
- If upload was interrupted before its ID was recorded, DRT refuses another
  upload. Find the matching Apple submission ID, set
  `APPLE_NOTARY_SUBMISSION_ID`, and rerun. DRT requires Apple's log job ID and
  SHA-256 to match the exact submitted package. Unset the variable afterward.
- Rejection retains `notary-log.json` and stops. Diagnose/fix the reported issue,
  retain the evidence and select a new release/attempt directory. Changed
  source/policy/identity/output hashes fail instead of reusing stale state.
- Packages produced before the native extraction/resource-seal fixes must be
  rebuilt in a new release directory using updated DRT and the same CI revision.
  The old package may have a trusted signature/notarization yet fail Installer
  with `BOMCopierFatalError: cpio read error: bad file format`. XAR must store the
  gzip Payload/Scripts without another compression layer. Schema-1 attempts are
  rejected; retain their evidence and do not reuse or edit their notary state.
- The executable-entitlement fix uses attempt schema 3. Schema-2 attempts must
  also be rebuilt in a new directory: the previous signature may omit Electron
  Frontend's JIT entitlements even when notarization succeeds.

On an explicitly authorized ARM Mac, an inert native pkgbuild fixture repacked
with the old compression failed Installer; disabling XAR compression installed
successfully. The real release PKG failed `pkgutil --expand-full` before correction
and expanded successfully after diagnostic repacking. Native deep/strict codesign
also identified an unsealed, generated CodeResources in node-hid's TestGUI.app.in
source template. Signing the isolated app in place seals newly generated nested
signature resources. These findings do not establish final Gatekeeper acceptance:
the corrected release still requires fresh signing/notarization and native checks.

DRT verifies RSA/CMS and archived payload checksums. Its stapled-trailer check
validates framing; Apple's native validator independently establishes ticket
trust. Do not interpret synthetic test tickets or probe output as notarization.

## Native validation on your Mac

Copy the exact final PKG to a matching Mac. Obtain its SHA-256 independently from
the producing host. With this branch's DRT and Apple's command-line tools:

```sh
drt macos validate-package --input /path/to/final.pkg \
  --sha256 TRUSTED_64_CHARACTER_SHA256 --output ./native-validation-arm
```

The command checks a private read-only copy with `sw_vers`, `uname`,
`pkgutil --check-signature`, Gatekeeper installation assessment and
`xcrun stapler validate`. It rechecks the digest afterward and retains
`report.json` on native failure. It never connects through SSH or needs signing
keys. Gatekeeper results reflect the Mac's local policy/network state.

For explicit installation on a disposable test Mac, add:

```sh
  --install --installed-app '/Applications/Daedalus Mainnet.app'
```

Only after all preflight checks pass, DRT runs `sudo installer` on `/` and then
deep/strict signature and execution assessments of the installed app. This runs
the original installer scripts and may replace an existing app; there is no
rollback. It does not launch the app or access wallets. The report deliberately
sets `fullReleaseAcceptance: false`: verify launch/backends, receipts/ownership,
upgrade behavior and quarantine/offline use separately before publishing.
On both Intel and Apple silicon, launch the freshly signed app on a test Mac
and confirm Electron opens and both cardano-node and cardano-wallet stay running.
The package checks alone do not establish that executable entitlements work.

## Optional isolated probes

`macos inspect-package --input PKG --sha256 SHA --output NEWDIR` records container
metadata without executing payloads. `macos sign-probe --input APP_OR_PKG
--output NEWDIR` tests signing separately with the same role-specific environment
variables. Apps additionally require `--policy` JSON with `schemaVersion: 1` and
an `entitlements` map from app-relative scopes (empty string for outer bundle) to
entitlement XML paths. Explicit `--p12-file`, `--p12-password-file` and `--team-id`
override environment defaults. Probe directories carry `signing-probe.json` and
are refused by normal release discovery. Probes do not perform notarization.
