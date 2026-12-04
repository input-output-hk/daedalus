# Operator acceptance test

Read the [macOS operations guide](../../.specify/ops/macos-local-release.md) and
[Windows token guide](../../.specify/ops/windows-local-signing.md) for credentials.
The release host runs Linux; the native validation command runs on your Mac.

After pushing the selected source revision and updating the operator shell:

```sh
drt sign ./installers/mainnet --version FULL_PUSHED_GITREV --env mainnet --skip-linux
```

This signs Windows plus ARM/Intel macOS; add `--skip-darwin-legacy` to test only
Windows and ARM. Omit `--skip-linux` to also acquire/GPG-sign Linux packages.
No extra local/backend mode or preceding fetch is needed. `meta.json` is created.
The selected commit's package.json determines the actual application version.
Both Darwin PKGs come from the matching Hydra evaluation. No matching evaluation
is an error; unfinished requested CI jobs are polled with visible waiting status.
No native Darwin builder is required on the release host.

On the matching Mac, validate the exact resulting package:

```sh
drt macos validate-package --input /path/to/final.pkg \
  --sha256 TRUSTED_SHA256 --output ./native-validation-arm \
  --install --installed-app '/Applications/Daedalus Mainnet.app'
```

Installation is explicit; use a test machine. The original installer scripts run
only during native installation. Verify launch/backends, ownership/receipts,
upgrade and offline/quarantine behavior separately before publishing.

Rerun the same `sign` command to resume notarization or ticket propagation. Keep
`.drt-macos` alongside the release. If an upload lost its ID, reconcile the Apple
submission using `APPLE_NOTARY_SUBMISSION_ID`; DRT checks its log against the exact
package digest. Never delete state to blindly retry an uncertain upload.
