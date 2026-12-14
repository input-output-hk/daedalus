# Local macOS artifact and runtime contract

## Input

Feature 006 resolves one Daedalus revision/tag to a full commit and NAR hash.
Its exact native unsigned `.pkg` and selected source `installers/entitlements.xml`
are the signing inputs. No separate Hydra payload archive or producer protocol
is required. The PKG supplies the component payload, Bom, PackageInfo, original
scripts and Distribution/resources. Only standalone products are enabled.

Accept bounded XAR with checked TOC/file checksums, one component Payload, gzip
or raw odc/newc cpio, a complete standalone `.app`, and uniform payload ownership.
Reject invalid paths, collisions, external links, special files, mixed ownership,
unsupported formats and Pilot layouts. Preserve native identity, install location,
minimum OS, scripts, modes, links and empty directories. Imported scripts never run.

## Runtime configuration

- `APPLE_TEAM_ID`: expected 10-character developer team.
- `APPLE_CODESIGN_P12`, `APPLE_CODESIGN`: Application .p12 path and export password.
- `APPLE_SIGN_P12`, `APPLE_SIGN`: Installer .p12 path and export password.
- `APPLE_NOTARY_USER`, `APPLE_NOTARY_PASS`: Apple ID and app-specific password,
  used with APPLE_TEAM_ID; a complete pair takes precedence and a partial pair fails.
- `APPLE_NOTARY_KEY_FILE`: optional private unified App Store Connect API-key JSON
  when user/password settings are absent.
- `APPLE_NOTARY_TIMEOUT_SECONDS`: per-invocation poll limit, default 1800.
- `APPLE_NOTARY_SUBMISSION_ID`: explicit reconciliation of an interrupted upload
  whose ID was lost; Apple's job ID and SHA-256 log must match before adoption.
- `APPLE_NOTARY_RETRY_UPLOAD=1`: explicitly authorize a new submission after a
  failed known-ID upload; signed bytes must match the original checkpoint.

`macos encode-notary-key --issuer-id ID --key-id ID --private-key-file FILE
--output NEWFILE` converts an existing .p8 into the required private JSON. It
refuses existing destinations. Probes retain explicit identity/password-file and
policy flags; they are not needed for the normal `sign` workflow.

## Attempt state

The release directory is source-bound through existing `meta.json`. Private
`.drt-macos/SYSTEM/attempt.json` additionally records schema 3, input PKG and
entitlement SHA-256, team, public certificate fingerprints and completed signed
PKG SHA-256. `notary.json` records submitted SHA-256, upload intent/completion,
known and previous IDs,
Accepted/rejected and final SHA-256. `notary-log.json` retains Apple's response.
No secrets are serialized. Signed and final checkpoint outputs are rehashed.
Schema 3 binds the corrected XAR encoding, resource seals and executable entitlements;
older attempts require a new release directory instead of reusing notarized bytes.

Atomic writes and locks prevent concurrent operations and preserve checkpoints.
Before S3 upload, persist intent and the public submission ID. Ambiguous upload without ID requires explicit,
digest-bound reconciliation; never automatically upload again. Resume known IDs,
retain rejection logs, and retry accepted ticket retrieval without resubmission.
Interrupted work before the signed-package checkpoint is safe to rebuild.

## Output and validation

Only a fully signed, Accepted and stapled candidate is copied into the installer
root. Preserve existing filenames, `meta.json`, GPG `.asc`, newsfeed and release
contracts. Dot-directory intermediates are excluded from installer discovery.
A valid existing signed/stapled PKG is retained; an unsigned/invalid one is only
replaced after its new candidate succeeds. No SSH, publication or tagging occurs.

Rust verifies cryptographic signatures and payload hashes; ticket trailer checks
establish framing, not independent Apple ticket trust. Operator-run native
`macos validate-package` binds Apple's signature, Gatekeeper, stapler and optional
installation/app checks to an explicit SHA-256. Native acceptance is required
before release. The source pipeline can build a candidate for that first test.
