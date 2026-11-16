# Proposed Artifact and DRT Contracts

**Status**: Design contract; these outputs and CLI options are not implemented.

## Hydra producer

| Field | Contract |
|---|---|
| Nix output | `packages.<darwin-system>.macos-payload-<product>` |
| Hydra job | `macosPayload.<darwin-system>.<product>` |
| Products | clusters in `installer-clusters.cfg`, plus `pilot` |
| Systems | `x86_64-darwin`, `aarch64-darwin` |
| Files | `daedalus-<version>-<counter>-<product>-<rev>-<system>-unsigned-app.tar.gz` and same stem `.json` |
| Build products | separate `file binary-dist` archive and `file manifest` JSON declarations |
| Trust | SHA-256 for both files required from the selected trusted Hydra build API |

The source-generated manifest cannot know its future Hydra evaluation/build IDs.
DRT records those separately from the authenticated selection context. A matching
digest proves integrity relative to that trusted CI metadata, not independently
verified build provenance. Do not claim the manifest signs itself.

Archive layout:

```text
payload/
  Applications/                 # complete standalone app or Pilot product tree
package/
  recipe.json                   # declarative package metadata, no shell commands
  scripts/                      # installer-time files, never executed by DRT
  resources/                    # only if required by the native product baseline
  signing-policy.json           # scoped declarative policy, bound to the source
```

The archive includes only release inputs, not `bin/` development launch wrappers,
Nix support files, credentials, raw dependency closures or references requiring
access to `/nix/store` on the destination Mac. Stable timestamps/order and gzip
headers make archive production reproducible for a fixed source tree. Hardlink
and symlink fidelity is part of the producer check, not assumed from extension.

## Manifest version 1

Required fields:

| Field | Meaning |
|---|---|
| `schemaVersion` | integer `1`; reject unsupported versions |
| `kind` | literal `daedalus-macos-payload` |
| `version`, `buildCounter` | application release identity from the builder |
| `sourceRevision` | full source commit, matching selected Hydra evaluation |
| `product` | exact cluster or `pilot`; never derived by splitting hyphens |
| `targetSystem` | one of the two Darwin systems |
| `archive` | basename, SHA-256 and compressed byte size |
| `roots` | expected installed app/product paths under `payload/Applications` |
| `packageRecipeSha256` | digest of the included declarative recipe |
| `signingPolicySha256` | digest of the included reviewed signing policy |
| `files` | entries described below, covering all archive members |

Each file entry records relative path, kind (`directory`, `regular`, `symlink`,
`hardlink`), permission bits and, as appropriate, size/digest or link target.
Hardlink records refer to a canonical regular entry inside the archive; resolve
aliases without cycles. Directory metadata is explicit. Symlink targets must be
relative and resolve inside the appropriate payload tree; reject symlink ancestors
during extraction. Reject absolute/traversing paths, duplicate conflicting names,
special files, unsupported metadata, excessive declared size/count and dangling
hardlinks. Reject names that collide on the supported macOS destination filesystem
even if Linux treats them as distinct. Apply documented resource limits before
allocating/extracting.

Define whether existing xattrs/resource forks occur during the native baseline.
Preserve any required attributes with an explicit representation or fail export;
do not silently discard them. Quarantine provenance is applied by the macOS test
download/validation workflow, not copied from a CI user's desktop.

DRT validates product/source/platform against the requested evaluation and recipe;
reject unknown code roots and unsigned policy changes. Manifest data is not a
command language. Archive-provided installer scripts are hashed, reviewed inputs
to the package, not actions to execute on the release host.

## Recipe and policy

Recipe fields express current package/component IDs, package version, install
locations, app paths, bundle metadata, relocation flags, script member names,
product requirements and resource references. The baseline native package defines
the effective values; do not invent a new package identity or infer it from a
filename. Preserve Pilot's current prototype restrictions.

Policy fields express root-relative code scopes, identifiers, entitlements,
hardened-runtime settings and required signing order/role. Secret paths and keys
are not included. DRT's implementation supports only reviewed schema operations;
it validates coverage and shared-code consistency before signing.

Pilot's transport contains its canonical compact shared layout. A release signing
workspace may materialize full app views to generate valid resource seals. The
package layout/postinstall must reproduce those exact signed views. The early
Pilot proof determines which seal files belong to shells versus shared frameworks
and demonstrates that signer inode replacements cannot corrupt sharing/signatures.
No change to this installed-layout invariant is pre-authorized by this contract.

## DRT command integration

Extend existing `fetch-installers` and `sign` rather than create another tool.
Proposed explicit selectors, with final help text locked during implementation:

- `fetch-installers --macos-input app`: select `macosPayload` for Darwin and
  existing installer families for other platforms. Default legacy selection stays
  during migration. Store payloads separately from final installer candidates.
- `sign --macos-backend local`: require verified payload inputs and local runtime
  credential configuration. `remote` explicitly selects the old operation.
- A local backend selected with only an old unsigned `.pkg` must explain the
  required input; it must not silently invoke remote signing or re-build.
- Resume the same attempt through `sign` by checking stage state; expose status
  and explicit restart/retry controls without requiring operators to edit JSON.
- `release` accepts only finalized new-path macOS artifacts; intermediate inputs
  or missing/rejected notarization state are errors for those artifacts.

Keep existing skip/platform options coherent: explicitly skipped Darwin processing
may allow other platform work, but cannot mark a new-path Darwin payload ready.
Legacy release directories remain readable under their existing explicit workflow;
do not fabricate new-path verification records for old files.

## Credentials

Runtime configuration supplies references to Application and Installer
certificate/private-key material, decryption credentials if needed, and a notary
team API key (`issuer ID`, `key ID`, `.p8` secret). Document exact flags/env names
in the implementation. Validate role/team and expiry before mutation. Log public
identity/fingerprint information as needed, never private key bytes, passwords,
JWTs, temporary upload credentials or sensitive request URLs. Keep the secret
provider boundary replaceable without requiring a hardware-key integration here.

## Attempt state version 1

Required non-secret identity: attempt ID, selected Hydra URL/evaluation/build/job
and product numbers, source revision, product/version/system, manifest/archive
digests, recipe/policy digests, signing certificate fingerprints, stage and paths
with output digests. Add submission ID, last known status and diagnostic log path
once available. Exclude credentials and authorization tokens.

Stages: `downloaded`, `verified`, `app-signed`, `pkg-built`, `pkg-signed`,
`submitted`, `accepted`, `stapled`, `finalized`. Failure leaves a diagnostic and
the last valid checkpoint. Changes invalidate that stage and its descendants.
Persist with atomic replacement, lock the attempt and revalidate outputs on resume.

After an uncertain submission response, reconcile with available server history;
if identity cannot be proven, stop for an explicit retry decision. An existing
submission ID is polled rather than uploaded again. Rejected bytes cannot become
accepted through a local status edit. Stapling changes the package digest; retain
both submitted and final hashes so ticket identity and release identity are clear.

## Final artifacts

Final `.pkg` filenames, `darwin`/`darwin-arm` newsfeed keys, GPG signature paths
and publication schema retain their existing contracts. Internally link final
bytes to the verified payload and accepted submission. Do not treat archive names,
unsigned companions, checkpoint names or differing hashes as proof of readiness.

Release discovery excludes `inputs/`, workspaces, state/logs, archives, manifests
and incomplete outputs. Generate/revalidate final release metadata only from the
stapled package. Existing Windows and native Linux artifact handling is unchanged.
