# Acquire and sign release installers

From the release host's ops shell, no installer download is required:

```sh
drt sign ./installers/preprod \
  --version <daedalus-gitrev-or-tag> --env preprod
```

For Windows/macOS only, add `--skip-linux`. For Windows only, also add
`--skip-darwin --skip-darwin-legacy`. For Linux only, skip Windows and both Darwin targets.
`--skip-gpg` omits detached signatures; `--skip-code-sign` obtains missing unsigned
installers and retains existing artifacts and detached signatures without
signing credentials. Platform skips suppress both acquisition and signing.
The selected commit must be reachable from an upstream Daedalus branch or tag;
a commit existing only in a fork is refused before building or signing.
The selected source must contain the new Windows local signing builder.

`--version` is required and names a Daedalus Git revision or tag, not necessarily
the package's version string. Nix resolves it once to a commit and source hash.
Every output uses that source revision. Linux/Windows use Nix, which substitutes
from configured trusted caches or builds through the normal Nix configuration.
DRT does not add caches, builders or signing credentials to Nix configuration.
Source resolution and each acquisition/signing stage print progress immediately.
If an enabled macOS target needs signing, DRT validates both Apple identities
and loads notarization credentials before any platform builds or Hydra downloads.
Apple ID credentials are authenticated at this point. DRT reuses the signing
context for both architectures. Unsigned-only runs and
verified existing macOS packages do not require Apple credentials.
Full Nix/build logs, evaluation warnings and detailed Windows assembly output
are shown only with `--verbose` or when the corresponding operation fails.
Normal output contains acquisition/signing stages and completion status.
DRT launches workers in Windows, macOS ARM, macOS Intel, then Linux order.
They run concurrently; each macOS worker can wait for notarization while the
others continue. Linux obtains its four package formats in one worker. All
worker messages go through a single stdout coordinator with platform labels;
even verbose subprocess diagnostics are emitted as complete messages.
If a worker fails, DRT waits for the remaining workers and retains completed
outputs and notarization checkpoints, then reports the failure without GPG signing.
Repetitive `apple_codesign` warnings from all modules are hidden unless
`--verbose` is supplied; library errors remain visible.
macOS acquisition reports Hydra discovery, waiting, download and verification
status. Nix JSON stays internal. Stage messages use
package names rather than full flake URLs. `--verbose` also adds Nix diagnostics.
Long evaluation, downloads or Apple processing can still take time between stage
messages.

The directory is created automatically and locked during signing. `meta.json`
records the actual package.json version, full source commit, NAR hash and cluster
for `drt release`. `--env` is required for a new directory; subsequent runs can
reuse its recorded environment. Existing metadata and artifact names must match
the selected source/version/environment, or DRT asks you to use a new directory.
No tag is created and nothing is uploaded.

Linux obtains `.bin`, `.deb`, `.rpm` and `.pkg.tar.zst` through exact Nix package
outputs. DRT reads each output's known `nix-support/hydra-build-products` manifest;
it does not search the Nix store. Files are copied byte for byte.

Windows obtains pre-signing payloads through the source's Nix builder, signs
all bundled EXEs/DLLs/NODEs and the uninstaller, assembles NSIS, then signs the
outer EXE. It passes its current executable to the builder. Token operations are
sequential; an error stops without automatically retrying a PIN. Credentials
remain runtime environment/file references; see [token setup](windows-local-signing.md).

On reruns, an existing Windows installer is checked with osslsigncode against
WIN_SIGN_CERT and the configured trust roots. A valid signed file is retained
without loading the HSM. An unsigned/invalid installer is replaced only after
successful construction and verification of a staged candidate. Its stale `.asc`
is removed when bytes change. GPG signs missing signatures using a terminal
loopback prompt and verifies existing detached signatures before reusing them.
GPG starts only after every selected worker succeeds, including notarization
and stapling for both selected macOS architectures. If signatures are missing,
DRT pauses once: have the passphrase ready from your vault, press Enter, then
paste it only into GPG's passphrase prompt. `--no-gpg-pause` explicitly bypasses
this checkpoint for unattended use; it does not supply a passphrase or change
pinentry. Noninteractive runs with missing selected installers, missing GPG
signatures or code requiring signing fail before workers or Apple preflight
unless that flag or `--skip-gpg` is supplied. A rerun that only verifies existing
detached signatures does not pause. If rebuilt bytes invalidate an existing
signature, DRT checks terminal availability again before the GPG checkpoint.

Remote signing and `--skip-upload` have been removed. Both macOS architectures
obtain unsigned native PKGs from Hydra's Daedalus project. DRT searches its
jobsets (including PRs) and paginated evaluation history for the exact full Git
revision. No matching eval is an error. For the matching eval, DRT waits for
unfinished `installer.aarch64-darwin.CLUSTER` or
`installer.x86_64-darwin.CLUSTER` jobs, or, for an environment that
`packaging/experimental-networks.toml` lists,
`experimental-networks.<env>.installer.<system>`, reporting "waiting for CI"
every 30 seconds. Build failure, missing job/product, wrong filename provenance or missing
or mismatched SHA-256 is an error. There is no Darwin Nix/SSH build fallback.
`DRT_HYDRA_URL` selects a Hydra server; its default is `https://ci.iog.io`.
Each requested platform has a six-hour acquisition deadline; set
`DRT_HYDRA_WAIT_SECONDS` (1–86400) to change it. Metadata requests retry up to
three times, downloads up to five with backoff. Deadline/failure leaves existing
installers and verified cache entries intact; rerun to resume.
Discovery is bounded to 100 pages per jobset and errors if that limit is exceeded.
Successful evaluation discovery records the eval URL in `meta.json`, including
when a subsequent acquisition or signing operation fails.

The Hydra project must have a jobset evaluating the requested upstream revision.
Its automation may create `master` on the first master push after merge. Before
signing that release, confirm the jobset appears and its eval resolves the merge
revision with both Darwin installer jobs. The current PR jobset alone cannot
supply a new merge commit's installers. If automation does not create `master`,
ask the CI administrator to add a flake jobset following
`git+https://github.com/input-output-hk/daedalus?ref=master&submodules=1`.
An absent eval still fails rather than substituting PR artifacts.

`checks.<system>.drt-test` runs the Rust unit and integration tests independently
of building the ops shell. Hydra collects it as `checks.<system>.drt-test`;
Linux gates the required aggregate and Darwin checks are nonrequired. It uses
the same native tools and exact Windows-builder fixture as packaged DRT tests.

Verified unsigned PKGs are cached under
`${XDG_CACHE_HOME:-$HOME/.cache}/drt/hydra/FULL_REV/SHA256/FILENAME`.
Reruns, including runs in a new release directory, check the current Hydra
metadata and verify the cached file's SHA-256 before reusing it. Corrupt entries
are downloaded again. Concurrent runs share a download lock; signing uses a
separate copy so the cached unsigned package stays intact. Downloads made by
older DRT versions were temporary and may require one download to populate this
cache.

DRT signs the PKG's enclosed app, rebuilds the payload/Bom,
signs the outer package, notarizes and staples locally. It retains verified
signed/stapled existing packages and resumes known Apple submissions after
interruptions. See [Apple credentials, recovery and native acceptance](macos-local-release.md).
The branch is ready for operator testing; actual native acceptance is still
required before publishing. Pilot remains gated on its shared-code seal proof.

The old `fetch-installers` command remains useful for downloading CI artifacts,
but it is optional. `release` still performs its existing source/tag checks and
requires the release tag before normal publication. Signing before tagging and
publishing after tagging are separate actions.
Fetch refuses to replace differing existing installer bytes, which may already
be signed. Use a new download directory instead of overwriting a release.
