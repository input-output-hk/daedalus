# Build and sign directly through Nix

From the release host's ops shell, no installer download is required:

```sh
drt sign ./installers/preprod \
  --version <daedalus-gitrev-or-tag> --env preprod
```

For Windows/macOS only, add `--skip-linux`. For Windows only, also add
`--skip-darwin --skip-darwin-legacy`. For Linux only, skip Windows and both Darwin targets.
`--skip-gpg` omits detached signatures; `--skip-code-sign` obtains unsigned
installers from Nix instead of doing code signing. Platform skips suppress both
acquisition and signing. A commit on GitHub is sufficient before tagging.
The selected source must contain the new Windows local signing builder.

`--version` is required and names a Daedalus Git revision or tag, not necessarily
the package's version string. Nix resolves it once to a commit and source hash.
Every output uses that immutable source. Nix substitutes from configured trusted
caches when available and otherwise builds through the normal Nix configuration.
DRT does not add caches, builders or signing credentials to Nix configuration.
Source resolution and each acquisition/signing stage print progress immediately.
Linux build logs and Windows assembly output stream to stderr by default.
macOS Nix acquisition shows stage/status messages; its Nix diagnostics appear
on failure or live with `--verbose`. Nix JSON stays internal. Stage messages use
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

Remote signing and `--skip-upload` have been removed. macOS obtains the selected
source's unsigned native PKG, signs its enclosed app, rebuilds the payload/Bom,
signs the outer package, notarizes and staples locally. It retains verified
signed/stapled existing packages and resumes known Apple submissions after
interruptions. See [Apple credentials, recovery and native acceptance](macos-local-release.md).
The branch is ready for operator testing; actual native acceptance is still
required before publishing. Pilot remains gated on its shared-code seal proof.

The old `fetch-installers` command remains useful for downloading CI artifacts,
but it is optional. `release` still performs its existing source/tag checks and
requires the release tag before normal publication. Signing before tagging and
publishing after tagging are separate actions.
