---
description: Nix development environment setup
---

# Nix Workflow

This workflow guides setting up and using the Nix development environment for Daedalus.

## Overview

Daedalus uses **Nix** for reproducible builds. Nix provides:
- Exact versions of cardano-node and cardano-wallet
- Correct Node.js version
- Native build dependencies
- Cross-platform consistency

---

## Quick Commands

### Enter Development Shell

```bash
# Choose your network
yarn nix:mainnet     # Mainnet
yarn nix:preprod     # Preprod testnet
yarn nix:preview     # Preview testnet
```

### Verify Nix Shell

```bash
# Check cardano binaries
cardano-node --version
cardano-wallet version

# Check Node.js
node --version
```

---

## Installation

### Step 1: Install Nix

```bash
# Multi-user installation (recommended)
sh <(curl -L https://nixos.org/nix/install) --daemon
```

After installation:
```bash
# Restart terminal or source profile
source ~/.nix-profile/etc/profile.d/nix.sh

# Verify
nix --version
```

### Step 2: Enable Flakes

Add to `~/.config/nix/nix.conf` (create if needed):

```
experimental-features = nix-command flakes
```

### Step 3: Configure IOHK Binary Cache

Add to `~/.config/nix/nix.conf`:

```
substituters = https://cache.nixos.org https://cache.iog.io
trusted-public-keys = cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA=
```

**Important:** Without the IOHK cache, cardano-node will build from source (hours).

### Step 4: Verify Setup

```bash
# Check Nix health
nix doctor

# Test flake (from Daedalus root)
nix develop .#preprod --command echo "Nix works!"
```

---

## Development Shells

### Available Shells

| Shell    | Command             | Network            |
|----------|---------------------|--------------------|
| Mainnet  | `yarn nix:mainnet`   | Production Cardano |
| Preprod  | `yarn nix:preprod`   | Preprod testnet    |
| Preview  | `yarn nix:preview`   | Preview testnet    |

### What Each Shell Provides

```bash
# In any Nix shell, these are available:
cardano-node      # Full Cardano node
cardano-wallet    # Wallet backend
cardano-cli       # CLI tools
node              # Node.js (correct version)
yarn              # Yarn package manager
```

### Shell Environment Variables

Each shell sets network-specific variables:
- `NETWORK` - Network name
- `CARDANO_NODE_SOCKET_PATH` - Node socket path
- Various cardano configuration paths

---

## Nix Flake Configuration

### flake.nix

The `flake.nix` in the repository root defines development shells:

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    cardano.url = "github:input-output-hk/cardano-node";
  };
  
  outputs = { self, nixpkgs, cardano }:
    let
      # Shell definitions
    in {
      devShells.x86_64-linux.mainnet = ...;
      devShells.x86_64-linux.preprod = ...;
    };
}
```

### flake.lock

The `flake.lock` pins exact versions of all dependencies.

---

## Common Operations

### Update Flake Inputs

```bash
# Update all inputs
nix flake update

# Update specific input
nix flake lock --update-input cardano
```

### Check What's Provided

```bash
# List available shells
nix flake show

# Check specific shell
nix develop .#preprod --command which cardano-node
```

### Clean Nix Store

```bash
# Remove old generations
nix-collect-garbage -d

# Deep clean (recovers disk space)
nix store gc
```

---

## Troubleshooting

### Nix Command Not Found

**Problem:** `nix: command not found` after installation
**Solution:**
```bash
# Add to shell profile
source ~/.nix-profile/etc/profile.d/nix.sh

# Or restart terminal
```

### Flakes Not Enabled

**Problem:** `error: experimental Nix feature 'flakes' is disabled`
**Solution:** Add to `~/.config/nix/nix.conf`:
```
experimental-features = nix-command flakes
```

### Slow Downloads

**Problem:** cardano-node takes hours to download/build
**Solution:** Verify IOHK cache:
```bash
nix config show | grep substituters
# Should include: https://cache.iog.io
```

If not configured, add to `~/.config/nix/nix.conf`:
```
substituters = https://cache.nixos.org https://cache.iog.io
trusted-public-keys = cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA=
```

### Permission Denied

**Problem:** Nix can't access store
**Solution:**
```bash
# For multi-user install, ensure nix-daemon is running
sudo systemctl start nix-daemon
sudo systemctl enable nix-daemon
```

### Disk Space Issues

**Problem:** Nix store taking too much space
**Solution:**
```bash
# Garbage collect
nix-collect-garbage -d

# Check store size
du -sh /nix/store
```

### Shell Won't Start

**Problem:** `yarn nix:*` hangs or fails
**Solution:**
1. Check network connectivity
2. Verify `GC_DONT_GC=1` is set (prevents GC during build)
3. Try with verbose output: `nix develop .#preprod --verbose`

---

## Platform-Specific Notes

### macOS

```bash
# May need Xcode command line tools
xcode-select --install

# For M1/M2 Macs, ensure Rosetta is installed
softwareupdate --install-rosetta
```

Wallet dylib bundling uses a patched upstream `rewrite-libs` that reads declared
build dependencies directly. Calling `nix-store -r` from that build step can
disconnect from the recursive Nix daemon even when the dylib already exists.
`packaging/darwin/wallet.nix` substitutes only this tool in the wallet executable
and preserves the release wrapper's revision stamping. The upstream, CIP-30 and
repairs wallet packages are rebuilt by Daedalus rather than reused byte for
byte from the wallet flake; their bundled dylibs/output hashes change despite
unchanged wallet source revisions. On the matching macOS
host, validate the wallet builds independently of Electron and the installer:

```bash
nix build --no-link -L .#cardano-wallet-backend .#cardano-wallet-cip30-backend \
  .#cardano-wallet-repairs-backend
```

The Linux `checks.x86_64-linux.wallet-rewrite-libs` fixture compiles the patched
tool and checks copying/path rewriting with a failing `nix-store` stub. It does
not replace native macOS wallet or installer validation.

### Linux

Linux has three native shipping outputs for each cluster and no generic
`installer-<cluster>` output:

```bash
nix build -L .#deb-installer-mainnet
nix build -L .#rpm-installer-mainnet
nix build -L .#arch-installer-mainnet
```

Replace `mainnet` with `preprod`, `preview`, or `selfnode` as needed.
`nix build .#installer-mainnet` is intentionally unavailable on Linux.
Portable `.bin`, AppImage, Flatpak, and Snap are not alternative product
outputs.

The reusable `daedalus-<cluster>` package remains available for wallet
development:

```bash
nix run -L .#daedalus-mainnet
```

It is a developer-only, wallet-only Nix-store package, not a Linux release
artifact. Only root-installed fixed-path `.deb`, `.rpm`, or `.pkg.tar.zst`
packages are dApp-capable once the independent runtime and release gates also
pass. Arch support is snapshot-specific: Arch 2026.09.01 and Omarchy 4.0.2 are
the only certified rows; later snapshots remain wallet-only until recertified.
The system-package launcher config sets `applicationUpdateMode:
system-package-disabled` and omits `updateRunnerBin`; the application cannot
execute a downloaded Linux artifact. New versions are announced through
ordinary news and installed manually with the package manager.

Hydra's `required` and `nonrequired` aggregates refer to jobs by name so its
evaluator can reuse each job's evaluation. Only Hydra resolves those names and
gates the aggregate on their results. A local `nix build .#hydraJobs.required`
or `.#hydraJobs.nonrequired` does not validate their constituents; build the
individual checks or installer outputs directly. Linux checks remain required;
Darwin checks, installers, development shells, and the Windows archive check
remain nonrequired. Both aggregates include a source revision marker for Hydra
notifications.

Linux bridge and Electron bundling use the known `bin/` output layout instead
of probing build outputs during evaluation. Keep the upstream bundler command
lazy when overriding it; reading its original `buildCommand` forces the
`pathExists` probe and can turn a backend build failure into a fatal Hydra
evaluation error. Electron's script patch is a build dependency, not an imported
Nix expression. Check both the evaluation boundary and bundled fixture launch:

```bash
nix build --no-accept-flake-config --option allow-import-from-derivation false .#checks.x86_64-linux.linux-bundler
```

The Linux wallet executables use a targeted OpenSSL override that excludes
`test_afalg`, whose kernel crypto socket is unavailable on the Hydra builder.
The other OpenSSL tests remain enabled. `packaging/linux/wallet-musl.nix`
replaces only the executable's OpenSSL linker reference and the release
wrapper's executable reference, preserving cached Haskell libraries and revision
stamping. The replacement also removes the old Nix dependency context; replacing
only the visible path would still require the failing derivation. Validate the
wallet variants independently of installer packaging:

```bash
nix build --no-link -L .#cardano-wallet-musl .#cardano-wallet-cip30-musl \
  .#cardano-wallet-repairs-musl
```

All three Linux wallet variants are Daedalus-owned derivations of the pinned
upstream packages. Rebuilding the linked executable/release wrapper changes
their output bytes; source revisions and cached Haskell libraries are retained.
Treat these as installer build changes, alongside the macOS dylib-bundling
override above.

Build and archive checks are not installed-host certification. Run the focused
flake contracts when changing Linux packaging or release exposure:

```bash
nix build -L .#checks.x86_64-linux.linux-release-artifacts-contract
nix build -L .#checks.x86_64-linux.linux-deb-package-contract
nix build -L .#checks.x86_64-linux.linux-rpm-package-contract
nix build -L .#checks.x86_64-linux.linux-arch-package-contract
nix build -L .#checks.x86_64-linux.linux-remaining-launcher-contract
nix build -L .#checks.x86_64-linux.drt-test
```

The packages install under `/opt/daedalus/<cluster>` and expose
`/usr/bin/daedalus-<cluster>`. Install a downloaded local package through the
host package manager:

```bash
sudo apt install ./DOWNLOADED.deb
sudo dnf install ./DOWNLOADED.rpm
sudo pacman -U ./DOWNLOADED.pkg.tar.zst
```

For an upgrade, fully close Daedalus and run the same command on the newer
matching cluster/format package from the official release announcement. The
Arch package's pre-transaction hook aborts upgrade or removal while its exact
packaged Electron process is running. Package lifecycle scripts never inspect,
move, or delete `${XDG_DATA_HOME:-$HOME/.local/share}/Daedalus`. If
`XDG_DATA_HOME` is custom, launch `/usr/bin/daedalus-<cluster>` with that same
value consistently.
Privileged lifecycle, AppArmor, SELinux, upgrade, rollback, and exact-renderer
validation run only on approved disposable hosts; a successful Nix build is not
installed-sandbox certification. Fedora 43 RPM setup fails closed unless
SELinux is enforcing and the stock Chrome sandbox policy can label the exact
packaged helper path.

### Windows (WSL2)

The pinned Visual Studio manifest selects VS 2019 servicing release **16.11.64**
and MSVC toolset **14.29.30159**. This toolchain compiles the Windows installer's
native modules, so pinning it changes the compiler inputs and can change bundled
PE bytes; it is more than a download/cache repair. The manifest and fixed-output
hash define the selection. `vsdownload.py --major` is omitted when `--manifest`
is supplied because the manifest takes precedence.

Windows cross builds use a VS 2019 installer manifest pinned by URL and hash in
`flake/lib/builders/windows.nix`. Do not use the moving major-version channel
for this fixed-output cache. When updating the toolchain, verify the manifest
version, update its hash and the cache hash, then build the cache independently:

```bash
nix build --no-link -L .#windows-msvc-cache
```

```bash
# Install Nix in WSL2
sh <(curl -L https://nixos.org/nix/install) --no-daemon

# Note: Use --no-daemon for WSL2
```

---

## Advanced Usage

### Custom Shell

```bash
# Enter shell with additional packages
nix develop .#preprod --command bash -c "export MY_VAR=value && bash"
```

### Check Derivation

```bash
# See what a shell provides
nix develop .#preprod --command printenv
```

### Build Without Entering Shell

```bash
# Just build dependencies
nix build .#preprod
```
