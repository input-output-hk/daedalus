# Daedalus System Architecture

> **Source of truth for system-wide architectural decisions.**

This document provides the definitive overview of the Daedalus system architecture, process relationships, and core design patterns.

---

## System Overview

Daedalus is the official full-node cryptocurrency wallet for Cardano, built with Electron. It runs a complete cardano-node and cardano-wallet backend locally, providing maximum security and decentralization.

```
┌──────────────────────────────────────────────────────────────────────────────┐
│                          DAEDALUS WALLET (Electron)                          │
├──────────────────────────────────────────────────────────────────────────────┤
│                                                                              │
│  ┌─────────────────────────────┐    ┌───────────────────────────────────┐    │
│  │      Renderer Process       │    │          Main Process             │    │
│  │      (React/MobX UI)        │    │      (Node.js/Electron)           │    │
│  ├─────────────────────────────┤    ├───────────────────────────────────┤    │
│  │ source/renderer/app/        │    │ source/main/                      │    │
│  │ ├── components/ (React)     │    │ ├── cardano/                      │    │
│  │ ├── stores/ (MobX)          │    │ │   ├── CardanoNode.ts            │    │
│  │ ├── api/ (REST client)      │    │ │   ├── CardanoWalletLauncher.ts  │    │
│  │ ├── containers/             │    │ │   └── setup.ts                  │    │
│  │ ├── themes/                 │    │ ├── mithril/                      │    │
│  │ └── i18n/ (EN, JA)          │    │ │   └── MithrilBootstrapService   │    │
│  └──────────────┬──────────────┘    │ ├── ipc/ (40+ channels)           │    │
│                 │                   │ ├── menus/ (native menus)         │    │
│                 │                   │ ├── trezor/ (Trezor Connect)      │    │
│                 │                   │ ├── windows/ (window mgmt)        │    │
│                 │                   │ └── utils/ (logging, etc)         │    │
│                 │                   └────────────────┬──────────────────┘    │
│                 │                                    │                       │
│                 │         Electron IPC               │                       │
│                 └──────────────────┬─────────────────┘                       │
│                                    │                                         │
│  ┌─────────────────────────────────┴─────────────────────────────────────┐   │
│  │                    source/common/                                     │   │
│  │                 (Shared code & IPC contracts)                         │   │
│  │  ├── ipc/api.ts (Channel definitions & types)                         │   │
│  │  ├── types/ (Shared TypeScript types)                                 │   │
│  │  └── config/ (Shared configuration)                                   │   │
│  └───────────────────────────────────────────────────────────────────────┘   │
│                                    │                                         │
├────────────────────────────────────┼─────────────────────────────────────────┤
│                                    │                                         │
│  ┌─────────────────────────────────┴─────────────────────────────────────┐   │
│  │              mithril-client (pre-start, first-run only)               │   │
│  │          External process managed by MithrilBootstrapService          │   │
│  │  • Downloads and verifies a certified Cardano DB snapshot             │   │
│  │  • Runs BEFORE cardano-node starts (chain directory must be empty)    │   │
│  │  • Converts snapshot to LMDB UTxO-HD format                           │   │
│  │  • Installs snapshot into stateDir/chain/ or its resolved custom target │   │
│  └───────────────────────────────────────────────────────────────────────┘   │
│                                    │                                         │
│                      REST API (localhost:8090)                               │
│                                    │                                         │
│  ┌─────────────────────────────────┴─────────────────────────────────────┐   │
│  │                        cardano-wallet (Haskell)                       │   │
│  │                  External process managed by Daedalus                 │   │
│  │  • Wallet creation, restoration, deletion                             │   │
│  │  • Transaction building and signing                                   │   │
│  │  • Address derivation                                                 │   │
│  │  • Balance and UTXO management                                        │   │
│  │  • Staking operations                                                 │   │
│  └───────────────────────────────────────────────────────────────────────┘   │
│                                    │                                         │
│  ┌─────────────────────────────────┴─────────────────────────────────────┐   │
│  │                         cardano-node (Haskell)                        │   │
│  │                  Full node syncing Cardano blockchain                 │   │
│  │  • Block validation and chain sync                                    │   │
│  │  • Network participation                                              │   │
│  │  • Transaction submission                                             │   │
│  └───────────────────────────────────────────────────────────────────────┘   │
└──────────────────────────────────────────────────────────────────────────────┘
```

---

## Process Architecture

### Main Process (`source/main/`)

The Electron main process runs in Node.js and handles:

| Component             | File                                 | Responsibility                             |
|-----------------------|--------------------------------------|--------------------------------------------|
| **Entry Point**       | `index.ts`                           | App initialization, window creation        |
| **Cardano Node**      | `cardano/CardanoNode.ts`             | Node process lifecycle management          |
| **Cardano Wallet**    | `cardano/CardanoWalletLauncher.ts`   | Wallet backend lifecycle                   |
| **Mithril Bootstrap** | `mithril/MithrilBootstrapService.ts` | Pre-start snapshot download/verify/install |
| **IPC Handlers**      | `ipc/*.ts`                           | 40+ IPC channel handlers                   |
| **Hardware Wallets**  | `ipc/hardwareWallets/`               | Ledger/Trezor integration                  |
| **Native Menus**      | `menus/`                             | Platform-specific menus                    |
| **Window Management** | `windows/`                           | Main window, bounds persistence            |

### Renderer Process (`source/renderer/app/`)

The Electron renderer process runs React/MobX in a browser context:

| Component            | Directory     | Responsibility                   |
|----------------------|---------------|----------------------------------|
| **MobX Stores**      | `stores/`     | Application state management     |
| **React Components** | `components/` | 23 component categories          |
| **Containers**       | `containers/` | Connected components             |
| **API Client**       | `api/`        | cardano-wallet REST client       |
| **IPC Client**       | `ipc/`        | Main process communication       |
| **Themes**           | `themes/`     | Theme definitions (dark/light)   |
| **i18n**             | `i18n/`       | Internationalization (EN, JA)    |

### Shared Code (`source/common/`)

Code shared between main and renderer processes:

| Component        | File          | Responsibility                      |
|------------------|---------------|-------------------------------------|
| **IPC API**      | `ipc/api.ts`  | Channel names and type definitions  |
| **IPC Library**  | `ipc/lib/`    | IpcChannel, IpcConversation classes |
| **Types**        | `types/`      | Shared TypeScript type definitions  |
| **Config**       | `config/`     | Shared configuration                |

---

## Mithril Bootstrap Process

Mithril is a first-run feature that accelerates initial chain sync by downloading a certified Cardano DB snapshot instead of syncing from genesis. The entire Mithril flow runs **before** `cardano-node` starts and only when the resolved chain directory is empty (`stateDir/chain/` by default, or the configured custom chain-storage target when redirection is enabled).

### Startup Flow

```
App starts
  └─► handleDiskSpace.ts polling loop
    └─► disk OK + cardano-node STOPPED + resolved chain target EMPTY
      │
      ├─► ensureMithrilStartupGate()
      │     • --wipe-chain / DAEDALUS_WIPE_CHAIN / launcherConfig.wipeChain?
      │       → wipe resolved chain target and snapshot artifacts
      │     • mithril-bootstrap.lock exists (incomplete prior run)?
      │       → wipe resolved chain target and re-prompt
      │
      └─► Emit 'decision' status over IPC
        └─► Renderer shows MithrilBootstrap overlay
          │
          ├─► User accepts
          │     MithrilBootstrapService.startBootstrap()
          │       1. mithril-client cardano-db snapshot list --json
          │       2. mithril-client cardano-db download --include-ancillary <digest> --json
          │       3. mithril-client tools utxo-hd snapshot-converter --commit
          │       4. Move stateDir/db → resolved chain target
          │     → onMithrilBootstrapStatus 'completed'
                          │     → cardanoNode.start()
                          │
                          └─► User declines
                                wipeChainAndSnapshots()
                                cardanoNode.start()
```

### Key Files

| File                                                                            | Role                                                                                                            |
|---------------------------------------------------------------------------------|-----------------------------------------------------------------------------------------------------------------|
| `source/main/mithril/MithrilBootstrapService.ts`                                | Spawns `mithril-client` child process, parses progress, handles cancellation and snapshot installation          |
| `source/main/mithril/mithrilProgress.ts`                                        | Parses `mithril-client --json` stdout lines into typed progress events                                          |
| `source/main/ipc/mithrilBootstrapChannel.ts`                                    | Main-side IPC handlers; exports `waitForMithrilBootstrapDecision()`, `onMithrilBootstrapStatus()` etc.          |
| `source/main/ipc/chainStorageChannel.ts`                                        | Main-side IPC handlers for custom chain storage validation, config reads, and directory changes                 |
| `source/main/utils/chainStorageManager.ts`                                      | Resolves active chain target, manages chain symlink/config state, validates locations, and migrates data        |
| `source/main/utils/handleDiskSpace.ts`                                          | Startup gating — detects empty chain, triggers Mithril decision, calls `cardanoNode.start()` after outcome      |
| `source/common/types/mithril-bootstrap.types.ts`                                | Shared TypeScript types (`MithrilBootstrapStatus`, `MithrilSnapshotItem`, `MithrilBootstrapStatusUpdate`, etc.) |
| `source/renderer/app/ipc/mithrilBootstrapChannel.ts`                            | Renderer-side IPC channel instances                                                                             |
| `source/renderer/app/stores/MithrilBootstrapStore.ts`                           | MobX state for status, progress metadata, snapshot selection, chain storage, and error handling                 |
| `source/renderer/app/components/loading/mithril-bootstrap/MithrilBootstrap.tsx` | Decision / progress / error UI overlay                                                                          |
| `source/renderer/app/containers/loading/MithrilBootstrapPage.tsx`               | Container — wires store to component, manages `selectedDigest`                                                  |

### Bootstrap Status States

```
idle → decision → preparing → downloading → verifying → converting → completed
                                                                  └→ failed → (wipe + re-prompt)
                                          └→ cancelled
```

### Network Configuration

Hardcoded per-network in `MithrilBootstrapService.ts` (lines 43–68):

| Network | Aggregator Endpoint                                                     |
|---------|-------------------------------------------------------------------------|
| mainnet | `https://aggregator.release-mainnet.api.mithril.network/aggregator`     |
| preprod | `https://aggregator.release-preprod.api.mithril.network/aggregator`     |
| preview | `https://aggregator.pre-release-preview.api.mithril.network/aggregator` |

Genesis and ancillary verification keys are fetched at runtime from `raw.githubusercontent.com/input-output-hk/mithril/main/mithril-infra/configuration/<network>/`.

### Runtime Files

| Path                                   | Purpose                                                                                       |
|----------------------------------------|-----------------------------------------------------------------------------------------------|
| `stateDir/Logs/mithril-bootstrap.lock` | Created at start; deleted on success; retained on failure to trigger re-prompt on next launch |
| `stateDir/Logs/mithril-bootstrap.log`  | Append-mode log of all `mithril-client` stdout/stderr                                         |
| `stateDir/chain/`                      | Stable app-visible chain path; default install directory or symlink/junction to custom target |
| `stateDir/chain-storage-config.json`   | Persists the configured custom chain-storage target and timestamp                             |

When custom chain storage is configured, `stateDir/chain/` remains the stable application path while `ChainStorageManager` redirects it to the user-selected directory.

### Developer / Test Flag

Force a fresh Mithril prompt on any launch by wiping the chain directory:

| Method               | Value                                 |
|----------------------|---------------------------------------|
| CLI argument         | `--wipe-chain`                        |
| Environment variable | `DAEDALUS_WIPE_CHAIN=true`            |
| Launcher config      | `wipeChain: true` in `LauncherConfig` |

---

## Mithril Partial Sync Process

Mithril partial sync is a diagnostics-launched backend flow that runs after a user already has local chain data. Unlike bootstrap, it restores a certified immutable range into a Daedalus-owned staging area, converts ancillary ledger state to the LSM layout, then performs a validated staged cutover into the managed chain target.

### Runtime Flow

```
Diagnostics CTA
  └─► MithrilPartialSyncService.start()
    ├─► derive latest certified immutable range from managed chain state
    ├─► restore partial snapshot into stateDir/mithril-partial-sync/download/db
    ├─► convert staged ledger snapshot to lsm/
    ├─► validate staged top-level allowlist
    ├─► write mithril-partial-sync.lock = cutover-in-progress
    ├─► empty managed chain target and install only:
    │     clean / immutable / ledger / lsm / protocolMagicId
    ├─► write mithril-partial-sync.lock = installed-awaiting-node-start
    └─► startup-owned first node-start proof clears the marker on success
```

### Startup Recovery Rules

- `handleDiskSpace.ts` owns the startup safety gate for persisted partial-sync markers.
- `stateDir/Logs/mithril-partial-sync.lock` blocks normal node start when the marker shows an unsafe interrupted cutover state.
- Diagnostics-launched `restart-normal` and `wipe-and-full-sync` recovery do not start `cardano-node` directly. `source/main/index.ts` injects the live `handleCheckDiskSpace` closure back into `ChainStorageCoordinator`, so both actions re-enter the same startup-owned generation checks, marker gating, and bootstrap decision flow used at app startup.
- Boundary handling:
  - `cutover-in-progress` blocks normal startup and offers wipe-full-sync recovery only.
  - `installed-awaiting-node-start` is allowed one first-start proof attempt.
  - If that proof fails, fallback normal startup is suppressed and the flow remains wipe-only.
  - If that proof succeeds, the marker is cleared and normal startup resumes.
- A LauncherConfig kill switch, `mithrilPartialSyncEnabled`, disables new diagnostics-launched partial sync start and restart-normal entry points in the main process without disabling startup-owned recovery for already-unsafe installs.

### Key Files

| File                                                     | Role                                                                 |
|----------------------------------------------------------|----------------------------------------------------------------------|
| `source/main/mithril/MithrilPartialSyncService.ts`       | Partial-sync orchestration, staged restore, conversion, cutover      |
| `source/main/mithril/mithrilSnapshotConverter.ts`        | Shared bootstrap/partial-sync LSM conversion choreography            |
| `source/main/mithril/mithrilPartialSyncMarker.ts`        | Durable partial-sync cutover marker persistence                      |
| `source/main/utils/chainStorageManagerLayout.ts`         | Validated staged cutover install seam for partial sync               |
| `source/main/utils/handleDiskSpace.ts`                   | Startup-owned interrupted partial-sync blocking and recovery gating   |
| `source/main/ipc/mithrilPartialSyncChannel.ts`           | Main-side partial-sync status and action channel wrappers            |
| `source/common/types/mithril-partial-sync.types.ts`      | Shared partial-sync status/error/recovery-action contracts           |
| `source/renderer/app/stores/MithrilPartialSyncStore.ts`  | Renderer store for cached partial-sync status, recovery actions, and lifecycle-safe polling |

### Runtime Files

| Path                                      | Purpose                                                                 |
|-------------------------------------------|-------------------------------------------------------------------------|
| `stateDir/Logs/mithril-partial-sync.log`  | Append-mode log of partial-sync Mithril command and converter output     |
| `stateDir/Logs/mithril-partial-sync.lock` | Durable cutover/startup recovery marker for Boundary B and Boundary C1   |
| `stateDir/mithril-partial-sync/download`  | Daedalus-owned staging directory for partial restore output              |

---

## IPC Communication

Daedalus uses type-safe IPC channels for main/renderer communication. All channels are defined in `source/common/ipc/api.ts`.

### Channel Categories

| Category             | Example Channels                                                         | Purpose                      |
|----------------------|--------------------------------------------------------------------------|------------------------------|
| **Cardano**          | `CARDANO_STATE_CHANNEL`, `CARDANO_RESTART_CHANNEL`                       | Node/wallet lifecycle        |
| **Mithril**          | `MITHRIL_BOOTSTRAP_STATUS_CHANNEL`, `MITHRIL_BOOTSTRAP_DECISION_CHANNEL` | Pre-start snapshot bootstrap |
| **Hardware Wallets** | `GET_HARDWARE_WALLET_TRANSPORT_CHANNEL`                                  | Ledger/Trezor operations     |
| **File Operations**  | `SHOW_OPEN_DIALOG_CHANNEL`, `GENERATE_PDF_CHANNEL`                       | File system access           |
| **Logging**          | `GET_LOGS_CHANNEL`, `COMPRESS_LOGS_CHANNEL`                              | Log management               |
| **Downloads**        | `REQUEST_DOWNLOAD`, `RESUME_DOWNLOAD`                                    | App updates                  |
| **UI Control**       | `SHOW_UI_PART_CHANNEL`, `TOGGLE_UI_PART_CHANNEL`                         | Menu-triggered UI changes    |

### IPC Pattern

```typescript
// 1. Define channel in source/common/ipc/api.ts
export const MY_CHANNEL = 'MY_CHANNEL';
export type MyChannelRequest = { param: string };
export type MyChannelResponse = { result: string };

// 2. Create handler in source/main/ipc/
const myChannel = new MainIpcChannel<MyChannelRequest, MyChannelResponse>(MY_CHANNEL);
myChannel.onReceive((request) => {
  return { result: `Processed: ${request.param}` };
});

// 3. Create client in source/renderer/app/ipc/
const myChannel = new RendererIpcChannel<MyChannelRequest, MyChannelResponse>(MY_CHANNEL);
const response = await myChannel.send({ param: 'test' });
```

### Key IPC Channels

| Channel                                    | Direction           | Purpose                            |
|--------------------------------------------|---------------------|------------------------------------|
| `CARDANO_STATE_CHANNEL`                    | Main → Renderer     | Node state updates                 |
| `CARDANO_TLS_CONFIG_CHANNEL`               | Renderer → Main     | Get TLS config for API             |
| `MITHRIL_BOOTSTRAP_STATUS_CHANNEL`         | Main → Renderer     | Bootstrap progress/status push     |
| `MITHRIL_BOOTSTRAP_DECISION_CHANNEL`       | Renderer → Main     | User accept/decline decision       |
| `MITHRIL_BOOTSTRAP_START_CHANNEL`          | Renderer → Main     | Trigger snapshot download          |
| `MITHRIL_BOOTSTRAP_CANCEL_CHANNEL`         | Renderer → Main     | Cancel in-progress bootstrap       |
| `MITHRIL_BOOTSTRAP_SNAPSHOTS_CHANNEL`      | Renderer → Main     | Fetch available snapshots list     |
| `GET_HARDWARE_WALLET_TRANSPORT_CHANNEL`    | Renderer → Main     | Connect to hardware wallet         |
| `SIGN_TRANSACTION_LEDGER_CHANNEL`          | Renderer → Main     | Sign TX with Ledger                |
| `SIGN_TRANSACTION_TREZOR_CHANNEL`          | Renderer → Main     | Sign TX with Trezor                |
| `SHOW_OPEN_DIALOG_CHANNEL`                 | Renderer → Main     | Native file picker                 |
| `GET_LOGS_CHANNEL`                         | Renderer → Main     | Retrieve log files                 |

---

## State Management (MobX)

Daedalus uses MobX for reactive state management in the renderer process.

### Store Architecture

```
source/renderer/app/stores/
├── index.ts                 # Store initialization and injection
├── AppStore.ts              # App-level state
├── NetworkStatusStore.ts    # Node sync status (29KB)
├── WalletsStore.ts          # Wallet management (55KB)
├── HardwareWalletsStore.ts  # Hardware wallet state (120KB)
├── MithrilBootstrapStore.ts # Mithril pre-start snapshot bootstrap
├── StakingStore.ts          # Staking operations (36KB)
├── TransactionsStore.ts     # Transaction history
├── AddressesStore.ts        # Address management
├── AssetsStore.ts           # Native token assets
├── ProfileStore.ts          # User preferences (24KB)
├── VotingStore.ts           # Catalyst voting
├── SidebarStore.ts          # UI sidebar state
├── UiDialogsStore.ts        # Modal dialog state
├── UiNotificationsStore.ts  # Toast notifications
├── NewsFeedStore.ts         # News feed
├── CurrencyStore.ts         # Fiat currency conversion
├── WalletSettingsStore.ts   # Per-wallet settings
├── WalletBackupStore.ts     # Backup flow state
├── WalletMigrationStore.ts  # Byron to Shelley migration
├── AppUpdateStore.ts        # App update management
└── WindowStore.ts           # Window state
```

### Store Pattern

```typescript
import { observable, action, computed, runInAction } from 'mobx';

export default class WalletsStore extends Store {
  @observable wallets: Wallet[] = [];
  @observable isLoading = false;
  
  @computed get activeWallet(): Wallet | null {
    return this.wallets.find(w => w.isActive) || null;
  }
  
  @action async loadWallets(): Promise<void> {
    this.isLoading = true;
    const wallets = await this.api.wallets.getWallets();
    runInAction(() => {
      this.wallets = wallets;
      this.isLoading = false;
    });
  }
}
```

---

## API Layer

### cardano-wallet REST API

Daedalus communicates with the cardano-wallet backend via REST API at `localhost:8090`.

The API client is in `source/renderer/app/api/api.ts` (104KB).

| Domain           | Endpoints                       | Purpose                  |
|------------------|---------------------------------|--------------------------|
| **Wallets**      | `/v2/wallets`                   | CRUD operations          |
| **Addresses**    | `/v2/wallets/{id}/addresses`    | Address derivation       |
| **Transactions** | `/v2/wallets/{id}/transactions` | TX history, creation     |
| **Staking**      | `/v2/stake-pools`               | Pool listing, delegation |
| **Network**      | `/v2/network/information`       | Sync status              |
| **Assets**       | `/v2/wallets/{id}/assets`       | Native tokens            |

### API Client Structure

```
source/renderer/app/api/
├── api.ts           # Main API class (104KB)
├── index.ts         # Exports
├── errors.ts        # Error types
├── utils/           # API utilities
├── wallets/         # Wallet API types
├── transactions/    # Transaction API types
├── addresses/       # Address API types
├── staking/         # Staking API types
├── assets/          # Asset API types
├── network/         # Network API types
├── news/            # News feed API
└── voting/          # Catalyst voting API
```

---

## Hardware Wallet Integration

Daedalus supports Ledger and Trezor hardware wallets for secure transaction signing.

### Architecture

```
Main Process                              Hardware Device
┌────────────────────────────────────┐   ┌─────────────────┐
│ source/main/ipc/hardwareWallets/   │   │                 │
│ ├── ledger/                        │   │   Ledger Nano   │
│ │   ├── deviceDetection/           │◄──┤   (USB HID)     │
│ │   └── api.ts                     │   │                 │
│ └── trezor/ (via Trezor Connect)   │   ├─────────────────┤
│                                    │   │                 │
│ source/main/trezor/                │◄──┤   Trezor        │
│ ├── connection.ts                  │   │   (USB HID)     │
│ └── manifest.ts                    │   │                 │
└────────────────────────────────────┘   └─────────────────┘
         │
         │ IPC
         ▼
┌────────────────────────────────────┐
│ Renderer Process                   │
│ HardwareWalletsStore.ts (120KB)    │
│ • Device connection state          │
│ • Extended public key caching      │
│ • Transaction signing flow         │
│ • Address verification             │
└────────────────────────────────────┘
```

### Supported Operations

| Operation               | Ledger | Trezor | IPC Channel                              |
|-------------------------|--------|--------|------------------------------------------|
| Device detection        | Yes    | Yes    | `GET_HARDWARE_WALLET_CONNECTION_CHANNEL` |
| Get extended public key | Yes    | Yes    | `GET_EXTENDED_PUBLIC_KEY_CHANNEL`        |
| Sign transaction        | Yes    | Yes    | `SIGN_TRANSACTION_*_CHANNEL`             |
| Verify address          | Yes    | Yes    | `SHOW_ADDRESS_CHANNEL`                   |
| Derive address          | Yes    | Yes    | `DERIVE_ADDRESS_CHANNEL`                 |

---

## Component Library

Daedalus uses `react-polymorph` for form components and custom components for wallet-specific UI.

### Component Categories

```
source/renderer/app/components/
├── wallet/              # Wallet UI (send, receive, settings)
├── staking/             # Staking pools, delegation
├── transactions/        # Transaction list, details
├── hardware-wallet/     # Hardware wallet pairing, signing
├── voting/              # Catalyst voting
├── assets/              # Native token display
├── sidebar/             # Navigation sidebar
├── navigation/          # Top navigation
├── notifications/       # Toast notifications
├── dialogs/             # Modal dialogs
├── loading/             # Loading states
│   └── mithril-bootstrap/ # Pre-start snapshot bootstrap overlay (decision/progress/error)
├── splash/              # Initial sync splash
├── settings/            # App settings
├── profile/             # User profile
├── status/              # Network status
├── news/                # News feed
├── widgets/             # Reusable widgets
├── layout/              # Layout components
├── static/              # Static pages (about, etc)
├── knownIssues/         # Known issues display
├── legacy/              # Legacy Byron components
├── appUpdate/           # App update UI
├── environment/         # Environment info
└── analytics/           # Analytics consent
```

### Styling

- **SCSS Modules**: Co-located with components (`Component.scss`)
- **Themes**: Defined in `source/renderer/app/themes/`
- **CSS Variables**: Used for theming

---

## Testing Architecture

### Test Types

| Type         | Framework           | Location                 | Command             |
|--------------|---------------------|--------------------------|---------------------|
| Unit Tests   | Cucumber            | `tests/**/unit/`         | `yarn test:unit`    |
| E2E Tests    | Cucumber + Spectron | `tests/**/e2e/`          | `yarn test:e2e`     |
| Jest Tests   | Jest                | `*.test.ts`, `*.spec.ts` | `yarn test:jest`    |
| Visual Tests | Storybook           | `storybook/`             | `yarn storybook`    |

### Test Structure

```
tests/
├── setup-common.ts      # Common test setup
├── setup-e2e.ts         # E2E-specific setup
├── wallets/
│   ├── unit/            # Unit tests
│   └── e2e/             # E2E tests
├── transactions/
│   ├── unit/
│   └── e2e/
├── staking/
│   ├── unit/
│   └── e2e/
└── ...
```

---

## Build System

### Nix + Webpack

Daedalus uses Nix for reproducible builds and Webpack for bundling.

```
Build Pipeline:
1. Nix Shell → Provides cardano-node, cardano-wallet, mithril-client, system dependencies
2. Webpack   → Bundles main and renderer processes
3. Electron  → Packages into platform installer
```

`mithril-client` is pinned via the `mithril` flake input in `flake.nix` (tag `2603.1`). The binary is extracted in `nix/internal/common.nix` and copied into the installer bundle alongside `cardano-node` and `cardano-wallet` in `nix/internal/cardano-bridge.nix`.

### Build Outputs

```
dist/
├── main/           # Bundled main process
│   └── index.js
├── renderer/       # Bundled renderer process
│   ├── index.html
│   └── *.js
└── storybook/      # Built Storybook (optional)
```

---

## Planned dApp Browser Security Boundary

The embedded dApp connector remains incomplete. The current main window is a
privileged legacy renderer (`nodeIntegration: true`, no context isolation)
and must never host remote content or be reused as its preload/IPC surface.
Its live policy permits only the canonical local main document, denies all
subframe navigation and popups, filters policy-aborted load recovery, and opens
only parsed credential-free HTTPS external links with awaited, privacy-safe
failure handling. A machine-checked manifest accounts for all 87 production
privileged IPC channels. They authenticate the exact active trusted main
WebContents, main frame, canonical document, and origin, with correlated
caller-targeted responses, lifecycle cancellation, and current-window targeting.
The sole raw guest gateway is separately audited and authenticates the exact
active guest top frame, origin, document generation, and route lease before
dispatch. Production guest launch remains disabled by the independent PRD gates.

The accepted target, defined normatively in the [dApp browser threat model and
ADR](../../specs/legacy/dapp-browser-cip30/dapp-browser-cip30-prd.md#hostile-renderer-threat-model-and-architecture-adr), is:

```text
Hostile remote dApp
  -> dedicated least-authority guest preload
  -> main-owned, sender/frame/origin/session/route authenticated broker
  -> trusted Daedalus consent and execution UI
  -> cardano-wallet or capability-checked hardware service
  -> cardano-node
```

- Each guest uses a separately managed sandboxed `BrowserWindow` and fresh,
  random, nonpersistent session; a dApp/origin switch destroys and recreates it.
- Main owns guest lifecycle, canonical origin, top-frame/document identity,
  route/wallet/network authority, immutable bytes, grants, approvals, and
  result validation. The trusted renderer presents broker-authoritative data
  but cannot replace it.
- Main observes exact trusted in-page `/apps/:id` routes and owns a
  monotonic wallet/network lease. Route, wallet, network, window, and direct
  hash/history changes revoke staged launches before guest teardown. Authorized
  submission work may finish after revocation, but stale results are withheld.
- A revision-1 launcher policy independently gates global launch, preferred
  catalog launch, Diagnostics, CIP-104, and CIP-142. Packaged defaults are all
  disabled; only reviewed package/config releases can change them.
- Existing privileged IPC must authenticate the exact trusted main WebContents
  and main frame. A guest receives only a dedicated scoped gateway, never raw
  Electron/Node APIs or existing IPC.
- The active base-read broker persists only exact-origin read/key-disclosure
  grants, keeps live capabilities memory-only, and routes every grant creation
  or expansion through the correlated trusted consent coordinator. One
  authenticated main-to-trusted-renderer executor validates the pinned backend,
  exact wallet/network binding, connected/synced state, source addresses, and
  empty-transaction context; main revalidates and serializes all CIP-30 results.
- Hardware transaction and CIP-8 message signing use separate authenticated
  privileged channels and only the exact Ledger/Trezor adapters. Connector
  capability and invocation both require matching vendor/model/app-or-firmware,
  matrix, physical-certification, certified-extension, and packaged-activation
  evidence. Certified and packaged row lists are empty until task-607 and a
  later reviewed release configuration.
- Main owns the versioned collateral-preference repository and derives its
  route-scoped projection from each authenticated empty-transaction wallet
  context. The renderer caches that projection only. Existing candidates are
  adopted deterministically; clearing changes metadata only; preparation opens
  the normal confirmed Send flow and never signs or submits automatically.
- Guest HTTPS/WSS policy is connection-destination-bound, including redirects,
  subresources, WSS, rebinding, and IPv4/IPv6 forms. Bypass transports remain
  disabled. Packaged Linux sandbox certification completed in task-005-b;
  production launch remains fail-closed until every other PRD release gate has evidence.
- Linux shipping for this feature is system **`.deb` and `.rpm`** packages with
  privileged lifecycle setup for independently proven SUID or userns Chromium
  containment, AppArmor on approved Ubuntu rows, and SELinux on Fedora 43.
  Successor matrix revision `task-108-matrix-2026-08-18` covers x86_64 Ubuntu
  24.04.x and 26.04.x with row-specific semantic AppArmor policy, Debian 12.x
  and 13.x without a package policy asset, and Fedora 43 under the task-109
  contract. The RPM's priority-200, cluster-specific module adds no permissions:
  it binds the exact Electron path to `bin_t` and the exact SUID helper path to
  Fedora's reviewed `chrome_sandbox_exec_t`/`chrome_sandbox_t` policy.
  Task-005-b installed-artifact evidence proves every supported Ubuntu, Debian,
  and Fedora exact renderer has no-new-privileges, seccomp-BPF, zero effective
  capabilities, and separate PID/user namespaces, with exact AppArmor/SELinux
  state where required. Ubuntu 22.04.x and omitted rows remain wallet-only and
  dApp-disabled until reviewed and certified.
- The portable `.bin` producer and home-extract updater are retired. Linux
  release manifests contain paired `linux-deb` and `linux-rpm` artifacts, but
  neither is application-managed `softwareUpdate` data. Both map to one
  ordinary Linux release/migration announcement. The application never
  executes package bytes or escalates privileges; installation and upgrades
  are manual `apt`/`dnf` operations while Daedalus is stopped.
- Legacy `$HOME/.daedalus/<cluster>` installations receive announcements only
  and remain wallet-only until manually migrated. System package lifecycle
  never mutates `${XDG_DATA_HOME:-$HOME/.local/share}/Daedalus`; a custom
  `XDG_DATA_HOME` must remain consistent across the exact
  `/usr/bin/daedalus-<cluster>` launch. A verified stale user desktop symlink
  may be moved aside so it cannot shadow the system entry, but migration never
  broadly removes the legacy tree or wallet state.
- Only the fixed `/opt/daedalus/<cluster>` `.deb`/`.rpm` installation can pass
  Linux production package-identity and sandbox gates. The reusable
  `daedalus-<cluster>` Nix package is developer-only and wallet-only. Portable
  `.bin`, AppImage, Flatpak, and Snap are rejected; see
  [research/06-linux-system-package-decision.md](../../specs/legacy/dapp-browser-cip30/research/06-linux-system-package-decision.md).

## Security Considerations

1. **Sensitive Data**: Recovery phrases never stored unencrypted
2. **Hardware Wallets**: All signing happens on device
3. **IPC Security**: The broad legacy preload is trusted-main-only; every production main ingress is manifest-accounted and exact-frame authenticated
4. **Local Node**: Full validation, no trust required
5. **TLS**: cardano-wallet API uses mutual TLS

---

## Key Design Decisions

1. **Full Node**: Maximum security via local blockchain validation
2. **Electron**: Cross-platform desktop support (Windows, macOS, Linux)
3. **MobX**: Reactive state management with minimal boilerplate
4. **Type-safe IPC**: All IPC channels have TypeScript type definitions
5. **Modular Stores**: Each domain has its own MobX store
6. **Hardware Wallet Support**: First-class Ledger and Trezor integration
7. **Nix Builds**: Reproducible builds across platforms
