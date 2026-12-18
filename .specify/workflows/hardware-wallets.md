---
description: Ledger and Trezor hardware wallet development
---

# Hardware Wallets Workflow

This workflow guides development and testing of hardware wallet integration in Daedalus.

## Overview

Daedalus currently supports two hardware wallet families:
- **Ledger** (Nano S, Nano X, Nano S Plus)
- **Trezor** (the live shared model currently distinguishes Model One and Model T)

Safe/Core devices are planned dApp-connector certification targets, not current
support claims. The static capability contract is frozen in
`source/common/hardware/fixtures/capability-matrix/`. Exact transaction and
CIP-8 connector routing is implemented, but certified and packaged activation
rows remain empty pending task-607 physical model, app, and firmware evidence.

Hardware wallets provide secure transaction signing where private keys never leave the device.

---

## Architecture

```
┌─────────────────────────────────────────────────────────────────────────┐
│                          Renderer Process                               │
│  ┌──────────────────────────────────────────────────────────────────┐   │
│  │  HardwareWalletsStore (120KB)                                    │   │
│  │  - Device connection state                                       │   │
│  │  - Extended public key caching                                   │   │
│  │  - Transaction signing flow                                      │   │
│  │  - Exact connector transaction and CIP-8 message signing            │   │
│  │  - Runtime vendor/model/app-or-firmware capability evidence         │   │
│  └──────────────────────────────────────────────────────────────────┘   │
│                                    │                                    │
│                                    │ IPC Channels                       │
│                                    ▼                                    │
├─────────────────────────────────────────────────────────────────────────┤
│                           Main Process                                  │
│  ┌──────────────────────────────────────────────────────────────────┐   │
│  │  source/main/hardware/HardwareWalletService.ts                    │   │
│  │  ├── owns Ledger transports, detection and cancellation           │   │
│  │  ├── owns Trezor listener and cancellation lifecycle              │   │
│  │  └── serves authenticated legacy UI IPC and main-only connectors  │   │
│  └──────────────────────────────────────────────────────────────────┘   │
│                                    │                                    │
│                                    ▼                                    │
│  ┌─────────────────────────────────────────────────────────────────┐    │
│  │  Libraries                                                      │    │
│  │  - @cardano-foundation/ledgerjs-hw-app-cardano                  │    │
│  │  - @ledgerhq/hw-transport-node-hid                              │    │
│  │  - @trezor/connect                                              │    │
│  └─────────────────────────────────────────────────────────────────┘    │
└─────────────────────────────────────────────────────────────────────────┘
                                     │
                                     ▼
                         ┌─────────────────────┐
                         │  Hardware Device    │
                         │  (USB HID)          │
                         └─────────────────────┘
```

---

## Key Files

### Main Process

| File                                                      | Purpose                  |
|-----------------------------------------------------------|--------------------------|
| `source/main/hardware/HardwareWalletService.ts`            | Transport lifecycle owner |
| `source/main/ipc/hardwareWallets/ledger/`                 | Ledger integration       |
| `source/main/ipc/hardwareWallets/ledger/deviceDetection/` | USB device detection     |
| `source/main/trezor/connection.ts`                        | Trezor Connect setup     |
| `source/main/trezor/manifest.ts`                          | Trezor app manifest      |
| `source/main/ipc/createHardwareWalletIPCChannels.ts`      | IPC channel registration |

### Renderer Process

| File                                                     | Purpose            |
|----------------------------------------------------------|--------------------|
| `source/renderer/app/stores/HardwareWalletsStore.ts`     | Main state (120KB) |
| `source/renderer/app/components/hardware-wallet/`        | UI components      |

---

## IPC Channels

### Device Connection

| Channel                                  | Direction | Purpose              |
|------------------------------------------|-----------|----------------------|
| `GET_HARDWARE_WALLET_TRANSPORT_CHANNEL`  | R → M     | Connect to device    |
| `GET_HARDWARE_WALLET_CONNECTION_CHANNEL` | M → R     | Device status events |
| `WAIT_FOR_LEDGER_DEVICES`                | R → M     | Wait for Ledger      |

### Wallet Operations

| Channel                           | Direction | Purpose                      |
|-----------------------------------|-----------|------------------------------|
| `GET_EXTENDED_PUBLIC_KEY_CHANNEL` | R → M     | Get xpub for wallet creation |
| `GET_CARDANO_ADA_APP_CHANNEL`     | R → M     | Check Cardano app is open    |
| `DERIVE_ADDRESS_CHANNEL`          | R → M     | Derive address from xpub     |
| `SHOW_ADDRESS_CHANNEL`            | R → M     | Verify address on device     |

### Exact Connector Signing

| Channel                                   | Direction | Purpose                            |
|-------------------------------------------|-----------|------------------------------------|
| `SIGN_EXACT_HARDWARE_TRANSACTION_CHANNEL` | R → M     | Sign exact authenticated model     |
| `SIGN_EXACT_HARDWARE_MESSAGE_CHANNEL`     | R → M     | Sign exact CIP-8 message request   |
| `SIGN_TRANSACTION_LEDGER_CHANNEL`         | R → M     | Legacy Ledger transaction signing  |
| `SIGN_TRANSACTION_TREZOR_CHANNEL`         | R → M     | Legacy Trezor transaction signing  |

Connector calls require matching runtime capability evidence and a main-owned
certified packaged row before device interaction. Both production row lists
default to empty.

### Initialization

| Channel                           | Direction | Purpose                      |
|-----------------------------------|-----------|------------------------------|
| `GET_INIT_LEDGER_CONNECT_CHANNEL` | R → M     | Initialize Ledger connection |
| `GET_INIT_TREZOR_CONNECT_CHANNEL` | R → M     | Initialize Trezor Connect    |
| `RESET_ACTION_TREZOR_CHANNEL`     | R → M     | Reset pending Trezor action  |

---

## Ledger Integration

### Device Detection

```typescript
// source/main/ipc/hardwareWallets/ledger/deviceDetection/

// Event-driven detection (preferred)
eventDrivenDetection.ts  // Uses USB events

// Polling fallback
pollingDrivenDetection.ts  // Periodic USB polling

// Device tracking
deviceTracker.ts  // Tracks connected devices
```

`HardwareWalletService` is the process-lifetime owner. Existing renderer flows
retain their authenticated IPC contracts; main-only connector code uses its
transport-scoped operation seam. Cancellation invalidates the operation
generation before closing the transport, so late results are not released.
This lifecycle behavior is mocked in Jest and is not physical certification.

### Signing Flow

1. **User initiates transaction** in UI
2. **Store prepares transaction** with inputs/outputs
3. **IPC sends to main process** via `SIGN_TRANSACTION_LEDGER_CHANNEL`
4. **Main opens Ledger transport** via USB HID
5. **Transaction sent to device** for user confirmation
6. **User confirms on device** (physical button press)
7. **Signed transaction returned** to renderer
8. **Transaction submitted** to cardano-wallet

Normal Ledger payments use `SIGN_EXACT_HARDWARE_TRANSACTION_CHANNEL`.
Before signing, `bindPaymentChange` matches construction outputs to the exact
transaction (address, ADA, and assets), derives account-0 internal payment and
stake keys from the paired account xpub using local public-key derivation IPC,
and requires the reconstructed change address to match byte-for-byte.
Only construction-marked change receives an output-indexed `DEVICE_OWNED`
binding; an explicit self-payment remains a recipient even at the same address.
Change paths do not become witness requests. Address/path/network/value
mismatches reject before Ledger interaction. This does not change Trezor or
dApp output classification; device review behavior still requires a physical
Ledger retest.

Shared native approval no longer opens the legacy send confirmation dialog.
Native Ledger execution refreshes the paired device path and Cardano app
evidence before its live-connection check. The main exact-signing handler admits
the matching `ledger-native` or `trezor-native` capability without the dApp
connector allow-list; dApp rows remain allow-listed. Vendor/artifact/static
gates, paired-account identity, exact-body reconstruction, and signature
verification still apply. Native connection refresh does not export keys.

Native terminal outcomes remain in the shared approval dialog until **Done**.
The execution caller settles immediately; only the next queued approval waits
for result dismissal. Wrong-password retries bypass terminal-result retention.
`TxSignError.UserDeclined` alone identifies an explicit device refusal;
`TxSignError.ProofGeneration` remains a signing/verification failure. Unexpected
errors after submission authorization, or backend `authorized`, `broadcasting`,
and `outcome_unknown` statuses, produce an unknown-submission result rather
than claiming success or definite non-submission. Submitted does not mean
confirmed on-chain.

Address verification awaits device display completion and owns its failure
state. Closing or replacing address verification invalidates its captured
parameters, so a late device response cannot overwrite a newer operation.

Exact Ledger signing resolves the account xpub from network-scoped persisted
pairing data in the main process, keyed by wallet ID. Witness keys are derived
locally below `1852'/1815'/0'` and checked against expected signer hashes before
device interaction. Missing pairing data, another account, or hardened child
paths fail without an automatic key export. Pairing remains the explicit
account-key export step.

The exact-signing IPC response contains `witnessSetCbor` and
`signedTransactionCbor`. Native main-process crypto verifies returned signatures
and merges witnesses without changing the transaction body; the renderer uses
the signed transaction directly for payments and returns the witness set for
dApps. Do not move this verification back into renderer `crypto-browserify`,
which lacks Node's Ed25519 `createPublicKey` and `verify` APIs.

Paired Ledger and Trezor operations use `_resumePairedOperation`; they do not
export the account key to identify the device again. The same route handles
legacy delegation/voting transactions, address verification, and reconnect
retries. Address verification first derives and checks the full address
locally, then retains device address derivation/display to detect a different
connected wallet. Missing pairing data fails rather than initiating an export.

Legacy signed transactions must pass `VERIFY_HARDWARE_TRANSACTION_CHANNEL`
before the store reports success. The trusted main process requires an unchanged
body, validity flag, and auxiliary data, verifies every signature with native
crypto, and requires exactly the locally derived input/withdrawal/certificate
witness keys. Registration-only certificates do not request an extra witness.
Older Trezor three-field envelopes are validated with the same checks. Transport
IDs and device model names are connection hints, not proof of wallet ownership.

---

## Trezor Integration

### Trezor Connect

Trezor uses `@trezor/connect` for device communication and multi-device support.
Daedalus initializes it with `popup: false` and renders device interaction UI
itself. The main process selects `NodeUsbTransport` exclusively: direct USB via
the pinned `usb`/libusb native module. Trezor Bridge is not required and is not
a fallback. This does not use Electron's browser WebUSB chooser.

Register listeners before initialization starts. SDK disposal removes listeners,
so pass the listener reset callback to `reinitTrezorConnect` to restore them
between disposal and initialization. Hardware service shutdown cancels pending
operations and disposes the SDK's native transport.

The renderer probes remembered devices without a Bridge installation flag.
Transport-only failures show USB recovery guidance without inserting a pathless
device into the live connection map. Existing per-device identity checks and
connector activation gates remain in force.

Unreadable-device events (including missing Linux USB permissions) cancel pending
SDK calls and show USB recovery guidance. Empty SDK device selections cancel
remembered-path probes only when no interactive call is waiting. Confirmation
dialogs keep waiting for the user to plug in a readable Trezor; background probes
must not interrupt that wait or a pending signing, address-display or key-export
operation.

Feature design: [Native Trezor USB](../../specs/007-trezor-native-usb/spec.md).
See its [validation matrix](../../specs/007-trezor-native-usb/validation.md) for
automated evidence and pending physical acceptance.

### Setup

See `source/main/trezor/connection.ts` for the live initialization contract. Do
not duplicate its manifest or transport options in workflow examples.

### Signing Flow

1. **User initiates transaction** in UI
2. **Store prepares transaction** with inputs/outputs
3. **IPC sends to main process** via `SIGN_TRANSACTION_TREZOR_CHANNEL`
4. **TrezorConnect.cardanoSignTransaction()** called
5. **Daedalus device-interaction UI appears** (`popup: false`)
6. **User confirms on device** (touchscreen/buttons)
7. **Signed transaction returned** to renderer
8. **Transaction submitted** to cardano-wallet

---

## Development

### Testing Without Device

Use mock IPC responses:

```typescript
// In test/development
jest.mock('electron', () => ({
  ipcMain: {
    handle: jest.fn(),
  },
}));

// Mock signing response
const mockSignedTx = {
  signedTransactionChunks: ['chunk1', 'chunk2'],
};
```

### Hardware Wallet Test Scripts

```bash
yarn test:hardware-wallets
yarn hardware:ledger:task607 inspect --operator reviewer-run-01
yarn hardware:ledger:task607 sign-data --operator reviewer-run-01
yarn hardware:ledger:task607 sign-tx --operator reviewer-run-01
yarn hardware:ledger:task607 batch-success --operator reviewer-run-01
yarn hardware:ledger:task607 batch-reject --index 0|1|2 --operator reviewer-run-01
yarn hardware:ledger:task607 batch-cancel --operator reviewer-run-01
```

`test:hardware-wallets` runs `hardware-wallet-tests/index.ts`, a legacy
interactive Ledger connection/public-key/disconnect diagnostic. It is not a
Trezor, transaction, CIP-8, cancellation or physical-certification suite.

The task-607 runner requires one unlocked Nano X with the Cardano app open.
It emits fixed approval tokens before device calls and privacy-safe runtime
evidence, digests and booleans afterwards. For `batch-cancel`, send `SIGINT`
during the pending device request, then physically disconnect it; host
cancellation alone does not interrupt an in-flight HID APDU. The operator
records the result and a separate reviewer approves it. Neither role enables
product support.

### Debugging

Diagnostics may log a fixed operation/status enum, but must not log USB paths,
serials, labels, addresses, xpubs, raw requests/responses or arbitrary vendor
errors. Keep physical evidence in the normalized task-607 schema.
---

## Common Issues

### Device Not Detected

**Ledger:**
1. Ensure Ledger is unlocked (PIN entered)
2. Open Cardano app on device
3. Check USB cable/port
4. On Linux, verify udev rules

**Trezor:**
1. Ensure device is unlocked
2. Close Trezor Suite (may conflict)
3. Check USB connection
4. Check OS USB permissions/drivers; installing Bridge is not a recovery step

### Native USB Release Smoke

On each supported Linux, macOS and Windows package, stop Bridge and close other
wallet applications. Pair a supported Trezor, verify a receive address on-device,
approve a test transaction, unplug/reconnect and retry, and exercise cancellation.
Check recovery from a busy device and missing USB permissions. Confirm app exit
releases USB so another wallet can open the device. Record OS/model/firmware,
package revision and results. Mocked tests do not establish physical USB support.
Also start Daedalus with a remembered Trezor unplugged, then connect it and verify
that discovery and pairing recover. Pair the same device twice to exercise USB
transport disposal and reinitialization after public-key export.

### Linux USB Permissions

Create udev rules for Ledger:

```bash
# /etc/udev/rules.d/20-hw1.rules
SUBSYSTEM=="usb", ATTR{idVendor}=="2c97", MODE="0666"
SUBSYSTEM=="usb", ATTR{idVendor}=="2581", MODE="0666"
```

For Trezor:

```bash
# /etc/udev/rules.d/51-trezor.rules
SUBSYSTEM=="usb", ATTR{idVendor}=="534c", MODE="0666"
SUBSYSTEM=="usb", ATTR{idVendor}=="1209", MODE="0666"
```

Then reload:
```bash
sudo udevadm control --reload-rules
sudo udevadm trigger
```

### Transaction Rejected

**"Ledger device: Action rejected by user"**
- User cancelled on device
- Transaction requires confirmation on device screen

**"Transaction too large"**
- Transaction has too many inputs/outputs
- Split into multiple transactions

### Timeout Errors

**"Device communication timeout"**
- Device may have locked (auto-lock)
- Re-enter PIN and try again

---

## HardwareWalletsStore

The main store (`120KB`) manages:

### State

```typescript
@observable devices: Map<string, HardwareWalletDevice>
@observable activeDevicePath: string | null
@observable isTransactionPending: boolean
@observable extendedPublicKeys: Map<string, ExtendedPublicKey>
```

### Key Methods

```typescript
// Device connection
connectDevice(deviceType: 'ledger' | 'trezor'): Promise<void>
disconnectDevice(devicePath: string): void

// Wallet creation
getExtendedPublicKey(devicePath: string): Promise<ExtendedPublicKey>
createHardwareWallet(params: CreateWalletParams): Promise<Wallet>

// Transaction signing
signTransaction(params: SignTxParams): Promise<SignedTransaction>

// Address verification
verifyAddress(params: VerifyAddressParams): Promise<void>
```

---

## Adding New Hardware Wallet Support

1. **Create main process integration** in `source/main/ipc/hardwareWallets/`
2. **Add IPC channels** in `source/common/ipc/api.ts`
3. **Update HardwareWalletsStore** with new device type
4. **Add UI components** for device-specific flows
5. **Add device detection** for USB HID identification
6. **Update tests** in `hardware-wallet-tests/`

---

## Security Considerations

1. **Private keys never leave device** - All signing on hardware
2. **Address verification** - Always verify receive addresses on device
3. **Transaction display** - Current wallet flows require device confirmation;
   exact dApp field/display coverage is not certified until task-607
4. **Physical confirmation** - Requires button press on device
5. **PIN protection** - Device locks after incorrect PINs
