# Hardware wallet repair implementation plan

## Technical context

The warning is `SetWalletPassword`, rendered only when both hasPassword and
isHardwareWallet are false. Pairings are persisted immediately by LocalStorageApi
through the authenticated electron-store IPC under network-HARDWARE-WALLETS.
HardwareWalletsStore reads that record at startup. The backend endpoint
GET /v2/wallets/{walletId}/keys?format=extended exists in the pinned upstream
revision e0c5ba1763d34d3ca021c242925aec3394f17317 and returns acct_xvk bech32.
The existing POST account-key method derives keys and requires a passphrase;
it cannot serve this purpose.

## Design and contracts

1. Add a typed GET request and AdaApi method, without logging returned keys.
2. Put supported repair model descriptors and strict key decoding in a focused
   utility. Reuse DeviceModels and DeviceTypes; require a known selection.
3. Add a guarded asynchronous HardwareWalletsStore repair operation. Serialize
   repairs, bind to the selected wallet, check for a usable pairing before and
   after the backend read, and write only that wallet's metadata. Refresh the
   local hardware cache after persistence and let the wallet poll update the
   wallet list. Refresh failures do not undo a successful repair.
4. Add a dialog container and presentation component. The warning opens the
   dialog; it pins the original wallet identity, offers an empty initial selection,
   disables submission until chosen and during repair, and shows a localized
   retryable error. Close on wallet change. Cancellation is disabled during the
   short commit operation so no hidden repair continues after a cancel action.
5. Add English messages and Japanese translation placeholders, and regenerate catalogs. Existing
   Set a password behavior stays available.

## Validation

Ledger model correction: a paired Flex label (europa) must not reject a live
Nano X at the bound Ledger path. Resolve the live vendor/path, probe the app and
refresh the model/name metadata. Use the live model for capability evidence.
Without a bound path, require a unique connected Ledger across models. Retain
the main-process account-derived witness/signature checks and invalidate cached
app versions whenever waiting resolves a device connection.

Ledger follow-up: making the transport map observable requires the discovery
write after waitForLedgerDevicesToConnectChannel's await to run in an action.
Observe live wallet connectivity in a regression and exercise insertion and
replacement through waitForLedgerTransportDevice with both observed and always
action enforcement. The event-driven map writes already execute synchronously
inside the connection-status action.

Device evidence (2026-12-03 14:32 UTC) shows Model T returns a successful,
matching transaction hash and expected Shelley witness with chainCode null.
Treat null and undefined as absent chain code; continue rejecting any actual
chain code and verifying the signature, key ownership and full witness set.
Cover the observed null response with real signature verification and reject
a tampered signature with the same null optional field.

Remove persisted status fields at the local-storage boundary using field-level
deletes so migration does not overwrite concurrent metadata changes. Strip old
flags on writes, including nested transport payloads. Make the live device map
observable and centralize matching by path, vendor/model and available Trezor
identity. Switch all metadata-status readers to that lookup. Startup no longer
marks pairings disconnected and transport updates no longer write that state.
Test migration/preservation, stale true/false records, sidebar reactivity,
address/signing reconnects, routine device events and real disconnects.

Add diagnostic checkpoints with a consistent HW-TX prefix to the
application logger: renderer signing IPC, Trezor request/response
shape, envelope/witness checks, cryptographic verification, signed transaction
assembly, native approval error mapping and backend submission. Log counts,
types, lengths, body-hash equality and errors rather than full transaction,
public-key, chain-code or signature payloads. Preserve all signing checks.

For native Trezor signing, prefer the saved identity, then the stored path or a
unique live device of the same vendor. Query its features and refresh its model.
Recheck the live connection and pairing before updating transport metadata.
Test missing/stale paths, ambiguity, probe
failure, and disconnection/replacement races without exporting account keys.
Trezor getFeatures emits routine device-changed events that replace both map
payloads and reloaded pairing objects. Compare stable device/account fields;
track connection generations for real disconnects or identity changes instead
of comparing JavaScript object references.

Treat the remembered Trezor ID as a preference during discovery, while retaining
strict device-ID and generation checks across each asynchronous probe. Account
ownership remains enforced by the main-process witness checks. Let a successful
account-key export replace the saved ID, so Add wallet can also correct stale
identity metadata. Guard incomplete records in connection events and wallet
lookups. Pass the repair model text through Select's label prop to avoid label
click forwarding reopening the options after a choice.

Use the project's Nix development environment, sharing existing dependency
outputs without executing parallel shell hooks that rebuild native modules.
Focused Jest: serializers/key validation, store persistence/races/failures,
warning/dialog integration. Run TypeScript compile, changed-file ESLint,
Prettier/stylelint and i18n extraction/validation.

Manual: with a disposable known hardware wallet whose local record is missing,
repair each supported vendor; verify warning dismissal, restart persistence,
reconnect and verify an address on device. No automated test certifies hardware.

## Constitution check

Preserves backend identity and signing boundaries; uses established local
storage and UI patterns; no private key or recovery phrase access; explicit
supported device choice.
Artifacts use this existing family's unnumbered branch style; generic helpers
requiring numbered branches are not used to switch or rename the worktree.

## Review changes

Use the wallet classifier's nonempty-device predicate for repair eligibility. Guard null and incomplete records at the storage and connectivity boundaries. Treat persistence as the repair's success boundary; report refresh failures through logging and let normal polling recover. Resolve Trezor models from live probes with identity, account and disconnect-generation rechecks. Replace the native model selector with the shared themed Select and align account-key transport, error wrapping and logging with neighboring APIs. Remove console duplication, guard missing device IDs, tidy test declarations and names, and remove worktree/commit-history narration.
