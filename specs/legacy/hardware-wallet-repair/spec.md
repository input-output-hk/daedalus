# Recover a hardware wallet's local pairing

Branch: `hardware-wallet-repair`. Base: master `8a50fb5f8`.

## Problem

Deleting Daedalus's config removes device pairing records while cardano-wallet
retains the wallet and account public key. Daedalus then displays the spending
password warning and has no GUI route to repair that local association.

## User stories and acceptance

### US1: Repair the selected wallet (P1)

Given a Shelley wallet without a spending password or local pairing, when the
user clicks "Repair hardware wallet" on the warning, they can choose a supported
device model and explicitly repair the selected wallet. The dialog explains
that this choice applies to a wallet originally paired with a hardware device.
On success the warning disappears and the normal device reconnection flow is
used. Restart preserves the repaired pairing. No wallet is recreated.

### US2: Recover safely from mistakes and failures (P1)

Given cancellation, switching wallets, an existing pairing, an invalid device
choice, a failed backend read or malformed public key, repair must not write a
new pairing. An actionable localized error permits retry. Duplicate submission
must not start multiple repairs. No password or recovery phrase is requested.

## Requirements

- Add the repair link alongside the existing Set a password action.
- Require an explicit device selection; support the Ledger and Trezor models
  implemented by this checkout. Keystone support is outside this master-based
  feature, because its device type and signing implementation are absent.
- Retrieve the selected wallet's extended account public key through the
  password-free backend endpoint. Validate encoding and 64-byte payload before
  writing public key and chain code to its network-scoped local pairing.
- Do not persist device availability or invent a device identity, firmware or
  physical path. Do not claim the selection proves ownership.
- Recheck the selected wallet and existing pairing immediately before writing.
- Preserve all other wallets, device entries, backend wallets and funds.
- Localize new user-visible text in English and Japanese.

## Success criteria and edges

Automated acceptance covers successful repair, all supported model mappings,
bad responses, backend/storage errors, duplicate submission, route changes,
existing metadata and cancellation before submission. The UI test exercises
opening, choosing, submission and errors from the warning screen. Physical
restart/reconnection remains a manual smoke test.

Single-wallet fetch/update responses also restore hardware classification from
the saved pairing, independent of device availability, matching wallet-list
behavior. Missing device IDs never trigger bulk pairing removal.

## Live connection state

Persist identity and account metadata only. Remove obsolete disconnected fields
from pairing/device records on read and strip them from every metadata write.
Use observable in-memory transport events for sidebar availability, candidate
selection, address verification and signing. A saved false flag cannot make a
missing device available; a saved true flag cannot block a live matching device.
Keep live vendor/identity checks, derive models from live devices, and preserve probe/reconnect behavior, ambiguity
rejection, signature verification and operation cancellation on disconnect.
For Ledger, a remembered model does not restrict which Ledger can sign for
the same account. Use the live model for capabilities and refresh its metadata;
the account-derived signature checks remain the ownership boundary. Resolve a
known Ledger path or require a unique live Ledger when no bound path exists.

## Native Trezor reconnection follow-up

After repair, native sending must recover a missing or stale transport path
from a uniquely matching connected Trezor. Probe the selected live path before
persisting it; refuse ambiguous devices, a changed pairing, or a disconnected
or replaced device during that probe. Preserve the paired account public key
and existing transaction/signature checks. Device model selection alone does
not establish account ownership.

## Review requirements

- Malformed pairings must not crash connectivity or wallet-list loading. A record without a usable device can be repaired.
- A remembered Trezor model is metadata, not account authority. Reconnect selects an unambiguous live device by path/identity, probes it and refreshes its model while retaining ownership checks.
- Persisted repair remains successful when a subsequent refresh fails.
- Missing device IDs never erase pairings.
- Hardware diagnostics use the application logger with existing redaction boundaries.
- The repair selector uses the shared themed Select, and account-key requests follow neighboring error/logging conventions.
- A saved Trezor device ID is a selection preference, not an account boundary. Prefer that device among multiple connections; otherwise use a stored path or a single live Trezor. Reject ambiguous selections.
- A replacement Trezor with the same account remains usable after an earlier device was paired or a wrong device's signature was rejected. Successful account-key export updates the pairing's device ID.
- Selecting a repair model closes the option list and keeps the chosen value.
