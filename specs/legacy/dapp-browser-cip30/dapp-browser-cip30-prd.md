# Embedded dApp Browser And CIP-30 Wallet Connector PRD

## Overview

Add a wallet-scoped, curated dApp browser to Daedalus with an isolated Electron guest window and a standards-conformant Cardano wallet connector. The connector exposes the current CIP-30 key-wallet API, active key-wallet extensions CIP-95 and CIP-103, packaged-enabled proposed CIP-104, and policy-gated proposed CIP-142. CIP-104 is available to software wallets and to hardware wallets whose connector capability is certified and packaged. It supports Shelley software wallets, Ledger wallets, and Trezor wallets; Byron wallets are excluded.

Remote dApp content is treated as hostile. It never runs in the existing privileged renderer, never receives the existing preload or IPC surface, and never connects through an external-browser transport. A main-process capability broker authenticates the guest, origin, route-selected wallet, network, negotiated extensions, and exact request bytes. Trusted Daedalus UI owns connection, key-disclosure, signing, data-signing, and submission consent.

The feature also introduces full-ledger transaction context, witness-only software signing, arbitrary-CBOR hardware signing, ordered CIP-103 batch signing and submission, exact CIP-8 message signing, and wallet-level soft collateral management.

## Task Tracking

- Companion tasks JSON: [dapp-browser-cip30-tasks.json](dapp-browser-cip30-tasks.json)
- This PRD and its companion task graph are the canonical plan for this feature.
- Implementation progress must update both files together.
- Task-300 completed on 2026-08-25: shared manifest-backed request, method-result, public-error, approval-decision, and Electron envelope validation now enforces the frozen wire shapes and product limits before IPC/backend access; production broker dispatch remains task-402 scope.
- Task-301 completed on 2026-08-25: the main-process schema-backed extension registry now validates descriptors at startup, keeps known/supported/enabled states separate, composes CIP-103 through the effective CIP-95 `signTx` override, and rechecks backend/network/device/package-policy capability before invocation; CIP-104 remains interoperability-disabled, CIP-142 remains packaged-policy-gated, and CIP-8/CIP-106/CIP-141 have no runtime descriptor.
- Task-302 completed on 2026-08-26: a bounded byte-preserving CBOR cursor now validates complete Conway envelopes, retains exact body/witness/isValid/auxiliary/output/collateral-return spans, rejects malformed and structurally ambiguous encodings, and derives transaction IDs with true Blake2b-256 over the original body bytes; semantic transaction effects remain task-303 scope.
- Task-303 completed on 2026-08-26: the shared Conway semantic engine now normalizes every supported body/witness field and review effect, verifies exact auxiliary/script-data commitments and script/datum bindings, applies ledger redeemer ordering and full-value collateral risk, fails closed on incomplete trusted context, and keeps hardware representation failures separate from semantic validity; task-304 remains responsible for supplying and authenticating backend context.
- Task-304 completed on 2026-08-26: strict main-owned context capture now independently validates the revision-1 backend response, exact input/output and authoritative earlier/pending bytes, ownership derivation evidence, every frozen record and digest/token identity field, route wallet/network binding, immutable W/G/P snapshots, and pre-existing Ed25519 witnesses before semantic review; production broker dispatch remains task-402 scope.
- Task-305 started on 2026-08-26: implementing pure exact CIP-30 address, value, UTxO, balance, pagination, and side-effect-free collateral serialization over authenticated backend snapshots; broker dispatch remains task-402 scope.
- Task-305 completed on 2026-08-26: pure common serializers now normalize route-valid Shelley addresses, preserve exact authenticated UTxO-pair bytes, canonically encode Value/Coin results, aggregate every controlled UTxO, select deterministic covering prefixes, enforce CIP-30 pagination errors and limits without an item cap, and choose smallest sufficient payment-key pure-ADA collateral combinations without preparation or a 5 ADA ceiling. The implementation also corrected one frozen positive enterprise-address fixture whose credential was one byte short, labels `getCollateral` deprecated, and retains authenticated snapshot outputs for later task-402 dispatch. Focused Jest passed 40 tests; TypeScript compilation and focused formatting checks passed.
- Task-306 completed on 2026-08-26: strict shared witness primitives now decode only bounded VKey witness-set results, derive signer key hashes, verify every Ed25519 signature over the Blake2b-256 hash of the exact original body bytes, emit canonical VKey-only deltas, and merge fresh witnesses without changing body identity or any raw script, datum, redeemer, bootstrap, or other immutable witness field. Existing context verification reuses the same signature primitive. The accepted task-203 endpoint already returns witness-only CBOR plus the expected body hash, so the conditional legacy `transactions-sign` full-envelope comparator remains absent. Focused Jest passed 10 tests; focused ESLint and Prettier checks and TypeScript compilation passed.
- Task-307 completed on 2026-08-26: strict profile-only CIP-8/COSE primitives now canonically produce and independently verify untagged COSE_Sign1 and COSE_Key bytes, exact protected and unprotected headers, attached payloads, empty external AAD, normalized payment/stake/DRep credentials, public-key hashes, and Ed25519 signatures. Raw DRep IDs and matching type-6 raw/Bech32 addresses normalize identically; malformed request hex fails before a signer-ready request exists; legacy missing-version output is accepted only through an explicit verification-only option. Focused Jest passed 15 tests across the implementation and frozen task-002 contracts; focused ESLint, Prettier, and TypeScript compilation passed.
- Task-400 completed on 2026-08-26: canonical `/apps/:id` and `/settings/dapp-connections` identities now support localized Shelley-only wallet selection, invalid dApp routes clear authority instead of selecting the first wallet, and one route-selected eligibility gate excludes Byron, restoring, nonresponding, and deleted wallets. Existing main-owned route observation still revokes and closes the guest on navigation or wallet switches. Focused renderer and main route-lease Jest suites, TypeScript compilation, and i18n catalog validation passed; task-406 and task-408 retain ownership of the concrete catalog and connection-settings pages.
- Task-401 completed on 2026-08-26: a dedicated main-only grant repository now validates and atomically persists only canonical exact-origin, wallet, network-genesis, read/key-disclosure, extension, and catalog-identity-or-Diagnostics authority with restrictive file permissions, fail-closed corruption repair, and explicit wallet/catalog/forget/scope invalidation. Live capabilities remain memory-only and require exact guest, document, origin, connection, route, wallet, and network identity; lifecycle revocation suppresses stale delivery without owning authorized submission execution. Existing startup launcher policy and negotiation continue to omit disabled CIP-104/CIP-142 namespaces. Focused Jest passed 5 tests; TypeScript compilation and focused formatting passed.
- Task-401-a completed on 2026-08-26: one main-owned immutable FIFO consent coordinator now issues correlated IDs, retains frozen broker payloads outside the renderer, enforces the five-minute trusted-input inactivity timeout, cancels pre-authorization work on guest/trusted lifecycle loss, lets authorized submissions finish without stale delivery, and hides/restores the guest around global consent. One authenticated awaited trusted-renderer channel drives an App-level MobX dialog with replay-safe decisions, originating-control focus restoration, and localized en-US/ja-JP connection and elevated key-disclosure copy. Focused Jest passed 27 tests, including the 80-channel privileged IPC audit; TypeScript compilation, focused ESLint, i18n validation, and focused Prettier checks passed. Task-402 remains responsible for routing every enable/grant creation or expansion through this coordinator.
- Task-402 completed on 2026-08-27: the sole guest CIP-30 gateway now authenticates the exact guest top frame, origin, document generation, catalog-or-Diagnostics identity, route lease, wallet, and network before and after every call. Main-owned grants and live sessions compose task-301 capability negotiation with task-401-a-only connection/elevated-disclosure consent; a strict authenticated trusted-renderer executor supplies pinned backend capability, exact empty-transaction context, and source addresses. Provider metadata, `isEnabled`/`enable`/`getExtensions`, network, address, UTxO, balance, pagination, and side-effect-free collateral methods reuse task-300 schemas, task-304 context reconciliation, and task-305 serializers. Future or unnegotiated methods refuse before executor access; offline/sync maps to `InternalError`, account drift suppresses results with `AccountChange`, and node stop/crash revokes sessions. Focused Jest passed 99 tests; TypeScript, focused ESLint/Prettier, and main/renderer builds passed. A direct development Electron preload smoke exited SIGILL under enforced sandboxing; no bypass was used, production launch remains disabled pending tasks 406/407, and installed-package adversarial runtime remains task-802.
- Task-403 completed on 2026-08-27: the three frozen CIP-95 public-key getters now pass through the existing authenticated broker, capability Dispatcher, and trusted renderer executor only for a negotiated CIP-95 live session with separately persisted `governance-key-disclosure` authority. Strict executor validation accepts only exact lowercase raw 32-byte DRep/stake keys, Daedalus preserves the backend's confirmed/pending/unknown registration classification unchanged, and route/wallet/network drift suppresses stale results. Declined expansion preserves the base grant, while governance disclosure remains independently revocable. The localized global consent now explains stake/DRep governance correlation and separate revocation. Focused Jest passed 53 tests; TypeScript compile, i18n validation, focused ESLint/Prettier, Storybook build, and English/Japanese visual checks passed. Task-504 retains CIP-95 signing.
- Task-404 completed on 2026-08-27 with the explicit terminal-disabled outcome: the Proposed CIP-104 source, listed implementor references, repository research/history, and pinned backend evidence contain no independently reproducible exact `cbor<Bip32PublicKey>` vector or precise raw-vs-byte-string rule. No positive fixture was invented. The internal known-method contract now records `terminal-disabled`; registry/policy/backend evidence cannot enable 104, the preload omits its namespace even when requested, and direct broker invocation refuses before consent or wallet execution. No xpub, runtime disclosure UI, supported-extension claim, log, telemetry, cache, or backend path exists. Focused contract/registry/preload/broker tests and TypeScript/format checks passed. Reopening requires a separate task with a named implementor release and reproducible byte-exact vector.
- Task-405 completed on 2026-08-27: the frozen Proposed CIP-142 namespace now reaches the existing authenticated dispatcher without a new schema, backend call, renderer operation, or privileged channel. `api.cip142.getNetworkMagic()` returns the main-owned configured plain-number magic only for a requested and negotiated live CIP-142 capability when the packaged launcher policy has `cip142Revision >= 1`; invocation rechecks the gate, disabled or unnegotiated namespaces remain absent/refused, and a policy change requires a fresh enable handshake. Base `getNetworkId()` is unchanged. Mainnet, preprod, preview, custom, Shelley-genesis, namespace, disabled-policy, and no-executor fixtures passed within 36 focused Jest tests; TypeScript compilation, focused Prettier, and main production build passed. Packaged defaults remain revision 0 disabled.
- Task-406 completed on 2026-08-27: a revisioned immutable bundled catalog now separates renderer-safe local presentation from main-resolved authoritative network URLs and accepts only opaque catalog IDs over authenticated trusted IPC. Main repeats route/policy checks, tracks guest open/close state, and prunes removed or identity-changed catalog grants at startup. The exact wallet page uses one MobX store for route-selected Shelley-wallet/node readiness and renders only local icons and polished en-US/ja-JP names, descriptions, controls, and a prominent compatibility-tested-not-audited-or-endorsed disclaimer. The preferred switch independently hides/refuses catalog launch without enabling Diagnostics. Production revision 1 deliberately contains no external entry until task-806 supplies release-approved URL/resource/compatibility evidence. Focused Jest passed 41 tests; TypeScript, i18n, focused lint/style checks, Storybook and production bundles passed; browser verification covered English/Japanese ready, not-ready, and unavailable states without horizontal overflow.
- Task-501 completed on 2026-08-27: a strict clone-safe review contract now derives directly from the task-303 `SemanticTransaction`, preserves ordered complete effects and exact body/envelope/witness/isValid/auxiliary identities, and repeats the task-304 completeness gate before approval. The global consent mount routes connection/disclosure and transaction sign/submit presentations without adding another queue or executor. Signing review exposes body identity, warns that `isValid` is unsigned, and shows maximum collateral risk; submission review separately exposes the exact outer envelope. Unknown effects, incomplete commitments, and unresolved collateral disable approval. The obsolete wallet-picker demo and theme token were removed; complete en-US/ja-JP copy and signing/submission/incomplete Storybook states were added. Focused Jest passed 45 tests, TypeScript compilation, i18n validation, focused ESLint/Prettier, and Storybook build passed. Browser verification passed English desktop and Japanese 480px layouts with internal scrolling, correct actions, visible collateral review, and no horizontal overflow. Tasks 503/505 remain the only future review constructors/executors.
- Task-503 completed on 2026-08-27: base software `api.signTx` now validates exact Conway/network bytes before privileged work, binds one authenticated task-304 context snapshot to the task-501 review, requires fresh global consent and a transient password, and sends the identical original full CBOR/`partialSign` pair to the pinned witness-only backend. Main requires index/body-hash identity, verifies every returned Ed25519 VKey over the exact original body hash, rejects malformed/non-VKey/tampered results, strips existing witnesses, and releases only the canonical fresh VKey delta. Proof/password failure, decline, partial empty `a0`, hardware refusal, and stale authority follow canonical behavior. Negotiated CIP-95 `signTx` remains refused until task-504 installs its override; the task graph now records task-503 as that dependency. Focused Jest passed 61 tests; TypeScript, i18n, focused lint/style/format, Storybook build, and English/Japanese visual interaction checks passed.
- Task-504 completed on 2026-08-27: negotiated CIP-95 `api.signTx` now reuses the task-503 exact context/review/consent/password/witness path with `governance-transaction-signing` authority, DRep key-hash witness requirements, and canonical DeprecatedCertificate code 3. Conway certificate effects retain key/script/target identities, making DRep registration/deregistration/update and voter identity explicit in the existing trusted review. `api.cip95.signData` reuses task-502 after deriving the authenticated DRep credential from key state; raw DRep IDs and matching type-6 addresses produce identical independently verified COSE, while mismatched, unnegotiated, script, unsupported, declined, and stale cases fail canonically. Focused Jest passed 91 tests; TypeScript, i18n, focused non-decoder lint/format, Storybook build, and English/Japanese visual checks passed. The pre-existing transaction decoder lint baseline remains unchanged.
- Task-505 completed on 2026-08-27: `api.submitTx` now receives a separate exact full-envelope review through the global consent coordinator, marks the approved operation as submission-authorized, and forwards only the frozen original CBOR to the pinned wallet-scoped durable submission endpoint. Main accepts only fixed attempted/reconciled statuses and releases the locally derived transaction ID after exact returned-hash equality; decline, backend failure, malformed bytes, and mismatched results fail canonically. A single in-process per-wallet FIFO coordinator now serializes dApp submission with native software sends and the hardware select-sign-submit lease, while different wallets remain independent; reset/error paths release idempotently. Post-authorization route loss no longer skips backend invocation, and existing coordinator coverage proves stale delivery suppression without cancel/repeat. Focused Jest passed 56 tests; TypeScript, i18n, focused lint/format, and renderer production build passed.
- Task-600 completed on 2026-08-27: production now pins the validated `@cardano-foundation/ledgerjs-hw-app-cardano@8.0.0` artifact and root Yarn identity, with the three removed hex helpers migrated to strict decoding and lock-bound Ledger/Trezor evidence refreshed. One main-owned `HardwareWalletService` now owns detection subscriptions, transports, idempotent disposal, explicit Ledger/Trezor cancellation, and generation-based late-result suppression; all existing UI calls retain authenticated trusted IPC and no guest channel was added. Focused lifecycle/IPC Jest passed 7 tests, the 14-test capability matrix passed, TypeScript and focused ESLint/Prettier passed, and main/renderer production bundles built. Tasks 601-607 retain exact transaction/path models, vendor adapters, proof verification, integration, and physical certification.
- Task-601 completed on 2026-08-27: a vendor-neutral exact hardware model now consumes task-304 context, digest-bound required proof rows, original task-303 envelopes, trusted ownership paths, and task-306 VKey primitives without accepting coin-selection reconstruction or vendor payloads as authority. Normal/collateral and other proof kinds join exact owned credentials; references never request signers; owned outputs require exact encoded network/header/credential equality; expected required/pre-existing/requested/missing/unexpected witness sets remain explicit. Partial no-path returns canonical `a0` without device interaction, and every current locked Ledger 7/Ledger 8/Trezor task-006 row remains pre-device rejected. Returned hardware VKeys must exactly match the requested set and pass body-hash/key-hash/Ed25519 verification. Focused Jest passed 31 tests including the locked 14-row matrix and service regression; TypeScript and focused lint/format passed. No device row or certification was promoted.
- Task-602 completed on 2026-08-27: a common Ledger 8 adapter now maps task-601's authenticated exact model to the full frozen ordinary, Plutus, Conway, CIP-95, output, certificate, voting, collateral, and set-tag request inventory. Before device interaction it independently reconstructs canonical transaction-body CBOR from the generated Ledger request and requires byte equality with the immutable original, rejecting noncanonical variants, proposal procedures, mixed set tagging, unbound paths, and unsupported forms. The main-owned hardware service reuses task-600 cancellation, requires the exact device-returned body hash and witness-path set, derives each public key from the device, and verifies key hashes, Ed25519 signatures, completeness, duplicates, pre-existing keys, and extras before releasing canonical fresh VKeys. The locked task-006 source inventory and cases were revalidated; focused Jest passed 24 tests, TypeScript, focused lint/format, and the production main build passed. Physical/emulator certification and product enablement remain unset/disabled for task-607, while task-606 retains legacy UI/broker cutover.
- Task-603 completed on 2026-08-28: a main-owned exact Trezor Connect 9.7.2 adapter now maps task-006's frozen ordinary, Plutus, supported Conway certificate, output, collateral, and set-tag inventory from the task-601 model. External Shelley/Byron addresses, owned address parameters, pool owners, and IPv4/IPv6 relays use the exact Trezor wire forms. Before device interaction, Daedalus reconstructs canonical transaction-body CBOR entirely from the generated request and requires byte equality with the immutable original; governance voting, proposals, treasury, donation, unsupported DRep/committee certificates, mixed set tags, and unbound paths fail closed. The service requires the returned exact body hash, rejects bootstrap witnesses and unexpected auxiliary or chain-code proof material, binds returned Shelley public keys to the requested hashes, verifies every Ed25519 signature and witness-set completeness, and releases only a fresh VKey delta. The locked task-006 source inventory was revalidated; focused Jest passed 28 tests, TypeScript and focused ESLint/Prettier passed, and static/mock proof remains product-disabled pending tasks 606/607 and physical certification.
- Task-604 completed on 2026-08-29: exact Ledger and Trezor CIP-8 message adapters now consume one trusted path/address preparation model for payment, stake, pointer, enterprise, raw DRep, and matching type-6 DRep inputs. Both DRep forms bind the exact role-3 credential/path and normalize to device key-hash mode; base signing retains full address parameters. Vendor requests preserve the exact payload without silent hashing, raw public-key/signature/address material is validated, Trezor vendor COSE is ignored, and task-307 primitives reconstruct and independently verify canonical untagged Daedalus COSE before release. The 65,536-byte boundary remains accepted and 65,537 bytes fail before device work. Focused Jest passed 28 tests, TypeScript compilation, focused ESLint/Prettier, and the main production build passed. Public hardware routing and exact Trezor model/firmware product enablement remain disabled pending tasks 606/607.
- Task-605 completed on 2026-08-30: one main-owned Ledger/Trezor operation lifecycle now distinguishes host cancellation, device/transport invalidation, and unexplained stale generations across exact transaction, exact CIP-8, and legacy signing. Every completion rechecks its captured generation before releasing witnesses or COSE; cancellation invalidates before closing/cancelling transports, and concurrent operations retain the terminal reason until all settle. Frozen task-006 mappings now expose operation-specific UserDeclined for explicit device or host refusal, ProofGeneration for device/transport/capability/proof failures, and InternalError for malformed/unclassifiable or unexplained stale failures. Signing state remains memory-only and a fresh service/startup never resumes an operation. Focused Jest passed 5 lifecycle/adapter tests plus the 14-test capability matrix; TypeScript compilation and focused ESLint passed.
- Task-606 completed on 2026-08-30: dApp and native hardware transaction flows now retain task-304 context through trusted review, route the unchanged task-601 exact model through one authenticated main IPC channel, and merge only independently verified fresh VKey witnesses into the original envelope. Hardware wallets never enter software signing or passphrase paths. Native payments and explicit collateral preparation use the same base16 construct/context/sign/durable-submit path, shared wallet send lease, collateral tracking, and pending/history reconciliation. Task-006 physical/product gates remain disabled until task-607. Focused Jest passed 65 tests, TypeScript compilation and main/renderer production builds passed, and focused ESLint completed with zero errors.
- Task-608 completed on 2026-08-30: base payment/stake and CIP-95 raw/matching-type-6 DRep data signing now route only through the task-604 exact Ledger/Trezor adapters over one authenticated privileged channel. Exact vendor, model, app or firmware, matrix revision, physical-certification, certified-extension, and packaged-activation evidence is checked before negotiation and immediately before device invocation; disabled, malformed, unsupported, cancelled, and stale cases fail closed with no software, passphrase, backend-signing, or vendor-COSE fallback. The task-607 certified-row registry and packaged activation remain empty. Focused Jest passed 94 tests; TypeScript, main/renderer production builds, and focused lint passed.
- Task-607 completed with explicitly scoped certification on 2026-08-31: existing task-608 public-routing and task-705 ordered-queue mocks remain the cross-vendor integration evidence, while a permanent production-Ledger-8 runner physically certified the attached Nano X with Cardano app 7.3.0. Reviewer-approved privacy-safe records cover payment, stake, direct and matching type-6 DRep messages, one exact transaction, and one ordered batch with a canonical empty-witness item; physical refusal at every batch position, cancellation without staged-result release, disconnect/reconnect recovery, returned body hashes, witness keys/signatures, and locally reconstructed COSE all passed. Product activation remains disabled. By explicit operator decision, remaining Ledger models, app-major-8, and representable Trezor rows are deferred to non-blocking tail task-906.
- Planning revision 1.7.28 on 2026-08-30 adds task-608 for the missing public Ledger/Trezor base and CIP-95 data-signing bridge plus exact certified-row capability evidence; keeps hardware activation packaged and default-disabled; moves final physical certification in task-607 after task-608 and the task-705 batch queue; assigns task-705 deterministic mocked/emulator coverage and task-607 the final physical single/batch matrix; makes task-708 the atomic CIP-103 advertisement/negotiation/execution cutover; and narrows task-800 to single-transaction ledger/parser/COSE differential and fuzz coverage while task-708 owns CIP-103 graph coverage.
- Task-700 completed on 2026-08-27: canonical CIP-103 request/result/error/preflight contracts now drive manifest-backed clone-safe sign/submit adapters and pure immutable ordered batch preflight. Every item validates exact bounded Conway CBOR and explicit network identity before side effects, preserves independent full-CBOR digest/body hash/index identities without deduplication, normalizes `partialSign`, and uses one stable first-failing index formatter. Focused Jest passed 10 tests; focused ESLint and Prettier checks and TypeScript compilation passed. Tasks 701-707 retain context resolution, conflict detection, review, signing, and submission.
- Task-701 completed on 2026-08-27: one pure ordered overlay now resolves every normal, collateral, and reference input from exact strict-earlier output spans or the authenticated backend pending/node snapshot while retaining source provenance and caller order. One main-owned coordinator freezes the original full-CBOR vector, captures exactly one task-304 context, checks vector identity, and returns the immutable indexed resolution without recapture. Duplicate items remain independent; self/forward/unresolved inputs, role mismatches, and exact-byte conflicts reject the whole batch at the original index even with `partialSign=true`. Focused Jest passed 24 tests; TypeScript compilation and focused ESLint/Prettier passed. Tasks 702-707 retain conflict flags, review, witness staging, and submission.
- Task-702 completed on 2026-08-30: the pure caller-ordered overlay now retains item-scoped conflict flags and ledger-outcome effects without rejecting signable conflicts or creating an aggregate. Normal and collateral inputs identify the first earlier claimant; references remain dependency-only. Valid items claim normal inputs and produce ordinary outputs, while invalid items claim collateral and produce only a collateral return at its ledger output index. Each item independently retains semantic, spent, referenced, and produced effects. Focused CIP-103 Jest passed 12 tests; TypeScript and focused lint passed.
- Task-703 completed on 2026-08-30: a strict clone-safe batch review contract now derives separate sign and submit consent from the authenticated ordered overlay, preserving per-item effects, current/pending dependencies, conflict flags, exact body/envelope identities, and maximum collateral without aggregate totals. The trusted dialog fails unsupported items before host/device confirmation, keeps one ordered accessible review while the guest is hidden, and provides one-password software, ordered hardware, attempt-all submission, and interruption-recovery guidance in polished en-US and ja-JP. Focused Jest passed 22 tests; TypeScript, i18n validation, Storybook build, and focused lint passed; browser verification covered all 18 supported theme/locale combinations and a narrow blocked-submit state.
- Task-704 completed on 2026-08-30: a dormant main-owned CIP-103 software batch signer now binds one approved ordered review, one authenticated backend context, and one transient password to exactly one witness-only backend call for task-708's later atomic extension cutover. It verifies every aligned body hash and VKey signature against the immutable reviewed envelope, enforces optional per-item CIP-95 required key hashes, stages only in call-local memory, and returns the frozen ordered witness array only after total success. Missing, extra, reordered, malformed, mismatched, late-failing, or review-mismatched results release nothing; ProofGeneration and DeprecatedCertificate remain distinct. Focused Jest passed 42 tests; TypeScript and focused lint passed.
- Task-705 completed on 2026-08-30: the dormant main-owned CIP-103 signer now includes a reviewed caller-ordered hardware queue for task-708's atomic cutover. It identity/context-checks every exact preparation before the first device call, stages canonical `a0` for a partial-sign item with no requested hardware key without confirmation, invokes ready Ledger/Trezor items strictly in order, independently verifies every returned VKey signature, and keeps all results in call-local memory until total success. Abort invokes device cancellation once, suppresses in-flight late completion, and stops later items; deterministic rejection at every batch position releases nothing. Existing hardware generation invalidation remains the device-level stale guard, while task-607 retains final physical certification. Focused and hardware regression Jest passed 54 tests; TypeScript and focused lint passed.
- Task-707 completed on 2026-08-30: a dormant main-owned CIP-103 attempt-all runner now binds one approved submit review to the exact caller-ordered CBOR/hash vector for task-708's atomic cutover. Every authorized item is attempted sequentially without guest-route input; earlier failures never stop later items, and successful responses must retain the reviewed transaction hash. All success returns frozen aligned hashes. Any failure rejects with the aligned hash/TxSendError array itself, never an Error or resolved settled wrapper; malformed, mismatched, rejected, expired, and thrown responses become fixed error entries. The existing preload already reconstructs that frozen rejection contract directly. Exact retries rely on cardano-wallet pending reconciliation, no Daedalus journal or signing persistence exists, and process exit naturally leaves later calls unattempted. Focused broker/consent/preload/schema/executor/submission Jest passed 61 tests; TypeScript and focused lint passed.
- Task-800 completed on 2026-08-30: pinned differential tests now prove the three supported Conway ledger encodings retain their source body hashes and normalize to identical semantic effects. Deterministic parser mutation coverage enforces exact body identity for every accepted byte mutation and rejects duplicate keys, invalid tags, excessive nesting, every truncation, and trailing bytes. Commitment mutations cover auxiliary data, redeemers, datums, Plutus scripts, reference scripts, language views, and existing witnesses; exhaustive generated VKey-witness and CIP-8 COSE_Sign1/COSE_Key byte mutations all fail verification. No parser bug was discovered, so no regression source fixture was added. Focused differential/fuzz and exact-CBOR/transaction/witness/CIP-8 Jest suites passed 98 tests; TypeScript compilation and explicit focused ESLint passed.
- Task-407 completed on 2026-08-27: Diagnostics now offers a localized explicitly untrusted arbitrary-dApp launcher over the existing authenticated browser channel, with shared Shelley-wallet eligibility, independent packaged-policy availability, one-use main-memory URL staging, and an exact-wallet dApp-route handoff consumed only after the main-owned lease commits. Main accepts credential-free HTTPS in production and explicit loopback HTTP only in development, retains only canonical origins in normal diagnostics grants, and extends the fixed proxy with numeric public diagnostics tunnels plus numeric loopback-only development HTTP forwarding. Focused Jest passed 114 tests; TypeScript, focused lint/style/format, i18n, main/renderer/Storybook builds, English/Japanese browser checks, and the in-process proxy smoke passed. The direct development Electron fixture exited SIGILL under enforced sandboxing; no bypass was used.
- Task-408 completed on 2026-08-27: a single authenticated trusted-renderer management channel now projects main-owned saved grants into localized connection settings without making the renderer authoritative. Close, disconnect, and forget have distinct documented behavior; disconnect, forget, disclosure revocation, repair, and wallet pruning cancel pending consent and revoke matching live capabilities before durable mutation while preserving already-authorized submission execution semantics. CIP-95 governance-key disclosure is independently visible/revocable, CIP-104 remains terminal-disabled with only defensive legacy-scope removal, and corruption exposes one fail-closed empty-store repair path. Successful authoritative wallet inventory refresh prunes absent IDs, while backend-confirmed wallet deletion triggers immediate cleanup. Focused service/IPC/store/component and 84-channel privileged-manifest tests, TypeScript and Storybook builds, i18n validation, and English/Japanese narrow-layout browser checks passed.
- Task-409 completed on 2026-08-27: a dedicated main-owned versioned collateral-preference repository now atomically persists only wallet/network/target/input identity with fail-closed repair, while a route-authenticated service derives ready/not-ready/preparing/in-use/will-be-spent/stale projections from fresh exact empty-transaction wallet context and adopts existing payment-key pure-ADA candidates deterministically. One authenticated trusted IPC channel feeds a projection-only `CollateralStore`; the wallet dApp page presents all eight specified states, explicit preparation through the normal confirmed Send route, metadata-only clearing, and polished en-US/ja-JP 5 ADA convention copy. `charged` is represented but final accepted-invalid/rollback reconciliation and exact spend-warning execution remain task-507 scope. Focused Jest passed 48 tests, TypeScript compilation, i18n validation, focused lint/format, and Storybook build passed; browser checks covered all states in English and Japanese without horizontal overflow.
- Task-410 completed on 2026-08-28: frozen contract and Dispatcher fixtures now cover every base and extension read, exact serialization, pagination, terminal-disabled CIP-104 namespace omission, and deprecated `getCollateral` null/error/no-side-effect/deprecation behavior. Existing catalog, Diagnostics, grant/revocation, collateral, and localized copy coverage was consolidated; Diagnostics Storybook now includes ready, not-ready, and unavailable states. New Cucumber scenarios prove active-wallet route replacement and persisted read-grant reuse after repository restart. Focused Jest passed 72 tests, Cucumber passed 2 scenarios/9 steps, TypeScript compilation, Storybook build, i18n validation, focused lint/format, and English/Japanese browser checks passed. Production signing and CIP-104 remain disabled.
- Task-507 completed on 2026-08-28: explicit 5 ADA collateral preparation now uses the existing confirmed software-wallet Send flow and records only the exact submitted transaction before main adopts its confirmed output. `CollateralService` remains the sole persisted authority and reconciles exact UTxO, pending, and transaction-history evidence into ready/preparing/in-use/will-be-spent/charged/stale outcomes while ordinary coin selection remains unchanged. Exact dApp transaction reviews and ordinary hardware selections warn without blocking a spend. Shared Conway validation fails closed on foreign collateral returns, missing returned tokens, excessive collateral inputs, and insufficient declared collateral charge. Focused Jest passed 73 tests and TypeScript compilation passed.
  Review correction (2026-10-20): the 2026-08-28 results above are historical and did not cover the Apps-to-Send route boundary. Navigation revoked the Apps lease needed by completion, so preparation could remain stuck. A main-generated wallet/genesis-bound, document-lifetime operation now authorizes only tracking/cancellation after navigation. The six-case `collateral.integration.spec.ts` regression passed with the real route service, collateral service, parser/handler, and renderer store. An isolated Electron trusted-IPC smoke also passed Apps → Send → pending → confirmed exact-outpoint adoption, same-document survival, reload/crash invalidation, replacement-token rejection, and Send cancellation. This restores the route-integration acceptance criterion; no live transaction or physical-hardware result is claimed.
- Task-508 completed on 2026-08-28: three Cucumber user journeys now close software connect/read/sign/submit with separate approvals, negotiated CIP-95 raw/type-6 DRep signing, and confirmation-gated collateral preparation through the normal Send path. Broker conformance now accepts every durable nonterminal single-submit status and proves fixed public errors omit request and credential material. Existing frozen contracts, CIP-8, consent, collateral, component, Storybook, i18n, and task-208 backend write-ahead fault/property coverage were revalidated. Focused Jest passed 81 tests, Cucumber passed 3 scenarios/16 steps, the cardano-wallet durable submission store passed 4 examples plus 100 properties, TypeScript compilation, i18n validation, focused lint, and Storybook build passed; English transaction review and Japanese DRep/collateral views had no horizontal overflow.
- Task-708 completed on 2026-08-31: one atomic production cutover now advertises and negotiates CIP-103 only with executable `signTxs` and `submitTxs`. The authenticated broker binds one coherent task-304/701 context and task-703 review to all-or-nothing software/hardware witness verification or attempt-all durable submission, preserves direct normative mixed-array rejection, and rejects 51-item requests before wallet work. Normative preload fixtures, same-request children, conflicts, partial signing, every failure position, an actual process exit between submissions, retry reconciliation, software and mocked Ledger/Trezor Cucumber journeys, and localized/theme/focus/device-progress/recovery Storybook/Jest states close conformance without adding a store or journal. Focused Jest passed 80 tests, Cucumber passed 3 scenarios/11 steps, TypeScript compilation, i18n validation, focused lint/format, main/renderer/Storybook builds, and English/Japanese light/dark browser checks passed.
- Task-803 completed on 2026-08-31: the shared main/renderer observability boundary now omits sensitive structured fields by default and redacts arbitrary URLs, long hex payloads, and Cardano addresses from log and analytics text before emission. Crash callbacks retain only a validated error name/code, so corruption and recovery payloads cannot enter crash handling. Grant loading and atomic temporary writes enforce mode `0600`; no transaction store or non-authoritative cache was added. Automated spies cover logs, analytics, crash errors, corruption, file permissions, canonical-origin-only persistence, and retention removal. Focused Jest passed 27 tests; TypeScript compilation, focused lint/format, and main/renderer production builds passed.
- Task-801 completed on 2026-08-31: current authoritative CIP-30/CIP-95/CIP-103/CIP-104/CIP-142 and extension-register revisions still match the frozen task-002 baseline, with no upstream contract delta. A fixture-hash-bound Cucumber suite now runs source-compatible Cardano JS SDK CIP-95 and normative CIP-103 client adapters against the exact public namespaces, raw/type-6 DRep COSE vector, and direct aligned mixed submission rejection. CIP-104 remains terminal-disabled and omitted; CIP-142 remains Proposed and package-policy-gated, and both statuses are release-visible. No reproducible automated Lace, Yoroi, Eternl, Typhon, or Lucid extension adapter was available, so those live-wallet rows are explicitly unavailable rather than reported as passes. Focused Cucumber passed 4 scenarios/14 steps, focused Jest passed 86 tests, and TypeScript compilation passed.
- Task-802 completed under the operator-directed Ubuntu 24.04 scope on 2026-08-31: the exact installed mainnet `.deb` built from `2a31e2c424fafe4dfcc983d902cd78868c1aa7bf` passed the packaged adversarial harness across 80 privileged IPC channels, sender/subframe and lifecycle rejection, permission/device/popup/download/certificate/DevTools denial, transport restrictions, nonpersistent storage, zero privileged side effects, and zero unhandled rejections. The independent schema-v2 exact-renderer probe passed with AppArmor identity, `NoNewPrivs=1`, seccomp mode 2/filter, zero effective capabilities, separate PID/user namespaces, package/helper identity, and no sandbox bypass. Source-tree Electron fixtures exited `SIGILL` and were not retried unsandboxed. By explicit operator decision, Windows/macOS, remaining Linux rows, and the unexecuted expanded live transport, destination-binding, broker-authority, and authorization-race matrix are deferred to task-807 and remain release blockers rather than inferred passes.
- Task-805 completed on 2026-08-31: internal security and transaction-integrity review remediated four high findings and independent re-review found no unresolved critical/high issue. Trusted-renderer cross-document navigation now synchronously revokes the dApp route lease and guest; software witnesses are restricted to authenticated owned/required key hashes; unapprovable single sign/submit reviews fail before consent; and exact hardware signTx requires compiled matrix identity plus the main-owned product gate. One medium diagnostic limitation remains: a whole-batch backend rejection cannot identify its actual item and defaults the public error index to zero. The implementation review records code/test evidence, product/lifecycle boundaries, the local frozen Trezor runtime-tree mismatch that task-807 must reproduce against the exact release candidate, and the external audit, Electron/CVE, hardware promotion, baseline, and post-audit gates that still block rollout.
- Task-806 completed on 2026-08-31: independent `ExternalAudit806` reviewed Electron containment, hostile guest-to-privileged IPC, exact approval-byte binding, Cardano/CIP parsing and signing, hardware gates, persistence/recovery, collateral, privacy, and the exact pinned cardano-wallet context/submission/V6 migration boundary. It found no critical/high issue. One medium backend log-suppression finding was fixed, independently re-reviewed, and covered by 6 focused passing Hspec examples at cardano-wallet `bc9b5b9c62cbf526a4806857f7692c3c9d2d2f5e`; Daedalus now pins that commit. The accepted residuals are the existing medium CIP-103 batch failure-index diagnostic limitation and a low retained V6 migration-evidence gap. Exact release-candidate package hashes, dependency/CVE currency, and post-audit baseline change control remain task-807.
- Task-111 completed on 2026-09-02: native pacman `.pkg.tar.zst` outputs now cover all four clusters with fixed `/opt` identity, userns-only containment, ALPM live-process guards, and distinct release/Hydra/Buildkite exposure. Exact installed Arch 2026.09.01 and Omarchy 4.0.2 candidates passed package lifecycle, reboot, wallet preservation, exact-renderer sandbox proof, and the full task-802 hostile matrix; sanitized positive/failure/rollback evidence is recorded under `scripts/linux-chromium-sandbox-probe/evidence/task-111`. Matrix revision `task-111-matrix-2026-09-02` remains snapshot-specific; later rolling releases and other derivatives remain wallet-only until separately certified.
- Task-807 completed on 2026-09-02: the release candidate updates to Electron 41.10.6/Chromium 146.0.7680.216 and exact critical dependency resolutions, retains the audited cardano-wallet revision-1 Conway pin, and records zero critical production audit findings. Final Windows x64, DEB, RPM, Arch, and Omarchy artifacts passed their applicable installed lifecycle, rollback/recovery, reboot, exact-renderer, and hostile matrices; macOS x64/arm64 are explicitly operator-waived rather than inferred passes. Post-change internal and independent delta review found no critical/high issue. The immutable locks, pins, catalog, disabled launcher variants, artifact hashes, platform fingerprints, and evidence links are recorded in `research/10-task-807-release-candidate.md`.
- Windows production activation completed on 2026-09-02: the rebuilt x64 mainnet NSIS package installed at the protected default Program Files root, exposed only the Diagnostics dApp path, passed native renderer sandbox attestation and the unchanged packaged hostile matrix, rejected `--no-sandbox`, and restored its installed harness byte-for-byte. Preferred-catalog, CIP-142, hardware, custom-install, and macOS activation remain disabled. CIP-104 was enabled in packaged policy on 2026-09-03.
- CIP-104 reopened on 2026-09-03 after `newm-chain` supplied the missing deterministic 64-byte account-xpub vector. Daedalus now exposes negotiated `api.cip104.getAccountPub()` for software wallets and capability-certified hardware wallets. Both paths validate and return the same definite-length CBOR byte string under separate irreversible-disclosure consent; software requires a transient spending password, while hardware uses the already-paired account xpub without requesting one. The packaged CIP-104 revision defaults to enabled; the independent hardware connector row gate remains fail-closed.
- Task-900 completed on 2026-09-02: the [dApp browser recovery runbook](../../../.specify/ops/dapp-browser-cip30-recovery-runbook.md) now fixes role-based ownership, independent packaged launcher controls, baseline-preserving emergency disable/restore, catalog approval and removal, guest teardown, grant invalidation, sandbox/backend/device recovery, and ambiguous-submission reconciliation. It changes no source, package, catalog, resource policy, hardware row, or activation value from the task-807 baseline and recorded Windows-only Diagnostics activation.
- Task-901 completed on 2026-09-09 under the user's explicit operator-directed Liqwid mainnet/Ledger scope and accepted evidence boundary. Existing live flows and Ledger certification, 88 focused Jest tests, 12 Cucumber scenarios/50 steps, TypeScript, scoped formatting, and exact enabled/kill-switch build-87031 package identities cover the bounded internal pilot, software/CIP-95/CIP-103 conformance, disabled pilot CIP-104/CIP-142 policy, kill-switch execution, and pending-submission reconciliation. Material changes received security and independent delta review with no critical/high finding in the inspected boundaries. Installed restart/restore, final-package physical retesting, hostile installed-package matrices, and release approval remain task-903-a gates.
- Task-902 completed on 2026-09-09 under the user's explicit bounded-evidence decision. The sole preferred entry, Liqwid mainnet, retains its exact revision-2 entry and three resource origins and passed the task-901 Ledger Flex deposit/withdrawal flows using base CIP-30 with no negotiated extensions. Existing certified Ledger and fail-closed hardware coverage communicates unsupported behavior; Trezor and unreproducible ecosystem clients remain explicitly unavailable. Existing automated collateral preparation, confirmation-gated adoption, spend-warning, and reconciliation evidence was accepted instead of another live partner collateral run. No catalog, origin, resource, protocol, package, hardware-row, source, or global-security-boundary delta was introduced. Focused Jest passed 54 tests and focused Cucumber passed 7 scenarios/30 steps. Task-903-a/task-906 retain final-package and broader physical gates.

## Problem Statement

The connector now has authenticated read, software signing, product-disabled exact hardware transaction and data signing, single and ordered CIP-103 batch submission, preferred-catalog, Diagnostics launch, collateral execution/recovery paths, completed internal/external security review, and a recorded task-807 release candidate, but Daedalus still lacks hardware product activation and a release-approved preferred entry.

The current Electron main renderer cannot host hostile content safely:

- `source/main/windows/main.ts` enables Node integration and disables context isolation.
- `source/main/preload.ts` exposes raw IPC, Node HTTP(S), paths, configuration, and logging capabilities.
- All 79 production privileged IPC channels are recorded in a machine-checkable manifest and use wrappers that retain Electron events, correlate responses, and authenticate the active trusted main WebContents/frame/document. The former raw close/resize listeners have been removed.
- Popup and external-URL handling is not sufficient for a hostile renderer.
- Linux system-package launchers and development paths are free of sandbox-disabling defaults. The portable self-extracting `.bin` producer and Linux in-app executor are retired; new Linux releases ship only fixed-path `.deb`, `.rpm`, and native `.pkg.tar.zst` packages, while legacy home installs remain wallet-only until users migrate without moving or deleting wallet state.

The existing wallet and transaction APIs are also incomplete for CIP-30:

- `/statistics/utxos` is histogram data, not serialized UTxOs.
- `/wallets/{walletId}/utxo` returns values without outpoints, address, datum, or reference scripts.
- cardano-wallet's reduced internal `TxOut` loses datum and reference-script information.
- The software sign endpoint returns a complete signed transaction rather than only newly generated witnesses.
- The current software signer cannot resolve an unsubmitted output produced by an earlier transaction in the same CIP-103 request.
- The existing metadata-signing endpoint is Catalyst-specific and is not CIP-8/CIP-30 `signData`.
- Current Ledger and Trezor adapters reconstruct a limited transaction from Daedalus coin-selection data instead of signing the exact dApp-supplied body.
- Hardware proxy submission does not persist the transaction in cardano-wallet's pending pool.
- Daedalus has no preferred collateral concept, and ordinary sends may consume any pure-ADA collateral candidate.

This work matters because a connector that is merely functional but not byte-exact, origin-bound, sender-authenticated, or ledger-complete could disclose wallet data, sign a transaction other than the one reviewed, lose collateral, or expose existing privileged IPC to a remote page.

## Goals

- Provide a curated, wallet-scoped dApp browser at `/apps/:id`.
- Provide arbitrary HTTPS dApp launch through Daedalus Diagnostics with the same connector API on every configured Cardano network.
- Keep remote content in a separately managed, sandboxed, nonpersistent Electron window.
- Implement current CIP-30 for key-controlled Shelley wallets.
- Implement active CIP-30 extensions CIP-95 and CIP-103.
- Resolve proposed-extension gates explicitly: CIP-104 and CIP-142 remain policy-gated.
- Implement exact CIP-8 message signing for base CIP-30 and CIP-95 DRep signing.
- Support software, Ledger, and Trezor wallets through capability-checked paths.
- Return exact CIP-30 UTxO, value, address, witness-set, and COSE encodings.
- Preserve exact transaction-body bytes throughout parsing, review, software signing, hardware signing, and witness verification.
- Support ordered CIP-103 dependencies with conflict flagging, all-or-nothing witness disclosure, and attempt-all submission.
- Add a user-visible soft collateral preference with preparation and review warnings, without treating the preferred UTxO as locked or changing normal coin selection.
- Require internal security review, external audit, packaged sandbox verification, and physical hardware certification before general rollout.
- Support Arch Linux and representative Arch-based distributions such as Omarchy through a native, sandbox-certified system package.

## Non-Goals

- No Byron-wallet connector support.
- No browser extension, native-messaging connector, WebRTC connector, deep-link connector, or other external-browser transport.
- No remote dApp catalog in the initial release.
- No economic, smart-contract, token, or security endorsement of catalog entries.
- No native-script multisig wallet provider and no CIP-106 support.
- No Plutus/script-controlled wallet provider, secret export, or CIP-141 support.
- No implementation of unmerged CIP-144/CIP-147 successor connector proposals.
- No CIP-95 constitutional-committee or stake-pool key signing; CIP-95 key-wallet scope is payment, stake, and DRep keys.
- No CIP-8 payload hashing fallback under base `signData` or CIP-95 `signData`.
- No automatic signing or submission of a collateral-preparation transaction.
- No guarantee of equal transaction-feature support across software, Ledger, and Trezor wallets.
- No migration of the existing trusted main renderer to a fully sandboxed/context-isolated architecture as part of the minimum connector release, although its navigation and IPC boundaries must be hardened.
- No persistence or later-call resolution of signed-but-unsubmitted transaction outputs. CIP-103 dependencies are resolved within the current request or from cardano-wallet's normal pending-submission state.
- No Linux portable self-extracting `.bin`, AppImage, Flatpak, Snap, or other non-native portable package. Supported Linux release channels are `.deb`, `.rpm`, and the task-111 native pacman-compatible `.pkg.tar.zst`.

## Inputs And Source Material

### Repository Documentation

- `.specify/readme.md`
- `.specify/system/architecture.md`
- `.specify/workflows/frontend.md`
- `.specify/workflows/ipc.md`
- `.specify/workflows/test.md`
- `specs/legacy/readme.md`
- `specs/legacy/governance/drep-discovery/governance-drep-discovery-plan.md`

### Current Daedalus Code

- `source/main/index.ts`
- `source/main/windows/main.ts`
- `source/main/preload.ts`
- `source/main/webpack.config.js`
- `source/common/ipc/api.ts`
- `source/common/ipc/lib/IpcChannel.ts`
- `source/main/ipc/lib/MainIpcChannel.ts`
- `source/main/ipc/lib/MainIpcConversation.ts`
- `source/main/ipc/open-external-url.ts`
- `source/main/ipc/open-local-directory.ts`
- `source/main/ipc/getHardwareWalletChannel.ts`
- `source/common/types/hardware-wallets.types.ts`
- `source/renderer/app/api/api.ts`
- `source/renderer/app/api/utils/request.ts`
- `source/renderer/app/stores/WalletsStore.ts`
- `source/renderer/app/stores/TransactionsStore.ts`
- `source/renderer/app/stores/HardwareWalletsStore.ts`
- `source/renderer/app/stores/NetworkStatusStore.ts`
- `source/renderer/app/stores/UiDialogsStore.ts`
- `source/renderer/app/stores/AddressesStore.ts`
- `source/renderer/app/utils/dataSerialization.ts`
- `source/renderer/app/utils/shelleyLedger.ts`
- `source/renderer/app/utils/shelleyTrezor.ts`
- `source/renderer/app/routes-config.ts`
- `source/renderer/app/Routes.tsx`
- `source/renderer/app/App.tsx`
- `source/renderer/app/components/wallet/navigation/WalletNavigation.tsx`
- `source/renderer/app/components/dapp/DappTransactionRequest.tsx`
- `source/renderer/app/containers/status/DaedalusDiagnosticsDialog.tsx`
- `source/renderer/app/components/status/DaedalusDiagnostics.tsx`
- `source/common/config/electron-store.config.ts`
- `source/common/types/electron-store.types.ts`
- `nix/internal/x86_64-linux.nix`
- Linux `.deb` / `.rpm` packaging outputs and privileged lifecycle scripts
- `flake.nix`
- `flake.lock`
- `package.json`

### Pinned Backend And Dependencies

- cardano-wallet task-806 audited remediation revision `bc9b5b9c62cbf526a4806857f7692c3c9d2d2f5e`, based on task-209 aggregate `0cbd4618f5b3ac76bcee52c57a7cd6067a87408e`
- cardano-wallet implementation work lands in the sibling `../cardano-wallet` checkout (`/home/westbam/Development/cardano-wallet` in the current workspace); Daedalus consumes only a reviewed commit through its Nix pin.
- Electron `41.10.6`
- `@cardano-foundation/ledgerjs-hw-app-cardano@8.0.0`
- `@trezor/connect@9.7.2`
- `@cardano-sdk/core@0.41.4`
- `cbor@5.0.2`
- `borc@2.1.2`

### Standards

- CIP-8: https://cips.cardano.org/cip/CIP-0008
- CIP-19: https://cips.cardano.org/cip/CIP-0019
- CIP-30: https://cips.cardano.org/cip/CIP-0030
- CIP-40: https://cips.cardano.org/cip/CIP-0040
- CIP-95: https://cips.cardano.org/cip/CIP-0095
- CIP-103: https://cips.cardano.org/cip/CIP-0103
- CIP-104: https://cips.cardano.org/cip/CIP-0104
- CIP-105: https://cips.cardano.org/cip/CIP-0105
- CIP-106: https://cips.cardano.org/cip/CIP-0106
- CIP-141: https://cips.cardano.org/cip/CIP-0141
- CIP-142: https://cips.cardano.org/cip/CIP-0142
- CIP-1694: https://cips.cardano.org/cip/CIP-1694
- CIP-30 extensions register: https://github.com/cardano-foundation/CIPs/blob/master/CIP-0030/extensions-register.md

### Standards Fixtures

CIP documents are living standards; the plan does not pin document revisions. Instead, task 002 freezes golden fixtures and contract excerpts for every implemented wire contract, and conformance tasks validate against current ecosystem behavior (Lace, Yoroi, Cardano JS SDK, and Eternl/Typhon/Lucid-compatible clients where available). Any upstream behavioral delta discovered during conformance work is documented and resolved, or the affected capability remains disabled.

Task-002 freezes the phase-0 inputs consumed by later production validation:

| Artifact | Role |
|---|---|
| `source/common/cip30/contracts/contract-manifest.json` | Provider properties, JavaScript invocation rules, all public method paths, negotiation, errors, limits, consent expiry, and the internal result envelope |
| `source/common/cip30/contracts/schemas/` | JSON Schema draft-07 definitions for JSON-representable public values, errors, and clone-safe results |
| `source/common/cip30/contracts/fixtures/` | Provenance-backed CBOR, COSE, address, error, negotiation, limit, and gated-extension vectors |
| `source/common/cip30/contracts/contractFixtures.spec.ts` | Schema, coverage, exact-byte, signature, Bech32, limit, and structured-clone evidence |
| `research/02-cip30-wire-contract-evidence.md` | Source revisions, conflict resolutions, ecosystem comparison, reproduction commands, and residual gates |

These remain frozen contract inputs rather than dispatch code. Task-300 provides their shared strict runtime request and method-result validators, sender-side validated envelope constructors, minimal trusted approval decisions, and defensive preload reconstruction. Task-404's original CIP-104 terminal outcome was superseded on 2026-09-03 by the deterministic `newm-chain` account-xpub vector and exact CBOR byte-string contract.

Task-006 freezes a separate static hardware capability contract at
`source/common/hardware/fixtures/capability-matrix/` with supporting evidence in
`research/07-hardware-wallet-capability-contract.md`. It recommends exact Ledger
JS 8.0.0 to task-600 but does not change the production pin. Static
representability never certifies a model/app/firmware row or enables a method;
tasks 600-608 remain product-disabled; task-608 provides the public hardware
data-signing/capability-evidence bridge, while task-607 records the reviewed
production-Ledger-8 Nano X/app-7 physical scope. Tail task-906 owns the deferred
Ledger model/app-major-8 and Trezor matrix without blocking current development.

### Collateral Comparisons

- Lace collateral flow: https://github.com/input-output-hk/lace/tree/main/packages/module/cardano-collateral-flow
- Lace collateral selection: https://github.com/input-output-hk/lace/blob/main/packages/contract/cardano-context/src/util.ts
- Nami collateral builder: https://github.com/input-output-hk/nami/blob/main/src/ui/app/components/transactionBuilder.jsx
- Nami wallet API: https://github.com/input-output-hk/nami/blob/main/src/api/extension/index.js
- Eternl collateral settings: https://github.com/Tastenkunst/eternl-wikibook/blob/main/content/using-eternl/settings/account-settings.md
- Eternl release notes: https://github.com/Tastenkunst/eternl-wikibook/blob/main/content/eternl-updates-release-notes.md

## Current Baseline

### Electron

- The trusted main renderer is Node-enabled and not context-isolated.
- The existing preload is privileged and cannot be reused by remote content.
- `webviewTag` is already disabled.
- A dedicated self-contained dApp preload synchronously exposes only `window.cardano.daedalus`, removes WebRTC/data-channel, WebTransport, and direct-socket APIs from the hostile page world, validates frozen gateway envelopes, and reconstructs typed public rejections without privileged globals. The main broker authenticates the exact guest top frame/origin/document/route and uses main-owned grants, live sessions, registry capability checks, correlated trusted consent, and one authenticated trusted-renderer wallet executor. Base reads, software signing/data signing/submission, CIP-95, CIP-103 ordered signing/submission, and gated CIP-142 are implemented; hardware transaction and data signing remain behind certified-row and packaged-activation gates.
- Each guest session installs a loopback-only fixed CONNECT proxy before its `BrowserWindow` exists. The proxy resolves each HTTPS/WSS tunnel independently, rejects every non-public IPv4/IPv6 result including IPv4-mapped forms, and dials only the validated numeric address with no direct fallback. URL origin allowlisting remains a separate required check, proxy setup failure rejects launch, and teardown closes tunnels before clearing the nonpersistent session. Electron 41 provides no pre-connect peer-address hook, so Chromium Private Network Access is defense in depth rather than the connection-binding proof. Preferred-catalog launch remains disabled; Diagnostics launch is enabled only in the Windows production package after its native sandbox gate passes.
- A checked 87-channel manifest accounts for all production privileged IPC, including dApp connection management, catalog status/state channels, the main-to-trusted-renderer wallet executor, and exact hardware transaction/message signing. Every privileged channel uses exact trusted main WebContents/frame/document authentication and correlated caller-targeted responses; the sole raw guest gateway is separately audited and exact-guest authenticated. Hardware activation and the empty preferred catalog remain separately gated.
- A production-bundled hostile-renderer harness now drives the real Electron policies against every incoming privileged IPC channel, wrong senders and subframes, lifecycle revocation, popup/download/permission/device/certificate attempts, destination binding, transport removal, DevTools denial, packaged launcher-policy variants, and fresh-session storage cleanup. It validates the actual guest renderer PID against Linux `/proc` invariants or Windows native OS-sandbox metrics. Final Nix `.deb`, `.rpm`, `.pkg.tar.zst`, and Windows NSIS artifacts include the harness.
- The global popup handler now denies requests without shell side effects; trusted UI external-link requests accept only parsed credential-free HTTPS URLs with awaited privacy-safe failures.
- Main rejects sandbox-disabling argv/environment state and requires supported production-package identity plus a hidden, nonpersistent, exact-PID renderer canary before dApp launch becomes available. Linux launch paths no longer pass `--disable-setuid-sandbox` or `--no-sandbox`; Windows additionally requires the exact protected x64 NSIS layout and native OS-sandbox evidence.
- Linux releases now publish only native `.deb`, `.rpm`, and `.pkg.tar.zst` packages. Package-manager upgrades replace files under `/opt/daedalus/<cluster>` without owning `${XDG_DATA_HOME:-$HOME/.local/share}/Daedalus`; legacy `.bin` users receive an ordinary migration announcement rather than executable automatic-update bytes.

### Renderer

- `WalletsStore.active` remains route-derived, but exact invalid dApp routes now clear authority instead of silently falling back to the first wallet. A shared selector exposes only the exact active Shelley wallet when it is present, restored, and responding.
- The exact wallet-scoped dApp route now mounts a localized preferred-catalog page backed by `DappStore`; it uses only bundled local branding, exposes synced eligible-wallet and browser-open state, and hides/refuses preferred launch under its independent packaged switch. Production revision 1 has no external entry pending task-806 evidence. Diagnostics now stages a validated arbitrary URL only in main memory, navigates with the selected eligible wallet ID alone, and launches under the independent Diagnostics switch only after the matching main-owned route lease commits.
- A correlated app-global consent queue and strict trusted `Cip30WalletService` executor are active. The executor gates on the exact route-selected wallet and connected/synced node, validates the pinned backend capability/context contracts, returns only source addresses or raw authenticated context, and logs no address results.
- A localized full-size transaction approval surface renders every task-303 effect in order, exact body and outer-envelope identities, commitment/witness status, and maximum collateral risk. Unknown, incomplete, or unresolved semantics are visibly non-approvable; tasks 503/505 remain responsible for constructing and executing sign/submit consent requests.
- The wallet dApp page includes a localized preferred-collateral panel backed by a projection-only `CollateralStore`. Main atomically owns the versioned preference record, derives current candidate and pending-use readiness from authenticated wallet context, reconciles accepted-invalid and rollback outcomes from exact transaction history, and clears metadata without a transaction. Explicit 5 ADA preparation uses the normal confirmed software Send route; exact dApp reviews and ordinary hardware selections warn before spending the soft preference without blocking submission.

### cardano-wallet

- Decode, full-transaction sign, wallet-scoped submit, and proxy submit endpoints exist.
- The public UTxO APIs cannot produce `transaction_unspent_output` CBOR.
- `getUTxOByTxIn` can retrieve full ledger outputs for recent eras and is the required full-output foundation.
- Existing wallet `TxOut` persistence is insufficient because it stores only address and token bundle.
- The pinned backend exposes active witness-only software signing bound to authenticated full-ledger context and ordered exact request bytes.
- The pinned backend exposes exact CIP-8 payment/stake data signing with canonical untagged COSE, authenticated V1/V2 child derivation, public-key hash and signature verification, and frozen DataSign errors; it does not reuse Catalyst metadata signing.
- The pinned backend exposes CIP-95 raw stake/DRep public-key state and exact DRep CIP-8 signing: public children derive from the account xpub at fixed role 2/3 paths, confirmed and pending registration effects classify fail closed, raw DRep IDs and matching type-6 addresses normalize to one verified raw-hash COSE identity, and no private material crosses the API.
- The pinned backend exposes wallet-scoped write-ahead submission backed by one V6 durable submission/claim store. Exact authorized bytes and normal/collateral claims commit before node access; a one-shot non-retrying node client persists submitted, rejected, or outcome-unknown results; exact replay, expiry, rollback, same-tip chain/mempool reconciliation, and log redaction follow the frozen task-003 state machine.
- Existing V2 signing has gaps for collateral and explicit required signers.

### Hardware

- Existing Daedalus normal-payment and collateral-preparation hardware UI flows now retain exact constructed bytes and authenticated context through trusted review, exact Ledger/Trezor signing, witness merge, durable submission, and history reconciliation. Delegation and voting retain their separate legacy flows.
- Production pins Ledger JS 8.0.0. A main-owned `HardwareWalletService` owns Ledger/Trezor transport, detection, cancellation, disposal, and exact transaction routing while every UI call remains behind authenticated trusted IPC.
- Ledger JS 8.0.0 supports app-major-8 routing, unrestricted transaction mode, and multiple voters/votes. The exact adapter maps its frozen static inventory and rejects proposal procedures and non-reconstructible bodies before device interaction; static/mocked proof is not physical certification.
- Trezor Connect 9.7.2 supports fewer Conway/governance fields and cannot represent DRep registration/update/deregistration, governance voting procedures, proposals, treasury, or donation.
- Both installed libraries expose message signing. Exact Ledger/Trezor transaction and CIP-8 adapters plus the public base/CIP-95 hardware data-signing bridge exist. Task-607 physically certifies only the production-Ledger-8 Nano X/app-7 row; all other model/app/firmware rows remain fail-closed and are deferred to task-906. Every hardware connector row remains product-disabled until a later reviewed packaged release configuration activates an exactly certified row.

## Locked Planning Decisions

- The dApp catalog route is `/apps/:id`.
- The route-selected active wallet is the connector wallet.
- Invalid dApp wallet routes do not fall back to another wallet.
- Remote content opens in a separately managed sandboxed `BrowserWindow`.
- The guest uses a fresh random nonpersistent session and a dedicated preload.
- A dApp or origin switch destroys and recreates the guest.
- Trusted catalog, connection UI, approvals, settings, and transaction review remain in the main Daedalus renderer.
- The guest is hidden and disabled during trusted approval.
- Preferred dApps are compatibility-tested, not endorsed.
- Arbitrary production URLs are available through diagnostics over HTTPS.
- Development may permit HTTP loopback only through an explicit development policy.
- Guest networking is limited to policy-controlled HTTPS/WSS. WebRTC, STUN/TURN, WebTransport, QUIC, and other non-proxied transports are disabled unless a later compatibility review identifies a concrete required dApp and proves equivalent destination enforcement before enabling that transport.
- No external-browser connector or inbound connector is implemented.
- Linux product packages are system **`.deb`** and **`.rpm`** only, installing under `/opt/daedalus/<cluster>` with independently proven SUID or userns Chromium containment, AppArmor on approved Ubuntu rows, and SELinux on Fedora 43. Portable self-extracting `.bin`, AppImage, Flatpak, Snap, and other Linux channels are rejected (research [06-linux-system-package-decision.md](research/06-linux-system-package-decision.md)).
- Shelley software, Ledger, and Trezor wallets are in scope; Byron is excluded.
- Persistent grants cover connection/read scopes only.
- Every `signTx`, `signTxs`, `signData`, CIP-95 `signData`, `submitTx`, and `submitTxs` call requires trusted consent.
- Every submission call receives its own confirmation; signing does not grant an automatic submission waiver.
- CIP-103 partial submission failure rejects with the normative index-aligned mixed hash/error array.
- Once a submission call is confirmed, Daedalus attempts every authorized transaction even if the guest closes or its route lease is later revoked; stale guests receive no result. If the app exits mid-call, un-attempted items are not submitted; cardano-wallet pending-submission state is the reconciliation record and dApps may retry idempotently.
- No nonstandard resolved-results helper is exposed.
- Daedalus enforces documented product limits: 64 KiB maximum request CBOR for `signTx`/`submitTx` bodies and `signData` payloads, 50 items per CIP-103 batch, and a 100-entry maximum page size, each rejecting with `APIError.InvalidRequest` before side effects; pending consent auto-rejects after five minutes of user inactivity with the canonical declined/refused error.
- Platform, ledger, backend, and hardware intrinsic capability limits still produce typed failures.
- Key-wallet extensions in scope are CIP-95, CIP-103, CIP-104, and CIP-142.
- CIP-106 and CIP-141 are explicitly excluded and never advertised.
- CIP-104 and CIP-142 are labeled Proposed. CIP-104 is packaged-enabled; CIP-142 remains policy-gated.
- CIP-8 is a base/CIP-95 message-signing format, not a negotiated extension.
- The dApp catalog is bundled and release-versioned initially.
- Collateral is a persisted soft preference, not a permanent lock.
- Normal coin selection is unchanged: ordinary sends may consume the preferred collateral UTxO like any other; transaction review warns when this happens, and Daedalus reconciles the preference afterwards.
- Preferred collateral remains included in CIP-30 `getUtxos` and `getBalance`.
- Default preferred collateral target is 5 ADA as an ecosystem convention, not a protocol maximum.
- Daedalus main owns the persisted collateral-preference record; cardano-wallet remains authoritative for UTxO and pending-submission state, from which collateral readiness is derived at read time.
- Chain advancement, rollback, or an input becoming spent after review does not trigger another review. Daedalus signs the exact approved bytes and ordinary node submission may fail.
- Signing state and staged witnesses are memory-only. cardano-wallet alone owns durable write-ahead submission authorization, exact bytes, and pending reconciliation. Daedalus may persist bounded, non-authoritative UI receipt/history metadata as specified in [Submission Recovery](#submission-recovery); it cannot authorize, retry, replay, or prove confirmation.
- Feature and extension switches are packaged configuration values changed through the normal reviewed release process; this plan adds no remote runtime-policy service. The generated immutable `cip30Enabled` flag is true only for `preprod`, `preview`, and `mainnet-flight`; Flight remains enabled after its chain name normalizes to mainnet. Launcher availability is a separate gate: disabling the launcher in a pilot package does not switch exact native transactions to upstream execution.
- Ordinary `mainnet` and `selfnode` are nonpilot and retain upstream native Send/staking/governance confirmation, wallet/address/history/pairing contracts, and Ledger/Trezor native paths. They neither activate the connector/exact transaction services nor read or mutate pilot receipt/preference state. The approved upstream wallet pin remains `v2026-10-07` (`f293d922f1930714aca7ede3cbb5ebf3fb710af6`); the pilot fork pin is unchanged. `selfnode` is recognized as nonpilot runtime configuration, not a new installer flavor.
- Authoritative native and dApp transaction work takes the shared wallet lease before selection/context and before global consent, retaining it through consent, retries, signing/submission, and the execution outcome. Preliminary fee previews do not hold it. Receipt dismissal does not extend the lease; separate public dApp sign and submit calls never share one.
- Collateral-preparation transactions are explicit and user-approved.
- Internal security review and external audit are release gates.
- User-directed sequencing decision (2026-08-25): implementation may continue across Daedalus, `cardano-wallet`, and other upstream repositories using exact local commits and internal review/test evidence. Upstream pull requests and upstream maintainer approval are deferred until the complete feature is ready for final upstream submission. This decision supersedes earlier task sequencing that required an upstream PR or upstream approval before intermediate capability activation or pin updates; it does not waive migration/rollback, integration, security-review, external-audit, or release evidence gates.

## Scope

### Wallet Scope

| Wallet kind | Base CIP-30 | CIP-95 | CIP-103 | CIP-104 | CIP-142 |
|---|---|---|---|---|---|
| Shelley software | Yes | Yes | Yes | Yes | Gated |
| Ledger Shelley | Yes, capability checked | Yes, capability checked | Yes, sequential device confirmations | Yes, capability checked | Gated |
| Trezor Shelley | Yes, capability checked | Yes, with transaction limitations | Yes, sequential device confirmations | Yes, capability checked | Gated |
| Byron | No | No | No | No | No |
| Native-script multisig provider | No | No | No | No | No |
| Plutus/script wallet provider | No | No | No | No | No |

### Extension Scope

| CIP | Status | Register | Decision |
|---|---|---|---|
| CIP-8 | Active | Not an extension | Required by base and CIP-95 `signData` |
| CIP-95 | Active | Registered | Implement and advertise when fully available |
| CIP-103 | Active | Registered | Implement and advertise when fully available |
| CIP-104 | Proposed | Registered | Implement and package-enable for software wallets and capability-certified hardware wallets |
| CIP-106 | Proposed | Registered | Excluded; requires a native-script multisig wallet provider |
| CIP-141 | Proposed | Not registered | Excluded; requires a Plutus/script-wallet provider and has unresolved wire/security defects |
| CIP-142 | Proposed | Not registered | Implement behind proposed-CIP policy gate |

### Network Scope

- Connector activation is limited to the three pilot package flavors above; configuring a Cardano network alone does not enable it.
- `getNetworkId()` returns the CIP-30 network ID.
- Negotiated CIP-142 returns the configured network magic.
- Grants also bind the genesis identity so custom networks sharing a magic cannot reuse authority.
- Network changes invalidate the live session and return `APIError.AccountChange` to outstanding account-bound calls.

## User Journeys

### Curated dApp

1. User opens the active wallet's dApp tab.
2. Daedalus displays the bundled catalog and compatibility disclaimer.
3. User selects a catalog entry.
4. Main process resolves the entry by opaque catalog ID and creates the isolated guest.
5. DApp calls `enable` and requests extensions.
6. Daedalus presents wallet, origin, network, read scope, governance-key scope, and account-xpub scope as applicable.
7. Approval persists only the approved read/key-disclosure grant and creates an in-memory live capability.
8. Guest receives an API containing only the negotiated extension namespaces.

### Diagnostics dApp

1. User opens Daedalus Diagnostics.
2. User confirms or selects an eligible Shelley wallet; the current eligible active wallet is the default.
3. User enters an HTTPS URL.
4. Main validates and normalizes it, stores it only as an in-memory one-use pending launch, and never places the full URL in a route or grant.
5. Trusted navigation moves to `/apps/{walletId}`.
6. Main waits for that exact route/wallet lease to commit, consumes the pending launch, and creates the guest.
7. The exact origin becomes the capability identity.
8. The launch is labeled untrusted and receives no preferred-dApp branding.
9. The same enable, grant, signing, submission, route-lease, and network rules apply; Diagnostics never bypasses wallet-scoped authority.

### Transaction Signing

1. Guest sends exact transaction CBOR.
2. Broker authenticates sender/frame/origin/generation/route lease and stores the immutable request.
3. Shared parser extracts exact body bytes and complete semantic effects.
4. Backend resolves every input and wallet ownership at a named chain point.
5. Trusted UI displays effects, dependencies, scripts, governance, collateral, and maximum risk.
6. User approves or rejects.
7. Original broker-owned bytes are sent to the selected software or hardware signer.
8. Returned body hash and signatures are independently verified.
9. Guest receives only newly generated witness-set CBOR.

### Batch Signing

1. Guest submits one ordered CIP-103 signing request.
2. Daedalus validates every transaction before side effects.
3. Backend supplies one coherent context for node state, cardano-wallet pending submissions, and earlier outputs in this request.
4. Daedalus builds dependency and conflict graphs without reordering.
5. Trusted UI presents one ordered review with per-item conflict flags.
6. Software or hardware signing proceeds in order.
7. Witnesses remain staged in memory until every item succeeds.
8. Any failure discards all staged results and rejects once with the first failing index in `info`.

### Collateral Preparation

1. Daedalus automatically adopts a suitable existing pure-ADA key-controlled UTxO as the preference when possible.
2. If no candidate exists, the dApp page shows `Prepare collateral`.
3. User reviews a normal self-transfer that creates a 5 ADA output plus fee.
4. Software user enters the spending password or hardware user confirms on device.
5. Preference is recorded only after backend observation of the created output.
6. Normal sends may spend it; the review states when preferred collateral will be spent.
7. Daedalus then adopts another candidate or returns to `not-ready`.

## Requirements

### Functional Requirements

- [x] Add `/apps/:id` and a global navigation item hidden when no eligible Shelley wallet exists.
- [x] Add the bundled, release-versioned curated dApp catalog contract and page; production revision 1 remains empty until task-806 approves exact external entries.
- [x] Add arbitrary HTTPS launch through a one-use Diagnostics-to-wallet-dApp-route handoff.
- [x] Create an isolated nonpersistent guest window and dedicated preload.
- [x] Inject `window.cardano.daedalus` before remote page scripts execute.
- [x] Implement provider metadata, `isEnabled`, `enable`, and extension negotiation.
- [x] Persist exact-origin read grants in a main-owned repository.
- [x] Add connection/key-disclosure revocation and wallet deletion cleanup.
- [x] Implement base CIP-30 read methods and exact serialization.
- [x] Implement deprecated `getCollateral` for compatibility while labeling it deprecated internally and in developer documentation.
- [x] Implement exact CIP-30/CIP-8 `signData`.
- [x] Implement witness-only `signTx` for software wallets; hardware remains capability-gated.
- [x] Implement separately reviewed `submitTx` through wallet-scoped submission.
- [x] Implement CIP-95 key getters, DRep `signData`, Conway-aware `signTx`, and error extensions.
- [x] Implement CIP-103 ordered batch signing and submission.
- [x] Implement policy-gated software-wallet CIP-104 using the deterministic `newm-chain` account-xpub vector and exact CBOR byte-string encoding.
- [x] Implement policy-gated CIP-142 network magic.
- [x] Add complete transaction review for all supported current-era fields.
- [x] Reconcile dApp submissions after restart through cardano-wallet pending-submission state.
- [x] Add ordered batch review with per-item conflict flags.
- [ ] Add soft collateral preference, preparation, readiness, and replacement flows.
- [ ] Add Ledger and Trezor arbitrary-CBOR transaction and message signing.
- [ ] Add connection, approval, batch, collateral, offline, error, and settings UX in en-US and ja-JP.
- [x] Add settings to inspect and forget dApp connections and elevated key grants.
- [x] Add a feature kill switch and fail-closed sandbox availability gate.

### Non-Functional Requirements

- Guest compromise must not grant access to existing privileged IPC, Node APIs, TLS material, filesystem APIs, hardware channels, or electron-store.
- Every guest request and result must be sender/frame/origin/generation/route-lease authenticated.
- Every signing review must bind to exact transaction-body bytes and complete semantic effects.
- Unknown transaction fields or unsupported encodings must fail closed.
- Existing witness data must never be reported as newly generated wallet witnesses.
- Signatures must be independently verified before release.
- Network, wallet, origin, extension, or document changes must revoke live authority.
- No raw transaction, message, address, signature, xpub, key association, or passphrase may enter logs or analytics.
- The guest must leave no cookies, local storage, service workers, cache, or authentication state after teardown.
- Production guest DevTools must remain disabled.
- Linux packaged builds must prove active Chromium OS sandboxing.
- Every visible state must be theme-compatible and localized.
- Connector APIs must return canonical typed CIP errors rather than generic JavaScript errors.
- Wallet mutations may be queued for correctness; concurrent connector calls queue rather than reject.
- Documented product limits (request CBOR size, CIP-103 batch size, page size, consent inactivity timeout) fail fast with typed errors; within-limit availability robustness is ordinary QA, not a security gate.

## Public API Contract

### Provider

```ts
type Extension = { cip: number };

interface DaedalusProvider {
  apiVersion: '1';
  name: string;
  icon: string;
  supportedExtensions: Extension[];
  isEnabled(): Promise<boolean>;
  enable(options?: { extensions?: Extension[] }): Promise<DaedalusApi>;
}

window.cardano.daedalus: DaedalusProvider;
```

- Name and icon are local trusted assets.
- Unsupported requested extensions are omitted rather than making `enable` fail.
- `api.getExtensions()` is authoritative for the enabled set.
- Extension namespaces are absent unless negotiated.

### Base CIP-30

```ts
interface DaedalusApi {
  getExtensions(): Promise<Extension[]>;
  getNetworkId(): Promise<number>;
  getUtxos(
    amount?: cbor<value>,
    paginate?: { page: number; limit: number }
  ): Promise<cbor<transaction_unspent_output>[] | null>;
  getCollateral(params: {
    amount: cbor<Coin>;
  }): Promise<cbor<transaction_unspent_output>[] | null>;
  getBalance(): Promise<cbor<value>>;
  getUsedAddresses(paginate?: {
    page: number;
    limit: number;
  }): Promise<Address[]>;
  getUnusedAddresses(): Promise<Address[]>;
  getChangeAddress(): Promise<Address>;
  getRewardAddresses(): Promise<Address[]>;
  signTx(
    tx: cbor<transaction>,
    partialSign?: boolean
  ): Promise<cbor<transaction_witness_set>>;
  signData(addr: Address, payload: Bytes): Promise<DataSignature>;
  submitTx(tx: cbor<transaction>): Promise<hash32>;
}
```

Base semantics:

- `Address` inputs accept Bech32 or hex-encoded raw bytes; all `Address` results are hex-encoded raw address bytes.
- `transaction_unspent_output` is exact CBOR `[transaction_input, transaction_output]`.
- `getUtxos()` returns all controlled UTxOs, including the soft preferred collateral UTxO.
- `getBalance()` equals the sum of those UTxOs and excludes rewards.
- `getUtxos` `amount` is a minimum selection target; return `null` when no set covers it.
- Pagination is zero-indexed and ordered deterministically by outpoint.
- Page size is capped at 100 entries; larger `limit` values reject with `APIError.InvalidRequest`.
- Out-of-range pagination rejects with `PaginateError {maxSize}`, where `maxSize` describes the current result set and is not a Daedalus-defined policy limit.
- Request CBOR for `signTx`/`submitTx` bodies and `signData` payloads is limited to 64 KiB; larger requests reject with `APIError.InvalidRequest` before any side effect.
- Wallet mutation between calls may produce duplicates or omissions as permitted by CIP-30.
- `getCollateral` returns one or more pure-ADA wallet-controlled candidates totaling at least the request, or `null` when the current wallet UTxO cannot cover it without creating a transaction.
- `getCollateral` accepts any valid `cbor<Coin>` without a Daedalus-defined 5 ADA maximum. The 5 ADA value is only the default preparation target, and `getCollateral` never triggers preparation or another side effect.
- This `getCollateral` behavior intentionally follows the deprecated API's nullable return type and current ecosystem behavior where the CIP-30 prose is contradictory.
- `partialSign=false` requires complete key/native-script proof under the resolved transaction context.
- `partialSign=true` returns every newly producible wallet VKey witness but still requires complete input resolution; when the wallet controls no applicable key, it resolves with a canonical empty witness set rather than `ProofGeneration`.
- `submitTx` returns the transaction ID only after Daedalus accepts and attempts submission.

### Error Matrix

| Error | Code | Use |
|---|---:|---|
| `APIError.InvalidRequest` | -1 | Malformed API shape, hex, CBOR, pagination, network mismatch, unsupported request structure, product size/count limit violation |
| `APIError.InternalError` | -2 | Backend, node, parser, or unexpected infrastructure failure |
| `APIError.Refused` | -3 | No grant, revoked capability, disconnection, policy refusal |
| `APIError.AccountChange` | -4 | Wallet or network route lease changed |
| `PaginateError` | N/A | Out-of-range `getUtxos`/`getUsedAddresses`; carries current `maxSize` |
| `TxSignError.ProofGeneration` | 1 | Missing proof required for `partialSign=false`, wrong password, unsupported device field, unresolved required signer |
| `TxSignError.UserDeclined` | 2 | Host or device rejection |
| `TxSignError.DeprecatedCertificate` | 3 | CIP-95 Genesis/MIR certificate |
| `DataSignError.ProofGeneration` | 1 | Unowned key, unavailable key, unsupported device message |
| `DataSignError.AddressNotPK` | 2 | Selected credential is script-controlled |
| `DataSignError.UserDeclined` | 3 | Host or device rejection |
| `TxSendError.Refused` | 1 | User or policy refused submission |
| `TxSendError.Failure` | 2 | Node/backend rejected or could not submit transaction |

The main/preload protocol resolves an internal success/error envelope. The guest preload reconstructs the exact public rejection locally so Electron cannot wrap a CIP error or CIP-103 mixed array in a generic `Error`.

## CIP-8 Message Signing

CIP-8 is not advertised or negotiated as an extension. It is the encoding used by base `signData` and CIP-95 DRep `signData`.

```cddl
COSE_Sign1 = [
  protected: bstr,
  unprotected: map,
  payload: bstr,
  signature: bstr
]
```

Produced protected headers:

```text
{
  1: -8,
  "address": raw address or DRep ID bytes
}
```

Produced unprotected headers:

```text
{
  "hashed": false,
  "version": 1
}
```

Signature structure:

```text
[
  "Signature1",
  exact protected header bytes,
  empty external AAD,
  exact payload bytes
]
```

COSE key:

```text
{
   1: 1,
   3: -8,
  -1: 6,
  -2: raw 32-byte public key
}
```

Rules:

- Return untagged CBOR as hex.
- Embed exact original payload bytes.
- Reject odd-length, prefixed, or invalid hex.
- Never normalize text or switch to hashed signing.
- Omit `kid` consistently. If later added, Sign1 and COSE_Key values must match.
- Produce the CIP-8-required body headers `hashed:false` and `version:1`.
- Interoperability verification may recognize legacy CIP-30 wallet output that omitted `version`, but Daedalus never produces that nonconforming form.
- Base, pointer, and ordinary enterprise addresses select the payment key.
- Reward addresses select the stake key.
- A raw 28-byte CIP-95 DRep ID selects the role-3 DRep key.
- For ecosystem compatibility, a type-6 enterprise key address also selects the role-3 DRep key when its credential equals the selected wallet's DRep key hash; the produced protected `"address"` header is the raw 28-byte DRep key hash.
- Verify the returned public key hash, address field, payload, and signature before release.
- Display origin, credential type, raw hex, and a UTF-8 preview only when decoding is exact and safe.

## CIP-95 Contract

```ts
interface Cip95Api {
  getPubDRepKey(): Promise<string>;
  getRegisteredPubStakeKeys(): Promise<string[]>;
  getUnregisteredPubStakeKeys(): Promise<string[]>;
  signData(
    addr: Address | DRepID,
    payload: Bytes
  ): Promise<DataSignature>;
}
```

When CIP-95 is negotiated:

- `api.cip95` exposes the four methods above.
- Base `api.signTx` gains CIP-95 Conway/DRep semantics.
- The printed CIP-95 omission of `.cip95` from `getRegisteredPubStakeKeys` is treated as a specification typo.
- Daedalus follows Lace, Yoroi, and Cardano JS SDK and exposes the namespaced getter only.
- Public DRep and stake keys are raw 32-byte Ed25519 public keys encoded as hex.
- DRep ID input accepts the normative raw 28-byte Blake2b-224 public-key hash encoded as hex.
- A Bech32 or raw-byte-hex type-6 enterprise key address is also accepted as a DRep identifier when its credential equals the selected wallet's DRep key hash. Otherwise it follows ordinary payment-key `Address` semantics.
- DRep path is `m/1852'/1815'/account'/3/0`.
- Registered keys include pending registration certificates.
- Unregistered keys include pending deregistration and unknown registration state.
- Payment, stake, and DRep witnesses are supported; committee and pool key witnesses are not.

Consent scopes:

- `governance-key-disclosure`
- `governance-data-signing`
- `governance-transaction-signing`

Extension enablement requires an elevated disclosure warning because public stake/DRep keys can correlate governance activity. Every CIP-95 signing call remains per-call approved.

## CIP-103 Contract

```ts
type TransactionSignatureRequest = {
  cbor: cbor<transaction>;
  partialSign?: boolean;
};

api.cip103.signTxs(
  txs: TransactionSignatureRequest[]
): Promise<cbor<transaction_witness_set>[]>;

api.cip103.submitTxs(
  txs: cbor<transaction>[]
): Promise<hash32[]>;
```

- Preserve input order; never topologically reorder.
- Witness result index matches request index.
- Signing failure rejects the whole call with one `TxSignError`; `info` identifies the first failing zero-based index.
- No witness array is released on any failure.
- Submission attempts every transaction in order despite prior submission failures.
- All-success resolves an aligned `hash32[]`.
- Any failure rejects directly with an aligned `(hash32 | TxSendError)[]`.
- Do not wrap the mixed array, resolve it, or expose a separate settled-results API.
- A batch is limited to 50 items; larger requests reject with `APIError.InvalidRequest` before any side effect.

## CIP-104 Contract

```ts
api.cip104.getAccountPub(): Promise<cbor<Bip32PublicKey>>;
```

- Negotiate with `{cip: 104}` and expose only `api.cip104.getAccountPub`.
- Decode cardano-wallet's extended account key only when it is an `acct_xvk` carrying exactly 64 bytes.
- Return lowercase hex for one definite-length CBOR byte string: prefix `5840` followed by the 64-byte extended public key.
- Require separately persisted `account-public-key-disclosure` authority and fresh trusted consent for every call. Software wallets also require a transient spending password; certified hardware wallets use the account xpub already stored during pairing.
- Never log, persist anew, cache, or expose the Bech32 account key; revocation cannot make a dApp forget a disclosed key.
- Package revision 1 by default. Hardware still requires a certified and packaged connector row; unsupported hardware omits CIP-104.

## CIP-142 Contract

```ts
api.cip142.getNetworkMagic(): Promise<number>;
```

- Negotiate with `{cip: 142}`.
- Namespace is `api.cip142`, despite inconsistent `cip-142` prose.
- Return a plain JavaScript number.
- Mainnet returns `764824073`, preprod returns `1`, preview returns `2`, and custom networks return their configured magic.
- Keep base `getNetworkId()` unchanged.
- Label CIP-142 Proposed in plan, UI/developer documentation, and capability policy.

## Hostile Renderer Threat Model And Architecture ADR

### ADR-001: Separate The Hostile Guest From The Privileged Wallet Renderer

- Status: Accepted
- Scope: Embedded dApp browser and CIP-30 connector.

**Context.** A catalogued dApp is remote, hostile content. The current main
renderer is Node-enabled, not context-isolated, and uses a privileged preload;
it is therefore explicitly legacy privileged UI, not a possible dApp host.

**Decision.** Each dApp runs only in a separately managed sandboxed
`BrowserWindow`, with a fresh random nonpersistent session and a dedicated
least-authority preload. The Electron main process is the authoritative
capability broker: it owns guest lifecycle, canonical origin and top-frame
identity, document generation, route lease, wallet/network selection,
connection and request IDs, immutable request bytes, grants, approval
correlation, and result validation. Trusted Daedalus UI presents consent and
review only; it cannot replace broker-owned request bytes. Existing privileged
IPC remains unavailable to the guest and must authenticate the exact trusted
main `WebContents` and main frame before any production guest is enabled.

**Rejected alternatives.** Do not host remote content in the trusted renderer,
an iframe, or a `<webview>`; reuse the privileged preload or generic IPC; let
the renderer own authority or grant persistence; reuse a guest session; or
provide an external-browser connector. Each either joins hostile content to
privileged authority or removes a main-process enforcement point.

**Consequences.** Guest lifecycle and policy are fail-closed. A dApp/origin
switch recreates the guest. Grants persist only approved connection/read scopes
and bind exact origin, wallet, network genesis, and scopes; signing and staged
witnesses remain memory-only. The current baseline is not the accepted target:
all target components and production guest launch remain disabled until the
listed implementation and release gates have evidence.

### Protected Assets And Attacker Model

Protected assets include funds and signing authority; exact transaction,
message, submission, and witness bytes; addresses, UTxOs, balances, public
keys and xpubs; wallet/network identity and grants; passphrases; mutual-TLS
material; filesystem, shell, logging, update, store, hardware, and other
privileged IPC authority; catalog/policy integrity; and privacy-sensitive
origins and wallet associations.

The attacker controls a dApp's top-level document, scripts, workers,
subframes, navigation, malformed and concurrent requests, resource hosts,
storage attempts, redirects, and DNS/network behavior. The attacker may fully
compromise the guest renderer, including a catalogued dApp. Main, trusted local
UI, cardano-wallet, cardano-node, OS, and device firmware are distinct trusted
dependencies, not assumed to be infallible; their failures are constrained by
the gates and capability checks below.

### Boundary And Authority Invariants

| Boundary | Authority and validation | Fail-closed outcome |
|---|---|---|
| Network/DNS to guest session | Main/session policy enforces HTTPS/WSS on each actual connection destination. Initial navigation, redirects, subresources, WSS, DNS changes/rebinding, and IPv4, IPv6, and IPv4-mapped IPv6 forms are covered. DNS preflight alone is insufficient. | Deny the destination; production Diagnostics stays disabled if its initial destination cannot be connection-bound. |
| Hostile top frame, subframes/workers, preload, and guest WebContents | Only the exact guest top frame, canonical origin, document generation, and fresh session may invoke the dedicated gateway. | Reject; revoke capability before teardown or stale-result release. |
| Guest gateway to main and trusted IPC | Guest uses a dedicated schema-validated broker. Existing IPC accepts only the exact trusted main WebContents and main frame. | Reject without privileged side effect. |
| Main to trusted UI/executor | Main-issued request ID selects immutable broker-owned arguments; trusted UI returns decision plus identity only. | Reject mismatched, expired, or lifecycle-cancelled approval. |
| Trusted executor to cardano-wallet | Trusted executor uses mutually authenticated TLS only with the local wallet backend. cardano-wallet is authoritative for wallet UTxOs, ownership, and pending-submission state; main validates broker-bound result identity. | Reject backend, context, or result mismatch without guest release. |
| cardano-wallet to cardano-node/network | cardano-wallet and node provide the reviewed ledger context and normal submission outcome; main never treats renderer summaries as authoritative. | Treat unavailable or inconsistent context and rejected submission as typed failure. |
| Hardware service to physical device | The device signs only capability-supported broker-owned requests. Main verifies returned body hash, public key, witness, or COSE signature before release. | Fail closed for unsupported fields, device errors, or invalid returned material. |
| Persistent and ephemeral state | Main-owned grants/collateral preferences are atomic persistent records; capabilities, approvals, collateral preparation operations, signing state, and staged witnesses are memory-only; guest storage is nonpersistent. cardano-wallet alone owns authoritative durable submission state. Pilot-only bounded UI receipts persist separately, without execution or confirmation authority. | Treat authority corruption or mismatch as revoked; clear guest state on teardown. Never authorize, retry, replay, resume a batch, or infer confirmation from a UI receipt. |
| Logs, analytics, crash reporting, package sandbox | Sensitive wallet, transaction, signature, origin, and full Diagnostics URL data is excluded; packaged OS sandbox is a release gate. | Do not log sensitive values; disable guest launch if containment proof is absent. |

Authority always binds the exact guest WebContents and top frame, canonical
origin, document generation, fresh session, route-selected eligible Shelley
wallet, monotonic route epoch, network ID/magic/genesis, negotiated extensions,
scopes, and main-issued connection/request IDs. Invalid wallet routes never
fall back. Navigation, reload, route/wallet/network change, guest failure or
close, trusted renderer reload, and revocation invalidate authority before
result release. An already authorized submission is the narrow exception: it
continues against the fixed wallet/network, but no stale guest receives a
result.

WebRTC/data channels, STUN/TURN, WebTransport, QUIC, and every other
non-proxied or unaudited transport remain disabled. A compatibility exception
requires a concrete need, equivalent connection-level enforcement, and security
review.

### Consent, Exact Bytes, And Availability

Main stores immutable validated request bytes. Trusted UI receives
broker-authoritative review data keyed by the request ID and cannot substitute
bytes. Connection and elevated disclosure use trusted consent; every signing,
data-signing, and submission call needs fresh consent, and signing never waives
submission consent.

VKey witnesses cryptographically sign exact body bytes, but review binds more:
the exact body, existing witnesses, outer `isValid`, auxiliary data, script data
and redeemers, datums, native/Plutus/reference scripts, authenticated resolved
context snapshot or digest, complete decoded semantic effects, and all checked
commitments. Missing, unknown, unsupported, mismatched, or changed material
fails closed. Submission consent separately binds the complete final immutable
envelope after witness assembly, including its body, final witness set,
`isValid`, auxiliary data, script data, datums, and scripts; nothing is added or
substituted after approval.

Requests above 64 KiB CBOR, CIP-103 batches above 50 items, pages above 100
entries, and consent inactive for five minutes reject with the frozen typed
error before side effects. Within-limit crashes, slowness, queue pressure, or
ordinary rejection are robustness defects. Any authority confusion, privileged
access, sensitive-data leak, review/byte mismatch, unverified signer result,
private-network or transport bypass, or unsandboxed production guest is a
release-blocking confidentiality/integrity defect.

### Threat Traceability And Release Gates

Task-001 establishes this model, not the downstream proof. Phase-0 evidence
owners are `task-003` for the reviewed cardano-wallet contract, consistency,
migration/rollback, and pin gate; `task-004` for exact-CBOR/body/output and
supported-era evidence; `task-005-a` for the Linux `.deb`/`.rpm` sandbox contract
and authoritative support matrix (portable `.bin` rejected; research 06); and `task-006` for
Ledger/Trezor library, model, firmware, message-signing, and returned-hash
matrices. Phase 1 follow-through completed `task-108` (`.deb`),
`task-109` (`.rpm`), `task-005-b` (installed-artifact certification),
`task-110` (`.bin` retirement and system-package update migration),
`task-103` (flag removal and canary), `task-104` (dedicated least-authority
dApp preload and gateway contract), `task-105` (nonpersistent guest
session/window lifecycle and default-deny policy), `task-106-a`
(numeric-destination HTTPS/WSS CONNECT enforcement), and `task-107`
(production-bundled hostile-renderer and exact-guest sandbox validation).
Phases 1 through 9 implement and validate
privileged IPC, session/network policy, exact semantic review,
backend/pending-submission behavior, device capability, packaged hostile tests,
internal/external review, and controlled rollout.

Production launch remains disabled until sender/main-frame authentication,
trusted navigation lock, packaged sandbox proof, connection-bound HTTPS/WSS
egress, complete ledger review, exact-byte signer/result validation,
pending-submission fault testing, privacy inspection, physical hardware
certification, internal review, external audit, Electron/Chromium review, and
release-candidate change control are complete.

### Backend Contract Validation

Task-003's proposed cardano-wallet delivery contract is recorded in
[`research/03-cardano-wallet-backend-contract.md`](research/03-cardano-wallet-backend-contract.md).
It fixes strict capability negotiation, the exact-point `W/G/P` context capture
protocol, stateless context binding, reuse-first V1/V2 signing evidence,
backend-produced CIP-8/CIP-95 COSE, write-ahead wallet submission, error/privacy
boundaries, and the task-200-through-task-209 evidence assignment. The contract
is not a shipped API. For task-003, the user directed the Orchestrator on
2026-08-11 to assume cardano-wallet implementation signoff and proceed; external
owner/reviewer identities and a durable URL were not supplied and are not
fabricated. This task-003 planning assumption does not replace concrete
implementation, migration/rollback, integration, or pin evidence required from
tasks 200-209, nor the consolidated upstream review required in task-209.

Task-003 changes no sibling source and is therefore validation-only. Tasks
200-208 accumulate reviewable local cardano-wallet commits and
migration/rollback evidence without opening incomplete per-task upstream pull
requests. Task-209 opens one consolidated pull request for the complete range
and may activate the aggregate capability response or update the Daedalus pin
only after authorized sibling review and Daedalus integration against that exact
revision.

### Exact-CBOR Validation

Task-004's approved validation evidence is recorded in
[`research/04-exact-cbor-era-coverage.md`](research/04-exact-cbor-era-coverage.md),
with the machine-readable pinned-ledger inventory, exact-span fixtures, frozen
wire-policy cases, and reproducible SDK comparison under
`source/common/cardano/fixtures/exact-cbor/`. The dependency decision retains
`@cardano-sdk/core@0.41.4` as a non-authoritative helper. Conway has conditional
fixture/inventory readiness only; Dijkstra remains
`unsupported/readiness-blocked`. Backend implementation, production parsing,
and product support remain owned by downstream tasks.

## Technical Design

### Trust Boundaries

```text
Hostile remote dApp
  -> sandboxed guest preload
  -> main-process CIP-30 broker and extension registry
  -> trusted Daedalus approval and wallet executor
  -> cardano-wallet or hardware-wallet service
  -> cardano-node
```

Main process owns:

- Guest lifecycle and session policy.
- Catalog and URL policy.
- Origin and frame authentication.
- Route lease and capability state.
- Immutable guest request bytes.
- Extension negotiation and grants.
- Pending approval records.
- Result validation before guest release.
- The durable grant and collateral-preference repositories.

Trusted renderer owns:

- Catalog, settings, and approval presentation.
- Password collection without persistence or logging.
- Existing wallet state integration.
- Backend execution where existing architecture requires renderer API access.
- Human-readable transaction and batch review rendered from broker-authoritative data.

cardano-wallet owns:

- Wallet-scoped pending-submission state and reconciliation.
- Wallet UTxO, history, and chain state from which collateral readiness is derived.

The approval response can contain decision and request identity only. It cannot replace transaction/message bytes. A renderer-side executor receives broker-owned arguments over sender-authenticated IPC keyed by the main-issued request ID, and the broker verifies the returned body hash, witness set, COSE data, or submission result before guest release.

### Guest Window

Use an independent, non-modal `BrowserWindow` with a locally supplied title and native frame.

```ts
{
  show: false,
  frame: true,
  fullscreenable: false,
  autoHideMenuBar: true,
  webPreferences: {
    session: guestSession,
    preload: dappPreloadPath,
    nodeIntegration: false,
    nodeIntegrationInWorker: false,
    nodeIntegrationInSubFrames: false,
    contextIsolation: true,
    sandbox: true,
    webSecurity: true,
    allowRunningInsecureContent: false,
    webviewTag: false,
    devTools: false,
    plugins: false,
    spellcheck: false,
    enableWebSQL: false,
    navigateOnDragDrop: false,
    disableDialogs: true,
    autoplayPolicy: 'document-user-activation-required'
  }
}
```

Session requirements:

- `session.fromPartition(randomNonPersistName, {cache: false})`
- `session.isPersistent() === false`
- `session.getStoragePath() === null`
- Default-deny permission check and request handlers.
- Deny display media, HID, USB, serial, Bluetooth, WebAuthn, clipboard permission, authentication, certificate exceptions, client certificates, downloads, pointer lock, and fullscreen.
- Disable WebRTC/data channels, STUN/TURN, WebTransport, QUIC, and every other network path that can bypass the audited HTTPS/WSS destination policy. No compatibility exception is enabled without a concrete dApp requirement, equivalent connection-level enforcement, and security re-review.
- Curated subresources use exact catalogued HTTPS/WSS origins.
- Diagnostics subresources may use public HTTPS/WSS origins but cannot access loopback, private, link-local, file, custom, or insecure schemes.
- Public/private network classification covers IP literals and every resolved IPv4/IPv6 address. Hostname allow decisions must be bound to the actual connection destination, preferring Chromium Private Network Access enforcement where it provides equivalent connection-level guarantees, with a guest-specific resolver/proxy added only for demonstrated gaps; a pre-request DNS check with a time-of-check/time-of-use gap is insufficient.
- The initial top-level connection, redirects, subresources, DNS answer changes, DNS rebinding, IPv4-mapped IPv6, and WSS receive the same destination policy. If Electron cannot provide connection-level proof for the initial Diagnostics URL, Diagnostics launch remains disabled; failure for an optional cross-origin destination disables that destination rather than weakening the boundary.
- Production top-level navigation remains on the exact canonical origin.
- Main-frame cross-origin redirects are denied and destroy the guest.
- Popups are denied and are not automatically opened externally.
- Child-frame navigation remains denied by the navigation handler and session CSP. A blocked child attempt does not retire the canonical main document; child frames never acquire guest gateway authority.
- Main-frame navigation increments document generation and revokes live capabilities.
- Guest closes on crash, unresponsive state, preload error, or irrecoverable load failure.
- Teardown latches once and revokes authority synchronously, then stops/destroys the native guest on the next event-loop turn after navigation dispatch unwinds, closes connections, clears data/auth/DNS state, and rejects pending calls. Retired authority checks return false without reading destroyed native objects.
- Production guest DevTools remain disabled.
- Development DevTools require a non-production build policy and cannot be page-requested.

### Linux Sandbox And Packaging

- **Accepted strategy:** ship Linux exclusively as native system packages: **`.deb`**, **`.rpm`**, and pacman-compatible **`.pkg.tar.zst`**. Evidence and the authoritative matrix: [research/06-linux-system-package-decision.md](research/06-linux-system-package-decision.md). Portable feasibility negative evidence: [research/05-linux-chromium-sandbox-packaging.md](research/05-linux-chromium-sandbox-packaging.md).
- **Rejected for Linux shipping:** portable self-extracting `.bin` to `$HOME/.daedalus/<cluster>`, AppImage, Flatpak, Snap, and other non-native portable channels.
- Install each cluster to `/opt/daedalus/<cluster>`, where `<cluster>` is the build-time installer cluster slug, so privileged package hooks can establish Chromium sandbox prerequisites and host policy can bind the exact Electron executable path:
  - root-owned `chrome-sandbox` mode `4755` when unprivileged user namespaces are unavailable;
  - unprivileged user namespaces with a root-owned mode-`0755` non-SUID helper when that independently proven route is used;
  - AppArmor profile with `userns,` for the fixed Electron binary path on every supported Ubuntu row;
  - package-owned exact Electron/helper file contexts on Fedora 43; Electron remains in the standard desktop domain, while the SUID helper uses Fedora's reviewed `chrome_sandbox_exec_t`/`chrome_sandbox_t` policy.
  - task-111 certifies only Arch Linux installed from the 2026.09.01 ISO and Omarchy 4.0.2 installed from its 2026.08.31 image, using exact host/kernel identity and user namespaces with a mode-`0755` helper.
- Authoritative successor x86_64 matrix revision `task-111-matrix-2026-09-02` retains Ubuntu 24.04.x/26.04.x, Debian 12.x/13.x, and Fedora 43 from `task-108-matrix-2026-08-18`, and adds only `arch-2026.09.01` and `omarchy-4.0.2`. Ubuntu 22.04.x, later Arch/Omarchy snapshots, and every other omitted row are wallet-only.
- Ubuntu may use independently proven SUID or userns containment, Fedora 43 requires SELinux, and Debian requires no package policy asset by default. The exact Arch/Omarchy rows use only userns containment and no package policy asset. A listed-row setup failure refuses dApp authority rather than weakening containment; omitted rows may remain wallet-only without remote guest launch or unapproved host-policy changes.
- Tasks 108/109/111 own the root-owned identity manifest at `/opt/daedalus/<cluster>/share/daedalus-sandbox-identity.json`; the probe binds exact package hashes and task-reviewed policy identity to live exact-path files and independently observed renderer/host policy evidence.
- Tasks 108/109/111 produce flag-free `.deb`/`.rpm`/`.pkg.tar.zst` launchers. Task-103 also removed the remaining development and legacy `--no-sandbox` and `--disable-setuid-sandbox` defaults.
- Main now starts a monotonic, initially unavailable dApp sandbox gate. It rejects sandbox-disabling argv or `ELECTRON_DISABLE_SANDBOX`, rejects unsupported or mismatched production package identity, and runs one hidden nonpersistent local-only renderer canary.
- The canary binds `webContents.getOSProcessId()` to the same `/proc` process, requires no-new-privileges, seccomp/filter, zero-capability, stable-process, and distinct-PID-namespace evidence, then destroys the window and clears its session. Failure is cached without retry.
- Keep Daedalus wallet functionality available where practical, but hide and reject dApp guest launch when OS sandbox proof is unavailable. Ubuntu 22.04, later or mismatched Arch/Omarchy snapshots, omitted hosts, legacy `.bin`, and Nix-store production launches are wallet-only.
- Never auto-retry with a sandbox-disabling switch and never weaken containment for remote content.
- Packaged tests verify active seccomp/no-new-privileges OS containment on the exact renderer PID, not only `process.sandboxed`.
- Task ordering is contract-first and evidence-driven: historical `task-005` retains the cancelled portable spike; `task-005-a` froze the original system-package contract; tasks 108/109 produced `.deb`/`.rpm`; task-005-b certified them; task-103 completed runtime enforcement; task-110 retired portable shipping; and task-111 added the native Arch package plus exact Arch/Omarchy lifecycle, sandbox, and adversarial certification.
- **Task-103 runtime evidence (2026-08-23):** focused contract tests cover every rejected Chromium switch, presence-only `ELECTRON_DISABLE_SANDBOX`, exact renderer/zygote process types, no-new-privileges, seccomp filters, effective capabilities, PID namespaces, and guest-construction refusal before a pass. The exact installed Ubuntu 24.04 mainnet Electron started a persistent trusted renderer and a distinct transient canary; the canary passed exact-PID assertions, was destroyed, and was not recreated on a cached check. With `ELECTRON_DISABLE_SANDBOX` present, the trusted wallet renderer remained available while no canary was created and the gate returned the fixed `sandbox-bypass` reason. The Nix remaining-launcher contract covers the shared Nix/legacy frontend, while the task-108/109/111 package contracts and installed evidence cover `.deb`/`.rpm`/`.pkg.tar.zst` launchers and the authoritative support matrix. Production guests remain disabled behind all later guest, ledger, signer, hardware, audit, and rollout gates.
- **Deferred package-lifecycle validation decision (2026-08-18):** task-108 is accepted as implementation-complete with automated package checks and live Ubuntu 24.04 install, AppArmor, startup, no-bypass, removal-refusal, rollback, purge, and wallet-preservation evidence. Its unexecuted Ubuntu 22.04/26.04, Debian 12/13, omitted-distribution, reboot, and destructive upgrade/failure fixtures remain mandatory manual release-candidate validation after the full PRD implementation is assembled. This separate lifecycle deferral records missing evidence rather than treating those cases as passed; task-005-b's exact-renderer matrix is complete, but no later packaged release gate is waived.
- **Task-109 Fedora evidence (2026-08-22):** additive `rpm-installer-{mainnet,preprod,preview,selfnode}` outputs, native RPM install/upgrade/erase scriptlets, the fixed `/opt` layout, root-owned mode-`4755` helper, flag-free YAML-compatible launcher configuration, cluster-specific priority-200 label-only SELinux integration, identity manifest, Hydra/Buildkite wiring, and focused package checks are implemented. An exact installed mainnet candidate on ephemeral Fedora 43 enforcing SELinux launched through the package entry point and passed the exact-renderer probe: no-new-privileges `1`, seccomp mode `2` with a loaded filter, zero effective capabilities, separate PID/user namespaces and UID/GID maps, exact renderer PID stability, exact package hashes/modes, effective exact file contexts, and no sandbox-bypass argv. No Electron AVC was observed. Task-005-b revalidated this exact RPM with the final probe; later package-byte changes still require revalidation.
- Task-109 final cleanup removes the private Phase-A prototype derivation and CIL from live package outputs; research 09 retains their immutable hashes and failed-checkpoint provenance.
- **Task-110 Linux release migration (2026-08-23):** new Linux releases initially exposed only distinct `.deb` and `.rpm` artifacts; Hydra, Buildkite, and release manifests no longer expose a portable installer. Task-111 subsequently added only the native `.pkg.tar.zst` channel. Linux package URLs remain excluded from executable `softwareUpdate` payloads. Existing portable users migrate through the host package manager while preserving `${XDG_DATA_HOME:-$HOME/.local/share}/Daedalus`.

### Windows Sandbox And Packaging

- Windows Diagnostics dApp launch is enabled only for shipped x64 NSIS packages installed at the exact cluster-specific `C:\Program Files\Daedalus <Network>` path. CIP-104 revision 1 is packaged in every variant but remains inert where the global launch gate is disabled. Preferred-catalog launch, CIP-142, and hardware connector rows remain disabled.
- The production gate binds the cluster to the exact executable name, `resources\app`, and co-located `launcher-config.yaml`; requires Electron packaged mode and x64; and rejects files, directories, symlinks, or junctions that do not match that protected layout. Custom or user-writable installation paths remain wallet-only.
- The hidden canary binds `webContents.getOSProcessId()` to Electron's native `app.getAppMetrics()` entry, requires process type `Tab`, `sandboxed=true`, and Windows integrity `low` or `untrusted`, then rechecks the same PID and creation time after a later event-loop turn. Every guest independently requires the same exact-PID native sandbox and integrity evidence. Missing, elevated, replaced, or unsandboxed evidence fails closed and is cached without retry.
- **Windows production evidence (2026-09-02):** `daedalus-11.3.0-86861-mainnet-dirty-x86_64-windows.exe` (`SHA-256 2a48d55d5599739f24a1a3156de3a1f14cbfb7f14980abbea533e7e319631398`) was installed at `C:\Program Files\Daedalus Mainnet` on Windows 11 Enterprise Evaluation build `10.0.26200.0` AMD64. Its packaged Electron 41.10.6 harness passed native sandbox availability, all hostile matrices, zero privileged side effects, zero unhandled rejections, the enabled global/Diagnostics and disabled preferred-catalog policy, explicit `--no-sandbox` refusal, and byte-for-byte harness restoration. Installed executable SHA-256 was `17932bde662f2cf4258f10ebbf987f92d590afee11d473b338361a983c6fc26a`.
- Linux policy remains unchanged and continues to require its stronger platform-specific `/proc`, namespace, seccomp, capability, helper, and package-policy evidence.

### Existing IPC Hardening

Before guest creation:

- The trusted main window now loads one canonical local document, rejects
  untrusted main-frame navigation and redirects, denies every subframe and
  popup, and keeps policy-aborted loads out of renderer recovery.
- Renderer-requested external opening now accepts only parsed, credential-free
  HTTPS URLs, awaits the shell operation, and returns privacy-safe failures.
- Wrapper-backed handlers retain the Electron event and require the exact active trusted main `WebContents`, main frame, canonical document, and origin before business logic runs.
- Trusted authority is inactive during initial load/navigation, reactivates only for the completed canonical main document, and cancels stale pending wrapper requests.
- Production privileged handlers use explicit authenticated wrapper initialization; the source audit rejects raw Electron ingress and direct renderer bypasses.
- Wrapper requests use private request IDs, install response listeners before send, clean them up on settlement/cancellation, and reply to the authenticated caller frame.
- `source/main/ipc/privilegedIpcManifest.ts` records all 79 logical channels, owners, directions, capabilities, settlement policy, and exact-frame authority. Its checker covers global/scoped/frame/service-worker IPC, WebContents IPC events, renderer `postMessage`, MessagePort transfer/listeners, aliases, destructuring, binding, and wrapper promise ownership. The dedicated least-authority guest gateway is separately allowlisted to its one fixed channel; no other raw production Electron IPC is accepted.
- Main-originated wrapper calls explicitly await or consume lifecycle cancellation and resolve their target through the rebound current trusted-window sender. No raw production receiver or direct renderer caller is allowlisted.
- This closes the privileged-listener audit only. It does not make the broad trusted preload suitable for hostile content or satisfy any separate guest/sandbox/release gate.
- Do not use legacy `IpcChannel` or `IpcConversation` as the guest protocol.

Guest broker uses a dedicated scoped gateway with main-issued request IDs and runtime-validated discriminated method schemas. No raw method lookup, fallback dispatch, or generic privileged IPC object is exposed.

### Route Lease

```ts
type DappRouteLease = {
  walletId: string;
  routeEpoch: number;
  networkGenesis: string;
};
```

- Main observes trusted in-page route changes and maintains a monotonic epoch.
- Guest launch is valid only for an exact `/apps/:id` route.
- Diagnostics creates an in-memory one-use pending launch bound to a selected eligible wallet, navigates trusted UI to that wallet's dApp route, and launches only after the matching lease commits.
- A pending Diagnostics URL is consumed once, cancelled on any route/wallet mismatch, and never permits launch directly from the Diagnostics route.
- Every enable, approval, signing execution, and submission authorization revalidates the lease. Result release also revalidates it.
- After submission authorization is recorded, the fixed wallet/network submission continues even if the lease is later revoked; no result is released to a stale guest.
- Direct hash/history changes revoke the lease.
- Wallet refresh preserving the same wallet ID keeps the lease.
- Wallet deletion, replacement, unsupported type, or network change revokes it.
- Invalid dApp routes do not execute WalletsStore's first-wallet fallback.

Task-106 implements this lease as a main-owned monotonic service observed from
the trusted window's main-frame in-page navigation events. Trusted open/close
controls use the authenticated `MainIpcChannel` wrapper and consume one-use
main-staged launch records bound to the exact lease. Route, wallet, network, or
window revocation clears staged launches and closes the guest. Submission work
already authorized by the user is awaited independently, then its result is
released only if the original lease remains current.

Launcher policy revision 1 independently gates global launch, preferred
catalog, Diagnostics, CIP-104, and CIP-142. CIP switches expose nonnegative
activation revisions (`0` means disabled). Missing or malformed policy fails
all switches closed. Nix-generated development, `.deb`, and `.rpm` launcher
configurations package the explicit all-disabled defaults; policy changes have
no environment or remote-runtime override and require the normal reviewed
package/configuration release path.

### Extension Registry

```ts
type ExtensionDescriptor = {
  cip: number;
  status: 'active' | 'proposed';
  namespace: string;
  dependencies: number[];
  scopes: DappScope[];
  methods: Record<string, MethodDescriptor>;
  baseOverrides?: Record<string, MethodDescriptor>;
};
```

- Startup fails on duplicate public paths, dependency cycles, undeclared base overrides, or missing schemas/scopes.
- Known, supported, and enabled are distinct states.
- Capability predicates include wallet kind, backend API version, device/app/firmware, network, and product policy.
- Invocation rechecks capability to prevent time-of-check/time-of-use drift.
- CIP-95 declares a base `signTx` override.
- CIP-103 composes with the active base/CIP-95 signer.
- CIP-104 and CIP-142 declare Proposed policy gates.
- CIP-106 and CIP-141 have no runtime descriptor in this plan.

Task-301 implements these descriptors and checks in `source/main/cip30/`.
Negotiation validates the frozen `provider.enable` schema before consulting
capabilities, collapses duplicates, returns registry order, and omits unavailable
extensions. The same fail-closed predicate is evaluated again at invocation.
Hardware eligibility requires injected exact device model, app, firmware, and
supported-extension evidence rather than family-wide inference. CIP-104 remains
disabled independently of its launcher revision until task-404 resolves the
positive encoding.

### Capability State

```ts
type DappCapability = {
  guestWebContentsId: number;
  documentGeneration: number;
  dappId?: string;
  origin: string;
  connectionId: string;
  walletId: string;
  routeEpoch: number;
  networkId: number;
  networkMagic: number;
  networkGenesis: string;
  enabledExtensions: number[];
  grantedScopes: DappScope[];
};
```

Live capability is memory-only and revoked on navigation, reload, guest close, route change, wallet deletion, network change, trusted renderer reload, explicit disconnect, node shutdown, or grant revocation. Apart from the consent inactivity timeout, there is no request timeout; lifecycle cancellation remains mandatory. Revocation suppresses stale result delivery but does not cancel a submission that the user already authorized.

### Persistent Grants

```ts
type DappGrant = {
  schemaVersion: number;
  origin: string;
  walletId: string;
  networkGenesis: string;
  networkMagic: number;
  readScopes: DappScope[];
  enabledExtensionScopes: number[];
  launch:
    | {
        kind: 'catalog';
        catalogEntryId: string;
        catalogEntryIdentity: string;
      }
    | {
        kind: 'diagnostics';
      };
  grantedAt: string;
};
```

- Store through a dedicated main-owned atomic repository.
- Do not use renderer local storage or the generic renderer-writable electron-store conversation as the authority.
- Base read and elevated key-disclosure scopes are independently visible and revocable.
- Persistent grants never provide reusable signing or submission authority.
- Origin canonicalization uses HTTPS scheme, ASCII host, and effective port.
- Reject credentials, opaque origins, certificate errors, and deceptive URL forms.
- Bind grants to network genesis, not magic alone.
- Catalog grants bind the exact catalog entry and become invalid when that entry is removed or changed in a release; emergency invalidation uses the launcher kill switches or a grant schema-version bump.
- `isEnabled()` reports a valid persisted base connection grant for the current route lease.
- Closing a guest retains the grant.
- `Forget connection` deletes the grant; a separate `Close` only tears down the live guest.
- Corruption fails closed and surfaces a settings-repair path.

### Catalog

```ts
type DappCatalogEntry = {
  id: string;
  nameMessageId: string;
  iconAsset: string;
  entryUrlByNetworkGenesis: Record<string, string>;
  canonicalOrigin: string;
  allowedResourceOrigins: string[];
  supportedWalletKinds: string[];
  supportedExtensions: number[];
};
```

- Main resolves opaque `id`; renderer/guest cannot supply a replacement URL.
- Names, icons, and descriptions are local trusted assets/messages.
- Do not use page titles, favicons, manifests, or page HTML in trusted UI.
- Initial updates arrive only through Daedalus releases.
- Catalog copy states that preferred means compatibility-tested, not audited or endorsed.
- Catalog network mismatches fail before guest creation.
- Removing or changing a catalog entry in a release invalidates that entry's grants.

### Transaction Byte Engine

Add a shared engine with two layers:

1. A low-level CBOR cursor extracts the exact original transaction-body span, witness-set span, outer `isValid`, auxiliary data, and exact output spans without reserialization.
2. A semantic decoder maps every supported era-specific field into a review/device model.

The engine must:

- Hash exact body bytes with Blake2b-256.
- Reject trailing bytes, duplicate map keys, invalid set encodings, malformed envelopes, unsupported eras, and unknown body fields.
- Preserve body field order and tagged-set representation needed by hardware serialization.
- Decode normal, collateral, and reference inputs.
- Decode outputs, values, datum hashes, inline datums, and reference scripts.
- Decode fee, validity interval, mint/burn, withdrawals, certificates, deposits/refunds, required signers, native scripts, Plutus scripts, redeemers, execution units, script-data hash, auxiliary data, governance, collateral return, and total collateral.
- Verify the body `auxiliary_data_hash` against the exact supplied auxiliary-data bytes and reject missing, extra, or mismatched committed auxiliary data.
- Recompute and verify `script_data_hash` from the exact redeemers, datums, and pinned ledger language views whenever the body commits to script data.
- Verify every supplied or backend-resolved datum, native script, Plutus script, and reference script against the datum hash, script hash, credential, policy ID, or reference expected by the body and resolved inputs.
- Verify existing VKey/bootstrap witnesses against the exact body hash when they participate in completeness or submission review, while never reporting them as newly generated witnesses.
- Treat any unavailable data needed to validate a body commitment or render complete effects as an incomplete review and fail closed.
- Recognize CIP-95 Conway fields even when the selected hardware device cannot encode them.
- Cross-check semantic context against backend ledger decode/context data.
- Fail closed rather than show an incomplete signable summary.

Because VKey witnesses sign only the transaction body and not outer `isValid`, signing review must display maximum collateral loss even when incoming `isValid=true`. Submission receives a separate exact-envelope review.

### Backend Transaction Context

Add a versioned cardano-wallet operation that returns one coherently captured
context:

- Chain point, volatile delta, era, protocol version, network identity, and protocol parameters.
- Exact TxOut CBOR for every normal, collateral, and reference input.
- Wallet UTxO snapshot with exact `transaction_unspent_output` CBOR.
- Local pending overlay.
- Wallet ownership and derivation evidence.
- Required wallet key witnesses under pinned ledger rules.
- Relevant stake/DRep registration, deposit, certificate, and governance state.
- Earlier-batch outputs derived by hashing/parsing the exact preceding transactions.
- A context digest binding the response to the transaction body set and chain context.

The backend, not the renderer, derives earlier outputs and ownership. Renderer-supplied paths are never authoritative.

The capture protocol is not globally atomic across wallet DB and node LSQ. It
reads wallet point `W`, wallet generation `G`, and pending generation `P`,
queries node state exactly at `W`, then confirms unchanged `W/G/P`; it retries
the complete capture at most three times and otherwise fails closed without a
partial response. Exact provenance, digest/token encoding, restart behavior,
and downstream tests are frozen in the task-003 backend contract.

The UTxO endpoint or replacement context API must query full ledger outputs through local-state query because wallet `TxOut` persistence is lossy. All cardano-wallet implementation paths in this plan refer to the sibling `../cardano-wallet` working tree and must land there before Daedalus updates its reviewed pin. Tasks 200-208 accumulate as a local reviewable series; task-209 submits the complete API range for consolidated upstream acceptance before activation and pinning. Any long-lived fork divergence requires explicit sign-off recorded in the backend contract validation task.

### Software Signing

The legacy `transactions-sign` seam was rejected for dApp signing because it
cannot bind the authenticated reviewed context, ordered current-request
parents, request index, or `partialSign`, and main-process differencing cannot
repair key selection against the wrong context. Task-203 therefore accepted the
smaller dormant `POST /v2/wallets/{walletId}/transaction-witnesses` replacement
at sibling commit `98abca85e9e903b4354b39f34c5a5f421cc45bdf`. It binds the
task-202 context token/digest and ordered exact transaction bytes, returns only
fresh locally verified VKey witness-set CBOR plus each expected body hash, and
never reseals or returns a transaction envelope. The endpoint remains
unavailable to Daedalus until task-209 completes consolidated upstream review,
aggregate activation, integration-before-pin evidence, and the exact pin
update.

- Backend verifies the reviewed context digest, exact body bytes, and wallet ownership evidence before signing, but it does not refresh chain state or require the original chain point to remain current.
- If chain state advances, rolls back, or spends an input after review, signing may still complete and later node submission may fail normally.
- Single signing may be implemented through the batch primitive with one item.
- Batch orchestration may call the reviewed single backend seam sequentially,
  but Daedalus releases no witness result unless every item succeeds.
- Existing witnesses are preserved in any full-transaction backend result and
  excluded by Daedalus from the newly generated VKey-only result.
- Returned VKey witnesses are verified and deduplicated.
- `partialSign=false` evaluates complete required key/native-script satisfaction after applying all producible wallet witnesses.
- `partialSign=true` returns all newly producible owned VKeys, including a canonical empty witness set when the wallet controls no applicable key; missing non-wallet proofs do not cause `ProofGeneration` in partial mode.
- Collateral-only paths, explicit required signers, withdrawals, stake certificates, DRep certificates/votes, and policy keys are included where supported.
- Reference inputs do not request spending witnesses.
- Password remains transient and is never persisted or logged.

### CIP-95 Backend

- Introduce an explicit CIP-105 DRep derivation domain at role 3/index 0.
- Derive public stake and DRep children from the stored account xpub without password/device interaction.
- Enumerate discovered stake public keys and classify registration against ledger state plus pending certificates.
- Add DRep private-key derivation for software signing.
- Add DRep CIP-8 signing.
- Add DRep certificate and governance-vote witness analysis.
- Recognize all current Conway transaction fields 0 through 22.
- Reject deprecated Genesis/MIR certificate requests with code 3.
- Do not sign constitutional-committee or pool credentials under CIP-95.

### CIP-104 Backend

Reuse the existing authenticated cardano-wallet extended account-key endpoint
for software-wallet account `0H`. The trusted renderer supplies the transient
password and raw `acct_xvk`; the main-process broker validates its 64-byte
payload and performs the exact CBOR encoding. No new backend endpoint, key
cache, or logging path is introduced. Hardware remains capability-gated.

### Submission

- Use wallet-scoped transaction submission for dApp and hardware transactions.
- Correct the current octet-stream request type/content-length ambiguity by accepting an explicit CBOR-hex string or exact byte buffer contract.
- Commit the wallet-scoped `authorized` record and normal/collateral pending
  claims in one database transaction before any node call, then commit the
  `broadcasting` generation before broadcast. Reconcile every crash boundary
  through the task-003 write-ahead state machine.
- Verify the returned hash equals the locally calculated transaction ID.
- Re-submitting an exact already-pending transaction is idempotent and returns its existing hash.
- Treat submission as a point of no return once the user gives explicit confirmation.
- Guest navigation after authorization drops the response but does not stop or undo the node attempt.

### Hardware Transaction Signing

Create a vendor-neutral exact transaction adapter instead of extending coin-selection reconstruction.

For each transaction:

1. Retain exact body bytes and expected body hash.
2. Resolve owned normal/collateral inputs and credential paths from trusted backend context.
3. Verify output ownership by deriving the path and matching the encoded address.
4. Map every present field to the vendor request.
5. Reject before device interaction if any field or encoding cannot be represented exactly.
6. Select ordinary, Plutus, pool, or governance signing mode from semantics.
7. Require the vendor-returned hash to equal the expected exact body hash.
8. Verify each returned public key hash and Ed25519 signature.
9. Reject missing or extra device witnesses.
10. Return a fresh VKey-only witness set.

Ledger requirements:

- Task-006 recommends exact Ledger JS 8.0.0 for task-600 based on immutable
  static evidence; task-600 owns the production update, task-608 owns the public
  capability/data-signing cutover, and task-607 owns final app-v7/v8 certification
  after the CIP-103 hardware queue is complete.
- Preserve support for app v7 where certified.
- Support input/output datum/reference scripts, mint, script-data hash, collateral, required signers, network ID, reference inputs, supported certificates, DRep certificates, supported voting, treasury, and donation.
- Reject proposal procedures and unsupported multi-voter/multi-vote structures.
- Base CIP-8 uses full-address mode; DRep CIP-8 uses key-hash mode.
- Add transport cancellation by closing/invalidating transport and ignoring late generations.

Trezor requirements:

- Support fields represented by Trezor Connect 9.7.2.
- Reject unsupported DRep certificates, governance voting procedures, proposals, treasury, donation, committee/DRep certificates, and other absent protocol fields.
- Target Model T and individually identified Safe/Core models for CIP-8 only
  where the task-006 static row is representable and task-607 certifies the exact
  model/internal-model/firmware artifact. No family-wide compatibility inference
  is allowed.
- Reject Trezor One for `signData`.
- Supply address parameters for base `signData` and verify full-address/credential equality.
- Validate payload hex before vendor calls.

No feature-parity claim is made. Device capability rejection maps to the frozen
operation-specific `ProofGeneration`. Requests above the 65,536-byte product
limit instead fail as `APIError.InvalidRequest`; a smaller intrinsic hardware
limit applies only to otherwise valid requests. Trezor vendor COSE is never
passed through: Daedalus validates raw returned material and reconstructs the
task-002 COSE locally.

### CIP-103 Batch Engine

#### Preflight

- Validate the complete outer array and every transaction before side effects.
- Preserve each original full-CBOR digest and exact body hash.
- Capture one coherent backend context at a named chain point.
- Index every batch-produced output by `txId#index`.
- Resolve every normal, collateral, and reference input from node state, cardano-wallet pending-submission state, or an earlier output in the current batch.
- Reject self references, forward references, unresolved inputs, context byte mismatches, network mismatches, and unsupported era/fields.
- Input resolution is required even with `partialSign=true`.

#### Sequential Overlay And Conflict Detection

- Items resolve in caller order against node state, cardano-wallet pending-submission state, and the outputs and spent set of earlier items in the batch.
- Earlier output use creates a dependency; reference inputs create dependencies but no spending claims.
- An item that spends an input already claimed by an earlier item is flagged as conflicting with that earlier item's index.
- Flagged conflicting items remain signable with informed user consent; attempt-all submission produces the normative mixed result for them.
- Duplicate items are signed independently; no request aliasing or deduplication is performed.
- Never topologically reorder caller input.

#### Review

- Show item position and body hash.
- Show full per-item effects and wallet ownership.
- Show current-batch parent dependencies and backend pending-submission dependencies.
- Show conflict flags referencing the earlier item index.
- Show per-item effects rather than a misleading aggregate across conflicting items.
- Show maximum collateral risk for every signed body.
- One trusted sign review covers the whole ordered request.
- One separate trusted submit review covers the whole ordered submission request.

#### Signing

- Use the operation's already acquired per-wallet in-process lease; acquisition precedes authoritative context and global consent, not each signing item.
- Stage software or hardware witness sets in memory.
- Hardware may show one physical confirmation per transaction.
- User/device cancellation invalidates the operation generation.
- Late hardware/backend results are ignored.
- Any failure discards every staged result.
- Signatures already produced by a hardware device cannot be cryptographically revoked, but Daedalus must not release them.

#### Submission

- Prevalidate all CBOR before first node side effect.
- Submit every item sequentially in caller order through wallet-scoped submission.
- Catch every item result before advancing.
- Continue after parent or prior-item failure.
- Guest closure, navigation, or route-lease revocation after authorization does not stop the remaining attempts; it only prevents result delivery to that guest.
- If the app exits mid-call, un-attempted items are not submitted; cardano-wallet pending-submission state reconciles and an exact retry returns existing hashes.
- Resolve only on all-success; otherwise reject with the mixed aligned array.

### Submission Recovery

- cardano-wallet's wallet-scoped write-ahead and pending-submission state is the sole durable authorization, exact-bytes, and reconciliation authority. Daedalus has no second execution journal.
- Pilot `SUBMISSION-TRANSACTIONS` records are bounded UI receipt/history metadata only; their exact fields and retention are defined under [Observability And Privacy](#observability-and-privacy). They cannot authorize, retry, replay, or prove confirmation. Backend observations govern confirmation and expiry; a failed lookup fabricates neither.
- Signing state, derived outputs, and staged witnesses remain in memory and are discarded when the signing call ends or the app exits; no password, full transaction CBOR, or staged witness belongs in UI receipt persistence.
- Startup never submits a merely signed transaction, resumes an interrupted batch, or submits from a persisted UI receipt.
- After an app exit mid-submission, already-broadcast items reconcile through cardano-wallet pending state and transaction history; un-attempted items are absent from chain and mempool, and dApps may retry the call idempotently.
- Native operations acquire `TransactionsStore`'s shared wallet lease, recheck cancellation/ownership, perform authoritative construction and selection, request global consent, retain the lease during password/device retries and signing/submission, and release when execution settles. Hardware fee-preview CBOR is not authority: locked construction captures fresh CBOR, coin selection/change, network, and context for review/sign/submit.
- The broker acquires the same renderer queue lease before context and consent for `signTx`, `signTxs`, `submitTx`, and `submitTxs`. One CIP-103 call holds one lease through every attempted item. A queued operation never occupies global consent while waiting for another operation's wallet lease; other wallets remain independent.
- Cancellation/disposal prevents queued preparation and new execution but does not unlock an already authorized in-flight submission. Route-independent release uses captured identity; actual signing/submission settlement releases the queue. An outcome receipt may remain visible until **Done** without retaining the lease.
- Separate public dApp signing and submission calls acquire separate leases and consent. Released witnesses do not reserve external CBOR inputs indefinitely or guarantee ledger state cannot change after review.

### Collateral Management

#### Authority And Persistence

- Daedalus main owns the persisted collateral-preference record in a dedicated repository, following the same authority pattern as grants; renderer and guest never write it directly.
- The stored record is minimal: wallet, network genesis, target amount, preferred inputs, and schema version.
- Readiness (`checking`/`ready`/`preparing`/`in-use`/`will-be-spent`/`charged`/`stale`/`not-ready`) is derived at read time from cardano-wallet UTxO, history, and pending-submission state; no cardano-wallet schema change is required for collateral preference.
- Corruption of the preference record fails closed and surfaces a settings-repair path; wallet funds remain governed by ledger/cardano-wallet state.

#### Policy

Collateral is a persisted soft preference:

- It is not removed from total balance.
- It remains visible in CIP-30 `getUtxos` and `getBalance`.
- Normal coin selection is unchanged; ordinary sends may spend it like any other UTxO.
- Transaction review states when preferred collateral will be spent.
- Daedalus then adopts another candidate or offers preparation of a replacement.
- Clearing the preference requires no transaction.

#### Model

The projected read model is:

```ts
type CollateralPreference = {
  schemaVersion: number;
  walletId: string;
  networkGenesis: string;
  targetLovelace: string;
  preferredInputs: TxIn[];
  generation: number;
  state:
    | 'checking'
    | 'ready'
    | 'preparing'
    | 'in-use'
    | 'will-be-spent'
    | 'charged'
    | 'stale'
    | 'not-ready';
};
```

#### Candidate Rules

- Payment-key controlled.
- Pure ADA for candidates returned by CIP-30 `getCollateral`.
- Total value at least the requested amount.
- Count compatible with current `maxCollateralInputs`.
- Deterministically choose the smallest sufficient combination.
- Default target is 5 ADA, but a caller may request more and Daedalus adds no policy maximum.
- The deprecated `getCollateral` compatibility endpoint returns `null` when existing candidates cannot satisfy the requested valid `Coin`; it never prepares collateral automatically. Malformed CBOR or an invalid ledger `Coin` returns `APIError.InvalidRequest`.
- If preferred inputs no longer qualify, reconcile and choose another candidate.

#### Preparation

- Automatically adopt an existing suitable candidate without a chain transaction.
- If absent, show an explicit `Prepare collateral` action.
- Build a normal self-transfer creating a 5 ADA pure-ADA output.
- Compute current minimum output ADA and fee from protocol parameters.
- Require normal software password or hardware confirmation.
- Mark `preparing` through pending/confirmation.
- Record preference only after backend observation.
- Never silently sign or submit preparation.
- `prepare` requires a current Apps lease and returns a memory-only UUID operation bound to the originating wallet, genesis, and trusted document. Apps → Send still revokes the route lease; only tracking the exact submitted transaction and cancelling this operation remain authorized off-route, without a context query.
- Repeated tracking of the same transaction is idempotent; another transaction or stale/wrong-wallet/wrong-network token rejects. Pending outputs remain `preparing`; only a later authorized Apps snapshot can adopt the exact confirmed output. Cancellation does not cancel a network transaction or clear an unrelated persisted preference.
- Adoption, clear/repair, wallet removal/pruning, and trusted-document reload/crash invalidate operation authority and unregister its listener. Ordinary same-document navigation does not. Tokens are never persisted or exposed to the guest.

#### Transaction Validation

- Verify collateral-input existence and payment-key ownership.
- Verify collateral witness paths.
- Verify count against current protocol parameters.
- Verify minimum collateral `ceil(fee * collateralPercentage / 100)`.
- Verify `total_collateral` equality when present.
- Verify collateral return minimum ADA.
- Verify all non-ADA assets from token-bearing collateral are returned exactly.
- Require collateral return to an active-wallet-owned address as Daedalus policy.
- Show full input value as maximum risk when no valid return exists.
- Show declared charge and expected return when CIP-40 fields are valid.
- Model `isValid=true` and `isValid=false` outcomes separately.
- If a preferred input appears as an ordinary dApp input, show the readiness impact but do not prohibit user-approved signing.

#### Pending And Recovery

- Wallet-scoped submit records ordinary and collateral inputs in pending state.
- Valid script completion keeps collateral available and returns preference to `ready`.
- An invalid accepted script transaction leads to derived `charged` or `stale` state and starts replacement evaluation.
- Rollback restores preference when the UTxO reappears.
- A preferred UTxO may back more than one valid pending transaction under ledger rules, but conflict/conditional-risk state must be visible in batch and pending context.

### Renderer UX

#### Routes And Navigation

- Add `ROUTES.APPS.PAGE = '/apps/:id'`.
- Add global Apps navigation and exclude ineligible legacy wallets from selection.
- Keep catalog and collateral readiness bound to the route-selected wallet.
- Add `/settings/dapp-connections` for global grant inspection/revocation.
- Add diagnostics URL entry without placing the full URL in route/query persistence.

#### Global Approval Coordinator

- Mount at `App.tsx` level so route transitions cannot orphan requests.
- Main issues correlated request IDs.
- Queue concurrent requests rather than applying a connector concurrency rejection.
- Pending consent auto-rejects after five minutes without user interaction, using the canonical declined/refused error for the method; no other request timeout is introduced.
- Guest remains hidden while any sensitive request awaits decision or execution.
- Node stop, wallet change, navigation, close, or capability revocation rejects requests that have not crossed submission authorization. Already-authorized submissions continue without releasing a result to a stale guest.

Approval surfaces:

- Connection and read access.
- CIP-95 governance public-key disclosure.
- CIP-104 account-xpub disclosure.
- Single transaction signing.
- Batch transaction signing.
- Base/CIP-95 data signing.
- Single transaction submission.
- Batch transaction submission.
- Collateral preparation.
- Spending preferred collateral in a normal or dApp transaction.

#### Transaction Review

- Never use guest-provided summaries.
- Show origin, local catalog identity, wallet, network, and extensions.
- Show ordered inputs/outputs, ADA, assets, fees, mint/burn, metadata, certificates, withdrawals, deposits/refunds, scripts, datums, redeemers, required signers, governance, collateral, and auxiliary data.
- Show exact unsupported reason before consent rather than after device connection.
- Show raw CBOR/body hash as an advanced verification affordance.
- Refuse signability when semantic decoding is incomplete.
- Batch review shows dependencies and conflict flags.
- SignData review shows exact payload hex and safe decoded preview.

#### Collateral UX States

- `Checking`: node/wallet context is loading; keep the persistent panel hidden.
- `Ready`: suitable preferred collateral exists; keep the persistent panel hidden.
- `Not ready`: no candidate; show the panel and prepare action.
- `Preparing`: setup transaction awaiting confirmation or chain observation; show the panel and cancel action.
- `In use`: referenced by a pending script transaction; keep the persistent panel hidden.
- `Will be spent`: selected by ordinary coin selection; keep the persistent panel hidden because transaction review carries the warning.
- `Charged`: invalid accepted script consumed collateral; show the panel and replacement action.
- `Stale`: preferred outpoint is missing or rolled back pending reconciliation; show the panel and recovery actions.

#### Copy And Accessibility

- All messages ship in polished en-US and ja-JP.
- Explain that preferred catalog status is not endorsement.
- Explain that 5 ADA is a compatibility target, not protocol-mandated collateral.
- Explain maximum collateral risk when no CIP-40 return exists.
- Explain permanent privacy impact before CIP-104 disclosure.
- Explain governance correlation before CIP-95 key disclosure.
- Keyboard focus returns to the originating trusted control after approval.
- Hostile origin strings are rendered as escaped text only.

### Network And Sync Gates

- Provider metadata and network identity may be available from local configuration.
- Wallet read methods require a loaded responsive wallet and node connection.
- UTxO, collateral, transaction-context, signing, and submission require full `NetworkStatusStore.isSynced` readiness, including acceptable system time.
- Node disconnection during approval cancels the live request with a typed failure while retaining the persistent grant.
- Wallet restoration or nonresponding state prevents guest launch or method execution.
- Account/network change requires `enable()` again; no nonstandard change event is added.

### Observability And Privacy

The main-owned authoritative grant repository persists the canonical exact origin, wallet ID, network genesis, scopes, and catalog entry or Diagnostics launch kind needed to enforce and revoke a grant. A full Diagnostics URL is never persisted anywhere; only the canonical origin may persist in the grant repository. Grants remain until explicit disconnect/forget, wallet deletion or pruning, catalog identity removal/change, or fail-closed corruption repair; there is no separate time-based copy or cache.

Authoritative wallet history and pending-submission data follow the existing cardano-wallet retention rules. Main-owned collateral preference records remain until explicit clearing, wallet pruning, or reconciliation replaces their state. These authoritative stores use restrictive permissions and never enter observability channels.

Pilot-only `SUBMISSION-TRANSACTIONS` UI metadata is a separate, non-authoritative persistence category, not submission recovery authority. Version 1 records are wallet scoped within the existing network-namespaced store. `SubmissionTransactionRecord` contains `transactionId`, `state`, `createdAt`, `amount`, `fee`, optional `transferAmount` and `isSelfTransfer`, `amountIsKnown`, `hasCertificates`, direction `type`, `title`, optional destination `toAddress`, assets (`policyId`, `assetName`, `quantity`), and `dismissed`/`notified` flags. `TransactionsStore._limitSubmissionRecords` retains at most 100 records per wallet, prioritizing unresolved pending/unknown entries. This is display metadata, including addresses and assets where present, not merely transaction hashes.

These records cannot authorize, retry, replay, or prove confirmation, and startup never submits or resumes a batch from them. Backend observations determine confirmation/expiry; lookup failures leave uncertainty intact. No password, full transaction CBOR, staged witness, or full Diagnostics URL may be persisted in them. Ordinary mainnet/selfnode bypass their loading, reconciliation overlays, notifications, writes, and deletion, leaving existing pilot metadata untouched. This amendment records the later receipt/history implementation; task-803's historical no-additional-persistence statement is not the current receipt schema.

Allowed observability fields:

- Catalog dApp ID, never arbitrary origin.
- Method category, never payload.
- Payload byte length and item count only if existing telemetry policy permits.
- Result category and elapsed time.
- Device family/capability category without serial number.

Forbidden from observability (the bounded UI receipt schema above is not an observability channel):

- Full arbitrary Diagnostics URLs in logs, analytics, error text, crash reports, routes, or non-authoritative caches.
- Arbitrary Diagnostics origins or origin-to-wallet associations in logs, analytics, error text, crash reports, or non-authoritative caches.
- Addresses, UTxOs, transaction CBOR, body hashes, assets, metadata, DRep/stake public keys, account xpubs, COSE data, signatures, witnesses, passphrases, or hardware identifiers in logs, analytics, error text, or crash reports. Outside the explicitly listed UI receipt fields, these also remain forbidden in non-authoritative storage.
- Grant associations copied into logs, analytics, non-authoritative caches, or renderer/guest storage; writable collateral-preference copies outside the main-owned repository.

## Components Affected

### Main Process

- `source/main/index.ts`: early security hooks, broker lifecycle, route lease, shutdown.
- `source/main/windows/main.ts`: trusted-window navigation lock and sender authority.
- `source/main/webpack.config.js`: dedicated preload entry and development sandbox flags.
- `source/main/preloads/dapp.ts`: capability-limited guest bridge.
- `source/main/dapp/`: browser manager, session policy, URL policy, catalog, route lease.
- `source/main/cip30/`: registry, negotiation, dispatcher, session/grant/consent coordinators, collateral preference service, method handlers.
- `source/main/cardano/`: narrow dApp backend client/context service.
- `source/main/hardware/`: extracted arbitrary transaction/message hardware service.
- `source/main/ipc/`: authenticated trusted controls and explicit handler initialization.
- `source/main/cip103/`: batch context and sequential-overlay resolution.

### Shared Code

- `source/common/cip30/`: public wire types, errors, schemas, extension descriptors.
- `source/common/cardano/`: CBOR slicing, transaction model, values, witness sets, COSE verification.
- `source/common/ipc/dapp.ts`: internal broker/trusted-renderer contracts.
- `source/common/types/dapp.types.ts`: catalog, grant, capability, approval types.
- `source/common/types/cip103.types.ts`: batch contracts.
- `source/common/types/collateral.types.ts`: collateral preference/status contracts.
- `source/common/types/hardware-wallets.types.ts`: vendor-neutral exact signing/message contracts.
- `source/common/config/dappCatalog.ts`: bundled catalog.

### Renderer

- `source/renderer/app/routes-config.ts`, `Routes.tsx`: wallet-scoped dApp route and settings route.
- `source/renderer/app/components/wallet/navigation/WalletNavigation.tsx`: dApp navigation.
- `source/renderer/app/App.tsx`: global approval coordinator.
- `source/renderer/app/stores/DappStore.ts`: trusted catalog/browser/grant presentation state.
- `source/renderer/app/stores/Cip30ConsentStore.ts`: correlated approval presentation state.
- `source/renderer/app/stores/Cip103Store.ts`: batch orchestration/view state where renderer ownership remains required.
- `source/renderer/app/stores/WalletsStore.ts`: no-fallback route behavior, shared per-wallet send lock, wallet deletion cleanup.
- `source/renderer/app/stores/HardwareWalletsStore.ts`: delegation to new arbitrary-CBOR hardware service.
- `source/renderer/app/services/Cip30WalletService.ts`: trusted wallet execution seam.
- `source/renderer/app/components/dapp/`, `containers/dapp/`: catalog, approvals, batch, collateral, grant settings.
- `source/renderer/app/components/status/DaedalusDiagnostics.tsx`: arbitrary URL launch.
- `source/renderer/app/api/`: transaction context, full UTxO, witness sign, CIP-8, wallet-scoped submit wrappers.
- `source/renderer/app/i18n/`: en-US and ja-JP messages.

### Backend And Packaging

- Sibling `../cardano-wallet`: API, wallet core, Shelley transaction, derivation/discovery, network layer, local-state-query, pending-submission, and SQLite state modules.
- `flake.nix`, `flake.lock`: pin the reviewed backend revision.
- `nix/internal/x86_64-linux.nix`: sandbox-safe `.deb`/`.rpm`/`.pkg.tar.zst` launchers and package outputs.
- Native Linux packaging (independently proven SUID or userns route, mandatory Ubuntu AppArmor/Fedora 43 SELinux, exact Arch/Omarchy userns-only identity, desktop entries, update path).
- Linux release tooling: distinct `.deb`/`.rpm`/`.pkg.tar.zst` artifacts, package-manager upgrades, and non-destructive migration from retired portable `.bin` installations.
- Windows packaging source-map/output cleanup for the added preload where applicable.

## Implementation Strategy

### Phase 0: Contracts And Threat Model

- Freeze public CIP-30/8/95/103/104/142 contracts and error shapes.
- Record golden extracts and fixtures for every standards contract used by implementation.
- Resolve CIP-104 wire interoperability before advertising it.
- Define supported era and device capability matrices.
- Document hostile-renderer threat model and accepted availability exclusion.
- Define backend API version/capability handshake.
- Define feature flags, proposed-extension policy, and release gates.

### Phase 1: Electron And IPC Security Foundation

- Prove and implement Linux `.deb`/`.rpm` packaging with independently proven SUID or userns Chromium containment, AppArmor on Ubuntu, and SELinux on Fedora 43; remove default sandbox-disabling launch flags and retire the portable `.bin`.
- Lock trusted main navigation and popup/external URL handling.
- Sender/frame-scope all privileged IPC.
- Build the dedicated guest preload and guest manager only after privileged IPC migration, behind a disabled feature flag, with non-HTTPS/WSS transport stacks disabled.
- Add hostile packaged-Electron tests before wallet API exposure.

### Phase 2: Backend Foundations

- Add full-ledger transaction context and full UTxO CBOR.
- Add wallet ownership/path and current protocol/governance state.
- Add verified VKey-only Daedalus single/batch results with current-request
  parent context, using validated full-transaction differencing or a justified
  backend witness-only replacement.
- Add exact CIP-8 software signing.
- Add CIP-105 DRep derivation and stake-key registration classification.
- Add wallet-scoped pending submission.
- Accumulate backend work as reviewable commits in `../cardano-wallet`; task-209 owns backend integration, migration/rollback tests, aggregate activation, and the exact Daedalus pin update. Upstream submission is deferred until the complete feature is ready.

Task-209 completed against exact `cardano-wallet` commit
`0cbd4618f5b3ac76bcee52c57a7cd6067a87408e`. It briefly opened
`cardano-wallet#5398`, then closed it under the user-directed 2026-08-25
sequencing decision; final upstream submission remains deferred. The aggregate
Conway capability document is active. Task-806 independently audited the
backend boundary, remediated dApp API detail logging, and advanced the Daedalus
pin to `bc9b5b9c62cbf526a4806857f7692c3c9d2d2f5e`. Strict clients validate every
success and endpoint-specific fixed error, reject incomplete, old, wrong-source,
or wrong-network capability documents, and send octet streams using one exact
byte/`Content-Length` contract. Focused unit, plain HTTP, fresh-certificate
mutual-TLS, Swagger, TypeScript/Jest, and Nix evidence remains recorded by the
owning tasks. The external audit source-reviewed task-208's V6 migration,
backup, rollback, replay, and redaction implementation; a retained focused
migration/old-pin recovery artifact remains a low task-807 release-evidence gap.

Task-201 has a final local review candidate at `cardano-wallet`
`3ca15553f96587f1f96688185165b2ede00e30b0` with published decoder
`44e0a32300ec6d6d03b7578b97b8374820802ba1`. Focused HTTP/mTLS success and
controlled acquisition failure, live datum/inline-datum/reference-script fidelity, rollback compatibility, cross-language fixtures,
and temporary Daedalus builds pass. Capability publication and the tracked pin
remain unchanged; task-209 still owns consolidated review, activation, and pinning.

Task-202 has a final reviewed local candidate at `cardano-wallet`
`e60b8a66cad9121e54656c76e03a3785099b9215`. It adds backend-owned payment/stake/
policy paths, transaction-scoped required-proof inventory with existing-VKey and
native/mint necessity, reference-input script authority, and exact sequential
dependency/conflict analysis for valid Conway requests. Focused proof/error/privacy/
Swagger checks, authenticated mTLS ownership/proof/reference-policy/VKey/overlay/
rejection coverage, old-pin no-schema evidence,
cross-language fixture SHA-256
`2e13fc87934f7bd4cb66b7ba025387283562ad1bec7ce64f048d0d88e3ffb6f4` pass. Temporary
Daedalus bridge/mainnet builds passed for the preceding candidate; exact follow-up
reruns are blocked by a missing Nix-store package index. The capability and tracked pin remain
unchanged; this is not production activation, and task-209 retains consolidated
upstream review and pin ownership.

### Phase 3: Shared Cardano And Extension Engine

- Build exact CBOR span extraction and semantic transaction model.
- Build witness extraction/verification and COSE serialization/verification.
- Build extension registry, schemas, negotiation, and error envelopes.
- Build sequential-overlay conflict detection and the collateral outcome model.
- Run differential ledger and fuzz tests before signability is enabled.

### Phase 4: Browser, Grants, Read API, And Collateral UX

- Add wallet route, catalog, diagnostics launch, and browser lifecycle.
- Add route lease and main-owned grant repository.
- Add the main-owned correlated approval coordinator before connection or key-disclosure grants are exposed.
- Implement and test independent global, preferred-catalog, Diagnostics, CIP-104, and CIP-142 launcher-configuration switches before the audited baseline is frozen.
- Implement base read API and CIP-142.
- Implement CIP-95 public key getters.
- Implement gated CIP-104 after its interoperability gate.
- Add dApp connection settings and collateral preference/preparation UX.
- Keep production launch disabled until signing and audit phases complete.

### Phase 5: Software Signing And Submission

- Reuse the phase-4 global trusted approval coordinator for every signing and submission surface.
- Add exact transaction/data/submission review.
- Add software base/CIP-95 `signTx` and `signData`.
- Add wallet-scoped submission and per-wallet native-send coordination.
- Verify all public typed errors and privacy invariants.

### Phase 6: Hardware Signing

- Apply the frozen static Ledger JS recommendation.
- Extract hardware service and add vendor-neutral arbitrary-CBOR adapters.
- Add exact transaction hash/witness verification.
- Add base and DRep CIP-8 hardware adapters and route them publicly with exact certified-row capability evidence behind a packaged default-disabled activation value.
- Add cancellation and late-result suppression.
- Complete the task-705 mocked/emulator batch queue before task-607 certifies the scoped production-Ledger-8 Nano X/app-7 physical single/batch cases; defer the remaining model/app/firmware matrix to non-blocking tail task-906.

### Phase 7: CIP-103

- Add ordered preflight and immutable context capture.
- Add sequential-overlay resolution and conflict-flagged review.
- Add all-or-nothing software/hardware witness staging.
- Add idempotent retry through cardano-wallet pending-submission state.
- Add normative attempt-all submission and mixed-array rejection.
- Task-708 atomically enabled CIP-103 registry availability, provider `supportedExtensions`, advertisement, negotiation, namespace construction, `signTxs`, and `submitTxs` after implementation, certification, and conformance gates passed.

### Phase 8: Hardening And Audit

- Complete packaged hostile-renderer suite.
- Complete single-transaction ledger/parser/COSE differential and fuzz coverage in task-800; task-708 owns CIP-103 dependency/conflict graph coverage.
- Complete extension conformance, interoperability, and remaining physical hardware evidence before review; task-803 completed the privacy gate.
- Perform internal security review.
- Perform independent external audit and remediation.
- Confirm current Electron/Chromium security posture.
- Record the audited source commit, dependency locks, backend pins, package hashes, catalog contents, and launcher-configuration variants as the release-candidate baseline.
- Any material code, dependency, packaging, protocol-policy, catalog-origin/resource, or security-boundary change after that baseline reruns affected tests and security review before rollout can continue.

### Phase 9: Rollout

- Ship disabled internal builds first.
- Run the explicitly operator-directed Liqwid mainnet/Ledger pilot under its separate internal package identity; this task-901 exception replaces the original preprod/preview pilot scope without authorizing production activation.
- Reuse the existing software conformance and exact Ledger physical-certification gates while recording the live Liqwid base CIP-30 result; keep CIP-104 and CIP-142 disabled in the pilot launcher.
- Task-901 closes its bounded internal-pilot scope with the existing operator-reported mainnet flows plus automated kill-switch and pending-submission recovery exercises; task-903-a still requires installed restart/restore and final-package physical retesting before producing rollout artifacts.
- Compare every pilot/release-QA change against the audited baseline and rerun affected automated, packaged, hardware, internal-review, and external-audit gates before mainnet enablement.
- Task 903-a produces the final reviewed source commit, catalog contents, and exact packaged launcher-configuration variants for curated-mainnet and later Diagnostics rollout. Tasks 904 and 905 deploy only those reviewed artifacts through the normal release process.
- Any change required during tasks 904 or 905 returns to task 903-a change control and affected security review before activation continues.
- Enable curated mainnet catalog only after audit closure.
- Enable arbitrary diagnostics launch last.
- Preserve a launcher-config kill switch that prevents launch without deleting grants or interfering with pending-submission reconciliation. Applying it through a normal update/restart also tears down any guest from the prior process.
- Operate, disable, and recover the released feature through the [dApp browser recovery runbook](../../../.specify/ops/dapp-browser-cip30-recovery-runbook.md). The Release Owner owns packaged policy and restore decisions; the Catalog Steward proposes catalog changes; the Security Owner approves origin/resource changes and emergency disposition; Backend and Device Compatibility Owners own their respective recovery evidence.

## Testing Strategy

### Shared Unit And Property Tests

- Strict schema validation and extension composition.
- Origin canonicalization, route lease, grant matching, and revocation.
- CBOR span extraction, body hashing, duplicate/trailing data, era fields, and set tags.
- Auxiliary-data, script-data, datum, native/Plutus/reference-script, and existing-witness commitment verification against exact body bytes.
- Value/address/UTxO serialization and pagination.
- Transaction semantic summaries for every supported field.
- CIP-8 COSE golden vectors and credential ownership.
- CIP-95 derivation, key encoding, stake registration classification, and deprecated certificates.
- CIP-104 exact encoding fixture when interoperability succeeds, or explicit namespace-omission fixtures when the gate concludes disabled.
- CIP-103 ordered dependencies, conflicts with earlier items, duplicates, invalid transactions, collateral, and references.
- Witness-set delta, merge, deduplication, and signature verification.
- Collateral preference selection, ordinary-spend reconciliation, replacement, CIP-40 validation, and rollback.
- Pending-submission reconciliation and idempotent replay.

### Backend Tests

- Full UTxO CBOR across datum/reference-script output forms.
- Context consistency at the review snapshot, including rollback fixtures; later chain changes do not trigger re-review.
- Foreign/script input resolution.
- Backend pending-submission overlay and current-batch parent-output derivation.
- Software witness-only signing and all-or-nothing batch response.
- `partialSign` completeness, native-script satisfaction, and the canonical empty partial witness-set result when no wallet key applies.
- Collateral-only signer path.
- CIP-8 payment/stake/DRep signing.
- Stake-key registration/pending classification.
- DRep certificate/vote signing.
- Wallet-scoped submit crash windows and pending persistence.
- Signing can complete from the approved snapshot after an input is spent; later node submission returns the normal failure.

### Main/Electron Tests

- Exact guest web preferences.
- Nonpersistent session and cleanup.
- Permission/device/download/popup/navigation/certificate denial.
- WebRTC/data channels, STUN/TURN, WebTransport, QUIC, and non-proxied network paths remain unavailable in release-equivalent guests.
- Wrong sender, subframe, null frame, stale generation, wrong origin, wrong route epoch, and wrong wallet rejection.
- Navigation/approval/execution/close races.
- Existing privileged IPC cannot be invoked by guest.
- Generic external URLs cannot reach shell without trusted HTTPS approval.
- Guest cannot access Node, raw IPC, TLS configuration, filesystem, electron-store, or hardware channels.
- Installed Linux `.deb`, `.rpm`, and `.pkg.tar.zst` packages prove OS sandboxing on the exact guest renderer.

### Renderer/Jest/Storybook

- Catalog loaded/empty/network-incompatible states.
- Preferred versus diagnostics-origin connection review.
- Base, CIP-95, and CIP-104 disclosure consent.
- Transaction review for payments, multi-assets, mint/burn, scripts, governance, metadata, collateral, and unknown-field rejection.
- Batch linear chains, conflict flags, per-item effects, and hardware progress.
- Grant settings and revocation.
- Collateral checking/ready/not-ready/preparing/in-use/will-be-spent/charged/stale states.
- Offline, syncing, account change, wallet deletion, and guest crash states.
- en-US/ja-JP and all supported themes.

### Cucumber

- Open wallet-scoped catalog and launch preferred dApp.
- Launch arbitrary diagnostics dApp.
- Enable, persist, reuse, and forget read grant.
- Active wallet route change disconnects the guest.
- Base read API on supported networks.
- Software signTx/signData/submitTx.
- CIP-95 getters, DRep signData, governance transaction signing.
- Collateral preparation and ordinary-spend warning.
- Ledger/Trezor mocked signing and cancellation.
- CIP-103 linear dependency chain, conflict flags, user decline, partial submission, and mixed rejection.
- Restart reconciliation and idempotent retry.

### Hardware Certification

- Ledger supported models with certified Cardano app v7/v8 combinations.
- Trezor Model T and supported Safe/Core firmware combinations.
- Trezor One base transaction support and explicit `signData` rejection.
- Every supported transaction field and every fail-closed unsupported field.
- Base and DRep CIP-8 payload forms and boundaries.
- Device rejection, disconnect, app-not-open, wrong app, transport failure, and cancellation.
- Body-hash equality and witness public-key/signature verification.

### Interoperability

- CIP-30 conformance test dApp.
- CIP-95 behavior against Lace/Yoroi/Cardano JS SDK expectations.
- CIP-103 invocation/rejection behavior against Eternl/Typhon/Lucid-compatible clients where available.
- CIP-104 encoding against a listed implementor before enablement; inability to prove it produces a tested disabled outcome rather than blocking unrelated capabilities.
- CIP-142 network magic on mainnet, preprod, preview, and a custom network fixture.

### Quality Commands

- `yarn compile`
- `yarn lint`
- `yarn prettier:check`
- `yarn test:jest`
- `yarn test:unit`
- `yarn test:e2e`
- `yarn storybook:build`
- `yarn i18n:manage`
- `yarn test:hardware-wallets`

## Security Review Gates

Release remains blocked until:

1. Existing privileged IPC is sender/frame authenticated.
2. Trusted main navigation is locked.
3. Guest is proven OS-sandboxed in every supported packaged Linux `.deb`, `.rpm`, and `.pkg.tar.zst` row and in the protected Windows x64 NSIS installation.
4. Initial and subsequent HTTPS/WSS destinations are connection-bound, and all unaudited bypass transports remain disabled.
5. Full transaction context and exact semantic review are available.
6. Unknown/unsupported transaction fields and mismatched body-to-witness/auxiliary commitments fail closed.
7. Software and hardware signers prove exact body-hash equality.
8. CIP-8 and witness outputs are locally verified.
9. Backend pending-submission crash windows and idempotent replay are fault-tested.
10. Logs, analytics, and grants pass privacy inspection.
11. Physical hardware compatibility matrix is complete.
12. Internal security review has no unresolved critical/high findings.
13. External audit has no unresolved critical/high findings.
14. Current Electron/Chromium release has no unaddressed critical security update.
15. The exact release-candidate source/dependency/backend/package/catalog baseline is recorded.
16. No material post-audit or pilot change remains outside affected retesting and security re-review.

Task-805 closed internal gate 12 and task-806 closed external gate 13 on 2026-08-31 after remediation and independent re-review found no open critical/high finding. Task-111 closed the native Arch/Omarchy package and adversarial-certification scope on 2026-09-02. This does not close physical hardware gate 11 or downstream gates 14-16; task-807 still owns current dependency/CVE review, exact release-candidate source/package/catalog identities, all remaining platform/package evidence, the retained V6 migration evidence gap, and the frozen Trezor runtime-tree identity.

## Rollout / Migration / Rollback

### Feature Flags

- Global dApp browser kill switch.
- Preferred catalog enable switch.
- Diagnostics arbitrary URL switch.
- CIP-104 proposed-extension switch.
- CIP-142 proposed-extension switch.
- Per-catalog-entry network policy.

All switches are main-owned launcher-configuration inputs implemented and tested before the audited release-candidate baseline. They are packaged and changed only through the normal reviewed release process; there is no remote runtime-policy service. Disabled launch modes reject new guests, and disabled proposed extensions are omitted from negotiation. The rollout manifest records the exact package/configuration variants used at each stage.

The global, preferred-catalog, Diagnostics, CIP-104, and CIP-142 controls are independent policy inputs. Global remains the master launch gate; disabled proposed extensions are omitted from metadata, negotiation, and namespace properties, and no extension switch bypasses launch, sandbox, route, grant, or consent gates. Exact baseline values, ownership, catalog governance, and response procedures are fixed by the [dApp browser recovery runbook](../../../.specify/ops/dapp-browser-cip30-recovery-runbook.md).

### Migrations

- Main-owned dApp grant and collateral-preference schema.
- cardano-wallet schema for any pending-submission additions.
- Hardware account/path capability metadata where required.

All migrations must be versioned, atomic, and fail closed. Wallet funds remain governed by ledger/cardano-wallet state; connector metadata corruption must disable the feature rather than mutate wallet state silently.

### Rollback

- Disable new guest launch through launcher config.
- Destroy any live guest and revoke in-memory capabilities.
- Preserve grants for a later fixed release unless the catalog entry was removed or the grant schema changed.
- Rely on cardano-wallet pending-submission state for submission reconciliation.
- Continue reconciling collateral preference against wallet state even while browser launch is disabled.
- Revert a backend pin only when its database/API migration is backward-compatible or a separate rollback migration exists.
- Do not fall back to unsandboxed guest launch, legacy IPC, incomplete transaction review, proxy submission, or reconstructed hardware bodies.

The [dApp browser recovery runbook](../../../.specify/ops/dapp-browser-cip30-recovery-runbook.md) defines the evidence-preserving disable/restore sequence and incident procedures for sandbox failure, backend incompatibility, device regression, ambiguous submission state, catalog removal, guest teardown, and grant invalidation.

## Risks And Mitigations

| Risk | Mitigation |
|---|---|
| Remote content reaches existing privileged IPC | Authenticate every existing handler and keep guest on a separate scoped gateway. |
| Public dApp hostname resolves or rebinds to a private destination | Enforce IP-literal and connection-bound DNS destination policy for initial and subsequent HTTPS/WSS connections; disable Diagnostics launch if its initial destination cannot be proven. |
| Guest bypasses HTTPS/WSS policy through another Chromium transport | Disable WebRTC/data channels, STUN/TURN, WebTransport, QUIC, and non-proxied transports; any future compatibility exception requires evidence and equivalent enforcement. |
| Linux guest is only renderer-sandboxed, not OS-sandboxed | Ship `.deb`/`.rpm` with independently proven SUID or userns containment plus required Ubuntu AppArmor/Fedora SELinux policy, remove global flags, prove packaged sandboxing, and fail the feature closed otherwise. |
| Portable `.bin` cannot privilege chrome-sandbox | Rejected: system packages only (research 06). |
| Approval summary differs from signed bytes | Main retains immutable bytes; shared exact parser; signer hash and result verification. |
| DApp changes outer `isValid` after signing | Show maximum collateral risk at signing; separately review exact submission envelope. |
| cardano-wallet UTxO loses datum/reference script | Query full ledger outputs at a coherent chain point. |
| Batch child spends unsubmitted parent | Backend derives and validates earlier outputs from exact parent bodies. |
| Conflicting batch items produce misleading totals | Show per-item effects and conflict flags; never aggregate conflicting items. |
| Hardware silently omits unsupported field | Complete semantic recognition plus fail-closed vendor mapping and hash equality. |
| CIP-95 public keys correlate governance identity | Elevated extension consent and separately revocable scopes. |
| CIP-104 xpub permanently exposes account history | Explicit high-risk consent, no logging/telemetry, and interoperability gate. |
| CIP-104 encoding is ambiguous | Do not advertise until a golden interoperability vector is locked. |
| Preferred collateral is spent by an ordinary send | Review warning, automatic re-evaluation, explicit preparation if needed. |
| Collateral return diverts wallet assets | Require wallet-owned return address and exact token/value validation. |
| Proxy submission loses pending locks | Use wallet-scoped submission and persist intent/pending context before broadcast. |
| Crash exposes partial batch witnesses | Stage only in memory and persist no signing witnesses. |
| App exit mid-batch leaves later items unattempted | cardano-wallet pending state reconciles; exact replays return existing hashes; dApps may retry. |
| Catalog entry changes origin/resources | Bundled catalog update invalidates that entry's grants. |
| Proposed extension changes upstream | Policy gate, conformance fixtures, and explicit status labeling. |
| Existing trusted renderer remains privileged | Lock its navigation and IPC; track full sandbox migration as separate architecture work. |

## Accepted Risks

- The existing trusted main renderer remains Node-enabled and not context-isolated.
- A Cardano VKey signature cannot bind outer `isValid`; a hostile dApp can reuse a released witness outside Daedalus.
- Chain state may change after review; Daedalus does not prompt again, and the node may reject the transaction at submission.
- Ledger and Trezor do not provide equal current-era transaction coverage; unsupported requests fail.
- CIP-104 and CIP-142 are Proposed and may change.
- An app exit during a batch submission may leave later items unattempted; recovery relies on cardano-wallet pending-submission state and idempotent retry.
- Preferred collateral is not guaranteed to remain available because the chosen policy permits ordinary last-resort spending.
- Platform, browser, backend, and device intrinsic limits may still reject requests that are within Daedalus's documented product limits.

## Evidence Gates And Open Questions

- Linux package evidence gate completed: task-005-a froze the contract/matrix and task-005-b proved the installed `.deb`/`.rpm` user-namespace containment plus AppArmor/SELinux strategy across every supported row, with fail-closed restricted cases and rollback. Historical task-005 retains the cancelled portable spike and portable `.bin` remains rejected. Material package, probe, Electron/Chromium, host-policy, or matrix changes trigger revalidation.
- Connection-level egress evidence gate completed: task-106-a routes every guest HTTPS/WSS connection through a per-session fixed CONNECT proxy, validates each fresh DNS answer or IP literal with `ipaddr.js` 2.3.0, and opens outbound sockets only to the selected numeric public address. Focused rebinding, forbidden-range, allowlist-override, fail-closed setup, and real Electron HTTPS/WSS tests passed with zero private-target connections. Chromium PNA is defense in depth only; proxy unavailability rejects launch, and production guest/Diagnostics launch remains independently disabled.
- Determine whether `@cardano-sdk/core@0.41.4` fully decodes all target-era fields; upgrade only if fixture evidence requires it.
- Confirm exact raw-body and output-span handling for every accepted transaction encoding.
- Record consolidated upstream maintainer review of the complete task-200-through-task-208 cardano-wallet API range in task-209; upstream acceptance remains the default path before activation and pinning.
- Confirm volatile-ledger and local-pending snapshot consistency at one chain point.
- Validate Ledger JS 8.x transaction and message behavior before changing the pin.
- Complete physical Ledger/Trezor firmware/model coverage.
- The sole current preferred dApp, Liqwid mainnet, retains its task-902-verified exact resource allowlist; every future catalog entry or resource change still requires task-903-a change control and fresh compatibility/security evidence.
- Confirm whether production diagnostics should allow public HTTPS IP literals; default policy should reject them until reviewed.
- Confirm the exact supported-era window, including Dijkstra-era readiness, before release claims.

## References

- Companion tasks: [dapp-browser-cip30-tasks.json](dapp-browser-cip30-tasks.json)
- CIP-30: https://cips.cardano.org/cip/CIP-0030
- CIP-8: https://cips.cardano.org/cip/CIP-0008
- CIP-95: https://cips.cardano.org/cip/CIP-0095
- CIP-103: https://cips.cardano.org/cip/CIP-0103
- CIP-104: https://cips.cardano.org/cip/CIP-0104
- CIP-142: https://cips.cardano.org/cip/CIP-0142
- CIP-40: https://cips.cardano.org/cip/CIP-0040
- Electron security checklist: https://www.electronjs.org/docs/latest/tutorial/security

---

**Status:** Draft
**Date:** 2026-08-08
**Author:** OpenCode
