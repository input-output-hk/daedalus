# Daedalus Constitution

## Purpose and authority

Daedalus is a Cardano full-node desktop wallet. Protecting people's funds,
wallet state, privacy and ability to recover comes before convenience. This
constitution turns established project agreements into checks for Spec Kit
specifications, plans, tasks, implementation and review.

Current explicit user instructions take precedence. Read [AGENTS.md](../../AGENTS.md),
the [documentation index](../readme.md), and the relevant domain guidance.
Detailed designs and reviewed contracts remain authoritative for their domain;
this document does not activate unfinished features or freeze dependency versions.

## Core principles

### I. Specify and preserve decisions before implementing

- New projects and features MUST have a specification, implementation plan and
  actionable tasks before implementation. Use native Spec Kit artifacts in
  `specs/<number>-<name>/`; honor requests for only one stage.
- Reuse completed work and reviewed decisions. Read relevant prior plans before
  changing an established design; do not regenerate a completed stage or discard
  a detailed task graph for a generic checklist.
- Specs MUST state user outcomes, scope, edge cases and testable acceptance.
  Plans MUST identify affected processes, IPC/API/data boundaries, security,
  migration, rollback and verification. Tasks MUST retain dependencies and
  acceptance evidence. Mark work complete only when its acceptance is met.
- Imported work in `specs/legacy/` retains its IDs, statuses and task graphs.
  Before resuming it, explicitly choose its source artifacts and reconcile them
  with this constitution; any native adoption MUST map old tasks to new tasks
  without losing unresolved gates. Do not infer completion from an old index.

### II. Japanese translation belongs to human translators

- Japanese copy MUST be translated by a human translator. LLMs MUST NOT generate,
  revise, polish or certify Japanese translations. This includes UI catalogs,
  release notes and other Japanese product copy.
- Until a human translation is supplied, new or semantically changed Japanese
  entries MUST contain `!!!` immediately followed by the current English text,
  e.g. `!!!Connect your hardware wallet`. For a changed English meaning, replace
  the now-stale Japanese value with the marked current English; do not leave it
  looking translated. Preserve unrelated, still-valid human translations.
- Agents MAY insert explicitly supplied human translations verbatim and check
  keys, ICU placeholders, markup and JSON mechanically. If supplied copy needs a
  language change, return that change to the translator; do not improvise it.
- Source `defaultMessage` values retain the established `!!!English text`
  convention. English locale copy may be finalized in English; the Japanese
  marker MUST remain until the translator's version is available. Extraction
  or catalog checks passing MUST NOT be reported as translation completion.
- Every new message MUST use a stable, unique ID and explain context and runtime
  variables for the translator. Preserve ICU placeholders across locales. Track
  pending translation work explicitly in tasks and release readiness evidence;
  never remove `!!!` merely to make a catalog look finished.

### III. Preserve custody, consent and full-node trust

- Preserve local Cardano validation, network identity and the documented
  cardano-node/cardano-wallet/watchdog responsibilities. Experimental backends
  require explicit selection and compatibility evidence; API compatibility
  alone MUST NOT be treated as database-format compatibility.
- Private keys for hardware wallets MUST remain on the physical device. Signing
  requires the normal trusted confirmation flow; no automatic signing, submission
  or consent expansion. Device support claims MUST identify model, app/firmware,
  operation and real-device evidence. SDK compatibility or mocks alone do not
  establish physical certification.
- Never commit real secrets, recovery phrases, private keys, credentials or
  personally identifying diagnostic material. Use clearly synthetic or published
  test vectors. Logs and exported diagnostics MUST minimize sensitive data and
  MUST NOT expose signing material or authenticated transport credentials.

### IV. Keep process and privilege boundaries explicit

- Preserve the Electron main/renderer split, typed shared IPC contracts and
  domain store ownership. Update contracts, handlers and clients together.
- Privileged IPC MUST authenticate the exact authorized sender and frame and
  validate inputs at the authority boundary. Keep ingress accounted for in the
  existing IPC manifest and tests; correlate replies to the calling request and
  handle teardown/cancellation. Renderer assertions alone are insufficient.
- Remote dApps are hostile. They MUST NOT share the privileged legacy renderer,
  broad preload, raw Electron APIs or wallet IPC. Preserve the reviewed main-owned
  broker, isolated guest/session, exact origin/document/route/wallet/network
  binding, consent, revocation and immutable signing-data boundaries.
- Preserve mutual TLS and existing transport authentication. Do not disable
  sandboxing, certificate validation or package-identity checks to make a test or
  integration work. Production capability gates remain fail-closed until their
  independently required evidence and reviewed activation are present.

### V. Protect wallet state and recover safely

- Identify the exact network, application profile and data owner before any
  storage operation. Preserve existing wallet databases, custom data paths,
  external drives and symlink topology. Never infer permission to wipe wallet
  state from permission to repair chain data or reinstall the application.
- Plans touching chain storage, Mithril, repair or migration MUST define atomic
  ownership, locking, interruption/cancellation, disk-space and cross-device
  behavior, rollback and recovery. Validate paths and intended deletion scope
  before destructive operations; surface recovery choices clearly to users.
- Process lifecycle changes MUST cover bounded shutdown, restart and cleanup of
  descendants and streams. After a stop command to a Tokio child using stdin,
  close the write end so EOF can unblock shutdown. A retry MUST wait for the
  previous operation to release ownership; never offer success or safe retry
  while the underlying mutation is still running.

### VI. Build with the pinned Nix toolchain

- Use the project Nix development shell for application tools and checks. Use a
  temporary Nix environment for missing tools when the project shell does not
  provide them; do not install global tools or default to pip/uv pip.
- Preserve reproducible dependency pins and lockfiles. Dependency changes MUST
  examine runtime, bundler, native-addon, installer and platform compatibility,
  rather than treating a type-check pass as sufficient evidence.
- Never enumerate or crawl `/nix/store`, including recursive listings, globbing
  and file searches. Resolve a specific output with Nix, then read exact needed
  files. Inspect available local source before seeking external source; use the
  agentic-nix workflow when external source investigation is needed.
- Prefer Rust for maintained, reusable tooling. Recurring agent tooling belongs
  in agentix with a spec and proper implementation; do not create a parallel
  helper framework here or guess an unavailable source path. Existing upstream
  Spec Kit Bash helpers remain Bash. Custom/adapted Python requires the agreed
  dependency-aware Nix shebang and executable direct invocation.

### VII. Validate the boundary that actually changed

- Use meaningful verification of changed behavior and integration contracts.
  Distinguish source inspection, synthetic fixtures, mocks, live integration,
  physical-device testing and installed-artifact evidence. Cite reproducible
  commands, results and artifacts; label unknowns and unverified claims.
- Run treefmt through the project Nix environment before any requested commit.
  JavaScript/TypeScript changes require TypeScript compile and Jest; Rust-only
  changes require treefmt and Clippy without unrelated JavaScript checks.
  Add affected Cucumber, Storybook, integration or platform checks where needed.
  Documentation-only changes require navigation/content checks, not new runtime
  tests that simply mirror prose.
- Required and nonrequired Hydra success for the relevant revision can supply
  build evidence; do not demand redundant local builds from contributors. A
  required aggregate alone MUST NOT be treated as proof installers work. For
  dependency/bundling changes, inspect the relevant actual installer job or build.
- A fake adapter, archive parser or unit test MUST NOT substitute for installation,
  Gatekeeper, sandbox, signing or device evidence when that boundary is affected.
- When an approach or test fails, explain the failure and ask before implementing
  a different approach. Do not silently weaken tests, security gates or acceptance.

### VIII. Make product states honest and representative

- Follow established React/MobX, SCSS-module, theme-token and react-intl patterns.
  Keep business state in its domain store and side effects at the correct process
  boundary. Avoid unrelated framework rewrites or broad refactors.
- UI work MUST cover loading, empty, partial, error, rejection, cancellation,
  reconnect and recovery states as applicable, with actionable, accurate copy.
  Display chain/backend-confirmed state as confirmed; do not present intent or
  a submitted transaction as on-chain confirmation.
- Storybook populations MUST come from shared seeded domain generators with
  measured distributions where available. Use production selectors, sorting and
  filtering functions; include long/non-Latin names, missing data and boundary
  values. A hand-picked happy-path list does not establish production UX quality.
- Verify changed UI across relevant themes, English, marked untranslated Japanese,
  keyboard/accessibility behavior and representative data sizes. Human Japanese
  translation remains a separate obligation under principle II.

### IX. Preserve release provenance and platform contracts

- Release/packaging changes MUST preserve artifact identity, product/network
  selection, update-channel contracts and provenance through fetch, signing,
  packaging and publication. Use the existing Rust DRT tooling and the designated
  worktree for release tooling; keep planned future architecture separate from
  shipped behavior.
- Linux system-package lifecycle MUST NOT mutate wallet data. Installation and
  upgrade remain manual package-manager operations while Daedalus is stopped;
  the app MUST NOT execute downloaded package bytes or escalate privileges.
  Preserve the reviewed package identity and sandbox certification gates for
  dApps. Developer/Nix or uncertified packages MUST NOT acquire production dApp
  authority merely because the application runs.
- Plans affecting releases MUST specify rollout, rollback, supported-platform
  evidence and residual manual work. Building an artifact does not authorize
  signing, notarization submission, upload, publication or production activation.

### X. Keep work isolated and external actions deliberate

- Preserve unrelated user changes and work in the established bare-plus-sibling
  worktree layout. Before numbered allocation inspect worktrees, all branches,
  existing specs and known abandoned numbers, then use max+1. Never reuse an
  abandoned number. Verify the absolute host path immediately after creation.
- Keep changes scoped and reviewable. Do not silently commit, push, approve,
  merge or publish. Show GitHub review assessments before submission and wait
  for authorization; once authorized, submit without repeatedly asking. Switching
  a blocked review API call to the agreed `gh pr review` is routine execution.
- Preserve commit history when an authorized merge is requested; do not squash
  unless explicitly asked. Use the project's Conventional Commit format for
  requested commits. Do not append unsolicited push instructions to reports.
- Task parallelism markers do not authorize spawning agents. When delegation is
  authorized, inherit session model and quality settings unless directed otherwise.

### XI. Preserve evidence, history and responsible disclosure

- Update existing focused documentation and its index rather than accumulating
  duplicate rules. Keep specifications, tasks and actual implementation status
  synchronized; preserve unresolved work and explain deviations.
- Status/progress/execution logs are append-only. Read the last entry, then append
  dated updates at the end of the existing section. Never reorder, rewrite or
  delete prior entries; correct mistakes with a new entry. Preserve same-day
  append order. Relocation MUST preserve those sections byte for byte and supply
  a path map for old references.
- Record out-of-scope non-sensitive findings without silently expanding the task.
  This repository is public: unfixed exploit surfaces in shipped code MUST be
  raised privately, not written here or indexed with revealing pointers. Never
  copy private memory archives or transcripts into repository documentation.

## Required constitution check

Every implementation plan MUST mark each of the following **pass**, **not
applicable with reason**, or **exception requiring an explicit decision**, before
research/design and again after design:

1. Scope, existing decisions, stage artifacts and task dependencies (I).
2. English copy, human Japanese ownership, `!!!` markers and placeholders (II).
3. Custody, consent, secrets, exact IPC/remote-content authority and mTLS (III–IV).
4. Wallet/network data safety, cancellation, process ownership and recovery (V).
5. Nix/pins, language/tooling and dependency/packaging compatibility (VI, IX).
6. Relevant automated, UI, physical/platform and installed-artifact evidence (VII–VIII).
7. Worktree isolation, external-action scope, history and disclosure (X–XI).

Unresolved exceptions MUST remain visible in the plan and tasks. Templates or
implementation convenience cannot waive a principle. No blanket waiver follows
from a passing test suite. Only genuinely applicable gates require evidence.

## Governance

This is the initial consolidated constitution requested on 2026-12-04. It extends
the limited constitutions on sibling features without importing their
feature-specific decisions. [Sources and migration notes](constitution-sources.md)
explain provenance; the installed Spec Kit snapshot version is separate from
this document's version.

Amend this document explicitly when agreements change and update affected
templates, playbooks and checks in the same change. Record what changed and why.
Use semantic versioning: major for removed/incompatible principles, minor for
new obligations, patch for clarifications. Do not claim a separate human review
or ratification that has not happened; current status is **initial review draft**.

**Version**: 1.0.0 | **Created**: 2026-12-04 | **Last amended**: 2026-12-04
