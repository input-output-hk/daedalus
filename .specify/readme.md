# Daedalus development documentation

Start with the [constitution](memory/constitution.md) and [AGENTS.md](../AGENTS.md).
New feature work uses [Spec Kit](workflows/speckit.md) and [specs/](../specs/README.md).
Read only the domain documents relevant to the task. Source code establishes
current implementation; a historical plan or passing mock is not live evidence.

| Area | References |
|---|---|
| Architecture | [System overview](system/architecture.md), [APIs/IPC](system/api-endpoints.md), [MobX](system/state-management.md), [watchdog](system/watchdog.md) |
| Development | [Build](workflows/build.md), [Nix](workflows/nix.md), [Electron](workflows/electron.md), [frontend](workflows/frontend.md), [IPC](workflows/ipc.md) |
| Spec Kit commands | [Nine stage prompts](commands.md), exposed as `.claude/commands/speckit.*.md` |
| Validation | [Tests](workflows/test.md), [Storybook](workflows/storybook.md), [hardware wallets](workflows/hardware-wallets.md) |
| UI playbooks | [Human translation/i18n](skills/i18n-messaging/SKILL.md), [themes](skills/theme-management/SKILL.md), [stories](skills/storybook-creation/SKILL.md), [E2E](skills/e2e-test-creation/SKILL.md) |
| Quality | [Evidence](skills/evidence-rules/SKILL.md), [code review](skills/thermo-nuclear-code-quality-review/SKILL.md), [design review](skills/grill-with-docs/SKILL.md), [commits](skills/git-commit-formatter/SKILL.md) |
| Cardano CLI | [Playbooks directory](skills/): wallets, transactions, staking, Plutus, protocol parameters, bech32, CBOR and CLI diagnostics; operator variants preserve their domain instructions |
| Recovery | [SOP index](SOPs/readme.md), [Mithril locking](SOPs/mithril/bootstrap-lock-handling.md), [dApp operations](ops/dapp-browser-cip30-recovery-runbook.md) |
| Release operations | [macOS](ops/macos-local-release.md), [Windows](ops/windows-local-signing.md), [direct Nix signing](ops/direct-nix-signing.md) |
| Deferred findings | [Findings policy/index](findings/readme.md); unfixed shipped exploit surfaces must be handled privately |
| Documentation | [Update workflow](workflows/update-doc.md), [constitution provenance](memory/constitution-sources.md) |

## Migration and historical evidence

The original tracked `.agent/` tree was migrated to `.specify/` and
`specs/legacy/`. All 484 files from the rebased master are accounted for in the
[migration map](migration-map.json), with original SHA-256 hashes. This records
relocation, not completion of the imported features. The original `.agents/`
spelling in the request referred to `.agent/` in this checkout.

The [original documentation index](legacy-index.md) is retained byte for byte
as historical context. Its former paths and planning instructions are historical;
use this active index and the Spec Kit workflow for current work.

Existing plan names, assets, task IDs, dependencies, statuses and research remain
available. Append-only historical sections retain their original bytes; old
rooted paths inside them map through `migration-map.json`. The original planning
README is historical guidance; the active workflow is now Spec Kit. Release
changelog entries also retain their original path references as shipped history.
There is no second active `.agent` tree. `.claude` and `.opencode` point to
`.specify` for compatibility with existing assistant discovery.

The Bash helpers and generic starting templates originated in the portable
Spec Kit 0.4.2 snapshot. The checked-in helpers retain master's ShellCheck fixes
and add exact feature-name selection; all are covered by repository ShellCheck.
Project templates are customized here; the
constitution has its own version. The nine command prompts were authored locally
for this project after the initial migration. No remote installer, upstream
command bundle or private memory archive was imported. An externally installed
skill is optional; all stage prompts and templates ship with the repository.

The rebase onto master also retains its native `001-macos-local-release`,
`005-windows-local-signing` and `006-direct-nix-signing` specifications. Its new
hardware-wallet repair and Mithril converter ledger replay plans are preserved
under `specs/legacy/`; the [feature index](../specs/README.md) links them.

The helper directory and project-owned playbook scripts remain covered by
ShellCheck. The command index lives at [commands.md](commands.md), outside the
directory scanned for Claude commands. Feature plans retain their own stack and
history; planning does not run the retained agent-context generator.
