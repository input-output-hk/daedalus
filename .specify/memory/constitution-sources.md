# Constitution sources

The constitution consolidates the explicit migration request of 2026-12-04,
applicable working agreements, current project documentation and relevant
previous feedback. Private archives were consulted selectively, not copied.
Personal details, private review findings and session transcripts are excluded.

| Principles | Publishable source and rationale |
|---|---|
| I | Existing planning practice in [imported planning guidance](../../specs/legacy/readme.md), plus the requested native Spec Kit migration. Preserve reviewed task graphs instead of restarting them. |
| II | Explicit user requirement: Japanese must be translated by a translator and LLMs must leave `!!!English text`. The [i18n playbook](../skills/i18n-messaging/SKILL.md) records schema and extraction mechanics; its former generic instruction to add Japanese during polish is superseded. |
| III–IV | [Architecture](../system/architecture.md), [IPC workflow](../workflows/ipc.md), [hardware workflow](../workflows/hardware-wallets.md) and the [dApp threat model/ADR](../../specs/legacy/dapp-browser-cip30/dapp-browser-cip30-prd.md). These preserve existing trust and certification boundaries without activating unfinished capabilities. |
| V | [Watchdog design](../system/watchdog.md), [Mithril lock SOP](../SOPs/mithril/bootstrap-lock-handling.md), [chain repair](../../specs/legacy/chain-db-repair/chain-db-repair-prd.md) and prior explicit feedback about closing Tokio-child stdin after stop. |
| VI | Working agreements on Nix, store access, Rust and agentix; [Nix workflow](../workflows/nix.md) and [dependency work](../../specs/legacy/dependency-hygiene/). |
| VII | Prior explicit feedback on treefmt, TypeScript/Jest, Rust Clippy and avoiding redundant builds when required and nonrequired Hydra are green; [test workflow](../workflows/test.md), [evidence rules](../skills/evidence-rules/SKILL.md), and [installer-gate finding](../findings/04-a-green-merge-gate-does-not-mean-shippable.md). Required-only success is a narrower claim. |
| VIII | [Frontend workflow](../workflows/frontend.md), [theme playbook](../skills/theme-management/SKILL.md) and [Storybook workflow](../workflows/storybook.md), including shared seeded, measured populations and production selectors. |
| IX | [Build workflow](../workflows/build.md), [Linux package decision](../../specs/legacy/dapp-browser-cip30/research/06-linux-system-package-decision.md) and [recovery runbook](../ops/dapp-browser-cip30-recovery-runbook.md). Preserve current activation boundaries; exact release matrices belong in versioned evidence, not the constitution. |
| X | Current working agreements and prior explicit feedback on sibling worktree paths, preserving commits, review drafts before submission, authorized `gh pr review` fallback and no unsolicited push reminders. |
| XI | [Append-only planning rules](../../specs/legacy/readme.md#prd-log-rules), [findings disclosure policy](../findings/readme.md) and [documentation workflow](../workflows/update-doc.md). |

The sibling `001-macos-local-release` and `002-quetzal-wallet` constitutions
already captured smaller subsets of these agreements. They were consulted for
consistency. Their feature-specific shared-state/backend decisions are not
global policy and are not copied here. Work on `003-daedalus-architecture` was
concurrent; this branch does not consume its unfinished artifacts.

No web research is needed to define the user's repository agreements. Current
dependency versions and implementation facts should be checked in source at the
time of a change rather than treated as permanent constitutional facts.
