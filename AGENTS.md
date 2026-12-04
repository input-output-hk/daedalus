# Daedalus agent instructions

Read the [project constitution](.specify/memory/constitution.md) and
[documentation index](.specify/readme.md), then the relevant domain workflow.
Current explicit user instructions take precedence. Keep this file a routing
index; durable project rules belong in the constitution or focused playbooks.

## Spec Kit

Use the installed `$speckit` skill natively for new features: specify, plan,
tasks, then implement. A request for one stage stops at that stage. Feature
artifacts live in `specs/<number>-<name>/`; see [the feature index](specs/README.md)
and [workflow](.specify/workflows/speckit.md). Existing imported plans and task
graphs live in `specs/legacy/`; reuse reviewed work rather than restarting it.
Project slash-command prompts are in [`.specify/commands/`](.specify/commands/README.md),
exposed as `.claude/commands/` through the existing symlink. Codex uses the
installed `$speckit` skill; these files do not register slash commands in Codex.

Before numbered allocation inspect `git worktree list`, `git branch -a`, existing
specs across worktrees and known abandoned numbers; use max+1. Use the established
sibling worktree layout and verify its absolute host path immediately. Keep
unrelated user changes intact. `[P]` task markers do not authorize subagents.

## Non-negotiable reminders

- Japanese MUST be translated by a human translator. Agents leave new or changed
  Japanese copy as `!!!English text` until a supplied human translation is ready.
  Read the [i18n playbook](.specify/skills/i18n-messaging/SKILL.md).
- Preserve wallet state, device signing, mTLS, authenticated IPC, sandboxing and
  fail-closed production gates. Read the [architecture](.specify/system/architecture.md).
- Use Nix and pinned tools; never enumerate or crawl `/nix/store`.
- If an approach or test fails, explain it and ask before implementing a different
  approach. An authorized review can use `gh pr review` after an API block.
- Preserve append-only logs. Keep unfixed shipped exploit surfaces private.
- Do not automatically commit, push, approve, merge or publish. Show review drafts
  before submission; existing authorization remains valid.

## Development and checks

Run project commands inside `nix develop .#default` or the relevant project
shell; [Nix](.specify/workflows/nix.md) and [build](.specify/workflows/build.md)
guidance describe network-specific environments.

| Work | Guidance / commands inside the shell |
|---|---|
| Renderer/UI | [Frontend](.specify/workflows/frontend.md), [Storybook](.specify/workflows/storybook.md); `yarn dev`, `yarn storybook` |
| Main/IPC | [Electron](.specify/workflows/electron.md), [IPC](.specify/workflows/ipc.md) |
| Hardware | [Ledger/Trezor workflow](.specify/workflows/hardware-wallets.md) |
| Application checks | `yarn compile`, `yarn test:jest`; affected Cucumber/UI checks per [test workflow](.specify/workflows/test.md) |
| Formatting | `treefmt` before any requested commit |
| Rust-only changes | treefmt and Clippy for the affected crate; no unrelated JS checks |
| Documentation | `node tests/docs-check.js`; [update workflow](.specify/workflows/update-doc.md) |
| Build/package | `yarn build`, `yarn package`; verify actual relevant installer evidence |

TypeScript lives in `source/main/`, `source/renderer/`, and `source/common/`;
Rust process supervision in `watchdog/`; Nix configuration in `perSystem/` and
`nix/`. Check source for current dependency versions rather than duplicating them
in this index. `.claude` is a compatibility symlink to `.specify`; all assistants
follow the same constitution.
