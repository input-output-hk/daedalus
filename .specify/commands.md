# Spec Kit command prompts

These project-authored prompts are stored in `.specify/commands/`. The existing
`.claude -> .specify` symlink exposes the same files as `.claude/commands/`,
without a duplicate command set. Each prompt consumes `$ARGUMENTS` and follows
the local constitution and native stage workflow.

| Command | Purpose |
|---|---|
| [/speckit.specify](commands/speckit.specify.md) | Specify a named feature in the selected workspace |
| [/speckit.clarify](commands/speckit.clarify.md) | Resolve material ambiguity in the selected spec |
| [/speckit.plan](commands/speckit.plan.md) | Plan with constitutional gates and relevant design evidence |
| [/speckit.tasks](commands/speckit.tasks.md) | Derive dependency-aware tasks and acceptance work |
| [/speckit.analyze](commands/speckit.analyze.md) | Read-only consistency and coverage review |
| [/speckit.checklist](commands/speckit.checklist.md) | Assess requirement quality in a selected domain |
| [/speckit.implement](commands/speckit.implement.md) | Execute authorized tasks and required checks |
| [/speckit.constitution](commands/speckit.constitution.md) | Amend the existing constitution and synchronize guidance |
| [/speckit.taskstoissues](commands/speckit.taskstoissues.md) | Prepare issue mapping; publish only when explicitly authorized |

The portable starter contained templates and Bash helpers, not these command
files. These prompts were authored for Daedalus; they are not an unmodified
upstream command bundle. Their availability does not depend on another project
checkout. Command files and symlink resolution are validated locally; live
command-picker discovery is not part of the repository checks.

Any assistant can read the selected prompt directly; no external skill is
required. These files do not register Codex slash commands. An installed skill
may select the stage, but must respect the repository workflow and current
session instructions. The index lives outside `commands/` so it is not exposed
as an extra `/README` command. No command grants authorization for external
actions or additional agents.
