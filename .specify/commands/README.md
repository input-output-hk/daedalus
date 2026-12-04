# Spec Kit command prompts

These project-authored prompts are stored in `.specify/commands/`. The existing
`.claude -> .specify` symlink exposes the same files as `.claude/commands/`,
without a duplicate command set. Each prompt consumes `$ARGUMENTS` and follows
the local constitution and native stage workflow.

| Command | Purpose |
|---|---|
| [/speckit.specify](speckit.specify.md) | Specify a feature in a correctly allocated sibling worktree |
| [/speckit.clarify](speckit.clarify.md) | Resolve material ambiguity in the selected spec |
| [/speckit.plan](speckit.plan.md) | Plan with constitutional gates and relevant design evidence |
| [/speckit.tasks](speckit.tasks.md) | Derive dependency-aware tasks and acceptance work |
| [/speckit.analyze](speckit.analyze.md) | Read-only consistency and coverage review |
| [/speckit.checklist](speckit.checklist.md) | Assess requirement quality in a selected domain |
| [/speckit.implement](speckit.implement.md) | Execute authorized tasks and required checks |
| [/speckit.constitution](speckit.constitution.md) | Amend the existing constitution and synchronize guidance |
| [/speckit.taskstoissues](speckit.taskstoissues.md) | Prepare issue mapping; publish only when explicitly authorized |

The portable starter contained templates and Bash helpers, not these command
files. These prompts were authored for Daedalus; they are not an unmodified
upstream command bundle. Their availability does not depend on another project
checkout. Command files and symlink resolution are validated locally; live
command-picker discovery is not part of the repository checks.

Codex uses the installed `$speckit` skill as its native entrypoint; these Claude
command files do not register new slash commands in Codex. A pasted command name
can still select the corresponding stage through the skill. No command grants
permission for automatic commits, publication or unrequested parallel agents.
