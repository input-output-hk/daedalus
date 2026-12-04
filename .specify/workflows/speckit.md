# Native Spec Kit workflow

Read the [constitution](../memory/constitution.md), [feature index](../../specs/README.md)
and relevant domain guidance. Use the installed `$speckit` skill in Codex;
ordinary requests such as “speckit plan” select a stage. Project-authored
[/speckit.* command prompts](../commands/README.md) are available through
`.claude/commands/`, which resolves to `.specify/commands/`. Those command files
do not register slash commands in Codex or require remote initialization.

1. Inspect existing plans and decisions. For new numbered work, inspect worktrees,
   all branches, existing specs across the family and known abandoned numbers;
   choose max+1. Create the correctly located sibling worktree and immediately
   verify its absolute host path. Never let a helper switch the user's worktree.
2. **Specify** user outcomes, prioritized stories, Given/When/Then acceptance,
   scope, edge cases and measurable success criteria using the local template.
   Record material clarifications in that spec. Create a requirements checklist.
3. **Plan** using local templates and actual source. Apply every constitution gate
   before research and after design. Capture architecture/IPC/API/data contracts,
   security, UI/i18n, platform evidence, migration, rollout and rollback where
   applicable. Supporting research, models and contracts are created as needed.
4. **Tasks** identify paths, dependencies, story mapping, acceptance and evidence.
   Tests required by the project are required even if an upstream example calls
   them optional. `[P]` identifies independent tasks; it does not permit agents.
5. **Analyze/checklist** reviews consistency and requirement quality; do not treat
   a requirements checklist as proof that the application passes tests.
6. **Implement** authorized tasks in dependency order, update progress after actual
   work, and run affected checks through Nix. Honor requests for one stage only.
   If an approach/check fails, explain and ask before a different approach.

From the selected feature worktree, resolve paths before acting:

```bash
.specify/scripts/bash/check-prerequisites.sh --json --paths-only
.specify/scripts/bash/check-prerequisites.sh --json --require-tasks --include-tasks
```

The plan helper `.specify/scripts/bash/setup-plan.sh --json` initializes a
**missing** plan and overwrites `plan.md`; never rerun it over a developed plan.
If updating generated agent context, use
`.specify/scripts/bash/update-agent-context.sh codex`, inspect its diff, and
preserve the short routing index and manual rules. Do not run it without an agent
argument. No helper authorizes automatic commits, publication or issue creation.

## Continuing imported work

Use the [legacy index](../../specs/README.md#imported-workspaces) to select the
actual PRD, plan and task graph. Read its status and final history entries, then
reconcile unfinished work with the constitution. Keep it in place if no native
adoption is needed; do not run numbered-feature helpers against an unnumbered
legacy directory or invent a new number merely to view its history.

If native adoption is authorized, allocate a fresh number, link original sources
in `spec.md`, and map each unfinished legacy task/gate to `tasks.md`. Preserve
original task IDs in the mapping, dependency ordering, unresolved evidence and
completion states. Native `tasks.md` becomes the execution owner; record that
handoff explicitly so two trackers cannot silently diverge. Append a dated
handoff entry to historical logs; never rewrite prior entries.

Japanese tasks always retain `!!!English text` until a human translator supplies
Japanese copy. Catalog synchronization does not close translation tasks.
