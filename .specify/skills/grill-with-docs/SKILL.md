---
name: grill-with-docs
description: Grilling session that challenges a plan against existing domain decisions and updates the selected Spec Kit artifacts as decisions crystallize. Use when the user wants to stress-test a plan against documented decisions.
---

<what-to-do>

Interview me relentlessly about every aspect of this plan until we reach a shared understanding. Walk down each branch of the design tree, resolving dependencies between decisions one-by-one. For each question, provide your recommended answer.

Ask the questions one at a time, waiting for feedback on each question before continuing.

If a question can be answered by exploring the codebase, explore the codebase instead.

</what-to-do>

<supporting-info>

## Domain awareness

During codebase exploration, also look for existing documentation:

### File structure

Use `.specify/readme.md` for the domain model and the selected `specs/<number>-<feature>/` workspace for current feature decisions. Consult `specs/legacy/` for reviewed prior decisions and unfinished task graphs.

Create supporting files only when needed. For a new feature use the Spec Kit allocation workflow and native spec/plan/tasks; do not create another legacy planning workspace. Honor a request for review or a single planning stage without starting implementation.

## During the session

### Sharpen fuzzy language

When the user uses vague or overloaded terms, propose a precise canonical term. "You're saying 'account' — do you mean the Customer or the User? Those are different things."

### Discuss concrete scenarios

When domain relationships are being discussed, stress-test them with specific scenarios. Invent scenarios that probe edge cases and force the user to be precise about the boundaries between concepts.

### Cross-reference with code

When the user states how something works, check whether the code agrees. If you find a contradiction, surface it: "Your code cancels entire Orders, but you just said partial cancellation is possible — which is right?"

</supporting-info>
