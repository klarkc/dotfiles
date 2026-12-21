---
name: learn-from-work
description: Turn completed, approved work into a reusable, agent-neutral skill proposal. Use when the user asks to learn from a finished task, extract a workflow, "vale virar skill?", or create or update a skill in .agents/skills from recent work. Filters observations with a relevance rubric, prefers updating an existing skill over adding a new one, and returns a draft in the conversation; it never edits skills, code or configuration without a separate request.
---

# Learn from completed work

## When to use

After a task has been completed and approved, when the user wants to know
whether something from it should become a reusable skill, or asks to create or
update a skill under `.agents/skills/`.

## Steps

1. Gather evidence: the conversation, `git diff`/commits, changed files,
   command and test logs, review outcomes and any artifacts the user points
   to. Say where the evidence came from.
2. List learning candidates, then filter them with the rubric below. Do not
   turn every observation into a skill.
3. Inspect the existing `.agents/skills/**/SKILL.md` files and decide, per
   candidate, between updating an existing skill, creating a new one, or no
   skill-worthy learning.
4. Separate parameters from constants; record assumptions.
5. If an open question blocks a safe recommendation, ask the user instead of
   proposing.
6. Return the draft below in your response. Do not create or edit skills,
   code, tests or configuration; implementing the proposal is a separate,
   explicit request.

## Relevance rubric

A lesson is skill-worthy when it meets most of these:

- Repeatable: likely to recur across tasks, repositories, agents or sessions.
- Actionable: changes what an agent should do, check, ask, avoid or verify.
- Evidence-backed: supported by observed failures, review findings, user
  correction, tests, commands or file evidence.
- Generalizable: expressible as parameters, decision rules, checklists,
  acceptance criteria or examples rather than one fixed fact.
- Non-obvious: not already covered by existing instructions or skills, or by
  standard engineering practice.
- Durable: useful beyond the current branch or a temporary workaround.
- Risk-reducing: prevents regressions, repeated mistakes, missing context,
  unsafe writes, invalid configuration, poor handoffs or wasted loops.

It is usually not skill-worthy when it is a one-off implementation detail, a
temporary workaround, already fully captured elsewhere, merely a task result,
or too vague to act on.

## Update or create

Prefer updating an existing skill when it already covers the same trigger or
intent, when the lesson is an edge case, missing input, missing verification
or better parameterization, or when a new skill would overlap heavily. Propose
a new skill when the workflow has a distinct trigger and purpose, its own
inputs, steps, verification and acceptance criteria, and extending an existing
skill would make it confusing or too broad.

## Draft format

```markdown
## Learn draft: <workflow/skill candidate name>

### Problem

### Evidence reviewed

### Reusable workflow

1. ...

### Parameters

### Proposed skill

- Action: create | update | none
- Path: .agents/skills/<name>/SKILL.md
- Sections: ...
- Rationale: ...

### Open questions
```
