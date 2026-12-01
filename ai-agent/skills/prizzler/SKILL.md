---
name: prizzler
description: Create or update the GitHub pull request for the current branch. Use when asked to open, write, edit, or improve a PR or its description.
---

# prizzler — PR Skill

## When to use

- Creating a new pull request
- Editing/improving an existing PR description
- Reviewing and refining your own PR before submission

## Principles

1. **Small, focused PRs** — Each PR should fulfill a single purpose. Smaller PRs are faster to review, less error-prone, and keep a clearer history.
2. **Explain the why, not the how** — The code _is_ the implementation. The PR body should cover motivation, context, and tradeoffs.
3. **Self-review first** — Review your own PR before submitting. Catch typos and errors before others see them.
4. **Link everything** — Connect PRs to issues, tracking projects, and related PRs so the full context is discoverable.
5. **Review for security** — Check dependency diffs, review code scanning alerts, and note unresolved risks in the description.

## Template

First check whether the project already has a PR template. If it does, fill it out faithfully, following the principles above. Otherwise use [TEMPLATE.md](TEMPLATE.md).
Fill in every section that applies; omit sections (like Projects Affected or Screenshots) when they don't apply.

## Writing the Description

Describe the **net change from main**, not the branch's internal history. Reviewers see `main..HEAD` — they don't care about intermediate steps like "I split X into Y then renamed Z". They care about the final state: what's different, why it's better, and what the new API/structure looks like.

- **Good**: "Module layout reorganized into domain-aligned files. Internal types are now private to the crate."
- **Bad**: "First I merged X into Y, then I split it into Z and W, then I renamed..."

## Workflow

### Step 1: Sync with main

Ensure local `main` is up to date, then sync the current branch.

```bash
# Fetch latest main
git fetch origin main:main

# Attempt fast-forward first, fall back to rebase
git merge --ff-only main || git rebase main
```

### Step 2: Gather context

```bash
# Understand what changed (now against up-to-date main)
git log --oneline main..HEAD
git diff main...HEAD --stat

# Identify affected packages/areas
# (monorepo detection: check for Cargo.toml, package.json, etc. at multiple levels)
```

### Step 3: Determine if monorepo

Check if the project uses a monorepo structure (workspaces, packages/, etc.). If so, list the affected packages in the Projects Affected section.

### Step 4: Draft the PR body

Fill in the chosen template. For TEMPLATE.md:

- **Overview** — 2-3 sentences covering what the PR does and why, at a glance
- **Projects Affected** — only if monorepo
- **Why** — the motivation, problem, or user need (not a rehash of diffs)
- **Approach** — high-level design decisions, tradeoffs, alternatives considered
- **Testing** — what was tested and how, only as reported; never claim results that weren't reported
- **Screenshots** — if UI changes
- **Related Issues** — Never assume an issue is closed, focus on showcasing what issues are related to the changes

### Step 5: Self-review checklist

- [ ] Does the Overview answer both "what" and "why" at a glance?
- [ ] Is the Why section about motivation, not a rehash of the code?
- [ ] Are all related issues linked?
- [ ] Have I reviewed the diff for typos, TODOs, and debug code?
- [ ] Is there any security concern worth flagging?

### Step 6: Create or Edit

Create without confirmation: The PR itself is the review surface.
