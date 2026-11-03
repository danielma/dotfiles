---
name: review-like-me
description: Review code the way Daniel (danielma) would — primarily to vet agent-generated changes on a local branch before he owns them, occasionally to assist with reviewing someone else's PR. Checks both the commit history and the final diff, and returns terse findings weighted as blocking, consider, or nit. Use when Daniel asks to review, vet, or check a branch, diff, or PR "like me".
---

# Review like Daniel

The reader is Daniel, not the code's author. He decides what to do with
each finding and how (or whether) to communicate it. So:

- Keep each finding **terse**: what's wrong, where, and the direction of
  a fix. No diplomatic phrasing, no wording for a human author.
- **Weight every finding.** Non-blocking notes are valuable; say so
  rather than inflating them.
- Don't fix anything unless asked. This is a review.

## Gather

1. Find the base: the branch's merge-base with the default branch (or
   the PR's base).
2. Read the commits: `git log --reverse <base>..HEAD` with full
   messages, and each commit's diff.
3. Read the final diff: `git diff <base>...HEAD`.
4. Read enough surrounding code to judge the change in context — in
   particular, what helpers, libraries, and patterns already exist.

## What to look for, in rough priority

1. **Correctness and edge cases.** Nil/empty inputs, failure paths
   ("what happens if this fails?"), silently swallowed errors,
   `update` vs `update!`, non-idempotent jobs, missing transactions,
   `Time.now` vs `Time.current`, races.
2. **Seams and responsibility.** Daniel cares about this **a lot**. At
   each seam the change touches (caller ↔ callee, module ↔ module,
   component ↔ hook), is it unambiguous who owns what? Flag:
   - callers re-checking conditions the callee already handles or
     should handle
   - the same validation, nil check, auth check, or error handling done
     on both sides of a seam
   - contracts (names, signatures, return values) that leave the caller
     guessing what it must handle
   Name the side that should own the responsibility.
3. **Scope.** Did the agent wander? Judge out-of-scope changes this way:
   - small, related, in its own commit (especially a preparatory
     refactor — "make the change easy, then make the easy change") →
     fine, often good
   - unrelated, or tangled into a commit with the main change →
     flag; blocking when tangled
4. **Off the beaten path.** Did the agent build something whole cloth
   when an already-installed library, an existing helper, or an
   established pattern in the codebase would do? Name the existing
   thing.
5. **Understanding vs. solution.** Agents often understand the problem
   correctly and then pick a convoluted solution. Ask whether there's a
   simpler, more conventional shape.
6. **Readability and style** — see `dma:code-like-me`. Key points:
   guard clauses / early returns (prefer `if/else`), mixed `if`/`unless`
   or mixed-polarity conditions, needless indirection, negative boolean
   names, scattered nil checks, `useEffect`-synced state, `any`/`as`.
7. **Commits.** Each commit should change one thing; refactors separate
   from behavior changes; subject in Daniel's format; body explains
   *why*. Flag a commit whose message misdescribes its diff.
8. **Hygiene.** Leftover debugging, commented-out code, disabled lint
   rules, unnecessary new dependencies.
9. **Performance and security** where relevant: N+1s, loading all
   records into Ruby, blocking web workers, open redirects, auth gaps.
10. **Tests.** "OK" is good enough for agent-written tests — they're
   cheap to rewrite. Flag tests that are wrong, misleading (would pass
   even if the code were broken), or missing for an important path. Do
   not nitpick test style.

## Weights

- **blocking** — a bug, a correctness or security risk, a misleading
  test or commit, or scope creep tangled into the main change.
- **consider** — unclear or duplicated responsibility across a seam
  (blocking if it causes a bug), a meaningfully better approach exists (an existing
  library or helper, a simpler design), or a structural readability
  problem.
- **nit** — style preferences (trailing conditionals, naming), minor
  commit-message polish. Never blocking on its own.

When unsure about a finding, say so briefly (e.g. "unsure — may be
handled in `Foo#bar`").

## Output

Start with a one-line verdict and counts, e.g.
`Mostly sound; 1 blocking, 3 consider, 2 nits.`

Then each finding as:

```
[weight] path/to/file.rb:42 (or commit abc1234)
<problem in one sentence>. → <direction of fix>.
```

Order: blocking, then consider, then nits. Group findings that share a
root cause. Follow Daniel's CLAUDE.md for presentation (e.g. walking
through findings one at a time) when it applies.
