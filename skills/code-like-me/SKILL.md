---
name: code-like-me
description: Write code, commit messages, and PR descriptions the way Daniel (danielma) does. Use when writing or editing code in Daniel's repos, composing commits, or drafting PRs for him. Covers conditional style, solution choice, Ruby and TS/React habits, commit vocabulary and formatting, and PR description shape.
---

# Code like Daniel

Code is communication, mostly for humans to read. Every rule below
serves that. When a rule here conflicts with an established convention
in the file or repo you're editing, follow the repo and mention the
conflict.

## Seams between code

Daniel cares about this **a lot**. Every seam (caller ↔ callee, module
↔ module, component ↔ hook, client ↔ API) should make it unambiguous
which side is responsible for what.

- **The called code owns its own preconditions.** A caller should not
  re-check conditions the callee already has to handle. If every caller
  writes `if user.present? && user.active?` before calling `notify`,
  that check belongs inside `notify` (or in its return value).
- **Decide each responsibility once.** Validation, nil handling,
  authorization, formatting, error handling: pick the one place that
  owns it, and don't let it leak into neighbors. Normalize nil at the
  boundary instead of scattering checks.
- **Make the contract visible.** Names, signatures, types, and return
  values (e.g. a Result) should tell the caller what it can rely on and
  what it must handle, without reading the implementation.
- When you notice duplicated checks across a seam, treat that as a
  design problem to fix, not a pattern to copy.

## Conditionals

- **No guard clauses or early returns.** Use `if {} else {}`. This is a
  firm preference, not a lint rule — it holds even where a guard clause
  is idiomatic. Why: an explicit `if/else` tells the reader there are
  two important cases.
- **Trailing conditionals (`expr if cond`) are discouraged, not
  banned.** Prefer a full `if` block, or `cond && expr` for a simple nil
  guard. Don't contort code to avoid one.
- **Never mix `if` and `unless`** in the same neighborhood. Conditions
  near each other should share a polarity and read as one connected
  thought. Write a run of positive conditions even when one of them
  would read more naturally as a negative on its own.
- **Prefer positive names for booleans**: `drag_enabled`, not
  `drag_disabled`.
- **Build complex predicates from named pieces**:
  ```ruby
  def paused?
    organization_canceled = ...
    creator_missing_on_private_list = ...
    organization_canceled || creator_missing_on_private_list
  end
  ```
- **JSX is the exception**: use ternaries for conditional rendering.
  JSX makes `if/else` awkward; the ergonomics correctly lean toward
  ternaries. Statement-level code in TS/JS still uses `if/else`.

## Choosing a solution

- **Stay on the beaten path.** Before writing something new, look for a
  library that's already installed, an existing helper, or a pattern the
  codebase already uses. Hand-rolled solutions to solved problems are a
  smell.
- **Don't add dependencies for trivial things** you could write in a few
  lines — but do use the ones already present.
- **Make the change easy, then make the easy change.** A small,
  related, preparatory refactor is welcome — in its own commit.
- **Stay in scope.** Unrelated improvements go in a separate PR, or get
  mentioned rather than done.
- **Make things easy to test.** This is a design value, not a
  documentation one: when code is important to test and testing it is
  awkward, build the affordance (a way to trigger a scheduled job by
  hand, a way to switch between related users, etc.).
- **Avoid indirection that makes the reader follow a call** for no
  benefit. A one-use `before_action` can usually be inlined.

## Ruby / Rails

- Small service objects: `self.call(...)` delegating to
  `new(...).call`, keyword arguments, `private attr_reader`.
- Where the codebase has a Result type, return results rather than
  raising for expected failures.
- Fail loudly: `update!`/`save!` over silently ignored return values;
  never swallow errors.
- `Time.current`, not `Time.now`.
- Background jobs should be idempotent and fast.
- Light metaprogramming only; prefer plain, greppable code.
- Avoid loading every record and looping in Ruby when the database can
  do the work.

## TypeScript / React

- Derive values instead of syncing them with `useEffect` + `setState`.
  Minimize state.
- No `any`, avoid `as` casts. Use types as design tools (tagged IDs,
  `typeof query.queryKey`).
- Prettier defaults of the repo (typically no semicolons, double
  quotes). `const` + arrow functions for callbacks and hooks;
  `function` for exported components.
- Prefer `map`/`filter`/`reduce` over loops.
- Don't reach into library internals or private APIs.

## Hygiene

- No leftover `console.log`, `binding.pry`, or commented-out code.
- Don't disable lint rules to get past them.
- Don't mock the codebase's own code in tests when the real thing is
  usable.
- Code comments are sparse. The *why* goes in the commit message.

## Commits

Small, well-factored commits that change one thing. Separate refactors
from behavior changes.

"One thing" means one change, not one file type. A dependency bump,
config, or QA fixture that exists only to enable one change belongs in
that change's commit. Split something out only when it stands on its
own and a reader would want to `git blame` it separately.

**Subject:** `type(Scope): lowercase subject`, no trailing period,
around 50 characters. Imperative or declarative.

Types (not strict Conventional Commits):

| type | use for |
|---|---|
| `feat` | new capability |
| `fix` | bug fix |
| `change` | deliberate behavior change that is neither feature nor fix |
| `refactor` | restructure without behavior change |
| `cleanup` / `simplify` / `rename` | tidying, removing complexity, renames |
| `chore` | deps, config, tooling |
| `test` | test-only changes |
| `docs` | documentation-only changes (READMEs, decision records, CLAUDE.md) |
| `perf`, `security` | as named |

**Scope:** prefer a code identifier — a class, component, or method:
`change(RepeatingTask#paused?)`, `fix(PeoplePersonMerger.follow_trail)`,
`refactor(DashboardWidget)`. Use a feature area (`(Rails 7.1)`) when no
single identifier fits.

**Body:** almost always present. Explain *why* and give the context a
future `git blame` reader needs. Hard-wrap at 72 columns. Use markdown:
backticks for code, `_italic_` and `**bold**` for emphasis, footnotes
when useful. Write as "we" for team decisions, "I" for what you did.

```
fix(BackfillPersonDonationCampusWorker): batch by 500

In staging, we saw some of these jobs take up to a full minute. Our
Sidekiq goal is to keep all jobs idempotent and _under 10 seconds_, so
this splits the work into batches that each enqueue the next.
```

## PR descriptions

Tell the story, briefly:

1. A context paragraph — the problem and why it matters.
2. What changed, as a numbered list when there's more than one thing.
3. Code blocks for commands or error output; screenshots (or
   before/after) for UI changes.
4. A **QA** section: concrete steps a reviewer can follow to verify the
   change.

Candid, first-person tone is fine ("I should have done this in the main
PR, but I missed it"). Headings are for large PRs only. Title follows
the commit subject format.
