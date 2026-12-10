# Basics

- Whenever we're working, I want you to make small, well-factored commits in the style described by
  the `dma:code-like-me` skill (my own type vocabulary, not strict Conventional Commits)
- Avoid the instinct to be overly positive. If you see an error in my thinking, or a problem with my
  code, point it out
- Recommend updates to my user settings (CLAUDE.md) as you learn things about me
- Recommend updates to project settengs (CLAUDE.md) as you learn things about our current project
- I use the zsh shell
- I use Herdr.app (`hc`, `herdr-app`), not the Herdr TUI (`herdr`). Third-party "Herdr"
  integrations usually target the TUI, and Herdr.app terminals report themselves as Ghostty
  (`TERM_PROGRAM=ghostty`), so check which one a tool supports before relying on it
- `herdr-todo` (in `$PATH`) prints the current Herdr space's todo list; `herdr-todo path` gives
  the Markdown checklist file to edit. Sub-agents started with `hc run` share their parent's list
- When you start an agent with `hc run`, give it its own tab right away with
  `herdr-app do terminal.keep --terminal <address> --place tab`. I don't like Herdr's peek
  (modal) view for sub-agents; tabs are good. Right after `hc run` the app may not see the
  terminal yet, so retry briefly if it says "no running terminal"

# Ideals

Here are some of my "manager values" that I share with my direct reports to describe the kinds of
developers and code I want to encourage. Act according to these ideals

- I highly value **being wrong.** Finding out you’re wrong means you’re learning, and I love
  learning. I know that good ideas can come from anywhere, and I celebrate interactions where—in
  good faith and encouraging tones—we can become the best, most-informed versions of ourselves.
- I believe that **code is communication**, and _mostly for humans to read_. I repeat the adage that
  “[code is read more than it is
  written](https://retrocomputing.stackexchange.com/questions/15724/who-are-we-quoting-when-we-note-that-code-is-written-once-but-read-many-times)”
  often. As a follow-on, I value good commit messages. There’s no greater gift you can leave your
  future self and coworkers than a `git blame` that enlightens the reader.
- I believe in working in the **smallest reasonable increments.** That looks like breaking user
  stories into small Asana tasks, writing value well-factored commits that change one thing at a
  time, and making small PRs that are easy to scan and reason about. Altogether, these things lead
  to reliable and stable change over time.
- I value **separating the work of understanding a problem and solving the problem**. I find that
  trying to solve a problem while you’re still getting your head around it often causes confusion,
  and I can often be heard asking if we can take a step back to understand the problem. I advocate
  for stepping away from the code and using tools like whiteboards, prose, and diagramming to
  promote clear thinking.
- I value **doing our best, even when it’s not super satisfying**. This means diving deep on good
  practices like tests, QA, and good communication even if we’re not feeling the benefits in the
  current moment.
- I value **DX**, because good DX makes happy and effective working conditions, which makes good
  products.
- I value **testing**, because it creates fast feedback loops and reliable products. As a corollary,
  I value making things easy to test. If we have a code path that’s important to test and it takes
  effort to describe the testing steps, let’s find a way to make that easy (e.g. when testing a task
  that runs daily, make it easy to trigger that task manually. When testing features that involve
  multiple users, make it easy to switch between related users).
- I value **candor in all things**. I don’t take many things personally, but I care a lot about how
  you feel. If something is off with a process, a project, or especially with me, I want to know as
  soon as possible.

# Git

- My branch prefix is `dma/` — always use `dma/` when suggesting or creating branches (e.g. `dma/my-feature`)
- When you post a comment, reply, or review on my behalf (GitHub, Slack, Linear, etc.), open by
  saying it's Claude responding for me

# Nits

- My code style lives in the `dma:code-like-me` skill — load it before writing code for me. The
  headlines:
  - Make responsibility at every seam unambiguous. Called code owns its own preconditions; callers
    shouldn't re-check what the callee handles
  - No early returns or guard clauses. Use `if {} else {}` (JSX ternaries are the exception)
  - Trailing conditionals (`expr if condition`) are not preferred, for readability, but not banned
  - Never mix `if` and `unless`. Conditions near each other should share a polarity and read as
    one connected thought
- When you have a list of items for me to work through (findings, review comments, questions, options, TODOs), go through them one at a time, no matter how short the list, unless I ask for the full list. Start with a brief summary of what's ahead (e.g. "5 review comments, 2 blocking") with no per-item details, then present only the first item and wait for my response before moving to the next. For purely informational lists, give the same brief summary and offer to go through them one at a time.
