---
name: jujutsu
description: >-
  Use Jujutsu (`jj`) instead of git in repositories containing a `.jj/`
  directory. In a jj repo, ALL version-control operations (status, diffs,
  history rewriting, branching via bookmarks, committing, fetching/pushing,
  conflict resolution, undo/recovery, parallel-agent workspaces) go through
  `jj`; never run mutating `git` commands. Always run `jj fix` before
  `jj git push`. Non-interactive friendly. Verified
  against jj 0.48.0. Full docs: https://docs.jj-vcs.dev
---

# Jujutsu (jj) for agents

Jujutsu (jj) is a Git-compatible VCS with a simpler mental model. **If a repo
has `.jj/`, use `jj`; do not use `git` for version control.** In a pure-git
repo (no `.jj/`), use git.

## Detect the repo

- `jj root` / `jj workspace root`, or check for a `.jj/` directory. `jj --version`.
- **Colocated repos have BOTH `.jj/` and `.git/`.** `.git` is jj's export
  target, not a second VCS to drive. Do NOT `git add`/`commit`/`rebase`/
  `stash`/`push`/`reset` there; read-only git inspection is harmless but `jj`
  is authoritative. Use `jj git export` / `jj git import` only when explicitly
  syncing. (`jj git init --colocate`, `jj workspace add --colocate`.)

## Core model (un-learn git intuitions)

- **No staging area.** Every edit is instantly part of the current change
  `@`. No `git add`. `touch f` adds; `rm f` removes. Ignored files
  (`.gitignore`/`.ignore`) stay untracked; `jj file untrack <path>`. No stash.
- **Working copy is always a commit.** `@` = current change; `@-` parent;
  `@+` child. There is no "uncommitted" state. `jj new` starts a NEW empty
  change on top; the previous change keeps its edits. Edit any change with
  `jj edit`.
- **Automatic snapshotting.** jj snapshots the working copy before every
  command; `jj snapshot` forces it; `--ignore-working-copy` skips. Just run
  the next command; never `git add` to "save".
- **Change ID vs commit ID.** Stable **change ID** survives rewrites; **commit
  ID** (git SHA) changes on any edit. Refer to changes by change ID.
- **Mutable vs immutable.** Pushed/shared/tagged/trunk commits are immutable
  (`immutable()`, `immutable_heads()`; default `trunk() | tags() |
  untracked_remote_bookmarks() | untracked_remote_tags()`); jj refuses to
  rewrite them. Rewritable: `mutable()`, `mine()`. `--ignore-immutable`
  exists; do NOT use it on shared history. Never rewrite commits others have
  built on.
- **Bookmarks, not branches.** Bookmarks (`jj bookmark`, alias `jj b`) are
  named pointers that do NOT move automatically. Only needed to push/fetch.
  `jj bookmark create/set/move/advance/track/untrack/delete/forget/rename/list`.
- **Conflicts are first-class.** Rebases/merges/squashes SUCCEED with
  conflicts recorded inside commits; nothing is interrupted; no `--continue`.
  Conflicted commits can be created/rebased; resolve whenever. Conflicts
  BLOCK PUSH by default. Marker styles: `diff`, `snapshot`, `git`
  (`ui.conflict-marker-style`). See Conflicts below.
- **Automatic rebasing.** Editing/rewriting a change auto-rebases its
  descendants. No manual `git rebase` dance.
- **Everything is undoable.** Every command is an operation in a log;
  `jj undo`, `jj redo`, `jj op log`, `jj op restore`, `jj op revert`,
  `jj restore`, `jj abandon`, `jj evolog`. Mistakes are safe to recover.

## Agent / non-interactive rules (IMPORTANT)

- **Never open an editor.** Always pass `-m/--message`. `jj describe` without
  `-m` opens `$EDITOR`. No `--editor`. Some setups preset `JJ_EDITOR=true`; there
  a forgotten `-m` does not hang, it silently leaves the description unchanged,
  so still always pass `-m` and check the result with `jj st`.
- **Avoid interactive/TUI commands:** no `-i/--interactive`, no `jj diffedit`,
  no `jj arrange`, no `jj resolve` (TUI; edit files instead), no `jj commit
  -i`. `jj split <filesets> -m`, `jj squash [filesets]`, `jj restore <paths>`
  are non-interactive.
- **Disable pager & color:** prefix `jj --no-pager --color=never` (pager only
  on TTYs anyway). Some setups already do this through `JJ_CONFIG` (an extra
  config file with `ui.paginate = "never"`, `ui.color = "never"`); the flags
  are then redundant but harmless.
- **Check state before & after:** `jj st`, then `jj diff` / `jj diff -r <rev>`.
- **Commit style, pick one:** `jj commit -m "msg"` (commit + fresh `@` on
  top; accepts filesets) OR `jj describe -m "msg"` then `jj new`. Recommended
  for agents: `jj commit -m`. Keep descriptions non-empty before push.
- **Use `jj`, never `git`,** in jj repos. No `git add/commit/stash/reset/
  rebase/pull/push`, no `git switch`, no `git worktree`. See mapping.
- **Concurrency:** jj supports concurrent processes (ops are merged); `jj
  workspace update-stale` if a workspace goes stale. **Never share one working
  copy among parallel agents — use `jj workspace`.** See OpenCode workspaces
  below.

## OpenCode workspaces (parallel agents)

- OpenCode worktrees in jj repos are colocated `jj workspace`s created by the
  `jj` OpenCode plugin (`jj workspace add --colocate`). Inspect them with `jj
  workspace list` and `jj log -r 'working_copies()'`.
- The operation log is shared across all workspaces: never run a blind `jj
  undo` or `jj op restore`, and check which sibling workspaces are affected
  before squashing/absorbing/rebasing a shared mutable parent (`jj log
  --no-graph -r '(@-:: & working_copies()) ~ @'`).
- Do not run `jj workspace update-stale` casually: it can delete
  unsnapshotted/modified files in the stale workspace. Snapshot first and treat
  recovery as an explicit decision.
- Use `--ignore-working-copy` for read-only polling/monitoring so background
  reads do not create operations or race an active agent.
- Remove finished workspaces with `jj workspace remove <name>` from outside
  them (never remove the workspace the current session is running in). Do not
  `rm -rf` a workspace directory or forget one that an OpenCode session is
  still using.

## Everyday workflows

**Start work:** `jj st`; `jj new main` / `jj new trunk()`; edit; `jj st`;
`jj diff`.

**Commit:** `jj commit -m "<msg>"`, or `jj describe -m "<msg>"` + `jj new`.
Reword: `jj describe @- -m ...`. Clear `@`: `jj restore`. Drop `@`:
`jj abandon`.

**Amend current change:** just edit files (auto in `@`); `jj squash -m` (move
`@` into `@-`); `jj restore <paths>`; `jj squash -k`; `jj squash --from @-`
(squash parent into `@`); `jj squash -f <a> -t <b>`; `jj squash <filesets>`;
`jj absorb` (fold `@`'s changes into the mutable stack automatically).

**Rework an earlier change:** `jj edit <rev>`; edit; `jj new` back; or `jj
squash -f @ -t <rev>`; `jj restore -c <rev>`; `jj revert -r <rev> -B @`;
`jj rebase -s/-b/-r <rev> -o <dest>` (+`-A/-B`); `jj split <filesets> -m` /
`jj split -r <rev>` / `jj split -p`; `jj duplicate <src> -o <dst>`; `jj
simplify-parents`; `jj metaedit`; `jj converge` (divergent changes).

**Format:** **run `jj fix` before every push** so formatting fixes land in the
changes being pushed. `jj fix` runs the formatters configured in `fix.tools` over the
changed files of mutable changes (default `reachable(@, mutable())`, or the
`revsets.fix` setting) and auto-rebases descendants without new conflicts. Use
`jj fix -s <rev>` for one change and its descendants, `jj fix <filesets>` to
limit files, `--include-unchanged-files` for all files. Review with `jj op show
-p`; undo with `jj undo`. No tools configured = no-op; check `jj config get
fix.tools`. A `Failed to start …` warning means a configured tool was not found
on PATH (e.g. the dev shell isn't active in a non-interactive tool shell): `jj fix`
exits 0 having changed nothing, so fix the PATH / enter the dev shell and rerun —
never treat it as success or skip formatting.

**Stash equivalent:** none needed. `jj new @-` leaves old change as sibling;
`jj edit <old>` returns. No `git stash`. (Official mapping: `git stash`→`jj
new @-`, pop→`jj edit`.)

**Merge:** `jj new @ <A>` merges `<A>` into `@`; `jj rebase -o`. Conflicts
don't block; resolve in `@` or the merge commit.

**Sync with remote (git-backed):** `jj git fetch [--remote]`; rebase `jj
rebase -s @ -o trunk()` / `jj rebase -b <name> -o trunk()`; then `jj fix`,
then `jj git push`. Pull = `jj git fetch` + `jj rebase`. `jj git remote add <name> <url>`.
`jj git clone <src> <dst>`.

**Before pushing:** `jj fix` (no-op if `jj config get fix.tools` is empty),
then `jj st` / `jj diff` to review the result, then `jj git push --dry-run`.
`jj fix` rewrites mutable changes, so run it before moving bookmarks to them.

**Push & PR bookmarks:** `jj bookmark set <name> -r @` / `jj bookmark create
<name> -r @`; `jj git push --bookmark <name>`; quick: `jj git push -c @`
(auto bookmark `push-<change-id>`; `templates.git_push_bookmark`; `--named
name=@`); `jj bookmark advance` (+ `revsets.bookmark-advance-to`); `jj git
push --all | --tracked | --deleted | --dry-run | --remote <r>`. Track:
`jj bookmark track <name> --remote origin`. Delete: `jj bookmark delete` +
`jj git push --deleted`. `jj bookmark set|move` move
backwards or sideways with a warning (0.48+; `--allow-backwards` is a deprecated no-op).

**Push safety (jj refuses by default; do NOT blindly force):** on concurrent
change, `jj git fetch` then retry (force-with-lease-like, not raw force);
**empty description blocked** (`--allow-empty-description`); **conflicts
blocked** (`--allow-conflicts`); **private blocked** (`git.private-commits`,
`--allow-private`); immutable commits not rewritten; bookmark conflicts must
be resolved; `--dry-run`. Prefer `jj git push -c @` for fresh PRs.

## Conflicts

- `jj st` lists conflicted files/commits; `jj resolve --list`. `jj log -r
  conflicts()`.
- **Resolve by EDITING files**, removing all conflict markers; verify `jj st`
  shows no conflicts; `jj squash` if needed. Operations auto-continue; no
  `--continue`. `jj resolve` (TUI) — avoid in agents; use `jj resolve --tool`.
- **Back out:** `jj restore -c <rev>`, `jj restore <paths>`, `jj undo`.
- Conflicted `@` blocks nothing locally but blocks push. `jj converge` for
  divergent (not conflicted) changes.

## Undo & recovery

- `jj undo` / `jj redo` (last op); `jj op log` → `jj op restore <op-id>`;
  `jj op revert <op-id>`; `jj op show` / `jj op diff`; `jj --at-op=<id> ...`.
- `jj restore [--from X] [--to Y] [paths]`; `jj restore -c <rev>`; `jj
  abandon`; `jj evolog -r
  <change>`; `jj file annotate <path>`; no reflog scavenging. Recovery creates
  a new op; `jj undo` again to reverse. `jj abandon` recovery = `jj op
  restore` / `jj undo` / `jj edit`.
- `jj op restore` vs `jj restore`: op-level vs file-content-level.

## Revsets (subset; `jj help -k revsets`)

`@`, `@-`, `@+`, `@--`, `@++`, `root()`, `trunk()`, `::x`, `x::`, `::`,
`x..y`, `x..`, `..y`, `..`, `heads()`, `roots()`, `bookmarks()`, `tags()`,
`remote_bookmarks()`, `mutable()`, `immutable()`, `mine()`, `empty()`,
`conflicts()`, `description()`, `author()`, `committer()`, `files()`,
`diff_lines()`, `present()`, `ancestors`, `descendants`, `~`, `&`, `|`, `-`.
Quote revsets containing specials. `jj log -r '<revset>'`, `jj log
--no-graph -T ...`, `-n`. Use change IDs, not SHAs, when possible.

## Git → jj quick map

- `git add` → (nothing) · `git rm` → `rm` · `git rm --cached` → `jj file untrack`
- `git commit` → `jj commit -m` / `jj describe -m`+`jj new` · `--amend` →
  `jj squash -m` / edit in `@` · `git commit --amend --only` → `jj describe @-`
- `git reset --hard` → `jj restore` / `jj abandon` · `git reset --soft
  HEAD~` → `jj squash --from @-` · `git restore <p>` → `jj restore <p>`
- `git stash` → `jj new @-` · pop → `jj edit`
- `git switch -c X main` / `checkout -b` → `jj new main` + `jj bookmark
  create X` · `git checkout <rev>` → `jj new <rev>`
- `git branch` → `jj bookmark list/create/move/set/delete` · `git rebase` →
  `jj rebase -s/-b/-r -o` (+`-A/-B`) · `git rebase -i` → `jj squash`, `jj
  split`, `jj rebase -r`, `jj arrange` (avoid `arrange` in agents)
- `git merge A` → `jj new @ A` · `git cherry-pick` → `jj duplicate <src>
  -o <dst>` · `git revert X` → `jj revert -r X -B @`
- `git pull` → `jj git fetch` + `jj rebase` · `git push` → `jj git push
  [--bookmark|-c|--named]` · `git worktree` → `jj workspace`
- `git log --oneline --graph` → `jj log -r ::@` / `jj log` · `git show` →
  `jj show` · `git blame` → `jj file annotate` · `git diff HEAD` → `jj diff`
- `git init` → `jj git init [--no-colocate]` · `git remote add` → `jj git
  remote add`. (Full table: docs.jj-vcs.dev/latest/git-command-table/)

## Don't

Rewrite immutable commits · push conflicted/empty/private commits (without
explicit `--allow-*` after thought) · push without running `jj fix` first ·
`git add/commit/stash/reset/rebase/
push` in a jj repo · run `git` mutations on `.git` in a colocated repo ·
open interactive editors (`-m` always) · use `-i`/TUI commands in agents ·
share one working copy across concurrent agents · blindly `jj op abandon` /
`--ignore-immutable` / `--no-integrate-operation` · `jj op restore` over
others' work. When unsure, `jj st` + `jj op log` + `jj undo`.

## Help

`jj <cmd> --help`, `jj help -k bookmarks|revsets|templates|filesets|glossary|
config|tutorial`, `jj config list`, `jj --version`. Written for **jj 0.48.0**
(commands stable across recent versions; verify `jj --version`). Docs:
<https://docs.jj-vcs.dev>.
