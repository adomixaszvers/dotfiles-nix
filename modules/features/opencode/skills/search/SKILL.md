---
name: search
description: >-
  Find files and search file contents with `fd` and ripgrep (`rg`). Use for
  locating files by name or glob, grepping code, filtering by type, and
  ignore-aware searches instead of `find` or `grep -r`. Both respect
  `.gitignore` and `.ignore`; `--hidden` / `--no-ignore` override. Prefer the
  built-in `glob`/`grep` tools for simple queries when available.
---

# Search with `fd` and `rg`

Prefer `fd` to find files/directories and `rg` to search file contents. Both
are already installed. They respect `.gitignore`, `.ignore`, and skip hidden
files by default. Quote patterns to avoid shell expansion, use `--` before a
pattern that starts with `-`, and remember both use regex by default (`-F` /
`--fixed-strings` for literal text).

## `fd` — find files

- `fd PATTERN [PATH...]`: regex on the file name, recursive; `fd . PATH` lists
  everything under `PATH`; `fd -g 'glob'`; `fd -F`; `fd --exact`;
  `fd --and PATTERN`.
- `fd -e EXT`; `fd -t f|d|l|x|e`; `fd -d N`; `fd --min-depth` /
  `--max-depth`; `fd -p` full-path matching; `fd -a` absolute paths.
- `fd -H` hidden; `fd -I` no-ignore; `fd -u` both; `fd -E GLOB` exclude;
  `fd -L` follow symlinks; smart case by default (`-s` / `-i` to force).
- `fd --print0` / `-0`; `fd -x CMD` per result; `fd -X CMD` once with all;
  `fd --list-details`.
- Ignore files: `.gitignore`, `.ignore`, `.fdignore`, global ignore.
  `--no-ignore-vcs`, `--no-require-git`, `--no-ignore-parent`.

## `rg` — search file contents

- `rg PATTERN [PATH...]`; `-e PATTERN`; `-f FILE`; `-F`; `-i` / `-s` / `-S`;
  `-w`; `-x`; `-v`; `-m N`; `-P` / `--pcre2`; `-U` multiline; `-z`.
- `-g '*.nix'` / `--glob`; `-t TYPE` / `-T`; `--type-list`; `--files`;
  `-l` / `--files-with-matches`; `--files-without-match`; `-c`;
  `--count-matches`; `-o`; `-r REPLACEMENT` (output only; no in-place edit);
  `--json`; `--null`.
- `-n` / `-N`; `-C N`; `-A` / `-B`; `-a` (binary as text); `--no-messages`.
- `--hidden`; `--no-ignore`; `-u` / `-uu` / `-uuu`; `--no-ignore-vcs`.
  Ignore files: `.gitignore`, `.ignore`, `.rgignore`, `.git/info/exclude`,
  global gitignore. `rg --files` lists candidate files.
- Hidden directories such as `.jj` and `.git` are skipped unless `--hidden`;
  in this colocated jj repo `.jj` is not searched by default.

## Combining

- Prefer `rg` filters over piping `fd` into `rg`: `rg PATTERN -g '*.nix'` or
  `rg PATTERN -t nix`.
- `fd -e nix -x rg PATTERN` to search only matching files;
  `fd -t d ...` for directories; `rg --files | rg ...` to match file names;
  `fd --print0 | xargs -0 ...` for NUL-safe pipelines.
- `rg` does not edit files in place. Pipe `rg -l` to `xargs sed -i` (or
  another editor) only when the user asked for edits, and show the commands
  first.
