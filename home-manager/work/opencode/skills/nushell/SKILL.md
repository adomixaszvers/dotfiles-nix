---
name: nushell
description: >-
  Use whenever nushell or nu is mentioned, including Nushell/Nu shell commands,
  `nu`, `.nu` scripts/modules, pipelines, custom commands, configuration,
  modules, testing, or MCP usage. Verify version-sensitive syntax against the
  installed or project-pinned Nushell version, prefer Nushell idioms over
  Bash/POSIX translation, and use the `nu` MCP server when available.
---

# Nushell / Nu

## Inspect before changing

1. Check the project-pinned Nushell version or run `version`. Preserve existing
   conventions in `.nu` scripts, modules, configuration, aliases, and custom
   commands.
2. Identify which startup configuration applies. Common files are `env.nu`,
   `config.nu`, `login.nu`, and user-autoload `.nu` files. Relevant locations
   and settings include `$nu.default-config-dir`, `$nu.config-path`,
   `$nu.env-path`, `$nu.user-autoload-dirs`, `$nu.vendor-autoload-dirs`, and
   `$env.config`.
3. Do not print, copy, or commit secrets from environment or configuration
   files. Do not rewrite user configuration merely to test an idea; use scratch
   files or scratch evaluations first.
4. Nushell is not Bash or POSIX shell. Do not blindly translate `2>&1`, `$?`,
   `echo`, `sed`, `grep`, `head`, `tail`, `find`, environment syntax, quoting,
   globs, or pipeline conventions. Verify Nushell syntax and semantics.

## `nu` MCP server

When the `nu` MCP server is available, prefer its tools for Nushell-specific
checks:

- `list_commands`: list commands, optionally filtering by name, description, or
  search terms. Distinguish Nushell commands from external programs.
- `command_help`: inspect a command's usage, description, details, flags, and
  positional parameters. Pass full names including subcommands, such as
  `str replace`. Evaluate `help <name>` when input/output types and examples are
  needed.
- `evaluate`: run the smallest scratch check. Successful results are structured
  records containing fields such as `cwd`, `history_index`, `timestamp`, and
  either `output` or `note`. Inspect returned errors instead of guessing.
- Do not cap a live pipeline with `head`, `tail`, `first`, `last`, `take`, or
  similar commands. Run it uncapped, then slice the saved `$history.N` result.
  Re-index `$history` by the returned `history_index`, not `$history | last`.
  Large output may be truncated in the response while remaining in `$history`.
- Use `complete` for external commands when separate `stdout`, `stderr`, and
  `exit_code` are needed. Keep streams separate unless interleaving matters.
  Nushell uses `o>`, `o>>`, `ignore`, `o+e>`, `o+e>|`, and related redirection,
  not Bash `2>&1`. Do not merge streams without a reason.
- Variables and environment changes can persist across `evaluate` calls, but
  external processes receive environment variables, not Nushell `let`-bound
  variables. Use absolute paths when possible. Run long-lived commands in a
  background job; check whether a call was promoted before assuming it finished.

If `nu` MCP is unavailable, use a local `nu` binary if present (`nu -c ...` or
`nu script.nu`, plus `help <name>`), or say which checks could not be run. Do
not claim a Nushell example or test passed unless it was actually evaluated.

## Core Nushell syntax

- Pipelines pass structured values. Prefer idiomatic commands and transformations
  over shelling out or reimplementing filtering in text. Common forms include
  `ls | where size > 1mb | select name size`, `open --raw`, `from json`,
  `to json`, `get`, `select`, `each`, `where`, `sort`, and `group-by`. Verify
  exact flags and types for the active version.
- Custom commands use `def`. Parameters can include required and optional
  positionals, typed values, switches, flag values, and defaults; pipeline input
  is `$in`. The last expression is the output. An optional input/output signature
  has the form `def name [parameters]: input -> output { ... }`.
  ```nu
  def double []: int -> int { $in * 2 }
  21 | double  # => 42
  ```
- `def --env` preserves environment changes. `def --wrapped` passes unknown
  flags through `...rest`, when that pattern is required.
- Inside modules, use `export def`, `export def --env`, `export-env`, and related
  exports only when supported by the active version. Load exports with `use`;
  run a file with `source` only when its evaluation in the current scope is
  intended. Check name collisions.
- Use Nushell interpolation and quoting rather than Bash interpolation. In
  Nushell, `$"..."` and `$'...'` interpolate expressions in parentheses;
  `'...'` and `"..."` quote ordinary strings, while `r#'...'#` quotes raw
  strings. Verify escaping for the target version.
- Environment variables live under `$env`. Optional variables can use
  `$env.VAR? | default "fallback"`. Do not use Bash `${VAR:-...}` syntax.
- Keep scripts and modules explicit about input/output types where useful, and
  run `help <name>`, parser checks, or the repository's existing Nushell tests
  before reporting success.

## Scope

Make the smallest Nushell-specific change. Do not convert an entire shell setup,
rewrite user config, install packages, update dependencies, or change unrelated
OpenCode/MCP settings. When a request concerns OpenCode configuration itself,
preserve unrelated settings and inspect current OpenCode schema/docs before
editing.
