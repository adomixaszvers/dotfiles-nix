---
name: intellij
description: Use the `intellij` MCP server (JetBrains IDE with its MCP server at http://127.0.0.1:64342/stream) for code work in the project open in the IDE. Prefer IDE semantic tools over shell equivalents when a project, or part of it (e.g. Java/Kotlin), is open in IntelliJ: symbol and text search, library sources, call hierarchy, inspections, safe refactoring, build, run, test, debug, coverage, inspection.kts, and database tooling. Fall back to shell when the MCP server is unavailable or a tool is unsupported.
---

# IntelliJ MCP

Use the `intellij` MCP server instead of Linux shell commands for code work when the IDE is running and a project (or part of a project, e.g. Java/Kotlin) is open in it. **Check reachability first:** if a call errors saying the server is disconnected or the tool is unknown, say so once and fall back to shell/read tools; don't retry blindly. `execute_tool` can invoke any IDE tool dynamically.

## Setup expectations

- JetBrains IDE (here IntelliJ IDEA) running with its MCP server enabled; transport at `http://127.0.0.1:64342/stream`; no OAuth.
- Capability depends on IDE edition and plugins; unsupported tools return errors. Database tools need configured connections; Jupyter needs a kernel; profiling needs the matching IDE.
- Almost every tool accepts `projectPath`. **Always pass it when known** (project root; your current directory if nothing better). Reduces ambiguous calls.

## Tool map

- **Find**: `search_symbol` (classes/methods/fields), `search_text`, `search_regex`, `search_file`, `list_directory_tree`.
- **Read**: `read_file` (project + library sources + decompiled classes in jars/jrt), `get_all_open_file_paths`. `open_file_in_editor` only on request. Don't use shell `cat`/`grep`/`find` for code in the IDE project.
- **Understand**: `get_symbol_info`, `analyze_calls` (call hierarchy; page with `treePath`/`childOffset`), `generate_psi_tree`, `get_project_modules`, `get_project_dependencies`, `get_repositories`.
- **Problems**: `get_file_problems`, `lint_files`; custom `inspection.kts`: `run_inspection_kts`, `run_inspection_kts_project`, `compile_inspection_kts`, `generate_inspection_kts_api`, `generate_inspection_kts_examples`.
- **Edit**: `apply_patch`, `create_new_file`, `rename_refactoring`, `optimize_imports`, `reformat_file`, `convert_java_to_kotlin`.
- **Build/run/test**: `build_project`, `get_run_configurations`, `execute_run_configuration`, `execute_terminal_command`.
- **Coverage**: `coverage_run_configuration`, `coverage_get_status`, `coverage_get_stats`, `coverage_get_file`.
- **Debug**: `xdebug_*`, `jvm_debug_*`.
- **Database**: `list_database_connections`, schema tools, `execute_sql_query`, `execute_cross_db_query`, `preview_table_data`, `fetch_query_result`, `export_query_result`, `import_data`, …
- **Jupyter/Python/Go**: `*notebook*`, `get_python_environment`, `*profil*`, …

## Preferred workflows

**Locate → understand → edit safely**

1. `search_symbol`/`search_text`, then `get_symbol_info`, then `analyze_calls`. Prefer these over usage search/regex when evaluating real call relationships.
2. Read with `read_file`, not shell.
3. Edit with `apply_patch`. For renames use `rename_refactoring` with `preview=true`, apply, then `optimize_imports`. For formatting `reformat_file`.
4. After edits: `lint_files`/`get_file_problems`, then **`build_project`**, then run tests via `get_run_configurations` + `execute_run_configuration`. Fix reported problems before moving on.

**Refactor caveats**

- `rename_refactoring` preview first; check everything still compiles.
- `convert_java_to_kotlin` is DESTRUCTIVE in-place; `.java`→`.kt`, cross-file rewrites; read every `externalUsageFiles` entry and re-check; verify `build_project`; Kotlin must be configured.
- `optimize_imports` removes unused + reorders; never adds missing imports.

**Custom inspections (`inspection.kts`)**: `generate_inspection_kts_api` → `generate_inspection_kts_examples` → `compile_inspection_kts` → `run_inspection_kts` → `run_inspection_kts_project`; PSI helpers `generate_psi_tree`. Java/Kotlin only.

**Debug**: `xdebug_start_debugger_session` (or `xdebug_attach_to_process`), `xdebug_set_breakpoints`, `xdebug_control_session`, `xdebug_get_stack`, `xdebug_get_frame_values`, `xdebug_evaluate_expression`, `xdebug_run_to_line`; don't kill/restart the user's sessions.

**Database**: `list_database_connections` first; `introspect_schema` if `isIntrospected=false`; read-only preferred; **writes need user consent**; `execute_sql_query` one statement, 10-row cap → `fetch_query_result`; `execute_cross_db_query` DuckDB; `cancel_sql_query` long runs; `export_query_result` after `list_data_extractors`. **Don't ask for secrets**; credentials go in the IDE UI. If the user doesn't ask for query results, hand them the SQL. **Only run non-destructive test queries.**

**VCS**: these tools are convenience; use the repo's real VCS (in a `.jj/` repo use `jj`, never `git` mutations; see the `jujutsu` skill). Don't rewrite shared history. Changelists are for grouping your own pending changes.

## Shell vs IDE terminal

Prefer the harness shell for shell work. `execute_terminal_command` runs in the IDE terminal, needs user confirmation unless "Brave Mode", truncates at 2000 lines. Use it only when the IDE environment specifically matters.

## Don't

- Disturb the user's open editors/sessions; don't kill notebooks/debug sessions; don't open files unprompted.
- Destructive DB writes, schema changes, or `import_data` without explicit user request and consent.
- Retry a failing/disconnected server blindly; fall back to shell and say so once.
