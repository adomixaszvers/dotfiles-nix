# CodeGraph

Use the `codegraph` MCP tools when a project has a `.codegraph/` index; they replace a grep + read loop with one call.

## When to use

- For structural questions ("how does X work", "where is Y used", "what calls Z", "what breaks if I change W"), call `codegraph_codegraph_explore` with `projectPath` set to the project root.
- Pass `projectPath` explicitly: the server may have started somewhere without an index and has no default project.
- Use `codegraph status <path>` if unsure whether a project is indexed.
- Use your built-in tools (`rg`, `read`, `glob`) for exact-string searches, for projects without `.codegraph/`, and for files CodeGraph reports as pending or excluded.

## Rules

- Do not run `codegraph init` (or otherwise index a project) without asking the user first; indexing is the user's decision.
- Do not re-read files CodeGraph already returned: its output is the verbatim, current source.
- Do not point CodeGraph at sensitive directories such as `~/.config`, `~/.ssh`, `~/.gnupg`, or `~/.aws`; it refuses them by design.
