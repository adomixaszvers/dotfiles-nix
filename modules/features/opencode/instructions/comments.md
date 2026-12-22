# Comments

Do not add comments to code unless one of these applies:

- the comment redirects the reader to another place in the code
- the comment references an issue or ticket in a tracker

If neither applies, let the code explain itself instead (better names, clearer structure).

Tool directives are not prose comments and stay allowed: `keep-sorted` markers,
`# shellcheck disable=...`, `# nixfmt-...`, `# stylua: ...` and similar linter/formatter macros.
