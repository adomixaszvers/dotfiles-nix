# Executable search

Use this instruction together with `search` for repo-local files and `nixpkgs` for package-provided executables.

## Repo-local executables

Find executable-bit files, shebang scripts, and shell scripts in this repository with `fd -t x`, `fd -t f`, and `rg`; use `search`. Do not scan `/nix/store`.

## Package-provided executables

When a command or binary is not already on `PATH`, or you need to know which nixpkgs package provides it, use `nixpkgs`.

- Prefer `nixos` MCP `nix`: `{"action":"search","query":"PROG","type":"programs"}`.
- Confirm package attribute path, version, channel, and `nixpkgs` source.
- Verify locally with `nix eval`, `nix search`, `nix-locate`, or `nh home build`; do not run `nh home switch`.
- If `nixos` MCP is unavailable, say so once; fall back to `nix search nixpkgs PROG`, `nix eval`, `nix-locate`, `nix repl`.
- Never scan `/nix/store`; no `find`, `fd`, `rg`, `grep -r`, `ls -R`, `ls /nix/store`, or shell globs inside `/nix/store` to discover packages or binaries.
- Reading a known store path is not discovery; use `nixos` `nix` `action=store`, `nix eval`, `nix build --print-out-paths`, `nix path-info`, `nix-store -q`, or exact `read`.
