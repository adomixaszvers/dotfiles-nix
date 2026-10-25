---
name: nixpkgs
description: >-
  Find nixpkgs packages with the `nixos` MCP server: check a package exists in a
  channel, get its attribute path, version, homepage, license, provided programs,
  binary cache, or version history, and locate nixpkgs source. Use for any
  package-name, `pkgs.*`, `nixpkgs#`, or /nix/store question. Package lookup
  goes through `nixos` MCP (`nix`, `nix_versions`); NEVER run `find` (or `fd`,
  `rg`, `ls -R`, `glob`, `grep -r`) inside `/nix/store`, and never scan
  `/nix/store` to find packages. Fall back to `nix search` / `nix eval` only if
  the `nixos` MCP server is unavailable.
---

# nixpkgs package lookup — nixos MCP first

Always use the `nixos` MCP server's `nix` tool (and `nix_versions`) for nixpkgs
questions; training data lags nixpkgs. Do not guess package names, attribute
paths, versions, or channels.

## Find a package

Intent -> call on `nixos` `nix` (copy shapes exactly; omit unused fields):

- "search for package X"          -> `{"action":"search","query":"X","type":"packages"}`
- "is package X in channel Y?"    -> `{"action":"info","query":"X","type":"package","channel":"Y"}`
- "which packages provide prog?"  -> `{"action":"search","query":"prog","type":"programs"}`
- "get option details for X"      -> `{"action":"info","query":"X","type":"option"}` / `action=search type=options`
- "does X have a binary cache?"   -> `{"action":"cache","query":"X"}` (`version`, `system` optional)
- "which channels / pinned rev?"  -> `{"action":"channels"}`
- version history ("when was X added?", "which commit shipped X Y?")
                                  -> `nix_versions {"package":"X","version":"Y","limit":10}`

Channels: `unstable` (default; matches this flake's
`nixpkgs = github:NixOS/nixpkgs/nixos-unstable`), `stable`, or `25.05`-style.
`info` matches exact attribute path first, then exact pname; canonical attribute
wins on collisions. This repo pins `nixpkgs` and builds `pkgs`/`unstable` from
it with extra `config`, so an attribute existing upstream may still need
allowlisting (`allowUnfreePredicate`, `permittedInsecurePackages` in
`config.nix`) here; check `nix eval` / `nh home build`, don't assume.

## /nix/store rules — hard lines

`/nix/store` is a huge content-addressed store; humans don't search it and
neither do you.

- NEVER run `find /nix/store ...`. No exceptions.
- NEVER run `fd`, `rg`, `grep -r`, `ls -R`, `ls /nix/store | ...`, shell globs
  (`/nix/store/*`, `**`), or the `glob`/`grep` tools on `/nix/store`, to locate
  packages, derivations, source trees, or outputs.
- Finding WHICH store path a package has: use `nixos` `nix` (`action=info` /
  `action=search`), or `nix eval`, `nix build --print-out-paths`,
  `nix path-info`, `nix-store -q`, `nix-store -qR`. Never discover it by
  listing `/nix/store`.
- Reading a KNOWN store path: `nixos` `nix`
  `{"action":"store","type":"ls","query":"/nix/store/..."}` / `type=read`, or
  the read tool on the exact path. Listing a store directory is for inspecting
  one known output, never for searching.
- Finding files inside nixpkgs source: `nixos` `nix`
  `{"action":"flake-inputs","type":"ls","query":"nixpkgs"}` / `type=read`, or
  read `<nixpkgs-outPath>/...` once `nix eval` printed it.

## Fallback when the MCP server is unavailable

Say so once, then: `nix search nixpkgs <term>`, `nix eval nixpkgs#<attr>.version`,
`nix-locate`, `nix repl`. Still no `find` / `fd` / `rg` in `/nix/store`.
