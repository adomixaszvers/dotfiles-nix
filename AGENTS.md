# AGENTS.md

## Project

Personal NixOS + home-manager dotfiles, packaged as a single Nix flake ("My dotfiles").
Flake description: `My dotfiles`. Systems: `x86_64-linux` only. Built with `flake-parts`.
nixpkgs input: `github:NixOS/nixpkgs/nixos-unstable` (everything follows it).
Resolve a flake input to its locked revision through this flake's lockfile — e.g. `nix flake metadata --json --inputs-from . <input>` — never by lockfile node name or bare registry name. Node names are arbitrary collision labels (with numeric suffixes); input names are the stable identifiers, and `--inputs-from .` is what ties resolution to the local lock.

- Flake outputs are wired in `flake.nix`, which imports:
  `clan-core.flakeModules.default`, `inputs.home-manager.flakeModules.home-manager`, `(inputs.import-tree ./modules)`.
- Everything under `modules/` is a flake-parts module (the dendritic pattern): a file sets its outputs
  under `flake.*` (or `perSystem.*`), and import-tree imports every `.nix` file below `modules/`.
  `_`-prefixed files and directories are skipped, so they can hold plain modules or assets.
- `pkgs` is built per system:
  `pkgs = import nixpkgs { inherit system; config = import ./config.nix; }`.
  The NixOS hosts use that same instance (`nixpkgs.pkgs = sharedPkgs` in `modules/nixos/base.nix`),
  so set nixpkgs config (unfree allowlist, insecure packages) in `config.nix`, not with `nixpkgs.config`
  or `nixpkgs.overlays` in a host (NixOS rejects the former next to `nixpkgs.pkgs`; per-host overlays are ignored).
- Non-flake entry points: `default.nix` / `shell.nix` / `flakeCompat.nix` (flake-compat shims); `repl.nix`.
- `.envrc` runs `use flake` (direnv); `.editorconfig` has `root = true`.

## Repository layout

- `flake.nix` — flake inputs/outputs. The formatter (`biome`, `deadnix`, `keep-sorted`, `nixfmt`, `shellcheck`,
  `statix`, `stylua`) is `pkgs.treefmt.withConfig` in `modules/treefmt.nix`; Biome covers JS/TS/CSS, leaving
  generated JSON alone.
- `modules/` — the dendritic root, imported by import-tree:
  - `modules/features/` — home-manager features, one flake-parts module per file defining `flake.homeModules.<name>`
    (`cli/`, `gui/`, `wm/`, `common.nix`, `nixbotJobs.nix`, ...).
  - `modules/homes/` — home profiles; `default.nix` builds `flake.homeConfigurations` (names and aliases are in the
    file) and registers `flake.homeModules.kerberos`. `work/` is split by concern.
  - `modules/nixos/` — the NixOS side. `default.nix` holds the clan inventory (`flake.clan`); every other file is a
    shared NixOS module exposed as `flake.nixosModules.<name>` (derived from the files, there is no manual list).
  - `modules/packages/` — custom packages, one flake module per package (`perSystem.packages.<name>`);
    a multi-file package is a directory with `default.nix` as the module. `myPkgs` in home-manager is `self'.packages`.
  - `modules/shared/` — concerns shared by home-manager and NixOS (`gc`, `nix-registry`, `sops`), each defining both
    `flake.homeModules.<name>` and `flake.nixosModules.<name>`.
  - `modules/treefmt.nix` — the formatter (`pkgs.treefmt.withConfig`) and `checks.treefmt`; the dev shell uses
    `self'.formatter`.
- `nixos/` — what is still host-level plain NixOS: `common.nix` (plain module, usable during installation) and
  `pi/` (legacy non-clan config, not in `flake.nixosConfigurations`).
- `machines/<clan machine name>/` — per-host configuration (clan imports `configuration.nix` and picks up
  `facter.json`; `filesystems.nix` holds filesystems and swap). Hardware comes from `facter.json`: refresh it with
  `clan machines update-hardware-config <name>`. It covers hardware detection only, not filesystems, swap, kvm
  modules, the NVIDIA driver or userspace GPU drivers — those stay hand-written.
- `vars/` and `sops/` — clan vars (encrypted values, public vars) and registered machines/users; see Secrets.
- `pkgs/` — packages commented out of the output set; active ones live in `modules/packages/`.
- `modules/wrappers.nix` (`nix-wrapper-modules`), `modules/devshells.nix` (default dev shell; WM shells live in their
  WM modules).
- `nixbot.toml` — CI selects the `nixbotJobs` attribute; jobs are contributed by the module that owns
  the concern via `perSystem.nixbotJobs` (option declared in `modules/features/nixbotJobs.nix`):
  `modules/nixos/default.nix` (machines), `modules/features/packages/ci.nix`, `modules/devshells.nix`,
  `modules/homes/default.nix`, and `flake.nix` (checks).
- `config.nix` — nixpkgs `config`: `allowUnfreePredicate` allowlist (`# keep-sorted`), `permittedInsecurePackages`,
  `vim.ftNix = false`.
- `installers/` — separate NixOS installer flake, deliberately outside `nixbotJobs` and `nix flake check`;
  never commit its `flake.lock` (gitignored).
- secrets: `hm-secrets/`, `secrets/`, `machines/**/secrets`, `.sops.yaml`; public key material: `keys/` (see Secrets).

## Common commands

Run inside the dev shell: `nix develop`.

Agent/tool shells are non-interactive (a dev shell doesn't persist between
calls): run devshell-only commands — `jj fix`, `treefmt`, `clan`, `sops`, `age` —
via `nix develop -c <cmd>` (directly if `IN_NIX_SHELL` is set). For several
commands wrap once: `nix develop -c bash -c '<cmd1> && <cmd2>'` — never
`nix develop -c cmd1 && cmd2` (the second runs outside). Plain `jj`/`nix` need no
wrapping. `jj fix`'s formatter is bare-name `treefmt`, only on the devshell PATH
(`modules/features/cli/jujutsu.nix`): its `Failed to start treefmt` warning
(exit 0, "Fixed 0 commits") means wrong shell — rerun wrapped.

```sh
nix develop -c jj fix # format changed files via fix.tools (needs devshell PATH)
nix build .#checks.x86_64-linux.treefmt # non-mutating format/lint check (also in nix flake check)
nix fmt                 # format whole repo via treefmt (mutates files)
nix flake check         # evaluate + build flake checks
nix-instantiate --parse # syntax check a .nix file (CI parses every .nix)
nix build .#<package>   # a package from `modules/packages/` or the wrappers
nix build .#nixosConfigurations.<host>.config.system.build.toplevel
```

## Applying configurations

**Never switch configurations persistently.** Applying a NixOS or Home Manager configuration
is done by the user, not by agents: no `nh os switch`, `nh home switch`, `nixos-rebuild switch`,
`home-manager switch`, or equivalent. For working changes, `nh os test` (on the host you are
running on) is preferred over `switch`: it boots a test generation without changing the default.
Otherwise verify without activating: `nix build .#checks.x86_64-linux.treefmt`, `nix flake check`,
`nix-instantiate --parse`, and `nh os build` / `nh home build` **only for the host you are
running on**. Do not build another host's configuration: it copies that host's whole closure
(many GiB) into the local store for no benefit. For other hosts use evaluation only (e.g.
`nix eval .#nixosConfigurations.<host>.config.system.build.toplevel.drvPath`) or leave the
build to CI/nixbot.

Configuration names come from `modules/homes/default.nix` / `modules/nixos/default.nix`;
the user applies them with `nh os switch` / `nh home switch .#<name>` (on the current host `nh`
detects the machine, so `.#<host>` is usually unnecessary; nh handles privilege elevation itself;
it is on PATH, not in `nix develop`).

`.dir-locals.el` sets `projectile-project-compilation-cmd` to `hm-switch` (user-invoked editor integration; agents must not run it).

Secrets tooling in the dev shell: `sops`, `age`. `.sops.yaml` defines PGP/age recipients per `path_regex`.

## Conventions

**Nix**
- Format with `nixfmt`; 2-space indent; LF; final newline; UTF-8 (`.editorconfig`).
- Must be `statix`-clean and `deadnix`-clean; `hardware-configuration.nix` files are exempt from statix.
- Keep lists sorted; wrap sortable regions in keep-sorted marker comments (see `config.nix`).
- Unfree packages go in `config.nix` `allowUnfreePredicate` (keep-sorted); insecure ones in `permittedInsecurePackages`.
- Custom packages: one flake module per package under `modules/packages/<name>.nix` (a directory with `default.nix` when it
  has more files), setting `perSystem.packages.<name>`.
- New NixOS modules under `modules/nixos/`; new home-manager modules under `modules/features/`; concerns shared by both
  under `modules/shared/`.
- `specialArgs`/`extraSpecialArgs` carry `inputs`; `myPkgs`, `system` in home-manager; don't re-import nixpkgs ad hoc.

**Lua** (`modules/features/cli/_neovim`, `modules/features/wm/awesome`, ...): `stylua` - column_width 100,
Unix endings, spaces 2, `AutoPreferSingle` quotes, `call_parentheses = "Input"`.

**Shell**: `shellcheck`-clean; 2-space indent via `.editorconfig`; keep scripts `#!/usr/bin/env bash` where applicable.

**EditorConfig**: don't add subfolder entries to root `.editorconfig`; create `<subfolder>/.editorconfig` instead.

**Search**: use `rg` (ripgrep) for file contents; it respects `.gitignore`; avoid `grep -r`.

**VCS**: use `jj`, never `git`, in this colocated repo (`.jj/` + `.git/`; see the `jujutsu` skill).
`flake.lock` is committed; don't commit `result*` symlinks. Nix only sees files tracked at git HEAD:
a new file needs `jj file track <path>` (or a commit) before `nix` can evaluate it.

**Commit messages**: subject only, lowercase `scope: imperative phrase` (scope optional, no Conventional
type prefix, no period). Add a body for big changes or when outside context is needed: keep it short,
link references as `see <url>`, and focus on why rather than restating the diff. Write normal English
(no caveman compression) and no AI attribution footers unless asked.

## Secrets

- Secrets are `sops-nix`- or clan-vars-encrypted (see below). `hm-secrets/keys.yaml`, `secrets/`,
  `machines/**/secrets` are encrypted: edit with `sops`, never print/leak key material.
- `keys/` holds **public** material only, NOT encrypted secrets: top-level `*.pub` files are SSH public keys (auto-exposed as `custom.sshKeys` by `modules/nixos/ssh-keys.nix`), `keys/known_hosts/github` is a known_hosts file used by `modules/nixos/github-hosts.nix`, and `keys/signing/harmonia.pub` is the binary-cache signing public key.
- Never commit decrypted secrets, `.age` keys, or `result*`.

**clan vars** (`vars/`, `sops/`; sops backend)
- Always run clan with `SOPS_PGP_FP=C120E76F97BBAB21F04B0B11F299EE66602E7FD1` (the user's GPG key on the Yubikey)
  via `nix develop -c clan ...`, so every var is encrypted for the GPG key as well as the age keys.
- After creating or changing a var, check the fingerprint is in the secret file: `rg -c C120E76F... vars/**/secret/secret`.
- Generating a random var or `clan vars set` only encrypts (no Yubikey prompt). Anything that reads existing secrets
  (dependent generators, `clan vars get`) decrypts and prompts for the PIN, about 2 prompts per secret:
  say how many before running it.
- Values issued by other systems (tokens, OAuth secrets) are prompted vars checked by `custom.importedVars`;
  evaluation fails until the user sets them with `clan vars set <machine> <generator>/<file>`.
- `clan vars set` on a terminal opens a multiline hidden prompt whatever the declared type. Pipe single-line values
  instead, so no trailing newline is stored: `read -rs T && printf %s "$T" | clan vars set <machine> <generator>/<file>`.

## CI

- `.github/workflows/flake-check.yml`: parse every `.nix`, then `nix flake check`.
- `.forgejo/workflows/flake-updates.yaml`: weekly `nix flake update`, opens a PR and writes its description with `describe-pr.nu`.
- nixbot builds `nixbotJobs` (`nixbot.toml`).

## Keeping this file lean

AGENTS.md is loaded into every agent session, so keep it short. Add only what an agent cannot
discover quickly from the tree or would get wrong without being told: rules, traps, and
hard-won workflow details. Don't document what a file's name already says, and put deep detail
in the file it describes instead of repeating it here. When the layout changes, update this
file in the same change - and trim it while you're there.
