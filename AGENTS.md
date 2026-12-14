# AGENTS.md

## Project

Personal NixOS + home-manager dotfiles, packaged as a single Nix flake ("My dotfiles").
Flake description: `My dotfiles`. Systems: `x86_64-linux` only. Built with `flake-parts`.
nixpkgs input: `github:NixOS/nixpkgs/nixos-unstable` (everything follows it; there is no separate `unstable` set).

- Flake outputs are wired in `flake.nix`, which imports:
  `treefmt.flakeModule`, `clan-core.flakeModules.default`, `inputs.home-manager.flakeModules.home-manager`,
  `(inputs.import-tree ./modules)`, `./nixbotJobs.nix`.
- Everything under `modules/` is a flake-parts module (the dendritic pattern): a file sets its outputs
  under `flake.*` (or `perSystem.*`), and import-tree imports every `.nix` file below `modules/`.
  `_`-prefixed files and directories are skipped, so they can hold plain modules or assets.
- `pkgs` is built per system:
  `pkgs = import nixpkgs { inherit system; config = import ./config.nix; }`.
  The NixOS hosts use that same instance (`nixpkgs.pkgs = sharedPkgs` in `modules/nixos/base.nix`, `sharedPkgs` comes from the clan `specialArgs`),
  so set nixpkgs config (unfree allowlist, insecure packages) in `config.nix`, not with `nixpkgs.config` or `nixpkgs.overlays` in a host
  (NixOS rejects `nixpkgs.config` next to `nixpkgs.pkgs`, and per-host overlays are ignored).
- Non-flake entry points: `default.nix` / `shell.nix` / `flakeCompat.nix` (flake-compat shims); `repl.nix` for `nix repl`.
- `.envrc` runs `use flake` (direnv); `.editorconfig` has `root = true`.

## Repository layout

- `flake.nix` — flake inputs/outputs; treefmt (`nixfmt`, `statix`, `deadnix`, `keep-sorted`, `stylua`, `shellcheck`).
- `modules/` — the dendritic root, imported by import-tree:
  - `modules/features/` — home-manager features, one flake-parts module per file defining `flake.homeModules.<name>`:
    `cli/`, `gui/`, `wm/`, `common.nix` (the `common` profile), `nixbotJobs.nix` (the transposed `nixbotJobs` option),
    `polybar-program.nix`, `thermal-zone.nix`.
  - `modules/homes/` — home profiles. `modules/homes/default.nix` builds `flake.homeConfigurations`:
    `work`, `asus-laptop`, `t14`, `pc`, `foreign`, `deck` plus aliases `adomas@adomo-nixos`, `adomas@adomo-t14`,
    `adomas@adomo-pc-nixos`, `adomas@arch-vm`, `adomas@adomas-jatuzis-nixos`, `deck@steamdeck`;
    `home.stateVersion = "25.05"`; `extraSpecialArgs` = `inputs`, `system`, `myPkgs` (= `self'.packages`); `deck` uses `username = "deck"`.
    It also exports `flake.modules.homeManager.<name>` (`beelink`, `pi`, `kerberos`) for NixOS configs and the work config to import by name.
    `work/` is split by concern (`packages`, `tools`, `identity`, `wayland`, ...).
  - `modules/nixos/` — the NixOS side. `modules/nixos/default.nix` holds the clan inventory (`flake.clan`, see below);
    every other file is a shared NixOS module exposed as `flake.nixosModules.<name>` (the output is derived from the
    files, there is no manual list). Hosts import them as `inputs.self.nixosModules.<name>` (`inputs` is a specialArg).
  - `modules/packages/` — custom packages, one flake module per package:
    `perSystem.packages.<name> = pkgs.callPackage (...) { };`. A multi-file package is a directory with
    `default.nix` as the flake module (`sxhkd/`, `tail-volume/`). `myPkgs` in home-manager is `self'.packages`.
  - `modules/shared/` — concerns shared by home-manager and NixOS (`gc`, `nix-registry`, `sops`); each file defines
    both `flake.homeModules.<name>` and `flake.nixosModules.<name>`.
- `nixos/` — what is still host-level plain NixOS:
  - `nixos/common.nix` — plain NixOS module (usable during installation), imported by the `workstation-common` clan instance.
  - `nixos/pi/` — legacy non-clan pi config (`raspberrypi-nixos` is commented out of `flake.nixosConfigurations`).
- `machines/<clan machine name>/` — per-host configuration (clan imports `configuration.nix` and picks up `facter.json` itself;
  `filesystems.nix` holds filesystems and swap). Hardware comes from `facter.json` (nixos-facter reports, wired by clan; refresh with
  `clan machines update-hardware-config <name>` or `nix run nixpkgs#nixos-facter` as root on the host). Facter does not do filesystems, swap,
  kvm-* modules, Intel VMD, the NVIDIA driver (pc sets `videoDrivers = [ "nvidia" ]` and turns facter's graphics off, its AMD module would
  force `modesetting`) or userspace GPU drivers (`intel-gpu.nix`). There is no nixos-hardware input any more.
- `modules/nixos/default.nix` also holds the clan inventory (`clan.inventory`): the `internet` service (addresses
  `clan machines update` connects to), the `beastade` ZeroTier network (controller beelink), `clan-cache`, and machine tags.
  Two importer instances add shared modules: `base` (`inputs.self.nixosModules.base`, every clan machine: flakes, gc, nix-registry,
  sops-nix, nftables, systemd-boot) and `workstation-common` (`nixos/common.nix` (plain, usable during installation) +
  `inputs.self.nixosModules.workstation`, the `workstation` tag: users, openssh, flatpak, graphics, pipewire, yubikey, syncthing).
  The `user-adomas` and `user-root` instances (clan `users` service, same tag) create the accounts' password vars
  (`user-password-*`, imported from the old sops files).
  Shared modules used by 3+ machines are imported by clan tag: add the tag in `inventory.machines` (`sharedModuleTags` in
  `modules/nixos/default.nix`), no import in the host.
  `system.stateVersion` stays in each host.
  `modules/nixos/default.nix`'s `flake.clan.specialArgs` passes `inputs` and `sharedPkgs` to every machine.
  Among the shared modules: `imported-vars.nix` (`custom.importedVars` assertions), `wireguard-psk.nix`,
  `wireguard-public.nix`, `wireguard-public-key.nix` (option `custom.wireguardPublicKeys`: machine name -> WireGuard public key),
  `nftables.nix` (firewall + `iptables` shim, every machine), `nginx.nix` (`custom.nginx.acmeHost`, HTTPS-by-default vhosts),
  `ssh-keys.nix` (`custom.sshKeys.<name>`: the files of `keys/`). beelink uses networkd; workstations stay on NetworkManager.
- `vars/` and `sops/` — clan vars (encrypted values, public vars) and registered machines/users; see Secrets.
- `pkgs/` — packages that are commented out of the output set (`dokobit-plugin`, `jj-jr-nu`, `mcard-toolbox`).
  Active packages live in `modules/packages/`; unfree handling in `config.nix`.
- `modules/wrappers.nix` — `nix-wrapper-modules` flake module (`control_type = "exclude"`, per-system wrapper packages).
  The neovim wrapper modules are defined in `modules/features/cli/neovim.nix`, their sources in `modules/features/cli/_neovim/`.
- `modules/devshells.nix` — `devShells.default` (`mkShellNoCC` with home-manager, clan, sops, age, `treefmt` wrapper);
  the WM dev shells (`xmonad`, `awesomewm`, `qtile`) are defined in their `modules/features/wm/*` modules.
- `nixbotJobs.nix` + `nixbot.toml` — CI job set under attribute `nixbotJobs` (nixos machines, packages, checks, devShells);
  `nixbot.toml`: `attribute = "nixbotJobs"`, `flake_dir = "."`, `lock_file = "./flake.lock"`.
- `config.nix` — nixpkgs `config`: `allowUnfreePredicate` allowlist (`# keep-sorted` sorted), `permittedInsecurePackages`,
  `joypixels.acceptLicense`, `vim.ftNix = false`.
- `installers/` — separate NixOS installer flake, deliberately outside `nixbotJobs` and `nix flake check` (evaluating it re-copies
  nixpkgs to the store each time); evaluate on purpose only, and never commit its `flake.lock` (gitignored).
- secrets: `hm-secrets/`, `keys/`, `secrets/`, `machines/**/secrets`, `.sops.yaml`, `hm-secrets/keys.yaml` (see Secrets).
- `flake.lock`, `repl.nix`, `flakeCompat.nix`, `default.nix`, `shell.nix`, `inputs.nix` — misc.
- `.stylua.toml`, `.editorconfig`, `.dir-locals.el`, `.gitignore`, `.envrc`, `.sops.yaml`.

## Common commands

Run inside the dev shell: `nix develop` (or `direnv allow` with the `use flake` `.envrc`).

```sh
nix fmt                 # format whole repo via treefmt (nixfmt, statix, deadnix, keep-sorted, stylua, shellcheck)
treefmt                 # same, using the treefmt in the dev shell
nix fmt -- --fail-on-change # fail if formatting changes anything; `nix flake check` runs checks.x86_64-linux.treefmt
nix flake check         # evaluate + build flake checks; `nix flake check` runs `checks.x86_64-linux.treefmt`;
                        # GitHub CI runs it, and nixbot separately builds `nixbotJobs`
nix-instantiate --parse # syntax check a .nix file (CI parses every .nix)
nix build .#<package>   # build a package from `modules/packages/` / wrappers outputs
nix build .#nixosConfigurations.<host>.config.system.build.toplevel
nix develop             # dev shell
nix repl                # repo flake attrset; `nix repl --file repl.nix` adds pkgs/lib
nix flake update        # update flake.lock (CI does this weekly via Forgejo workflow, opens a PR)
```

## Applying configurations

**Never switch configurations.** Applying a NixOS or Home Manager configuration is done by
the user, not by agents: no `nh os switch`, `nh home switch`, `nh os test`,
`nixos-rebuild switch`, `home-manager switch`, or equivalent. Verify changes safely
without activating anything: `nix flake check`, `nh os build .#<host>`,
`nh home build .#<name>`, `nix-instantiate --parse`, `nix fmt`.

Configuration names come from `modules/homes/default.nix` / `modules/nixos/default.nix`. The user applies with:

```sh
nh home switch .#t14            # home-manager; or .#asus-laptop / .#work / .#pc / .#foreign / .#deck / .#adomas@adomo-t14 ...
nh os switch .#t14        # NixOS; or .#asus / .#adomas-jatuzis-nixos / .#pc / .#beelink
nh os test .#<host>             # activate without making boot default (user-run only)
```

nh handles privilege elevation itself (`-e`/`--elevation-strategy`, auto doas/sudo/run0/pkexec); no manual `sudo`.
`nh home repl` / `nh os repl` for repls. `nh` is on PATH, not in `nix develop`.

`.dir-locals.el` sets `projectile-project-compilation-cmd` to `hm-switch` (user-invoked editor integration; not provided by this repo; agents must not run it).

Secrets tooling in the dev shell: `sops`, `age`. `.sops.yaml` defines PGP/age recipients per `path_regex`.

## Conventions

**Nix**
- Format with `nixfmt`; 2-space indent; LF; final newline; trim trailing whitespace; UTF-8 (`.editorconfig`).
- Must be `statix`-clean and `deadnix`-clean; `hardware-configuration.nix` files are exempt from statix.
- Keep lists sorted; wrap sortable regions in keep-sorted marker comments (see `config.nix` for the marker syntax).
- Unfree packages go in `config.nix` `allowUnfreePredicate` allowlist (keep it `keep-sorted` sorted); insecure ones in `permittedInsecurePackages`.
- Custom packages: one flake module per package under `modules/packages/<name>.nix` (a directory with `default.nix` when it
  has more files), setting `perSystem.packages.<name>`; packages commented out of the set stay in `pkgs/`.
- New NixOS modules under `modules/nixos/`; new home-manager modules under `modules/features/`; concerns shared by both
  under `modules/shared/`; shared WM stuff in the WM feature (`modules/features/wm/<wm>/`).
- `specialArgs`/`extraSpecialArgs` carry `inputs`; `myPkgs`, `system` in home-manager; don't re-import nixpkgs ad hoc — reuse `pkgs`.

**Lua** (`modules/features/cli/_neovim`, `modules/features/wm/awesome`, ...): `stylua`; `.stylua.toml` / treefmt settings —
column_width 100, Unix endings, spaces 2, `AutoPreferSingle` quotes, `call_parentheses = "Input"`; `.stylua.toml` at root.

**Shell**: `shellcheck`-clean; 2-space indent via `.editorconfig`; keep scripts `#!/usr/bin/env bash` where applicable.

**EditorConfig**: don't add entries for subfolders to root `.editorconfig`; create `<subfolder>/.editorconfig` instead;
markdown indent 2, no hard line breaks.

**Search**: use `rg` (ripgrep) for grepping file contents; it respects `.gitignore`; avoid `grep -r`.

**VCS**: use `jj`, never `git`, in this colocated repo (`.jj/` + `.git/`; see `jujutsu` skill);
`.gitignore` `result*`, `.direnv`, `installers/flake.lock`, `.idea/`, `.luacheckcache`, `/.pre-commit-config.yaml`;
`flake.lock` is committed; don't commit `result*` symlinks.

## Secrets

- Secrets are `sops-nix`- or clan-vars-encrypted. beelink, the WireGuard keys of work, t14 and the asus laptop, and the
  adomas/root password hashes of the workstations are clan vars (see below); other host secrets are still sops-nix files
  (for example the pi). Recipients in `.sops.yaml` (PGP `C120E76F...`, age keys per host), `sops` + `age` in dev shell.
- `hm-secrets/keys.yaml`, `secrets/`, `machines/**/secrets` — encrypted; edit with `sops`, never print/leak key material.
- `keys/` — **public** keys (`*.pub`, e.g. `github.pub`, `yubikey.pub`, `harmonia.pub`, `laptop.pub`, `t14.pub`,
  `buildbot.key.pub`, `juice_ed25519.pub`, `work-build-scheduler.pub`); NOT encrypted secrets.
- `secrets/` and `machines/**/secrets` are sops-encrypted; `.sops.yaml` `path_regex` per host.
- Never commit decrypted secrets, `.age` keys, or `result*`.

**clan vars** (`vars/`, `sops/`; sops backend)
- Always run clan with `SOPS_PGP_FP=C120E76F97BBAB21F04B0B11F299EE66602E7FD1` (the user's GPG key on the Yubikey)
  via `nix develop -c clan ...`, so every var is encrypted for the GPG key as well as the age keys.
  Applies to `clan vars generate` and `clan vars set` alike; without it the user cannot decrypt the value.
- After creating or changing a var, check the fingerprint is in the secret file: `rg -c C120E76F... vars/**/secret/secret`.
- Generating a new random var or `clan vars set` only encrypts (no Yubikey prompt). Anything that
  reads existing secrets (dependent generators, `clan vars get`) decrypts and prompts for the PIN, about 2 prompts
  per secret: say how many before running it.
- Values issued by other systems (tokens, OAuth secrets) are prompted vars checked by `custom.importedVars`;
  evaluation fails until the user sets them with `clan vars set <machine> <generator>/<file>`.
- `clan vars set` on a terminal always opens a multiline hidden prompt (Ctrl-D to finish, entered twice),
  whatever `type` the generator declares; the type only matters for `clan vars generate`. Pipe single-line
  values instead, so no trailing newline is stored: `read -rs T && printf %s "$T" | clan vars set <machine> <generator>/<file>`.

## CI

- `.github/workflows/flake-check.yml`: `nix-instantiate --parse` every `.nix`, then `nix flake check`
  (extra substituters: `nix-community`, `adomixaszvers`, `cache.nixos-cuda` cachix).
- `.forgejo/workflows/flake-updates.yaml`: weekly `nix flake update --commit-lock-file`, opens PR (`create-pr.sh`), then
  `describe-pr.nu` (Nushell, `nix-shell` shebang with nix-eval-jobs and dix) writes the PR description: moved inputs with upstream
  commits, and (after nixbot succeeds) the package bumps per configuration, compared with dix on the local store. Test it with
  `./.forgejo/workflows/describe-pr.nu --dry-run --api-url … --repository … --base-rev … --head-rev …` (`--help` lists the flags;
  only the tokens are environment variables). It runs on beelink (four slow cores, shared with forgejo and nixbot), so CPU is what
  matters: the store paths come from nixbot's API (`/api/repos/gitea/<owner>/<repo>/builds?commit=…`, what it built, no evaluation;
  nix-eval-jobs with one worker is only the fallback for a commit nixbot never built), dix snapshots of the closures are remembered per
  revision in `~/.cache/describe-pr` (a base closure that was garbage collected is still diffed from its snapshot), and nothing queries
  the cache. A re-run on an unchanged lock update recognises the pushed PR head by nixbot's tree hash and exits (`--force` redoes it).
- nixbot builds `nixbotJobs` (`nixbot.toml`); `.github/dependabot.yaml`.
