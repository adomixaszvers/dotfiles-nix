# AGENTS.md

## Project

Personal NixOS + home-manager dotfiles, packaged as a single Nix flake ("My dotfiles").
Flake description: `My dotfiles`. Systems: `x86_64-linux` only. Built with `flake-parts`.
nixpkgs input: `github:NixOS/nixpkgs/nixos-unstable` (everything follows it; there is no separate `unstable` set).

- Flake outputs are wired in `flake.nix`, which imports:
  `./wrappers`, `./modules/nixbotJobs.nix`, `./pkgs`, `./devshells.nix`, `./nixos`, `./home-manager`, `./nixbotJobs.nix`
  (plus `treefmt.flakeModule` from treefmt-nix and `clan-core.flakeModules.default`).
- `pkgs` is built per system:
  `pkgs = import nixpkgs { inherit system; config = import ./config.nix; }`.
  The NixOS hosts use that same instance (`nixpkgs.pkgs = sharedPkgs` in `nixos/base.nix`, `sharedPkgs` comes from the clan `specialArgs`),
  so set nixpkgs config (unfree allowlist, insecure packages) in `config.nix`, not with `nixpkgs.config` or `nixpkgs.overlays` in a host
  (NixOS rejects `nixpkgs.config` next to `nixpkgs.pkgs`, and per-host overlays are ignored).
- Non-flake entry points: `default.nix` / `shell.nix` / `flakeCompat.nix` (flake-compat shims); `repl.nix` for `nix repl`.
- `.envrc` runs `use flake` (direnv); `.editorconfig` has `root = true`.

## Repository layout

- `flake.nix` — flake inputs/outputs; treefmt (`nixfmt`, `statix`, `deadnix`, `keep-sorted`, `stylua`, `shellcheck`).
- `home-manager/` — home-manager configuration.
  - `home-manager/default.nix` — `flake.homeConfigurations`: `work`, `asus-laptop`, `t14`, `pc`, `foreign`, `deck`
    plus aliases `adomas@adomo-nixos`, `adomas@adomo-t14`, `adomas@adomo-pc-nixos`, `adomas@arch-vm`, `adomas@adomas-jatuzis-nixos`, `deck@steamdeck`;
    `home.stateVersion = "25.05"`; `extraSpecialArgs` = `inputs`, `system`, `myPkgs` (= `self'.packages`);
    per-config files (`t14.nix`, `steamdeck.nix`, `work/`, ...); `deck` uses `username = "deck"`.
    `home-manager/default.nix` itself imports `./modules` (+ nix-index-database); it does NOT set
    `programs.home-manager.enable` or `systemd.user.startServices`.
  - `home-manager/common.nix` — shared imports (`./cli`, `./gui`, `./wm/common.nix`); `systemd.user.startServices = "sd-switch"`;
    `programs.home-manager.enable = true`. `programs.home-manager.enable` **defaults to `false`**;
    `foreign` (`foreign.nix`) and `deck` (`steamdeck.nix`) do NOT import `common.nix`, so it is not enabled for them.
    `systemd.user.startServices` defaults to `true` in home-manager; `"sd-switch"` is applied as `true` (sd-switch);
    `"legacy"` no longer exists in this home-manager.
  - `home-manager/modules/` — own home-manager modules; `home-manager/cli`, `home-manager/gui`, `home-manager/wm`, `home-manager/work`.
- `nixos/` — `flake.nixosConfigurations`: `asus`, `adomas-jatuzis-nixos`, `pc`, `t14`, `beelink`
  (`nixos/pi/` exists; a `raspberrypi-nixos` entry is commented out); machine configs under `machines/<clan machine name>/` (clan imports `configuration.nix` and picks up `facter.json` itself;
  `filesystems.nix` holds filesystems and swap); `keys/` (public ssh keys); `secrets/`; `specialArgs = { inherit inputs; }`.
- `nixos/default.nix` also holds the clan inventory (`clan.inventory`): the `internet` service (addresses `clan machines update`
  connects to), the `beastade` ZeroTier network (controller beelink), `clan-cache`, and machine tags.
  Two importer instances add shared modules: `base` (`nixos/base.nix`, every clan machine: flakes, gc, nix-registry,
  sops-nix, nftables, systemd-boot) and `workstation-common` (`nixos/common.nix` (plain, usable during installation) +
  `nixos/workstation.nix` (clan bits), the `workstation` tag: users, openssh, flatpak, graphics, pipewire, yubikey, syncthing).
  The `user-adomas` and `user-root` instances (clan `users` service,
  same tag) create the accounts' password vars (`user-password-*`, imported from the old sops files).
  Shared modules used by 3+ machines are imported by clan tag: add the tag in `inventory.machines` (`sharedModuleTags` in
  `nixos/default.nix`), no import in the host.
  `system.stateVersion` stays in each host.
  Shared NixOS modules live in `nixos/modules/`; every file there is exposed as `flake.nixosModules.<file name>` and hosts import it
  as `inputs.self.nixosModules.<name>` (`inputs` is a specialArg). `wireguard-public-key.nix` provides the option
  `custom.wireguardPublicKeys` (attribute set: machine name -> WireGuard public key). `ssh-keys.nix` provides `custom.sshKeys.<name>` (the files of `keys/`); home-manager modules that NixOS imports are
  `inputs.self.modules.homeManager.<name>` (`home-manager/default.nix`). Among them: `imported-vars.nix` (`custom.importedVars` assertions), `wireguard-psk.nix`,
  `wireguard-public.nix`, `wireguard-public-key.nix`, `nftables.nix` (firewall + `iptables` shim, every machine),
  `nginx.nix` (`custom.nginx.acmeHost`, HTTPS-by-default vhosts). beelink uses networkd; workstations stay on NetworkManager.
  Hardware comes from `machines/<name>/facter.json` (nixos-facter reports, wired by clan; refresh with
  `clan machines update-hardware-config <name>` or `nix run nixpkgs#nixos-facter` as root on the host). Facter does not do filesystems, swap, kvm-* modules, Intel VMD, the
  NVIDIA driver (pc sets `videoDrivers = [ "nvidia" ]` and turns facter's graphics off, its AMD module would force `modesetting`) or
  userspace GPU drivers (`intel-gpu.nix`). There is no nixos-hardware input any more.
- `vars/` and `sops/` — clan vars (encrypted values, public vars) and registered machines/users; see Secrets.
- `pkgs/` — custom packages via `pkgs.callPackage`, exposed under `flake.packages.x86_64-linux` (`myPkgs`);
  custom pkgs are hardcoded under `flake.packages.x86_64-linux`, while `he` and `hm-repl` are added `perSystem`;
  `pkgs/default.nix` lists the package set; unfree handling in `config.nix`.
- `wrappers/` — `nix-wrapper-modules`; `wrappers.neovim` / `wrappers.neovim-nix`; `control_type = "exclude"`.
- `modules/` — custom flake-parts modules (`modules/nixbotJobs.nix` defines transposed `nixbotJobs` option).
- `devshells.nix` — `devShells.default` (`mkShellNoCC` with home-manager, sops, age, `treefmt` wrapper);
  `devShells.x86_64-linux.xmonad` / `awesomewm`.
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
nix build .#<package>   # build a package from `pkgs/` / wrappers outputs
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

Configuration names come from `home-manager/default.nix` / `nixos/default.nix`. The user applies with:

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
- Custom packages: `pkgs.callPackage ./<name>.nix { }`; register in `pkgs/default.nix`. (Some use `pkgs.callPackage ./<dir> { }`,
  `./<name>/package.nix`, or `pkgs.<name>.overrideAttrs`; `he`/`hm-repl` are `perSystem`.)
- New NixOS modules under `nixos/`; new home-manager modules under `home-manager/modules/`; shared WM stuff under `home-manager/wm/`.
- `specialArgs`/`extraSpecialArgs` carry `inputs`; `myPkgs`, `system` in home-manager; don't re-import nixpkgs ad hoc — reuse `pkgs`.

**Lua** (`wrappers/neovim`, `home-manager/wm/awesome`, ...): `stylua`; `.stylua.toml` / treefmt settings —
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
