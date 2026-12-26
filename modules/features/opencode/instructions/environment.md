# Environment and VCS

The host is NixOS (home-manager dotfiles, `/nix/store`, `nix` CLI). Do not switch
NixOS or home-manager configurations; verify changes with `nix flake check`,
`nix-instantiate --parse`, or `nh home build` on this host only.

`jj` (Jujutsu) is the user's preferred VCS tool. Use `jj` in repos with `.jj/`
(including colocated repos), run `jj fix` before `jj git push`, and prefer `jj`
over `git` when starting version-control work. In a pure-git repo (no `.jj/`),
`git` is fine. See the `jujutsu` skill for details.
