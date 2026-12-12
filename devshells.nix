{ withSystem, ... }:
{
  flake.devShells.x86_64-linux = withSystem "x86_64-linux" (
    { pkgs, ... }:
    {

      xmonad = import ./home-manager/wm/xmonad/shell.nix { inherit pkgs; };
      awesomewm = import ./home-manager/wm/awesome/shell.nix { inherit pkgs; };
    }
  );
  perSystem =
    {
      pkgs,
      inputs',
      config,
      ...
    }:
    {
      devShells.default = pkgs.mkShellNoCC {
        packages = [
          inputs'.home-manager.packages.home-manager
          inputs'.clan-core.packages.clan-cli
          pkgs.sops
          pkgs.age
          config.treefmt.build.wrapper
        ];
        # clan commits the vars/secrets files it generates; in a jj checkout that
        # moves git HEAD off jj's working-copy parent. With CLAN_NO_COMMIT clan only
        # `git add --intent-to-add`s new files, so flakes see them and jj snapshots
        # them into the working-copy change. Plain git clones keep clan's commits.
        shellHook = ''
          if [[ -d .jj || -d "$(git rev-parse --show-toplevel 2>/dev/null)/.jj" ]]; then
            export CLAN_NO_COMMIT=1
          fi
        '';
      };
    };
}
