{
  perSystem =
    {
      pkgs,
      inputs',
      config,
      lib,
      self',
      ...
    }:
    {
      nixbotJobs = lib.mapAttrs' (name: lib.nameValuePair "devShell-${name}") self'.devShells;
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
