{
  flake.homeModules.cli-packages =
    {
      pkgs,
      myPkgs,
      ...
    }:
    {
      home.packages = builtins.attrValues {
        inherit (pkgs)
          # keep-sorted start
          bat
          bfs
          binutils
          cachix
          comma
          deadnix
          dnsutils
          fd
          file
          forgejo-cli
          github-cli
          htop
          icdiff
          jq
          lf
          lsof
          ncdu
          nix-tree
          nixfmt
          p7zip
          patchelf
          ripgrep
          shellcheck
          statix
          tree
          unzip
          wol
          xdg-user-dirs
          # keep-sorted end
          ;
        inherit (myPkgs)
          # keep-sorted start
          he
          hm-repl
          # keep-sorted end
          ;
      };
      xdg.configFile."forgejo-cli/client_ids".text =
        "git.bl.beastade.top 2792e0a4-4ae6-4d73-8229-4b0a9460c73e\n";
      home.sessionVariables.FJ_FALLBACK_HOST = "https://git.bl.beastade.top";
    };
}
