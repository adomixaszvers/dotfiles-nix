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
    };
}
