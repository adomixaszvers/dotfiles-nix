{
  perSystem = { pkgs, ... }: {
    packages.hm-repl = pkgs.callPackage (
      { writeShellScriptBin }:
      writeShellScriptBin "hm-repl" ''
        exec nix repl --file ~/.config/nixpkgs/repl.nix
      ''
    ) { };
  };
}
