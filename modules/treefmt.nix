{ self, ... }:
{
  perSystem =
    { lib, pkgs, ... }:
    let
      # statix takes a single file, treefmt passes batches.
      statix-fix = pkgs.writeShellScriptBin "statix-fix" ''
        set -e
        for file in "$@"; do
          ${lib.getExe pkgs.statix} fix "$file"
        done
      '';
      treefmt = pkgs.treefmt.withConfig {
        runtimeInputs = [
          statix-fix
        ]
        ++ (with pkgs; [
          deadnix
          keep-sorted
          nixfmt
          shellcheck
          stylua
        ]);
        settings = {
          tree-root-file = "flake.nix";
          # Default excludes kept from the previous formatter configuration
          # (lock files, patch/diff files, LICENSE, ...).
          excludes = [
            "*.lock"
            "*.diff"
            "*.patch"
            "package-lock.json"
            "go.mod"
            "go.sum"
            ".gitattributes"
            ".gitignore"
            ".gitmodules"
            ".hgignore"
            ".svnignore"
            "LICENSE"
          ];
          formatter = {
            biome = {
              command = lib.getExe pkgs.biome;
              includes = [
                "*.cjs"
                "*.css"
                "*.cts"
                "*.d.cts"
                "*.d.mts"
                "*.d.ts"
                "*.js"
                "*.jsx"
                "*.mjs"
                "*.mts"
                "*.ts"
                "*.tsx"
              ];
              excludes = [ "*.min.js" ];
              options = [
                "format"
                "--write"
                "--no-errors-on-unmatched"
                "--indent-style=space"
                "--indent-width=2"
                "--semicolons=always"
                "--use-editorconfig=true"
              ];
            };
            deadnix = {
              command = "deadnix";
              includes = [ "*.nix" ];
              options = [ "--edit" ];
            };
            keep-sorted = {
              command = "keep-sorted";
              includes = [ "*" ];
            };
            nixfmt = {
              command = "nixfmt";
              includes = [ "*.nix" ];
            };
            shellcheck = {
              command = "shellcheck";
              includes = [
                "*.sh"
                "*.bash"
                "*.envrc"
                "*.envrc.*"
              ];
            };
            statix = {
              command = "statix-fix";
              includes = [ "*.nix" ];
              excludes = [ "hardware-configuration.nix" ];
            };
            stylua = {
              command = "stylua";
              includes = [ "*.lua" ];
            };
          };
        };
      };
    in
    {
      formatter = treefmt;
      checks.treefmt = treefmt.check self.outPath;
    };
}
