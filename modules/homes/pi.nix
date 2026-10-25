{ self, ... }:
{
  flake.homeModules.pi = {
    imports = builtins.attrValues {
      inherit (self.homeModules)
        cli
        atuin
        ;
    };
    services.gpg-agent.enable = false;
    programs.atuin.settings.sync_address = "http://127.0.0.1:8090";
    wrappers = {
      neovim.enable = false;
      neovim-nix.enable = true;
    };
  };
}
