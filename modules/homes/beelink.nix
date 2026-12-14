{ self, ... }:
{
  flake.homeModules.beelink = {
    imports = builtins.attrValues {
      inherit (self.homeModules)
        # keep-sorted start
        atuin
        cli
        # keep-sorted end
        ;
    };
    programs.atuin.settings.sync_address = "http://127.0.0.1:8090";
    services.gpg-agent.enable = false;
    wrappers = {
      neovim.enable = true;
      neovim-nix.enable = false;
    };
  };
}
