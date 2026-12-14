{ inputs, lib, ... }:
{
  flake.wrappers.neovim = {
    imports = [
      ./_neovim/default.nix
      ./_neovim/general.nix
      ./_neovim/extra.nix
      ./_neovim/treesitter-full.nix
    ];
  };
  flake.wrappers.neovim-nix = {
    imports = [
      ./_neovim/default.nix
      ./_neovim/general.nix
      ./_neovim/treesitter-small.nix
    ];
  };
  flake.homeModules.neovim = {
    imports = [
      (inputs.nix-wrapper-modules.lib.getInstallModule {
        name = "neovim";
        value = inputs.self.wrapperModules.neovim;
      })
      (inputs.nix-wrapper-modules.lib.getInstallModule {
        name = "neovim-nix";
        value = inputs.self.wrapperModules.neovim-nix;
      })
    ];
    wrappers.neovim.enable = lib.mkDefault true;
  };
}
