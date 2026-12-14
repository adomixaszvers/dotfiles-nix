{ pkgs, ... }:
{
  specs.treesitter.data = pkgs.vimPlugins.nvim-treesitter.withPlugins (
    p:
    builtins.attrValues {
      inherit (p)
        # keep-sorted start
        bash
        c
        lua
        nix
        vim
        # keep-sorted end
        ;
    }
  );
}
