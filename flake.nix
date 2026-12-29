{
  description = "My dotfiles";
  inputs = {
    caveman = {
      url = "github:JuliusBrussee/caveman";
      flake = false;
    };
    clan-core = {
      url = "git+https://git.clan.lol/clan/clan-core.git?ref=main";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-parts.follows = "flake-parts";
        sops-nix.follows = "sops-nix";
      };
    };
    flake-compat.url = "github:edolstra/flake-compat";
    flake-parts.url = "github:hercules-ci/flake-parts";
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    import-tree = {
      url = "github:vic/import-tree";
    };
    llm-agents.url = "github:numtide/llm-agents.nix";
    nixGL = {
      url = "github:nix-community/nixGL";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-wrapper-modules = {
      url = "github:nix-community/nix-wrapper-modules";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixbot = {
      url = "github:Mic92/nixbot";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
    # nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.xz";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
    stylix = {
      url = "github:nix-community/stylix/master";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-parts.follows = "flake-parts";
      };
    };
  };
  outputs =
    {
      clan-core,
      nixpkgs,
      flake-parts,
      ...
    }@inputs:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        # "aarch64-linux"
      ];
      imports = [
        clan-core.flakeModules.default
        inputs.home-manager.flakeModules.home-manager
        (inputs.import-tree.filterNot (
          path:
          builtins.match "/features/wm/(qtile|xmonad|bspwm)/.*|/features/wm/polybar\.nix" path != null
          || builtins.match "/packages/(bspwm-.*\.nix|restart-eww\.nix|sxhkd/.*)" path != null
        ) ./modules)
      ];
      perSystem =
        {
          lib,
          self',
          system,
          ...
        }:
        {
          _module.args = {
            pkgs = import nixpkgs {
              inherit system;
              config = import ./config.nix;
            };
          };
          nixbotJobs = lib.mapAttrs' (name: lib.nameValuePair "check-${name}") self'.checks;
        };
    };
}
