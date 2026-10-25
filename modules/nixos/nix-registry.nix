{
  flake.nixosModules.nix-registry =
    { inputs, ... }:
    let
      inherit (inputs) nixpkgs sops-nix;
    in
    {
      nix = {
        settings.nix-path = [
          "nixpkgs=${nixpkgs}"
          "sops-nix=${sops-nix}"
        ];
        registry = {
          nixpkgs.flake = nixpkgs;
          sops-nix.flake = sops-nix;
        };
      };
    };
}
