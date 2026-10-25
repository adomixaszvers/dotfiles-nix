{
  flake.nixosModules.base =
    # Modules every clan machine (workstations and beelink) uses; added to all of them
    # by the `base` importer instance in default.nix.
    {
      config,
      inputs,
      sharedPkgs,
      ...
    }:
    {
      imports = [
        inputs.self.nixosModules.flakes
        inputs.self.nixosModules.gc
        inputs.self.nixosModules.imported-vars
        inputs.self.nixosModules.nftables
        inputs.self.nixosModules.nix-registry
        inputs.self.nixosModules.ssh-keys
        inputs.self.nixosModules.wireguard-psk
        inputs.self.nixosModules.wireguard-public-key
        inputs.sops-nix.nixosModules.sops
      ];

      # One nixpkgs instance for all machines; its config (unfree allowlist, ...) is in ../config.nix.
      nixpkgs.pkgs = sharedPkgs;

      boot.loader = {
        systemd-boot.enable = true;
        efi.canTouchEfiVariables = true;
      };

      # Root can only log in with this key (PermitRootLogin = prohibit-password);
      # used by `clan machines update`.
      users.users.root.openssh.authorizedKeys.keyFiles = [ config.custom.sshKeys.yubikey ];
    };
}
