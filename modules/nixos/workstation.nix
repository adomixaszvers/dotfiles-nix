{
  flake.nixosModules.workstation =
    # Clan-specific settings for workstations. common.nix stays a plain NixOS module
    # (usable from installers); the workstation tag adds this file next to it.
    {
      config,
      inputs,
      ...
    }:
    {
      imports = [
        inputs.self.nixosModules.pipewire
        inputs.self.nixosModules.syncthing
        inputs.self.nixosModules.yubikey
      ];

      # The password hashes come from the clan users instances (user-adomas, user-root in
      # default.nix); they were imported from the old sops files, never generated.
      custom.importedVars = [
        "user-password-adomas"
        "user-password-root"
      ];

      users.users.adomas.openssh.authorizedKeys.keyFiles = builtins.attrValues {
        inherit (config.custom.sshKeys)
          # keep-sorted start
          juice_ed25519
          yubikey
          # keep-sorted end
          ;
      };
    };
}
