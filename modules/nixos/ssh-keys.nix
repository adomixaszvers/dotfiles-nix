{
  flake.nixosModules.ssh-keys =
    # config.custom.sshKeys.<name>: the top-level SSH public key files in ../../keys (keys/<name>.pub); non-SSH public files live in subdirectories.
    { lib, ... }:
    {
      options.custom.sshKeys = lib.mkOption {
        type = lib.types.attrsOf lib.types.path;
        readOnly = true;
        description = "Public ssh key files from keys/, by file name without .pub.";
      };

      config.custom.sshKeys =
        lib.mapAttrs' (file: _: lib.nameValuePair (lib.removeSuffix ".pub" file) (../../keys + "/${file}"))
          (
            lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".pub" name) (
              builtins.readDir ../../keys
            )
          );
    };
}
