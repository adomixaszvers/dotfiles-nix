{
  pkgs,
  config,
  ...
}:
{
  sops.secrets."pi/password" = {
    sopsFile = ./secrets/passwords.yaml;
    neededForUsers = true;
  };
  sops.secrets."root/password" = {
    sopsFile = ./secrets/passwords.yaml;
    neededForUsers = true;
  };
  users = {
    mutableUsers = false;
    # put your own configuration here, for example ssh keys:
    users.root = {
      hashedPasswordFile = config.sops.secrets."root/password".path;
      openssh.authorizedKeys.keyFiles = [ config.custom.sshKeys.yubikey ];
    };
    extraUsers.pi = {
      hashedPasswordFile = config.sops.secrets."pi/password".path;
      linger = true;
      isNormalUser = true;
      uid = 1000;
      extraGroups = [
        "video"
        "wheel"
      ];
      shell = pkgs.zsh;
      openssh.authorizedKeys.keyFiles = builtins.attrValues {
        inherit (config.custom.sshKeys)
          # keep-sorted start
          juice_ed25519
          laptop
          t14
          yubikey
          # keep-sorted end
          ;
      };
    };
  };
}
