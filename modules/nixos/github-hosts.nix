{
  flake.nixosModules.github-hosts =
    { config, ... }:
    {
      programs.ssh.knownHostsFiles = [
        (builtins.path {
          path = config.custom.sshKeys.github;
          name = "github-hosts";
        })
      ];
    };
}
