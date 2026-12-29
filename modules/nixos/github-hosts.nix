{
  flake.nixosModules.github-hosts = {
    programs.ssh.knownHostsFiles = [
      (builtins.path {
        path = ../../keys/known_hosts/github;
        name = "github-hosts";
      })
    ];
  };
}
