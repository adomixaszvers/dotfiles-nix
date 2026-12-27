{
  flake.homeModules.ssh-config =
    { lib, ... }:
    {
      programs.ssh = {
        enable = true;
        enableDefaultConfig = false;
        includes = [ "~/.ssh/config.d/*" ];

        settings =
          let
            common = {
              ConnectTimeout = 3;
              ServerAliveInterval = 15;
              ServerAliveCountMax = 3;
              CheckHostIP = false;
              ControlMaster = "auto";
              ControlPath = "~/.ssh/cm-%r@%h:%p";
              ControlPersist = "10m";
            };

            matchPair =
              {
                aliases,
                lan,
                fallback,
              }:
              [
                {
                  header = "Match originalhost ${aliases} exec \"nc -z -w1 ${lan} 22 >/dev/null 2>&1\"";
                  HostName = lan;
                }
                (
                  common
                  // {
                    header = "Match originalhost ${aliases}";
                    HostName = fallback;
                  }
                )
              ];
          in
          lib.hm.dag.entriesAnywhere "ssh" (
            [
              {
                header = "# Managed by Home Manager; put local, unmanaged hosts in ~/.ssh/config.d/*.conf (included above).";
              }
            ]
            ++ lib.concatMap matchPair [
              {
                aliases = "hermes";
                lan = "192.168.1.150";
                fallback = "10.6.0.1";
              }
              {
                aliases = "pc,dionysus";
                lan = "192.168.1.108";
                fallback = "10.6.0.5";
              }
              {
                aliases = "laptop,kronos";
                lan = "192.168.1.105";
                fallback = "10.6.0.7";
              }
              {
                aliases = "athena";
                lan = "192.168.1.184";
                fallback = "10.6.0.11";
              }
              {
                aliases = "adomas-jatuzis-nixos";
                lan = "10.6.0.6";
                fallback = "100.72.82.91";
              }
            ]
            ++ [
              {
                header = "Host hermes";
                User = "adomas";
                ForwardAgent = true;
              }
              {
                header = "Host pc dionysus";
                User = "adomas";
                ForwardAgent = true;
              }
              {
                header = "Host laptop kronos";
                User = "adomas";
              }
              {
                header = "Host athena";
                User = "adomas";
                ForwardAgent = true;
              }
              {
                header = "Host adomas-jatuzis-nixos";
                User = "adomas";
              }
            ]
          );
      };

      home.file.".ssh/config.d/00-forgejo.conf".text = ''
        Host git.bl.beastade.top
          HostName git.bl.beastade.top
      '';
    };
}
