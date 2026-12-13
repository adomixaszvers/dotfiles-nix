{
  config,
  lib,
  pkgs,
  ...
}:
let
  identity = import ./identity.nix;
  # the nixpkgs build hardcodes the default socket path inside the store
  inherit (identity) socket;
  # this line prevents hanging on network split
  automount_opts = "x-systemd.automount,noauto,x-systemd.idle-timeout=60,x-systemd.device-timeout=5s,x-systemd.mount-timeout=5s,uid=${toString identity.uid},gid=100";
  mkMount = device: rw: {
    inherit device;
    fsType = "cifs";
    options = [
      "${automount_opts},${if rw then "rw" else "ro"},sec=krb5,cruid=0,username=${identity.principal}"
    ];
    noCheck = true;
  };
in
{
  fileSystems = {
    "/kiti/insoft" = mkMount "//disk.x.insoft.lt/storage" false;
    "/kiti/insoft_rw" = mkMount "//disk.x.insoft.lt/storage" true;
    "/kiti/home" = mkMount "//disk.x.insoft.lt/home" true;
  };

  security.krb5 = {
    enable = true;
    settings = {
      libdefaults = {
        default_realm = identity.realm;
        default_ccache_name = "KEYRING:persistent:%{uid}";
      };
      realms.${identity.realm}.pkinit_anchors = "FILE:${../insoft-ca.crt}";
    };
  };

  # gssproxy keeps the user's keytab root-only; GSS-API apps (browsers, ldapsearch)
  # of the user get credentials through the proxy socket without reading the key.
  environment.etc."gssproxy/gssproxy.conf".text = ''
    [gssproxy]

    [service/insoft]
      mechs = krb5
      socket = ${socket}
      cred_usage = initiate
      euid = ${toString identity.uid}
      cred_store = client_keytab:${identity.keytab}
      cred_store = ccache:FILE:/var/lib/gssproxy/clients/krb5cc_%U
  '';

  systemd = {
    tmpfiles.rules = [
      # socket lives here, so others need +x; the keytabs live in the 0700 subdirectory
      "d /var/lib/gssproxy 0711 root root -"
      "d /var/lib/gssproxy/clients 0700 root root -"
    ];
    services.gssproxy = {
      wantedBy = [ "multi-user.target" ];
      # nothing to proxy before `insoft-keytab-update` has provisioned the keytab
      unitConfig.ConditionPathExists = identity.keytab;
      # etc files are not restart triggers by themselves
      restartTriggers = [ config.environment.etc."gssproxy/gssproxy.conf".source ];
      serviceConfig = {
        ExecStart = "${pkgs.gssproxy}/bin/gssproxy -i -c /etc/gssproxy/gssproxy.conf -s ${socket}";
        Restart = "on-failure";
      };
    };
  };

  # kernel CIFS client asks for Kerberos session keys through request-key -> cifs.upcall,
  # which acquires root's credentials from the keytab when no ccache exists.
  environment = {
    systemPackages = [ pkgs.keyutils ];
    # request-key.d, not request-key.conf: the NFS module owns that file when it
    # is enabled, and request-key reads both (the best match wins).
    etc."request-key.d/insoft.conf".text = ''
      create cifs.spnego * * ${lib.getBin pkgs.cifs-utils}/bin/cifs.upcall --keytab=${identity.keytab} %k
      create dns_resolver * * ${lib.getBin pkgs.keyutils}/bin/key.dns_resolver %k
    '';
  };

  programs = {
    chromium = {
      enable = true;
      extraOpts = {
        AuthServerAllowlist = "*.insoft.lt,insoft.lt";
        AuthNegotiateDelegateAllowlist = "*.insoft.lt,insoft.lt";
      };
    };
  };
}
