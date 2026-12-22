{
  flake.homeModules.work-packages =
    {
      pkgs,
      myPkgs,
      inputs,
      system,
      ...
    }:
    {
      home = {
        file = {
          "jdks/openjdk8".source = pkgs.openjdk8;
          "jdks/openjdk11".source = pkgs.openjdk11;
          "jdks/openjdk17".source = pkgs.openjdk17;
          "jdks/openjdk21".source = pkgs.openjdk21;
          "jdks/openjdk25".source = pkgs.openjdk25;
          "nodejs/24".source = pkgs.nodejs_24;
          "maven".source = pkgs.maven;
          "tomcat-native".source = pkgs.tomcat-native;
          "tomcats/tomcat9".source = pkgs.tomcat9;
          "pythons/python3".source = pkgs.python3.withPackages (ps: [
            ps.cython
            ps.setuptools
          ]);
        };
        packages = builtins.attrValues {
          inherit (pkgs)
            # keep-sorted start block=yes
            asciinema
            brightnessctl
            dbeaver-bin
            dive
            docker-credential-helpers
            dos2unix
            dumpasn1
            evince
            filezilla
            ghex
            gimp
            gitflow
            glab
            gnumake
            html-tidy
            jmeter
            jq
            keystore-explorer
            kubectl
            libreoffice-stable
            libsecret
            liquibase
            maven
            mercurial
            nemo
            numlockx
            openshift
            openssl
            playerctl
            pnpm_12
            podman-compose
            protonup-ng
            rclone
            # volatile versions
            # postman
            remmina
            rlwrap
            samba
            soapui
            sonarqube-cli
            sshpass
            steam-run
            subversion
            thunderbird
            tor-browser
            # teams
            traceroute
            unrar
            unzip
            whois
            zip
            # keep-sorted end
            ;
          inherit (inputs.llm-agents.packages.${system}) agentsview;
          inherit (myPkgs) hunspell-lt;
          inherit (pkgs) intellij-idea;
          # inherit (pkgs.jetbrains) idea;
        };
      };
    };
}
