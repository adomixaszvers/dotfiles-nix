{ lib, ... }:
{
  allowUnfreePredicate =
    pkg:
    builtins.elem (lib.getName pkg) [
      # keep-sorted start
      "claude-code"
      "corefonts" # used in onlyoffice
      "google-chrome"
      "intellij-idea"
      "jdk"
      "liquibase"
      "nvidia-x11"
      "oraclejdk"
      "sonarqube-cli"
      "sqldeveloper"
      "steam"
      "steam-unwrapped"
      "unrar"
      # keep-sorted end
    ];
  permittedInsecurePackages = [
    "oraclejdk-8u202"
  ];
  vim.ftNix = false;
  joypixels.acceptLicense = true;
}
