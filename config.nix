{ lib, ... }:
{
  allowUnfreePredicate =
    pkg:
    builtins.elem (lib.getName pkg) [
      # keep-sorted start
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
  # Vendored old Oracle JDK 8u202 in modules/homes/work/_oraclejdk-linux-base.nix;
  # unused right now (_legacy.nix is disabled, and SQL Developer uses openjdk21).
  # Nixpkgs removed Oracle JDK in 24.11 (NixOS/nixpkgs#353043, #313208), so this
  # allowance is only needed if that derivation is built. Prefer pkgs.openjdk8.
  permittedInsecurePackages = [
    "oraclejdk-8u202"
  ];
  vim.ftNix = false;
  joypixels.acceptLicense = true;
}
