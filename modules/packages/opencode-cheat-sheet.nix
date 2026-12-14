{
  perSystem = { pkgs, ... }: {
    packages.opencode-cheat-sheet = pkgs.callPackage (
      {
        lib,
        stdenvNoCC,
        fetchFromGitea,
      }:
      stdenvNoCC.mkDerivation (finalAttrs: {
        pname = "opencode-cheat-sheet";
        version = "0.1.0";

        src = fetchFromGitea {
          domain = "codeberg.org";
          owner = "D-Heger";
          repo = "opencode-cheat-sheet";
          rev = "v${finalAttrs.version}";
          hash = "sha256-sqZElk0BSEpUO5DcUcYc5LHkwrNDy+CsZx0ZR8NLb74=";
        };

        dontBuild = true;

        # OpenCode auto-discovers plugins from ~/.config/opencode/plugins/<name>/
        installPhase = ''
          runHook preInstall
          mkdir -p $out
          cp -r package.json index.ts tui.tsx src LICENSE README.md $out/
          runHook postInstall
        '';

        meta = {
          description = "Sidebar hotkey cheat sheet plugin for the OpenCode TUI";
          homepage = "https://codeberg.org/D-Heger/opencode-cheat-sheet";
          license = lib.licenses.mit;
        };
      })
    ) { };
  };
}
