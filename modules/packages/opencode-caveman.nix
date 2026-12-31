{
  inputs,
  ...
}:
{
  perSystem =
    { lib, pkgs, ... }:
    let
      src = inputs.caveman.outPath;
      inherit ((builtins.fromJSON (builtins.readFile "${src}/package.json"))) version;
      cliDependentSkills = [
        # keep-sorted start
        "caveman-discover"
        "caveman-evidence-review"
        "caveman-learn"
        "caveman-manage"
        "caveman-optimize"
        "caveman-setup"
        # keep-sorted end
      ];
    in
    {
      packages.opencode-caveman = pkgs.stdenvNoCC.mkDerivation {
        pname = "opencode-caveman";
        inherit version;
        src = inputs.caveman;

        outputs = [
          "out"
          "plugin"
          "commands"
          "agents"
          "skills"
        ];

        passthru.cliDependentSkills = cliDependentSkills;

        nativeBuildInputs = [ pkgs.nodejs ];

        dontBuild = true;

        installPhase = ''
          runHook preInstall
          mkdir -p $out $plugin $commands $agents $skills
          cp src/plugins/opencode/plugin.js \
             src/plugins/opencode/server.js \
             src/plugins/opencode/package.json \
             $plugin/
          cp src/hooks/caveman-config.js $plugin/caveman-config.cjs
          cp src/hooks/caveman-parse.js $plugin/caveman-parse.cjs
          substituteInPlace $plugin/plugin.js \
            --replace-fail "for (const base of [here, join(here, '..')]) {" \
                           "for (const base of [here, join(here, '..'), join(opencodeDir, 'plugins', 'caveman')]) {"
          cp src/plugins/opencode/commands/*.md $commands/
          for f in agents/cavecrew-*.md; do
            TRANSFORM=$PWD/installer/lib/opencode-agent.js IN_FILE=$f OUT_FILE=$agents/$(basename "$f") node -e '
              const fs = require("fs");
              const { transformOpencodeAgentFrontmatter } = require(process.env.TRANSFORM);
              fs.writeFileSync(process.env.OUT_FILE, transformOpencodeAgentFrontmatter(fs.readFileSync(process.env.IN_FILE, "utf8"), { subagent: true }));
            '
          done
          for d in skills/*/; do
            case "$(basename "$d")" in ${lib.concatStringsSep "|" cliDependentSkills}) continue;; esac
            if [ -f "$d/SKILL.md" ]; then cp -r "$d" $skills/; fi
          done
          runHook postInstall
        '';

        meta = {
          description = "Caveman OpenCode plugin, slash commands, cavecrew agents and skills, split by output";
          homepage = "https://github.com/JuliusBrussee/caveman";
          license = lib.licenses.asl20;
        };
      };
    };
}
