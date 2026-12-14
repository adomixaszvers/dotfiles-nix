{
  flake.homeModules.work-identity = {
    programs = {
      git.includes = [
        {
          condition = "gitdir:~/projektai/insoft/";
          contents.user.email = "adomas.jatuzis@insoft.lt";
        }
        {
          condition = "gitdir:/tmp/claude-*/";
          contents.user.email = "adomas.jatuzis@insoft.lt";
        }
        {
          condition = "gitdir:/tmp/opencode/";
          contents.user.email = "adomas.jatuzis@insoft.lt";
        }
        {
          condition = "gitdir:~/projektai/**";
          contents.core.excludesfile = "${./gitignore_global}";
        }
        {
          condition = "gitdir:~/projektai/**";
          path = "~/projektai/git_work.inc";
        }
      ];
      jujutsu.settings = {
        "--scope" = [
          {
            "--when".repositories = [
              "~/projektai/insoft"
              "/tmp/claude-1000"
              "/tmp/opencode"
            ];
            user.email = "adomas.jatuzis@insoft.lt";
          }
        ];
      };
    };
  };
}
