{
  den,
  inputs,
  ...
}:

{
  den.aspects.opencode.includes = [
    den.aspects.llm-agents
    den.aspects.mcp
  ];

  den.aspects.opencode.homeManager =
    { pkgs, ... }:
    {
      programs.opencode = {
        enable = true;
        package = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.opencode2;
        enableMcpIntegration = true;
        context = ../../config/opencode/AGENTS.md;

        # stylix only sets the OpenCode 1 `tui.theme`, which OpenCode 2 ignores.
        cli = {
          theme.name = "stylix";
          mini = {
            thinking = "show";
            tools = "show";
            shell_output = "show";
            turn_summary = "show";
            footer = "show";
          };
        };
      };

      programs.zsh.shellAliases.code = "opencode2 mini";
    };
}
