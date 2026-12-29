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
    {
      pkgs,
      lib,
      ...
    }:
    {
      programs.opencode = {
        enable = true;
        package = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.opencode2;
        enableMcpIntegration = false;
        context = ../../config/opencode/AGENTS.md;
        settings.mcp.servers = {
          agent-browser = {
            type = "local";
            command = [
              "agent-browser"
              "mcp"
            ];
          };
          codegraph = {
            type = "local";
            command = [
              "codegraph"
              "serve"
              "--mcp"
            ];
          };
          kagi = {
            type = "remote";
            url = "https://mcp.kagi.com/mcp";
            oauth = false;
            headers.Authorization = "Bearer {env:KAGI_API_KEY}";
          };
        };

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

      programs.zsh.shellAliases.code = "KAGI_API_KEY=\"$(${lib.getExe pkgs.pass} kagi-api-token)\" opencode2 mini";
    };
}
