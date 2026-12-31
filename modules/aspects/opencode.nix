{
  den,
  inputs,
  dotfiles,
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
    let
      inherit
        (import ./_companion/default.nix {
          inherit
            dotfiles
            inputs
            lib
            pkgs
            ;
        })
        resolveApiKeys
        ;
      opencode = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.opencode2;
      opencodeWrapped =
        pkgs.writeShellScriptBin "opencode2" ''
          ${resolveApiKeys}
          exec ${lib.getExe' opencode "opencode2"} "$@"
        ''
        // {
          inherit (opencode) version;
        };
    in
    {
      programs.opencode = {
        enable = true;
        package = opencodeWrapped;
        enableMcpIntegration = false;
        # Stylix still emits this OpenCode 1 option; its generated theme is used by `cli.theme` below.
        tui = lib.mkForce { };
        context = ../../config/opencode/AGENTS.md;
        skills = ../../config/claude/skills;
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
            oauth.client_id = "393794653092071821";
          };
        };

        # stylix only sets the OpenCode 1 `tui.theme`, which OpenCode 2 ignores.
        cli = {
          theme.name = "stylix";
          mini = {
            thinking = "hide";
            tools = "show";
            shell_output = "show";
            turn_summary = "show";
            footer = "show";
            work_spinner = "block-squeeze";
          };
        };
      };

      # [[id:8cbe488e-6747-47c7-9da5-3c99f9435a8b][OpenCode Go model routing]]
      programs.zsh.shellAliases = {
        code = "opencode2 mini";
        code-default = "opencode2 mini --model opencode-go/deepseek-v4.1-flash#high";
        code-cheap = "opencode2 mini --model opencode-go/hy4-flash#none";
        code-plan = "opencode2 mini --model opencode-go/glm-5.3#high";
        code-hard = "opencode2 mini --model opencode-go/kimi-k3.1-pro#max";
      };
    };
}
