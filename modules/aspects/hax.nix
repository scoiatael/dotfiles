{
  den,
  inputs,
  dotfiles,
  ...
}:
{
  den.aspects.hax = {
    includes = [
      den.aspects.llm-agents
      den.aspects.mcp
    ];

    homeManager =
      {
        config,
        pkgs,
        lib,
        self',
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
          pinEmacsSocket
          resolveKagiKey
          resolveAnthropicKey
          ;

        inherit (inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}) hax fence;

        haxWrapped = pkgs.writeShellScriptBin "hax" ''
          ${pinEmacsSocket}
          ${resolveKagiKey}
          ${resolveAnthropicKey}
          exec ${fence}/bin/fence -m ${hax}/bin/hax "''${@}"
        '';

        hax-mcp-src = pkgs.fetchFromGitHub {
          owner = "OleksandrChekhovskyi";
          repo = "hax-mcp";
          rev = "ae9c3e5361e6a31104b5557a8b5f65b205bb28a3";
          hash = "sha256-Lt7hm6NkGUOSzQcGIfHlVfjQAHDrE2iAO6PHiiGFIik=";
        };

        hax-mcp = pkgs.writeShellScriptBin "hax-mcp" ''
          exec ${lib.getExe pkgs.python3} ${hax-mcp-src}/hax-mcp "''${@}"
        '';
      in
      {
        home.packages = [
          haxWrapped
          fence
          hax-mcp
        ];

        xdg.configFile."hax/skills/mcp".source = "${hax-mcp-src}/skills/mcp";

        # Read-only, so `hax-mcp add/remove` fail; add servers to programs.mcp.servers instead.
        # transformMcpServer drops home-manager's null url/enabled defaults; hax-mcp rejects any `url` key next to `command`.
        xdg.configFile."hax-mcp/servers.json".text = builtins.toJSON {
          mcpServers = lib.mapAttrs (
            name: server:
            lib.hm.mcp.transformMcpServer {
              inherit server;
              extraTransforms = [ (lib.hm.mcp.wrapEnvFilesCommand { inherit pkgs name; }) ];
            }
          ) config.programs.mcp.servers;
        };

        # hax runs as `fence -m hax`, so this is its sandbox policy.
        xdg.configFile."fence/fence.json".text = builtins.toJSON {
          extends = "code";
          # The kagi MCP server, started by hax-mcp, runs inside this sandbox.
          network.allowedDomains = [ "kagi.com" ];
        };

        # Interactive /provider and /model choices still land in state.json
        # and override these defaults.
        xdg.configFile."hax/config.json".text = builtins.toJSON {
          provider = "anthropic";
          model = "claude-opus-5-5";
          bash.shell = lib.getExe self'.packages.agent-shell;
        };

        xdg.configFile."hax/AGENTS.md".source = ../../config/hax/AGENTS.md;
      };
  };
}
