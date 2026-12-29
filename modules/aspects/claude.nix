{
  den,
  dotfiles,
  inputs,
  ...
}:
{
  # mcp for nono itself and the profiles claudeSandboxed needs.
  den.aspects.claude.includes = [
    den.aspects.llm-agents
    den.aspects.mcp
  ];

  # ,wait-for-focus posts clickable toasts with it; the nixpkgs build never gets notification permission.
  den.aspects.claude.darwin.homebrew.brews = [ "terminal-notifier" ];

  den.aspects.claude.homeManager =
    {
      config,
      lib,
      pkgs,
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
        resolveApiKeys
        nono
        nono-packs
        ;
      claude = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.claude-code.overrideAttrs {
        disableTelemetry = true;
      };
      # nono plus --rollback is the boundary inside the sandbox, so the flag
      # pins auto there regardless of what project settings ask for.
      claudeSandboxed = pkgs.writeShellScriptBin "claude-sandboxed" ''
        ${resolveApiKeys}
        exec ${lib.getExe' nono "nono"} run \
          --profile claudeSandboxed \
          -- \
          ${lib.getExe' claude "claude"} \
          --permission-mode auto "$@"
      '';
      claudeWrapped = pkgs.writeShellScriptBin "claude" ''
        ${resolveApiKeys}
        exec ${lib.getExe' claude "claude"} "$@"
      '';
    in
    {
      home.packages = [
        claudeSandboxed
        self'.packages.claude-url-allowlist
        self'.packages.claude-bash-guard
        self'.packages.gram-approve
        self'.packages.gram-review
        self'.packages.wait-for-focus
        self'.packages.claude-statusline
        self'.packages.claude-roam-index
      ];

      # The base policy claudeSandboxed extends. The `mcp' aspect owns
      # ~/.config/nono/profiles and merges this in as claude.json.
      nono.extraPacks.claude = "${nono-packs}/claude";

      programs.git.ignores = lib.mkAfter [ "/.claude/settings.local.json" ];

      programs.claude-code = {
        enable = true;
        enableMcpIntegration = true;

        plugins.nono = "${nono-packs}/claude";

        package = claudeWrapped;

        context = ../../config/claude/CLAUDE.md;
        skills = ../../config/claude/skills;

        settings = {
          tui = "default";
          spinnerTipsEnabled = false;
          # Memory lives in org-roam; see the Memory section of CLAUDE.md.
          autoMemoryEnabled = false;

          # Manual /compact stays available.
          env.DISABLE_AUTO_COMPACT = "1";

          permissions = {
            defaultMode = "auto";

            additionalDirectories = [
              "${config.home.homeDirectory}/dotfiles"
              "${config.home.homeDirectory}/Documents/worktrees"
            ];

            # [[id:caabd499-2344-4dd7-a9de-72fe04af0a49][llm-codegraph]]
            # MCP servers reach claude through home-manager's generated plugin, hence the prefix.
            allow = [
              "mcp__plugin_claude-code-home-manager_codegraph__*"
              "Read(/${config.home.homeDirectory}/org/roam/**)"
              "Read(//nix/store/**)"
              # Other sessions' scratchpads and tools' temp output; /tmp is a symlink to it.
              "Read(//private/tmp/**)"
              "Read(//tmp/**)"
            ];

            # Commits and writes into ~ depend on the directory, which a rule
            # cannot match, so the hook below decides both.
            # codex-review needs the Codex CLI, which isn't installed; second-opinion covers it.
            deny = [ "Skill(wooting-dev:codex-review)" ];
          };

          # claude-bash-guard already confines commits to linked worktrees; this
          # stops the auto mode classifier from blocking them there.
          autoMode = {
            environment = [
              "$defaults"
              "Linked git worktrees under ~/Documents/worktrees, named <repo>.<branch-slug>, hold the user's own feature branches. The claude-bash-guard hook refuses git commit outside them."
            ];
            allow = [
              "$defaults"
              "git commit, and git push of the checked-out branch to origin (including a branch with an open PR), when run inside a linked worktree under ~/Documents/worktrees. This does not cover force-push or pushing to main or master."
            ];
          };

          statusLine = {
            type = "command";
            command = "claude-statusline";
          };

          # Keeps files out of ~ itself — for the file tools by path, for Bash
          # by parsing the command — keeps commits to linked worktrees, keeps
          # Github writes to the form gram-approve can check, and refuses
          # commands with more moving parts than it can account for.
          hooks.PreToolUse = [
            {
              matcher = "Bash|Write|Edit|NotebookEdit";
              hooks = [
                {
                  type = "command";
                  command = "claude-bash-guard";
                }
              ];
            }
            # Auto mode would otherwise write tracker items and comments
            # unseen, so each must match a preview approved in Gram.
            {
              matcher = "Bash|mcp__claude_ai_Linear__save_(project|issue|milestone|document)";
              hooks = [
                {
                  type = "command";
                  command = "gram-approve --hook";
                }
              ];
            }
          ];

          # Org-roam is read lazily, so a fact the agent doesn't know to search
          # for needs its title in context from the start.
          hooks.SessionStart = [
            {
              hooks = [
                {
                  type = "command";
                  command = "claude-roam-index";
                }
              ];
            }
          ];

          hooks.UserPromptSubmit = [
            {
              hooks = [
                {
                  type = "command";
                  command = "codegraph prompt-hook";
                }
              ];
            }
          ];
        };
      };
    };
}
