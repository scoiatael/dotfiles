{
  den,
  inputs,
  dotfiles,
  ...
}:
{
  den.hosts.aarch64-darwin.LsWootingMBP.users.lukas = { };

  den.aspects.LsWootingMBP = {
    provides.lukas = {
      includes = [
        den.aspects.llm
        den.aspects.claude
        den.aspects.mcp
        den.aspects.doomemacs
        den.aspects.comma
        den.aspects.neovim
        den.aspects.stylix
        den.aspects.glide
        den.aspects.companion
        den.aspects.kagi
        (den.batteries.user-shell "zsh")
        den.batteries.mkBackupCommand
        den.aspects.canario
        den.aspects.gram
        den.aspects.delta
        den.aspects.rex
        den.aspects.fly
        den.aspects.webapps
      ];
      homeManager =
        {
          pkgs,
          lib,
          ...
        }:

        {
          imports = [
            dotfiles.homeModules.zsh
            ../_home/modules/default.nix
            ../_home/modules/cli.nix
            ../_home/modules/git.nix
            ../_home/modules/multiplexers/tmux.nix
            ../_home/modules/terminals/wezterm.nix
          ];

          webapps.apps =
            let
              dashboardIcon =
                name: hash:
                pkgs.fetchurl {
                  url = "https://raw.githubusercontent.com/homarr-labs/dashboard-icons/a3b1928ca23eb004d33577c7473474aeb0d58bef/png/${name}.png";
                  inherit hash;
                };
              gatherIcon = dashboardIcon "gather" "sha256-IXdnanxFxiwnuOQypeA5fLRqVpRCxuxmqekSbRcuORg=";
            in
            {
              notion = {
                url = "https://app.notion.com";
                displayName = "Notion";
                icon = dashboardIcon "notion" "sha256-OF02Dpltw2u1ln7j7rG9shtp/st0sHhMU1dBVqlz9vE=";
              };
              gather = {
                url = "https://app.gather.town/app/oiZp6OnQZKD7RX51/Wooting%20World";
                displayName = "Gather";
                icon = gatherIcon;
              };
              gatherV2 = {
                url = "https://app.v2.gather.town/app/wooting-officehev2-bfb336c4-e33b-4fc5-aeeb-f5bbc2e4f910";
                displayName = "Gather v2";
                icon = gatherIcon;
              };
              gmail = {
                url = "https://mail.google.com/mail/u/0/";
                displayName = "Gmail";
                icon = dashboardIcon "gmail" "sha256-ABl4wcL3X/jXcQNIKO/nqTlGNAj8a2RnrpUGMcduGdE=";
              };
            };

          glide.pinnedUrls = {
            gcal = "https://calendar.google.com/calendar/u/0/r";
            uptime = "https://dashboard.uptimerobot.com/";
            do = "https://cloud.digitalocean.com/apps";
            temporal = "https://temporal-ui.tail4b94e5.ts.net/namespaces/default/workflows";
            flux = "https://flux-web.tail4b94e5.ts.net/";
            tailscale = "https://login.tailscale.com/admin/machines";
            preview = "https://preview-control.tail4b94e5.ts.net/";
            mono = "https://mono.wooting.io/";
            linear = "https://linear.app/wooting/reviews";
            shopify = "https://admin.shopify.com/";
            figma = "https://www.figma.com/jam";
            monitoring = "https://ui.honeycomb.io/";
            incidents = "https://app.incident.io/";
          };

          doomemacs.variables = {
            "scoiatael/companion-backend" = "'claude";
          };

          accounts.email.accounts = {
            "lukasz@wooting.io" = {
              primary = true;
              himalaya.enable = true;
              imap = {
                port = 993;
                host = "imap.gmail.com";
                authentication = "plain";
              };
              realName = "Lukas Czaplinski";
              userName = "lukasz@wooting.io";
              passwordCommand = [
                (lib.getExe pkgs.pass)
                "himalaya-gmail-app-password"
              ];
              address = "lukasz@wooting.io";
            };
          };

          programs.himalaya.enable = true;

          programs.git.settings.user = {
            email = "lukasz@wooting.io";
            name = "Lukas Czaplinski";
            signingkey = "E871295C0EFA7DBFA9E673CC7135745D2C62273D";
          };

          home = {
            username = "lukas";
            homeDirectory = "/Users/lukas";
            stateVersion = "22.05";
          };
        };
    };

    darwin =
      {
        pkgs,
        config,
        ...
      }:

      {
        imports = [
          inputs.sops-nix.darwinModules.sops
          ../_darwin/modules/default.nix
          ../_darwin/modules/aerospace.nix
          ../_darwin/modules/sketchybar.nix
          ../_darwin/modules/lix.nix
          ../_darwin/modules/openssh-host-keys.nix
          ../_darwin/modules/compose-key/default.nix
        ];

        system.primaryUser = "lukas";

        sops.age.sshKeyPaths = [ "/etc/ssh/ssh_host_ed25519_key" ];
        sops.secrets.lukas_ssh_config = {
          format = "binary";
          sopsFile = ../_darwin/LsWootingMBP/secrets/ssh_config;
          owner = config.system.primaryUser;
          path = "${config.users.users.${config.system.primaryUser}.home}/.ssh/config";
        };
        sops.secrets.kagimcp-env = {
          sopsFile = ../_darwin/LsWootingMBP/secrets/kagimcp.env;
          format = "dotenv";
          owner = config.system.primaryUser;
          path = "/run/secrets/kagimcp.env";
        };

        users.users.lukas = {
          name = "lukas";
          home = "/Users/lukas";
        };

        # hardware.notch = false;
        homebrew = {
          casks = [
            "raycast"
            "bitwarden"
            "slack"
            "domzilla-caffeine"
            "google-drive"
            "monodraw"
            "altair-graphql-client"
            "forklift"
            "mitmproxy"
            "astropad-studio"
            "utm"
            "tailscale-app"
            "eqmac"
            "keymapp"
            "darrylmorley/whatcable/whatcable"
          ];
        };
        nix.linux-builder = {
          enable = true;
          systems = [ "x86_64-linux" ];
          package = pkgs.darwin.linux-builder-x86_64;
        };
        #  nix.linux-builder = {
        #   enable = true;
        #  systems = [ "x86_64-linux" "aarch64-linux" ];
        #  config.boot.binfmt.emulatedSystems = [ "x86_64-linux" ];
        # };
        # nix.settings.trusted-users = [ "@admin" ];
        # services.aerospace.settings.gaps.outer.top = lib.mkForce 42;
        home-manager.extraSpecialArgs = inputs;
        nix.gc = {
          automatic = true;
          options = "--delete-older-than 7d";
        };
      };
  };
}
