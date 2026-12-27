{
  den,
  inputs,
  ...
}:
{
  den.hosts.aarch64-darwin.LsAir.users.lukaszczaplinski = { };
  den.homes.aarch64-darwin."lukaszczaplinski@LsAir" = { };

  den.aspects.LsAir = {
    provides.lukaszczaplinski = {
      includes = [
        den.aspects.doomemacs
        den.aspects.comma
        den.aspects.mpv
        den.aspects.companion
        den.aspects.gram
        den.aspects.maki
        den.aspects.kagi
        den.aspects.glide
        den.aspects.omniwm
        den.aspects.hax
      ];
      homeManager =
        { config, ... }:
        {
          home = {
            stateVersion = "22.05";
          };
          programs.zsh.sessionVariables.NOTMUCH_CONFIG = "${config.home.homeDirectory}/Mail/notmuch-config";
          imports = [
            den.aspects.dotfiles.homeModules."terminals/wezterm"
            # ./_lsair/zen.nix
            ../_home/modules/secretive.nix
          ];

          glide.pinnedUrls = {
            dev = "https://scoiatael.dev/";
            booksy = "https://booksy.com/pl-pl/";
            dashy = "https://dashy.heron-pollux.ts.net/";
            gn = "https://gamersnexus.net/";
            news = "https://news.kagi.com/";
            jdl = "https://core.jdslabs.com/";
            devdocs = "https://devdocs.io/";
            wtv = "https://warhammertv.com/";
            wcom = "https://www.warhammer-community.com/en-gb/";
          };
        };
    };

    darwin =
      {
        config,
        pkgs,
        lib,
        ...
      }:
      {
        imports = [
          inputs.sops-nix.darwinModules.sops
          ../_darwin/modules/default.nix
          ../_darwin/modules/lix.nix
          ../_darwin/modules/openssh-host-keys.nix
          ../_darwin/modules/compose-key/default.nix
        ];

        system.primaryUser = "lukaszczaplinski";
        ids.gids.nixbld = lib.mkForce 30000;
        networking.hostName = "LsAir";
        # hardware.notch = true;

        sops.age.sshKeyPaths = [ "/etc/ssh/ssh_host_ed25519_key" ];
        sops.secrets.lukas_ssh_config = {
          format = "binary";
          sopsFile = ../_darwin/LsAir/secrets/ssh_config;
          owner = config.system.primaryUser;
          path = "${config.users.users.${config.system.primaryUser}.home}/.ssh/config";
        };
        sops.secrets.kagimcp-env = {
          sopsFile = ../_darwin/LsAir/secrets/kagimcp.env;
          format = "dotenv";
          owner = config.system.primaryUser;
          path = "/run/secrets/kagimcp.env";
        };

        homebrew = {
          taps = [
            # {
            #   name = "scoiatael/dotfiles";
            #   clone_target = "https://github.com/scoiatael/dotfiles.git";
            #   trusted = true;
            # }
            {
              name = "RhetTbull/osxphotos";
              trusted = true;
            }
          ];
          brews = [ "rhettbull/osxphotos/osxphotos" ];
          casks = [
            "raindropio"
            "todoist-app"
            "discord"
            "steam"
            "proton-pass"
            "secretive"
            # {
            #   name = "scoiatael/dotfiles/legimi-kindle";
            #   trusted = true;
            # }
            "astropad-studio"
            "tailscale-app"
            "eqmac"
            "petrichor"
            "darrylmorley/whatcable/whatcable"
          ];
          masApps = {
            "Affinity Photo 2" = 1616822987;
            "DaisyDisk" = 411643860;
            "Proton Pass for Safari" = 6502835663;
            "(beat)" = 1549538329;
          };
        };

        nix.distributedBuilds = true;
        nix.settings.builders-use-substitutes = true;

        # nix.buildMachines = [
        #   {
        #     hostName = "192.168.180.153";
        #     sshUser = "remotebuild";
        #     sshKey = "/etc/nix/builder_ed25519";
        #     system = "x86_64-linux";
        #     supportedFeatures = [
        #       "nixos-test"
        #       "big-parallel"
        #       "kvm"
        #     ];
        #     protocol = "ssh-ng";
        #   }
        # ];

        nix.linux-builder = {
          enable = true;
          config.virtualisation.cores = 8;
          systems = [ "x86_64-linux" ];
          package = pkgs.darwin.linux-builder-x86_64;
        };
        # nix.settings.sandbox = "relaxed";
        nix.gc = {
          automatic = true;
          options = "--delete-older-than 7d";
        };
      };
  };
}
