{ inputs, ... }:
{
  flake-file.inputs.parrhasius = {
    url = "git+https://git.sr.ht/~scoiatael/parrhasius";
    flake = false;
  };
  den.aspects.parrhasius = {
    nixos =
      {
        config,
        pkgs,
        ...
      }:
      let
        environmentFile = pkgs.writeTextFile {
          name = "parrhasius.env";
          text = ''
            SERVE="/srv/nfs/downloads/parrhasius.db/"
            RAILS_ENV="production"
            RACK_ENV="production"
            SOLID_QUEUE_IN_PUMA="1"
            C_INCLUDE_PATH="${pkgs.libyaml.dev}/include"
            LIBRARY_PATH="${pkgs.libyaml}/lib"
            WEB_CONCURRENCY="4"
            BUNDLE_HOME="/var/lib/parrhasius-gems"
            DATABASE_URL="sqlite3:///var/lib/parrhasius-db/production.sqlite3"
            LD_LIBRARY_PATH="${pkgs.vips.out}/lib"
            ANTHROPIC_BASE_URL="https://llama.heron-pollux.ts.net"
          '';
        };
      in
      {
        users.users.parrhasius = {
          isSystemUser = true;
          home = "/var/lib/parrhasius";
          createHome = true;
          group = "parrhasius";
          shell = "/run/current-system/sw/bin/nologin";
        };
        users.groups.parrhasius = { };

        systemd.services.parrhasius = {
          description = "Parrhasius";
          wantedBy = [ "default.target" ];
          path = [
            pkgs.ruby_3_4.devEnv
            pkgs.bun
            pkgs.gnumake
            pkgs.gcc
            pkgs.gnutar
            pkgs.gzip
            pkgs.pkg-config
            pkgs.imagemagick
          ];

          preStart = ''
            export PKG_CONFIG_PATH="${pkgs.sqlite.dev}/lib/pkgconfig"
            export CPATH="${pkgs.sqlite.dev}/include"
            cp -r --no-preserve=mode -t ./ ${inputs.parrhasius}/*
            chmod u+w -R ./
            bundle config build.sqlite3 --enable-system-libraries
            bundle install
            bundle exec rake build
            bundle exec rake db:migrate
          '';

          script = ''
            bundle exec puma --bind=tcp://0.0.0.0:4567 -C config/puma.rb
          '';

          environment = {
            TAILWINDCSS_INSTALL_DIR = "${pkgs.tailwindcss_4}/bin";
          };

          serviceConfig = {
            Type = "simple";
            WorkingDirectory = config.users.users.parrhasius.home;
            Restart = "on-failure";
            User = config.users.users.parrhasius.name;
            StateDirectory = "parrhasius-db parrhasius-gems parrhasius-bun";
            EnvironmentFile = [
              config.sops.secrets.parrhasius-env.path
              environmentFile
            ];
          };
        };
      };
  };
}
