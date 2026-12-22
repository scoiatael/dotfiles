{
  # Based on https://gist.github.com/stefansundin/c89fd15bae5a58831790
  den.aspects.webapps = {
    homeManager =
      {
        lib,
        config,
        pkgs,
        ...
      }:
      let
        inherit (lib) mkOption types;
        cfg = config.webapps;

        appModule =
          { name, ... }:
          {
            options = {
              url = mkOption {
                type = types.str;
                description = "Page the app window opens.";
              };
              displayName = mkOption {
                type = types.str;
                default = name;
                description = "Name shown in the Dock, Cmd-Tab and Finder.";
              };
              icon = mkOption {
                type = types.nullOr types.path;
                default = null;
                description = "An .icns file, or a square .png converted to one, for the app bundle.";
              };
              debugPort = mkOption {
                type = types.nullOr types.port;
                default = null;
                description = "Expose the Chrome DevTools Protocol on this port, for scripting the app.";
              };
              extraFlags = mkOption {
                type = types.listOf types.str;
                default = [ ];
                description = "Extra Chromium command-line flags.";
              };
            };
          };

        mkWebapp =
          name: app:
          let
            flags = [
              "--app=${app.url}"
              "--no-first-run"
              "--no-default-browser-check"
            ]
            ++ lib.optional (app.debugPort != null) "--remote-debugging-port=${toString app.debugPort}"
            ++ app.extraFlags;

            launcher = ''
              #!/bin/sh
              profile="$HOME/Library/Application Support/webapps/${name}"
              mkdir -p "$profile"
              exec ${lib.escapeShellArg cfg.chromium} --user-data-dir="$profile" ${lib.escapeShellArgs flags} "$@"
            '';

            # The usage strings are needed because macOS can attribute camera and mic requests to this bundle.
            infoPlist = lib.generators.toPlist { escape = true; } (
              {
                CFBundleName = app.displayName;
                CFBundleDisplayName = app.displayName;
                CFBundleIdentifier = "local.webapps.${name}";
                CFBundleExecutable = "webapp";
                CFBundlePackageType = "APPL";
                CFBundleVersion = "1";
                CFBundleShortVersionString = "1";
                NSHighResolutionCapable = true;
                NSCameraUsageDescription = "${app.displayName} wants to use the camera.";
                NSMicrophoneUsageDescription = "${app.displayName} wants to use the microphone.";
              }
              // lib.optionalAttrs (app.icon != null) { CFBundleIconFile = "icon.icns"; }
            );

            bundle = "$out/Applications/${app.displayName}.app/Contents";
          in
          pkgs.runCommand "webapp-${name}"
            {
              inherit launcher infoPlist;
              passAsFile = [
                "launcher"
                "infoPlist"
              ];
            }
            ''
              mkdir -p "${bundle}/MacOS" "${bundle}/Resources"
              cp "$infoPlistPath" "${bundle}/Info.plist"
              install -m 755 "$launcherPath" "${bundle}/MacOS/webapp"
              ${lib.optionalString (app.icon != null) (
                if lib.hasSuffix ".png" (toString app.icon) then
                  ''${pkgs.libicns}/bin/png2icns "${bundle}/Resources/icon.icns" ${app.icon}''
                else
                  ''cp ${app.icon} "${bundle}/Resources/icon.icns"''
              )}
            '';
      in
      {
        options.webapps = {
          chromium = mkOption {
            type = types.str;
            default = "/Applications/Chromium.app/Contents/MacOS/Chromium";
            description = "Chromium binary every web app runs on.";
          };
          apps = mkOption {
            type = types.attrsOf (types.submodule appModule);
            default = { };
            example = lib.literalExpression ''{ slack.url = "https://app.slack.com/client"; }'';
            description = "Tab-less Chromium apps, each with its own profile under ~/Library/Application Support/webapps.";
          };
        };

        config.home.packages = lib.mapAttrsToList mkWebapp cfg.apps;
      };

    darwin.homebrew.casks = [ "ungoogled-chromium" ];
  };
}
