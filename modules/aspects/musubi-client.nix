{
  den.aspects.musubi-client = {
    homeManager =
      {
        config,
        lib,
        pkgs,
        self',
        ...
      }:
      let
        package = self'.packages.musubi;
      in
      {
        home.packages = [ package ];

        # `musubi daemon install` drops ~/Library/LaunchAgents/io.github.bos.musubi.plist
        # by hand; this is the same agent, managed. Run `musubi daemon uninstall` once
        # before the first rebuild that includes this aspect, so both never run together.
        launchd.agents.musubi-daemon = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
          enable = true;
          config = {
            ProgramArguments = [
              (lib.getExe package)
              "daemon"
            ];
            # launchd agents get a bare system PATH; the daemon shells out to
            # git, jj and ssh. Without this, syncs fail with "failed to run git
            # ... No such file or directory".
            EnvironmentVariables.PATH = (lib.makeBinPath [
              pkgs.git
              pkgs.jj
            ]) + ":/usr/bin:/bin:/usr/sbin:/sbin";
            RunAtLoad = true;
            KeepAlive.SuccessfulExit = false;
            LimitLoadToSessionType = [
              "Aqua"
              "Background"
            ];
            ProcessType = "Background";
            StandardOutPath = "${config.home.homeDirectory}/.local/state/musubi/daemon.log";
            StandardErrorPath = "${config.home.homeDirectory}/.local/state/musubi/daemon.log";
          };
        };
      };
  };
}
