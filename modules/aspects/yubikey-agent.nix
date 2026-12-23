{
  den.aspects.yubikey-agent = {
    homeManager =
      {
        config,
        lib,
        pkgs,
        self',
        ...
      }:
      let
        package = self'.packages.yubikey-agent;
        socket = "${config.home.homeDirectory}/.local/state/yubikey-agent/yubikey-agent.sock";
      in
      {
        home.packages = [ package ];
        home.sessionVariables.SSH_AUTH_SOCK = socket;

        # Shared PC/SC access lets gpg (git signing, pass) use the YubiKey while the agent holds it.
        programs.gpg.scdaemonSettings = {
          disable-ccid = true;
          pcsc-shared = true;
        };

        # Not home-manager's services.yubikey-agent: its launchd socket activation clashes with
        # the agent deleting and re-creating the socket itself, which strands the first connection.
        launchd.agents.yubikey-agent = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
          enable = true;
          config = {
            ProgramArguments = [
              (lib.getExe package)
              "-l"
              socket
            ];
            RunAtLoad = true;
            KeepAlive = true;
            ProcessType = "Interactive";
            StandardErrorPath = "${config.home.homeDirectory}/Library/Logs/yubikey-agent.log";
          };
        };
      };

    darwin =
      { lib, ... }:
      {
        programs.gnupg.agent.enableSSHSupport = lib.mkForce false;
      };
  };
}
