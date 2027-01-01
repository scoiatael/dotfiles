{
  self',
  config,
  lib,
  pkgs,
  ...
}:

let
  drv = self'.packages.musubi;
  stateDir = "/var/lib/musubi";
in
{
  users.groups.musubi = { };

  # SrvVG unlocks at runtime (see modules/_nixos/framework/nfs.nix), not in
  # initrd, so this can't be a fileSystems entry: local-fs.target would wait
  # for the device at boot. Mount it the same way nfs.nix mounts SrvVG-nfs.
  systemd.services.musubi-mount = {
    description = "Mount the jj-musubi hub volume";
    after = [ "mount_nfs.service" ];
    requires = [ "mount_nfs.service" ];
    wantedBy = [ "multi-user.target" ];
    path = [
      pkgs.lvm2
      pkgs.util-linux
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      lvchange -a y SrvVG/musubi
      mkdir -p ${stateDir}
      mount /dev/mapper/SrvVG-musubi ${stateDir}
    '';
  };

  # The mounted LV comes up root-owned; musubi needs to own it to bootstrap ~/.ssh
  # and its hub directory.
  systemd.services.musubi-prepare = {
    description = "Ownership for the jj-musubi hub volume";
    wantedBy = [ "multi-user.target" ];
    before = [ "musubi-hub.service" ];
    after = [ "musubi-mount.service" ];
    requires = [ "musubi-mount.service" ];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${pkgs.coreutils}/bin/install -d -o musubi -g musubi -m 0700 ${stateDir}";
      RemainAfterExit = true;
    };
  };

  users.users.musubi = {
    isSystemUser = true;
    group = "musubi";
    home = stateDir;
    # Forced commands run via the user's shell; nologin would break the hub protocol.
    shell = pkgs.bash;
    openssh.authorizedKeys.keys = [
      "ecdsa-sha2-nistp256 AAAAE2VjZHNhLXNoYTItbmlzdHAyNTYAAAAIbmlzdHAyNTYAAABBBHqPfAOEkybKC4aBtpysiR0zqLJGqZfL2JIMhQc5HTR0AOt6MWT3u7RgxqguoZGeLofrA0Egbf55+KSy9+jE/8E= air@scoiatael.dev"
      "ecdsa-sha2-nistp256 AAAAE2VjZHNhLXNoYTItbmlzdHAyNTYAAAAIbmlzdHAyNTYAAABBBHJuPvZPJb9gGxF3EczaLOAUs4uzN06sk5AOSGGGozYy9j7xV+OdgTwVn3020l7Q85F0rCFBjRXyKm6uBOrilWw= SSH-with-auth@secretive.LsAir.local"
    ];
  };

  # The hub's musubi must be on the PATH of non-interactive ssh shells, and it
  # shells out to jj and git (upstream prerequisites for the hub machine).
  environment.systemPackages = [
    drv
    pkgs.jj
    pkgs.git
  ];

  # Tier-1 containment for the per-connection processes sshd spawns as this user.
  # Restriction to the hub protocol itself stays with the forced command musubi
  # installs in authorized_keys on first connection.
  services.openssh.extraConfig = ''
    Match User musubi
      DisableForwarding yes
      PermitTTY no
  '';

  systemd.services.musubi-hub = {
    description = "jj-musubi hub";
    wantedBy = [ "multi-user.target" ];
    after = [
      "network-online.target"
      "musubi-prepare.service"
    ];
    wants = [ "network-online.target" ];
    requires = [ "musubi-prepare.service" ];
    serviceConfig = {
      User = "musubi";
      Group = "musubi";
      # The hub shells out to git when creating a hive's object store; give the
      # unit an explicit PATH rather than relying on systemd's default.
      Environment = [
        "PATH=${lib.makeBinPath [
          pkgs.git
          pkgs.jj
        ]}:/run/current-system/sw/bin"
      ];
      # No --dir: the default hub dir is ~/musubi-hub, and home = /var/lib/musubi
      # puts it where we want it. Serving without --dir also records hub.path,
      # which `musubi hub connect` needs to find the hub over ssh — a --dir-served
      # hub requires hand-maintained command="musubi hub connect --dir <dir>"
      # entries in authorized_keys (upstream troubleshooting: "Reaching the hub").
      ExecStart = "${lib.getExe drv} hub --advertise musubi";
      Restart = "always";
      RestartSec = 5;
      UMask = "0077";
      NoNewPrivileges = true;
      ProtectSystem = "strict";
      ReadWritePaths = [ stateDir ];
      ProtectHome = true;
      PrivateTmp = true;
      DevicePolicy = "closed";
      CapabilityBoundingSet = [ ];
      RestrictAddressFamilies = [
        "AF_UNIX"
        "AF_INET"
        "AF_INET6"
      ];
      SystemCallFilter = [ "@system-service" ];
      SystemCallErrorNumber = "EPERM";
      RestrictNamespaces = true;
      LockPersonality = true;
      RestrictRealtime = true;
      RestrictSUIDSGID = true;
      ProtectClock = true;
      ProtectHostname = true;
      ProtectKernelLogs = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectControlGroups = true;
      MemoryDenyWriteExecute = true;
    };
  };

  services.restic.backups.musubi = {
    user = "restic";
    package = pkgs.writeShellScriptBin "restic" '' exec /run/wrappers/bin/restic "$@" '';
    passwordFile = config.sops.secrets.restic-password.path;
    paths = [ stateDir ];
    repository = "/srv/nfs/backups/musubi";
  };
}
