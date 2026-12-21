{
  config,
  pkgs,
  utils,
  ...
}:
let
  device = "/dev/disk/by-id/nvme-SSDPR-PX500-01T-80-G3_700029947";
  deviceUnit = "${utils.escapeSystemdPath device}.device";
  keyFile = config.sops.secrets.nvme-key.path;
in
{
  sops.age.sshKeyPaths = [ "/etc/ssh/ssh_host_ed25519_key" ];
  # Kept in sops so the NVMe stays recoverable if the root SSD dies.
  sops.secrets.nvme-key = {
    sopsFile = ./secrets/nvme-key;
    format = "binary";
  };

  disko.devices = {
    disk.nvme = {
      type = "disk";
      inherit device;
      content = {
        type = "gpt";
        partitions.luks = {
          size = "100%";
          content = {
            type = "luks";
            name = "nvme";
            # Unlocked in stage 2 from crypttab below, so a dead NVMe can't block boot.
            initrdUnlock = false;
            settings = {
              inherit keyFile;
              allowDiscards = true;
            };
            content = {
              type = "lvm_pv";
              vg = "nvme";
            };
          };
        };
      };
    };
    lvm_vg.nvme = {
      type = "lvm_vg";
      lvs = {
        games = {
          size = "400G";
          content = {
            type = "filesystem";
            format = "ext4";
            # Owner is stored in the filesystem; a tmpfiles rule would race the nofail mount.
            extraArgs = [
              "-E"
              "root_owner=${toString config.users.users.lukaszczaplinski.uid}:${toString config.users.groups.users.gid}"
            ];
            mountpoint = "/srv/games";
            mountOptions = [
              "nofail"
              "noatime"
            ];
          };
        };
        # Incus creates one thin LV per instance in here.
        incus = {
          size = "200G";
          lvm_type = "thin-pool";
        };
      };
    };
  };

  environment.etc.crypttab.text = ''
    nvme /dev/disk/by-partlabel/disk-nvme-luks ${keyFile} luks,discard,nofail
  '';

  # Pinned because the games filesystem root is created with this uid.
  users.users.lukaszczaplinski.uid = 1000;

  incus.rootPool = "nvme";
  virtualisation.incus.preseed.storage_pools = [
    {
      name = "nvme";
      driver = "lvm";
      config = {
        source = "nvme";
        "lvm.thinpool_name" = "incus";
        # The VG also holds the games LV, and Incus refuses a non-empty VG without this.
        "lvm.vg.force_reuse" = "true";
      };
    }
  ];
  # disko-format only creates what is missing, so switch and every boot can run it.
  systemd.services.disko-nvme = {
    description = "Create the NVMe disko layout if missing";
    # disko-format expects modprobe from the caller PATH.
    path = [ pkgs.kmod ];
    requires = [ deviceUnit ];
    after = [ deviceUnit ];
    before = [
      "systemd-cryptsetup@nvme.service"
      "srv-games.mount"
      "incus.service"
      "incus-preseed.service"
    ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${config.system.build.format}/bin/disko-format";
    };
  };
  systemd.services.incus = {
    wants = [ "systemd-cryptsetup@nvme.service" ];
    after = [
      "disko-nvme.service"
      "systemd-cryptsetup@nvme.service"
    ];
  };
}
