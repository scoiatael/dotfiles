{
  den.aspects.incus = {
    nixos =
      { self', ... }:
      let
        defaultDevices = {
          eth0 = {
            name = "eth0";
            network = "incusbr0";
            type = "nic";
          };
          root = {
            path = "/";
            pool = "default";
            type = "disk";
          };
        };
      in
      {
        # incus-admin is root-equivalent on the host; the including host sets who may SSH in.
        users.users.incant = {
          isNormalUser = true;
          description = "Shared user for incant VMs";
          extraGroups = [ "incus-admin" ];
          packages = [ self'.packages.incant ];
        };
        virtualisation.incus = {
          enable = true;
          preseed = {
            config."core.https_address" = ":8443";
            # Shared by devops via restricted trust tokens; restricted=true blocks host-path disks and privileged instances.
            projects = [
              {
                name = "devops";
                config = {
                  "features.images" = "false";
                  "restricted" = "true";
                  "limits.instances" = "4";
                  "limits.memory" = "8GiB";
                };
              }
            ];
            networks = [
              {
                name = "incusbr0";
                type = "bridge";
                config = {
                  "ipv4.address" = "10.0.100.1/24";
                  "ipv4.nat" = "true";
                  "ipv6.address" = "none";
                };
              }
            ];
            storage_pools = [
              {
                name = "default";
                driver = "dir";
              }
            ];
            profiles = [
              {
                name = "default";
                devices = defaultDevices;
              }
              {
                name = "default";
                project = "devops";
                # A project with limits.memory refuses instances that don't set their own.
                config."limits.memory" = "2GiB";
                devices = defaultDevices;
              }
            ];
          };
        };
        # Incus on NixOS requires the nftables firewall backend.
        networking.nftables.enable = true;
        networking.firewall.trustedInterfaces = [ "incusbr0" ];
        networking.firewall.interfaces.tailscale0.allowedTCPPorts = [ 8443 ];
      };
  };
}
