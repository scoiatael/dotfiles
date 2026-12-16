{
  den.aspects.tailscale-udp-gro = {
    nixos =
      {
        lib,
        pkgs,
        utils,
        config,
        ...
      }:
      let
        unitFor =
          interface:
          let
            device = "sys-subsystem-net-devices-${utils.escapeSystemdPath interface}.device";
          in
          lib.nameValuePair "tailscale-udp-gro-${interface}" {
            wantedBy = [ "multi-user.target" ];
            bindsTo = [ device ];
            after = [ device ];
            serviceConfig.Type = "oneshot";
            script = "${lib.getExe pkgs.ethtool} -K ${interface} rx-udp-gro-forwarding on rx-gro-list off";
          };
      in
      {
        # https://tailscale.com/s/ethtool-config-udp-gro
        options.tailscale-udp-gro.interfaces = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          example = [ "enp5s0" ];
          description = "Interfaces that carry a Tailscale subnet router's or exit node's forwarded UDP traffic.";
        };
        config.systemd.services = lib.listToAttrs (map unitFor config.tailscale-udp-gro.interfaces);
      };
  };
}
