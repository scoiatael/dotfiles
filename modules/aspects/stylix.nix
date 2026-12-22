{ inputs, ... }:

let
  mkStylix = pkgs: {
    stylix = {
      enable = true;
      base16Scheme = "${pkgs.base16-schemes}/share/themes/catppuccin-frappe.yaml";
      polarity = "dark";
    };
  };
in
{
  den.aspects.stylix = {
    nixos =
      { pkgs, ... }:
      {
        imports = [ inputs.stylix.nixosModules.stylix ];
        inherit (mkStylix pkgs) stylix;
      };
    # stylix themes Qt only via qtct, which Plasma does not support; leave Qt to Plasma.
    homeManager =
      { lib, osConfig, ... }:
      {
        stylix.targets.qt.enable = lib.mkIf (
          osConfig.services.desktopManager.plasma6.enable or false
        ) false;
      };
    darwin =
      { pkgs, ... }:
      {
        imports = [ inputs.stylix.darwinModules.stylix ];
        inherit (mkStylix pkgs) stylix;
      };
  };
}
