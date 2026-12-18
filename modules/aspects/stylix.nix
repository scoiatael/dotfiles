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
      { pkgs, lib, ... }:
      let
        inherit (mkStylix pkgs) stylix;
      in
      {
        imports = [ inputs.stylix.nixosModules.stylix ];
        stylix = stylix // {
          targets.qt.platform = lib.mkForce "qtct";
        };
      };
    darwin =
      { pkgs, ... }:
      {
        imports = [ inputs.stylix.darwinModules.stylix ];
        inherit (mkStylix pkgs) stylix;
      };
  };
}
