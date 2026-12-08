{ lib, inputs, ... }:
let
  # Fonts Emacs falls back to for symbols the main font lacks, keyed by package pname.
  fallbackFonts = {
    unifont = "unifont.otf";
    dejavu-fonts = "DejaVuSans.ttf";
    noto-fonts-color-emoji = "NotoColorEmoji.ttf";
  };

  hosts = inputs.self.darwinConfigurations // inputs.self.nixosConfigurations;

  fontCheck =
    pkgs: name: hm:
    let
      pnames = map (p: p.pname or "") hm.home.packages;
      expected = lib.attrValues (lib.filterAttrs (pname: _: lib.elem pname pnames) fallbackFonts);
    in
    pkgs.runCommand "fonts-${name}" { } ''
      for font in ${lib.escapeShellArgs expected}; do
        if ! find -L ${hm.home.path}/share/fonts -name "$font" | grep -q .; then
          echo "${name}: $font is missing from home.path; is its package installing an output without fonts?"
          exit 1
        fi
      done
      touch $out
    '';

  hostChecks =
    host: cfg:
    let
      inherit (cfg) pkgs;
      users = cfg.config.home-manager.users or { };
    in
    {
      ${pkgs.stdenv.hostPlatform.system} = lib.mapAttrs' (
        user: hm: lib.nameValuePair "fonts-${host}-${user}" (fontCheck pkgs "${host}-${user}" hm)
      ) users;
    };
in
{
  flake.checks = lib.foldl' lib.recursiveUpdate { } (lib.mapAttrsToList hostChecks hosts);
}
