# @ts: { inputs: Inputs; lib: Lib; pkgs: Pkgs }
{
  inputs,
  lib,
  pkgs,
  ...
}:

let
  # Pixie stretches the avatar to a square and clips it to a circle, so pad it to fit inside that circle.
  avatar = pkgs.runCommand "cacochan-avatar.png" { nativeBuildInputs = [ pkgs.imagemagick ]; } ''
    magick ${../../config/doom/cacochan.png} -trim +repage -background none -gravity center -extent 290x290 png:$out
  '';

  theme = inputs.pixie-sddm.packages.${pkgs.stdenv.hostPlatform.system}.pixie-sddm.override {
    inherit avatar;
  };

  sddm = pkgs.kdePackages.sddm.override {
    extraPackages = [
      pkgs.kdePackages.qtsvg
      pkgs.kdePackages.qtdeclarative
      pkgs.kdePackages.qt5compat
    ];
  };

  preview = pkgs.writeShellApplication {
    name = "pixie-sddm-preview";
    meta.platforms = lib.platforms.linux;
    text = ''
      exec ${sddm}/bin/sddm-greeter-qt6 --test-mode --theme ${theme}/share/sddm/themes/pixie "$@"
    '';
  };
in
theme.overrideAttrs (old: {
  passthru = (old.passthru or { }) // {
    inherit preview;
  };
})
