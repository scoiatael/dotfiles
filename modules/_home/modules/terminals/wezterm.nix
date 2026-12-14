{ lib, pkgs, ... }:

{
  programs.wezterm = {
    enable = true;
    extraConfig = lib.mkMerge [
      (builtins.readFile ../../../../config/wezterm/config.lua)
      (lib.strings.optionalString pkgs.stdenv.hostPlatform.isLinux ''
        config.dpi=72
      '')
      (builtins.readFile ../../../../config/wezterm/modal.lua)
      ''
        local smart_splits_backend_dir = "${
          pkgs.callPackage ../../../aspects/_neovim/smart-splits-backend-wezterm.nix { }
        }"
      ''
      (builtins.readFile ../../../../config/wezterm/smart-splits.lua)
      ''
        return config
      ''
    ];
  };
}
