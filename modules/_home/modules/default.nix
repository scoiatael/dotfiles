{
  config,
  lib,
  pkgs,
  self',
  ...
}:
{
  home.language = {
    base = "en_GB.UTF-8";
  };

  home.packages = with pkgs; [
    patchutils
    html-tidy
    wget
    fastfetch-unwrapped
    curlie
    xh
    dive
    gnutar
    dust
    fd
    jq
    ripgrep
    units
    lsof
    ruby_3_4
    sops
    viddy
    hyperfine
    file
    imagemagick
    yarn # for yarn create
    unzip
    zip
    pwgen
    yubikey-manager
    restic
    rsync
    stylua
    self'.packages.gitblame
    # self'.packages.inflector-rs
    # self'.packages.indices
    nixd
    nix-tree

    # Fonts are taken by `.out`: a package split into outputs may install only ones without fonts (unifont does).
    jetbrains-mono.out
    dejavu_fonts.out
    noto-fonts-color-emoji.out
    unifont.out
    udev-gothic.out

    czkawka-full
  ];

  fonts.fontconfig.enable = true; # required to autoload fonts from packages

  programs = {
    gpg = {
      enable = true;
    };
    dircolors = {
      enable = true;
    };
    bat = {
      enable = true;
      config = {
        paging = "never";
      };
      # extraPackages = with pkgs.bat-extras; [ batman ];
    };
    btop = {
      enable = true;
    };
    atuin = {
      enable = true;
      flags = [ "--disable-up-arrow" ];
    };
    eza = {
      enable = true;
    };
    fzf = {
      enable = true;
      historyWidget.command = "";
    };
    zoxide = {
      enable = true;
    };
    direnv = {
      enable = true;
      nix-direnv = {
        enable = true;
      };
      stdlib = "source ${../../../config/direnvrc}";
    };
  };

  home.file.".zprofile".text = ''
    export DOOMLOCALDIR="~/.emacs.local"
    export EMACSDIR="~/.emacs.doom"
  '';

  home.file.".gnupg/dirmngr.conf".text = ''
    keyserver hkps://keys.openpgp.org/
  '';

  home.file.".gnupg/gpg-agent.conf" =
    let
      program = "/run/current-system/sw/bin/pinentry-mac";
    in
    lib.mkIf pkgs.stdenv.hostPlatform.isDarwin { text = "pinentry-program ${program}"; };

  home.activation.initPass =
    let
      gpg = lib.getExe pkgs.gnupg;
      choose = lib.getExe pkgs.choose;
      pass = lib.getExe pkgs.pass;
    in
    config.lib.dag.entryAfter [ "writeBoundary" ] ''
      if ! test -d ~/.password-store/; then
        GPG="$(${gpg} -K --with-colons | grep fpr | head -n 1 | ${choose} -f : -1 || true)"
        if test -n "$GPG"; then
           echo "Creating password store with gpg=$GPG"
           ${pass} init "$GPG"
      else
        echo "No GPG key found; skipping password store init" >&2
        fi
      fi
    '';
}
