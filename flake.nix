# DO-NOT-EDIT. This file was auto-generated using github:denful/flake-file.
# Use `nix run .#write-flake` to regenerate it.
{
  description = "My den-ful nix setup (home-manager, nixos, nix-darwin)";

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./modules);

  inputs = {
    darwin.url = "github:LnL7/nix-darwin/nix-darwin-26.11";
    den.url = "github:denful/den";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-file.url = "github:vic/flake-file";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    glide.url = "github:glide-browser/glide.nix";
    home-manager.url = "github:nix-community/home-manager/release-26.11";
    import-tree.url = "github:denful/import-tree";
    llm-agents = {
      url = "github:numtide/llm-agents.nix";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };
    maki.url = "github:tontinton/maki";
    niri-nix.url = "git+https://codeberg.org/BANanaD3V/niri-nix";
    nix-auto-follow = {
      url = "github:fzakaria/nix-auto-follow";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-gram-extensions = {
      url = "git+https://codeberg.org/niklaskorz/nix-gram-extensions";
      inputs.nixpkgs.follows = "wasip2-nixpkgs";
    };
    nix-index-database.url = "github:nix-community/nix-index-database";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11-small";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    noctalia.url = "github:noctalia-dev/noctalia";
    parrhasius = {
      url = "git+https://git.sr.ht/~scoiatael/parrhasius";
      flake = false;
    };
    pixie-sddm.url = "github:xCaptaiN09/pixie-sddm";
    plasma-manager = {
      url = "github:nix-community/plasma-manager";
      inputs = {
        home-manager.follows = "home-manager";
        nixpkgs.follows = "nixpkgs";
      };
    };
    pyproject-build-systems.url = "github:pyproject-nix/build-system-pkgs";
    pyproject-nix.url = "github:pyproject-nix/pyproject.nix";
    sops-nix.url = "github:Mic92/sops-nix";
    stylix.url = "github:nix-community/stylix/release-26.11";
    typenix.url = "github:ryanrasti/typenix";
    uv2nix.url = "github:pyproject-nix/uv2nix";
    walker.url = "github:abenz1267/walker";
    wasip2-nixpkgs.url = "github:niklaskorz/nixpkgs/wasip2-rustc";
    zen-browser.url = "github:0xc000022070/zen-browser-flake";
  };
}
