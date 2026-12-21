{
  inputs,
  ...
}:
{
  flake-file.inputs.glide.url = "github:glide-browser/glide.nix";
  den.aspects.glide =
    let
      extraPolicies = {
        EnterprisePoliciesEnabled = true;
        AutofillAddressEnabled = true;
        PasswordManagedEnabled = false;
        OfferToSaveLogins = false;
        PictureInPicture = false;

        SearchEngines = {
          Add = [
            {
              Name = "Kagi";
              URLTemplate = "https://kagi.com/search?q={searchTerms}";
              SuggestURLTemplate = "https://kagi.com/api/autosuggest?q={searchTerms}";
              IconURL = "https://kagi.com/favicon.ico";
              Alias = "@kagi";
            }
          ];
          Default = "Kagi";
        };
      };
    in
    {
      nixos = { pkgs, ... }: {
        environment.systemPackages = [
          (inputs.glide.packages.${pkgs.stdenv.hostPlatform.system}.default.override {
            inherit extraPolicies;
          })
        ];
      };
      homeManager = { lib, config, ... }: {
        options.glide.pinnedUrls = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          default = { };
          example = lib.literalExpression ''{ calendar = "https://calendar.google.com/calendar/u/0/r"; }'';
          description = ''
            Glide pinned URLs for quick-open menu under SPC-o
          '';
        };
        config.xdg.configFile."glide/glide.ts".text = lib.strings.concatLines [
          ''
            const pinnedUrls = ${builtins.toJSON config.glide.pinnedUrls};
          ''
          (builtins.readFile ./_glide/glide.ts)
        ];
      };
      darwin = {
        homebrew.casks = [ "glide-browser" ];
        system.defaults.CustomUserPreferences."app.glide-browser.glide" = extraPolicies;
      };
    };
}
