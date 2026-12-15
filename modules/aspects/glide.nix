{
  den.aspects.glide = {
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
      # Firefox reads enterprise policies from the app's defaults domain on macOS.
      system.defaults.CustomUserPreferences."app.glide-browser.glide" = {
        EnterprisePoliciesEnabled = true;
        PictureInPicture = {
          Enabled = false;
          Locked = true;
        };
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
    };
  };
}
