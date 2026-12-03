{
  den.aspects.glide = {
    homeManager = {
      xdg.configFile."glide/glide.ts".source = ./_glide/glide.ts;
    };
    darwin = {
      homebrew.casks = [ "glide-browser" ];
      # Firefox reads enterprise policies from the app's defaults domain on macOS.
      system.defaults.CustomUserPreferences."app.glide-browser.glide" = {
        EnterprisePoliciesEnabled = true;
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
