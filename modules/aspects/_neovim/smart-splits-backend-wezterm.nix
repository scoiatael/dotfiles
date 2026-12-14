# Holds both halves of the smart-splits v3 WezTerm backend: the nvim plugin
# (lua/) and the WezTerm plugin (plugin/), so both stay on one pinned rev.
{
  vimUtils,
  fetchFromGitHub,
  vimPlugins,
}:
vimUtils.buildVimPlugin {
  pname = "smart-splits-backend-wezterm";
  version = "0-unstable-2026-09-21";
  src = fetchFromGitHub {
    owner = "smart-splits-nvim";
    repo = "backend-wezterm";
    rev = "ae840db696791f638c190c3e0534d2ddfcd5e6a7";
    hash = "sha256-9kDZAoYqQMtSGAE9w70UtkW/DLUmmwVAwCxDxk8om1E=";
  };
  dependencies = [ vimPlugins.smart-splits-nvim ];
}
