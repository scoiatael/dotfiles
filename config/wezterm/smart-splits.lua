-- smart_splits_backend_dir is defined by the nix module, pointing at the pinned backend-wezterm source.
package.path = package.path .. ";" .. smart_splits_backend_dir .. "/plugin/?.lua"
local smart_splits = dofile(smart_splits_backend_dir .. "/plugin/init.lua")
smart_splits.apply_to_config(config, {
	direction_keys = { "LeftArrow", "DownArrow", "UpArrow", "RightArrow" },
	modifiers = {
		move = "ALT",
		resize = "CTRL|ALT",
	},
	at_edge = "wrap",
	log_level = "info",
})
