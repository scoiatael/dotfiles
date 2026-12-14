local smart_splits = require("smart-splits")

smart_splits.setup({
	mux = {
		backend = "smart-splits-backend-wezterm",
		-- nvim also runs outside WezTerm (ssh, other terminals); :checkhealth smart-splits still reports it
		warn_if_unusable = false,
	},
})

-- WezTerm forwards these chords into nvim when it is the active pane; see config/wezterm/smart-splits.lua
vim.keymap.set("n", "<A-Left>", smart_splits.move_cursor_left)
vim.keymap.set("n", "<A-Down>", smart_splits.move_cursor_down)
vim.keymap.set("n", "<A-Up>", smart_splits.move_cursor_up)
vim.keymap.set("n", "<A-Right>", smart_splits.move_cursor_right)
vim.keymap.set("n", "<C-A-Left>", smart_splits.resize_left)
vim.keymap.set("n", "<C-A-Down>", smart_splits.resize_down)
vim.keymap.set("n", "<C-A-Up>", smart_splits.resize_up)
vim.keymap.set("n", "<C-A-Right>", smart_splits.resize_right)

vim.keymap.set("n", "<leader><leader>h", smart_splits.swap_buf_left)
vim.keymap.set("n", "<leader><leader>j", smart_splits.swap_buf_down)
vim.keymap.set("n", "<leader><leader>k", smart_splits.swap_buf_up)
vim.keymap.set("n", "<leader><leader>l", smart_splits.swap_buf_right)
