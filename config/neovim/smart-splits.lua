local smart_splits = require("smart-splits")

smart_splits.setup({
	mux = {
		backend = "smart-splits-backend-wezterm",
		-- nvim also runs outside WezTerm (ssh, other terminals); :checkhealth smart-splits still reports it
		warn_if_unusable = false,
	},
})

-- WezTerm forwards these chords into nvim when it is the active pane; see config/wezterm/smart-splits.lua
vim.keymap.set("n", "<A-Left>", smart_splits.move_cursor_left, { desc = "Move to split left" })
vim.keymap.set("n", "<A-Down>", smart_splits.move_cursor_down, { desc = "Move to split below" })
vim.keymap.set("n", "<A-Up>", smart_splits.move_cursor_up, { desc = "Move to split above" })
vim.keymap.set("n", "<A-Right>", smart_splits.move_cursor_right, { desc = "Move to split right" })
vim.keymap.set("n", "<C-A-Left>", smart_splits.resize_left, { desc = "Resize split left" })
vim.keymap.set("n", "<C-A-Down>", smart_splits.resize_down, { desc = "Resize split down" })
vim.keymap.set("n", "<C-A-Up>", smart_splits.resize_up, { desc = "Resize split up" })
vim.keymap.set("n", "<C-A-Right>", smart_splits.resize_right, { desc = "Resize split right" })

vim.keymap.set("n", "<leader><leader>h", smart_splits.swap_buf_left, { desc = "Swap buffer left" })
vim.keymap.set("n", "<leader><leader>j", smart_splits.swap_buf_down, { desc = "Swap buffer down" })
vim.keymap.set("n", "<leader><leader>k", smart_splits.swap_buf_up, { desc = "Swap buffer up" })
vim.keymap.set("n", "<leader><leader>l", smart_splits.swap_buf_right, { desc = "Swap buffer right" })
