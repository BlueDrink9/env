-- Neovim-exclusive configuration extracted from vimrc

-- Enable experimental Lua module loader (speeds up startup)
if vim.fn.has("nvim-0.9") == 1 then
	vim.loader.enable()
end

-- UI and Display Options
vim.opt.inccommand = "split"
vim.opt.signcolumn = "auto:4"
vim.opt.foldcolumn = "auto"

local mod, key
if vim.fn.has("nvim-0.13") == 1 then
	mod = vim.hl
	key = "hl_op"
elseif vim.fn.has("nvim-0.11") == 1 then
	mod = vim.hl
	key = "on_yank"
else
	mod = vim.highlight
	key = "on_yank"
end
local visual_key = vim.fn.has("nvim-0.11") == 1 and "visual" or "on_visual"
local yank_group = vim.api.nvim_create_augroup("HighlightYank", { clear = true })
vim.api.nvim_create_autocmd("TextYankPost", {
	group = yank_group,
	callback = function()
		mod[key]({ higroup = "IncSearch", timeout = 3000, [visual_key] = true })
	end,
})
