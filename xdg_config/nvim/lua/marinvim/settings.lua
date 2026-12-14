-- Netrw
vim.g.netrw_browse_split = 0
vim.g.netrw_banner = 0
vim.g.netrw_winsize = 25
vim.g.netrw_altv = 1
vim.g.netrw_liststyle = 3 -- Tree style view
-- Disable Netrw
vim.g.loaded_netrw = 1
vim.g.loaded_netrwPlugin = 1

-- Line Numbers
vim.o.nu = true
vim.o.relativenumber = true

vim.o.mouse = 'a' -- enable the mouse in all modes
vim.o.updatetime = 100
vim.o.tabstop = 2
vim.o.softtabstop = 2
vim.o.shiftwidth = 2
vim.o.expandtab = true
vim.o.signcolumn = 'yes'
vim.o.laststatus = 3 -- global status
vim.o.smartindent = true
vim.o.wrap = false

vim.o.ignorecase = true
vim.o.smartcase = true

vim.o.swapfile = false
vim.o.backup = false
vim.o.undofile = false

vim.o.hlsearch = false
vim.o.incsearch = true

vim.o.pumheight = 10 -- how many candidates to show on a popup
vim.o.completeopt = "menu,menuone,noselect"

vim.o.termguicolors = true
vim.o.splitbelow = true -- split go below
vim.o.splitright = true -- vertical split to the right

-- clipboard, cursors
vim.o.cursorline = true
vim.o.clipboard = "unnamedplus" -- use system clipboard
vim.o.errorbells = false        -- no sounds on error

-- OSC 52
local osc52_on = vim.env.NVIM_OSC52 == '1' or (vim.env.NVIM_OSC52 ~= '0' and vim.env.SSH_CONNECTION ~= nil)

if osc52_on then
  local osc52 = require('vim.ui.clipboard.osc52')
  vim.g.clipboard = {
    name = 'OSC 52',
    copy = { ['+'] = osc52.copy('+'), ['*'] = osc52.copy("*") },
    paste = { ['+'] = osc52.paste('+'), ['*'] = osc52.paste("*") },
  }
end
