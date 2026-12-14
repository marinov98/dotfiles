local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
if not vim.loop.fs_stat(lazypath) then
  vim.fn.system({
    "git",
    "clone",
    "--filter=blob:none",
    "https://github.com/folke/lazy.nvim.git",
    "--branch=stable", -- latest stable release
    lazypath,
  })
end

vim.o.rtp = lazypath .. "," .. vim.o.rtp

require("lazy").setup({
  spec = {
    { import = "marinvim.plugins" },
  },
  change_detection = { notify = false }
})
