return {
  {
    "nvim-lua/plenary.nvim",
    optional = true,
    init = function()
      require("zotero").setup({
        translator = "Better BibTeX",
      })
    end,
  },
}
