return {
	-- Renders markdown in-buffer (conceals fences/markers, styles headers and code blocks).
	-- Deliberately NOT enabled for regular markdown files: only the read-only PR comment
	-- buffers from util.pr (filetype "pr_comment") get rendered.
	"MeanderingProgrammer/render-markdown.nvim",
	ft = { "pr_comment" },
	dependencies = {
		"nvim-treesitter/nvim-treesitter",
		"nvim-tree/nvim-web-devicons",
	},
	opts = {
		file_types = { "pr_comment" },
	},
}
