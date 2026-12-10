---@diagnostic disable: missing-fields

-- Add any servers here together with their settings
---@type lspconfig.options
local servers = {
	bashls = {},
	clangd = {},
	cssls = {},
	gopls = {
		-- Prevent gopls from attaching to non-file buffers (e.g. fugitive://),
		-- which gopls rejects. Not calling on_dir aborts the client start.
		root_dir = function(bufnr, on_dir)
			local uri = vim.uri_from_bufnr(bufnr)
			if not uri:match("^file://") then
				return
			end
			local root = vim.fs.root(bufnr, { "go.work", "go.mod", ".git" })
			on_dir(root or vim.fn.fnamemodify(vim.api.nvim_buf_get_name(bufnr), ":h"))
		end,
	},
	html = {},
	jsonls = {},
	yamlls = {},

	-- JS/TS
	ts_ls = {
		single_file_support = true,
	},
	eslint = {
		workingDirectory = { mode = "auto" },
	},

	-- prettier = {
	--   workingDirectory = { mode = "auto" },
	-- },

	-- lua
	lua_ls = {
		settings = {
			Lua = {
				diagnostics = {
					globals = { "vim" },
				},
				workspace = {
					checkThirdParty = false,
					library = vim.api.nvim_get_runtime_file("", true),
				},
				completion = {
					callSnippet = "Replace",
				},
				hint = {
					enable = false,
					semicolon = "Disable",
				},
			},
		},
	},

	-- rust
	rust_analyzer = {
		settings = {
			["rust-analyzer"] = {
				inlayHints = {
					typeHints = { enable = false },
					parameterHints = { enable = false },
					chainingHints = { enable = false },
					closingBraceHints = { enable = false },
				},
				cargo = {
					allFeatures = true,
				},
				checkOnSave = true,
				check = { command = "clippy" },
				imports = {
					group = {
						enable = false,
					},
				},
				completion = {
					postfix = {
						enable = false,
					},
				},
			},
		},
	},

	-- python
	pyright = {
		-- Use the project's .venv interpreter when there is one (e.g. created by `uv sync`).
		-- Without a .venv, or in single-file mode with no root_dir, the settings are left
		-- alone so pyright falls back to the python on PATH / the activated venv.
		before_init = function(_, config)
			if not config.root_dir then
				return
			end
			local python = vim.fs.joinpath(config.root_dir, ".venv", "bin", "python")
			if vim.uv.fs_stat(python) then
				config.settings = vim.tbl_deep_extend("force", config.settings or {}, {
					python = { pythonPath = python },
				})
			end
		end,
	},
	ruff = {},

	-- R lang
	r_language_server = {
		settings = {
			r = {
				lsp = { diagnostics = true },
			},
		},
	},

	-- terraform infranstructure lang
	terraformls = {},
}

return servers
