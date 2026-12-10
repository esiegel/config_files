-- Define the Redir function in Lua
local function redir(command)
	vim.cmd("redir @*")
	vim.cmd("silent " .. command)
	vim.cmd("redir END")
end

-- Create the :R command that takes arguments and calls the Lua redir function
vim.api.nvim_create_user_command("R", function(opts)
	redir(opts.args)
end, { nargs = "+" })

vim.api.nvim_create_user_command("FormatDisable", function()
	vim.b.disable_autoformat = true
	vim.g.disable_autoformat = true
end, {
	desc = "Disable autoformat-on-save",
})

vim.api.nvim_create_user_command("FormatEnable", function()
	vim.b.disable_autoformat = false
	vim.g.disable_autoformat = false
end, {
	desc = "Enable autoformat-on-save",
})

-- :PRComments [number] [unresolved]
local pr_comment_flags = { "unresolved" }
vim.api.nvim_create_user_command("PRComments", function(opts)
	local args = {}
	for _, word in ipairs(opts.fargs) do
		if tonumber(word) then
			args.number = tonumber(word)
		elseif word == "unresolved" then
			args.unresolved_only = true
		else
			return vim.notify("PRComments: unknown argument '" .. word .. "'", vim.log.levels.ERROR)
		end
	end
	require("util.pr").show(args)
end, {
	nargs = "*",
	complete = function(lead)
		return vim.tbl_filter(function(flag)
			return vim.startswith(flag, lead)
		end, pr_comment_flags)
	end,
	desc = "Show PR comments and threads in Trouble: [number] [unresolved] (defaults to current branch's PR)",
})
