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

-- :PRCommentsClear: remove the in-file comment highlights and the K popup mapping
vim.api.nvim_create_user_command("PRCommentsClear", function()
	require("util.pr").clear_marks()
end, { desc = "Remove PR comment highlights from buffers" })

-- :SyncBuffers
-- Make the buffer list match the output of the `recent_changes` zsh function (files changed on
-- this branch) and the `modified_files` alias (uncommitted and untracked files): delete listed file buffers that aren't in it and add the
-- missing ones. An untouched [No Name] buffer is replaced by the first file. Aborts without changing anything if a buffer that would be deleted has unsaved
-- changes.
vim.api.nvim_create_user_command("SyncBuffers", function()
	local res = vim.system({ "zsh", "-ic", "recent_changes; modified_files" }, { text = true }):wait()
	if res.code ~= 0 then
		return vim.notify("SyncBuffers: `recent_changes`/`modified_files` failed:\n" .. (res.stderr or ""), vim.log.levels.ERROR)
	end

	-- Paths are relative to the cwd; one per line (names may contain spaces)
	local wanted, ordered, missing = {}, {}, {}
	for _, f in ipairs(vim.split(res.stdout or "", "\n", { trimempty = true })) do
		local path = vim.fn.fnamemodify(f, ":p")
		if vim.uv.fs_stat(path) then
			if not wanted[path] then
				wanted[path] = true
				table.insert(ordered, path)
			end
		else
			table.insert(missing, f)
		end
	end

	local to_delete, modified, present = {}, {}, {}
	for _, buf in ipairs(vim.api.nvim_list_bufs()) do
		local name = vim.api.nvim_buf_get_name(buf)
		if vim.bo[buf].buflisted and vim.bo[buf].buftype == "" and name ~= "" then
			present[name] = true
			if not wanted[name] then
				table.insert(to_delete, buf)
				if vim.bo[buf].modified then
					table.insert(modified, vim.fn.fnamemodify(name, ":~:."))
				end
			end
		end
	end

	if #modified > 0 then
		return vim.notify(
			"SyncBuffers aborted, unsaved changes in:\n  " .. table.concat(modified, "\n  "),
			vim.log.levels.ERROR
		)
	end

	for _, buf in ipairs(to_delete) do
		vim.api.nvim_buf_delete(buf, {})
	end

	local added = 0
	for _, path in ipairs(ordered) do
		if not present[path] then
			vim.cmd.badd(vim.fn.fnameescape(path))
			added = added + 1
		end
	end

	-- If we're sitting in an untouched [No Name] buffer, show the first file in it instead
	local cur = vim.api.nvim_get_current_buf()
	if
		#ordered > 0
		and vim.api.nvim_buf_get_name(cur) == ""
		and vim.bo[cur].buftype == ""
		and not vim.bo[cur].modified
	then
		vim.cmd.edit(vim.fn.fnameescape(ordered[1]))
		if vim.api.nvim_buf_is_valid(cur) and cur ~= vim.api.nvim_get_current_buf() then
			vim.api.nvim_buf_delete(cur, {})
		end
	end

	vim.notify(("SyncBuffers: deleted %d, added %d"):format(#to_delete, added))
	if #missing > 0 then
		vim.notify("SyncBuffers: skipped nonexistent paths:\n  " .. table.concat(missing, "\n  "), vim.log.levels.WARN)
	end
end, {
	nargs = 0,
	desc = "Sync buffer list to the files from `recent_changes` and `modified_files`",
})
