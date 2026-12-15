-- GitHub PR helpers.
--
-- Two independent halves:
--   1. Fetching: M.fetch / M.parse pull and normalize PR comments + threads (no UI).
--   2. UI:       M.build_items / M.show render them in a Trouble window.
--
-- Fetching shells out to `gh` (the same CLI octo.nvim depends on and
-- authenticates through) rather than octo's internals, which are not a stable API.

local M = {}

-- ---------------------------------------------------------------------------
-- Fetching
-- ---------------------------------------------------------------------------

---@class PRComment
---@field id string
---@field author string
---@field body string
---@field created_at string
---@field url string
---@field kind "issue"|"review"|"thread"  where the comment lives
---@field state? string                   review state (APPROVED, ...) for kind="review"
---@field diff_hunk? string               diff context, for kind="thread"
---@field can_update boolean             the viewer may edit it
---@field can_delete boolean             the viewer may delete it

---@class PRThread
---@field id string
---@field path string
---@field line? integer
---@field start_line? integer  first line of a multi-line comment
---@field resolved boolean
---@field outdated boolean
---@field comments PRComment[]  root comment first, then replies in order

---@class PRRange
---@field first integer  1-indexed first row of the comment in the rendered buffer
---@field comment PRComment
---@field thread? PRThread  nil for PR-level comments

---@class PRData
---@field id? string  GraphQL node id of the PR (needed to add conversation comments)
---@field number integer
---@field title string
---@field url string
---@field comments PRComment[]  top-level PR conversation comments + review summaries (flat)
---@field threads PRThread[]    inline review threads
---@field truncated boolean     true if any list had more than MAX_PAGES pages and was cut off

local PAGE_SIZE = 100
local MAX_PAGES = 10 -- per list; PAGE_SIZE * MAX_PAGES items at most

local PAGE_INFO = "pageInfo { hasNextPage endCursor }"
local COMMENT_NODES = "nodes { id author { login } body createdAt url viewerCanUpdate viewerCanDelete }"
-- Review-thread comments also carry the diff they were left on (IssueComment has no such field)
local THREAD_COMMENT_NODES = "nodes { id author { login } body createdAt url diffHunk viewerCanUpdate viewerCanDelete }"

-- The three PR-level lists, each paginated independently. `%s` in PR_QUERY is
-- replaced with one of these.
local CONNECTIONS = {
	comments = string.format("comments(first: %d, after: $cursor) { %s %s }", PAGE_SIZE, PAGE_INFO, COMMENT_NODES),
	reviews = string.format(
		"reviews(first: %d, after: $cursor) { %s nodes { id author { login } body state createdAt url } }",
		PAGE_SIZE,
		PAGE_INFO
	),
	reviewThreads = string.format(
		[[reviewThreads(first: %d, after: $cursor) {
        %s
        nodes {
          id isResolved isOutdated path line originalLine startLine originalStartLine
          comments(first: %d) { %s %s }
        }
      }]],
		PAGE_SIZE,
		PAGE_INFO,
		PAGE_SIZE,
		PAGE_INFO,
		THREAD_COMMENT_NODES
	),
}

local PR_QUERY = [[
query($owner: String!, $name: String!, $number: Int!, $cursor: String) {
  repository(owner: $owner, name: $name) {
    pullRequest(number: $number) {
      id
      number
      title
      url
      %s
    }
  }
}
]]

-- Further pages of the comments inside one (very long) review thread
local THREAD_COMMENTS_QUERY = string.format(
	[[
query($id: ID!, $cursor: String) {
  node(id: $id) {
    ... on PullRequestReviewThread {
      comments(first: %d, after: $cursor) { %s %s }
    }
  }
}
]],
	PAGE_SIZE,
	PAGE_INFO,
	THREAD_COMMENT_NODES
)

---Run a command asynchronously and hand back parsed stdout.
---@param cmd string[]
---@param cb fun(out?: string, err?: string)
local function run(cmd, cb)
	local ok, err = pcall(vim.system, cmd, { text = true }, function(res)
		vim.schedule(function()
			if res.code ~= 0 then
				cb(nil, vim.trim(res.stderr ~= "" and res.stderr or res.stdout))
			else
				cb(res.stdout)
			end
		end)
	end)
	if not ok then
		cb(nil, tostring(err))
	end
end

local function author(node)
	return node.author and node.author.login or "ghost"
end

---@return PRComment
local function to_comment(node, kind)
	return {
		id = node.id,
		author = author(node),
		body = node.body or "",
		created_at = node.createdAt,
		url = node.url,
		kind = kind,
		state = node.state,
		diff_hunk = node.diffHunk,
		can_update = node.viewerCanUpdate == true,
		can_delete = node.viewerCanDelete == true,
	}
end

---Normalize raw GraphQL nodes into PRData.
---@param raw {id?: string, number: integer, title: string, url: string, comments: table[], reviews: table[], threads: table[], truncated?: boolean}
---  threads[i].comments is a plain array of comment nodes
---@return PRData
function M.parse(raw)
	local comments = {}
	for _, n in ipairs(raw.comments) do
		table.insert(comments, to_comment(n, "issue"))
	end
	for _, n in ipairs(raw.reviews) do
		-- Reviews with no body are just containers for inline comments (shown as threads)
		if n.body and n.body ~= "" then
			table.insert(comments, to_comment(n, "review"))
		end
	end
	table.sort(comments, function(a, b)
		return a.created_at < b.created_at
	end)

	local threads = {}
	for _, t in ipairs(raw.threads) do
		local thread_comments = {}
		for _, n in ipairs(t.comments) do
			table.insert(thread_comments, to_comment(n, "thread"))
		end
		if #thread_comments > 0 then
			table.insert(threads, {
				id = t.id,
				path = t.path,
				-- `line` is nil for outdated threads; fall back to where it was originally
				line = t.line or t.originalLine,
				start_line = t.startLine or t.originalStartLine,
				resolved = t.isResolved,
				outdated = t.isOutdated,
				comments = thread_comments,
			})
		end
	end

	return {
		id = raw.id,
		number = raw.number,
		title = raw.title,
		url = raw.url,
		comments = comments,
		threads = threads,
		truncated = raw.truncated or false,
	}
end

---Run a GraphQL query via gh. Numbers are sent typed (-F); strings as-is (-f)
---so that e.g. a repo named "123" is not coerced to an int.
---@param query string
---@param vars table<string, string|number>
---@param cb fun(data?: table, err?: string)
local function gql(query, vars, cb)
	local cmd = { "gh", "api", "graphql", "-f", "query=" .. query }
	for k, v in pairs(vars) do
		vim.list_extend(cmd, { type(v) == "number" and "-F" or "-f", k .. "=" .. v })
	end
	run(cmd, function(out, err)
		if not out then
			return cb(nil, err)
		end
		local ok, decoded = pcall(vim.json.decode, out, { luanil = { object = true, array = true } })
		if not ok or type(decoded) ~= "table" or not decoded.data then
			return cb(nil, "Unexpected response from GitHub")
		end
		cb(decoded.data)
	end)
end

---Follow a connection's cursor, collecting nodes, for at most MAX_PAGES pages.
---`vars.cursor` may be preset to resume part-way through a connection.
---@param query string
---@param vars table
---@param get_conn fun(data: table): table?  extracts the connection from the response
---@param cb fun(nodes?: table[], err?: string, capped?: boolean)  capped = more pages existed
local function paginate(query, vars, get_conn, cb)
	local nodes, page = {}, 0
	local function step()
		gql(query, vars, function(data, err)
			if not data then
				return cb(nil, err)
			end
			local conn = get_conn(data)
			if not conn then
				return cb(nil, "Could not read results from GitHub response")
			end
			vim.list_extend(nodes, conn.nodes)
			page = page + 1
			if not conn.pageInfo.hasNextPage then
				return cb(nodes, nil, false)
			end
			if page >= MAX_PAGES then
				return cb(nodes, nil, true)
			end
			vars.cursor = conn.pageInfo.endCursor
			step()
		end)
	end
	step()
end

---Fetch the rest of any thread whose first page of comments was full.
---@param threads table[]  raw thread nodes, each with comments = {pageInfo, nodes}
---@param cb fun(threads?: table[], err?: string, capped?: boolean)
local function complete_threads(threads, cb)
	local capped = false
	local function step(i)
		local t = threads[i]
		if not t then
			return cb(threads, nil, capped)
		end
		local first = t.comments
		t.comments = first.nodes -- flatten to a plain array for parse()
		if not first.pageInfo.hasNextPage then
			return step(i + 1)
		end
		paginate(THREAD_COMMENTS_QUERY, { id = t.id, cursor = first.pageInfo.endCursor }, function(data)
			return data.node and data.node.comments
		end, function(more, err, more_capped)
			if not more then
				return cb(nil, err)
			end
			vim.list_extend(t.comments, more)
			capped = capped or more_capped
			step(i + 1)
		end)
	end
	step(1)
end

---Fetch every page (up to MAX_PAGES each) of a PR's comments, reviews and threads.
local function fetch_pr(owner, name, number, cb)
	local base = { owner = owner, name = name, number = number }
	local raw = { truncated = false }

	local function list(field, next_step)
		paginate(PR_QUERY:format(CONNECTIONS[field]), vim.deepcopy(base), function(data)
			local pr = data.repository and data.repository.pullRequest
			if pr then
				raw.id, raw.number, raw.title, raw.url = pr.id, pr.number, pr.title, pr.url
			end
			return pr and pr[field]
		end, function(nodes, err, capped)
			if not nodes then
				return cb(nil, err)
			end
			raw.truncated = raw.truncated or capped
			next_step(nodes)
		end)
	end

	list("comments", function(comments)
		raw.comments = comments
		list("reviews", function(reviews)
			raw.reviews = reviews
			list("reviewThreads", function(threads)
				complete_threads(threads, function(done, err, capped)
					if not done then
						return cb(nil, err)
					end
					raw.threads = done
					raw.truncated = raw.truncated or capped
					cb(M.parse(raw))
				end)
			end)
		end)
	end)
end

---Fetch all comments and threads of a PR (up to MAX_PAGES pages per list).
---@param opts? {number?: integer}  PR number; defaults to the PR of the current branch
---@param cb fun(data?: PRData, err?: string)
function M.fetch(opts, cb)
	opts = opts or {}

	run({ "gh", "repo", "view", "--json", "owner,name" }, function(out, err)
		if not out then
			return cb(nil, err)
		end
		local repo = vim.json.decode(out)
		if opts.number then
			return fetch_pr(repo.owner.login, repo.name, opts.number, cb)
		end
		run({ "gh", "pr", "view", "--json", "number" }, function(pr_out, pr_err)
			if not pr_out then
				return cb(nil, pr_err)
			end
			fetch_pr(repo.owner.login, repo.name, vim.json.decode(pr_out).number, cb)
		end)
	end)
end

-- ---------------------------------------------------------------------------
-- Trouble UI
--
-- Layout:
--   * PR conversation comments / review summaries: flat, top-level items
--   * Inline review threads: a file node per path, with each thread's root
--     comment beneath it and the replies nested under that (Trouble builds the
--     tree from `item.parent`)
-- ---------------------------------------------------------------------------

local SOURCE = "pr_comments"

-- Items for the source to hand to Trouble; replaced on every :PRComments
local current = {} ---@type trouble.Item[]

---First line of a body, trimmed, for the one-line tree view
local function summarize(body)
	local line = vim.split(body, "\n", { plain = true, trimempty = true })[1] or ""
	return vim.trim(line)
end

local function git_root()
	local out = vim.fn.systemlist({ "git", "rev-parse", "--show-toplevel" })
	return vim.v.shell_error == 0 and out[1] or vim.fn.getcwd()
end

---Convert fetched PR data into Trouble items.
---@param pr PRData
---@return trouble.Item[]
function M.build_items(pr)
	local Item = require("trouble.item")
	local root = git_root()
	local items = {}
	local order = 0

	local function add(comment, extra, parent)
		order = order + 1
		extra.comment = comment
		local file = extra.path and (root .. "/" .. extra.path) or ("PR #" .. pr.number)
		local item = Item.new({
			id = SOURCE .. ":" .. order, -- Trouble keys fold state on node ids
			source = SOURCE,
			filename = file,
			pos = { extra.line or 1, 0 },
			parent = parent,
			item = vim.tbl_extend("force", {
				author = comment.author,
				text = summarize(comment.body),
				body = comment.body,
				url = comment.url,
				kind = comment.kind,
				order = order,
				-- Trouble resolves {fields} against item.item
				tag = extra.tag or "",
				location = extra.path and (extra.path .. ":" .. (extra.line or "?")) or "",
			}, extra),
		})
		table.insert(items, item)
		return item
	end

	for _, c in ipairs(pr.comments) do
		add(c, { tag = c.state and ("[" .. c.state .. "]") or "" })
	end

	-- Group threads by file (files in order of first appearance, threads by line)
	local files, by_path = {}, {}
	for _, t in ipairs(pr.threads) do
		local group = by_path[t.path]
		if not group then
			group = { path = t.path, threads = {} }
			by_path[t.path] = group
			table.insert(files, group)
		end
		table.insert(group.threads, t)
	end

	for _, group in ipairs(files) do
		table.sort(group.threads, function(a, b)
			return (a.line or 0) < (b.line or 0)
		end)
		order = order + 1
		local all_resolved = vim.iter(group.threads):all(function(t)
			return t.resolved
		end)
		local file_item = Item.new({
			id = SOURCE .. ":" .. order,
			source = SOURCE,
			filename = root .. "/" .. group.path,
			pos = { 1, 0 },
			item = {
				author = "",
				text = group.path,
				kind = "file",
				resolved = all_resolved,
				is_root = true,
				order = order,
				tag = "(" .. #group.threads .. ")",
				location = "",
			},
		})
		table.insert(items, file_item)

		for _, t in ipairs(group.threads) do
			local tags = {}
			if t.outdated then
				table.insert(tags, "outdated")
			end
			local tag = #tags > 0 and ("[" .. table.concat(tags, ", ") .. "]") or ""

			local root_item
			for i, c in ipairs(t.comments) do
				if i == 1 then
					root_item = add(c, {
						path = t.path,
						line = t.line,
						tag = tag,
						thread = t,
						resolved = t.resolved,
						is_root = true,
					}, file_item)
				else
					add(c, { path = t.path, line = t.line, thread = t, resolved = t.resolved }, root_item)
				end
			end
		end
	end

	return items
end

---Trouble source definition (registered lazily, see ensure_source)
local source = {
	config = {
		modes = {
			[SOURCE] = {
				desc = "PR comments",
				source = SOURCE,
				title = "{hl:Title}PR Comments{hl} {count}",
				groups = {}, -- no grouping: top-level comments stay flat
				flatten = false, -- nest replies under their thread root
				sort = { "order" },
				format = "{status}{author:Identifier} {text} {tag:Comment} {location:Comment}",
				formatters = {
					-- ✓ on resolved threads (and files whose threads are all resolved), ○ on open ones
					status = function(ctx)
						local it = ctx.item.item
						if not it.is_root then
							return ""
						end
						if it.resolved then
							return { text = "✓ ", hl = "DiagnosticOk" }
						end
						return { text = "○ ", hl = "DiagnosticWarn" }
					end,
					-- dim everything in a resolved thread
					text = function(ctx)
						if ctx.item.item.resolved then
							return { text = ctx.item.text, hl = "Comment" }
						end
						return ctx.item.text
					end,
				},
				focus = true,
				win = { position = "bottom", size = 15 },
				keys = {
					["<tab>"] = { action = "fold_toggle", desc = "Toggle fold" },
					["<cr>"] = {
						action = function(view, ctx)
							if ctx.item and ctx.item.kind == "file" and ctx.node then
								return view:fold(ctx.node, { action = "toggle" })
							end
							M.open_item(ctx.item)
						end,
						desc = "Toggle file fold / jump to comment (or open in browser)",
					},
					o = {
						action = function(_, ctx)
							if ctx.item and ctx.item.url then
								vim.ui.open(ctx.item.url)
							end
						end,
						desc = "Open comment in browser",
					},
					K = {
						action = function(_, ctx)
							M.open_detail(ctx.item)
						end,
						desc = "Show full thread (markdown)",
					},
					R = {
						action = function(_, ctx)
							if ctx.item and ctx.item.thread then
								M.toggle_resolved(ctx.item.thread)
							end
						end,
						desc = "Toggle thread resolved",
					},
					r = {
						action = function(_, ctx)
							if ctx.item and ctx.item.comment then
								M.reply(ctx.item.thread, ctx.item.comment)
							end
						end,
						desc = "Reply to thread / comment on PR",
					},
				},
			},
		},
	},
	get = function(cb)
		cb(current)
	end,
}

local function ensure_source()
	local sources = require("trouble.sources")
	if not sources.sources[SOURCE] then
		sources.register(SOURCE, source)
	end
end

---A normal (file) window to jump into, so we never land in Trouble or the detail buffer.
local function find_edit_win()
	for _, win in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
		local cfg = vim.api.nvim_win_get_config(win)
		if cfg.relative == "" and vim.bo[vim.api.nvim_win_get_buf(win)].buftype == "" then
			return win
		end
	end
end

---Jump to the file/line for inline comments, else open the comment in a browser.
---@param item trouble.Item
function M.open_item(item)
	if not item then
		return
	end
	if item.kind == "thread" and vim.uv.fs_stat(item.filename) then
		local win = find_edit_win()
		if win then
			vim.api.nvim_set_current_win(win)
		end
		vim.cmd.edit(vim.fn.fnameescape(item.filename))
		vim.api.nvim_win_set_cursor(0, { math.max(item.pos[1], 1), 0 })
		vim.cmd("normal! zz")
		return
	end
	if item.url then
		vim.ui.open(item.url)
	end
end

-- ---------------------------------------------------------------------------
-- Markdown rendering (pure: no buffers/windows, so it can be tested headless)
-- ---------------------------------------------------------------------------

---"2026-01-03T14:02:11Z" -> "2026-01-03 14:02 UTC"
local function fmt_time(iso)
	local date, time = (iso or ""):match("^(%d+-%d+-%d+)T(%d+:%d+)")
	return date and (date .. " " .. time .. " UTC") or (iso or "")
end

local function body_lines(body)
	return vim.split((body or ""):gsub("\r", ""), "\n", { plain = true })
end

---@param c PRComment
---@param reply? boolean  prefix with a reply arrow
---@param diff_lang? string  fence language for GitHub suggestions (nil = plain fence)
---@return string[]
function M.render_comment_lines(c, reply, diff_lang)
	local head = string.format("%s**%s** · %s", reply and "↳ " or "", c.author, fmt_time(c.created_at))
	if c.state then
		head = head .. "  `" .. c.state .. "`"
	end
	local lines = { head, "" }
	local in_suggestion = false
	for _, l in ipairs(body_lines(c.body)) do
		if not in_suggestion and l:match("^%s*```+%s*suggestion") then
			-- show GitHub suggestions as an added-lines diff
			in_suggestion = true
			table.insert(lines, "```" .. (diff_lang or ""))
		elseif in_suggestion and l:match("^%s*```+%s*$") then
			in_suggestion = false
			table.insert(lines, "```")
		else
			table.insert(lines, in_suggestion and ("+" .. l) or l)
		end
	end
	return lines
end

---Render an inline review thread: location, diff context, then root + replies.
---@param t PRThread
---@param opts? {hunk?: boolean, diff_lang?: string}  hunk=false omits the diff context (default true).
---  diff_lang is the fence language for suggestions; leave nil in treesitter-markdown buffers (see below)
---@return string[] lines
---@return {row: integer, count: integer, path: string}? hunk  0-indexed first row and line count of the hunk body
---@return PRRange[] ranges  where each comment starts, for mapping a cursor row to a comment
function M.render_thread_lines(t, opts)
	opts = opts or {}
	local head = string.format("# %s:%s", t.path, t.line or "?")
	if t.resolved then
		head = head .. "  `resolved`"
	end
	if t.outdated then
		head = head .. "  `outdated`"
	end
	local lines = { head, "" }

	local hunk = t.comments[1] and t.comments[1].diff_hunk
	local hunk_pos
	if opts.hunk ~= false and hunk and hunk ~= "" then
		-- Plain fence on purpose: a `diff` fence makes treesitter-markdown inject the diff parser, and if its
		-- highlights query is out of sync with the parser the resulting error disables treesitter
		-- highlighting in every buffer. highlight_hunk colors these rows itself.
		vim.list_extend(lines, { "````" })
		local hunk_lines = body_lines(hunk)
		hunk_pos = { row = #lines, count = #hunk_lines, path = t.path }
		vim.list_extend(lines, hunk_lines)
		vim.list_extend(lines, { "````", "" })
	end

	local ranges = {}
	for i, c in ipairs(t.comments) do
		if i > 1 then
			vim.list_extend(lines, { "", "---", "" })
		end
		table.insert(ranges, { first = #lines + 1, comment = c, thread = t })
		vim.list_extend(lines, M.render_comment_lines(c, i > 1, opts.diff_lang))
	end
	return lines, hunk_pos, ranges
end

---Render a top-level (PR conversation / review) comment.
---@param c PRComment
---@return string[]
---@return PRRange[]
function M.render_top_level_lines(c)
	local lines = { c.kind == "review" and "# Review" or "# PR conversation", "" }
	local ranges = { { first = #lines + 1, comment = c } }
	vim.list_extend(lines, M.render_comment_lines(c))
	return lines, ranges
end

-- ---------------------------------------------------------------------------
-- Diff hunk syntax highlighting
-- ---------------------------------------------------------------------------

local hunk_ns = vim.api.nvim_create_namespace("pr_diff_hunk")

---Highlight a rendered diff hunk with the syntax of the file it came from, layered
---over diff-style line backgrounds. The hunk's +/-/space prefix is stripped before
---parsing, and highlights are shifted one column to compensate. Silently does
---nothing for a file type with no treesitter parser.
---@param buf integer
---@param hunk {row: integer, count: integer, path: string}
function M.highlight_hunk(buf, hunk)
	vim.api.nvim_buf_clear_namespace(buf, hunk_ns, 0, -1)
	local lines = vim.api.nvim_buf_get_lines(buf, hunk.row, hunk.row + hunk.count, false)

	-- line backgrounds + prefix colors, like the diff view on GitHub
	local code = {}
	for i, line in ipairs(lines) do
		local row = hunk.row + i - 1
		local prefix = line:sub(1, 1)
		local group = ({ ["+"] = "DiffAdd", ["-"] = "DiffDelete", ["@"] = "DiffChange" })[prefix]
		if group then
			vim.api.nvim_buf_set_extmark(buf, hunk_ns, row, 0, { line_hl_group = group, priority = 90 })
		end
		-- keep rows aligned with the buffer; "@@" headers and "\ No newline" markers are not code
		code[i] = (prefix == "@" or prefix == "\\") and "" or line:sub(2)
	end

	local ft = vim.filetype.match({ filename = hunk.path })
	local lang = ft and vim.treesitter.language.get_lang(ft)
	if not lang or not pcall(vim.treesitter.language.add, lang) then
		return
	end
	local text = table.concat(code, "\n")
	local ok, parser = pcall(vim.treesitter.get_string_parser, text, lang)
	-- query.get throws if the parser and its queries are out of sync; fall back to backgrounds only
	local q_ok, query = pcall(vim.treesitter.query.get, lang, "highlights")
	if not ok or not q_ok or not query then
		return
	end
	local trees = parser:parse()
	if not trees or not trees[1] then
		return
	end

	for id, node in query:iter_captures(trees[1]:root(), text) do
		local name = query.captures[id]
		if name ~= "spell" and name ~= "nospell" then
			local sr, sc, er, ec = node:range()
			-- +1 column for the diff prefix character
			pcall(vim.api.nvim_buf_set_extmark, buf, hunk_ns, hunk.row + sr, sc + 1, {
				end_row = hunk.row + er,
				end_col = ec + 1,
				hl_group = "@" .. name .. "." .. lang,
				priority = 120,
			})
		end
	end
end

-- ---------------------------------------------------------------------------
-- Reply / edit / delete
-- ---------------------------------------------------------------------------

-- Set by M.show so a change can refetch the same PR
local state = {} ---@type {number?: integer, pr_id?: string, unresolved_only?: boolean}

local MUTATIONS = {
	reply_thread = [[mutation($id: ID!, $body: String!) {
  addPullRequestReviewThreadReply(input: {pullRequestReviewThreadId: $id, body: $body}) { comment { id } }
}]],
	reply_issue = [[mutation($id: ID!, $body: String!) {
  addComment(input: {subjectId: $id, body: $body}) { commentEdge { node { id } } }
}]],
	edit_thread = [[mutation($id: ID!, $body: String!) {
  updatePullRequestReviewComment(input: {pullRequestReviewCommentId: $id, body: $body}) { pullRequestReviewComment { id } }
}]],
	edit_issue = [[mutation($id: ID!, $body: String!) {
  updateIssueComment(input: {id: $id, body: $body}) { issueComment { id } }
}]],
	delete_thread = [[mutation($id: ID!) {
  deletePullRequestReviewComment(input: {id: $id}) { clientMutationId }
}]],
	resolve = [[mutation($id: ID!) {
  resolveReviewThread(input: {threadId: $id}) { thread { id } }
}]],
	unresolve = [[mutation($id: ID!) {
  unresolveReviewThread(input: {threadId: $id}) { thread { id } }
}]],
	delete_issue = [[mutation($id: ID!) {
  deleteIssueComment(input: {id: $id}) { clientMutationId }
}]],
}

---Refetch the PR we're showing, rebuild the Trouble list and in-file marks, then hand the fresh data on.
---@param cb? fun(pr: PRData)
function M.refresh(cb)
	if not state.number then
		return
	end
	M.fetch({ number = state.number }, function(pr, err)
		if not pr then
			return vim.notify("PRComments: refresh failed: " .. (err or "unknown error"), vim.log.levels.ERROR)
		end
		state.pr_id = pr.id
		if state.unresolved_only then
			pr = M.only_unresolved(pr)
		end
		current = M.build_items(pr)
		M.set_marks(pr)
		pcall(function()
			require("trouble").refresh({ mode = SOURCE })
		end)
		if cb then
			cb(pr)
		end
	end)
end

---Run a mutation, then refresh. `finish(ok)` lets a compose buffer know whether to close.
local function mutate(name, vars, msg, reopen, finish)
	gql(MUTATIONS[name], vars, function(data, err)
		if not data then
			vim.notify("PRComments: " .. (err or "request failed"), vim.log.levels.ERROR)
			return finish and finish(false)
		end
		vim.notify("PRComments: " .. msg)
		if finish then
			finish(true)
		end
		M.refresh(reopen)
	end)
end

local compose_count = 0

---Open a scratch markdown buffer to write in. :w or <C-s> submits, q cancels.
---@param opts {title: string, body?: string, on_submit: fun(body: string, finish: fun(ok: boolean))}
local function compose(opts)
	local from_win = vim.api.nvim_get_current_win()
	compose_count = compose_count + 1
	vim.cmd("belowright 10new")
	local win = vim.api.nvim_get_current_win()
	local buf = vim.api.nvim_get_current_buf()
	vim.bo[buf].buftype = "acwrite"
	vim.bo[buf].bufhidden = "wipe"
	vim.bo[buf].swapfile = false
	vim.bo[buf].filetype = "markdown"
	vim.api.nvim_buf_set_name(buf, ("pr-comment://%d"):format(compose_count))
	if opts.body and opts.body ~= "" then
		vim.api.nvim_buf_set_lines(buf, 0, -1, false, body_lines(opts.body))
	end
	vim.bo[buf].modified = false
	vim.wo[win].winbar = opts.title:gsub("%%", "%%%%") .. "   <C-s> submit · q cancel"
	vim.wo[win].wrap = true
	vim.wo[win].linebreak = true

	local function close()
		vim.cmd("stopinsert") -- submitted from insert mode with <C-s>: don't carry it into the next window
		if vim.api.nvim_win_is_valid(win) then
			vim.api.nvim_win_close(win, true)
		end
		if vim.api.nvim_win_is_valid(from_win) then
			vim.api.nvim_set_current_win(from_win)
		end
	end
	local submitting = false
	vim.api.nvim_create_autocmd("BufWriteCmd", {
		buffer = buf,
		callback = function()
			local text = vim.trim(table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n"))
			if text == "" then
				return vim.notify("PRComments: comment is empty", vim.log.levels.WARN)
			end
			if submitting then
				return
			end
			submitting = true
			opts.on_submit(text, function(ok)
				submitting = false
				if ok then
					vim.bo[buf].modified = false
					close()
				end
			end)
		end,
	})
	local function map(modes, lhs, fn, desc)
		vim.keymap.set(modes, lhs, fn, { buffer = buf, nowait = true, desc = desc })
	end
	map({ "n", "i" }, "<C-s>", "<cmd>write<cr>", "Submit")
	map("n", "q", function()
		if vim.bo[buf].modified and vim.fn.confirm("Discard this comment?", "&Discard\n&Keep editing", 2) ~= 1 then
			return
		end
		vim.bo[buf].modified = false
		close()
	end, "Cancel")
	vim.cmd("startinsert")
end

---Reply to a thread, or add a PR conversation comment when `thread` is nil.
---@param thread? PRThread
---@param comment PRComment
---@param reopen? fun(pr: PRData)
function M.reply(thread, comment, reopen)
	if not thread and comment.kind ~= "issue" then
		return vim.notify("PRComments: can't reply to a review summary here", vim.log.levels.WARN)
	end
	compose({
		title = thread and ("Reply to " .. comment.author) or "Comment on PR",
		on_submit = function(body, finish)
			if thread then
				mutate("reply_thread", { id = thread.id, body = body }, "reply posted", reopen, finish)
			elseif state.pr_id then
				mutate("reply_issue", { id = state.pr_id, body = body }, "comment posted", reopen, finish)
			else
				vim.notify("PRComments: PR id unknown, run :PRComments again", vim.log.levels.ERROR)
				finish(false)
			end
		end,
	})
end

---@param comment PRComment
---@param reopen? fun(pr: PRData)
function M.edit(comment, reopen)
	if comment.kind == "review" or not comment.can_update then
		return vim.notify("PRComments: you can't edit this comment", vim.log.levels.WARN)
	end
	local kind = comment.kind == "thread" and "edit_thread" or "edit_issue"
	compose({
		title = "Edit comment",
		body = comment.body,
		on_submit = function(body, finish)
			mutate(kind, { id = comment.id, body = body }, "comment updated", reopen, finish)
		end,
	})
end

---@param comment PRComment
---@param reopen? fun(pr: PRData)
function M.delete(comment, reopen)
	if comment.kind == "review" or not comment.can_delete then
		return vim.notify("PRComments: you can't delete this comment", vim.log.levels.WARN)
	end
	if vim.fn.confirm("Delete this comment by " .. comment.author .. "?", "&Delete\n&Cancel", 2) ~= 1 then
		return
	end
	local kind = comment.kind == "thread" and "delete_thread" or "delete_issue"
	mutate(kind, { id = comment.id }, "comment deleted", reopen)
end

---Toggle a review thread between resolved and unresolved.
---@param thread PRThread
---@param reopen? fun(pr: PRData)
function M.toggle_resolved(thread, reopen)
	if thread.resolved then
		mutate("unresolve", { id = thread.id }, "thread reopened", reopen)
	else
		mutate("resolve", { id = thread.id }, "thread resolved", reopen)
	end
end

---Install r/e/d/R on a rendered comment buffer; they act on the comment under the cursor.
---@param buf integer
---@param ranges PRRange[]
---@param opts {before?: fun(), reopen?: fun(pr: PRData)}
local function attach_actions(buf, ranges, opts)
	local function at_cursor()
		local row = vim.api.nvim_win_get_cursor(0)[1]
		local hit = ranges[1]
		for _, r in ipairs(ranges) do
			if r.first <= row then
				hit = r
			end
		end
		return hit
	end
	-- `allowed` is checked first so a refused action (someone else's comment) leaves the popup open
	local function map(lhs, fn, desc, allowed)
		vim.keymap.set("n", lhs, function()
			local r = at_cursor()
			if not r then
				return
			end
			if opts.before and allowed(r) then
				opts.before()
			end
			fn(r)
		end, { buffer = buf, nowait = true, desc = desc })
	end
	map("r", function(r)
		M.reply(r.thread, r.comment, opts.reopen)
	end, "Reply", function(r)
		return r.thread ~= nil or r.comment.kind == "issue"
	end)
	map("R", function(r)
		if not r.thread then
			return vim.notify("PRComments: only review threads can be resolved", vim.log.levels.WARN)
		end
		M.toggle_resolved(r.thread, opts.reopen)
	end, "Toggle resolved", function(r)
		-- close the popup so the reopened one shows the new status instead of the stale text
		return r.thread ~= nil
	end)
	map("e", function(r)
		M.edit(r.comment, opts.reopen)
	end, "Edit comment", function(r)
		return r.comment.kind ~= "review" and r.comment.can_update
	end)
	map("d", function(r)
		M.delete(r.comment, opts.reopen)
	end, "Delete comment", function(r)
		return r.comment.kind ~= "review" and r.comment.can_delete
	end)
end

-- ---------------------------------------------------------------------------
-- Detail buffer
-- ---------------------------------------------------------------------------

local detail_win ---@type integer?
local detail_origin ---@type integer?  window to return to when the detail closes

-- Parsed as markdown; also the only filetype render-markdown.nvim is enabled for (see plugins/markdown.lua)
local DETAIL_FT = "pr_comment"
vim.treesitter.language.register("markdown", DETAIL_FT)

---Show the whole thread (or comment) for a Trouble item as markdown in a split.
---q closes (returning to Trouble), o opens in the browser, <cr> jumps to the code.
---@param item trouble.Item
function M.open_detail(item)
	if not item or not item.comment then
		return
	end
	local lines, hunk, ranges
	if item.thread then
		lines, hunk, ranges = M.render_thread_lines(item.thread)
	else
		lines, ranges = M.render_top_level_lines(item.comment)
	end
	local url = (item.thread and item.thread.comments[1] or item.comment).url

	-- Reopening after a change runs from the detail window itself, so keep the original Trouble window
	local cur_win = vim.api.nvim_get_current_win()
	if cur_win ~= detail_win then
		detail_origin = cur_win
	end
	local trouble_win = detail_origin
	local buf = vim.api.nvim_create_buf(false, true)
	vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
	-- Own filetype so render-markdown only styles these (immutable) buffers, not real .md files
	vim.bo[buf].filetype = DETAIL_FT
	vim.bo[buf].bufhidden = "wipe"
	vim.bo[buf].modifiable = false
	pcall(vim.treesitter.start, buf, "markdown")
	if hunk then
		M.highlight_hunk(buf, hunk)
	end

	if detail_win and vim.api.nvim_win_is_valid(detail_win) then
		vim.api.nvim_win_set_buf(detail_win, buf)
		vim.api.nvim_set_current_win(detail_win)
	else
		-- Split off a file window so the detail sits to the right, above the bottom Trouble window
		local edit = find_edit_win()
		if edit then
			vim.api.nvim_set_current_win(edit)
		end
		vim.cmd(("vertical belowright %dnew"):format(math.floor(vim.o.columns * 0.45)))
		detail_win = vim.api.nvim_get_current_win()
		vim.api.nvim_win_set_buf(detail_win, buf)
	end
	vim.wo[detail_win].wrap = true
	vim.wo[detail_win].linebreak = true
	vim.wo[detail_win].number = false
	vim.wo[detail_win].signcolumn = "no"

	local function map(lhs, fn, desc)
		vim.keymap.set("n", lhs, fn, { buffer = buf, nowait = true, desc = desc })
	end
	map("q", function()
		if detail_win and vim.api.nvim_win_is_valid(detail_win) then
			vim.api.nvim_win_close(detail_win, true)
		end
		detail_win = nil
		if vim.api.nvim_win_is_valid(trouble_win) then
			vim.api.nvim_set_current_win(trouble_win)
		end
	end, "Close thread")
	map("o", function()
		if url then
			vim.ui.open(url)
		end
	end, "Open in browser")
	map("<cr>", function()
		M.open_item(item)
	end, "Jump to code")

	-- r/e/d: after a change, show the refreshed thread (or close if it is gone)
	attach_actions(buf, ranges, {
		reopen = function(pr)
			if item.thread then
				for _, t in ipairs(pr.threads) do
					if t.id == item.thread.id then
						return M.open_detail({ thread = t, comment = t.comments[1] })
					end
				end
			else
				for _, c in ipairs(pr.comments) do
					if c.id == item.comment.id then
						return M.open_detail({ comment = c })
					end
				end
			end
			if detail_win and vim.api.nvim_win_is_valid(detail_win) then
				vim.api.nvim_win_close(detail_win, true)
			end
			detail_win = nil
		end,
	})
end

-- ---------------------------------------------------------------------------
-- In-file marks and inline popup
--
-- While :PRComments is active, lines a thread is about are highlighted in their
-- buffers. K on such a line pops the thread up inline (elsewhere K is untouched);
-- <cr> in the popup opens the full thread buffer.
-- ---------------------------------------------------------------------------

local marks_ns = vim.api.nvim_create_namespace("pr_comment_marks")
local marks_group = "pr_comments_marks"
local K_DESC = "PR comment (falls back to default K)"

local marks_by_file = {} ---@type table<string, PRThread[]>  normalized abs path -> threads
local mark_threads = {} ---@type table<integer, PRThread>    extmark id -> thread
local saved_k = {} ---@type table<integer, table?>            buf -> original K mapping

vim.api.nvim_set_hl(0, "PRCommentLine", { default = true, link = "DiffChange" })
vim.api.nvim_set_hl(0, "PRCommentResolved", { default = true, link = "CursorLine" })
vim.api.nvim_set_hl(0, "PRCommentSign", { default = true, link = "DiagnosticWarn" })
vim.api.nvim_set_hl(0, "PRCommentSignResolved", { default = true, link = "DiagnosticOk" })

---Threads (in extmark order) whose range covers `lnum` (1-indexed) in `buf`.
local function threads_at(buf, lnum)
	local found = {}
	local row = lnum - 1
	for _, m in ipairs(vim.api.nvim_buf_get_extmarks(buf, marks_ns, { row, 0 }, { row, -1 }, { overlap = true, details = true })) do
		local t = mark_threads[m[1]]
		if t then
			table.insert(found, t)
		end
	end
	return found
end

---Open the full-thread markdown buffer for a thread.
local function open_thread_detail(t)
	M.open_detail({ thread = t, comment = t.comments[1] })
end

---Pop the thread(s) on the cursor line up inline. Calling again focuses the popup.
---@return boolean shown  false if the cursor line has no thread
function M.show_inline()
	local threads = threads_at(0, vim.api.nvim_win_get_cursor(0)[1])
	if #threads == 0 then
		return false
	end
	local origin = vim.api.nvim_get_current_win()
	local lines, ranges = {}, {}
	for i, t in ipairs(threads) do
		if i > 1 then
			vim.list_extend(lines, { "", "---", "" })
		end
		local tl, _, tr = M.render_thread_lines(t, { hunk = false, diff_lang = "diff" })
		for _, r in ipairs(tr) do
			r.first = r.first + #lines
			table.insert(ranges, r)
		end
		vim.list_extend(lines, tl)
	end
	local fbuf, fwin = vim.lsp.util.open_floating_preview(lines, "markdown", {
		border = "rounded",
		focus_id = "pr_comment",
		max_width = 90,
		max_height = 25,
		wrap = true,
		wrap_at = 88,
	})
	vim.keymap.set("n", "<cr>", function()
		if vim.api.nvim_win_is_valid(fwin) then
			vim.api.nvim_win_close(fwin, true)
		end
		open_thread_detail(threads[1])
	end, { buffer = fbuf, nowait = true, desc = "Open full thread" })
	vim.keymap.set("n", "q", function()
		if vim.api.nvim_win_is_valid(fwin) then
			vim.api.nvim_win_close(fwin, true)
		end
	end, { buffer = fbuf, nowait = true, desc = "Close" })
	attach_actions(fbuf, ranges, {
		before = function()
			if vim.api.nvim_win_is_valid(fwin) then
				vim.api.nvim_win_close(fwin, true)
			end
		end,
		reopen = function()
			if vim.api.nvim_win_is_valid(origin) then
				vim.api.nvim_set_current_win(origin)
				-- the window switch queues a CursorMoved, which would close a popup opened right now
				vim.defer_fn(function()
					if vim.api.nvim_get_current_win() == origin then
						M.show_inline()
					end
				end, 50)
			end
		end,
	})
	return true
end

---Run whatever K did before we mapped it.
local function fallback_k(buf)
	local orig = saved_k[buf]
	if orig and orig.callback then
		return orig.callback()
	elseif orig and orig.rhs and orig.rhs ~= "" then
		local keys = vim.api.nvim_replace_termcodes(orig.rhs, true, false, true)
		return vim.api.nvim_feedkeys(keys, orig.noremap == 1 and "n" or "m", false)
	end
	if #vim.lsp.get_clients({ bufnr = buf }) > 0 then
		return vim.lsp.buf.hover()
	end
	vim.api.nvim_feedkeys("K", "n", false) -- builtin keywordprg
end

local function map_k(buf)
	local existing = vim.fn.maparg("K", "n", false, true)
	if existing.desc == K_DESC then
		return
	end
	saved_k[buf] = (existing.buffer == 1) and existing or nil
	vim.keymap.set("n", "K", function()
		if not M.show_inline() then
			fallback_k(buf)
		end
	end, { buffer = buf, desc = K_DESC })
end

local function unmap_k(buf)
	local cur = vim.fn.maparg("K", "n", false, true)
	if cur.buffer == 1 and cur.desc == K_DESC then
		pcall(vim.keymap.del, "n", "K", { buffer = buf })
		if saved_k[buf] then
			pcall(vim.fn.mapset, "n", false, saved_k[buf])
		end
	end
	saved_k[buf] = nil
end

---Highlight the commented lines of `buf` if any thread belongs to its file.
local function apply_marks(buf)
	if not vim.api.nvim_buf_is_valid(buf) or vim.bo[buf].buftype ~= "" then
		return
	end
	vim.api.nvim_buf_clear_namespace(buf, marks_ns, 0, -1)
	local threads = marks_by_file[vim.fs.normalize(vim.api.nvim_buf_get_name(buf))]
	if not threads then
		return
	end
	local last = vim.api.nvim_buf_line_count(buf)
	for _, t in ipairs(threads) do
		-- outdated threads keep their original line numbers, which may be past the end now
		local first = math.min(math.max(t.start_line or t.line or 1, 1), last)
		local final = math.min(math.max(t.line or first, first), last)
		local ok, id = pcall(vim.api.nvim_buf_set_extmark, buf, marks_ns, first - 1, 0, {
			end_row = final - 1,
			end_col = #(vim.api.nvim_buf_get_lines(buf, final - 1, final, false)[1] or ""),
			line_hl_group = t.resolved and "PRCommentResolved" or "PRCommentLine",
			sign_text = t.resolved and "✓" or "●",
			sign_hl_group = t.resolved and "PRCommentSignResolved" or "PRCommentSign",
			invalidate = true,
			undo_restore = false,
			priority = 50,
		})
		if ok then
			mark_threads[id] = t
		end
	end
	map_k(buf)
end

---Remove every mark, the K mapping and the autocmds.
function M.clear_marks()
	pcall(vim.api.nvim_del_augroup_by_name, marks_group)
	for _, buf in ipairs(vim.api.nvim_list_bufs()) do
		if vim.api.nvim_buf_is_valid(buf) then
			vim.api.nvim_buf_clear_namespace(buf, marks_ns, 0, -1)
			unmap_k(buf)
		end
	end
	marks_by_file, mark_threads = {}, {}
end

---Mark the commented lines in all current and future buffers.
---@param pr PRData
function M.set_marks(pr)
	M.clear_marks()
	local root = git_root()
	for _, t in ipairs(pr.threads) do
		local path = vim.fs.normalize(root .. "/" .. t.path)
		marks_by_file[path] = marks_by_file[path] or {}
		table.insert(marks_by_file[path], t)
	end
	local group = vim.api.nvim_create_augroup(marks_group, { clear = true })
	-- LspAttach: the LSP keymaps replace our buffer-local K, so map it again afterwards
	vim.api.nvim_create_autocmd({ "BufReadPost", "BufWinEnter", "LspAttach" }, {
		group = group,
		callback = function(ev)
			apply_marks(ev.buf)
		end,
	})
	for _, buf in ipairs(vim.api.nvim_list_bufs()) do
		apply_marks(buf)
	end
end

---Drop resolved review threads. Top-level PR/review comments can't be resolved, so they stay.
---@param pr PRData
---@return PRData
function M.only_unresolved(pr)
	local out = vim.tbl_extend("force", {}, pr)
	out.threads = vim.tbl_filter(function(t)
		return not t.resolved
	end, pr.threads)
	return out
end

---Fetch comments for a PR and show them in a Trouble window.
---@param opts? {number?: integer, unresolved_only?: boolean}
function M.show(opts)
	opts = opts or {}
	vim.notify("Fetching PR comments...", vim.log.levels.INFO)
	M.fetch(opts, function(pr, err)
		if not pr then
			return vim.notify("PRComments: " .. (err or "unknown error"), vim.log.levels.ERROR)
		end
		if pr.truncated then
			vim.notify("PRComments: too many items (page limit hit); output is truncated", vim.log.levels.WARN)
		end
		if opts.unresolved_only then
			pr = M.only_unresolved(pr)
		end
		state = { number = pr.number, pr_id = pr.id, unresolved_only = opts.unresolved_only }
		ensure_source()
		current = M.build_items(pr)
		M.set_marks(pr)
		local view = require("trouble").open({ mode = SOURCE, new = false, refresh = true })
		if view then
			-- Top level visible (depth 1); file nodes folded so their threads are hidden. Level 0 would hide every row.
			view:wait(function()
				view:fold_level({ level = 1 })
			end)
		end
		require("trouble").refresh({ mode = SOURCE })
	end)
end

return M
