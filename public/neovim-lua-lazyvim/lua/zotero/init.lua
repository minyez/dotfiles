-- Neovim integration with Zotero Better BibTeX (BBT) JSON-RPC.
-- Requirements: Neovim >= 0.10, curl, Zotero + Better BibTeX running locally.
local M = {}

local config = {
  url = "http://127.0.0.1:23119/better-bibtex/json-rpc",
  translator = "Better BibTeX", -- or "Better BibLaTeX"
  library = nil, -- optional Zotero library name or ID; nil = My Library
}

local namespace = vim.api.nvim_create_namespace("zotero_bbt_insert")

local function notify(message, level)
  vim.notify("Zotero: " .. message, level or vim.log.levels.INFO)
end

local function rpc(method, params, callback)
  local payload = vim.json.encode({
    jsonrpc = "2.0", method = method, params = params, id = 1,
  })

  vim.system({
    "curl", "--fail", "--silent", "--show-error", "--max-time", "20",
    "--request", "POST", config.url,
    "--header", "Content-Type: application/json",
    "--header", "Accept: application/json",
    "--data-binary", "@-",
  }, { stdin = payload, text = true }, function(proc)
    vim.schedule(function()
      if proc.code ~= 0 then
        notify("Request failed (is Zotero running?): " .. vim.trim(proc.stderr or ""), vim.log.levels.ERROR)
        return
      end
      local ok, reply = pcall(vim.json.decode, proc.stdout or "")
      if not ok or type(reply) ~= "table" then
        notify("Invalid JSON-RPC response", vim.log.levels.ERROR)
      elseif reply.error then
        local detail = type(reply.error) == "table" and (reply.error.message or vim.inspect(reply.error)) or tostring(reply.error)
        notify("BBT error: " .. detail, vim.log.levels.ERROR)
      else
        callback(reply.result)
      end
    end)
  end)
end

local function existing_keys(buf)
  -- Recognizes typical BibTeX/BibLaTeX entry headers: @article{key, etc.
  -- Does not interpret arbitrary BibTeX macros or comments as a full parser would.
  local content = table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n")
  local found = {}
  for key in content:gmatch("@[%a]+%s*[%{% (]%s*([^,%s]+)%s*,") do
    found[key] = true
  end
  return found
end

local function normalized_keys(keys)
  local result, seen = {}, {}
  for _, key in ipairs(keys) do
    key = vim.trim(key)
    if key ~= "" and not seen[key] then
      table.insert(result, key)
      seen[key] = true
    end
  end
  return result
end

function M.insert(keys)
  keys = normalized_keys(keys)
  if #keys == 0 then
    notify("Provide at least one citation key", vim.log.levels.WARN)
    return
  end

  local buf = vim.api.nvim_get_current_buf()
  if not vim.bo[buf].modifiable then
    notify("Current buffer is not modifiable", vim.log.levels.WARN)
    return
  end

  local present = existing_keys(buf)
  local pending = {}
  for _, key in ipairs(keys) do
    if present[key] then
      notify("Already in buffer, skipped: " .. key)
    else
      table.insert(pending, key)
    end
  end
  if #pending == 0 then return end

  -- Anchor the insertion point immediately after the current line.
  -- Unlike storing only a row number, the extmark follows intervening edits.
  local cursor_row = vim.api.nvim_win_get_cursor(0)[1]
  local mark = vim.api.nvim_buf_set_extmark(buf, namespace, cursor_row, 0, {
    right_gravity = false,
  })

  local params = { pending, config.translator }
  if config.library ~= nil then table.insert(params, config.library) end
  rpc("item.export", params, function(bib)
    if not vim.api.nvim_buf_is_valid(buf) then return end
    local pos = vim.api.nvim_buf_get_extmark_by_id(buf, namespace, mark, {})
    vim.api.nvim_buf_del_extmark(buf, namespace, mark)
    if #pos == 0 then return end
    if not vim.bo[buf].modifiable then
      notify("Target buffer is no longer modifiable", vim.log.levels.WARN)
      return
    end
    if type(bib) ~= "string" or vim.trim(bib) == "" then
      notify("BBT returned no BibTeX entries", vim.log.levels.WARN)
      return
    end

    -- A second check catches entries inserted while the request was running.
    local current = existing_keys(buf)
    local conflicts = {}
    for _, key in ipairs(pending) do
      if current[key] then table.insert(conflicts, key) end
    end
    if #conflicts > 0 then
      notify("Buffer changed; retry to avoid duplicates: " .. table.concat(conflicts, ", "), vim.log.levels.WARN)
      return
    end

    local lines = vim.split(vim.trim(bib), "\n", { plain = true })
    table.insert(lines, "")
    vim.api.nvim_buf_set_lines(buf, pos[1], pos[1], false, lines)
    notify("Inserted " .. #pending .. " BibTeX entr" .. (#pending == 1 and "y" or "ies"))
  end)
end

function M.search(query)
  local function run_search(terms)
    if not terms or vim.trim(terms) == "" then return end
    local params = { terms }
    if config.library ~= nil then table.insert(params, config.library) end
    rpc("item.search", params, function(items)
      if type(items) ~= "table" or #items == 0 then
        notify("No matching Zotero items", vim.log.levels.WARN)
        return
      end
      -- The search API returns entries with citekey and title fields.
      local choices = {}
      for _, item in ipairs(items) do
        local key = item.citekey or item.citationKey
        if type(key) == "string" and key ~= "" then
          table.insert(choices, {
            key = key,
            title = tostring(item.title or "Untitled"),
            library = tostring(item.library or ""),
          })
        end
      end
      if #choices == 0 then
        notify("Search results have no BBT citation keys", vim.log.levels.WARN)
        return
      end
      table.sort(choices, function(a, b) return a.title:lower() < b.title:lower() end)
      vim.ui.select(choices, {
        prompt = "Zotero references:",
        format_item = function(item)
          return string.format("%s — %s%s", item.key, item.title,
            item.library ~= "" and (" [" .. item.library .. "]") or "")
        end,
      }, function(choice)
        if choice then M.insert({ choice.key }) end
      end)
    end)
  end
  if query and vim.trim(query) ~= "" then
    run_search(query)
  else
    vim.ui.input({ prompt = "Search Zotero (title / author / year): " }, run_search)
  end
end

function M.setup(opts)
  config = vim.tbl_deep_extend("force", config, opts or {})
  vim.api.nvim_create_user_command("ZoteroBib", function(args)
    M.insert(args.fargs)
  end, { nargs = "+", desc = "Insert BibTeX entries from Zotero by citation key" })
  vim.api.nvim_create_user_command("ZoteroSearch", function(args)
    M.search(args.args)
  end, { nargs = "*", desc = "Search Zotero and insert a BibTeX entry" })
end

return M
