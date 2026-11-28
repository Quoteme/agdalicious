local M = {}

M.name = "agdalicious"

function M.start(buf, config)
  return vim.lsp.start({
    name = M.name,
    cmd = config.cmd,
    -- (an empty table would be sent as a JSON array)
    init_options = next(config.foreign) and { agdalicious = { foreign = config.foreign } } or nil,
    root_dir = vim.fs.root(buf, function(name)
      return name:match("%.agda%-lib$") ~= nil or name == ".git"
    end) or vim.fs.dirname(vim.api.nvim_buf_get_name(buf)),
  }, { bufnr = buf })
end

-- A goal command (code action in a hole, see the server's runGoalCommand):
-- if it works on what is in the hole and the hole is empty, ask for it,
-- as Agda's Emacs mode does, then have the server run it.
vim.lsp.commands["agdalicious.goal"] = function(command, ctx)
  local client = vim.lsp.get_client_by_id(ctx.client_id)
  local args = command.arguments
  local run = function(input)
    local a = vim.list_slice(args, 1, 4)
    a[5] = input
    client:request("workspace/executeCommand", { command = command.command, arguments = a }, nil, ctx.bufnr)
  end
  local prompt, inside = args[4], args[5]
  if type(prompt) == "string" and (inside == nil or inside == "") then
    vim.ui.input({ prompt = command.title .. " (" .. prompt .. "): " }, function(input)
      if input ~= nil then
        run(input)
      end
    end)
  else
    run(inside)
  end
end

-- Shows what an evaluation came to (the reply to agdalicious.compute) in a
-- float at the cursor, and keeps it in :messages.
local function show_compute(err, result)
  if err then
    vim.notify("agdalicious: " .. (err.message or vim.inspect(err)), vim.log.levels.ERROR)
    return
  end
  if type(result) ~= "table" then
    return
  end
  local failed = result.error ~= nil
  local body = failed and result.error or result.result
  vim.api.nvim_echo({ { result.expression .. " ⟶ " .. body, failed and "ErrorMsg" or "Normal" } }, true, {})
  local lines = vim.list_extend({ result.expression, "⟶" }, vim.split(body, "\n"))
  vim.lsp.util.open_floating_preview(lines, failed and "" or "agda", {
    border = "rounded",
    focus_id = "agdalicious.compute",
    title = failed and " Agda: error " or " Agda ",
  })
end

-- Evaluating an expression in the scope of the document (the server's
-- runCompute): if there is no expression, ask for it.
vim.lsp.commands["agdalicious.compute"] = function(command, ctx)
  local client = vim.lsp.get_client_by_id(ctx.client_id)
  local uri, mode, expr = unpack(command.arguments)
  local run = function(e)
    client:request("workspace/executeCommand", { command = command.command, arguments = { uri, mode, e } }, show_compute, ctx.bufnr)
  end
  if type(expr) == "string" and expr ~= "" then
    run(expr)
  else
    vim.ui.input({ prompt = (command.title or "Evaluate") .. ": " }, function(input)
      if input ~= nil and input ~= "" then
        run(input)
      end
    end)
  end
end

--- Evaluate `expr` in the scope of `buf` (asking for it if nil), in Agda's
--- ComputeMode `mode` (default "DefaultCompute").
function M.compute(buf, mode, expr)
  local client = M.client(buf)
  if not client then
    vim.notify("agdalicious: no language server for this buffer", vim.log.levels.WARN)
    return
  end
  vim.lsp.commands["agdalicious.compute"]({
    title = "Evaluate",
    command = "agdalicious.compute",
    arguments = { vim.uri_from_bufnr(buf), mode or "DefaultCompute", expr },
  }, { client_id = client.id, bufnr = buf })
end

--- Stop the agdalicious server and start a new one for the buffers it had.
function M.restart(config)
  local clients = vim.lsp.get_clients({ name = M.name })
  local bufs = {}
  for _, client in ipairs(clients) do
    for buf in pairs(client.attached_buffers) do
      table.insert(bufs, buf)
    end
    client:stop()
  end
  local tries = 0
  local function start_when_stopped()
    tries = tries + 1
    local running = vim.tbl_filter(function(c)
      return not c:is_stopped()
    end, clients)
    if #running > 0 and tries < 30 then
      vim.defer_fn(start_when_stopped, 100)
      return
    end
    -- the server did not stop in time: stop it for good
    for _, client in ipairs(running) do
      client:stop(true)
    end
    for _, buf in ipairs(bufs) do
      if vim.api.nvim_buf_is_loaded(buf) then
        M.start(buf, config)
      end
    end
    vim.notify("agdalicious: restarted the server", vim.log.levels.INFO)
  end
  start_when_stopped()
end

--- The agdalicious client attached to `buf`, if any.
function M.client(buf)
  return vim.lsp.get_clients({ bufnr = buf, name = M.name })[1]
end

return M
