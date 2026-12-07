local buffer = vim.api.nvim_get_current_buf()
local player
local audition_revision = 0

local function audition(result)
  local command = vim.fn.has('mac') == 1 and { 'afplay' }
    or { 'ffplay', '-nodisp', '-autoexit', '-loglevel', 'error' }
  if vim.fn.executable(command[1]) ~= 1 then
    vim.notify('Install ' .. command[1] .. ' to play Carmen previews.', vim.log.levels.ERROR)
    return
  end
  local path = vim.fn.tempname() .. '.wav'
  local file, err = io.open(path, 'wb')
  if not file then
    vim.notify(err, vim.log.levels.ERROR)
    return
  end
  for start = 1, #result.wav, 256 do
    local written, failure = file:write(string.char(unpack(result.wav, start, math.min(start + 255, #result.wav))))
    if not written then
      file:close()
      os.remove(path)
      vim.notify(failure, vim.log.levels.ERROR)
      return
    end
  end
  file:close()
  if player and not player:is_closing() then player:kill(15) end
  command[#command + 1] = path
  player = vim.system(command, { text = true }, function(exit)
    os.remove(path)
    if exit.code ~= 0 and exit.signal == 0 then
      vim.schedule(function() vim.notify(exit.stderr, vim.log.levels.ERROR) end)
    end
  end)
  if result.truncated then vim.notify('Playing the first 12 seconds of the Carmen expression.') end
end

local function evaluate(opts, preview)
  local client = vim.lsp.get_clients({ bufnr = buffer, name = 'carmen' })[1]
  if not client then
    vim.notify('Start the Carmen language server first.', vim.log.levels.ERROR)
    return
  end
  local function evaluate(expression)
    if not expression or not expression:match('%S') then return end
    if preview then audition_revision = audition_revision + 1 end
    local revision = audition_revision
    client:request('workspace/executeCommand', {
      command = preview and 'carmen.audition' or 'carmen.evaluate',
      arguments = { vim.uri_from_bufnr(buffer), expression },
    }, function(err, result)
      if preview and (revision ~= audition_revision or not vim.api.nvim_buf_is_valid(buffer)) then return end
      if err then
        vim.notify(err.message, vim.log.levels.ERROR)
        return
      end
      if preview then audition(result)
      else vim.lsp.util.open_floating_preview(vim.split(result, '\n', { plain = true }), 'text', { border = 'rounded' }) end
    end, buffer)
  end
  if opts.args == '' then vim.ui.input({ prompt = 'Carmen expression: ' }, evaluate)
  else evaluate(opts.args) end
end

vim.api.nvim_buf_create_user_command(buffer, 'CarmenEvaluate', function(opts) evaluate(opts, false) end,
  { nargs = '*', desc = 'Try an expression in the current Carmen project' })
vim.api.nvim_buf_create_user_command(buffer, 'CarmenAudition', function(opts) evaluate(opts, true) end,
  { nargs = '*', desc = 'Hear an expression in the current Carmen project' })

vim.b[buffer].undo_ftplugin = (vim.b[buffer].undo_ftplugin or '') ..
  ' | delcommand -buffer CarmenEvaluate | delcommand -buffer CarmenAudition'

vim.api.nvim_buf_create_user_command(buffer, 'CarmenTryPassage', function()
  local client = vim.lsp.get_clients({ bufnr = buffer, name = 'carmen' })[1]
  if not client then
    vim.notify('Start the Carmen language server first.', vim.log.levels.ERROR)
    return
  end
  local original = vim.api.nvim_buf_get_changedtick(buffer)
  vim.ui.input({ prompt = 'Player name or ID: ' }, function(voice)
    if not voice or voice == '' then return end
    vim.ui.input({ prompt = 'Movement:first-last: ', default = '1:5-6' }, function(bars)
      if not bars then return end
      local movement, first, last = bars:match('^(%d+):(%d+)%-(%d+)$')
      if not movement then
        vim.notify('Use movement:first-last, for example 1:5-6.', vim.log.levels.ERROR)
        return
      end
      vim.ui.input({ prompt = 'Phrase expression: ', default = 'phrase |> transpose(7)' }, function(expression)
        if not expression or expression == '' then return end
        client:request('workspace/executeCommand', {
          command = 'carmen.tryPassage',
          arguments = { vim.uri_from_bufnr(buffer), {
            voice = voice, movement = tonumber(movement), first = tonumber(first),
            last = tonumber(last), expression = expression,
          } },
        }, function(err, trial)
          if err then vim.notify(err.message, vim.log.levels.ERROR); return end
          local choose
          choose = function()
            vim.ui.select({ 'Play Original', 'Play Trial', 'Keep Trial' }, {
              prompt = trial.truncated and 'Passage Trial (first 12 seconds)' or 'Passage Trial',
            }, function(action)
              if action == 'Play Original' or action == 'Play Trial' then
                audition({ wav = action == 'Play Original' and trial.before or trial.after })
                vim.schedule(choose)
              elseif action == 'Keep Trial' then
                if not vim.api.nvim_buf_is_valid(buffer) or vim.api.nvim_buf_get_changedtick(buffer) ~= original then
                  vim.notify('The entry changed. Preview the trial again.', vim.log.levels.ERROR)
                  return
                end
                local lines = vim.split(trial.source:gsub('\n$', ''), '\n', { plain = true })
                vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
              end
            end)
          end
          choose()
        end, buffer)
      end)
    end)
  end)
end, { desc = 'Try a function over one player and a range of bars' })

vim.b[buffer].undo_ftplugin = vim.b[buffer].undo_ftplugin .. ' | delcommand -buffer CarmenTryPassage'
