local buffer = vim.api.nvim_get_current_buf()

vim.api.nvim_buf_create_user_command(buffer, 'CarmenEvaluate', function(opts)
  local client = vim.lsp.get_clients({ bufnr = buffer, name = 'carmen' })[1]
  if not client then
    vim.notify('Start the Carmen language server first.', vim.log.levels.ERROR)
    return
  end
  local function evaluate(expression)
    if not expression or not expression:match('%S') then return end
    client:request('workspace/executeCommand', {
      command = 'carmen.evaluate',
      arguments = { vim.uri_from_bufnr(buffer), expression },
    }, function(err, result)
      if err then
        vim.notify(err.message, vim.log.levels.ERROR)
        return
      end
      vim.lsp.util.open_floating_preview(vim.split(result, '\n', { plain = true }), 'text', { border = 'rounded' })
    end, buffer)
  end
  if opts.args == '' then vim.ui.input({ prompt = 'Carmen expression: ' }, evaluate)
  else evaluate(opts.args) end
end, { nargs = '*', desc = 'Try an expression in the current Carmen project' })

vim.b[buffer].undo_ftplugin = (vim.b[buffer].undo_ftplugin or '') .. ' | delcommand -buffer CarmenEvaluate'
