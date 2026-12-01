-- (neo)vim config of @oxalorg
vim.g.mapleader = ' '

-- No plugin needs the python3 provider.
vim.g.loaded_python3_provider = 0

local map = vim.keymap.set
local augroup = function(name) return vim.api.nvim_create_augroup(name, { clear = true }) end
local autocmd = vim.api.nvim_create_autocmd

-- Options ---------------------------------------------------------------------

vim.o.clipboard = 'unnamedplus'
vim.o.shell = '/bin/bash'
vim.o.ignorecase = true
vim.o.smartcase = true
vim.o.number = true
vim.o.relativenumber = true
vim.o.updatetime = 200
vim.o.fixendofline = false
vim.o.expandtab = true
vim.o.tabstop = 4
vim.o.softtabstop = 4
vim.o.shiftwidth = 4
vim.o.undofile = true
vim.o.foldmethod = 'indent'
vim.o.foldlevel = 99
vim.o.textwidth = 120
vim.o.completeopt = 'menuone,noselect,noinsert'
vim.opt.shortmess:append('c')
vim.o.grepprg = 'rg --vimgrep --smart-case'
vim.o.signcolumn = 'number'
vim.o.termguicolors = true
vim.opt.fillchars = { diff = ' ', fold = ' ' }
vim.opt.diffopt:append({ 'vertical', 'iwhite' })

-- Indent guides and trailing whitespace markers.
vim.o.list = true
vim.opt.listchars = { leadmultispace = '│   ', tab = '» ', trail = '·', nbsp = '+' }

local filetype_settings = augroup('filetype_settings')
autocmd('FileType', {
  group = filetype_settings,
  pattern = 'python',
  command = 'setlocal textwidth=150 fileformat=unix',
})
autocmd('FileType', {
  group = filetype_settings,
  pattern = { 'html', 'css', 'htmldjango', 'javascript', 'clojure', 'clojurescript', 'scss', 'javascriptreact', 'json' },
  callback = function()
    vim.bo.shiftwidth = 2
    vim.bo.softtabstop = 2
    vim.bo.tabstop = 2
    vim.opt_local.listchars:append({ leadmultispace = '│ ' })
  end,
})

-- Mappings --------------------------------------------------------------------

map('n', '<BS>', [[:<C-u>exe v:count ? v:count . 'b' : 'b' . (bufloaded(0) ? '#' : 'n')<CR>]], { silent = true })
map('n', '<leader>nve', ':tabedit $MYVIMRC<CR>', { silent = true })
map('n', '<leader>nvr', ':so $MYVIMRC<CR>', { silent = true })
map({ 'n', 'v', 'o' }, ':', ';')
map({ 'n', 'v', 'o' }, ';', ':')
map('i', 'qp', '<Esc>')

-- Only expand when it is the whole command line, so `h` inside :s/.../ is left alone.
local function command_abbrev(lhs, rhs)
  map('ca', lhs, function()
    return (vim.fn.getcmdtype() == ':' and vim.fn.getcmdline() == lhs) and rhs or lhs
  end, { expr = true })
end
command_abbrev('help', 'tab help')
command_abbrev('h', 'tab help')
-- write file with sudo (vim-eunuch; `w !sudo tee` can't prompt for a password in nvim)
map('ca', 'w!!', 'SudoWrite')

-- oxsnip is a zsh function, so it isn't reachable with shell=/bin/bash.
-- map('x', '<leader>gs', [[<esc>:'<,'>:w !cat\|oxsnip<CR>]])
-- vim.api.nvim_create_user_command('OxSnip', '<line1>,<line2>:w !oxsnip', { range = '%' })

map('v', 'J', [[:m '>+1<CR>gv=gv]])
map('v', 'K', [[:m '<-2<CR>gv=gv]])
map('n', '<leader>h', ':%s/<C-r>///gc<left><left><left>')
map('v', '<c-s>', [[y<ESC>/<c-r>"<CR>N]])
map('v', 'R', [[y<ESC>:%s/<c-r>"//gc<left><left><left>]])
map('n', '<c-s>', [[<ESC>/<c-r>"<CR>]])
map('v', '<C-h>', [[<esc>:'<,'>s/<C-r>"//g<left><left>]])
-- now it is possible to paste many times over selected text
map('x', 'p', function() return 'pgv"' .. vim.v.register .. 'y`>' end, { expr = true })
map('x', 'P', function() return 'Pgv"' .. vim.v.register .. 'y`>' end, { expr = true })

-- add and subtract should be easy now
map('n', '<c-x>a', '<c-a>')
map('v', '<c-x>a', 'g<c-a>')
map('n', '<c-x>s', '<c-x>')
map('v', '<c-x>s', 'g<c-x>')

map('n', '<C-J>', '<C-W><C-J>')
map('n', '<C-K>', '<C-W><C-K>')
map('n', '<C-L>', '<C-W><C-L>')
map('n', '<C-H>', '<C-W><C-H>')

-- Insert mode completion
map('i', '<c-x><c-k>', '<plug>(fzf-complete-word)')
map('i', '<c-x><c-f>', '<plug>(fzf-complete-path)')
map('i', '<c-x><c-j>', '<plug>(fzf-complete-file-ag)')
map('i', '<c-x><c-l>', function()
  return vim.fn['fzf#vim#complete'](vim.fn['fzf#wrap']({
    prefix = '^.*$',
    source = 'rg -n ^ --color always',
    options = '--ansi --delimiter : --nth 3..',
    -- Drop the "file:line:" prefix that rg -n adds.
    reducer = function(lines) return lines[1]:match('^[^:]*:[^:]*:(.*)$') end,
  }))
end, { expr = true })

-- Rg current word
map('n', '<Leader>rg', ':Rg <C-R><C-W><CR>', { silent = true })
map('n', '<leader>o', ':Files!<cr>')
map('n', '<leader>go', ':GF!?<cr>')
map('n', '<leader>f', ':Rg!<cr>')
map('n', '<leader>a', ':Ag<cr>')
map('n', '<leader>bd', ':bwipeout<cr>')
map('n', '<tab>', ':Buffers!<cr>')
map('n', '<leader>p', 'p<cr>')

-- Save and run the current python file in a terminal split.
map('n', '<F5>', function()
  vim.cmd.update()
  local file = vim.fn.expand('%')
  vim.cmd('botright vsplit')
  vim.cmd.terminal('python3 ' .. vim.fn.shellescape(file))
end, { silent = true })

-- Todo lists ------------------------------------------------------------------

local function todo_complete()
  local entry = vim.fn.strftime('%F%T') .. ' ' .. vim.fn.getline('.')
  vim.fn.writefile({ entry }, '/projects/todo/completed.txt', 'a')
  vim.cmd('.d _')
end

-- Move the current line to the end of the section found by `search`.
local function todo_move(search)
  vim.cmd('normal dd')
  vim.cmd('normal ' .. search)
  vim.cmd('normal }p')
end

autocmd('FileType', {
  group = augroup('Todo'),
  pattern = 'text',
  callback = function(args)
    local function todo_map(lhs, fn) map('n', lhs, fn, { buffer = args.buf }) end
    local cr = vim.keycode('<CR>')
    todo_map('<leader>cc', todo_complete)
    for key, section in pairs({ w = 'Week', m = 'Month', y = 'Year', b = 'Backlog', a = 'Archived' }) do
      todo_map('<leader>c' .. key, function() todo_move('/# ' .. section .. cr) end)
    end
    todo_map('<leader>c}', function() todo_move('/^# ' .. cr) end)
    todo_map('<leader>c{', function() todo_move('?^# ' .. cr .. 'n') end)
  end,
})

-- When switching buffers, preserve window view --------------------------------

local preserve_win_view = augroup('preserve_win_view')
autocmd('BufLeave', {
  group = preserve_win_view,
  callback = function(args)
    local views = vim.w.saved_buf_views or {}
    views[tostring(args.buf)] = vim.fn.winsaveview()
    vim.w.saved_buf_views = views
  end,
})
autocmd('BufEnter', {
  group = preserve_win_view,
  callback = function(args)
    local views = vim.w.saved_buf_views
    local key = tostring(args.buf)
    if not (views and views[key]) then
      return
    end
    local view = vim.fn.winsaveview()
    if view.lnum == 1 and view.col == 0 and not vim.wo.diff then
      vim.fn.winrestview(views[key])
    end
    views[key] = nil
    vim.w.saved_buf_views = views
  end,
})

-- Commands --------------------------------------------------------------------

vim.api.nvim_create_user_command('EditHtmlClass', function()
  local ok = pcall(vim.cmd, [[exe "normal! vato\<esc>vi>\<esc>/\\%Vclass=\<cr>2f\"i \<esc>l"]])
  if not ok then
    vim.cmd([[exe "normal! a class=\"\"\<esc>"]])
  end
  vim.cmd.startinsert()
end, {})
map('n', '<leader>cc', ':EditHtmlClass<CR>')

vim.api.nvim_create_user_command('RupeeSymbol', function()
  vim.api.nvim_put({ '₹' }, 'c', false, true)
end, {})

-- vim-python-magic
-- map('n', '<leader>ii', ':PyImportAll<CR>')
-- map('n', '<leader>il', ':PyImportLocal<CR>')
-- map('n', '<leader>iv', ':PyImportVenv<CR>')
-- map('n', '<leader>tv', ':PyTagsVenv<CR>')
-- map('n', '<leader>tg', ':PyTagsGenerate<CR>')

-- Plugins ---------------------------------------------------------------------

vim.g.genox_root_dir = '~/projects/oxal.org'
vim.g.genox_blog_dir = '~/projects/oxal.org/src/blog'
local genox = vim.fn.expand('~/Dropbox/Projects/vim-genox')
if vim.fn.isdirectory(genox) == 1 then
  vim.opt.runtimepath:append(genox)
end

vim.g.user_emmet_settings = { javascriptreact = { extends = 'html', filters = 'html' } }
vim.g.EasyMotion_smartcase = 1
vim.g.EasyMotion_do_mapping = 0 -- Disable default mappings
vim.g.rainbow_active = 1 -- set to 0 if you want to enable it later via :RainbowToggle

local gh = function(repo) return 'https://github.com/' .. repo end
-- confirm = false so a fresh machine installs everything on first start without a prompt.
vim.pack.add({
  gh('psliwka/vim-smoothie'), -- smoother CTRL+D/CTRL+U
  gh('kana/vim-textobj-user'),
  gh('beloglazov/vim-textobj-quotes'),
  gh('axelf4/vim-strip-trailing-whitespace'),
  gh('tpope/vim-eunuch'),
  gh('tpope/vim-repeat'),
  gh('tpope/vim-surround'),
  gh('tpope/vim-fugitive'),
  gh('airblade/vim-gitgutter'),
  gh('justinmk/vim-gtfo'),
  gh('tomasiser/vim-code-dark'),
  gh('junegunn/fzf'), -- Vim half of fzf; the fzf binary itself is installed separately.
  gh('junegunn/fzf.vim'),
  gh('junegunn/limelight.vim'),
  gh('junegunn/goyo.vim'),
  gh('mattn/emmet-vim'),
  gh('easymotion/vim-easymotion'),
  gh('luochen1990/rainbow'),
  gh('tpope/vim-fireplace'),
  gh('bhurlow/vim-parinfer'),
  gh('neovim/nvim-lspconfig'),
  gh('stevearc/conform.nvim'),
}, { confirm = false })

map('n', '<leader>gg', ':Git<CR>')

autocmd('User', { group = augroup('goyo_limelight'), pattern = 'GoyoEnter', command = 'Limelight' })
autocmd('User', { group = 'goyo_limelight', pattern = 'GoyoLeave', command = 'Limelight!' })

map('n', 's', '<Plug>(easymotion-bd-w)')
map('n', 'S', '<Plug>(easymotion-bd-e)')
map('n', '<leader>s', '<Plug>(easymotion-jumptoanywhere)')
map({ 'n', 'v' }, '<leader>w', '<Plug>(easymotion-bd-w)')
map('n', '<leader>j', '<Plug>(easymotion-j)')
map('n', '<leader>k', '<Plug>(easymotion-k)')

-- Colors ----------------------------------------------------------------------

-- pcall so a machine where plugins failed to install still starts cleanly.
pcall(vim.cmd.colorscheme, 'codedark')
vim.cmd([[
  hi Visual guibg=#345456
  hi Normal guibg=#000000
  hi SignColumn guibg=#000000
  hi LineNr guibg=#000000
  hi EndOfBuffer guibg=#000000
  hi IncSearch guibg=yellow ctermbg=green
  hi DiffAdd        ctermbg=237 guibg=#373D29
  hi DiffChange     ctermbg=52 guibg=#345456
  hi DiffDelete     ctermfg=12 ctermbg=52 guifg=Blue guibg=#4f0a0a
  hi DiffText       ctermbg=52 guibg=#005500
  hi GitGutterAdd    guifg=#009900 guibg=#000000 ctermfg=2 ctermbg=234
  hi GitGutterChange guifg=#bbbb00 guibg=#000000 ctermfg=3 ctermbg=234
  hi GitGutterDelete guifg=#ff2222 guibg=#000000 ctermfg=1 ctermbg=234
]])

-- LSP -------------------------------------------------------------------------
-- Built-in maps: K hover, grn rename, gra code action, grr references,
-- gri implementation, gO symbols, [d ]d diagnostics, <C-s> signature help (insert).
-- Servers whose executable is missing are skipped.

vim.lsp.config('html', { filetypes = { 'html', 'htmldjango' } })
vim.lsp.enable({
  'pyright', 'ruff', 'tsc', 'eslint', 'html', 'cssls', 'jsonls', 'tailwindcss',
  'clojure_lsp', 'gopls', 'golangci_lint_ls',
})

-- Navigate and confirm the completion menu.
map('i', '<Tab>', function() return vim.fn.pumvisible() == 1 and '<C-n>' or '<Tab>' end, { expr = true })
map('i', '<S-Tab>', function() return vim.fn.pumvisible() == 1 and '<C-p>' or '<C-h>' end, { expr = true })
map('i', '<CR>', function()
  return vim.fn.complete_info({ 'selected' }).selected ~= -1 and '<C-y>' or '<C-g>u<CR>'
end, { expr = true })

autocmd('LspAttach', {
  group = augroup('lsp_attach'),
  callback = function(args)
    local client = assert(vim.lsp.get_client_by_id(args.data.client_id))
    local bufnr = args.buf
    local function lsp_map(lhs, rhs) map('n', lhs, rhs, { buffer = bufnr }) end
    lsp_map('gd', vim.lsp.buf.definition)
    lsp_map('gy', vim.lsp.buf.type_definition)
    lsp_map('<leader>rn', vim.lsp.buf.rename)
    lsp_map('<leader>ac', vim.lsp.buf.code_action)

    -- Leave hover to pyright; ruff's hover only documents noqa codes.
    if client.name == 'ruff' then
      client.server_capabilities.hoverProvider = false
    end

    if client:supports_method('textDocument/completion') then
      vim.lsp.completion.enable(true, client.id, bufnr, { autotrigger = true })
    end

    -- Highlight the symbol and its references when holding the cursor.
    if client:supports_method('textDocument/documentHighlight') then
      local group = augroup('lsp_highlight_' .. bufnr)
      autocmd('CursorHold', { group = group, buffer = bufnr, callback = vim.lsp.buf.document_highlight })
      autocmd('CursorMoved', { group = group, buffer = bufnr, callback = vim.lsp.buf.clear_references })
    end
  end,
})

autocmd('TextYankPost', {
  group = augroup('yank_highlight'),
  callback = function() vim.hl.on_yank() end,
})

-- Formatting ------------------------------------------------------------------
-- Format on save. Filetypes not listed here are never reformatted.

local ok, conform = pcall(require, 'conform')
if ok then
  conform.setup({
    formatters_by_ft = {
      python = { 'ruff_organize_imports', 'ruff_format' },
      go = { 'goimports' },
      javascript = { 'prettier' },
      javascriptreact = { 'prettier' },
      typescript = { 'prettier' },
      typescriptreact = { 'prettier' },
      -- The html server formats with js-beautify and understands django tags.
      html = { lsp_format = 'prefer' },
      htmldjango = { lsp_format = 'prefer' },
    },
    format_on_save = { timeout_ms = 1000 },
  })
end

vim.api.nvim_create_user_command('Format', function()
  require('conform').format({ lsp_format = 'fallback' })
end, {})
vim.api.nvim_create_user_command('OR', function()
  vim.lsp.buf.code_action({ context = { only = { 'source.organizeImports' }, diagnostics = {} }, apply = true })
end, {})
