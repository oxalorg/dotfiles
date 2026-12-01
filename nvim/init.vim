" (neo)vimrc of @oxalorg
" map the leader key to SPACE
let mapleader="\<SPACE>"
set clipboard=unnamedplus
set shell=/bin/bash

" No plugin needs the python3 provider anymore.
let g:loaded_python3_provider = 0

nnoremap <silent> <BS> :<C-u>exe v:count ? v:count . 'b' : 'b' . (bufloaded(0) ? '#' : 'n')<CR>
nnoremap <silent> <leader>nve :tabedit $MYVIMRC<CR>
nnoremap <silent> <leader>nvr :so $MYVIMRC<CR>
noremap : ;
noremap ; :
inoremap qp <Esc>

" Only expand when it is the whole command line, so `h` inside :s/.../ is left alone.
cnoreabbrev <expr> help getcmdtype() ==# ':' && getcmdline() ==# 'help' ? 'tab help' : 'help'
cnoreabbrev <expr> h getcmdtype() ==# ':' && getcmdline() ==# 'h' ? 'tab help' : 'h'
" write file with sudo (vim-eunuch; `w !sudo tee` can't prompt for a password in nvim)
cnoreabbrev w!! SudoWrite

" oxsnip is a zsh function, so it isn't reachable with shell=/bin/bash.
" xnoremap <leader>gs <esc>:'<,'>:w !cat\|oxsnip<CR>
" command! -nargs=0 -range=% OxSnip <line1>,<line2>:w !oxsnip
vnoremap J :m '>+1<CR>gv=gv
vnoremap K :m '<-2<CR>gv=gv
" vnoremap <C-h> "hy:%s/<C-r>h//gc<left><left><left>"
nnoremap <leader>h :%s/<C-r>///gc<left><left><left>
vnoremap <c-s> y<ESC>/<c-r>"<CR>N
vnoremap R y<ESC>:%s/<c-r>"//gc<left><left><left>
nnoremap <c-s> <ESC>/<c-r>"<CR>
vnoremap <C-h> <esc>:'<,'>s/<C-r>"//g<left><left>
" now it is possible to paste many times over selected text
xnoremap <expr> p 'pgv"'.v:register.'y`>'
xnoremap <expr> P 'Pgv"'.v:register.'y`>'

" add and subtract should be easy now
nnoremap <c-x>a <c-a>
vnoremap <c-x>a g<c-a>
nnoremap <c-x>s <c-x>
vnoremap <c-x>s g<c-x>

" nnoremap yA "Ayy
" vnoremap yA '<,'>"Ayy

nnoremap <C-J> <C-W><C-J>
nnoremap <C-K> <C-W><C-K>
nnoremap <C-L> <C-W><C-L>
nnoremap <C-H> <C-W><C-H>

set ignorecase smartcase number relativenumber
set updatetime=200
set nofixendofline
set expandtab tabstop=4 softtabstop=4 shiftwidth=4
set undofile undodir=~/.vim/undo

set foldmethod=indent foldlevel=99

set completeopt=menuone,noselect,noinsert
set shortmess+=c

" Indent guides (replaces indentLine) and trailing whitespace markers.
set list listchars=leadmultispace:│\ \ \ ,tab:»\ ,trail:·,nbsp:+

set textwidth=120
augroup filetype_settings
  autocmd!
  autocmd FileType python setlocal textwidth=150 fileformat=unix

  autocmd FileType html,css,htmldjango,javascript,clojure,clojurescript,scss,javascriptreact,json
      \ setlocal shiftwidth=2 softtabstop=2 tabstop=2 expandtab
      \ listchars=leadmultispace:│\ ,tab:»\ ,trail:·,nbsp:+
augroup END

" Insert mode completion
imap <c-x><c-k> <plug>(fzf-complete-word)
imap <c-x><c-f> <plug>(fzf-complete-path)
imap <c-x><c-j> <plug>(fzf-complete-file-ag)

inoremap <expr> <c-x><c-l> fzf#vim#complete(fzf#wrap({
  \ 'prefix': '^.*$',
  \ 'source': 'rg -n ^ --color always',
  \ 'options': '--ansi --delimiter : --nth 3..',
  \ 'reducer': { lines -> join(split(lines[0], ':\zs')[2:], '') }}))

function! RipgrepFzf(query, fullscreen)
  let command_fmt = 'rg --column --line-number --no-heading --color=always --smart-case -- %s || true'
  let initial_command = printf(command_fmt, shellescape(a:query))
  let reload_command = printf(command_fmt, '{q}')
  let spec = {'options': ['--phony', '--query', a:query, '--bind', 'change:reload:'.reload_command]}
  call fzf#vim#grep(initial_command, 1, fzf#vim#with_preview(spec), a:fullscreen)
endfunction

command! -nargs=* -bang RG call RipgrepFzf(<q-args>, <bang>0)

" Rg current word
nnoremap <silent> <Leader>rg :Rg <C-R><C-W><CR>
nnoremap <leader>o :Files!<cr>
nnoremap <leader>go :GF!?<cr>
nnoremap <leader>f :Rg!<cr>
nnoremap <leader>a :Ag<cr>
nnoremap <leader>bd :bwipeout<cr>
nnoremap <tab> :Buffers!<cr>
nnoremap <leader>p p<cr>

set grepprg=rg\ --vimgrep\ --smart-case

" Save and run the current python file in a terminal split.
nnoremap <silent> <F5> :update<bar>execute 'botright vsplit<bar>terminal python3 ' . shellescape(expand('%'))<CR>

function! TodoComplete()
    let l:line = shellescape(getline('.'))
    let l:now = shellescape(strftime("%F%T"))
    let l:append_cmd = printf("echo %s %s >> /projects/todo/completed.txt", l:now, l:line)
    let l:output = system(l:append_cmd)
    execute ".d_"
    echom l:output
endfunction

function! TodoMove(to)
    execute 'normal dd'
    execute 'normal /# ' . a:to . "\<CR>"
    execute 'normal }p'
endfunction

function! TodoMoveNext()
    execute 'normal dd'
    execute 'normal /^# ' . "\<CR>"
    execute 'normal }p'
endfunction

function! TodoMovePrev()
    execute 'normal dd'
    execute 'normal ?^# ' . "\<CR>n"
    execute 'normal }p'
endfunction

augroup Todo
    autocmd! Todo
    autocmd FileType text nnoremap <buffer> <leader>cc :call TodoComplete()<CR>
    autocmd FileType text nnoremap <buffer> <leader>cw :call TodoMove('Week')<CR>
    autocmd FileType text nnoremap <buffer> <leader>cm :call TodoMove('Month')<CR>
    autocmd FileType text nnoremap <buffer> <leader>cy :call TodoMove('Year')<CR>
    autocmd FileType text nnoremap <buffer> <leader>cb :call TodoMove('Backlog')<CR>
    autocmd FileType text nnoremap <buffer> <leader>ca :call TodoMove('Archived')<CR>
    autocmd FileType text nnoremap <buffer> <leader>c} :call TodoMoveNext()<CR>
    autocmd FileType text nnoremap <buffer> <leader>c{ :call TodoMovePrev()<CR>
augroup END

" Save current view settings on a per-window, per-buffer basis.
function! AutoSaveWinView()
    if !exists("w:SavedBufView")
        let w:SavedBufView = {}
    endif
    let w:SavedBufView[bufnr("%")] = winsaveview()
endfunction

" Restore current view settings.
function! AutoRestoreWinView()
    let buf = bufnr("%")
    if exists("w:SavedBufView") && has_key(w:SavedBufView, buf)
        let v = winsaveview()
        let atStartOfFile = v.lnum == 1 && v.col == 0
        if atStartOfFile && !&diff
            call winrestview(w:SavedBufView[buf])
        endif
        unlet w:SavedBufView[buf]
    endif
endfunction

" When switching buffers, preserve window view.
augroup preserve_win_view
    autocmd!
    autocmd BufLeave * call AutoSaveWinView()
    autocmd BufEnter * call AutoRestoreWinView()
augroup END

function! s:editHtmlClass()
    try
        exe "normal! vato\<esc>vi>\<esc>/\\%Vclass=\<cr>2f\"i \<esc>l"
        startinsert
    catch
        exe "normal! a class=\"\"\<esc>"
        startinsert
    endtry
endfunction

command! EditHtmlClass call s:editHtmlClass()
nnoremap <leader>cc :EditHtmlClass<CR>

" vim-python-magic
" nnoremap <leader>ii :PyImportAll<CR>
" nnoremap <leader>il :PyImportLocal<CR>
" nnoremap <leader>iv :PyImportVenv<CR>
" nnoremap <leader>tv :PyTagsVenv<CR>
" nnoremap <leader>tg :PyTagsGenerate<CR>

command! RupeeSymbol execute "normal! i" . "₹" . "\<esc>"

"nnoremap <leader>/ :BLines<cr>

" install vim-plug if not already there
if empty(glob('~/.local/share/nvim/site/autoload/plug.vim'))
  silent !curl -fLo ~/.local/share/nvim/site/autoload/plug.vim --create-dirs
    \ https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim
  augroup install_vim_plug
      autocmd!
      autocmd VimEnter * PlugInstall --sync | source $MYVIMRC
  augroup END
endif

call plug#begin('~/.local/share/nvim/plugged')
" Plug '~/projects/vim-python-magic'
let g:genox_root_dir = '~/projects/oxal.org'
let g:genox_blog_dir = '~/projects/oxal.org/src/blog'
if isdirectory(expand('~/Dropbox/Projects/vim-genox'))
  Plug '~/Dropbox/Projects/vim-genox'
endif
Plug 'psliwka/vim-smoothie' " smoother CTRL+D/CTRL+U
Plug 'kana/vim-textobj-user'
Plug 'beloglazov/vim-textobj-quotes'
Plug 'axelf4/vim-strip-trailing-whitespace'
Plug 'tpope/vim-eunuch'
Plug 'tpope/vim-repeat'
Plug 'tpope/vim-surround'
Plug 'tpope/vim-fugitive'
nnoremap <leader>gg :Git<CR>
Plug 'airblade/vim-gitgutter'
Plug 'justinmk/vim-gtfo'
" Plug 'danilo-augusto/vim-afterglow'
Plug 'tomasiser/vim-code-dark'
" Vim half of fzf; the fzf binary itself comes from Homebrew.
Plug 'junegunn/fzf'
Plug 'junegunn/fzf.vim'
Plug 'junegunn/limelight.vim'
Plug 'junegunn/goyo.vim'
augroup goyo_limelight
  autocmd!
  autocmd User GoyoEnter Limelight
  autocmd User GoyoLeave Limelight!
augroup END
Plug 'mattn/emmet-vim'
let g:user_emmet_settings = {
    \ 'javascriptreact': {'extends': 'html', 'filters': 'html'}
\ }

Plug 'easymotion/vim-easymotion'
let g:EasyMotion_smartcase = 1
let g:EasyMotion_do_mapping = 0 " Disable default mappings
" vmap s <Plug>(easymotion-overwin-f)
" nmap s <Plug>(easymotion-overwin-f2)
nmap s <Plug>(easymotion-bd-w)
nmap S <Plug>(easymotion-bd-e)
nmap <leader>s <Plug>(easymotion-jumptoanywhere)
nmap <leader>w <Plug>(easymotion-bd-w)
vmap <leader>w <Plug>(easymotion-bd-w)
nmap <leader>j <Plug>(easymotion-j)
nmap <leader>k <Plug>(easymotion-k)

Plug 'luochen1990/rainbow'
let g:rainbow_active = 1 "set to 0 if you want to enable it later via :RainbowToggle
Plug 'tpope/vim-fireplace'
Plug 'bhurlow/vim-parinfer'
"Plug 'venantius/vim-cljfmt'

"Plug 'guns/vim-sexp'
"Plug 'tpope/vim-sexp-mappings-for-regular-people'
Plug 'neovim/nvim-lspconfig'
Plug 'stevearc/conform.nvim'
call plug#end()

" silent! so a fresh machine without plugins installed (:PlugInstall) still starts cleanly
silent! colorscheme codedark
set termguicolors
hi Visual guibg=#345456
hi Normal guibg=#000000
hi SignColumn guibg=#000000
hi LineNr guibg=#000000
hi EndOfBuffer guibg=#000000
hi IncSearch guibg=yellow ctermbg=green term=underline
hi DiffAdd        ctermbg=237 guibg=#373D29
hi DiffChange     ctermbg=52 guibg=#345456
hi DiffDelete     ctermfg=12 ctermbg=52 guifg=Blue guibg=#4f0a0a
hi DiffText       ctermbg=52 guibg=#005500
hi GitGutterAdd    guifg=#009900 guibg=#000000 ctermfg=2 ctermbg=234
hi GitGutterChange guifg=#bbbb00 guibg=#000000 ctermfg=3 ctermbg=234
hi GitGutterDelete guifg=#ff2222 guibg=#000000 ctermfg=1 ctermbg=234

set fillchars=diff:\ ,fold:\ ,
set diffopt+=vertical,iwhite


" LSP (built-in client; per-server defaults come from nvim-lspconfig)
set signcolumn=number

" Navigate and confirm the completion menu.
inoremap <expr> <Tab> pumvisible() ? "\<C-n>" : "\<Tab>"
inoremap <expr> <S-Tab> pumvisible() ? "\<C-p>" : "\<C-h>"
inoremap <expr> <CR> complete_info(['selected']).selected != -1 ? "\<C-y>" : "\<C-g>u\<CR>"

" Built-in maps: K hover, grn rename, gra code action, grr references,
" gri implementation, gO symbols, [d ]d diagnostics, <C-s> signature help (insert).
lua << EOF
vim.lsp.config('html', { filetypes = { 'html', 'htmldjango' } })
vim.lsp.enable({
  'pyright', 'ruff', 'tsc', 'eslint', 'html', 'cssls', 'jsonls', 'tailwindcss',
  'clojure_lsp', 'gopls', 'golangci_lint_ls',
})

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

vim.api.nvim_create_autocmd('LspAttach', {
  group = vim.api.nvim_create_augroup('lsp_attach', { clear = true }),
  callback = function(args)
    local client = assert(vim.lsp.get_client_by_id(args.data.client_id))
    local bufnr = args.buf
    local map = function(lhs, rhs)
      vim.keymap.set('n', lhs, rhs, { buffer = bufnr })
    end
    map('gd', vim.lsp.buf.definition)
    map('gy', vim.lsp.buf.type_definition)
    map('<leader>rn', vim.lsp.buf.rename)
    map('<leader>ac', vim.lsp.buf.code_action)

    -- Leave hover to pyright; ruff's hover only documents noqa codes.
    if client.name == 'ruff' then
      client.server_capabilities.hoverProvider = false
    end

    if client:supports_method('textDocument/completion') then
      vim.lsp.completion.enable(true, client.id, bufnr, { autotrigger = true })
    end

    -- Highlight the symbol and its references when holding the cursor.
    if client:supports_method('textDocument/documentHighlight') then
      local group = vim.api.nvim_create_augroup('lsp_highlight_' .. bufnr, { clear = true })
      vim.api.nvim_create_autocmd('CursorHold', { group = group, buffer = bufnr, callback = vim.lsp.buf.document_highlight })
      vim.api.nvim_create_autocmd('CursorMoved', { group = group, buffer = bufnr, callback = vim.lsp.buf.clear_references })
    end
  end,
})

vim.api.nvim_create_autocmd('TextYankPost', {
  group = vim.api.nvim_create_augroup('yank_highlight', { clear = true }),
  callback = function() vim.hl.on_yank() end,
})
EOF

" Format the current buffer (conform, falling back to the language server).
command! -nargs=0 Format lua require('conform').format({ lsp_format = 'fallback' })

" Organize imports of the current buffer.
command! -nargs=0 OR lua vim.lsp.buf.code_action({ context = { only = { 'source.organizeImports' } }, apply = true })
