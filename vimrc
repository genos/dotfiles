"Security exploits?
set nomodeline
set modelines=0

"Plugin time: https://github.com/junegunn/vim-plug
if empty(glob('~/.vim/autoload/plug.vim'))
  silent !curl -fLo ~/.vim/autoload/plug.vim --create-dirs
    \ https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim
  autocmd VimEnter * PlugInstall --sync | source $MYVIMRC
endif
call plug#begin('~/.vim/plugged')
Plug 'dense-analysis/ale'
Plug 'eraserhd/parinfer-rust', {'do': 'cargo build --release'}
Plug 'ervandew/supertab'
Plug 'freitass/todo.txt-vim'
Plug 'godlygeek/tabular'
Plug 'joom/latex-unicoder.vim'
Plug 'junegunn/fzf', {'do': {-> fzf#install()}}
Plug 'junegunn/fzf.vim'
Plug 'sheerun/vim-polyglot'
Plug 'tomasr/molokai'
Plug 'tpope/vim-commentary'
Plug 'tpope/vim-repeat'
Plug 'tpope/vim-sensible'
Plug 'tpope/vim-surround'
call plug#end()

"Turn off some optional things
let g:loaded_node_provider = 0
let g:loaded_ruby_provider = 0
let g:loaded_perl_provider = 0
let g:loaded_python3_provider = 0

"Update when changed elsewhere
set autoread
let &t_fe = "\<Esc>[?1004h"
let &t_fd = "\<Esc>[?1004l"
autocmd FocusGained,BufEnter * checktime

"Explicitly set clipboard (speeds things up by skipping system call)
let g:clipboard = { 'name': 'pbcopy',
                  \ 'copy': { '+': 'pbcopy', '*': 'pbcopy' },
                  \ 'paste': {'+': 'pbpaste', '*': 'pbpaste' },
                  \ 'cache_enabled': 0, }

"Colors & highlighting
if exists('+termguicolors')  " ViM-Classic in tmux
  let &t_8f = "\<Esc>[38;2;%lu;%lu;%lum"
  let &t_8b = "\<Esc>[48;2;%lu;%lu;%lum"
  set termguicolors
endif
colorscheme molokai

"Various settings
set enc=utf-8                  " Set encoding to utf-8
set nowrap                     " Don't wrap text
set showmatch                  " Show matching parenthesis, etc.
set expandtab                  " Insert spaces instead of tabs
set number                     " Line numbers
set hlsearch                   " Highlight search match(es)
set ignorecase                 " Ignore case in searching (unless specified)
set smartcase                  " Ignore case in searching (unless specified)
set ttyfast                    " Decently fast, since we've got a modern computer
set wildmode=longest,full      " Tab-complete commands etc.
set mouse=a                    " Use the mouse!?
set clipboard=unnamed          " Allow vim access to system clipboard
set completeopt+=noinsert      " Don't insert any text until selected
set autoread                   " Automatically read files changed outside of vim
let mapleader = ","            " Following the leader
autocmd FocusLost * :wa        " Save on losing focus, in case we tab away

"Perl/Python regexes instead of Vim's
nnoremap / /\v
vnoremap / /\v
"Quickly get out of searches
nnoremap <leader><space> :noh<cr>
"Jump screenlines, not lines of text
nnoremap j gj
nnoremap k gk

"fzf speedily
nnoremap <Leader>f :Files<CR>
nnoremap <Leader>g :GFiles<CR>
nnoremap <Leader>b :Buffers<CR>
nnoremap <Leader>r :Rg<CR>

"ALE gutter: always on, but don't highlight it
set signcolumn=yes
highlight clear SignColumn
"ALE linters & fixers
let g:ale_linters = {
                    \ 'elm': ['elm_ls'],
                    \ 'haskell': ['hlint', 'hls'],
                    \ 'javascript': ['biome'],
                    \ 'javascriptreact': ['biome'],
                    \ 'ocaml': ['ocamllsp'],
                    \ 'python': ['ruff', 'ty'],
                    \ 'rust': ['analyzer'],
                    \ 'typescript': ['tsserver'],
                    \ 'typescriptreact': ['tsserver'],
                    \ 'zig': ['zls'],
                    \}
let g:ale_fixers = { '*': ['remove_trailing_lines', 'trim_whitespace'],
                   \ 'elm': ['elm-format'],
                   \ 'haskell': ['ormolu'],
                   \ 'javascript': ['biome'],
                   \ 'javascriptreact': ['biome'],
                   \ 'nix': ['alejandra'],
                   \ 'ocaml': ['ocamlformat'],
                   \ 'python': ['ruff', 'ruff_format'],
                   \ 'rust': ['rustfmt'],
                   \ 'typescript': ['biome'],
                   \ 'typescriptreact': ['biome'],
                   \ 'zig': ['zigfmt'],
                   \}
let g:ale_haskell_ormolu_options = '--stdin-input-file %s'
"ALE rust format edition
let g:ale_rust_rustfmt_options = '--edition 2024'
"ALE use uv virtualenvs
let g:ale_python_auto_uv = 1
"ALE autocomplete
let g:ale_completion_enabled = 1
"hover info
nnoremap K :ALEHover<CR>
let g:ale_floating_preview = 1
"go to definitions
nnoremap <leader>d :ALEGoToDefinition<CR>
nnoremap <leader>t :ALEGoToTypeDefinition<CR>
"go to next/previous ALE error
nmap <silent> <C-k> <Plug>(ale_previous_wrap)
nmap <silent> <C-j> <Plug>(ale_next_wrap)
"run ALEFix
nmap <silent> <C-h> <Plug>(ale_fix)
