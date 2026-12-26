" =============================================================================
"  VIMSPIRE  ·  ~/.vimrc
"  Your editor, engineered.
"
"  Vim 8.2+ (9.0+ recommended) on Linux, WSL or macOS. Native Windows is not
"  supported: this file stops early with a message (run Vim inside WSL).
"  Optional tools are detected, never required: each feature is wired only
"  when its tool exists.
"
"  Sections (each has a banner)
"    0  Flags and first hook      defaults you can override in ~/.vim/local/
"    1  Core                      reporting, keymap registry, which-key tree
"    2  Environment               platform, tools, clipboard, theme, databases
"    3  Options                   Vim's own settings
"    4  Behaviour                 helpers and editor autocommands
"    5  Plugin settings           read on load, so they precede plug#end()
"    6  Plugins                   vim-plug, grouped by domain
"    7  Filetypes                 indent and format rules, as data
"    8  Appearance                colourscheme and statusline
"    9  Language intelligence     coc.nvim: completion, LSP, snippets
"   10  Keymaps                   every binding, declared once
"   11  Commands and runners      :Vimspire, F5-F8, legacy aliases
"   12  Hooks and timing          second hook: ~/.vim/local/after.vim
"
"  Principles
"    Declarative    runners, indents, themes and plugins are data tables
"    One registry   a mapping is declared once and feeds which-key, the
"                   :Vimspire keys sheet, and duplicate detection
"    Gated          no tool, no wiring; nothing errors on a bare machine
"    Quiet          problems are recorded and shown by :Vimspire doctor
"    Idempotent     re-sourcing is safe (<leader>vr); augroups reset
"    Hooks          machine-specific code lives in ~/.vim/local/
"
"  First run:  vim  ->  :PlugInstall  ->  restart  ->  :Vimspire doctor
" =============================================================================

" Native Windows reads _vimrc and vimfiles, and its clipboard fallback needs sh.
" This configuration is not adapted for it, so stop here with a message.
if has('win32')
  echohl WarningMsg
  echom '[vimspire] native Windows is not supported: run Vim inside WSL'
  echohl None
  finish
endif

" =============================================================================
" 0. FLAGS AND FIRST HOOK
" =============================================================================
set nocompatible
if has('vim_starting')
  set encoding=utf-8
endif
scriptencoding utf-8

let s:boot    = reltime()
let s:version = '2.0.0'
let s:home    = expand('~/.vim')

let mapleader      = ' '
let maplocalleader = ','

" Platform, detected once. before.vim and section 2 both read g:vimspire_os.
function! s:DetectOs() abort
  if has('mac') || has('macunix')
    return 'macos'
  endif
  if has('wsl') || (filereadable('/proc/version')
    \ && get(readfile('/proc/version', '', 1), 0, '') =~? 'microsoft')
    return 'wsl'
  endif
  return has('unix') ? 'linux' : 'other'
endfunction
let g:vimspire_os = get(g:, 'vimspire_os', s:DetectOs())

" Hook 1 of 2. Runs before any default is read, so it can override the flags below.
if filereadable(s:home . '/local/before.vim')
  execute 'source ' . fnameescape(s:home . '/local/before.vim')
endif

" Flags. A value already set (by the hook above, or by the environment) is kept.
call extend(g:, {
  \ 'vimspire_theme':            empty($VIMSPIRE_THEME) ? 'catppuccin_mocha' : $VIMSPIRE_THEME,
  \ 'vimspire_nerd_font':        1,
  \ 'vimspire_ale':              0,
  \ 'vimspire_debug':            0,
  \ 'vimspire_session_autoload': 0,
  \ 'vimspire_format_on_save':   0,
  \ 'vimspire_strip_whitespace': 1,
  \ 'vimspire_clipboard':        'auto',
  \ 'vimspire_tmux_rename':      1,
  \ 'vimspire_ctags':            'ctags',
  \ 'vimspire_big_file':         500 * 1024,
  \ 'vimspire_huge_file':        10 * 1024 * 1024,
  \ 'vimspire_root_markers':     ['.git', '.hg', '.svn', 'package.json', 'Cargo.toml',
  \                               'go.mod', 'pyproject.toml', 'Makefile', 'build.gradle', 'build.zig'],
  \ 'vimspire_runners':          {},
  \ }, 'keep')


" =============================================================================
" 1. CORE
" =============================================================================

" --- Reporting: quiet at startup, shown by :Vimspire doctor ----------------
let s:issues = []

function! s:Report(level, msg) abort
  call add(s:issues, toupper(a:level) . '  ' . a:msg)
endfunction

function! s:Notify(msg, hl) abort
  execute 'echohl ' . a:hl
  echom '[vimspire] ' . a:msg
  echohl None
endfunction

" --- Keymap registry -------------------------------------------------------
" Every binding goes through s:Map or s:Leader. From that one declaration the
" registry derives the which-key labels, the :Vimspire keys sheet, and a
" warning whenever the same key is declared twice. The registry sees only the
" bindings in this file: plugin mappings and after.vim are not checked.
let s:bindings = []    " [modes, lhs, desc] in declaration order
let s:bound    = {}    " 'n <lhs>' -> desc, for duplicate detection

" s:Map('nx', 'j', 'gj', 'down')
" Options: silent (default 1), buffer (default 0), expr (default 0).
" An rhs that calls a script function must use <SID>Name(), never s:Name().
function! s:Map(modes, lhs, rhs, desc, ...) abort
  let l:opts  = a:0 ? a:1 : {}
  let l:flags = get(l:opts, 'silent', 1) ? '<silent> ' : ''
  if get(l:opts, 'buffer', 0) | let l:flags .= '<buffer> ' | endif
  if get(l:opts, 'expr', 0)   | let l:flags .= '<expr> '   | endif
  for l:mode in split(a:modes, '\zs')
    let l:key = l:mode . ' ' . a:lhs
    if has_key(s:bound, l:key)
      call s:Report('warn', 'key ' . l:key . ' is declared twice (first: ' . s:bound[l:key] . ')')
    endif
    let s:bound[l:key] = a:desc
    let l:remap = a:rhs =~# '^<Plug>'
    execute l:mode . (l:remap ? 'map ' : 'noremap ') . l:flags . a:lhs . ' ' . a:rhs
  endfor
  call add(s:bindings, [a:modes, a:lhs, a:desc])
endfunction

" --- which-key tree: built by the same calls, so it cannot drift -----------
let g:which_key_map = {}

" Store a value at a key path such as 'ff'. Dicts merge, so a group's name and
" its children can be declared in either order.
function! s:WKSet(keys, value) abort
  let l:path = split(a:keys, '\zs')
  let l:node = g:which_key_map
  for l:k in l:path[:-2]
    if type(get(l:node, l:k)) != v:t_dict
      let l:node[l:k] = {}
    endif
    let l:node = l:node[l:k]
  endfor
  let l:last = l:path[-1]
  if type(a:value) == v:t_dict && type(get(l:node, l:last)) == v:t_dict
    call extend(l:node[l:last], a:value)
  else
    let l:node[l:last] = a:value
  endif
endfunction

" Name a leader group, shown as "+name" in which-key
function! s:Group(keys, name) abort
  call s:WKSet(a:keys, {'name': a:name})
endfunction

" Bind <leader>{keys} and label it in one call
function! s:Leader(keys, rhs, desc, ...) abort
  call s:Map('n', '<leader>' . a:keys, a:rhs, a:desc, a:0 ? a:1 : {})
  call s:WKSet(a:keys, a:desc)
endfunction

" --- Scratch buffer for reports (info, doctor, keys) ----------------------
function! s:Scratch(name, lines) abort
  botright new
  setlocal buftype=nofile bufhidden=wipe nobuflisted noswapfile nowrap
  silent! execute 'file ' . fnameescape(a:name)
  call setline(1, a:lines)
  setlocal nomodifiable readonly
  nnoremap <buffer> <silent> q :close<CR>
endfunction


" =============================================================================
" 2. ENVIRONMENT
" Detected once at startup. Nothing is installed or required here.
" =============================================================================

" Platform comes from section 0, so it is detected only once.
let s:platform = g:vimspire_os
let s:is_mac   = s:platform ==# 'macos'
" $WAYLAND_DISPLAY alone is not a display here: Vim's + register uses X11 only,
" so a Wayland-only session must fall through to a tool such as wl-copy.
let s:has_display = !empty($DISPLAY) || s:is_mac
let s:has_tmux    = !empty($TMUX)

" Tools that gate whole features
let s:want_node = executable('node')    " coc.nvim and markdown preview run on Node
let s:want_coc  = s:want_node
let s:want_go   = executable('go')
let s:coc_installed = isdirectory(s:home . '/plugged/coc.nvim')

" ctags: only Universal Ctags understands the flags gutentags passes
let s:ctags           = get(g:, 'vimspire_ctags', 'ctags')
let s:universal_ctags = executable(s:ctags) && system(shellescape(s:ctags) . ' --version') =~# 'Universal Ctags'

" --- Clipboard -------------------------------------------------------------
" Mirror providers, tried in order. Vim with a display uses its own + register
" instead; these cover WSL, macOS without +clipboard, Wayland and X11.
let s:clip_providers = [
  \ {'name': 'wsl',     'copy': 'clip.exe',                      'paste': 'powershell.exe -NoProfile -Command Get-Clipboard'},
  \ {'name': 'macos',   'copy': 'pbcopy',                        'paste': 'pbpaste'},
  \ {'name': 'wayland', 'copy': 'wl-copy',                       'paste': 'wl-paste --no-newline'},
  \ {'name': 'x11',     'copy': 'xclip -selection clipboard -i', 'paste': 'xclip -selection clipboard -o'},
  \ {'name': 'x11',     'copy': 'xsel --clipboard --input',      'paste': 'xsel --clipboard --output'},
  \ ]

" system : Vim's + and * registers reach the desktop clipboard
" mirror : yanks are piped to an external tool, and pastes read from it
" none   : headless (plain SSH, bare TTY); yanks stay inside Vim
function! s:DetectClipboard() abort
  let l:pref = get(g:, 'vimspire_clipboard', 'auto')
  if l:pref ==# 'none'
    return {'mode': 'none', 'provider': {}}
  endif
  if l:pref !=# 'mirror' && has('clipboard') && s:has_display
    return {'mode': 'system', 'provider': {}}
  endif
  for l:p in s:clip_providers
    if !executable(split(l:p['copy'])[0])
      continue
    endif
    " A tool is used only in the session it talks to: X11 tools need $DISPLAY and
    " Wayland tools need $WAYLAND_DISPLAY, so wl-copy is never picked on plain X11.
    if (l:p['name'] ==# 'x11' && empty($DISPLAY)) || (l:p['name'] ==# 'wayland' && empty($WAYLAND_DISPLAY))
      continue
    endif
    return {'mode': 'mirror', 'provider': l:p}
  endfor
  return {'mode': 'none', 'provider': {}}
endfunction

let s:clip = s:DetectClipboard()

" --- Themes: keyed by colourscheme name ------------------------------------
let s:themes = {
  \ 'catppuccin_mocha':     {'background': 'dark',  'lightline': 'catppuccin_mocha'},
  \ 'catppuccin_macchiato': {'background': 'dark',  'lightline': 'catppuccin_macchiato'},
  \ 'catppuccin_frappe':    {'background': 'dark',  'lightline': 'catppuccin_frappe'},
  \ 'catppuccin_latte':     {'background': 'light', 'lightline': 'catppuccin_latte'},
  \ 'gruvbox':              {'background': 'dark',  'lightline': 'gruvbox'},
  \ 'onedark':              {'background': 'dark',  'lightline': 'one'},
  \ 'default':              {'background': 'dark',  'lightline': 'default'},
  \ }

let s:theme_name = has_key(s:themes, g:vimspire_theme) ? g:vimspire_theme : 'default'
let s:theme      = s:themes[s:theme_name]
if s:theme_name !=# g:vimspire_theme
  call s:Report('warn', 'unknown theme "' . g:vimspire_theme . '", using default')
endif

" --- Databases: every DATABASE_<NAME>_URL in the environment becomes an entry
" DATABASE_URL becomes 'default'. Nothing is hard-coded.
function! s:DiscoverDatabases() abort
  let l:dbs = []
  if !exists('*environ')
    return l:dbs
  endif
  let l:env = environ()
  if !empty(get(l:env, 'DATABASE_URL', ''))
    call add(l:dbs, {'name': 'default', 'url': l:env['DATABASE_URL']})
  endif
  for l:key in sort(keys(l:env))
    let l:m = matchlist(l:key, '\v^DATABASE_(.+)_URL$')
    if !empty(l:m) && !empty(l:env[l:key])
      call add(l:dbs, {'name': tolower(l:m[1]), 'url': l:env[l:key]})
    endif
  endfor
  return l:dbs
endfunction

" --- Report what is missing. Shown by :Vimspire doctor, never at startup ---
function! s:ReportEnvironment() abort
  if isdirectory(s:home . '/local/os')
    call s:Report('warn', '~/.vim/local/os/ is no longer read: move its settings into before.vim')
  endif
  if !s:want_node
    call s:Report('warn', 'node not found: LSP (coc.nvim) and markdown preview are off')
  endif
  if executable(s:ctags) && !s:universal_ctags
    call s:Report('warn', 'ctags is not Universal Ctags: tag generation is off')
  elseif !executable(s:ctags)
    call s:Report('info', 'ctags not found: Tagbar and tag generation are off')
  endif
  for l:tool in [['git', 'fugitive, gitgutter and :Git need it'],
    \            ['rg', 'fast grep and :Rg fall back to plain grep'],
    \            ['fzf', 'fzf.vim pickers are unavailable']]
    if !executable(l:tool[0])
      call s:Report('warn', l:tool[0] . ' not found: ' . l:tool[1])
    endif
  endfor
  let l:want = get(g:, 'vimspire_clipboard', 'auto')
  if s:clip['mode'] ==# 'none'
    if l:want ==# 'mirror'
      call s:Report('warn', "clipboard is 'mirror' but no clipboard tool was found: yanks stay inside Vim")
    elseif !empty($WAYLAND_DISPLAY) && empty($DISPLAY) && l:want !=# 'none'
      call s:Report('warn', 'Wayland session with no wl-copy: yanks stay inside Vim. Install wl-clipboard.')
    else
      call s:Report('info', 'no clipboard: yanks stay inside Vim')
    endif
  elseif s:clip['mode'] ==# 'mirror' && s:clip['provider']['name'] ==# 'wsl'
    call s:Report('info', "WSL paste runs PowerShell and is slow; copy is fast. Under WSLg, remove 'mirror' from before.vim to use Vim's own register.")
  endif
endfunction
call s:ReportEnvironment()


" =============================================================================
" 3. OPTIONS
" =============================================================================

" Responsiveness
set timeoutlen=500 ttimeoutlen=10 updatetime=250
set mouse=a
if has('mouse_sgr')
  set ttymouse=sgr
endif
if exists('+smoothscroll')
  set smoothscroll
endif
if has('termguicolors') && $COLORTERM =~# 'truecolor\|24bit'
  set termguicolors
endif

" Editing
set backspace=indent,eol,start
set nrformats-=octal virtualedit=block nojoinspaces
set autoread hidden history=5000 undolevels=2000 undoreload=10000
set completeopt=menuone,noselect
" Indentation fallback. vim-sleuth and .editorconfig override it when they know better.
set autoindent expandtab tabstop=4 softtabstop=4 shiftwidth=4 shiftround smarttab

" Interface
set number relativenumber cursorline
set signcolumn=yes laststatus=2 showtabline=2 noshowmode
set scrolloff=8 sidescrolloff=5 pumheight=14
set showcmd ruler showmatch matchtime=2 display+=lastline
set shortmess+=acIT
set list listchars=tab:▸\ ,trail:·,extends:→,precedes:←,nbsp:⦸
set fillchars=vert:│,fold:─
set synmaxcol=300
set splitbelow splitright switchbuf=useopen,usetab
set spelllang=en_us

" Search and completion
set incsearch hlsearch ignorecase smartcase wrapscan
set wildmenu wildmode=longest:full,full
set wildignore+=*.o,*.pyc,*.class,*.jar,*.lock,*~,*.DS_Store,*.log
set wildignore+=*/.git/*,*/node_modules/*,*/.hg/*,*/.svn/*
if executable('rg')
  set grepprg=rg\ --vimgrep\ --smart-case\ --follow
  set grepformat=%f:%l:%c:%m
endif

" Swap, backup and undo live under ~/.vim, never beside the edited file
function! s:EnsureDirs() abort
  for l:dir in ['swap', 'backup', 'undo', 'tags', 'sessions', 'db_ui']
    call mkdir(s:home . '/' . l:dir, 'p', 448)
  endfor
endfunction
call s:EnsureDirs()

set swapfile nobackup nowritebackup
let &directory = s:home . '/swap//'
let &backupdir = s:home . '/backup//'
if has('persistent_undo')
  set undofile
  let &undodir = s:home . '/undo'
endif
set foldmethod=manual foldlevelstart=99

" Clipboard: Vim's own register only when it reaches the desktop
if s:clip['mode'] ==# 'system' && exists('+unnamedplus')
  set clipboard^=unnamedplus
endif
" =============================================================================
" 4. BEHAVIOUR
" Helpers first, then the autocommands that call them. The buffer-local key
" tables (fern, diff) also live here. The keys sheet in section 11 lists them.
" =============================================================================

" --- Buffers and windows -----------------------------------------------------

" UI buffers, not files. ]b and [b skip them, the file-change check ignores them,
" and they never set a project root.
let s:special_ft = '\v^(fern|floaterm|fugitive|dbui|help|qf|startify|undotree|tagbar|GV)$'

function! s:IsSpecial() abort
  return &buftype !=# '' || &filetype =~# s:special_ft
endfunction

" ]b / [b: step to the next file buffer
function! s:BufferStep(dir) abort
  let l:start = bufnr('%')
  for l:n in range(bufnr('$'))
    execute a:dir > 0 ? 'bnext' : 'bprevious'
    if !s:IsSpecial() || bufnr('%') == l:start
      return
    endif
  endfor
endfunction

" Fern is a sidebar. When it is the last window, quit with it.
function! s:QuitIfOnlyFern() abort
  if winnr('$') == 1 && &filetype ==# 'fern'
    quit
  endif
endfunction

" --- Project root ------------------------------------------------------------

" Walk up from a directory to the nearest root marker. Returns '' if none is found.
function! s:FindRoot(start) abort
  let l:dir = a:start
  while 1
    for l:marker in g:vimspire_root_markers
      if filereadable(l:dir . '/' . l:marker) || isdirectory(l:dir . '/' . l:marker)
        return l:dir
      endif
    endfor
    let l:parent = fnamemodify(l:dir, ':h')
    if l:parent ==# l:dir
      return ''
    endif
    let l:dir = l:parent
  endwhile
endfunction

" lcd to the project root. It is window-local, so each split can sit in its own project.
function! s:ProjectRoot() abort
  if empty(expand('%:p')) || s:IsSpecial()
    return
  endif
  let l:root = s:FindRoot(expand('%:p:h'))
  if !empty(l:root) && l:root !=# getcwd()
    execute 'lcd ' . fnameescape(l:root)
  endif
endfunction

" --- Files on disk -----------------------------------------------------------

" Big files give up the expensive features before they slow the editor down.
" Thresholds are flags: g:vimspire_big_file and g:vimspire_huge_file.
function! s:LargeFileGuard() abort
  let l:size = getfsize(expand('<afile>:p'))
  if l:size < 0
    return
  endif
  if l:size > g:vimspire_big_file
    let b:vimspire_big               = 1
    let b:matchup_matchparen_enabled = 0
    let b:gitgutter_enabled          = 0
    let b:coc_enabled                = 0
  endif
  if l:size > g:vimspire_huge_file
    let b:vimspire_huge = 1
    setlocal noswapfile noundofile undolevels=-1
    setlocal nowrap nocursorline norelativenumber
  endif
endfunction

" context.vim keeps its state per window, not per buffer. A big buffer switches it
" off in its window. A normal buffer shown there later switches it back on, but
" only a window that this function turned off.
function! s:ContextForBuffer() abort
  if get(b:, 'vimspire_big', 0)
    silent! ContextDisableWindow
    let w:vimspire_ctx_off = 1
  elseif get(w:, 'vimspire_ctx_off', 0)
    silent! ContextEnableWindow
    let w:vimspire_ctx_off = 0
  endif
endfunction

augroup VimspireContext
  autocmd!
  autocmd BufWinEnter * call s:ContextForBuffer()
  " context.vim activates at VimEnter and clears window state, so apply again after it
  autocmd VimEnter * ++once call timer_start(0, {-> s:ContextForBuffer()})
augroup END

" context.vim switches per window, not per buffer. A big buffer turns it off in its
" window, and a normal buffer shown there later turns it back on.
function! s:ContextForBuffer() abort
  if get(b:, 'vimspire_big', 0)
    silent! ContextDisableWindow
    let w:vimspire_ctx_off = 1
  elseif get(w:, 'vimspire_ctx_off', 0)
    silent! ContextEnableWindow
    let w:vimspire_ctx_off = 0
  endif
endfunction

augroup VimspireContext
  autocmd!
  autocmd BufWinEnter * call s:ContextForBuffer()
  " context.vim activates at VimEnter and resets window state, so apply again after that
  autocmd VimEnter * ++once call timer_start(0, {-> s:ContextForBuffer()})
augroup END

" Trailing spaces matter in these, so they are left alone
let s:keep_trailing = ['markdown', 'diff', 'gitcommit', 'cobol']

function! s:StripTrailingWhitespace() abort
  if !g:vimspire_strip_whitespace || !&modifiable || get(b:, 'vimspire_huge', 0)
    return
  endif
  if index(s:keep_trailing, &filetype) >= 0
    return
  endif
  let l:view = winsaveview()
  silent! keeppatterns %s/\s\+$//e
  call winrestview(l:view)
endfunction

" Create the parent directory on save, so writing to a new path just works
function! s:MkdirOnSave() abort
  if empty(expand('<afile>'))
    return
  endif
  let l:dir = fnamemodify(expand('<afile>'), ':p:h')
  if !isdirectory(l:dir)
    call mkdir(l:dir, 'p')
  endif
endfunction

" Reopen where you left off, except in commit messages, where it is noise
function! s:RestoreCursor() abort
  if &filetype ==# 'gitcommit' || s:IsSpecial()
    return
  endif
  let l:mark = line("'\"")
  if l:mark >= 1 && l:mark <= line('$')
    execute "normal! g`\""
  endif
endfunction

" Reload from disk when another program changed the file
function! s:Checktime() abort
  if !s:IsSpecial()
    silent! checktime
  endif
endfunction

" Secrets never touch swap, backup or undo files
augroup VimspireSensitive
  autocmd!
  autocmd BufNewFile,BufReadPre .env,.env.*,*.env,*.pem,*.key,*.p12,id_rsa,id_ed25519,*.gpg
    \ setlocal noswapfile nobackup noundofile
augroup END

" --- Clipboard ---------------------------------------------------------------
" 'system' needs nothing more. 'mirror' gives Vim a provider built from the
" detected tool, so + and * are real registers on WSL, macOS, and Wayland or X11
" without a display. Commands run through sh so the paste side can strip the
" carriage returns that Windows adds to clipboard text.
if s:clip['mode'] ==# 'mirror'
  let s:provider  = s:clip['provider']
  let s:copy_cmd  = ['sh', '-c', s:provider['copy']]
  let s:paste_cmd = ['sh', '-c', s:provider['paste'] . ' | tr -d "\r"']
  let g:clipboard = {
    \ 'name':          s:provider['name'],
    \ 'copy':          {'+': s:copy_cmd, '*': s:copy_cmd},
    \ 'paste':         {'+': s:paste_cmd, '*': s:paste_cmd},
    \ 'cache_enabled': 0,
    \ }
  set clipboard^=unnamedplus
endif

" --- tmux --------------------------------------------------------------------

" Name the window after the file in it. Automatic naming comes back on exit.
function! s:TmuxRename() abort
  if s:IsSpecial() || empty(expand('%:t'))
    return
  endif
  call job_start(['tmux', 'rename-window', expand('%:t')])
endfunction

if s:has_tmux && has('job') && executable('tmux') && g:vimspire_tmux_rename
  augroup VimspireTmux
    autocmd!
    autocmd BufEnter * call s:TmuxRename()
    autocmd VimLeave * call system('tmux set-option -w automatic-rename on')
  augroup END
endif

" --- Buffer-local keys -------------------------------------------------------
" Applied per buffer and never through s:Map, so opening many fern windows
" does not trigger duplicate-key warnings. Fourth field: a tool the key needs.
let s:fern_keys = [
  \ ['<CR>',  '<Plug>(fern-action-open-or-expand)', 'open or expand'],
  \ ['l',     '<Plug>(fern-action-open-or-expand)', 'open or expand'],
  \ ['h',     '<Plug>(fern-action-collapse)',       'collapse'],
  \ ['s',     '<Plug>(fern-action-open:split)',     'open in split'],
  \ ['v',     '<Plug>(fern-action-open:vsplit)',    'open in vsplit'],
  \ ['I',     '<Plug>(fern-action-hidden-toggle)',  'toggle hidden files'],
  \ ['R',     '<Plug>(fern-action-reload)',         'reload'],
  \ ['ma',    '<Plug>(fern-action-new-path)',       'new file or directory'],
  \ ['md',    '<Plug>(fern-action-remove)',         'delete'],
  \ ['mc',    '<Plug>(fern-action-copy)',           'copy'],
  \ ['mm',    '<Plug>(fern-action-move)',           'move'],
  \ ['mr',    '<Plug>(fern-action-rename)',         'rename'],
  \ ['<C-f>', '<Plug>(fern-mapping-fzf-select)',    'fzf picker', 'fzf'],
  \ ]

function! s:FernMappings() abort
  for l:item in s:fern_keys
    if len(l:item) > 3 && !executable(l:item[3])
      continue
    endif
    execute 'nmap <buffer><silent> ' . l:item[0] . ' ' . l:item[1]
  endfor
endfunction

let s:diff_keys = [
  \ ['<leader>dg', ':diffget<CR>', 'take hunk from the other side'],
  \ ['<leader>dp', ':diffput<CR>', 'put hunk to the other side'],
  \ ]

" Live only while the buffer is in diff mode
function! s:DiffKeys(on) abort
  for l:item in s:diff_keys
    if a:on
      execute 'nnoremap <buffer><silent> ' . l:item[0] . ' ' . l:item[1]
    else
      silent! execute 'nunmap <buffer> ' . l:item[0]
    endif
  endfor
endfunction

" --- Wiring ------------------------------------------------------------------
augroup VimspireCore
  autocmd!
  autocmd BufReadPre           * call s:LargeFileGuard()
  autocmd BufReadPost          * call s:ProjectRoot()
  autocmd BufReadPost          * call s:RestoreCursor()
  autocmd BufWritePre          * call s:MkdirOnSave()
  autocmd BufWritePre          * call s:StripTrailingWhitespace()
  autocmd FocusGained,BufEnter * call s:Checktime()
  autocmd BufEnter             * ++nested call s:QuitIfOnlyFern()
  autocmd VimResized           * wincmd =
  autocmd TerminalOpen         * setlocal nonumber norelativenumber signcolumn=no
  autocmd FileType fern        call s:FernMappings()
  autocmd OptionSet diff       call s:DiffKeys(v:option_new)
augroup END


" =============================================================================
" 5. PLUGIN SETTINGS
" Plugins read these as they load, so this section comes before plug#end() in
" section 6. Each block is gated on the tool or flag it needs. A missing tool
" means no block, never an error.
" =============================================================================

" --- Statusline and bufferline: lightline ------------------------------------

function! VimspireCocStatus() abort
  return get(g:, 'coc_status', '')
endfunction

let g:lightline = {
  \ 'colorscheme': s:theme.lightline,
  \ 'active': {
  \   'left':  [['mode', 'paste'], ['gitbranch', 'readonly', 'filename', 'modified']],
  \   'right': [['lineinfo'], ['percent'], ['coc_status', 'filetype', 'fileencoding']]
  \ },
  \ 'tabline': {'left': [['buffers']], 'right': [['close']]},
  \ 'component_expand':   {'buffers': 'lightline#bufferline#buffers'},
  \ 'component_type':     {'buffers': 'tabsel'},
  \ 'component_function': {'gitbranch': 'FugitiveHead', 'coc_status': 'VimspireCocStatus'}
  \ }

if g:vimspire_nerd_font
  let g:lightline.separator    = {'left': "\ue0b0", 'right': "\ue0b2"}
  let g:lightline.subseparator = {'left': "\ue0b1", 'right': "\ue0b3"}
else
  let g:lightline.separator    = {'left': '|', 'right': '|'}
  let g:lightline.subseparator = {'left': '|', 'right': '|'}
endif

let g:lightline#bufferline#show_number     = 1
let g:lightline#bufferline#unicode_symbols = 1
let g:lightline#bufferline#enable_devicons = g:vimspire_nerd_font

augroup VimspireStatusline
  autocmd!
  autocmd User CocStatusChange,CocDiagnosticChange silent! call lightline#update()
augroup END

" --- Finder: fzf -------------------------------------------------------------

let g:fzf_layout = {'window': {'width': 0.92, 'height': 0.88, 'border': 'rounded'}}
if executable('bat')
  let g:fzf_preview_window = ['right:50%:hidden', 'ctrl-/']
endif
" The shell's own FZF_DEFAULT_OPTS is kept. Vimspire's defaults come first, so the
" user's values come later and win. The shell value is stored in a global once, so
" :Vimspire reload does not stack the defaults.
if !exists('g:vimspire_fzf_user_opts')
  let g:vimspire_fzf_user_opts = $FZF_DEFAULT_OPTS
endif
let s:fzf_opts = '--layout=reverse --border=rounded --info=inline'
" Catppuccin Mocha palette, so pickers match the editor. Other themes keep fzf's own.
if s:theme_name ==# 'catppuccin_mocha'
  let s:fzf_opts .= ' --color=bg+:#313244,bg:#1e1e2e,spinner:#f5e0dc,hl:#f38ba8'
    \ . ' --color=fg:#cdd6f4,header:#f38ba8,info:#cba6f7,pointer:#f5e0dc'
    \ . ' --color=marker:#f5e0dc,fg+:#cdd6f4,prompt:#cba6f7,hl+:#f38ba8'
endif
let $FZF_DEFAULT_OPTS = s:fzf_opts . (empty(g:vimspire_fzf_user_opts) ? '' : ' ' . g:vimspire_fzf_user_opts)

" --- Files: fern ------------------------------------------------------------

let g:fern#renderer                   = g:vimspire_nerd_font ? 'nerdfont' : 'default'
let g:fern#default_hidden             = 1
let g:fern#default_exclude            = '^\%(\.git\|__pycache__\|node_modules\|\.DS_Store\|\.cache\|dist\|build\)$'
let g:fern_git_status#disable_ignored = 1

" --- Git: gitgutter (keys are bound in section 10) ---------------------------

let g:gitgutter_enabled       = executable('git')
let g:gitgutter_map_keys      = 0
let g:gitgutter_sign_added    = '▎'
let g:gitgutter_sign_modified = '░'
let g:gitgutter_sign_removed  = '▸'

" --- Tags: gutentags (Tagbar reads the same files) ---------------------------
" Only Universal Ctags is wired, because its flags are what gutentags passes.
let s:tag_excludes = ['.git', '.hg', '.svn', 'node_modules', 'bower_components',
  \ 'dist', 'build', 'out', 'target', '__pycache__', '.cache', '*.min.js', '*.min.css']
" Never tagged: data and prose formats
let s:tags_skip = ['json', 'jsonc', 'yaml', 'graphql', 'csv', 'markdown', 'text']

" Language servers coc can use: [binary, coc extension, filetypes]. Section 9
" installs an extension only when its binary is on PATH, and the same check
" decides which filetypes coc handles (see s:CocCovered below).
let s:coc_servers = [
  \ ['clangd',        'coc-clangd',        ['c', 'cpp']],
  \ ['rust-analyzer', 'coc-rust-analyzer', ['rust']],
  \ ['gopls',         'coc-go',            ['go']],
  \ ]

" Filetypes that coc handles, which gutentags leaves untagged. Python, JavaScript
" and TypeScript always count (their extensions come with coc). The others count
" only when their server is installed. Empty unless coc is wired.
function! s:CocCovered() abort
  if !s:want_coc || !s:coc_installed
    return []
  endif
  let l:fts = ['python', 'javascript', 'javascriptreact', 'typescript', 'typescriptreact']
  for [l:bin, l:ext, l:langs] in s:coc_servers
    if executable(l:bin)
      call extend(l:fts, l:langs)
    endif
  endfor
  return l:fts
endfunction

let g:gutentags_enabled                   = s:universal_ctags
let g:gutentags_ctags_executable          = s:ctags
let g:gutentags_cache_dir                 = s:home . '/tags'
let g:gutentags_add_default_project_roots = 0
let g:gutentags_project_root              = g:vimspire_root_markers
let g:gutentags_exclude_filetypes         = s:tags_skip + s:CocCovered()
let g:gutentags_ctags_extra_args          = ['--tag-relative=yes', '--fields=+ailmnS']
  \ + map(copy(s:tag_excludes), '"--exclude=" . v:val')
if executable('rg')
  let g:gutentags_file_list_command = 'rg --files --follow'
endif

" --- Editing aids ------------------------------------------------------------

let g:asterisk#keeppos                   = 1
let g:highlightedyank_highlight_duration = 250
let g:better_escape_shortcut             = ['jk', 'kj']
let g:better_escape_interval             = 200
let g:move_key_modifier                  = 'A'    " vim-move: Alt-j and Alt-k move lines

let g:indent_guides_enable_on_vim_startup = 1
let g:indent_guides_start_level           = 2
let g:indent_guides_guide_size            = 1
let g:indent_guides_auto_colors           = 1
let g:indent_guides_exclude_filetypes     = ['startify', 'help', 'fern', 'dbui', 'json',
  \ 'terminal', 'floaterm', 'qf']

let g:matchup_matchparen_offscreen          = {'method': 'status_manual'}
let g:matchup_matchparen_deferred           = 1
let g:matchup_matchparen_hi_surround_always = 1
let g:matchup_motion_enabled                = 1
let g:matchup_text_obj_enabled              = 1

" context.vim reads these exact names. A misspelt name is ignored without a warning.
let g:context_enabled            = 1
let g:context_max_height         = 5
let g:context_filetype_blacklist = ['fern', 'startify', 'help', 'qf', 'dbui', 'floaterm', 'undotree']
let g:context_buftype_blacklist  = ['terminal']

let g:VM_theme             = 'ocean'
let g:VM_highlight_matches = 'underline'
let g:VM_show_warnings     = 0
let g:VM_maps = {
  \ 'Find Under':         '<C-n>',
  \ 'Find Subword Under': '<C-n>',
  \ 'Select All':         '<M-a>',
  \ 'Skip Region':        '<C-x>'
  \ }

" --- Terminal and tests ------------------------------------------------------

let g:floaterm_width       = 0.88
let g:floaterm_height      = 0.88
let g:floaterm_position    = 'center'
let g:floaterm_wintype     = 'float'
" 'smart' is the named form of the old value 1 (close only after a normal exit).
let g:floaterm_autoclose   = 'smart'
let g:floaterm_borderchars = ['─', '│', '─', '│', '╭', '╮', '╯', '╰']
let g:floaterm_title       = ' terminal ($1/$2) '

let g:test#strategy          = 'floaterm'
let g:test#python#runner     = 'pytest'
let g:test#javascript#runner = 'jest'
let g:test#go#runner         = 'gotest'
let g:test#rust#runner       = 'cargotest'

" --- Databases: every DATABASE_<NAME>_URL becomes a connection (section 2) ---

let g:db_ui_use_nerd_fonts = g:vimspire_nerd_font
let g:db_ui_winwidth       = 40
let g:db_ui_save_location  = s:home . '/db_ui'
let g:dbs                  = s:DiscoverDatabases()

" --- REST: vim-rest-console (responses are pretty-printed when a formatter exists)

let g:vrc_curl_opts = {'--include': '', '--location': '', '--show-error': '', '--silent': ''}
let g:vrc_auto_format_response_patterns = {}
if executable('python3')
  let g:vrc_auto_format_response_patterns.json = 'python3 -m json.tool'
endif
if executable('xmllint')
  let g:vrc_auto_format_response_patterns.xml = 'xmllint --format -'
endif
let g:vrc_output_buffer_name = '__VRC_OUTPUT__'

" --- Markdown ----------------------------------------------------------------

let g:vim_markdown_folding_disabled = 1
let g:vim_markdown_conceal          = 0
let g:vim_markdown_frontmatter      = 1
let g:vim_markdown_fenced_languages = ['python', 'javascript', 'typescript', 'go', 'rust',
  \ 'bash=sh', 'sh', 'vim', 'json', 'yaml', 'html', 'css', 'c', 'cpp', 'zig', 'sql',
  \ 'kotlin', 'ruby', 'lua', 'fortran', 'cobol']
let g:mkdp_auto_close = 1
let g:mkdp_theme      = 'dark'
let g:mkdp_browser    = ''

" --- Languages ---------------------------------------------------------------

" Go: coc-go does navigation, so vim-go's own mappings and gopls stay off
let g:go_def_mapping_enabled    = 0
let g:go_doc_keywordprg_enabled = 0
let g:go_gopls_enabled          = 0
let g:go_fmt_autosave           = 0
let g:go_highlight_types        = 1
let g:go_highlight_fields       = 1
let g:go_highlight_functions    = 1
if executable('goimports')
  let g:go_fmt_command = 'goimports'
endif

let g:rustfmt_autosave = 0

" --- Start screen: vim-startify ----------------------------------------------

let g:startify_session_dir         = s:home . '/sessions'
let g:startify_session_autoload    = g:vimspire_session_autoload
let g:startify_session_persistence = 1
let g:startify_change_to_vcs_root  = 0    " section 4 owns the working directory
let g:startify_fortune_use_unicode = 1
let g:startify_custom_header = [
  \ '  ██╗   ██╗██╗███╗   ███╗',
  \ '  ██║   ██║██║████╗ ████║',
  \ '  ██║   ██║██║██╔████╔██║',
  \ '  ╚██╗ ██╔╝██║██║╚██╔╝██║',
  \ '   ╚████╔╝ ██║██║ ╚═╝ ██║',
  \ '    ╚═══╝  ╚═╝╚═╝     ╚═╝',
  \ '           your editor, engineered.'
  \ ]

" --- ALE (opt-in: let g:vimspire_ale = 1 in ~/.vim/local/before.vim) ---------

if g:vimspire_ale
  let g:ale_sign_error           = '✘'
  let g:ale_sign_warning         = '▲'
  let g:ale_sign_info            = '●'
  let g:ale_echo_msg_format      = '[%linter%] %s [%severity%]'
  let g:ale_lint_on_text_changed = 'never'
  let g:ale_lint_on_insert_leave = 1
  let g:ale_linters_explicit     = 1
  " One formatter per save. coc formats when vimspire_format_on_save is set, ALE otherwise.
  let g:ale_fix_on_save          = !g:vimspire_format_on_save
  " tsserver is left out: coc already runs it
  let g:ale_linters = {
    \ 'python':     ['flake8', 'mypy'],
    \ 'javascript': ['eslint'],
    \ 'typescript': ['eslint'],
    \ 'go':         ['golangci-lint'],
    \ 'rust':       ['cargo']
    \ }
  " Trailing whitespace is left to the built-in strip on save, which keeps markdown,
  " diff, gitcommit and cobol (s:keep_trailing). trim_whitespace here would strip the
  " two trailing spaces that make a Markdown hard line break.
  let g:ale_fixers = {
    \ '*':          ['remove_trailing_lines'],
    \ 'python':     ['black', 'isort'],
    \ 'javascript': ['prettier', 'eslint'],
    \ 'typescript': ['prettier', 'eslint'],
    \ 'go':         ['goimports'],
    \ 'rust':       ['rustfmt']
    \ }
endif
" =============================================================================
" 6. PLUGINS
" Declared as data: [repo, options, gate]. The gate is looked up in s:gates,
" which is built from the tools and flags detected in sections 0 and 2. A
" closed gate means the plugin is never declared: it neither loads nor errors.
" Plugins with a command or a key load on first use ('on' or 'for').
" A change to this table takes effect on the next start: restart Vim.
" :Vimspire reload re-reads the settings but does not load plugins.
" =============================================================================

" Read by vim-tmux-navigator at load time. Its keys are bound in section 10.
let g:tmux_navigator_no_mappings = 1

let s:gates = {
  \ 'always': 1,
  \ 'node':   s:want_node,
  \ 'coc':    s:want_coc,
  \ 'go':     s:want_go,
  \ 'git':    executable('git'),
  \ 'fzf':    executable('fzf'),
  \ 'nerd':   g:vimspire_nerd_font,
  \ 'ctags':  s:universal_ctags,
  \ 'ale':    g:vimspire_ale,
  \ 'debug':  g:vimspire_debug,
  \ }

" --- vim-plug bootstrap ------------------------------------------------------
let s:plug_file = s:home . '/autoload/plug.vim'
let s:first_run = !filereadable(s:plug_file)

" Fetch vim-plug when it is missing. Returns 1 if it is on disk afterwards.
function! s:BootstrapPlug() abort
  if !executable('curl')
    return 0
  endif
  " Pinned to a reviewed commit, not master, so an upstream change cannot arrive unnoticed.
  " Bump the SHA on purpose. The timeouts stop a dead network from holding Vim at startup.
  let l:url = 'https://raw.githubusercontent.com/junegunn/vim-plug/4c4e56b5f7384369927a075804b6a17de7644edd/plug.vim'
  call system('curl -fsSL --proto =https --tlsv1.2 --connect-timeout 5 --max-time 60 -o ' . shellescape(s:plug_file) . ' --create-dirs ' . shellescape(l:url))
  return v:shell_error == 0 && filereadable(s:plug_file)
endfunction

let s:has_plug = filereadable(s:plug_file) || s:BootstrapPlug()

" --- Missing plugins ---------------------------------------------------------
" Used by :Vimspire doctor. Returns the names of plugins whose directory is absent.
function! s:MissingPlugins() abort
  return filter(keys(get(g:, 'plugs', {})), '!isdirectory(g:plugs[v:val].dir)')
endfunction

" --- Pinned versions: :Vimspire lock and :Vimspire restore -------------------
" The lockfile is vim-plug's own snapshot, so its format is vim-plug's.
let s:lockfile = s:home . '/plugin-lock.vim'

function! s:PlugLock() abort
  if !exists(':PlugSnapshot')
    call s:Notify('vim-plug is not loaded', 'ErrorMsg')
    return
  endif
  execute 'PlugSnapshot! ' . fnameescape(s:lockfile)
  call s:Notify('plugin commits pinned in ' . s:lockfile, 'None')
endfunction

function! s:PlugRestore() abort
  if !filereadable(s:lockfile)
    call s:Notify('no lockfile yet: run :Vimspire lock first', 'WarningMsg')
    return
  endif
  if !exists(':PlugUpdate')
    call s:Notify('vim-plug is not loaded', 'ErrorMsg')
    return
  endif
  execute 'source ' . fnameescape(s:lockfile)
  PlugUpdate --sync
endfunction

" --- Plugin table ------------------------------------------------------------
let s:plugins = []

" Appearance
call extend(s:plugins, [
  \ ['catppuccin/vim',                    {'as': 'catppuccin'},  'always'],
  \ ['morhetz/gruvbox',                   {},                    'always'],
  \ ['joshdick/onedark.vim',              {},                    'always'],
  \ ['itchyny/lightline.vim',             {},                    'always'],
  \ ['mengelbrecht/lightline-bufferline', {},                    'always'],
  \ ])

" Files and navigation
call extend(s:plugins, [
  \ ['lambdalisue/fern.vim',                   {'on': 'Fern'},        'always'],
  \ ['lambdalisue/fern-git-status.vim',        {'on': 'Fern'},        'git'],
  \ ['lambdalisue/nerdfont.vim',               {'on': 'Fern'},        'nerd'],
  \ ['lambdalisue/fern-renderer-nerdfont.vim', {'on': 'Fern'},        'nerd'],
  \ ['LumaKernel/fern-mapping-fzf.vim',        {'on': 'Fern'},        'fzf'],
  \ ['lambdalisue/vim-fern-hijack',            {},                    'always'],
  \ ['junegunn/fzf',                           {},                    'fzf'],
  \ ['junegunn/fzf.vim',                       {},                    'fzf'],
  \ ['christoomey/vim-tmux-navigator',         {},                    'always'],
  \ ['preservim/tagbar',                       {'on': 'TagbarToggle'}, 'ctags'],
  \ ['ludovicchabant/vim-gutentags',           {},                    'ctags'],
  \ ['mhinz/vim-startify',                     {},                    'always'],
  \ ['andymass/vim-matchup',                   {},                    'always'],
  \ ])

" Editing
call extend(s:plugins, [
  \ ['tpope/vim-commentary',              {}, 'always'],
  \ ['tpope/vim-surround',                {}, 'always'],
  \ ['tpope/vim-repeat',                  {}, 'always'],
  \ ['tpope/vim-unimpaired',              {}, 'always'],
  \ ['tpope/vim-sleuth',                  {}, 'always'],
  \ ['editorconfig/editorconfig-vim',     {}, 'always'],
  \ ['cohama/lexima.vim',                 {}, 'always'],
  \ ['wellle/targets.vim',                {}, 'always'],
  \ ['jdhao/better-escape.vim',           {}, 'always'],
  \ ['matze/vim-move',                    {}, 'always'],
  \ ['kana/vim-textobj-user',             {}, 'always'],
  \ ['kana/vim-textobj-indent',           {}, 'always'],
  \ ['glts/vim-textobj-comment',          {}, 'always'],
  \ ['mg979/vim-visual-multi',            {}, 'always'],
  \ ['wellle/context.vim',                {}, 'always'],
  \ ['haya14busa/vim-asterisk',           {}, 'always'],
  \ ['junegunn/vim-easy-align',           {}, 'always'],
  \ ['machakann/vim-highlightedyank',     {}, 'always'],
  \ ['nathanaelkane/vim-indent-guides',   {}, 'always'],
  \ ['mbbill/undotree',                   {'on': 'UndotreeToggle'}, 'always'],
  \ ['godlygeek/tabular',                 {}, 'always'],
  \ ])

" Snippets and language intelligence. coc reads vim-snippets' UltiSnips files.
call extend(s:plugins, [
  \ ['honza/vim-snippets',   {},                  'coc'],
  \ ['neoclide/coc.nvim',    {'branch': 'release'}, 'coc'],
  \ ])

" Git
call extend(s:plugins, [
  \ ['tpope/vim-fugitive',      {}, 'git'],
  \ ['tpope/vim-rhubarb',       {}, 'git'],
  \ ['airblade/vim-gitgutter',  {}, 'git'],
  \ ['junegunn/gv.vim',         {}, 'git'],
  \ ['whiteinge/diffconflicts', {}, 'git'],
  \ ])

" Terminal, tests, REST, database, sessions
call extend(s:plugins, [
  \ ['voldikss/vim-floaterm',                {}, 'always'],
  \ ['vim-test/vim-test',                    {}, 'always'],
  \ ['diepm/vim-rest-console',               {}, 'always'],
  \ ['tpope/vim-dadbod',                     {}, 'always'],
  \ ['kristijanhusak/vim-dadbod-ui',         {'on': ['DBUI', 'DBUIToggle', 'DBUIFindBuffer']}, 'always'],
  \ ['kristijanhusak/vim-dadbod-completion', {}, 'always'],
  \ ['tpope/vim-obsession',                  {}, 'always'],
  \ ['liuchengxu/vim-which-key',             {}, 'always'],
  \ ['szw/vim-maximizer',                    {'on': 'MaximizerToggle'}, 'always'],
  \ ['tpope/vim-eunuch',                     {}, 'always'],
  \ ])

" Opt-in: debugger and linter
call extend(s:plugins, [
  \ ['puremourning/vimspector', {}, 'debug'],
  \ ['dense-analysis/ale',      {}, 'ale'],
  \ ])

" Markdown
call extend(s:plugins, [
  \ ['preservim/vim-markdown',       {'for': 'markdown'}, 'always'],
  \ ['iamcco/markdown-preview.nvim', {'for': 'markdown', 'do': 'cd app && npm install'}, 'node'],
  \ ])

" Languages: each loads only when its filetype opens
call extend(s:plugins, [
  \ ['rust-lang/rust.vim',               {'for': 'rust'},                              'always'],
  \ ['fatih/vim-go',                     {'for': 'go', 'do': ':GoUpdateBinaries'},     'go'],
  \ ['rhysd/vim-llvm',                   {'for': ['c', 'cpp']},                        'always'],
  \ ['ziglang/zig.vim',                  {'for': 'zig'},                               'always'],
  \ ['pangloss/vim-javascript',          {'for': ['javascript', 'javascriptreact']},   'always'],
  \ ['leafgarland/typescript-vim',       {'for': ['typescript', 'typescriptreact']},   'always'],
  \ ['maxmellon/vim-jsx-pretty',         {'for': ['javascriptreact', 'typescriptreact']}, 'always'],
  \ ['jparise/vim-graphql',              {'for': 'graphql'},                           'always'],
  \ ['mustache/vim-mustache-handlebars', {'for': ['html.handlebars', 'mustache']},     'always'],
  \ ['Vimjas/vim-python-pep8-indent',    {'for': 'python'},                            'always'],
  \ ['vim-ruby/vim-ruby',                {'for': 'ruby'},                              'always'],
  \ ['tpope/vim-rails',                  {'for': 'ruby'},                              'always'],
  \ ['udalov/kotlin-vim',                {'for': 'kotlin'},                            'always'],
  \ ['vim-scripts/fortran.vim',          {'for': 'fortran'},                           'always'],
  \ ['suoto/vim-hdl',                    {'for': ['vhdl', 'verilog']},                 'always'],
  \ ['hashivim/vim-terraform',           {'for': 'terraform'},                         'always'],
  \ ['pearofducks/ansible-vim',          {'for': 'yaml.ansible'},                      'always'],
  \ ['chr4/nginx.vim',                   {'for': 'nginx'},                             'always'],
  \ ['ekalinin/Dockerfile.vim',          {'for': 'dockerfile'},                        'always'],
  \ ['towolf/vim-helm',                  {'for': 'helm'},                              'always'],
  \ ['fladson/vim-kitty',                {'for': 'kitty'},                             'always'],
  \ ['elzr/vim-json',                    {'for': 'json'},                              'always'],
  \ ['cespare/vim-toml',                 {'for': 'toml'},                              'always'],
  \ ['stephpy/vim-yaml',                 {'for': 'yaml'},                              'always'],
  \ ['chrisbra/csv.vim',                 {'for': 'csv'},                               'always'],
  \ ['lervag/vimtex',                    {'for': 'tex'},                               'always'],
  \ ['vim-scripts/xml.vim',              {'for': ['xml', 'html']},                     'always'],
  \ ])

" Icons go last, so their glyphs apply to every filetype that loaded before them
call extend(s:plugins, [
  \ ['ryanoasis/vim-devicons', {}, 'nerd'],
  \ ])

" --- Declare the plugins whose gate is open ----------------------------------
function! s:DeclarePlugins() abort
  for l:entry in s:plugins
    let [l:repo, l:opts, l:gate] = l:entry
    if !has_key(s:gates, l:gate)
      call s:Report('error', 'plugin ' . l:repo . ' has unknown gate "' . l:gate . '"')
      continue
    endif
    if !s:gates[l:gate]
      continue
    endif
    execute 'Plug ' . string(l:repo) . (empty(l:opts) ? '' : ', ' . string(l:opts))
  endfor
endfunction

if s:has_plug
  " silent!: vim-plug prints a warning on every start when git is missing. The same
  " check is already reported by :Vimspire doctor, so the start stays quiet.
  silent! call plug#begin(s:home . '/plugged')
  call s:DeclarePlugins()
  call plug#end()

  let s:missing = s:MissingPlugins()
  if !empty(s:missing)
    call s:Report('warn', len(s:missing) . ' plugin(s) not installed: run :PlugInstall')
  endif
  " The markdown-preview 'do' step (npm install) can fail inside :PlugInstall
  if s:gates.node && isdirectory(s:home . '/plugged/markdown-preview.nvim')
    \ && !isdirectory(s:home . '/plugged/markdown-preview.nvim/app/node_modules')
    call s:Report('info', 'markdown preview npm step not done (needed for :MarkdownPreview): cd ~/.vim/plugged/markdown-preview.nvim/app && npm install')
  endif
  if s:first_run
    call s:Notify('first run: type :PlugInstall, then restart Vim', 'WarningMsg')
  endif
else
  call s:Report('error', 'vim-plug is missing and curl could not fetch it: no plugins loaded')
endif


" =============================================================================
" 7. FILETYPES
" Indentation and formatting are data. One FileType hook applies them. The hook
" runs after the filetype plugins, so these rules win where they overlap.
" =============================================================================

filetype plugin indent on
syntax enable

" [filetypes, width, expandtab]. Filetypes not listed keep the global fallback
" from section 3.
let s:indent_rules = [
  \ [['python', 'rust', 'zig', 'c', 'cpp', 'java', 'kotlin', 'swift', 'd', 'julia',
  \   'perl', 'php', 'fsharp', 'csharp', 'markdown', 'text'],                   4, 1],
  \ [['go', 'make'],                                                            4, 0],
  \ [['csv', 'cobol'],                                                          4, 0],
  \ [['fortran', 'rst'],                                                        3, 1],
  \ [['javascript', 'javascriptreact', 'typescript', 'typescriptreact',
  \   'json', 'jsonc', 'graphql', 'html', 'css', 'scss', 'sass', 'less'],       2, 1],
  \ [['lua', 'vim', 'ruby', 'sh', 'zsh', 'bash', 'fish', 'sql'],                2, 1],
  \ [['yaml', 'toml', 'xml', 'xhtml', 'terraform', 'dockerfile'],               2, 1],
  \ [['elixir', 'erlang', 'haskell', 'ocaml', 'elm', 'scala', 'clojure', 'lisp',
  \   'vhdl', 'verilog', 'dart', 'r', 'rmd', 'nim', 'crystal', 'tex'],          2, 1],
  \ ]

" Flatten the table into one lookup: filetype -> {width, expand}
function! s:IndentTable() abort
  let l:table = {}
  for l:rule in s:indent_rules
    for l:ft in l:rule[0]
      let l:table[l:ft] = {'width': l:rule[1], 'expand': l:rule[2]}
    endfor
  endfor
  return l:table
endfunction
let s:indent_by_ft = s:IndentTable()

" Extra options per filetype, applied with :setlocal
let s:format_rules = {
  \ 'markdown':  'textwidth=80 wrap linebreak spell',
  \ 'text':      'textwidth=80 wrap linebreak spell',
  \ 'gitcommit': 'textwidth=72 spell formatoptions+=cro',
  \ 'tex':       'spell',
  \ 'rst':       'spell',
  \ 'json':      'foldmethod=syntax',
  \ 'jsonc':     'foldmethod=syntax',
  \ }

function! s:ApplyFiletype() abort
  setlocal formatoptions-=cro
  let l:rule = get(s:indent_by_ft, &filetype, {})
  if !empty(l:rule)
    let &l:shiftwidth  = l:rule.width
    let &l:tabstop     = l:rule.width
    let &l:softtabstop = l:rule.width
    let &l:expandtab   = l:rule.expand
  endif
  let l:fmt = get(s:format_rules, &filetype, '')
  if !empty(l:fmt)
    execute 'setlocal ' . l:fmt
  endif
  if &filetype ==# 'sql'
    setlocal omnifunc=vim_dadbod_completion#omni
  endif
endfunction

augroup VimspireFiletype
  autocmd!
  autocmd FileType * call s:ApplyFiletype()
augroup END


" =============================================================================
" 8. APPEARANCE
" Background first, then the colourscheme. The lightline theme was chosen in
" section 5 from the same table in section 2.
" =============================================================================

function! s:ApplyTheme() abort
  let &background = s:theme.background
  try
    execute 'colorscheme ' . s:theme_name
  catch
    colorscheme default
    " colorscheme default resets 'background', so set it again for the chosen theme
    let &background = s:theme.background
    call s:Report('warn', 'colourscheme ' . s:theme_name . ' is not installed: run :PlugInstall')
  endtry
  silent! call lightline#update()
endfunction
call s:ApplyTheme()

" Flip dark and light. A catppuccin flavour is fixed by $VIMSPIRE_THEME, because
" each flavour is its own colourscheme.
function! s:ToggleBackground() abort
  let &background = &background ==# 'dark' ? 'light' : 'dark'
  silent! call lightline#update()
endfunction


" =============================================================================
" 9. LANGUAGE INTELLIGENCE (coc.nvim)
" Wired only when node is present and the coc plugin is installed. Otherwise
" Vim keeps its built-in keys and nothing in this section runs. Keys go through
" s:Map, so they join the registry and the duplicate check.
" =============================================================================

if s:want_coc && s:coc_installed

  " --- Settings ------------------------------------------------------------
  let g:coc_disable_startup_warning = 1
  let g:coc_user_config = {
    \ 'diagnostic.virtualText':    v:false,
    \ 'hover.autoHide':            v:true,
    \ 'signature.enable':          v:true,
    \ 'snippets.ultisnips.enable': v:true,
    \ 'snippets.snipmate.enable':  v:false,
    \ }
  if g:vimspire_format_on_save
    let g:coc_user_config['coc.preferences.formatOnSaveFiletypes'] = [
      \ 'python', 'javascript', 'typescript', 'go', 'rust', 'c', 'cpp']
  endif

  " --- Extensions: a language server's extension is added only when its binary exists (table in section 5)
  let g:coc_global_extensions = ['coc-json', 'coc-yaml', 'coc-pyright',
    \ 'coc-tsserver', 'coc-eslint', 'coc-snippets']
  call extend(g:coc_global_extensions,
    \ map(filter(copy(s:coc_servers), 'executable(v:val[0])'), 'v:val[1]'))

  " --- Completion: Tab cycles forward, Enter accepts ------------------------
  function! s:CheckBackspace() abort
    let l:col = col('.') - 1
    return !l:col || getline('.')[l:col - 1] =~# '\s'
  endfunction

  call s:Map('i', '<Tab>',     'coc#pum#visible() ? coc#pum#next(1) : <SID>CheckBackspace() ? "\<Tab>" : coc#refresh()', 'next item or complete', {'expr': 1})
  call s:Map('i', '<S-Tab>',   'coc#pum#visible() ? coc#pum#prev(1) : "\<C-h>"', 'previous item', {'expr': 1})
  call s:Map('i', '<CR>',      'coc#pum#visible() ? coc#pum#confirm() : "\<C-g>u\<CR>\<C-r>=coc#on_enter()\<CR>"', 'accept completion', {'expr': 1})
  call s:Map('i', '<C-Space>', 'coc#refresh()', 'complete', {'expr': 1})
  call s:Map('i', '<M-k>',     '<C-\><C-o>:call CocActionAsync("showSignatureHelp")<CR>', 'signature help')
  call s:Map('i', '<C-l>',     '<Plug>(coc-snippets-expand-jump)', 'expand or jump snippet')

  " --- Navigation ----------------------------------------------------------
  call s:Map('n', 'gd', '<Plug>(coc-definition)',      'go to definition')
  call s:Map('n', 'gy', '<Plug>(coc-type-definition)', 'go to type definition')
  call s:Map('n', 'gi', '<Plug>(coc-implementation)',  'go to implementation')
  call s:Map('n', 'gr', '<Plug>(coc-references)',      'find references')
  call s:Map('n', 'K',  ':call CocActionAsync("doHover")<CR>', 'hover documentation')
  " ]e and [e stay with vim-unimpaired, which uses them to move lines.
  " ]g and [g still step through every diagnostic.
  call s:Map('n', ']g', '<Plug>(coc-diagnostic-next)', 'next diagnostic')
  call s:Map('n', '[g', '<Plug>(coc-diagnostic-prev)', 'previous diagnostic')

  " --- Code group: <leader>c -----------------------------------------------
  call s:Group('c', '+code')
  call s:Leader('cn', '<Plug>(coc-rename)',                 'rename symbol')
  call s:Leader('ca', '<Plug>(coc-codeaction-cursor)',      'code action')
  call s:Leader('cf', ':call CocActionAsync("format")<CR>', 'format buffer')
  call s:Leader('cs', ':CocList outline<CR>',               'outline')
  call s:Leader('cS', ':CocList -I symbols<CR>',            'workspace symbols')
  call s:Leader('cd', ':CocList diagnostics<CR>',           'diagnostics')
  call s:Map('x', '<leader>cf', '<Plug>(coc-format-selected)', 'format selection')

endif
" =============================================================================
" 10. KEYMAPS
" Every binding goes through s:Map or s:Leader, so each one is in the registry
" and gets the duplicate check. Bindings whose plugin or tool is missing are
" skipped by the gates from section 6. :Vimspire keys prints this table.
"
" Leader groups
"   a ale        b buffer     c code       d diff       D database
"   e files      f find       g git        h hunk       l location
"   m markdown   q quickfix   r rest       s search      S session
"   t test       T terminal   u toggle     v vimspire   w window
"   x debug      y clipboard
" =============================================================================

" --- Motion and search -------------------------------------------------------
call s:Map('nx',  'j',  'gj',                   'down by screen line')
call s:Map('nx',  'k',  'gk',                   'up by screen line')
call s:Map('n',   'n',  'nzzzv',                'next match, centred')
call s:Map('n',   'N',  'Nzzzv',                'previous match, centred')
call s:Map('nxo', '*',  '<Plug>(asterisk-z*)',  'search word forward, keep cursor')
call s:Map('nxo', '#',  '<Plug>(asterisk-z#)',  'search word backward, keep cursor')
call s:Map('nxo', 'g*', '<Plug>(asterisk-gz*)', 'search partial word forward')
call s:Map('nxo', 'g#', '<Plug>(asterisk-gz#)', 'search partial word backward')
call s:Map('nx',  'ga', '<Plug>(EasyAlign)',    'align')

" --- Saving and buffers ------------------------------------------------------
call s:Map('n', '<C-s>', ':write<CR>',       'save')
call s:Map('i', '<C-s>', '<C-o>:write<CR>',  'save')
" These replace vim-unimpaired's buffer keys and skip UI buffers
call s:Map('n', ']b', ':<C-u>call <SID>BufferStep(1)<CR>',  'next file buffer')
call s:Map('n', '[b', ':<C-u>call <SID>BufferStep(-1)<CR>', 'previous file buffer')

" --- Windows: Vim splits and tmux panes share these keys ---------------------
call s:Map('n', '<C-h>', ':TmuxNavigateLeft<CR>',  'window or pane left')
call s:Map('n', '<C-j>', ':TmuxNavigateDown<CR>',  'window or pane down')
call s:Map('n', '<C-k>', ':TmuxNavigateUp<CR>',    'window or pane up')
call s:Map('n', '<C-l>', ':TmuxNavigateRight<CR>', 'window or pane right')

" --- Terminal (floaterm) -----------------------------------------------------
call s:Map('n', '<C-\>', ':FloatermToggle<CR>',           'toggle terminal')
call s:Map('t', '<C-\>', '<C-\><C-n>:FloatermToggle<CR>', 'toggle terminal')

" --- Run, compile, build, test (runners live in section 11) ------------------
call s:Map('n', '<F5>', ':<C-u>call <SID>RunAction("run")<CR>',     'run file')
call s:Map('n', '<F6>', ':<C-u>call <SID>RunAction("compile")<CR>', 'compile file')
call s:Map('n', '<F7>', ':<C-u>call <SID>RunAction("build")<CR>',   'build project')
call s:Map('n', '<F8>', ':<C-u>call <SID>RunAction("test")<CR>',    'run tests')

" --- Gated: git hunks, lint, debugger ----------------------------------------
if s:gates.git
  call s:Map('n', ']h', '<Plug>(GitGutterNextHunk)', 'next hunk')
  call s:Map('n', '[h', '<Plug>(GitGutterPrevHunk)', 'previous hunk')
endif

if s:gates.ale
  call s:Map('n', ']a', '<Plug>(ale_next_wrap)',     'next lint issue')
  call s:Map('n', '[a', '<Plug>(ale_previous_wrap)', 'previous lint issue')
  call s:Group('a', '+ale')
  call s:Leader('an', ':ALENextWrap<CR>',     'next issue')
  call s:Leader('ap', ':ALEPreviousWrap<CR>', 'previous issue')
  call s:Leader('af', ':ALEFix<CR>',          'fix file')
  call s:Leader('ad', ':ALEDetail<CR>',       'issue detail')
endif

if s:gates.debug
  call s:Map('n', '<F1>',  ':call vimspector#Continue()<CR>',                  'debug: continue')
  call s:Map('n', '<F2>',  ':call vimspector#StepOver()<CR>',                  'debug: step over')
  call s:Map('n', '<F3>',  ':call vimspector#StepInto()<CR>',                  'debug: step into')
  call s:Map('n', '<F4>',  ':call vimspector#StepOut()<CR>',                   'debug: step out')
  call s:Map('n', '<F10>', ':call vimspector#ToggleBreakpoint()<CR>',          'debug: breakpoint')
  call s:Map('n', '<F11>', ':call vimspector#ToggleConditionalBreakpoint()<CR>', 'debug: conditional breakpoint')
  call s:Map('n', '<F12>', ':call vimspector#RunToCursor()<CR>',               'debug: run to cursor')
  call s:Group('x', '+debug')
  call s:Leader('xx', ':call vimspector#Reset()<CR>',            'reset')
  call s:Leader('xX', ':call vimspector#ClearBreakpoints()<CR>', 'clear breakpoints')
  call s:Leader('xi', ':call vimspector#BalloonEval()<CR>',      'inspect')
  call s:Leader('xw', ':call vimspector#AddWatch()<CR>',         'add watch')
endif

" --- Files and vimspire ------------------------------------------------------
call s:Leader('e', ':Fern . -drawer -reveal=% -toggle<CR>', 'file tree')
call s:Leader('E', ':Fern . -drawer -reveal=%<CR>',         'reveal this file in tree')

call s:Group('v', '+vimspire')
call s:Leader('vd', ':Vimspire doctor<CR>', 'doctor')
call s:Leader('vk', ':Vimspire keys<CR>',   'keys sheet')
call s:Leader('vi', ':Vimspire info<CR>',   'info')
call s:Leader('vt', ':Vimspire timing<CR>', 'startup timing')
call s:Leader('vl', ':Vimspire lint<CR>',   'lint this vimrc')
call s:Leader('vr', ':Vimspire reload<CR>', 'reload config')
call s:Leader('ve', ':edit $MYVIMRC<CR>',   'edit config')
call s:Leader('vp', ':Vimspire root<CR>',   'project root')

" --- Find (fzf) --------------------------------------------------------------
if s:gates.fzf
  call s:Group('f', '+find')
  call s:Leader('ff', ':Files<CR>',       'files')
  call s:Leader('fg', ':GFiles<CR>',      'git files')
  call s:Leader('fb', ':Buffers<CR>',     'buffers')
  call s:Leader('fh', ':History<CR>',     'file history')
  call s:Leader('fr', ':Rg<CR>',          'ripgrep')
  call s:Leader('fl', ':Lines<CR>',       'lines in buffer')
  call s:Leader('fc', ':Commands<CR>',    'commands')
  call s:Leader('fk', ':Maps<CR>',        'keymaps')
  call s:Leader('fm', ':Marks<CR>',       'marks')
  call s:Leader('fp', ':Files %:h<CR>',   'files in this directory')
  if s:gates.ctags
    call s:Leader('ft', ':Tags<CR>',      'tags')
  endif
endif

" --- Buffers, windows, quickfix, location list -------------------------------
call s:Group('b', '+buffer')
call s:Leader('bb', '<C-^>',               'last buffer')
call s:Leader('bd', ':bdelete<CR>',        'delete')
call s:Leader('bD', ':bdelete!<CR>',       'force delete')
call s:Leader('bc', ':Vimspire clean<CR>', 'close saved buffers')

call s:Group('w', '+window')
call s:Leader('wv', ':vsplit<CR>',             'vertical split')
call s:Leader('ws', ':split<CR>',              'horizontal split')
call s:Leader('wc', ':close<CR>',              'close')
call s:Leader('wo', ':only<CR>',               'close all others')
call s:Leader('w=', '<C-w>=',                  'equalise')
call s:Leader('wz', ':MaximizerToggle<CR>',    'maximise toggle')
call s:Leader('wq', ':quit<CR>',               'quit window')
call s:Leader('w+', ':resize +2<CR>',          'taller')
call s:Leader('w-', ':resize -2<CR>',          'shorter')
call s:Leader('w[', ':vertical resize -2<CR>', 'narrower')
call s:Leader('w]', ':vertical resize +2<CR>', 'wider')

call s:Group('q', '+quickfix')
call s:Leader('qo', ':copen<CR>',     'open')
call s:Leader('qc', ':cclose<CR>',    'close')
call s:Leader('qn', ':cnext<CR>',     'next')
call s:Leader('qp', ':cprevious<CR>', 'previous')
call s:Leader('qq', ':qa<CR>',        'quit all (refuses unsaved)')
call s:Leader('qQ', ':qa!<CR>',       'quit all, discard changes')

call s:Group('l', '+location')
call s:Leader('lo', ':lopen<CR>',     'open')
call s:Leader('lc', ':lclose<CR>',    'close')
call s:Leader('ln', ':lnext<CR>',     'next')
call s:Leader('lp', ':lprevious<CR>', 'previous')

" --- Search ------------------------------------------------------------------
call s:Group('s', '+search')
call s:Leader('sc', ':nohlsearch<CR>', 'clear highlight')
call s:Leader('sr', ':%s/\<<C-r><C-w>\>//gc<Left><Left><Left>', 'replace word under cursor', {'silent': 0})
" Replaces the selection only, matched literally. \V makes the pattern literal, and
" escape() guards the delimiter and backslash. '<,'> is the visual range.
call s:Map('x', '<leader>sr', '"hy:''<,''>s/\V<C-r>=escape(@h, ''/\'')<CR>//gc<Left><Left><Left>', 'replace selection', {'silent': 0})

" --- Git (gated: git) --------------------------------------------------------
if s:gates.git
  call s:Group('g', '+git')
  call s:Leader('gg', ':Git<CR>',           'status')
  call s:Leader('gc', ':Git commit<CR>',    'commit')
  call s:Leader('gp', ':Git push<CR>',      'push')
  call s:Leader('gf', ':Git fetch<CR>',     'fetch')
  call s:Leader('gm', ':Git merge<CR>',     'merge')
  call s:Leader('gR', ':Git rebase<CR>',    'rebase')
  call s:Leader('gA', ':Git add %<CR>',     'stage this file')
  call s:Leader('gS', ':Git stash<CR>',     'stash')
  call s:Leader('gP', ':Git stash pop<CR>', 'stash pop')
  call s:Leader('gl', ':GV<CR>',            'commit log')
  call s:Leader('gL', ':GV!<CR>',           'log of this file')
  call s:Leader('gd', ':Gdiffsplit<CR>',    'diff against index')
  call s:Leader('gb', ':Git blame<CR>',     'blame')
  call s:Leader('gB', ':GBrowse<CR>',       'open on remote')

  call s:Group('h', '+hunk')
  call s:Leader('hs', ':GitGutterStageHunk<CR>',   'stage hunk')
  call s:Leader('hu', ':GitGutterUndoHunk<CR>',    'undo hunk')
  call s:Leader('hp', ':GitGutterPreviewHunk<CR>', 'preview hunk')

  " dg and dp exist only in diff mode (section 4), so they get labels only
  call s:Group('d', '+diff')
  call s:Leader('dc', ':DiffConflicts<CR>', 'resolve merge conflicts')
  call s:WKSet('dg', 'take hunk (diff mode only)')
  call s:WKSet('dp', 'put hunk (diff mode only)')
endif

" --- Test, terminal, markdown, REST, database --------------------------------
call s:Group('t', '+test')
call s:Leader('tt', ':TestNearest<CR>', 'nearest')
call s:Leader('tf', ':TestFile<CR>',    'file')
call s:Leader('ta', ':TestSuite<CR>',   'suite')
call s:Leader('tl', ':TestLast<CR>',    'last')
call s:Leader('tv', ':TestVisit<CR>',   'visit output')

call s:Group('T', '+terminal')
call s:Leader('Tn', ':FloatermNew<CR>',  'new')
call s:Leader('Tk', ':FloatermKill<CR>', 'kill')
call s:Leader('Tl', ':FloatermNext<CR>', 'next')
call s:Leader('Th', ':FloatermPrev<CR>', 'previous')
call s:Map('x', '<leader>Ts', ':FloatermSend<CR>', 'send selection to terminal')
call s:WKSet('Ts', 'send selection (visual mode)')

if s:gates.node
  call s:Group('m', '+markdown')
  call s:Leader('mp', ':MarkdownPreview<CR>',     'preview')
  call s:Leader('ms', ':MarkdownPreviewStop<CR>', 'stop preview')
endif

call s:Group('r', '+rest')
call s:Leader('rr', ':call VrcQuery()<CR>', 'run request under cursor')

call s:Group('D', '+database')
call s:Leader('Du', ':DBUIToggle<CR>',     'toggle UI')
call s:Leader('Df', ':DBUIFindBuffer<CR>', 'find buffer')

" --- Toggles and sessions ----------------------------------------------------
call s:Group('u', '+toggle')
call s:Leader('un', ':set number!<CR>',                   'line numbers')
call s:Leader('ur', ':set relativenumber!<CR>',           'relative numbers')
call s:Leader('uw', ':set wrap!<CR>',                     'wrap')
call s:Leader('us', ':set spell!<CR>',                    'spell')
call s:Leader('uh', ':set hlsearch!<CR>',                 'search highlight')
call s:Leader('uc', ':set cursorline!<CR>',               'cursor line')
call s:Leader('ul', ':set list!<CR>',                     'invisible characters')
call s:Leader('ub', ':call <SID>ToggleBackground()<CR>',  'dark / light')
call s:Leader('ui', ':IndentGuidesToggle<CR>',            'indent guides')
call s:Leader('ux', ':ContextToggle<CR>',                 'sticky context')
call s:Leader('uu', ':UndotreeToggle<CR>',                'undo tree')
if s:gates.ctags
  call s:Leader('ut', ':TagbarToggle<CR>',                'tagbar')
endif

call s:Group('S', '+session')
call s:Leader('SS', ':SSave<CR>',     'save')
call s:Leader('SL', ':SLoad<CR>',     'load')
call s:Leader('Sd', ':SDelete<CR>',   'delete')
call s:Leader('Sc', ':SClose<CR>',    'close')
call s:Leader('So', ':Obsession<CR>', 'obsession (auto-save) toggle')
call s:Leader('St', ':Startify<CR>',  'start screen')

" --- Clipboard (only when a clipboard was detected in section 2) -------------
if s:clip['mode'] !=# 'none'
  call s:Group('y', '+clipboard')
  call s:Leader('yp', '"+p',  'paste after')
  call s:Leader('yP', '"+P',  'paste before')
  call s:Leader('yy', '"+yy', 'yank line')
  call s:Map('x', '<leader>y', '"+y', 'yank selection')
endif

" --- which-key: <Space> waits for the rest of the sequence, then shows the tree
if isdirectory(s:home . '/plugged/vim-which-key')
  call s:Map('n', '<leader>', ":<C-u>WhichKey '<Space>'<CR>", 'which-key menu')
  call which_key#register('<Space>', 'g:which_key_map')
endif


" =============================================================================
" 11. COMMANDS AND RUNNERS
" =============================================================================

" --- Runners: F5 to F8 -------------------------------------------------------
" {fp} full path · {dn} directory · {bn} name without extension
" Override any filetype from ~/.vim/local/before.vim through g:vimspire_runners.
" A filetype you define replaces the default entry for that filetype.
let s:default_runners = {
  \ 'python':     {'run': 'python3 {fp}', 'test': 'python3 -m pytest {dn}'},
  \ 'javascript': {'run': 'node {fp}', 'test': 'npm test'},
  \ 'javascriptreact': {'run': 'node {fp}', 'test': 'npm test'},
  \ 'typescript': {'run': 'ts-node {fp}', 'compile': 'tsc {fp}', 'test': 'npm test'},
  \ 'typescriptreact': {'run': 'ts-node {fp}', 'compile': 'tsc {fp}', 'test': 'npm test'},
  \ 'go':         {'run': 'go run {fp}', 'build': 'go build -o {dn}/{bn} {fp}', 'test': 'go test ./...'},
  \ 'rust':       {'run': 'cargo run', 'build': 'cargo build --release', 'test': 'cargo test'},
  \ 'c':          {'run': '{dn}/{bn}', 'compile': 'gcc -Wall -O2 -g {fp} -o {dn}/{bn} -lm'},
  \ 'cpp':        {'run': '{dn}/{bn}', 'compile': 'g++ -Wall -O2 -g -std=c++17 {fp} -o {dn}/{bn}'},
  \ 'java':       {'run': 'java -cp {dn} {bn}', 'compile': 'javac {fp}'},
  \ 'kotlin':     {'run': 'java -jar {dn}/{bn}.jar', 'compile': 'kotlinc {fp} -include-runtime -d {dn}/{bn}.jar'},
  \ 'zig':        {'run': 'zig run {fp}', 'build': 'zig build', 'test': 'zig test {fp}'},
  \ 'ruby':       {'run': 'ruby {fp}', 'test': 'ruby -Itest {fp}'},
  \ 'perl':       {'run': 'perl {fp}'},
  \ 'php':        {'run': 'php {fp}'},
  \ 'lua':        {'run': 'lua {fp}'},
  \ 'sh':         {'run': 'bash {fp}'},
  \ 'zsh':        {'run': 'zsh {fp}'},
  \ 'elixir':     {'run': 'elixir {fp}', 'test': 'mix test'},
  \ 'haskell':    {'run': 'runghc {fp}', 'compile': 'ghc -O2 {fp} -o {dn}/{bn}'},
  \ 'fortran':    {'compile': 'gfortran -O2 {fp} -o {dn}/{bn}', 'run': '{dn}/{bn}'},
  \ 'cobol':      {'compile': 'cobc -x {fp} -o {dn}/{bn}', 'run': '{dn}/{bn}'},
  \ 'julia':      {'run': 'julia {fp}'},
  \ 'r':          {'run': 'Rscript {fp}'},
  \ 'nim':        {'run': 'nim c -r {fp}', 'build': 'nim c -d:release {fp}'},
  \ 'crystal':    {'run': 'crystal run {fp}', 'build': 'crystal build --release {fp}'},
  \ 'd':          {'compile': 'dmd {fp} -of={dn}/{bn}', 'run': '{dn}/{bn}'},
  \ }
let s:runners = extend(copy(s:default_runners), g:vimspire_runners, 'force')

function! s:RunAction(action) abort
  let l:fp = expand('%:p')
  if !filereadable(l:fp)
    call s:Notify('save the file first', 'ErrorMsg')
    return
  endif
  let l:cmd = get(get(s:runners, &filetype, {}), a:action, '')
  if empty(l:cmd)
    call s:Notify('no "' . a:action . '" for filetype ' . &filetype, 'WarningMsg')
    return
  endif
  if &modified
    write
  endif
  " shellescape, not fnameescape: the result goes to a shell, and fnameescape leaves
  " ; & ( ) > unescaped, so a file name could split or redirect the command.
  let l:subs = {
    \ 'fp': shellescape(l:fp),
    \ 'dn': shellescape(expand('%:p:h')),
    \ 'bn': shellescape(expand('%:t:r')),
    \ }
  let l:cmd = substitute(l:cmd, '{\(\w\+\)}', '\=get(l:subs, submatch(1), submatch(0))', 'g')
  " 'never' is the named form of 0. floaterm rejects the number in this argument.
  execute 'FloatermNew --autoclose=never ' . l:cmd
endfunction

" --- Diagnostics and utilities -----------------------------------------------

function! s:Doctor() abort
  let l:lines = ['VIMSPIRE DOCTOR  v' . s:version, '', '--- recorded at startup ---']
  if empty(s:issues)
    call add(l:lines, '  all clear')
  else
    call extend(l:lines, map(copy(s:issues), '"  " . v:val'))
  endif
  call extend(l:lines, ['', '--- right now ---'])
  let l:absent = sort(s:MissingPlugins())
  if empty(l:absent)
    call add(l:lines, '  every declared plugin is installed')
  else
    for l:name in l:absent
      call add(l:lines, '  WARN  not installed: ' . l:name . '  (run :PlugInstall)')
    endfor
  endif
  call extend(l:lines, ['', '--- features wired this session ---'])
  for l:gate in sort(keys(s:gates))
    call add(l:lines, printf('  %-8s %s', l:gate, s:gates[l:gate] ? 'on' : 'off'))
  endfor
  call s:Scratch('vimspire://doctor', l:lines)
endfunction

function! s:Info() abort
  let l:dbs = map(copy(g:dbs), 'v:val.name')
  let l:lines = [
    \ 'VIMSPIRE  v' . s:version,
    \ '',
    \ printf('vim         %d.%d  (%s)', v:version / 100, v:version % 100, s:platform),
    \ 'config      ' . $MYVIMRC,
    \ 'hooks       ' . s:home . '/local/{before,after}.vim',
    \ 'theme       ' . s:theme_name . ' (' . &background . ')',
    \ 'clipboard   ' . s:clip['mode'] . (empty(s:clip['provider']) ? '' : ' via ' . s:clip['provider']['name']),
    \ 'plugins     ' . len(get(g:, 'plugs', {})) . ' declared',
    \ 'startup     ' . get(g:, 'vimspire_startup_ms', 0) . ' ms',
    \ 'databases   ' . (empty(l:dbs) ? 'none' : join(l:dbs, ', ')) . '  (urls hidden)',
    \ 'lockfile    ' . (filereadable(s:lockfile) ? 'present' : 'absent'),
    \ '',
    \ '--- tools on PATH ---',
    \ ]
  for l:tool in ['node', 'git', 'rg', 'fzf', 'bat', 'ctags', 'tmux', 'go', 'goimports', 'vint', 'xmllint']
    call add(l:lines, printf('  %-10s %s', l:tool, executable(l:tool) ? 'yes' : 'missing'))
  endfor
  call s:Scratch('vimspire://info', l:lines)
endfunction

function! s:KeysSheet() abort
  let l:rows = []
  for [l:modes, l:lhs, l:desc] in s:bindings
    call add(l:rows, printf('%-5s %-18s %s', l:modes, l:lhs, l:desc))
  endfor
  call sort(l:rows)
  let l:lines = ['KEYS  ·  global bindings (' . len(l:rows) . ')', '',
    \ 'mode  key                desc']
  call extend(l:lines, l:rows)
  call extend(l:lines, ['', 'buffer-local, fern tree:'])
  for l:item in s:fern_keys
    call add(l:lines, printf('  %-18s %s', l:item[0], l:item[2]))
  endfor
  call extend(l:lines, ['', 'buffer-local, diff mode:'])
  for l:item in s:diff_keys
    call add(l:lines, printf('  %-18s %s', l:item[0], l:item[2]))
  endfor
  call extend(l:lines, ['', 'not listed: mappings in after.vim and mappings from plugins'])
  call s:Scratch('vimspire://keys', l:lines)
endfunction

function! s:Timing() abort
  call s:Scratch('vimspire://timing', [
    \ printf('startup  %d ms  (warn above %d ms)', get(g:, 'vimspire_startup_ms', 0), get(g:, 'vimspire_slow_ms', 150)),
    \ '',
    \ 'Startup covers the vimrc only, from its first line to the last hook.',
    \ 'To see where the time goes, run this in your shell and read the log:',
    \ '  vim --startuptime /tmp/vimstart.log +q',
    \ ])
endfunction

function! s:LintConfig() abort
  if !executable('vint')
    call s:Notify('vint not found: pipx install vim-vint', 'WarningMsg')
    return
  endif
  let l:out = systemlist('vint ' . shellescape($MYVIMRC))
  if empty(l:out)
    call s:Notify('vint: no issues', 'None')
    return
  endif
  call setqflist(map(copy(l:out), '{"text": v:val}'))
  copen
  call s:Notify(printf('vint: %d issue(s), see quickfix', len(l:out)), 'WarningMsg')
endfunction

function! s:CleanBuffers() abort
  let l:cur    = bufnr('%')
  let l:closed = 0
  for l:nr in range(1, bufnr('$'))
    if l:nr == l:cur || !buflisted(l:nr) | continue | endif
    " A buffer that a window still shows is not unused, so it stays.
    if getbufvar(l:nr, '&modified') || getbufvar(l:nr, '&buftype') !=# '' || !empty(win_findbuf(l:nr)) | continue | endif
    silent! execute 'bdelete ' . l:nr
    let l:closed += 1
  endfor
  call s:Notify(printf('closed %d buffer(s), kept modified, shown and special ones', l:closed), 'None')
endfunction

function! s:Reload() abort
  execute 'source ' . fnameescape($MYVIMRC)
  call s:Notify('config reloaded (plugin changes need a restart)', 'None')
endfunction

function! s:HelpLines() abort
  return [
    \ 'VIMSPIRE  v' . s:version,
    \ '',
    \ ':Vimspire doctor    what is wired, what is missing, what to fix',
    \ ':Vimspire keys      every registered binding and its description',
    \ ':Vimspire info      versions, clipboard, theme, tools',
    \ ':Vimspire timing    startup time and how to profile it',
    \ ':Vimspire lint      check this vimrc with vint',
    \ ':Vimspire reload    re-read the vimrc',
    \ ':Vimspire clean     close saved buffers that no window shows',
    \ ':Vimspire root      move to the project root',
    \ ':Vimspire lock      pin plugin commits to plugin-lock.vim',
    \ ':Vimspire restore   check out the pinned plugin commits',
    \ ]
endfunction

" Dispatch table. Built after the functions it points to.
let s:subcommands = {
  \ 'doctor':  function('s:Doctor'),
  \ 'keys':    function('s:KeysSheet'),
  \ 'info':    function('s:Info'),
  \ 'timing':  function('s:Timing'),
  \ 'lint':    function('s:LintConfig'),
  \ 'reload':  function('s:Reload'),
  \ 'clean':   function('s:CleanBuffers'),
  \ 'root':    function('s:ProjectRoot'),
  \ 'lock':    function('s:PlugLock'),
  \ 'restore': function('s:PlugRestore'),
  \ }

function! s:VimspireRun(args) abort
  let l:name = empty(a:args) ? 'help' : split(a:args)[0]
  if l:name ==# 'help'
    call s:Scratch('vimspire://help', s:HelpLines())
    return
  endif
  if !has_key(s:subcommands, l:name)
    call s:Notify('unknown subcommand "' . l:name . '": try :Vimspire help', 'WarningMsg')
    return
  endif
  call call(s:subcommands[l:name], [])
endfunction

function! s:VimspireComplete(lead, line, pos) abort
  return filter(sort(keys(s:subcommands) + ['help']), 'v:val =~# "^" . a:lead')
endfunction

command! -nargs=? -complete=customlist,s:VimspireComplete Vimspire call s:VimspireRun(<q-args>)

" Aliases from the old vimrc, so existing habits still work
command! VimInfo      call s:Info()
command! LintConfig   call s:LintConfig()
command! CleanBuffers call s:CleanBuffers()
command! ProjectRoot  call s:ProjectRoot()
command! ReloadConfig call s:Reload()


" =============================================================================
" 12. HOOKS AND TIMING
" =============================================================================

" Hook 2 of 2. Runs last, so it can override anything above. Put autocommands
" and machine-specific mappings here.
if filereadable(s:home . '/local/after.vim')
  execute 'source ' . fnameescape(s:home . '/local/after.vim')
endif

" Startup time is measured once per Vim session, so :Vimspire reload keeps the
" real number rather than timing the reload.
if !exists('g:vimspire_startup_ms')
  let g:vimspire_startup_ms = float2nr(reltimefloat(reltime(s:boot)) * 1000)
  let g:vimspire_slow_ms    = get(g:, 'vimspire_slow_ms', 150)
  if g:vimspire_startup_ms > g:vimspire_slow_ms
    call s:Report('warn', 'slow startup: ' . g:vimspire_startup_ms . ' ms (threshold ' . g:vimspire_slow_ms . ' ms)')
  endif
  if g:vimspire_debug
    call s:Notify('startup ' . g:vimspire_startup_ms . ' ms', 'None')
  endif
endif
