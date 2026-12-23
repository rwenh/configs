" =============================================================================
"  ~/.vim/local/before.vim  ·  hook 1 of 2
"  Sourced by ~/.vimrc (section 0), before any Vimspire default is read, so a
"  value set here wins. The same file works on Linux, WSL and macOS: it picks
"  one platform file from ~/.vim/local/os/ and sources it.
" =============================================================================
scriptencoding utf-8

" --- Platform file -----------------------------------------------------------
" Sourced first, so the settings below override any default it sets. Optional:
" a missing file is skipped without an error.
let s:dir = expand('<sfile>:p:h')
let s:os  = 'linux'
if has('mac') || has('macunix')
  let s:os = 'macos'
elseif has('wsl') || (filereadable('/proc/version')
  \ && get(readfile('/proc/version', '', 1), 0, '') =~? 'microsoft')
  let s:os = 'wsl'
endif

let s:os_file = s:dir . '/os/' . s:os . '.vim'
if filereadable(s:os_file)
  execute 'source ' . fnameescape(s:os_file)
endif
" --- Your settings, every machine (uncomment to change) ----------------------
" Flags are read at startup. :Vimspire reload re-reads them, but a plugin change
" needs a restart of Vim.
" let g:vimspire_theme          = 'catppuccin_mocha'
" let g:vimspire_clipboard      = 'auto'    " 'auto' (default), 'mirror' or 'none'
" let g:vimspire_nerd_font      = 1
" let g:vimspire_ale            = 0
" let g:vimspire_format_on_save = 0
" let g:vimspire_runners        = {}
" Large-file thresholds. These are the defaults; keep them unless they get in the way.
" let g:vimspire_big_file       = 500 * 1024
" let g:vimspire_huge_file      = 10 * 1024 * 1024

