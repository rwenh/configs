" =============================================================================
"  ~/.vim/local/before.vim  ·  hook 1 of 2
"  Sourced by ~/.vimrc (section 0), before any Vimspire default is read, so a
"  value set here wins. The same file works on Linux, WSL and macOS: it picks
"  one platform file from ~/.vim/local/os/ and sources it.
" =============================================================================

" --- Your settings, every machine (uncomment to change) ----------------------
" let g:vimspire_theme          = 'catppuccin_mocha'
" let g:vimspire_clipboard      = 'auto'    " 'auto', 'mirror' or 'none'
" let g:vimspire_nerd_font      = 1
" let g:vimspire_ale            = 0
" let g:vimspire_format_on_save = 0
" let g:vimspire_runners        = {}

" --- Platform file -----------------------------------------------------------
" Optional. A missing file is skipped without an error.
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
