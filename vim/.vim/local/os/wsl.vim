" =============================================================================
"  ~/.vim/local/os/wsl.vim  ·  WSL, sourced from before.vim
"  Each setting here is a default. before.vim loads this file first and reads
"  your settings after it, so a value you set there wins.
" =============================================================================
scriptencoding utf-8
" Clipboard: under WSLg (a display is present) with +clipboard, Vim's own + register
" is used by default, and it is usually the quicker paste. Without a display,
" yanks go through clip.exe, and each paste starts PowerShell to read the
" clipboard. That paste is slow, and it is accepted: copying out is fast.
" See the README's Known limits.
"
" Do not set g:vimspire_clipboard = 'mirror' under WSLg unless you need the
" PowerShell path. The default already uses Vim's own register there.
"
" WSL-only settings go here, for example:
" let g:vimspire_nerd_font = 1
