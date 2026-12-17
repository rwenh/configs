" =============================================================================
"  ~/.vim/local/os/wsl.vim  ·  WSL, sourced from before.vim
"  Each setting here is a default. A value you set in before.vim is kept.
" =============================================================================

" Clipboard: Vim's own + register is used when Vim has clipboard support and a
" display (WSLg provides one). Otherwise yanks go through clip.exe. Pastes read
" PowerShell's Get-Clipboard, which is slow (see the README's known limits).
"
" WSL-only settings go here, for example:
" let g:vimspire_nerd_font = 1
