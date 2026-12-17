" =============================================================================
"  ~/.vim/local/os/linux.vim  ·  Linux, sourced from before.vim
"  Each setting here is a default. A value you set in before.vim is kept,
"  because the check uses exists().
" =============================================================================

" Wayland: Vim's + register talks to X11 only. When wl-copy is installed, send
" yanks through it, so the clipboard works with or without XWayland.
if !exists('g:vimspire_clipboard') && !empty($WAYLAND_DISPLAY) && executable('wl-copy')
  let g:vimspire_clipboard = 'mirror'
endif
