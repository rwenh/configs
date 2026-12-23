" =============================================================================
"  ~/.vim/local/os/linux.vim  ·  Linux, sourced from before.vim
"  Each setting here is a default. before.vim loads this file first and reads
"  your settings after it, so a value you set there wins.
" =============================================================================
scriptencoding utf-8
" No default is set here: 'auto' already picks the right clipboard mode.
"   $DISPLAY set (X11 or XWayland), with +clipboard: Vim's own + register.
"   Wayland with no $DISPLAY: wl-copy, when wl-clipboard is installed.
"   Otherwise a tool such as xclip or xsel is used, if installed. With none,
"   yanks stay inside Vim, and :Vimspire doctor says which tool is missing.
"
" Force mirror mode only if Vim's + register does not reliably reach your apps.
" Set it in before.vim:  let g:vimspire_clipboard = 'mirror'
