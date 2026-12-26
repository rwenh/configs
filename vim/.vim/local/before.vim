" =============================================================================
"  ~/.vim/local/before.vim  ·  hook 1 of 2
"  Sourced by ~/.vimrc (section 0), before any Vimspire default is read, so a
"  value set here wins. g:vimspire_os already holds the platform: 'linux',
"  'wsl', 'macos' or 'other'. Branch on it for settings that differ by OS.
" =============================================================================
scriptencoding utf-8

" --- Per-platform settings (uncomment to use) --------------------------------
" WSL: under WSLg, Vim's own + register is the default, and it is usually the
" quicker paste. Without a display, yanks go through clip.exe, and each paste
" starts PowerShell to read the clipboard. Leave g:vimspire_clipboard at 'auto'
" under WSLg, and set 'mirror' only if you need the PowerShell path.
" See the README's Known limits.
" if g:vimspire_os ==# 'wsl'
"   let g:vimspire_nerd_font = 1
" endif
" if g:vimspire_os ==# 'macos'
"   let g:vimspire_nerd_font = 1
" endif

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

