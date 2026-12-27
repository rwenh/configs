" =============================================================================
"  ~/.vim/local/before.vim  ·  hook 1 of 2
"  Sourced by ~/.vimrc (section 0), before any Vimspire default is read, so a
"  value set here wins. g:vimspire_os already holds the platform: 'linux',
"  'wsl', 'macos' or 'other'. Branch on it for settings that differ by OS.
" =============================================================================
scriptencoding utf-8

" --- Per-platform settings (uncomment to use) --------------------------------
" WSL: under WSLg, Vim's own + register is used and pastes are quick. Without a
" display, yanks go through clip.exe and each paste starts PowerShell. Set
" 'mirror' only if Vim's register does not reach your Windows apps.
" See the README's Known limits.
" if g:vimspire_os ==# 'wsl'
"   let g:vimspire_clipboard = 'mirror'
" endif
"
" macOS: Apple ships BSD ctags, and Vimspire turns tag generation off when ctags
" is not Universal Ctags. If Homebrew's copy is not first on PATH, point at it
" (Apple silicon path shown; Intel Macs use /usr/local/bin).
" if g:vimspire_os ==# 'macos'
"   let g:vimspire_ctags = '/opt/homebrew/bin/ctags'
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
