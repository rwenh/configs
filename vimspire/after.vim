" =============================================================================
"  ~/.vim/local/after.vim  ·  hook 2 of 2
"  Sourced by ~/.vimrc (section 12), after every Vimspire setting. Use it for
"  autocommands and mappings that belong to this machine.
"
"  Mappings here are plain Vim mappings. They do not appear in the :Vimspire
"  keys sheet, and they skip the duplicate-key check, which sees only
"  ~/.vimrc. So:
"    - Keep the list below current: one line per mapping, with what it does.
"    - Do not reuse a key that :Vimspire keys already lists.
"    - When you add a plugin, check its mappings for clashes yourself.
" =============================================================================
scriptencoding utf-8
" augroup LocalExtras
"   autocmd!
"   autocmd FileType go setlocal colorcolumn=100
" augroup END

" --- Local mappings (not in :Vimspire keys) ----------------------------------
" Vimspire binds no <leader>o keys, so <leader>o is free for your own mappings.
" Key            What it does
" (none yet)
"
" When you add one, add a line to the table above, then the mapping. Example:
"   <leader>ol   open the local log in a split
" nnoremap <silent> <leader>ol :split ~/logs/vimspire.log<CR>
