set encoding=utf-8
scriptencoding utf-8
set fileencodings=utf-8,cp932,iso-2022-jp,euc-jp,default,latin1

" 行番号を表示
set number

" 起動時のメッセージを表示しない
set shortmess+=I

" カーソル位置の保存
if has("autocmd")
  augroup redhat
    autocmd!
    " In text files, always limit the width of text to 78 characters
    autocmd BufRead *.txt set tw=78
    " When editing a file, always jump to the last cursor position
    autocmd BufReadPost *
    \ if line("'\"") > 0 && line ("'\"") <= line("$") |
    \   exe "normal! g'\"" |
    \ endif
  augroup END
endif

" カーソル行の強調表示
set cursorline

" バックアップ・スワップ不要
set nobackup

" IMEがonになるのを防ぐ
set iminsert=0
set imsearch=-1

" GUI (gVim 等) のフォント設定 (OSごとに分岐)
if has('gui_running')
  if has('win32') || has('win64')
    set guifont=HackGen_Console_NF:h11,Consolas:h11,Ricty_Diminished_Discord:h12:cSHIFTJIS:qDRAFT
  else
    set guifont=HackGen\ Console\ NF\ 11,Ricty\ Diminished\ Discord\ 12,Monospace\ 11
  endif
endif

" シンタックスハイライト
syntax on

" 折り返さない
set nowrap
