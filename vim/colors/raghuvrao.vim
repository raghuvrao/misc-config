vim9script

# Mostly-plain light-background color scheme.
#
# Author: Raghu V. Rao <raghu.v.rao@gmail.com>
#
# This color scheme is more like a collection of my overrides over the default
# color scheme, which is why I have only a subset of the main highlight groups
# here.

hi clear

if exists('g:syntax_on')
    syntax reset
endif

g:colors_name = 'raghuvrao'

var num_colors = str2nr(&t_Co)

hi clear Normal
hi clear Conceal
hi clear Constant
hi clear Identifier
hi clear Keyword
hi clear PreProc
hi clear Special
hi clear Statement
hi clear String
hi clear TabLineFill
hi clear Terminal
hi clear Title
hi clear Type
hi clear WarningMsg

hi CursorLineNr cterm=bold
hi ErrorMsg ctermfg=NONE ctermbg=NONE cterm=bold guifg=NONE guibg=NONE gui=bold
hi LineNr term=bold
hi TabLine ctermfg=NONE ctermbg=NONE cterm=bold guifg=NONE guibg=NONE gui=bold term=bold
hi TabLineSel ctermfg=NONE ctermbg=NONE cterm=bold,reverse guifg=NONE guibg=NONE gui=bold,reverse term=bold,reverse

if &background != 'light' || num_colors < 8
    finish
endif

hi EndOfBuffer ctermfg=Blue ctermbg=NONE cterm=bold guifg=Blue guibg=NONE gui=bold
hi Error ctermfg=Red ctermbg=NONE cterm=bold guifg=Red guibg=NONE gui=bold
hi Folded ctermfg=DarkCyan ctermbg=NONE cterm=NONE guifg=DarkCyan guibg=LightYellow gui=NONE
hi Ignore ctermfg=LightGrey ctermbg=NONE cterm=NONE guifg=Grey guibg=NONE gui=NONE
hi MatchParen guifg=NONE guibg=PaleTurquoise gui=NONE
hi NonText ctermfg=DarkCyan ctermbg=NONE cterm=NONE guifg=DarkCyan guibg=NONE gui=bold
hi SpecialKey ctermfg=DarkCyan ctermbg=NONE cterm=NONE guifg=DarkCyan guibg=NONE gui=NONE
hi Todo ctermfg=DarkMagenta ctermbg=NONE cterm=bold guifg=DarkMagenta guibg=LightCyan gui=bold
hi Visual guifg=NONE guibg=LightBlue gui=NONE

hi Added ctermfg=DarkGreen
hi Changed ctermfg=DarkCyan
hi Removed ctermfg=DarkRed

if num_colors >= 256
    hi CursorColumn ctermfg=NONE ctermbg=254 cterm=NONE
    hi CursorLine ctermfg=NONE ctermbg=254 cterm=NONE
    hi MatchParen ctermfg=NONE ctermbg=LightCyan cterm=NONE
    hi Visual ctermfg=NONE ctermbg=153 cterm=NONE
elseif num_colors >= 16
    hi Visual ctermfg=White ctermbg=Blue cterm=NONE
else
    hi Visual ctermfg=LightGrey ctermbg=DarkBlue cterm=bold
endif
