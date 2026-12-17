" Rust Tree-sitter captures for Shady. Shady's rust* groups only apply to the
" regex syntax, which Tree-sitter replaces; map the captures to the groups
" rust.vim + Shady resolve to, so Rust looks as it does with the regex syntax.
" The @shady.* captures come from after/queries/rust/highlights.scm. Dark
" only: on a light background colors/shady.vim delegates to Exposed. Loaded by
" the xla_colorscheme autocmd in init.vim (:colorscheme never sources after/).
if &background !=# 'dark'
  finish
endif

" Default captures: relink where Shady's Rust colour differs.
" User-defined names are plain (rustIdentifier, rustModPath); only the names
" rust.vim knows (std types/traits, primitives) are Type, and variants like
" Some/Ok are rustEnumVariant -> Constant.
hi! link @type.rust                  Normal
hi! link @constant.rust              Normal
hi! link @constant.builtin.rust      Constant
hi! link @module.rust                Normal
hi! link @character.special.rust     Normal
" rustSelf -> Bright.
hi! link @variable.builtin.rust      Bright
" rustStorage (mut, const, static, ref) -> Alternative; `as` is rustOperator.
hi! link @keyword.modifier.rust      Alternative
hi! link @keyword.operator.rust      Operator
" A lifetime's name: rustLifetime -> rustSigil -> Function.
hi! link @attribute.rust             Function
hi! link @attribute.builtin.rust     Function
" ? and assert!: rustQuestionMark / rustAssert -> Function.
hi! link @keyword.exception.rust     Function
" Brackets and delimiters are plain.
hi! link @punctuation.bracket.rust   Normal
hi! link @punctuation.delimiter.rust Normal

" @shady.* captures sit above the default ones. Define each as a nocombine
" copy of its target, so the captures underneath cannot add bold/italic: the
" regex syntax gives every token exactly one group.
function! s:solo(group, target) abort
  let id = synIDtrans(hlID(a:target))
  let fg = synIDattr(id, 'fg', 'cterm')
  let attrs = filter(['bold', 'italic', 'underline', 'undercurl', 'reverse',
        \ 'strikethrough'], {_, a -> synIDattr(id, a, 'cterm') ==# '1'})
  execute 'hi! ' . a:group . ' ctermfg=' . (empty(fg) ? 'NONE' : fg)
        \ . ' cterm=' . join(attrs + ['nocombine'], ',')
endfunction

call s:solo('@shady.std_type.rust',       'Type')
call s:solo('@shady.call.rust',           'Function')    " Name( : rustFuncCall
call s:solo('@shady.self.rust',           'Bright')      " rustSelf
call s:solo('@shady.variant.rust',        'Constant')    " Ok in Ok::<..>: rustEnumVariant
call s:solo('@shady.keyword.rust',        'Keyword')     " dyn, panic!, crate, super
call s:solo('@shady.visibility.rust',     'Keyword')     " pub, pub(crate)
call s:solo('@shady.storage.rust',        'Alternative') " move: rustStorage
call s:solo('@shady.attribute.rust',      'Pragma')      " #[...]: rustAttribute
call s:solo('@shady.attribute_string.rust', 'String')    " strings inside #[...]
call s:solo('@shady.lifetime.rust',       'Function')    " 'a: rustLifetime
call s:solo('@shady.sigil.rust',          'Function')    " use foo::*: rustSigil
call s:solo('@shady.operator.rust',       'Operator')    " generics' <>, ->, =>, |x|
call s:solo('@shady.path_separator.rust', 'Grey')        " :: : rustModPathSep
call s:solo('@shady.delimiter.rust',      'Delimiter')   " pub(crate)'s ( )
call s:solo('@shady.plain.rust',          'Normal')      " .. ..= @

" Go: go.vim (no g:go_highlight_* options) colours only keywords, builtin
" types (Type), nil/iota (goPredefinedIdentifiers -> Constant), case/default
" (goLabel -> Label), strings, numbers, comments and format specifiers.
" Everything else is plain: names, calls, fields, packages, punctuation and
" operators.
for s:capture in ['type', 'type.definition', 'property', 'module', 'constant',
      \ 'constructor', 'function', 'function.call', 'function.method',
      \ 'function.method.call', 'operator', 'punctuation.bracket',
      \ 'punctuation.delimiter']
  execute 'hi! link @' . s:capture . '.go Normal'
endfor
unlet s:capture
hi! link @constant.builtin.go Constant
hi! link @string.regexp.go    String
" %s and friends in Printf-style strings: goFormatSpecifier -> Special.
hi! link @character.printf    Special
call s:solo('@shady.label.go',    'Label')  " case, default: goLabel
call s:solo('@shady.std_type.go', 'Type')   " float64(x), string(b): goFloats, goType
