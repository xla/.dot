;; extends
; Captures Shady needs to match its regex Rust syntax where the default query
; uses one capture for tokens Shady colours differently. The @shady.* groups
; are only linked by after/colors/shady.vim; elsewhere they have no colour, so
; the default captures underneath still apply (e.g. in Exposed).

; `pub`, and the scope in pub(crate) / pub(super) / pub(self): rustKeyword,
; not rustStorage like mut / const / static.
(visibility_modifier
  ["pub" (crate) (super) (self)] @shady.visibility
  (#set! priority 105))

; A whole attribute, brackets and arguments included: rustAttribute / rustDerive.
((attribute_item) @shady.attribute
  (#set! priority 105))
((inner_attribute_item) @shady.attribute
  (#set! priority 105))

; The lifetime tick and name together: rustLifetime.
((lifetime) @shady.lifetime
  (#set! priority 105))

; Generic angle brackets and arrows are operators in rust.vim, not brackets.
(type_arguments ["<" ">"] @shady.operator (#set! priority 104))
(type_parameters ["<" ">"] @shady.operator (#set! priority 104))
(["->" "=>"] @shady.operator (#set! priority 104))

; Path separators: rustModPathSep.
("::" @shady.path_separator (#set! priority 104))

; Names rust.vim knows by keyword wherever they appear (rustType, rustTrait,
; rustEnum); other type names stay plain. Below attributes so derive traits
; keep the attribute colour.
([(type_identifier) (identifier) (field_identifier)] @shady.std_type
  (#any-of? @shady.std_type
    "isize" "usize" "char" "bool" "u8" "u16" "u32" "u64" "u128" "f32" "f64"
    "i8" "i16" "i32" "i64" "i128" "str" "Self"
    "Copy" "Send" "Sized" "Sync" "Drop" "Fn" "FnMut" "FnOnce" "Box" "ToOwned"
    "Clone" "PartialEq" "PartialOrd" "Eq" "Ord" "AsRef" "AsMut" "Into" "From"
    "Default" "Iterator" "Extend" "IntoIterator" "DoubleEndedIterator"
    "ExactSizeIterator" "SliceConcatExt" "String" "ToString" "Vec"
    "Option" "Result")
  (#set! priority 104))
((primitive_type) @shady.std_type (#set! priority 104))

; Name( is rustFuncCall, also for capitalised names Tree-sitter calls
; constants; Some/None/Ok/Err stay variants (rust.vim keywords win).
(call_expression
  function: (identifier) @shady.call
  (#not-any-of? @shady.call "Some" "None" "Ok" "Err")
  (#set! priority 105))
(call_expression
  function: (scoped_identifier
    name: (identifier) @shady.call)
  (#not-any-of? @shady.call "Some" "None" "Ok" "Err")
  (#set! priority 105))

; Closure pipes are rustOperator.
(closure_parameters "|" @shady.operator (#set! priority 104))

; move is rustStorage like mut; `..` is plain.
("move" @shady.storage (#set! priority 105))
(".." @shady.plain (#set! priority 105))

; pub(crate)'s parentheses: rustPubScopeDelim -> Delimiter.
(visibility_modifier ["(" ")"] @shady.delimiter (#set! priority 105))

; Strings keep the string colour inside attributes.
((string_literal) @shady.attribute_string
  (#has-ancestor? @shady.attribute_string attribute_item inner_attribute_item)
  (#set! priority 106))

; Name( in patterns is rustFuncCall too: Err(e), State(s) => ...
(tuple_struct_pattern
  type: (identifier) @shady.call
  (#not-any-of? @shady.call "Some" "None" "Ok" "Err")
  (#set! priority 105))
(tuple_struct_pattern
  type: (scoped_identifier
    name: (identifier) @shady.call)
  (#not-any-of? @shady.call "Some" "None" "Ok" "Err")
  (#set! priority 105))

; dyn is a keyword (rustDynKeyword), not storage; panic! is rustPanic, while
; other macros, assert! and ? are rustMacro / rustAssert / rustQuestionMark.
("dyn" @shady.keyword (#set! priority 105))
((macro_invocation
  macro: (identifier) @shady.keyword)
  (#lua-match? @shady.keyword "^panic")
  (#set! priority 105))
((macro_invocation
  macro: (identifier) @_name
  "!" @shady.keyword)
  (#lua-match? @_name "^panic")
  (#set! priority 105))

; `use a as b`: as is rustOperator there too.
(use_as_clause "as" @shady.operator (#set! priority 105))

; self is rustSelf everywhere; crate and super are keywords outside use
; declarations, where rust.vim shows them as part of the module path.
((self) @shady.self (#set! priority 104))
([(crate) (super)] @shady.keyword
  (#not-has-ancestor? @shady.keyword use_declaration)
  (#set! priority 104))

; use foo::*: rustSigil. Ranges ..= and binding @ are plain.
(use_wildcard "*" @shady.sigil (#set! priority 105))
(["..=" "@"] @shady.plain (#set! priority 105))

; Tuple variant declarations Name(..) are rustFuncCall as well; function
; names are rustFuncName even when rust.vim would call them a type (fn u64).
(enum_variant
  name: (identifier) @shady.call
  body: (ordered_field_declaration_list)
  (#not-any-of? @shady.call "Some" "None" "Ok" "Err")
  (#set! priority 105))
(function_item name: (identifier) @shady.call (#set! priority 105))
(function_signature_item name: (identifier) @shady.call (#set! priority 105))

; <T as Trait>: rustOperator.
(bracketed_type ["<" ">"] @shady.operator (#set! priority 104))

; Variants written in type position (Ok::<T, E>): rustEnumVariant.
((type_identifier) @shady.variant
  (#any-of? @shady.variant "Some" "None" "Ok" "Err")
  (#set! priority 105))
