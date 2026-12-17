;; extends
; Captures Shady needs to match its regex Go syntax where the default query
; uses one capture for tokens Shady colours differently. The @shady.* groups
; are only linked by after/colors/shady.vim; elsewhere they have no colour, so
; the default captures underneath still apply (e.g. in Exposed).

; case and default are goLabel, not conditionals like switch and if.
(expression_case "case" @shady.label (#set! priority 105))
(type_case "case" @shady.label (#set! priority 105))
(communication_case "case" @shady.label (#set! priority 105))
(default_case "default" @shady.label (#set! priority 105))

; Builtin type names are keywords in go.vim (goType, goSignedInts, ...)
; wherever they appear, e.g. conversions like float64(x) or string(b).
([(identifier) (type_identifier) (field_identifier)] @shady.std_type
  (#any-of? @shady.std_type
    "chan" "map" "bool" "string" "error" "any" "comparable"
    "int" "int8" "int16" "int32" "int64" "rune"
    "byte" "uint" "uint8" "uint16" "uint32" "uint64" "uintptr"
    "float32" "float64" "complex64" "complex128")
  (#set! priority 104))
