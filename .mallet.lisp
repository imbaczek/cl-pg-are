(:mallet-config
 (:extends :default)
 (:ignore "**/.mallet.lisp")

 ;; Sequential bindings are idiomatic here, and the reader alone cannot
 ;; determine whether a cleanup or fallback intentionally uses IGNORE-ERRORS.
 (:disable :needless-let*)
 (:disable :no-ignore-errors)

 ;; Macrolet bodies hide references to these outer bindings from the reader.
 (:for-paths ("are.lisp" "scan.lisp" "simd.lisp")
             (:enable :unused-variables :severity :info))

 ;; Regex string literals in tests intentionally contain literal tab characters.
 (:for-paths ("tests.lisp")
             (:enable :no-tabs :severity :info)))
