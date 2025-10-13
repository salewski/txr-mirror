(load "../common")

(define-option-struct prog-opts nil
  (v   verbose :dec
       "Verbosity level. Higher values produce more chatter.")
  (nil help    :bool
       "List this help text.")
  (nil extra-help
       :bool
       "List help text with more detailed information.")
  (x   nil     :hex
       "The X factor: a number with a mysterious\ \
       interpretation, affecting the program\ \
       behavior in strange ways.")
       ;; undocumented Boolean:
  (z   nil)
  (nil cee     :cint
       "C style integer.")
  (g   gravity :float
       "Gravitational constant. This gives\ \
       the gravitational field\ \
       strength at the Earth's surface.")
  (l   lit     :str
       "A character string given in TXR Lisp notation.")
  (c   nil     upcase-str
       "Custom treatment: ARG is converted to uppercase.")
  (b   bool    :bool
       "A flag you can flip true."))

(mtest
  (new prog-opts)
  #S(prog-opts in-args nil out-args nil verbose nil help nil
               extra-help nil x nil z nil cee nil gravity nil
               lit nil c nil bool nil)
  (new prog-opts).sys:slot-hash
  #H(() ("extra-help" extra-help) ("x" x) ("z" z) ("cee" cee)
        ("c" c) ("verbose" verbose) ("bool" bool) ("help" help)
        ("lit" lit) ("gravity" gravity))
  (new prog-opts).sys:opt-desc-list
      (#S(opt-desc short "v" long "verbose"
                   helptext "Verbosity level. Higher values produce more chatter."
                   sys:arg-p t type :dec)
       #S(opt-desc short nil long "help"
                   helptext "List this help text."
                   sys:arg-p nil
                   type :bool)
       #S(opt-desc short nil long "extra-help"
                   helptext "List help text with more detailed information."
                   sys:arg-p nil type :bool)
       #S(opt-desc short "x" long nil
                   helptext "The X factor: a number with a mysterious interpretation, affecting the program behavior in strange ways."
                   sys:arg-p t type :hex)
       #S(opt-desc short "z" long nil
                   helptext nil sys:arg-p nil type :bool)
       #S(opt-desc short nil long "cee"
                   helptext "C style integer." sys:arg-p t
                   type :cint)
       #S(opt-desc short "g" long "gravity"
                   helptext "Gravitational constant. This gives the gravitational field strength at the Earth's surface."
                   sys:arg-p t type :float)
       #S(opt-desc short "l" long "lit"
                   helptext "A character string given in TXR Lisp notation."
                   sys:arg-p t type :str)
       #S(opt-desc short "c" long nil
                   helptext "Custom treatment: ARG is converted to uppercase."
                   sys:arg-p t type upcase-str)
       #S(opt-desc short "b" long "bool"
                   helptext "A flag you can flip true." sys:arg-p nil
                   type :bool)))

(define-option-struct prog-opts-2 nil
  (v   verbose :dec
       "Verbosity level. Higher values produce more chatter.")
  (nil help    :bool
       "List this help text.")
  (nil extra-help
       :bool
       "List help text with more detailed information.")
  (:usage name `@name [options] arg\n\
                \n\
                Lorem ipsum dolor sit amet, consectetur\ \
                adipiscing elit, sed do eiusmod tempor\ \
                incididunt ut labore et dolore magna aliqua. \ \
                Ut enim ad minim veniam, quis nostrud exercitation \ \
                ullamco laboris nisi ut aliquip ex ea commodo consequat.`))

(let ((o (new prog-opts-2)))
   o.(opthelp-with-usage "prog"))

(let ((o (new prog-opts))
      (args '#"--verbose 3 --help --extra-help -x AB \
               -z --cee 0xfF -g 9.81 -l abc -c upper -b --no-b"))
  o.(getopts args)
  (test o
        #S(prog-opts in-args ("--verbose" "3" "--help" "--extra-help" "-x" "AB" "-z" "--cee"
                              "0xfF" "-g" "9.81" "-l" "abc" "-c" "upper" "-b" "--no-b")
                     out-args nil verbose 3 help t extra-help t x 171 z t cee
                     255 gravity 9.81 lit "abc" c "UPPER" bool nil)))
