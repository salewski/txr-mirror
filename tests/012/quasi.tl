(load "../common")

(test
  (mapcar (ap (op (ret `@@@1-@@@rest`))) '((a b) (c d) (e f)))
  ("a-b" "c-d" "e-f"))

(test
  (let ((a "abc") (b 123))
    `@{b 12} @{b -12} @{a [0] 3} @{a [0..2] -5}`)
  "123                   123 a      ab")

(test
  (let ((a "abc") (b 123))
    [(ret `@1-@2-@@1-@@2-@{@1 -4}-@{@2 -4}`) a b])
  "abc-123-abc-123- abc- 123")

(test
  [(ret `@1-@rest`) 1 2 3 4]
  "1-2 3 4")

(test
  [(ret `@1-@@rest`) 1 2 3 4]
  "1-2 3 4")

(test
  [(ret [(ret `@1 @rest @@1 @@rest @@@rest @@@1`) 1 10]) 2 20]
  "1 10 1 10 20 2")

(test
  (let ((s))
    (mapcar (ret `@(push (inc @1) s)`) (range 0 2)))
  ("1" "2 1" "3 2 1"))

(test
  (symacrolet ((d "-"))
    (let ((s))
      (mapcar (ret `<@{(push (inc @1) s) d}>`) (range 0 2))))
  ("<1>" "<2-1>" "<3-2-1>"))

(test
  (symacrolet ((two 2))
    `@{two}abc`)
  "2abc")

(test
  (macrolet ((two () 2))
    `@(two)abc`)
  "2abc")

(let ((w '(1 2 -3 4)))
  (mtest
    `<<@~0,3f:w>>` "<<1.000 2.000 -3.000 4.000>>"
    `<<@~0,3f:{w ","}>>` "<<1.000,2.000,-3.000,4.000>>"
    `<<@~0,3f:{w "," 40}>>` "<<1.000,2.000,-3.000,4.000                >>"))

(let ((s "abcd"))
  (mtest
    `<<@~8,3a:s>>` "<<     abc>>"
    `<<@~8,3a:{s ":"}>>` "<< : : : : :a:b:c>>"))

(symacrolet ((n (sqrt 2)))
  (mtest
    `@~8,4f:(sqrt 2)` "  1.4142"
    `@~8,4f:n` "  1.4142"))


(compile-only
  (eval-only
    (compile-file (base-name *load-path*) "temp.tlo")
    (remove-path "temp.tlo")))
