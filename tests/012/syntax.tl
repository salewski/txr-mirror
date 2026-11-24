(load "../common")

"top level literal"

".."

"."

#;(commented out list)
#;3.14
#;abc
#;.foo
#; .foo
#;a.b

'(#;.foo)
'(#; .foo)

(test
  #;(commented out list)
  #;3.14
  #;abc
  #;.foo
  #; .foo
  #;a.b
  42 42)

(mtest
   '(#;abc) nil
   '(#; abc 1) (1)
   '(0 #; abc 1) (0 1)
   '(0 #; abc) (0))

(mtest
   '(#; .abc) nil
   '(#; .abc 1) (1)
   '(0 #; .abc 1) (0 1)
   '(0 #; .abc) (0))

(mtest
  '(-,1) (- (sys:unquote 1))
  1,2 12
  1,,2 12
  1,,,2 12
  1,2,3 1,2,3
  -0,1 -1
  '(1,a) (1 (sys:unquote a)))

(mtest
  (read "#x,ff") :error
  (read "#o,1") :error
  (read "#b,1") :error
  '(#xff,ff,z) (65535 (sys:unquote z))
  '(#xff,ff,a) (1048570))

(mtest
  #xff,ff 65535
  #o7,7,7 511
  #b1101,1110 #xDE)

(mtest
  1,234,567.890,123E13 1234567.890123E13
  '(1.234,e+12) (1.234 (sys:unquote e+12))
  '(1.,234) (1.0 (sys:unquote 234)))

(mtest
  (read "0..1") (rcons 0 1)
  (read "0..1..2") (rcons 0 (rcons 1 2)))

(mtest
  (tostring '(rcons 0 1)) "0..1"
  (tostring '(rcons 0 (rcons 1 2))) "0..1..2"
  (tostring '(rcons (rcons 0 1) 2)) "(rcons 0..1 2)"
  (tostring '(rcons (rcons 0 1) (rcons 2 3))) "(rcons 0..1 2..3)")

(mtest
  '(a.b) (a.b)
  '(a .b) (a .b)
  '(a . b) (a . b)
  '(a. b) (a.b)
  '(a.(b)) (a.(b))
  '(a .(b)) (a .(b))
  '(a . (b)) (a . (b))
  '(a. (b)) (a.(b))
  '(a.?b) (a.?b)
  '(a .?b) (a .?b)
  '(a .? b) (a .? b)
  '(a.? b) (a.?b)
  '(a.?(b)) (a.?(b))
  '(a .?(b)) (a .?(b))
  '(a .? (b)) (a .? (b))
  '(a.? (b)) (a.?(b)))

(mtest
  (read "`@a`") (sys:quasi (sys:var a))
  (read "`@a@b`") (sys:quasi (sys:var a) (sys:var b))
  (read "`@~x:a`") (sys:quasi (sys:var a nil "~x"))
  (read "`@~x:{a}`") (sys:quasi (sys:var a nil "~x"))
  (read "`@~x:{a 3}`") (sys:quasi (sys:var a (3) "~x"))
  (read "`@~x:{a 1 2 [5]}`") (sys:quasi (sys:var a (1 2 [5]) "~x"))
  (read "`@*a`") (sys:quasi (sys:var a nil "*"))
  (read "`@*{a}`") (sys:quasi (sys:var a nil "*"))
  (read "`@*{a 3}`") (sys:quasi (sys:var a (3) "*"))
  (read "`@*{a 1 2 [5]}`") (sys:quasi (sys:var a (1 2 [5]) "*")))

(mtest
  (tostring '`@a`) "`@a`"
  (tostring '`@a@b`) "`@a@b`"
  (tostring '`@~x:a`) "`@~x:a`"
  (tostring '`@~x:{a}`) "`@~x:a`"
  (tostring '`@~x:{a 3}`) "`@~x:{a 3}`"
  (tostring '`@~x:{a 1 2 [5]}`) "`@~x:{a 1 2 [5]}`"
  (tostring '`@*a`) "`@*a`"
  (tostring '`@*{a}`) "`@*a`"
  (tostring '`@*{a 3}`) "`@*{a 3}`"
  (tostring '`@*{a 1 2 [5]}`) "`@*{a 1 2 [5]}`")
