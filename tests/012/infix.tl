(load "../common")

(defmacro mtest-pif (:form f . pairs)
  (unless (evenp (len pairs))
    (compile-error f "even number of arguments required"))
  ^(mtest ,*(mappend (aret ^((parse-infix ',@1) ,@2)) (tuples 2 pairs))))

(mtest-pif
  nil nil
  (-) :error
  (=) :error
  (--) :error
  (++) :error
  (a -) :error
  (a =) :error
  (a) a
  (= b) (identity b)
  (++ a) (inc a)
  (-- a) (dec a)
  (= (-)) (identity (-))
  (++ (-)) (inc (-))
  (-- (-)) (dec (-)))

(defmacro mtest-pif-syms (:form f (var syms) . pairs)
  (unless (evenp (len pairs))
    (compile-error f "even number of arguments required"))
  ^(each ((,var ',syms))
     (mvtest ,*(mappend (aret ^((parse-infix ,@1) ,@2)) (tuples 2 pairs)))))

(mtest-pif-syms (fn (abs signum isqrt square zerop plusp minusp evenp oddp
                     sin cos tan asin acos atan log log2 log10 exp
                     sqrt width logcount cbrt erf erfc exp10 exp2 expm1
                     gamma lgamma log1p logb nearbyint rint significand
                     tgamma tofloat toint trunc floor ceil round lognot))
  ^(a ,fn) :error
  ^(,fn) :error
  ^(,fn b) ^(,fn b)
  ^(,fn (:)) ^(,fn (:))
  ^(,fn (: :)) ^(,fn (: :))
  ^(,fn a + b) ^(,fn (+ a b))
  ^(,fn ,fn ,fn a + b) ^(,fn (,fn (,fn (+ a b))))
  ^(,fn a + b + ,fn b + c) ^(+ (,fn (+ a b)) (,fn (+ b c)))
  ^(,fn a + b + - ,fn b + c) ^(+ (,fn (+ a b)) (- (,fn (+ b c))))
  ^(,fn a + b + ,fn - b + c) ^(+ (,fn (+ a b)) (,fn (+ (- b) c))))

(mtest-pif
  (a + b) (+ a b)
  (a + b + c) (+ (+ a b) c)
  (a + b * c) (+ a (* b c))
  (a * b + c) (+ (* a b) c)
  (a ** b * c + d) (+ (* (expt a b) c) d)
  (a ** b * c + d) (+ (* (expt a b) c) d)
  (x + a ** b * c + d) (+ (+ x (* (expt a b) c)) d)
  (x + a ** b ++ * c + d) (+ (+ x (* (expt a (pinc b)) c)) d)
  (x + -- a ** b ++ * c + d) (+ (+ x (* (expt (dec a) (pinc b)) c)) d))

(mtest-pif
  ([i]) [i]
  (a[i]) [a (i)]
  (a[i][j]) [[a (i)] (j)]
  (a[i][j][k]) [[[a (i)] (j)] (k)])

(mtest-pif
  (x ** a[i][j][k]) (expt x [[[a (i)] (j)] (k)])
  (x ** a[i][j][k] ++) (expt x (pinc [[[a (i)] (j)] (k)]))
  (x ** -- a[i][j][k]) (expt x (dec [[[a (i)] (j)] (k)]))
  (x ** -- a[i + y][j ++][-- k]) (expt x (dec [[[a (i + y)] (j ++)] (-- k)])))

(ifx
  (defun quadratic-roots (a b c)
    (let ((d (sqrt b * b - 4 * a * c)))
      (list ((- b + d) / 2 * a)
            ((- b - d) / 2 * a)))))

(mtest
  (quadratic-roots 1 0 -4) (2.0 -2.0)
  (quadratic-roots 1 2 1) (-1.0 -1.0))
