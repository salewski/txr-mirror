(load "../common")

(defun-match pico-style-expand-hook
  ((@(as form (@obj . @rest)) @nil nil)
   (if (constantp obj)
     ^(quote ,form)
      form))
  ((@form @nil @nil) form))

(defmacro pico-style (:env env . body)
  (let ((*expand-hook* [expand-hook-combine *expand-hook*
                                            pico-style-expand-hook]))
    (expand ^(progn ,*body) env)))

(mtest
  (pico-style (1 2 3)) (1 2 3)
  (pico-style (let ((a 0)) (cons a (1 2 3)))) (0 1 2 3))
