(load "../common")

(defvarl c :cee)
(defvarl a :eh)

(mtest
  (let ((a :up)) (let ((a :down)) (in-env-above a a))) :up
  (let ((a :up)) (let ((a :down)) (in-env-above a (in-env-above a a)))) :eh
  (let ((a :up)) (let ((a :down)) (in-env-above a (in-env-above c a)))) :error
  (let ((a :up)) (let ((a :down)) (in-env-above a (in-env-above nil a)))) :eh
  (let ((a :up)) (let ((a :down) b) (in-env-above b a))) :up
  (let ((a :up) b) (let ((a :down)) (in-env-above b a))) :eh
  (let ((a :up) b) (let ((a :down) b) (in-env-above b (in-env-above b a)))) :eh
  (let ((a :up)) (let ((a :down)) (in-env-above c a))) :error
  (let ((a :up)) (let ((a :down)) (in-env-above nil a))) :eh
  (let ((a :up) c) (let ((a :down)) (in-env-above c a))) :eh
  (let ((a :up) c) (let ((a :down) c) (in-env-above c a))) :up)

(mtest
  (let ((b 1)) (let ((a 2)) (symacrolet ((b 3)) (in-env-above a b)))) 1
  (symacrolet ((x 'y)) (let (a) (list (in-env-above a x) x))) (y y))
