#!txr --lisp

;;
;; This program is intended to be installed as .git/hooks/post-checkout.
;; It caches the build configuration for the current commit, and restores
;; it for the new commit, if possible.
;;

;; People have git hook directories which are shared among different
;; repos; we only want to fire for txr.
(unless (ends-with "txr" (pwd))
  (exit))

(defvarl %files% '#"reconfigure config.h config.make")
(defvarl %cachedir% ".config-cache")

(defun try-save-current-config (sha)
  (when [all %files% path-exists-p]
    (let ((dir (path-cat %cachedir% sha)))
      (ensure-dir dir)
      (copy-files %files% dir t))))

(defun try-restore-new-config (sha)
  (let* ((dir (path-cat %cachedir% sha))
         (files [map (op path-cat dir) %files%]))
    (when [all files path-exists-p]
      (copy-files files "." t)
      (put-line `restored cached configuration for @sha`))))

(match-case *args*
  (@(require (@prevsha @newsha @nil) 
             (nequal prevsha newsha))
   (try-save-current-config prevsha)
   (try-restore-new-config newsha)))
