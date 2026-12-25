;;; lint.el --- Check Emacs Lisp files  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with "make lint-emacs", which gives it the files to check.
;;
;; Byte-compiles each file, without keeping the result, and checks its
;; documentation with checkdoc.  Exits with an error if either has anything
;; to say.

;;; Code:

(require 'bytecomp)
(require 'checkdoc)

(let ((dir (make-temp-file "th-tts-lint-" t))
      (load-prefer-newer t)
      (failed nil))
  (unwind-protect
      (let ((byte-compile-error-on-warn t)
            (byte-compile-dest-file-function
             (lambda (file)
               (expand-file-name (concat (file-name-nondirectory file) "c") dir)))
            ;; checkdoc only shows warnings, it does not return them
            (note (lambda (&rest _) (setq failed t))))
        (dolist (file command-line-args-left)
          (message "Checking %s" file)
          (unless (eq (byte-compile-file file) t)
            (setq failed t))
          (advice-add 'display-warning :before note)
          (checkdoc-file file)
          (advice-remove 'display-warning note)))
    (delete-directory dir t))
  (kill-emacs (if failed 1 0)))

;;; lint.el ends here
