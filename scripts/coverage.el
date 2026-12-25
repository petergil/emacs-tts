;;; coverage.el --- Report what code the tests run  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with "make coverage", which gives it the files to measure.
;;
;; Shows how many of the expressions in each file the tests ran at least
;; once, and the lines of those they did not.  That code was run does not mean
;; that a test would notice if it did the wrong thing.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'testcover)

(defun th-tts-coverage--definitions (buffer)
  "Return what was run of each definition in BUFFER, in order.
A list of (LINE NAME TOTAL MISSED-LINES), with one of MISSED-LINES for
each expression that was not run.  Uses data that Edebug keeps for
testcover in symbol properties."
  (let (definitions)
    (mapatoms
     (lambda (symbol)
       (pcase (get symbol 'edebug)
         ((and `(,(and mark (pred markerp)) ,_ ,offsets . ,_)
               (guard (eq (marker-buffer mark) buffer))
               (let (and coverage (pred vectorp)) (get symbol 'edebug-coverage)))
          (with-current-buffer buffer
            (push (list (line-number-at-pos mark t) symbol (length coverage)
                        (cl-loop for state across coverage
                                 for offset across offsets
                                 when (eq state 'edebug-unknown)
                                 collect (line-number-at-pos (+ mark offset) t)))
                  definitions))))))
    (sort definitions :key #'car)))

(defun th-tts-coverage--report (file)
  "Print the coverage of FILE, which must have been instrumented."
  (let* ((definitions (th-tts-coverage--definitions (find-buffer-visiting file)))
         (total (cl-loop for (_ _ n _) in definitions sum n))
         (missed (cl-loop for (_ _ _ lines) in definitions sum (length lines))))
    (when (zerop total)
      (error "No coverage data for %s" file))
    (princ (format "%s: %d of %d expressions run (%.1f%%)\n"
                   file (- total missed) total (/ (* 100.0 (- total missed)) total)))
    (pcase-dolist (`(,line ,name ,_ ,lines) definitions)
      (when lines
        (princ (format "  %s:%d: %s, not run: line %s\n" file line name
                       (mapconcat #'number-to-string
                                  (sort (delete-dups lines)) ", ")))))))

(let ((files command-line-args-left)
      (load-prefer-newer t)
      ;; Never returns either, which otherwise looks as if it was not run
      (testcover-noreturn-functions (cons 'user-error testcover-noreturn-functions))
      stats)
  (setq command-line-args-left nil)
  (let ((inhibit-message t))
    (dolist (file files)
      (testcover-start (expand-file-name file)))
    (load (expand-file-name "th-tts-test.el"))
    (setq stats (ert-run-tests-batch)))
  (mapc #'th-tts-coverage--report files)
  (unless (zerop (ert-stats-skipped stats))
    (princ (format "%d tests were skipped, for example as a server was not running.\n"
                   (ert-stats-skipped stats))))
  (unless (zerop (ert-stats-completed-unexpected stats))
    (princ (format "%d tests FAILED, see \"make test\".\n"
                   (ert-stats-completed-unexpected stats)))
    (kill-emacs 1)))

;;; coverage.el ends here
