;;; run-shard.el --- Run one process's share of the tests  -*- lexical-binding: t; -*-

;;; Commentary:

;; Used by run-tests.sh, after loading the tests.  The environment variable
;; JOBS says how many processes there are, and SHARD which of them this is,
;; from 0.
;;
;; Each process deals out all tests in the same way, and runs those that go to
;; itself.  A test goes to the process with the least to do so far, slow ones
;; first and counting as much as 20 others.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)

(let* ((shard (string-to-number (getenv "SHARD")))
       (loads (make-vector (string-to-number (getenv "JOBS")) 0))
       (slow-p (lambda (test) (memq :slow (ert-test-tags test))))
       (tests (sort (ert-select-tests t t)
                    :key (lambda (test)
                           (cons (if (funcall slow-p test) 0 1) (ert-test-name test)))))
       (names (cl-loop for test in tests
                       for to = (seq-position loads (seq-min loads))
                       do (cl-incf (aref loads to) (if (funcall slow-p test) 20 1))
                       when (= to shard) collect (ert-test-name test))))
  ;; For run-tests.sh to check that all were run
  (message "Total: %d" (length tests))
  (ert-run-tests-batch-and-exit `(member ,@names)))

;;; run-shard.el ends here
