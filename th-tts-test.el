;;; th-tts-test.el --- Tests for th-tts  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with
;;   emacs -Q --batch -L . -l th-tts-test.el -f ert-run-tests-batch-and-exit
;;
;; Tests tagged `:integration' talk to live servers and are skipped when the
;; server is not reachable: Kokoro-FastAPI on 127.0.0.1:8880 and lemonade on
;; localhost:13305 (the presets' defaults).  No audio is played: sessions use
;; a stub frontend.

;;; Code:

(require 'ert)
(require 'json)
(require 'th-tts)

;;;; Helpers

(defun th-tts-test--wait (pred &optional seconds)
  "Process events until PRED returns non-nil or SECONDS (default 30) pass."
  (let ((deadline (+ (float-time) (or seconds 30))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun th-tts-test--reachable-p (url)
  "Non-nil if URL answers 2xx within two seconds."
  (zerop (call-process "curl" nil nil nil "-s" "-f" "-m" "2" "-o" "/dev/null" url)))

(defun th-tts-test--payload (backend voice)
  "BACKEND's request payload for VOICE, parsed back into an alist."
  (json-read-from-string
   (th-tts--openai-payload backend "hi" (list :voice voice :speed 1 :format "wav"))))

(defun th-tts-test--done-process (callback &optional err)
  "Return a short-lived process whose sentinel calls CALLBACK with ERR."
  (make-process :name "th-tts-test-stub" :command '("true") :noquery t
                :sentinel (lambda (_p _e) (funcall callback err))))

(cl-defstruct (th-tts-test-stub (:include th-tts-backend)
                                (:constructor th-tts-test-stub-create))
  "A backend recording the settings of each request."
  (requests nil))

(cl-defmethod th-tts-generate ((backend th-tts-test-stub) text _file settings callback)
  "Record TEXT and SETTINGS in BACKEND, then succeed via CALLBACK."
  (push (cons text settings) (th-tts-test-stub-requests backend))
  (th-tts-test--done-process callback))

(defun th-tts-test--stub-play (_file callback)
  "Stub frontend: finish playing at once, calling CALLBACK."
  (th-tts-test--done-process callback))

(defmacro th-tts-test--with-session-env (&rest body)
  "Run BODY with a fresh session state, the stub frontend and globals restored."
  (declare (indent 0))
  `(let ((th-tts--current-session nil)
         (th-tts-frontend 'stub)
         (th-tts-frontend-play-function-alist '((stub . th-tts-test--stub-play)))
         (th-tts-enable-automode nil)
         (th-tts-voice nil)
         (th-tts-current-backend nil))
     (unwind-protect (progn ,@body)
       (th-tts-stop))))

(defun th-tts-test--run-session (buffer)
  "Read BUFFER from another buffer and wait until the session has played out."
  (with-current-buffer buffer (th-tts-read))
  (th-tts-test--wait
   (lambda ()
     (let ((s th-tts--current-session))
       (and (eq (th-tts--session-status s) 'paused)
            (= (th-tts--session-current-chunk-index s)
               (1- (length (th-tts--session-chunks s))))
            (cl-every (lambda (c) (memq (th-tts--chunk-status c) '(ready error)))
                      (th-tts--session-chunks s)))))))

(defconst th-tts-test--text
  "The first sentence.  The second sentence.  The third and last sentence."
  "Three sentences, double-spaced for the default `sentence-end-double-space'.")

;;;; Presets and payloads

(ert-deftest th-tts-test-preset-args-override ()
  (let ((b (th-tts-make-lemonade :url "http://x:1" :name "other")))
    (should (equal (th-tts-openai-url b) "http://x:1"))
    (should (equal (th-tts-backend-name b) "other"))
    (should (equal (th-tts-openai-model b) "kokoro-v1"))))

(ert-deftest th-tts-test-payloads ()
  (let ((p (th-tts-test--payload (th-tts-make-kokoro-fastapi) "bf_emma")))
    (should (equal (alist-get 'voice p) "bf_emma"))
    (should (equal (alist-get 'lang_code p) "b")))
  (should-not (assq 'lang_code (th-tts-test--payload (th-tts-make-lemonade) "af_heart")))
  (let ((p (th-tts-test--payload (th-tts-make-lemonade-voice-design) "a deep voice")))
    (should (equal (alist-get 'voice_design_description p) "a deep voice"))
    (should-not (assq 'voice p))))

(ert-deftest th-tts-test-error-messages ()
  (should (equal (th-tts--error-message "{\"error\":{\"message\":\"no model\"}}") "no model"))
  (should (equal (th-tts--error-message "{\"error\":\"bad key\"}") "bad key"))
  (should (equal (th-tts--error-message
                  "{\"detail\":{\"error\":\"validation_error\",\"message\":\"Voice 'x' not found\"}}")
                 "Voice 'x' not found"))
  (should (equal (th-tts--error-message "{\"detail\":\"Not Found\"}") "Not Found"))
  (should (equal (th-tts--error-message "{\"detail\":[{\"msg\":\"a\"},{\"msg\":\"b\"}]}") "a; b"))
  (should (equal (th-tts--error-message " <html>oops</html>\n") "<html>oops</html>"))
  (should-not (th-tts--error-message "")))

;;;; Settings and backend selection

(ert-deftest th-tts-test-effective-voice ()
  (let ((b (th-tts-make-lemonade))
        (th-tts-voice nil))
    (should (equal (th-tts--effective-voice b) "af_heart"))
    (with-temp-buffer
      (setq-local th-tts-voice "bm_george")
      (should (equal (plist-get (th-tts--resolve-settings b) :voice) "bm_george")))
    ;; a voice the backend does not offer falls back to its default
    (let ((th-tts-voice "a pirate"))
      (should (equal (plist-get (th-tts--resolve-settings b) :voice) "af_heart")))
    ;; free-text backends take any voice
    (let ((th-tts-voice "a pirate"))
      (should (equal (th-tts--effective-voice (th-tts-make-lemonade-voice-design))
                     "a pirate")))))

(ert-deftest th-tts-test-select-backend ()
  (let* ((a (th-tts-make-kokoro-fastapi))
         (b (th-tts-make-lemonade-voice-design))
         (th-tts-backends (list a b))
         (th-tts-current-backend nil)
         (th-tts-voice "bm_george"))
    (should (eq (th-tts--backend) a))
    (with-temp-buffer
      (setq-local th-tts-voice "am_adam")
      (th-tts-select-backend "lemonade-moss" t)
      (should (eq (th-tts--backend) b))
      (should-not (local-variable-p 'th-tts-voice))
      (should (equal th-tts-voice "bm_george")))
    (should (eq (th-tts--backend) a))
    (th-tts-select-backend "lemonade-moss")
    (should (eq (th-tts--backend) b))
    (should-not th-tts-voice)
    (should-error (th-tts-select-backend "nope") :type 'user-error))
  (let ((th-tts-backends nil) (th-tts-current-backend nil))
    (should-error (th-tts--backend) :type 'user-error)
    (should-not (th-tts--backend t))))

(ert-deftest th-tts-test-ui-controls ()
  (let ((th-tts-current-backend nil) (th-tts-speed 1.3) (th-tts-voice nil))
    (let ((th-tts-backends (list (th-tts-make-lemonade))))
      (should (equal (substring-no-properties (th-tts--ui-controls))
                     "[lemonade] [Voice: af_heart] [Speed: 1.3]")))
    (let ((th-tts-backends (list (th-tts-make-lemonade-voice-design)))
          (th-tts-voice "a calm, deep male narrator with a slight rasp"))
      (should (string-match-p (rx "[Voice: a calm, deep male narrator wi…]")
                              (substring-no-properties (th-tts--ui-controls)))))
    (let ((th-tts-backends nil))
      (should (equal (substring-no-properties (th-tts--ui-controls)) "[no backend]")))))

;;;; Sessions (stub backend)

(ert-deftest th-tts-test-session-uses-session-buffer-settings ()
  "Every chunk, not only the first, gets the session buffer's local settings."
  (th-tts-test--with-session-env
    (let* ((stub (th-tts-test-stub-create :name "stub" :voices '("v1" "v2")
                                          :default-voice "v1"))
           (th-tts-backends (list stub)))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (setq-local th-tts-voice "v2")
        (setq-local th-tts-speed 0.8)
        (let ((src (current-buffer)))
          (with-temp-buffer             ; read from a different current buffer
            (should (th-tts-test--run-session src))))
        (let ((reqs (reverse (th-tts-test-stub-requests stub))))
          (should (equal (mapcar #'car reqs)
                         '("The first sentence." "The second sentence."
                           "The third and last sentence.")))
          (dolist (r reqs)
            (should (equal (plist-get (cdr r) :voice) "v2"))
            (should (equal (plist-get (cdr r) :speed) 0.8))))))))

(ert-deftest th-tts-test-set-voice ()
  "Voice completion shows formatted names, sorted, and stores the voice id."
  (let ((th-tts-backends (list (th-tts-make-lemonade)))
        (th-tts-current-backend nil)
        (th-tts-voice nil)
        table)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt tbl &rest _)
                 (setq table tbl)
                 "[British English] [Male] George")))
      (with-temp-buffer
        (th-tts-set-voice t)
        (should (equal th-tts-voice "bm_george"))))
    (should-not th-tts-voice)
    (let ((sort-fn (completion-metadata-get (completion-metadata "" table nil)
                                            'display-sort-function)))
      (should (equal (funcall sort-fn (list "b" "c" "a")) '("a" "b" "c"))))
    (should (member "[American English] [Female] Heart"
                    (all-completions "" table)))))

;;;; Integration with live servers

(ert-deftest th-tts-test-kokoro-fastapi-live ()
  :tags '(:integration)
  (skip-unless (th-tts-test--reachable-p "http://127.0.0.1:8880/health"))
  (let ((b (th-tts-make-kokoro-fastapi)) health)
    (th-tts-server-check-health b (lambda (e) (setq health (list e))))
    (should (th-tts-test--wait (lambda () health)))
    (should (equal health '(nil)))
    ;; success
    (let ((f (make-temp-file "th-tts-test-" nil ".wav")) res)
      (unwind-protect
          (progn
            (should (processp (th-tts-generate b "Hello there." f
                                               '(:voice "bf_emma" :speed 1.1 :format "wav")
                                               (lambda (e) (setq res (list e))))))
            (should (th-tts-test--wait (lambda () res)))
            (should (equal res '(nil)))
            (should (> (file-attribute-size (file-attributes f)) 1000)))
        (when (file-exists-p f) (delete-file f))))
    ;; FastAPI errors reach the callback: {"detail": {"message": ...}} for an
    ;; unknown voice, {"detail": [{"msg": ...}]} for a bad lang_code
    (dolist (case '(("af_nope" . "Voice 'af_nope' not found")
                    ("xx_nope" . "unsupported lang_code 'x'")))
      (let ((f (make-temp-file "th-tts-test-" nil ".wav")) res)
        (th-tts-generate b "Hi." f (list :voice (car case) :speed 1 :format "wav")
                         (lambda (e) (setq res (list e))))
        (should (th-tts-test--wait (lambda () res)))
        (should (string-match-p (regexp-quote (cdr case)) (car res)))))))

(ert-deftest th-tts-test-lemonade-live ()
  :tags '(:integration)
  (skip-unless (th-tts-test--reachable-p "http://localhost:13305/v1/health"))
  (let ((b (th-tts-make-lemonade)) health)
    (th-tts-server-check-health b (lambda (e) (setq health (list e))))
    (should (th-tts-test--wait (lambda () health)))
    (should (equal health '(nil)))
    ;; lemonade serves its web UI at /health: a 200 that must not be trusted
    (should (th-tts-test--reachable-p "http://localhost:13305/health"))
    (let ((f (make-temp-file "th-tts-test-" nil ".wav")) res)
      (th-tts-generate (th-tts-make-lemonade :model "no-such-model") "Hi." f
                       '(:voice "af_heart" :speed 1 :format "wav")
                       (lambda (e) (setq res (list e))))
      (should (th-tts-test--wait (lambda () res)))
      (should (string-match-p "no-such-model" (car res))))))

(ert-deftest th-tts-test-session-live ()
  "A whole session against Kokoro-FastAPI, with a buffer-local voice."
  :tags '(:integration)
  (skip-unless (th-tts-test--reachable-p "http://127.0.0.1:8880/health"))
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-make-kokoro-fastapi))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (setq-local th-tts-voice "bm_george")
        (let ((src (current-buffer)))
          (with-temp-buffer
            (should (th-tts-test--run-session src))))
        (cl-loop for c across (th-tts--session-chunks th-tts--current-session)
                 do (should (eq (th-tts--chunk-status c) 'ready))
                 do (should (> (file-attribute-size
                                (file-attributes (th-tts--chunk-file c)))
                               1000)))))))

(provide 'th-tts-test)
;;; th-tts-test.el ends here
