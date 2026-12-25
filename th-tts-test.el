;;; th-tts-test.el --- Tests for th-tts  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with "make test", or see the README for running them in one Emacs.
;;
;; Tests tagged `:slow' take about 0.4 seconds or more; "make test" spreads
;; them over its processes, and gives those fewer other tests.
;;
;; Tests tagged `:integration' talk to live servers and are skipped when the
;; server is not reachable: Kokoro-FastAPI on 127.0.0.1:8880 and lemonade on
;; localhost:13305 (the presets' defaults).  No audio is played: sessions use
;; a stub player.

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

(defun th-tts-test--done-process (callback &optional command)
  "Run COMMAND (default \"true\"); its sentinel calls CALLBACK like real ones.
That is, with nil when it finished and the event otherwise (e.g. killed)."
  (make-process :name "th-tts-test-stub" :command (or command '("true")) :noquery t
                :sentinel (lambda (_p event)
                            (funcall callback (unless (string= event "finished\n")
                                                (string-trim event))))))

(cl-defstruct (th-tts-test-stub (:include th-tts-backend)
                                (:constructor th-tts-test-stub-create))
  "A backend recording the settings of each request."
  (requests nil)
  (command nil :documentation "Command standing in for synthesis; nil for \"true\"."))

(cl-defmethod th-tts-generate ((backend th-tts-test-stub) text file settings callback)
  "Record TEXT and SETTINGS in BACKEND, write FILE, then report to CALLBACK."
  (push (cons text settings) (th-tts-test-stub-requests backend))
  (with-temp-file file (insert "not really audio"))
  (th-tts-test--done-process callback (th-tts-test-stub-command backend)))

(defvar th-tts-test--play-command nil
  "Command standing in for playback; nil for \"true\".")

(defun th-tts-test--stub-play (_file callback)
  "Stub player: run `th-tts-test--play-command', then call CALLBACK."
  (th-tts-test--done-process callback th-tts-test--play-command))

(defmacro th-tts-test--with-session-env (&rest body)
  "Run BODY with a fresh session state, the stub player and globals restored."
  (declare (indent 0))
  `(let ((th-tts--current-session nil)
         (th-tts-play-function #'th-tts-test--stub-play)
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

(defun th-tts-test--chunk-texts ()
  "The texts of the current session's chunks."
  (mapcar #'th-tts--chunk-text (th-tts--session-chunks th-tts--current-session)))

(defconst th-tts-test--text
  "The first sentence.  The second sentence.  The third and last sentence."
  "Three sentences, double-spaced for the default `sentence-end-double-space'.")

;;;; Presets and payloads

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
                     "[lemonade] [♪ af_heart] [» 1.3]")))
    (let ((th-tts-backends (list (th-tts-make-lemonade-voice-design)))
          (th-tts-voice "a calm, deep male narrator with a slight rasp"))
      (should (string-match-p (rx "[♪ a calm, deep male narrator wi…]")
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

;;;; Sentence splitting

(ert-deftest th-tts-test-split-trailing-whitespace ()
  "Trailing whitespace yields no chunk of its own."
  (with-temp-buffer
    (insert "One.  Two.\n\n  \n")
    (should (equal (th-tts--split-into-sentences (point-min) (point-max))
                   '(("One." 1 5) ("Two." 7 11))))))

(ert-deftest th-tts-test-wrapped-sentence-is-one-line ()
  "A sentence wrapped over lines is sent without newlines, still highlighted whole."
  (should (equal (th-tts--preprocess-collapse-whitespace "a\n  b \t\n\nc  d")
                 "a b c d"))
  (with-temp-buffer
    (insert "First line of a sentence,\n   wrapped onto [[https://example.org][a\nlink]] here.")
    (should (equal (th-tts--split-into-sentences (point-min) (point-max))
                   `(("First line of a sentence, wrapped onto a link here."
                      1 ,(point-max)))))))

(ert-deftest th-tts-test-sentence-end-double-space ()
  "`th-tts-sentence-end-double-space' decides where sentences end."
  (cl-flet ((chunks (text buffer-setting option)
              (with-temp-buffer
                (insert text)
                (setq-local sentence-end-double-space buffer-setting)
                (let ((th-tts-sentence-end-double-space option))
                  (mapcar #'car (th-tts--split-into-sentences (point-min) (point-max)))))))
    (let ((single "This is one. Dr. Who is two. This is three.")
          (double "This is one.  Dr. Who is two.  This is three."))
      ;; `buffer' follows the buffer-local setting
      (should (equal (chunks single nil 'buffer)
                     '("This is one." "Dr. Who is two." "This is three.")))
      (should (equal (chunks single t 'buffer) (list single)))
      ;; nil and t override it either way
      (should (equal (chunks single t nil)
                     '("This is one." "Dr. Who is two." "This is three.")))
      (should (equal (chunks single nil t) (list single)))
      ;; double-spaced text splits only at sentence ends with t
      (should (equal (chunks double nil t)
                     '("This is one." "Dr. Who is two." "This is three."))))))

(ert-deftest th-tts-test-read-sentence-single-spaced ()
  "`th-tts-read-sentence' follows the option too."
  (with-temp-buffer
    (insert "This is one. This is two. This is three.")
    (goto-char (point-min))
    (search-forward "is two")
    (cl-flet ((sentence (option)
                (let ((th-tts-sentence-end-double-space option))
                  (pcase-let ((`(,beg . ,end) (th-tts--sentence-bounds)))
                    (buffer-substring-no-properties beg end)))))
      (should (equal (sentence nil) "This is two."))
      (should (equal (sentence t) "This is one. This is two. This is three.")))))

;;;; Abbreviations

(defun th-tts-test--split-single-spaced (text &optional mode)
  "Chunk texts of TEXT in MODE (default `text-mode'), one space ending sentences."
  (with-temp-buffer
    (insert text)
    (funcall (or mode #'text-mode))
    (let ((th-tts-sentence-end-double-space nil))
      (mapcar #'car (th-tts--split-into-sentences (point-min) (point-max))))))

(ert-deftest th-tts-test-abbreviations-do-not-end-sentences ()
  (pcase-dolist
      (`(,text . ,chunks)
       '(("Dr. Who met Mr. Smith. They talked."
          "Dr. Who met Mr. Smith." "They talked.")
         ;; single letters with periods, without being listed
         ("Use e.g. a list, i.e. this one. Done."
          "Use e.g. a list, i.e. this one." "Done.")
         ("The U.S. economy grew. J. R. R. Tolkien wrote it."
          "The U.S. economy grew." "J. R. R. Tolkien wrote it.")
         ("See Fig. 3 for details. Next sentence."
          "See Fig. 3 for details." "Next sentence.")
         ;; case-insensitive, and within parentheses
         ("Ask the DR. tomorrow (cf. above). Then go."
          "Ask the DR. tomorrow (cf. above)." "Then go.")
         ;; Swedish, with inner periods
         ("Det finns t.ex. äpplen, bl.a. röda, s.k. äpplen. Slut."
          "Det finns t.ex. äpplen, bl.a. röda, s.k. äpplen." "Slut.")
         ;; a number at a sentence end is not an abbreviation
         ("In 2020. Then 2021." "In 2020." "Then 2021.")
         ;; a word merely ending like one is not either: "Gen" in "Origen"
         ("Read Origen. Then rest." "Read Origen." "Then rest.")
         ;; the accepted cost: a real sentence end that looks like one
         ("Fruit, nuts, etc. Then more." "Fruit, nuts, etc. Then more.")
         ;; wrapped over lines within a paragraph
         ("He met Dr.\nWho. Bye." "He met Dr. Who." "Bye.")
         ;; numbered list items: the number stays with its item (a colon
         ;; does not end a sentence, so "Steps:" joins the first one)
         ("Steps:\n1. First step here.\n2. Second step."
          "Steps: 1. First step here." "2. Second step.")))
    (should (equal (cons text (th-tts-test--split-single-spaced text))
                   (cons text chunks)))))

(ert-deftest th-tts-test-abbreviations-respect-blocks ()
  "An abbreviation at the end of a block does not join the next one."
  (should (equal (th-tts-test--split-single-spaced "Ends with etc.\n\nNew paragraph.")
                 '("Ends with etc." "New paragraph.")))
  (should (equal (th-tts-test--split-single-spaced "Ends with etc.") '("Ends with etc.")))
  ;; an Org heading, and a line before a list item or between items
  (should (equal (th-tts-test--split-single-spaced
                  "* Heading with Dr.\nBody text etc.\n- item e.g.\n- next item\n"
                  #'org-mode)
                 '("Heading with Dr." "Body text etc." "- item e.g." "- next item")))
  ;; a list item wrapped onto a continuation line still continues
  (should (equal (th-tts-test--split-single-spaced "- item with e.g.\n  more text. End.\n"
                                                   #'org-mode)
                 '("- item with e.g. more text." "End."))))

(ert-deftest th-tts-test-abbreviations-search-back ()
  "The search for an abbreviation goes back far enough, but not over the line.
On a long line, that would make splitting it slow."
  (let ((th-tts-abbreviations '("Foo" "long abbreviation"))
        (limits nil))
    (with-temp-buffer
      (insert (make-string 1000 ?x))
      (dolist (word '("Foo" "long abbreviation" "U.S.S.R" "word"))
        (insert " " word ".")
        (cl-letf* ((looking-back (symbol-function 'looking-back))
                   ((symbol-function 'looking-back)
                    (lambda (regexp limit &optional greedy)
                      (push (- (point) limit) limits)
                      (funcall looking-back regexp limit greedy))))
          (should (eq (and (th-tts--abbreviation-before-point-p) t)
                      (not (equal word "word")))))))
    (should limits)
    (should (< (apply #'max limits) 30))))

(ert-deftest th-tts-test-abbreviations-custom-list ()
  (let ((th-tts-abbreviations '("Foo")))
    (should (equal (th-tts-test--split-single-spaced "A Foo. bar. Dr. Who.")
                   '("A Foo. bar." "Dr." "Who.")))))

(ert-deftest th-tts-test-abbreviations-regexp-is-reused ()
  "The regexp is made once, and again only when the list changes."
  (let ((th-tts-abbreviations (list "Foo"))
        (th-tts--regexp-cache nil)
        (text "A Foo. bar. A Baz. bar. End.")
        (made 0))
    (cl-letf* ((regexp-opt (symbol-function 'regexp-opt))
               ((symbol-function 'regexp-opt)
                (lambda (&rest args) (cl-incf made) (apply regexp-opt args))))
      (dotimes (_ 2)
        (should (equal (th-tts-test--split-single-spaced text)
                       '("A Foo. bar." "A Baz." "bar." "End."))))
      (should (= made 1))
      ;; changed in place
      (setcar th-tts-abbreviations "Baz")
      (should (equal (th-tts-test--split-single-spaced text)
                     '("A Foo." "bar." "A Baz. bar." "End.")))
      (should (= made 2))
      (let ((th-tts-abbreviations nil))
        (should (equal (th-tts-test--split-single-spaced text)
                       '("A Foo." "bar." "A Baz." "bar." "End.")))))))

(ert-deftest th-tts-test-sentence-bounds-over-abbreviations ()
  "`th-tts-read-sentence' reads the whole sentence, from any part of it."
  (with-temp-buffer
    (insert "First one. Dr. Who met Mr. Smith. Last one.")
    (let ((th-tts-sentence-end-double-space nil))
      (dolist (at '("Dr" "Who" "Mr" "Smith"))
        (goto-char (point-min))
        (search-forward at)
        (pcase-let ((`(,beg . ,end) (th-tts--sentence-bounds)))
          (should (equal (cons at (buffer-substring-no-properties beg end))
                         (cons at "Dr. Who met Mr. Smith.")))))
      ;; with the prefix argument, right after it
      (goto-char (point-min))
      (search-forward "Smith.")
      (pcase-let ((`(,beg . ,end) (th-tts--sentence-bounds t)))
        (should (equal (buffer-substring-no-properties beg end)
                       "Dr. Who met Mr. Smith."))))))

;;;; Text properties and Org markup

(defun th-tts-test--org-texts (text &optional from to)
  "Chunk texts of TEXT in an Org buffer, from FROM to TO, strings in it.
FROM is where the first match starts, TO where the next one after ends."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (setq-local font-lock-mode t)
    (goto-char (point-min))
    (let* ((beg (if from (progn (search-forward from) (match-beginning 0)) (point-min)))
           (end (if to (progn (goto-char beg) (search-forward to)) (point-max)))
           (th-tts-sentence-end-double-space nil)
           (entries (th-tts--split-text beg end)))
      ;; in order, not overlapping, and within the text asked for
      (let ((pos beg))
        (pcase-dolist (`(,_ ,entry-beg ,entry-end) entries)
          (should (<= pos entry-beg entry-end end))
          (setq pos entry-end)))
      (mapcar #'car entries))))

(ert-deftest th-tts-test-preprocessing-sees-properties ()
  "Functions get faces and source bounds; the result has no properties."
  (with-temp-buffer
    (insert "  (foo) ; note\n")
    (emacs-lisp-mode)
    (setq-local font-lock-mode t)
    (let* (seen
           (th-tts-preprocessing-functions
            (list (lambda (text)
                    ;; also called for the empty rest of the buffer
                    (unless seen
                      (setq seen (list (get-text-property (string-search "note" text)
                                                          'face text)
                                       th-tts-source-bounds
                                       (buffer-substring-no-properties
                                        (car th-tts-source-bounds)
                                        (cdr th-tts-source-bounds)))))
                    text)))
           (chunks (th-tts--split-text (point-min) (point-max))))
      (should (equal seen '(font-lock-comment-face (3 . 15) "(foo) ; note")))
      (should (equal-including-properties (caar chunks) "(foo) ; note"))
      (should-not th-tts-source-bounds))))

(ert-deftest th-tts-test-no-fontification-when-turned-off ()
  (with-temp-buffer
    (insert "; note\n")
    (emacs-lisp-mode)
    (setq-local font-lock-mode nil)
    (th-tts--split-text (point-min) (point-max))
    (should-not (get-text-property 3 'face))))

(ert-deftest th-tts-test-org-markup ()
  (pcase-dolist
      (`(,text . ,chunks)
       '(("#+TITLE: My notes\n#+AUTHOR: Someone\n\nIntro here."
          "TITLE: My notes. AUTHOR: Someone. Intro here.")
         ("#+FILETAGS: :a:b:\n" "FILETAGS: a, b.")
         ("* Heading\n:PROPERTIES:\n:CUSTOM_ID: x-y\n:Effort:   1:30\n:END:\nBody."
          "Heading. CUSTOM ID: x-y. Effort: 1 hour 30 minutes." "Body.")
         ("** TODO Heading   :work:home:\nBody." "TODO Heading, work, home. Body.")
         ("Is *bold /and italic/* or =*code*= ok?" "Is bold and italic or *code* ok?")
         ("*Bold* first." "Bold first.")
         ("Some /italic text/, _underlined_ and +struck+."
          "Some italic text, underlined and struck.")
         ("Paths like /usr/share/emacs stay." "Paths like /usr/share/emacs stay.")
         ;; not markup
         ("Take 2 * 3 * 4 and a:b:c." "Take 2 * 3 * 4 and a:b:c.")
         ;; wrapped text and links work as before
         ("See [[https://x.org][the\npage]] now." "See the page now.")))
    (should (equal (cons text (th-tts-test--org-texts text))
                   (cons text chunks)))))

(ert-deftest th-tts-test-org-timestamps ()
  (pcase-dolist
      (`(,text ,spoken)
       '(("Due <2026-12-24 Thu>, ok." "Due Thursday, December 24, 2026, ok.")
         ("On [2026-12-04 Fri 09:05] too." "On Friday, December 4, 2026 at 09:05 too.")
         ("SCHEDULED: <2026-12-24 Thu 14:00 .+1w -3d>"
          "SCHEDULED: Thursday, December 24, 2026 at 14:00, repeating every week.")
         ("<2026-12-24 Thu ++2m>" "Thursday, December 24, 2026, repeating every 2 months")
         ("#+DATE: <2026-12-24 Thu>" "DATE: Thursday, December 24, 2026.")
         ;; ranges: within a day, both ways of writing it
         ("At <2026-12-24 Thu 10:00-11:30> here."
          "At From Thursday, December 24, 2026 at 10:00 to 11:30, duration 1 hour 30 minutes here.")
         ("CLOCK: [2026-12-24 Thu 10:00]--[2026-12-24 Thu 11:01] =>  1:01"
          "CLOCK: From Thursday, December 24, 2026 at 10:00 to 11:01, duration 1 hour 1 minute.")
         ;; over midnight, computed; and the written duration wins
         ("[2026-12-24 Thu 23:00]--[2026-12-26 Sat 01:00]"
          "From Thursday, December 24, 2026 at 23:00 to Saturday, December 26, 2026 at 01:00, duration 1 day 2 hours")
         ("[2026-12-24 Thu 10:00]--[2026-12-24 Thu 11:00] => 0:45"
          "From Thursday, December 24, 2026 at 10:00 to 11:00, duration 45 minutes")
         ;; whole days, both counted, also over a change to summer time
         ("<2026-12-24 Thu>--<2026-12-26 Sat>"
          "From Thursday, December 24, 2026 to Saturday, December 26, 2026, duration 3 days")
         ("<2026-03-28 Sat>--<2026-03-30 Mon>"
          "From Saturday, March 28, 2026 to Monday, March 30, 2026, duration 3 days")
         ;; no duration when it is unknown or negative
         ("<2026-12-24 Thu 10:00>--<2026-12-26 Sat>"
          "From Thursday, December 24, 2026 at 10:00 to Saturday, December 26, 2026")
         ("<2026-12-24 Thu>--<2026-12-26 Sat 10:00>"
          "From Thursday, December 24, 2026 to Saturday, December 26, 2026 at 10:00")
         ("<2026-12-24 Thu 10:00-09:00>"
          "From Thursday, December 24, 2026 at 10:00 to 09:00")
         ;; not in code, nor what is no timestamp
         ("Type =<2026-12-24 Thu>= now." "Type <2026-12-24 Thu> now.")
         ("At 1:30 it ended." "At 1:30 it ended.")))
    (should (equal (cons text (th-tts-test--org-texts text)) (list text spoken))))
  (let ((th-tts-org-date-format "%B %-d"))
    (should (equal (th-tts-test--org-texts "<2026-12-24 Thu>") '("December 24")))))

(ert-deftest th-tts-test-long-paragraph ()
  "The end of a paragraph is not looked for from each of its sentences.
In modes with their own idea of a sentence, that is used."
  (with-temp-buffer
    (dotimes (i 100) (insert (format "Sentence %d.\n" i)))
    (insert "\nNew paragraph. Its end")
    (let ((th-tts-sentence-end-double-space nil)
          (looked 0))
      (cl-letf* ((end-of-paragraph-text (symbol-function 'end-of-paragraph-text))
                 ((symbol-function 'end-of-paragraph-text)
                  (lambda () (cl-incf looked) (funcall end-of-paragraph-text))))
        (let ((texts (mapcar #'car (th-tts--split-text (point-min) (point-max)))))
          (should (= (length texts) 102))
          (should (equal (last texts 3) '("Sentence 99." "New paragraph." "Its end")))))
      (should (< 0 looked 10))
      (setq-local forward-sentence-function (lambda (&optional _) (forward-line 50)))
      (should (= (length (th-tts--split-text (point-min) (point-max))) 3)))))

(ert-deftest th-tts-test-same-sentences-as-emacs ()
  "The faster `forward-sentence' finds the same sentences as that of Emacs.
It repeats some of its code: if this fails with a new version of Emacs,
compare `th-tts--forward-sentence-1' to `forward-sentence-default-function'."
  (dolist (mode '(text-mode org-mode emacs-lisp-mode))
    (dolist (double-space '(nil t))
      (dolist (text '("One. Two.  Three?  Four! (Five.) \"Six.\" Seven  or\neight. Nine"
                      "  Indented. Wrapped\n  over lines.  \n \t\nNext one. \n\n\nLast.\n\n"
                      "- item\n- item two. More\n  of it.\n\n  1. Nested. Yes.\n* Head. Line\nBody."
                      ";; Comment. More.\n;;\n;; Next.\n(defun f () \"Do. It.\")\n\f\nEnd…  Dr. Who."))
        (with-temp-buffer
          (insert text)
          (funcall mode)
          ;; as prompts in shell buffers have; Org's parser does not take them
          (unless (eq mode 'org-mode)
            (put-text-property 8 20 'field 'prompt))
          (let* ((th-tts-sentence-end-double-space double-space)
                 (split (lambda () (th-tts--split-text (point-min) (point-max))))
                 (fast (funcall split)))
            ;; any other function is called rather than imitated
            (setq-local forward-sentence-function
                        (lambda (&optional arg) (forward-sentence-default-function arg)))
            (should (equal (list mode double-space fast)
                           (list mode double-space (funcall split))))))))))

(ert-deftest th-tts-test-org-link-without-description ()
  (should (equal (th-tts-test--org-texts "See [[file:foo.org]] and [[x][the y]].")
                 '("See file:foo.org and the y.")))
  ;; elsewhere double brackets alone are not a link
  (should (equal (th-tts-test--split-single-spaced "Test [[ -f x ]].")
                 '("Test [[ -f x ]]."))))

(ert-deftest th-tts-test-org-effort ()
  (pcase-dolist (`(,value ,spoken) '(("0:20" "20 minutes") ("2h 5min" "2 hours 5 minutes")
                                     ("1d" "1 day") ("0:00" "0 minutes") ("soon" "soon")))
    (should (equal (th-tts-test--org-texts
                    (format "* H\n:PROPERTIES:\n:Effort: %s\n:END:\n" value))
                   (list (format "H. Effort: %s." spoken))))))

(ert-deftest th-tts-test-org-markup-other-modes ()
  "Outside Org, text that looks like Org markup is left alone."
  (should (equal (th-tts-test--split-single-spaced "#+TITLE: Some *text*")
                 '("#+TITLE: Some *text*"))))

(ert-deftest th-tts-test-org-only-drawer ()
  "A chunk of which nothing is left is dropped."
  (should-not (th-tts-test--org-texts ":PROPERTIES:\n:END:\n")))

;;;; Org blocks

(ert-deftest th-tts-test-org-blocks ()
  (pcase-dolist
      (`(,text . ,chunks)
       '(("One. Two\n#+begin_src emacs-lisp\n(message \"hi. there\")\n# no comment\n#+end_src\nThree."
          "One." "Two" "Code block, emacs-lisp, 2 lines." "Three.")
         ("A.\n#+begin_src\nx\n#+end_src" "A." "Code block, 1 line.")
         ("A.\n#+begin_example\n#+end_example" "A." "Example block, 0 lines.")
         ("A.\n: x\n: y" "A." "Example, 2 lines.")
         ("A.\n| h | i |\n|---+---|\n| 1 | 2 |\nB." "A." "Table, 2 rows." "B.")
         ("A.\n# hidden\nB.\n#+begin_comment\nhidden\n#+end_comment\nC." "A." "B." "C.")
         ;; a quote, with a block inside
         ("A.\n#+begin_quote\nTo be. Or not.\n#+begin_src sh\nls\n#+end_src\nThat.\n#+end_quote\nB."
          "A." "Quote." "To be." "Or not." "Code block, sh, 1 line." "That." "Unquote." "B.")
         ("A.\n#+begin_verse\nRoses are red. Yes\n  /violets/ are blue\n\nEnd\n#+end_verse\nB."
          "A." "Roses are red. Yes" "violets are blue" "End" "B.")
         ("A.\n#+begin_note\nMind this.\n#+end_note\nB." "A." "Mind this." "B.")
         ;; in a list, with a caption, and case of the keyword
         ("- item\n  #+BEGIN_SRC c\n  x\n  #+END_SRC\n- more"
          "- item" "Code block, c, 1 line." "- more")
         ;; indented, at the start of the text
         ("  #+begin_src c\n  x\n  #+end_src\nB." "Code block, c, 1 line." "B.")
         ;; no end: not a block
         ("A.\n#+begin_quote\nB." "A." "#+begin_quote B.")))
    (should (equal (cons text (th-tts-test--org-texts text)) (cons text chunks)))))

(ert-deftest th-tts-test-org-blocks-asked-for ()
  "What is asked for within a block is read, also when it looks like Org."
  (let ((src "A.\n#+begin_src sh\nls. x\n# note\ncd\n#+end_src\nB."))
    (should (equal (th-tts-test--org-texts src "ls" "cd") '("ls." "x" "# note cd")))
    (should (equal (th-tts-test--org-texts src "# note" "note") '("# note")))
    (should (equal (th-tts-test--org-texts src "A." "# note")
                   '("A." "#+begin_src sh ls." "x" "# note")))
    (should (equal (th-tts-test--org-texts src "# note" "B.")
                   '("# note cd #+end_src" "B."))))
  (should (equal (th-tts-test--org-texts "A.\n# note\nB." "# note" "note") '("# note")))
  ;; within a quote and a verse
  (should (equal (th-tts-test--org-texts "#+begin_quote\nTo be. Or not.\n#+end_quote"
                                         "Or" "not.")
                 '("Or not.")))
  (should (equal (th-tts-test--org-texts "#+begin_verse\none\ntwo\nsix\n#+end_verse" "two" "six")
                 '("two" "six"))))

(ert-deftest th-tts-test-org-blocks-option ()
  (let ((text "A.\n#+begin_quote\nQ.\n# c\n#+end_quote\n| a | b |\n|---+---|\n| 1 | 2 |\n#+begin_src c\nx;\n#+end_src\nB."))
    (let ((th-tts-org-blocks '((quote-block . skip) (table . skip) (src-block . skip)
                               (comment . announce))))
      (should (equal (th-tts-test--org-texts text) '("A." "B."))))
    (let ((th-tts-org-blocks '((quote-block . read) (table . read) (src-block . read)
                               (comment . skip))))
      (should (equal (th-tts-test--org-texts text)
                     '("A." "Q." "a, b" "1, 2" "x;" "B."))))
    (let ((th-tts-org-blocks '((verse-block . announce) (special-block . announce))))
      (should (equal (th-tts-test--org-texts
                      "#+begin_verse\na\n#+end_verse\n#+begin_note\nb\n#+end_note")
                     '("Verse." "a" "End of verse." "Note." "b" "End of note."))))
    ;; what looks like markup in code is not
    (let ((th-tts-org-blocks '((src-block . read))))
      (should (equal (th-tts-test--org-texts
                      "A.\n#+begin_src sh\nls *a* b\n[2026-12-24 Thu]\n#+end_src")
                     '("A." "ls *a* b [2026-12-24 Thu]"))))
    (let (th-tts-org-blocks)
      (should (equal (th-tts-test--org-texts "A.\n# c") '("A." "# c"))))))

(ert-deftest th-tts-test-org-blocks-session ()
  "Reading a buffer uses them, and an announcement covers its block."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-sentence-end-double-space nil))
      (ert-with-test-buffer (:name "src")
        (insert "One.\n#+begin_src c\nx;\n#+end_src\nTwo.")
        (org-mode)
        (th-tts-read)
        (should (equal (th-tts-test--chunk-texts)
                       '("One." "Code block, c, 1 line." "Two.")))
        (let ((chunk (th-tts--session-chunk 1)))
          (should (equal (buffer-substring-no-properties (th-tts--chunk-beg chunk)
                                                         (th-tts--chunk-end chunk))
                         "#+begin_src c\nx;\n#+end_src")))
        (th-tts-stop)))))

(ert-deftest th-tts-test-split-text-other-modes ()
  "Without blocks it is the same as splitting into sentences."
  (with-temp-buffer
    (insert "One.\n# Two.\n\n| Three.  ")
    (let ((th-tts-sentence-end-double-space nil))
      (should (equal (th-tts--split-text (point-min) (point-max))
                     (th-tts--split-into-sentences (point-min) (point-max)))))))

;;;; Splitting a long first chunk

(defun th-tts-test--first-split (text &optional max)
  "Chunks of TEXT after splitting the first, with maximum MAX.
MAX defaults to 40; `none' stands for nil."
  (with-temp-buffer
    (insert text)
    (let ((th-tts-first-chunk-max-length (pcase max ('nil 40) ('none nil) (_ max)))
          (th-tts-sentence-end-double-space nil))
      (mapcar (pcase-lambda (`(,text ,beg ,end))
                ;; the positions match the text they stand for
                (should (equal (buffer-substring beg end) text))
                text)
              (th-tts--split-first-chunk
               (th-tts--split-into-sentences (point-min) (point-max)))))))

(ert-deftest th-tts-test-split-first-chunk ()
  (pcase-dolist
      (`(,text . ,chunks)
       '(;; split at the last comma in reach, only the first sentence
         ("One two three four, five six seven, eight nine ten eleven twelve. Short, then, more text here and more and more."
          "One two three four, five six seven," "eight nine ten eleven twelve."
          "Short, then, more text here and more and more.")
         ;; semicolons, colons and spaced dashes count, hyphens do not
         ("A sentence with well-known parts — and a dash in it here."
          "A sentence with well-known parts —" "and a dash in it here.")
         ("Here is a long list of things: apples and pears and plums."
          "Here is a long list of things:" "apples and pears and plums.")
         ;; short enough: unchanged
         ("Short, sentence." "Short, sentence.")
         ;; no boundary in reach: unchanged
         ("A long sentence without any commas at all in it, finally."
          "A long sentence without any commas at all in it, finally.")
         ;; a boundary too close to the start is not used
         ("Well, this sentence has its only comma right at the start."
          "Well, this sentence has its only comma right at the start.")
         ;; a comma in a number is not a boundary
         ("It cost 1,000,000 crowns and some more, they said later."
          "It cost 1,000,000 crowns and some more," "they said later.")))
    (should (equal (cons text (th-tts-test--first-split text))
                   (cons text chunks))))
  ;; nil disables it
  (should (equal (th-tts-test--first-split "One two three four, five six seven, eight nine." 'none)
                 '("One two three four, five six seven, eight nine."))))

(ert-deftest th-tts-test-split-first-chunk-org-link ()
  "A comma inside an Org link is not a split point."
  (with-temp-buffer
    (insert "See [[https://example.com][this page, and that]] for some more details here.")
    (let ((th-tts-first-chunk-max-length 45))
      (should (equal (mapcar #'car (th-tts--split-first-chunk
                                    (th-tts--split-into-sentences (point-min) (point-max))))
                     '("See this page, and that for some more details here."))))))

(ert-deftest th-tts-test-split-first-chunk-table-row ()
  "A long table row is not split, as that would bring back its markup."
  (with-temp-buffer
    (insert "| one two three four, five six | seven eight nine ten |\n| b | c |\nEnd.")
    (org-mode)
    (let ((th-tts-org-blocks '((table . read)))
          (th-tts-first-chunk-max-length 40))
      (should (equal (mapcar #'car (th-tts--split-first-chunk
                                    (th-tts--split-text (point-min) (point-max))))
                     '("one two three four, five six, seven eight nine ten"
                       "b, c" "End."))))))

(ert-deftest th-tts-test-split-first-chunk-session ()
  "Reading starts with the short piece, and highlighting covers each piece."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-first-chunk-max-length 40)
          (th-tts-sentence-end-double-space nil))
      (ert-with-test-buffer (:name "src")
        (insert "One two three four, five six seven, eight nine ten eleven twelve. Next.")
        (th-tts-read)
        (should (equal (th-tts-test--chunk-texts)
                       '("One two three four, five six seven,"
                         "eight nine ten eleven twelve." "Next.")))
        (th-tts-stop)))))

;;;; Pronunciations

(ert-deftest th-tts-test-pronunciations ()
  (let ((th-tts-pronunciations
         '(("alist" . "a-list") ("e.g." . "for example") ("US" . "U S")
           ("a-list" . "SHOULD NOT CHAIN") ("" . "x"))))
    (pcase-dolist
        (`(,in ,out)
         '(("An alist, e.g. this." "An a-list, for example this.")
           ;; lowercase entries ignore case
           ("Alist and ALIST." "a-list and a-list.")
           ;; whole words only
           ("A specialist's alists." "A specialist's alists.")
           ("the.g. stays" "the.g. stays")
           ;; an entry with capitals matches only exactly
           ("The US and us." "The U S and us.")
           ;; one pass: replacements are not replaced again
           ("a-list" "SHOULD NOT CHAIN")
           ("alist" "a-list")))
      (should (equal (cons in (th-tts--preprocess-pronunciations in))
                     (cons in out))))
    ;; longest first: "e.g." wins over a shorter overlapping entry
    (let ((th-tts-pronunciations '(("e" . "E") ("e.g." . "for example"))))
      (should (equal (th-tts--preprocess-pronunciations "e.g. e")
                     "for example E")))
    ;; a backslash in the replacement is not a back-reference
    (let ((th-tts-pronunciations '(("foo" . "a\\1b"))))
      (should (equal (th-tts--preprocess-pronunciations "foo") "a\\1b")))
    ;; micro sign, whose upper case has another lower case: \u039C, \u03BC
    (let ((th-tts-pronunciations '(("\u00B5s" . "microseconds"))))
      (should (equal (th-tts--preprocess-pronunciations "5 \u00B5s, 5 \u039CS")
                     "5 microseconds, 5 \u039CS")))
    ;; nothing configured: unchanged
    (let ((th-tts-pronunciations nil))
      (should (equal (th-tts--preprocess-pronunciations "alist") "alist")))))

(ert-deftest th-tts-test-pronunciations-regexp-is-reused ()
  "The regexp is made once, and again only when the list changes."
  (let ((th-tts-pronunciations (list (cons "foo" "x") (cons "Bar" "y")))
        (th-tts--regexp-cache nil)
        (made 0))
    (cl-letf* ((make (symbol-function 'th-tts--pronunciations-regexp))
               ((symbol-function 'th-tts--pronunciations-regexp)
                (lambda (list) (cl-incf made) (funcall make list))))
      (dotimes (_ 2)
        (should (equal (th-tts--preprocess-pronunciations "Foo bar Bar baz") "x bar y baz")))
      (should (= made 1))
      ;; changed in place, both the word and what to say
      (setcar (car th-tts-pronunciations) "baz")
      (setcdr (cadr th-tts-pronunciations) "z")
      (should (equal (th-tts--preprocess-pronunciations "Foo bar Bar baz") "Foo bar z x"))
      (should (= made 2))
      (let ((th-tts-pronunciations nil))
        (should (equal (th-tts--preprocess-pronunciations "Foo") "Foo"))))))

(ert-deftest th-tts-test-pronunciations-in-chunks ()
  "Pronunciations apply to the text sent, not the chunk positions, buffer-locally."
  (with-temp-buffer
    (insert "Use an alist here. Done.")
    (setq-local th-tts-pronunciations '(("alist" . "a-list")))
    (let ((th-tts-sentence-end-double-space nil))
      (should (equal (th-tts--split-into-sentences (point-min) (point-max))
                     '(("Use an a-list here." 1 19) ("Done." 20 25)))))))

;;;; Reading a paragraph

(defconst th-tts-test--paragraphs
  "First para.  Still the first.\n\nSecond para.  Also second.\n\nThird para.\n"
  "Three paragraphs.")

(ert-deftest th-tts-test-paragraph-bounds ()
  (with-temp-buffer
    (text-mode)
    (insert th-tts-test--paragraphs)
    (cl-flet ((para-at (re &optional at-start)
                (goto-char (point-min))
                (re-search-forward re)
                (when at-start (goto-char (match-beginning 0)))
                (pcase-let ((`(,beg . ,end) (th-tts--paragraph-bounds)))
                  (string-trim (buffer-substring-no-properties beg end)))))
      (should (equal (para-at "Still") "First para.  Still the first."))
      (should (equal (para-at "First" t) "First para.  Still the first."))
      (should (equal (para-at "the first\\.") "First para.  Still the first."))
      (should (equal (para-at "Also") "Second para.  Also second."))
      ;; on the blank line between paragraphs: the next one
      (should (equal (para-at "first\\.\n") "Second para.  Also second."))
      (goto-char (point-max))
      (should (equal (para-at "\\'") "Third para.")))))

(ert-deftest th-tts-test-read-paragraph ()
  "Only the paragraph at point is read, even with an active region."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--paragraphs)
        (goto-char (point-min))
        (search-forward "Also")
        (let ((transient-mark-mode t))
          (push-mark (point-min) t t)     ; active region over other text
          (th-tts-read-paragraph)
          (should (equal (th-tts-test--chunk-texts)
                         '("Second para." "Also second.")))
          (should (region-active-p)))))))

(ert-deftest th-tts-test-read-paragraph-button ()
  "The header line has a Read Paragraph button next to Read Buffer that works."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--paragraphs)
        (goto-char (point-min))
        (search-forward "Third")
        (let* ((left (car (th-tts--header-line-format)))
               (pos (string-search "[Read Paragraph]" left)))
          (should (string-match-p (rx "[Read Buffer] [Read Paragraph]")
                                  (substring-no-properties left)))
          (button-activate (cons left pos) t)
          (should (equal (th-tts-test--chunk-texts) '("Third para."))))))))

;;;; Reading from point

(defun th-tts-test--read-from (at command)
  "Texts read by COMMAND, called with a prefix argument at the string AT.
In two paragraphs, with point where the \"|\" in AT is."
  (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
        (th-tts-sentence-end-double-space nil))
    (ert-with-test-buffer (:name "src")
      (insert "One two-three four. Five six.\n\nSeven eight.\n")
      (text-mode)
      (goto-char (point-min))
      (search-forward (string-replace "|" "" at))
      (goto-char (+ (match-beginning 0) (string-search "|" at)))
      (let ((current-prefix-arg '(4)))
        (call-interactively command))
      (th-tts-test--chunk-texts))))

(ert-deftest th-tts-test-read-from-point ()
  "With a prefix argument, reading starts at the word at point."
  (th-tts-test--with-session-env
    (pcase-dolist
        (`(,at . ,texts)
         '(("two-th|ree" "two-three four." "Five six." "Seven eight.")
           ("|two-three" "two-three four." "Five six." "Seven eight.")
           ;; on the space after a word: the next one
           ("two-three| " "four." "Five six." "Seven eight.")
           ("|One" "One two-three four." "Five six." "Seven eight.")
           ("six.|\n" "Seven eight.")
           ("ei|ght" "eight.")))
      (should (equal (cons at (th-tts-test--read-from at #'th-tts-read))
                     (cons at texts))))))

(ert-deftest th-tts-test-read-paragraph-from-point ()
  (th-tts-test--with-session-env
    (pcase-dolist
        (`(,at . ,texts)
         '(("two-th|ree" "two-three four." "Five six.")
           ("|One" "One two-three four." "Five six.")
           ;; on the blank line: all of the next paragraph
           ("\n|\nSeven" "Seven eight.")
           ("ei|ght" "eight.")))
      (should (equal (cons at (th-tts-test--read-from at #'th-tts-read-paragraph))
                     (cons at texts))))
    ;; nothing left in the paragraph
    (should-error (th-tts-test--read-from "six.|\n" #'th-tts-read-paragraph)
                  :type 'user-error)))

(ert-deftest th-tts-test-read-from-point-and-region ()
  "A region is ignored with the prefix argument, and read without it."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert "One two three four.")
        (setq-local transient-mark-mode t)
        (goto-char 5)
        (push-mark 8 t t)
        (should (use-region-p))
        (th-tts-read nil t)
        (should (equal (th-tts-test--chunk-texts) '("two three four.")))
        (th-tts-read)
        (should (equal (th-tts-test--chunk-texts) '("two")))
        ;; text given by a program is read whole
        (th-tts-read "Some text." t)
        (should (equal (th-tts-test--chunk-texts) '("Some text.")))
        (kill-buffer "*th-tts-read*")))))

;;;; Reading a sentence

(defconst th-tts-test--sentences
  "First one here.  Second one\nwraps a line.  Third one.\n\nNew para sentence.  Last one.\n"
  "Sentences, one wrapped, over two paragraphs.")

(ert-deftest th-tts-test-sentence-bounds ()
  "Which sentence is read, without and with the prefix argument."
  (dolist (mode '(text-mode org-mode))
    (with-temp-buffer
      (funcall mode)
      (insert "  " th-tts-test--sentences)
      ;; (DESCRIPTION REGEXP AT-MATCH-START WITHOUT-PREFIX WITH-PREFIX)
      (pcase-dolist
          (`(,desc ,re ,at-start ,plain ,prev)
           '(("leading whitespace" "\\`" nil "First one here." "First one here.")
             ("start of first" "First" t "First one here." "First one here.")
             ("middle of first" "one here" nil "First one here." "First one here.")
             ("start of second" "Second" t
              "Second one\nwraps a line." "Second one\nwraps a line.")
             ("wrapped second, line 2" "wraps" nil
              "Second one\nwraps a line." "Second one\nwraps a line.")
             ("right after a period" "here\\." nil
              "Second one\nwraps a line." "First one here.")
             ("between sentences" "here\\. " nil
              "Second one\nwraps a line." "First one here.")
             ("end of a paragraph" "Third one\\." nil
              "New para sentence." "Third one.")
             ("blank line between paragraphs" "Third one\\.\n" nil
              "New para sentence." "Third one.")
             ("start of a paragraph" "New" t
              "New para sentence." "New para sentence.")
             ("end of buffer" "\\'" nil "Last one." "Last one.")))
        (goto-char (point-min))
        (re-search-forward re)
        (when at-start (goto-char (match-beginning 0)))
        (dolist (case `((nil . ,plain) (t . ,prev)))
          (pcase-let ((`(,beg . ,end) (th-tts--sentence-bounds (car case))))
            (should (equal (list mode desc (car case)
                                 (string-trim (buffer-substring-no-properties beg end)))
                           (list mode desc (car case) (cdr case))))))))))

(ert-deftest th-tts-test-read-sentence ()
  "Only the sentence at point is read, as one chunk, even with an active region."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--sentences)
        (goto-char (point-min))
        (search-forward "wraps")
        (let ((transient-mark-mode t))
          (push-mark (point-min) t t)
          (th-tts-read-sentence)
          (should (equal (th-tts-test--chunk-texts) '("Second one wraps a line.")))
          (should (region-active-p)))))))

(ert-deftest th-tts-test-read-sentence-prefix ()
  "With a prefix argument, point right after a sentence reads that sentence."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--sentences)
        (goto-char (point-min))
        (search-forward "Third one.")
        (call-interactively #'th-tts-read-sentence)
        (should (equal (th-tts-test--chunk-texts) '("New para sentence.")))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'th-tts-read-sentence))
        (should (equal (th-tts-test--chunk-texts) '("Third one.")))))))

;;;; Temporary files

(defun th-tts-test--session-files ()
  "The current session's directory and the chunk files recorded in it."
  (let ((s th-tts--current-session))
    (cons (th-tts--session-dir s)
          (delq nil (mapcar #'th-tts--chunk-file (th-tts--session-chunks s))))))

(ert-deftest th-tts-test-stop-deletes-session-files ()
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (let ((src (current-buffer)))
          (with-temp-buffer (should (th-tts-test--run-session src))))
        (pcase-let ((`(,dir . ,files) (th-tts-test--session-files)))
          (should (th-tts--own-temp-directory-p dir))
          (should (= (length files) 3))
          (dolist (f files)
            (should (file-exists-p f))
            (should (file-in-directory-p f dir)))
          ;; played to the end: files kept for replaying
          (should (file-directory-p dir))
          (th-tts-stop)
          (should-not (file-exists-p dir))
          (should-not (th-tts--session-dir th-tts--current-session)))))))

(ert-deftest th-tts-test-new-read-deletes-previous-files ()
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (should (th-tts-test--run-session (current-buffer)))
        (let ((old-dir (car (th-tts-test--session-files))))
          (should (file-directory-p old-dir))
          (should (th-tts-test--run-session (current-buffer)))
          (should-not (file-exists-p old-dir))
          (should (file-directory-p (car (th-tts-test--session-files)))))))))

(ert-deftest th-tts-test-exit-hook-deletes-files ()
  (should (memq #'th-tts--delete-session-files-on-exit kill-emacs-hook))
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (should (th-tts-test--run-session (current-buffer)))
        (let ((dir (car (th-tts-test--session-files))))
          (th-tts--delete-session-files-on-exit)
          (should-not (file-exists-p dir)))))))

(ert-deftest th-tts-test-failed-deletion-is-retried-on-exit ()
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (should (th-tts-test--run-session (current-buffer)))
        (let ((dir (car (th-tts-test--session-files))))
          (cl-letf (((symbol-function 'delete-directory)
                     (lambda (&rest _) (signal 'file-error '("Busy")))))
            (th-tts-stop))
          (should (file-directory-p dir))
          (th-tts--delete-session-files-on-exit)
          (should-not (file-exists-p dir)))))))

(ert-deftest th-tts-test-delete-guard ()
  "Only th-tts-* directories directly in variable `temporary-file-directory' are deleted."
  (let* ((outside (make-temp-file "th-tts-guard-" t
                                  nil nil))
         (parent (make-temp-file "guard-parent-" t))
         (nested (expand-file-name "th-tts-nested" parent))
         (unprefixed (make-temp-file "other-" t))
         (link (expand-file-name (format "th-tts-link-%s" (random 1000000))
                                 temporary-file-directory)))
    (make-directory nested)
    (make-symbolic-link unprefixed link)
    (unwind-protect
        (progn
          (should (th-tts--own-temp-directory-p outside))
          (should-not (th-tts--own-temp-directory-p nested))
          (should-not (th-tts--own-temp-directory-p unprefixed))
          (should-not (th-tts--own-temp-directory-p link))
          (should-not (th-tts--own-temp-directory-p temporary-file-directory))
          (should-not (th-tts--own-temp-directory-p "/"))
          (should-not (th-tts--own-temp-directory-p nil))
          ;; a session pointing elsewhere: refused, logged, left alone
          (let ((s (th-tts--session-create (vector) (current-buffer))))
            (setf (th-tts--session-dir s) nested)
            (th-tts--session-delete-files s)
            (should (file-directory-p nested))
            (should-not (th-tts--session-dir s))
            (with-current-buffer th-tts-log-buffer-name
              (should (string-search (format "refusing to delete unexpected directory %S" nested)
                                     (buffer-string))))))
      (delete-file link)
      (delete-directory outside t)
      (delete-directory parent t)
      (delete-directory unprefixed t))))

(ert-deftest th-tts-test-delete-guard-busy-directory ()
  "Other programs using the temporary directory do not prevent deletion."
  (let* ((parent (make-temp-file "guard-parent-" t))
         (temporary-file-directory (file-name-as-directory parent))
         (dir (make-temp-file "th-tts-" t))
         (attributes (symbol-function 'file-attributes))
         (time 0))
    (unwind-protect
        ;; as if something was created in it before each look at it
        (cl-letf (((symbol-function 'file-attributes)
                   (lambda (&rest args)
                     (set-file-times parent (cl-incf time))
                     (apply attributes args))))
          (should (th-tts--own-temp-directory-p dir)))
      (delete-directory parent t))))

;;;; Cancelled processes are not errors

(defmacro th-tts-test--capturing-messages (var &rest body)
  "Run BODY, collecting the echo-area messages it shows in VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf* ((orig (symbol-function 'message))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) ,var))
                   (apply orig fmt args))))
       ,@body)))

(defun th-tts-test--errors (messages)
  "The TTS error MESSAGES among those collected."
  (cl-remove-if-not (lambda (m) (string-prefix-p "TTS: Error" m)) messages))

(ert-deftest th-tts-test-stop-while-requesting-is-silent ()
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"
                                                          :command '("sleep" "10")))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-test--capturing-messages msgs
          (th-tts-read)
          (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'requesting))
          (th-tts-stop)
          (accept-process-output nil 0.2)
          (should-not (th-tts-test--errors msgs))
          (should (cl-notany (lambda (c) (eq (th-tts--chunk-status c) 'error))
                             (th-tts--session-chunks th-tts--current-session))))))))

(ert-deftest th-tts-test-pause-next-stop-while-playing-are-silent ()
  :tags '(:slow)
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-test--play-command '("sleep" "10")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-test--capturing-messages msgs
          (th-tts-read)
          (should (th-tts-test--wait
                   (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'playing))
                   5))
          (let ((proc (th-tts--chunk-proc (th-tts--session-chunk 0))))
            (should (process-live-p proc))
            (th-tts-pause)
            (should-not (process-live-p proc)))
          (accept-process-output nil 0.2)
          (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'ready))
          (should (eq (th-tts--session-status th-tts--current-session) 'paused))
          (th-tts-play)
          (th-tts-next)
          (accept-process-output nil 0.2)
          (should (= (th-tts--session-current-chunk-index th-tts--current-session) 1))
          (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'ready))
          (should (eq (th-tts--chunk-status (th-tts--session-chunk 1)) 'playing))
          (th-tts-stop)
          (accept-process-output nil 0.2)
          (should-not (th-tts-test--errors msgs)))))))

(ert-deftest th-tts-test-real-errors-still-reported ()
  "A request that fails on its own is still an error."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"
                                                          :command '("false")))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-test--capturing-messages msgs
          (th-tts-read)
          (should (th-tts-test--wait
                   (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'error))
                   5))
          (should (th-tts-test--errors msgs)))))))

;;;; Pausing and failed chunks

(cl-defstruct (th-tts-test-failing (:include th-tts-test-stub)
                                   (:constructor th-tts-test-failing-create))
  "A stub backend failing for sentences matching a regexp."
  (fail-re nil)
  (signal nil :documentation "Whether to signal an error instead of reporting it."))

(cl-defmethod th-tts-generate ((backend th-tts-test-failing) text file _settings callback)
  "Write FILE, then fail if TEXT matches BACKEND's regexp, via CALLBACK."
  (when (and (th-tts-test-failing-signal backend)
             (string-match-p (th-tts-test-failing-fail-re backend) text))
    (error "Cannot even start"))
  (with-temp-file file (insert "not really audio"))
  (th-tts-test--done-process
   callback (if (string-match-p (th-tts-test-failing-fail-re backend) text)
                '("false")
              (th-tts-test-stub-command backend))))

(defun th-tts-test--statuses ()
  "The current session's chunk statuses."
  (mapcar #'th-tts--chunk-status (th-tts--session-chunks th-tts--current-session)))

(ert-deftest th-tts-test-pause-while-waiting-for-audio ()
  "Pausing before the current chunk is ready keeps it paused; Play resumes."
  :tags '(:slow)
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "slow"
                                                          :command '("sleep" "0.3"))))
          (th-tts-test--play-command '("sleep" "10")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        (th-tts-pause)
        (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'requesting))
        (th-tts-test--wait (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'ready)) 5)
        (accept-process-output nil 0.1)
        (should (eq (th-tts--session-status th-tts--current-session) 'paused))
        (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'ready))
        ;; Play while the target is still being generated: starts when ready
        (th-tts-next)
        (th-tts-pause)
        (th-tts-play)
        (should (eq (th-tts--session-status th-tts--current-session) 'playing))
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 1)) 'playing))
                 5))))))

(ert-deftest th-tts-test-failed-chunks-are-skipped ()
  "A chunk that failed ahead of playback is skipped, forward and backward."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-failing-create :name "f" :fail-re "second")))
          (th-tts-test--play-command '("sleep" "0.3")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        ;; all generated (one failed) before chunk 0 finishes playing
        (should (th-tts-test--wait
                 (lambda () (equal (th-tts-test--statuses) '(playing error ready))) 5))
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 2)) 'playing)) 5))
        (should (= (th-tts--session-current-chunk-index th-tts--current-session) 2))
        (th-tts-prev)
        (should (= (th-tts--session-current-chunk-index th-tts--current-session) 0))
        (should (eq (th-tts--chunk-status (th-tts--session-chunk 0)) 'playing))))))

(ert-deftest th-tts-test-all-failed-ahead-pauses ()
  "With nothing playable ahead, the session pauses instead of hanging on [Pause]."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-failing-create :name "f" :fail-re "second\\|third")))
          ;; slow enough that both fail ahead of playback, not while current
          (th-tts-test--play-command '("sleep" "0.3")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        (should (th-tts-test--wait
                 (lambda () (equal (th-tts-test--statuses) '(playing error error))) 5))
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--session-status th-tts--current-session) 'paused)) 5))
        (should (equal (th-tts-test--statuses) '(ready error error)))))))

(ert-deftest th-tts-test-signalled-errors ()
  "An error when starting a request or playback fails that sentence only."
  (pcase-dolist (`(,fail-re ,playable ,statuses)
                 '(("first" t (error ready ready))
                   ("second" t (ready error ready))
                   ("." t (error error error))
                   (nil nil (error error error))))
    (th-tts-test--with-session-env
      (let ((th-tts-backends (list (if fail-re
                                       (th-tts-test-failing-create
                                        :name "f" :fail-re fail-re :signal t)
                                     (th-tts-test-stub-create :name "stub"))))
            (th-tts-play-function (if playable
                                      th-tts-play-function
                                    (lambda (&rest _) (error "No player")))))
        (ert-with-test-buffer (:name "src")
          (insert th-tts-test--text)
          (th-tts-test--capturing-messages msgs
            (th-tts-read)
            (should (th-tts-test--wait
                     (lambda () (eq (th-tts--session-status th-tts--current-session) 'paused))
                     5))
            (should (equal (th-tts-test--statuses) statuses))
            (should (= (length (th-tts-test--errors msgs)) (cl-count 'error statuses))))
          (with-current-buffer th-tts-log-buffer-name
            (should (string-search (if playable "Cannot even start" "No player")
                                   (buffer-string)))))))))

(ert-deftest th-tts-test-signalled-errors-long-session ()
  "Many errors in a row do not nest, and stopping cancels the next one."
  :tags '(:slow)
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-failing-create
                                  :name "f" :fail-re "." :signal t))))
      (ert-with-test-buffer (:name "src")
        (dotimes (i 1000) (insert (format "Sentence %d.\n" i)))
        (let ((inhibit-message t))
          (th-tts-read)
          (th-tts-stop)
          (th-tts-test--wait #'ignore 0.1)
          (should-not (memq 'error (th-tts-test--statuses)))
          (th-tts-read)
          (should (th-tts-test--wait
                   (lambda () (eq (th-tts--session-status th-tts--current-session) 'paused))
                   20))
          (should (cl-every (lambda (status) (eq status 'error)) (th-tts-test--statuses))))))))

(ert-deftest th-tts-test-playback-error-advances ()
  "A chunk whose playback fails is marked failed and playback goes on."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-play-function
           (lambda (file callback)
             (th-tts-test--done-process
              callback (if (string-match-p "/0-" file) '("false") '("true"))))))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--session-status th-tts--current-session) 'paused)) 5))
        (should (equal (th-tts-test--statuses) '(error ready ready)))
        (should (= (th-tts--session-current-chunk-index th-tts--current-session) 2))))))

(ert-deftest th-tts-test-header-labels ()
  "Playback labels come from `th-tts-header-labels', with tooltips."
  (let ((th-tts-header-labels '((play . "PLAY") (stop . "50%"))))
    (should (equal (th-tts--header-label 'play) "PLAY"))
    ;; left out: a text label
    (should (equal (th-tts--header-label 'pause) "[Pause]"))
    (should (equal (th-tts--header-label 'voice) "Voice:"))
    (let ((enabled (th-tts--playback-button 'play t #'ignore "Play"))
          (disabled (th-tts--playback-button 'next nil #'ignore "Next" "No next"))
          (escaped (th-tts--playback-button 'stop t #'ignore "Stop")))
      (should (equal (substring-no-properties enabled) "PLAY"))
      (should (equal (get-text-property 0 'help-echo enabled) "Play"))
      (should (get-text-property 0 'button enabled))
      (should (equal (get-text-property 0 'help-echo disabled) "No next"))
      (should (eq (get-text-property 0 'face disabled) 'shadow))
      (should-not (get-text-property 0 'button disabled))
      ;; % is escaped, as header-line strings are %-constructs
      (should (equal (substring-no-properties escaped) "50%%")))))

(ert-deftest th-tts-test-next-on-last-sentence ()
  "Next on the playing last sentence keeps it playing; its end pauses."
  :tags '(:slow)
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-test--play-command '("sleep" "0.5")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        (th-tts-next)
        (th-tts-next)
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--chunk-status (th-tts--session-chunk 2)) 'playing)) 5))
        (th-tts-next)
        (should (eq (th-tts--session-status th-tts--current-session) 'playing))
        (should (eq (th-tts--chunk-status (th-tts--session-chunk 2)) 'playing))
        (should (string-search (th-tts--header-label 'pause)
                               (car (th-tts--header-line-format))))
        (should (th-tts-test--wait
                 (lambda () (eq (th-tts--session-status th-tts--current-session) 'paused)) 5))
        (should (eq (th-tts--chunk-status (th-tts--session-chunk 2)) 'ready))))))

;;;; Playing audio

(ert-deftest th-tts-test-ffplay ()
  "Ffplay is told what to call itself, and its failures are reported.
With a script in its place, that fails for a file called bad."
  (let* ((dir (make-temp-file "th-tts-test-ffplay-" t))
         (script (expand-file-name "ffplay" dir))
         (exec-path (cons dir exec-path)))
    (unwind-protect
        (progn
          (with-temp-file script
            (insert "#!/bin/sh\nfor f; do :; done\n"
                    "echo \"$SDL_AUDIO_DEVICE_APP_NAME, $SDL_AUDIO_DEVICE_STREAM_NAME\" > \"$f\"\n"
                    "case $f in *bad) exit 3;; esac\n"))
          (set-file-modes script #o755)
          (pcase-dolist (`(,name ,expected)
                         '(("good" nil) ("bad" "exited abnormally with code 3")))
            (let ((file (expand-file-name name dir))
                  (result 'none))
              (th-tts--ffplay-play-audio file (lambda (err) (setq result err)))
              (should (th-tts-test--wait (lambda () (not (eq result 'none))) 5))
              (should (equal result expected))
              (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                             "Emacs TTS, Reading\n")))))
      (delete-directory dir t))))

;;;; Prefetching

(defmacro th-tts-test--with-long-session (count &rest body)
  "Run BODY while reading eight sentences with `th-tts-prefetch-count' COUNT.
Playback of each lasts until something else stops it."
  (declare (indent 1))
  `(th-tts-test--with-session-env
     (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
           (th-tts-test--play-command '("sleep" "30"))
           (th-tts-prefetch-count ,count))
       (ert-with-test-buffer (:name "src")
         (insert (mapconcat (lambda (i) (format "Sentence %d." i)) (number-sequence 0 7) "  "))
         (th-tts-read)
         ,@body))))

(defun th-tts-test--settled-statuses ()
  "Wait until nothing is being requested and return the chunk statuses.
As a string of their first two letters.  Fails if that takes too long."
  (should (th-tts-test--wait
           (lambda () (and (not (memq 'requesting (th-tts-test--statuses)))
                           (memq 'playing (th-tts-test--statuses))))
           5))
  (mapconcat (lambda (status) (substring (symbol-name status) 0 2))
             (th-tts-test--statuses) " "))

(ert-deftest th-tts-test-prefetch-limit ()
  "Only so many chunks are requested ahead, and more as playback moves on."
  (th-tts-test--with-long-session 2
    (should (equal (th-tts-test--settled-statuses) "pl re re pe pe pe pe pe"))
    (th-tts-next)
    (should (equal (th-tts-test--settled-statuses) "re pl re re pe pe pe pe"))
    ;; going back needs nothing new
    (th-tts-prev)
    (should (equal (th-tts-test--settled-statuses) "pl re re re pe pe pe pe"))))

(ert-deftest th-tts-test-prefetch-after-jump ()
  "What was jumped over is not requested, until going back to it."
  (th-tts-test--with-long-session 1
    (th-tts-test--settled-statuses)
    (th-tts--play-chunk-at 5)
    (should (equal (th-tts-test--settled-statuses) "re re pe pe pe pl re pe"))
    (th-tts-prev)
    (should (equal (th-tts-test--settled-statuses) "re re pe pe pl re re pe"))))

(ert-deftest th-tts-test-prefetch-none-and-all ()
  (th-tts-test--with-long-session 0
    (should (equal (th-tts-test--settled-statuses) "pl pe pe pe pe pe pe pe"))
    (th-tts-next)
    (should (equal (th-tts-test--settled-statuses) "re pl pe pe pe pe pe pe")))
  (th-tts-test--with-long-session nil
    (should (equal (th-tts-test--settled-statuses) "pl re re re re re re re"))))

(ert-deftest th-tts-test-prefetch-limit-plays-to-the-end ()
  "By itself, a session longer than the limit plays all of its chunks."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-prefetch-count 1))
      (ert-with-test-buffer (:name "src")
        (insert "One.  Two.  Three.  Four.  Five.")
        (should (th-tts-test--run-session (current-buffer)))
        (should (equal (th-tts-test--statuses) '(ready ready ready ready ready)))))))

(ert-deftest th-tts-test-one-request-at-a-time ()
  "Moving on while a chunk is requested does not request another."
  (th-tts-test--with-long-session 5
    (should (equal (cl-count 'requesting (th-tts-test--statuses)) 1))
    (th-tts-next)
    (should (equal (cl-count 'requesting (th-tts-test--statuses)) 1))))

;;;; Showing what is read

(defun th-tts-test--highlighted ()
  "The texts highlighted in the current buffer."
  (cl-loop for ov in (overlays-in (point-min) (point-max))
           when (eq (overlay-get ov 'face) 'th-tts-highlight)
           collect (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))

(ert-deftest th-tts-test-highlighting ()
  "Only the sentence being played is highlighted, if at all."
  (let ((th-tts-enable-highlighting t))
    (th-tts-test--with-long-session 1
      (th-tts-test--settled-statuses)
      (should (equal (th-tts-test--highlighted) '("Sentence 0.")))
      (th-tts-next)
      (should (equal (th-tts-test--highlighted) '("Sentence 1.")))
      (th-tts-pause)
      (should-not (th-tts-test--highlighted))
      ;; nor is anything left when playback ends by itself
      (let ((th-tts-test--play-command nil))
        (should (th-tts-test--run-session (current-buffer))))
      (should-not (th-tts-test--highlighted))))
  (let ((th-tts-enable-highlighting nil))
    (th-tts-test--with-long-session 1
      (th-tts-test--settled-statuses)
      (should-not (th-tts-test--highlighted)))))

(ert-deftest th-tts-test-autoscroll ()
  "The window goes to a sentence that is not visible, if enabled."
  :tags '(:slow)
  (dolist (enabled '(t nil))
    (let ((th-tts-enable-autoscroll enabled))
      (th-tts-test--with-long-session 1
        (save-window-excursion
          (set-window-buffer (selected-window) (current-buffer))
          (th-tts-test--settled-statuses)
          (set-window-point (selected-window) (point-min))
          ;; there is no real display in batch
          (cl-letf (((symbol-function 'pos-visible-in-window-p) #'ignore)
                    ((symbol-function 'recenter) #'ignore))
            (th-tts-next))
          (should (= (window-point)
                     (if enabled
                         (marker-position (th-tts--chunk-beg (th-tts--session-chunk 1)))
                       (point-min)))))))))

;;;; Header line and mode

(defun th-tts-test--header-text ()
  "The text of the current buffer's header line."
  (substring-no-properties (mapconcat #'identity header-line-format "")))

(defun th-tts-test--click (label)
  "Click the button LABEL in the current buffer's header line."
  (let* ((header (mapconcat #'identity header-line-format ""))
         (pos (string-search label header)))
    (should pos)
    (button-activate (cons header pos) t)))

(ert-deftest th-tts-test-header-playback ()
  "The header line follows the session, and its buttons control it."
  (let ((th-tts-header-labels nil))
    (th-tts-test--with-long-session 1
      (th-tts-mode 1)
      (cl-flet ((shows (button progress)
                  (th-tts-test--settled-statuses)
                  (should (string-search button (th-tts-test--header-text)))
                  (should (string-search progress (th-tts-test--header-text)))))
        (shows "[Pause]" "| 1 / 8")
        (th-tts-test--click "[Next]")
        (shows "[Pause]" "| 2 / 8")
        (th-tts-test--click "[Prev]")
        (shows "[Pause]" "| 1 / 8")
        (th-tts-test--click "[Pause]")
        (should (eq (th-tts--session-status th-tts--current-session) 'paused))
        (should (string-search "[Play]" (th-tts-test--header-text)))
        (should-not (string-search "[Pause]" (th-tts-test--header-text)))
        (th-tts-test--click "[Play]")
        (shows "[Pause]" "| 1 / 8")
        (th-tts-test--click "[Stop]")
        (should-not (th-tts--current-session-active-p))
        (should-not (string-search "[Stop]" (th-tts-test--header-text)))))))

(ert-deftest th-tts-test-header-region ()
  "With a region, the header line offers to read that."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (transient-mark-mode t))
      (ert-with-test-buffer (:name "src")
        (insert "One two three.")
        (th-tts-mode 1)
        (should (string-search "[Read Buffer]" (th-tts-test--header-text)))
        (goto-char 5)
        (push-mark 8 t t)
        (run-hooks 'post-command-hook)
        (th-tts-test--click "[Read Region]")
        (should (equal (th-tts-test--chunk-texts) '("two")))
        (should-not (region-active-p))
        (run-hooks 'post-command-hook)
        (should (string-search "[Read Buffer]" (th-tts-test--header-text)))))))

(ert-deftest th-tts-test-mode ()
  "Reading turns the mode on, if enabled; turning it off restores the header line."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub"))))
      (ert-with-test-buffer (:name "src")
        (insert "One.")
        (setq header-line-format "mine")
        (th-tts-read)
        (should-not th-tts-mode)
        (let ((th-tts-enable-automode t))
          (th-tts-read))
        (should th-tts-mode)
        (should (string-search "/TTS/" (th-tts-test--header-text)))
        (should (memq #'th-tts--check-region-change post-command-hook))
        (th-tts-mode -1)
        (should (equal header-line-format "mine"))
        (should-not (memq #'th-tts--check-region-change post-command-hook))))))

(ert-deftest th-tts-test-change-settings ()
  "Voice and speed change everywhere or in one buffer, and the header line shows it."
  (let ((th-tts-backends (list (th-tts-make-lemonade-voice-design)))
        (th-tts-current-backend nil)
        (th-tts-voice nil)
        (th-tts-speed 1)
        (th-tts-header-labels nil)
        answer)
    (cl-letf (((symbol-function 'read-number) (lambda (&rest _) answer))
              ((symbol-function 'read-string) (lambda (&rest _) answer)))
      (with-temp-buffer
        (th-tts-mode 1)
        (setq answer 1.5)
        (th-tts-set-speed nil)
        (should (equal (default-value 'th-tts-speed) 1.5))
        (should (string-search "[Speed: 1.5]" (th-tts-test--header-text)))
        (setq answer "a deep voice")
        (th-tts-set-voice nil)
        (should (equal (default-value 'th-tts-voice) "a deep voice"))
        (should (string-search "[Voice: a deep voice]" (th-tts-test--header-text)))
        ;; from the header line, only in this buffer
        (setq answer 2)
        (th-tts-test--click "[Speed:")
        (should (equal (list th-tts-speed (default-value 'th-tts-speed)) '(2 1.5)))
        (should (string-search "[Speed: 2]" (th-tts-test--header-text)))
        ;; no input: the backend's default
        (setq answer "")
        (th-tts-test--click "[Voice:")
        (should (equal (list th-tts-voice (default-value 'th-tts-voice))
                       '(nil "a deep voice")))))))

(ert-deftest th-tts-test-nothing-to-read ()
  "With no text to read, the current session goes on."
  (th-tts-test--with-long-session 1
    (th-tts-test--settled-statuses)
    (let ((session th-tts--current-session))
      (with-temp-buffer
        (should-error (th-tts-read) :type 'user-error))
      (should (eq th-tts--current-session session))
      (should (eq (th-tts--session-status session) 'playing)))))

;;;; Header line escaping

(ert-deftest th-tts-test-header-percent ()
  "A % in a voice is escaped for the header line, and alignment counts it once."
  (let ((th-tts-backends (list (th-tts-make-lemonade-voice-design)))
        (th-tts-current-backend nil)
        (th-tts-voice "a 100% calm voice"))
    (pcase-let ((`(,_left ,space ,right) (th-tts--header-line-format)))
      (should (string-search "[♪ a 100%% calm voice]" right))
      (should (equal (plist-get (cdr (get-text-property 0 'display space)) :align-to)
                     `(- right ,(1- (string-width right))))))))

;;;; Highlighting follows edits

(ert-deftest th-tts-test-highlight-follows-edits ()
  "Text inserted while reading does not shift later highlights; stop frees markers."
  (th-tts-test--with-session-env
    (let ((th-tts-backends (list (th-tts-test-stub-create :name "stub")))
          (th-tts-enable-highlighting t)
          (th-tts-test--play-command '("sleep" "10")))
      (ert-with-test-buffer (:name "src")
        (insert th-tts-test--text)
        (th-tts-read)
        (should (th-tts-test--wait
                 (lambda () (equal (th-tts-test--statuses) '(playing ready ready))) 5))
        (goto-char (point-min))
        (insert "Inserted while reading.  ")
        ;; and some text right before the second sentence, at its edge
        (goto-char (th-tts--chunk-beg (th-tts--session-chunk 1)))
        (insert "Edge.  ")
        (th-tts-next)
        (let ((ov (th-tts--chunk-overlay (th-tts--session-chunk 1))))
          (should (equal (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
                         "The second sentence.")))
        (let ((markers (cl-loop for c across (th-tts--session-chunks th-tts--current-session)
                                collect (th-tts--chunk-beg c))))
          (th-tts-stop)
          (should (cl-notany #'marker-buffer markers)))))))

;;;; Requests via curl's standard input

(ert-deftest th-tts-test-curl-config-escaping ()
  (should (equal (th-tts--curl-config '(("header" . "A: b\"c\\d")
                                        ("data-binary" . "x\ny\tz\r")))
                 "header = \"A: b\\\"c\\\\d\"\ndata-binary = \"x\\ny\\tz\\r\"\n")))

(defconst th-tts-test--echo-server
  "import http.server, json, sys
class H(http.server.BaseHTTPRequestHandler):
    def do_POST(self):
        body = self.rfile.read(int(self.headers['Content-Length']))
        with open(sys.argv[1], 'w') as f:
            json.dump({'auth': self.headers.get('Authorization'), 'body': body.decode()}, f)
        self.send_response(200); self.end_headers(); self.wfile.write(b'RIFF')
    def log_message(self, *a): pass
s = http.server.HTTPServer(('127.0.0.1', 0), H)
print(s.server_address[1], flush=True)
s.handle_request()
"
  "A one-request HTTP server recording the Authorization header and body.")

(ert-deftest th-tts-test-request-not-on-command-line ()
  "Body and API key reach the server exactly, but not via curl's command line."
  (skip-unless (executable-find "python3"))
  (let* ((record (make-temp-file "th-tts-test-echo-" nil ".json"))
         (port nil)
         (server (make-process :name "th-tts-test-echo" :noquery t :connection-type 'pipe
                               :command (list "python3" "-I" "-c" th-tts-test--echo-server record)
                               :filter (lambda (_p s) (setq port (string-to-number s)))))
         (text (concat "Quote \" back\\slash tab\t åäö \\n " (make-string 200000 ?x)))
         (key "s3cr\"et\\key")
         (b (th-tts-openai-create :name "echo" :model "m" :api-key key :default-voice "v"))
         (settings '(:voice "v" :speed 1 :format "wav"))
         (file (make-temp-file "th-tts-test-" nil ".wav"))
         res)
    (unwind-protect
        (progn
          (should (th-tts-test--wait (lambda () port) 10))
          (setf (th-tts-openai-url b) (format "http://127.0.0.1:%d" port))
          (let ((proc (th-tts-generate b text file settings (lambda (e) (setq res (list e))))))
            (should-not (cl-some (lambda (a) (or (string-search "s3cr" a) (string-search "åäö" a)))
                                 (process-command proc))))
          (should (th-tts-test--wait (lambda () res) 10))
          (should (equal res '(nil)))
          (let ((rec (with-temp-buffer (insert-file-contents record)
                                       (json-parse-buffer :object-type 'alist))))
            (should (equal (alist-get 'auth rec) (concat "Bearer " key)))
            (should (equal (alist-get 'body rec) (th-tts--openai-payload b text settings)))))
      (delete-process server)
      (delete-file record)
      (delete-file file))))

;;;; Starting a server

(defconst th-tts-test--slow-server
  "import http.server, sys
class H(http.server.BaseHTTPRequestHandler):
    asked = 0
    def do_GET(self):
        H.asked += 1
        ready = H.asked > 1 and self.path == '/health'
        self.send_response(200 if ready else 503); self.end_headers()
        self.wfile.write(b'{}' if ready else b'{\"error\": \"still loading\"}')
    def log_message(self, *a): pass
print('stand-in server started', flush=True)
http.server.HTTPServer(('127.0.0.1', int(sys.argv[1])), H).serve_forever()
"
  "An HTTP server that is healthy from the second time it is asked.")

(defun th-tts-test--free-port ()
  "Return a TCP port on 127.0.0.1 that nothing listens to."
  (let ((server (make-network-process :name "th-tts-test-port" :server t :noquery t
                                      :host "127.0.0.1" :service t :family 'ipv4)))
    (prog1 (process-contact server :service)
      (delete-process server))))

(ert-deftest th-tts-test-start-server ()
  "The server is started, and asked until it is ready."
  :tags '(:slow)
  (skip-unless (executable-find "python3"))
  (let* ((port (number-to-string (th-tts-test--free-port)))
         (th-tts-current-backend nil)
         (th-tts-backends
          (list (th-tts-openai-create
                 :name "slow" :url (concat "http://127.0.0.1:" port) :health-path "/health"
                 :start-command (list "python3" "-I" "-c" th-tts-test--slow-server port)))))
    (unwind-protect
        (th-tts-test--capturing-messages msgs
          (call-interactively #'th-tts-start-server)
          (should (member "TTS: starting slow..." msgs))
          (should-not (member "TTS: slow is ready." msgs))
          (should (process-live-p (get-process "th-tts-server-slow")))
          (should (th-tts-test--wait (lambda () (member "TTS: slow is ready." msgs)) 15))
          ;; what the server prints is in the log
          (with-current-buffer th-tts-log-buffer-name
            (should (string-search "[th-tts-server-slow] stand-in server started"
                                   (buffer-string)))))
      (when-let* ((process (get-process "th-tts-server-slow")))
        (delete-process process)))))

(ert-deftest th-tts-test-start-server-gives-up ()
  "A server that is not ready in time is reported, with the reason."
  (let ((backend (th-tts-openai-create
                  :name "dead" :health-path "/health"
                  :url (format "http://127.0.0.1:%d" (th-tts-test--free-port)))))
    (th-tts-test--capturing-messages msgs
      ;; started ten seconds ago, with five to get ready, by a command that
      ;; may well have ended, as "podman run -d" does
      (let ((process (th-tts-test--done-process #'ignore)))
        (should (th-tts-test--wait (lambda () (not (process-live-p process))) 5))
        (th-tts--poll-health backend process 5 (- (float-time) 10)))
      (should (th-tts-test--wait
               (lambda ()
                 (cl-some (lambda (message)
                            (string-match-p
                             (rx bos "TTS: dead did not become healthy within 5s: " nonl)
                             message))
                          msgs))
               10)))))

(ert-deftest th-tts-test-start-server-command-fails ()
  "If the start command fails that is reported, without waiting for the server.
Unless there is a healthy server, for example one already running."
  :tags '(:slow)
  (let ((command '("sh" "-c" "echo no such image >&2; exit 3")))
    (th-tts-test--capturing-messages msgs
      (th-tts-server-start
       (th-tts-openai-create
        :name "broken" :health-path "/health" :start-command command
        :url (format "http://127.0.0.1:%d" (th-tts-test--free-port))))
      (should (th-tts-test--wait
               (lambda ()
                 (member (concat "TTS: broken failed to start (exit status 3). "
                                 "Check buffer *th-tts-log* for details.")
                         msgs))
               5))
      (with-current-buffer th-tts-log-buffer-name
        (should (string-search "[th-tts-server-broken] no such image" (buffer-string))))
      ;; and that is the end of it
      (setq msgs nil)
      (th-tts-test--wait #'ignore 1.5)
      (should-not (cl-some (lambda (message) (string-search "broken" message)) msgs)))
    (th-tts-test--capturing-messages msgs
      (let ((process (th-tts-test--done-process #'ignore command)))
        (should (th-tts-test--wait (lambda () (not (process-live-p process))) 5))
        (th-tts--poll-health (th-tts-test-stub-create :name "running") process 5 (float-time))
        (should (member "TTS: running is ready." msgs))))))

(ert-deftest th-tts-test-start-server-without-checks ()
  "Without a start command there is an error; without a health check, no waiting."
  (should-error (th-tts-server-start (th-tts-test-stub-create :name "stub"))
                :type 'user-error)
  (th-tts-test--capturing-messages msgs
    (th-tts-server-start (th-tts-test-stub-create :name "stub" :start-command '("true")))
    (should (member "TTS: stub is ready." msgs)))
  (let ((result 'none))
    (th-tts-server-check-health (th-tts-openai-create :name "x" :url "http://127.0.0.1:1")
                                (lambda (err) (setq result err)))
    (should-not result)))

;;;; Integration with live servers

(ert-deftest th-tts-test-kokoro-fastapi-live ()
  :tags '(:integration :slow)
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
  :tags '(:integration :slow)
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
