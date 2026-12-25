;;; th-tts.el --- Text-to-Speech (TTS) with pluggable backends -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Diogo Doreto
;; Copyright (C) 2026 Peter Gille

;; Author: Diogo Doreto <diogo@doreto.com.br>
;; Maintainer: Peter Gille
;; Version: 2.0.1
;; Keywords: convenience languages multimedia tools
;; Package-Requires: ((emacs "31.1"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A fork of tts.el (https://github.com/DiogoDoreto/emacs-tts) with
;; pluggable backends, renamed to th-tts so it can coexist with upstream.
;;
;; Text is split into sentences that are synthesized and played one after
;; another, without blocking Emacs.
;;
;; Configure servers in `th-tts-backends' (instances built with
;; `th-tts-make-kokoro-fastapi', `th-tts-make-lemonade' and the like, see
;; th-tts-backend.el) and pick one with `th-tts-select-backend'.  If the
;; backend has a start command, `th-tts-start-server' launches its server;
;; otherwise run the server however you like.  Call `th-tts-read' to read
;; the region, the buffer, or a string, `th-tts-read-paragraph' and
;; `th-tts-read-sentence' to read the paragraph or sentence at point, and
;; `th-tts-stop' to stop.  Change
;; the voice and speed with `th-tts-set-voice' and `th-tts-set-speed'; a
;; prefix argument makes the setting buffer-local.  Logs and process output
;; go to the *th-tts-log* buffer.  If `th-tts-enable-automode' is non-nil,
;; `th-tts-mode' is enabled when playback starts, showing a header line
;; with progress and controls.
;;
;; To add a backend type, see the commentary of th-tts-backend.el.  To add
;; an audio player, define a function like `th-tts--ffplay-play-audio' and
;; add it to `th-tts-frontend-play-function-alist'.  To transform text
;; before synthesis, add functions to `th-tts-preprocessing-functions'.

;;; Changelog:

;; - 2.0.1: Require Emacs 31.1, the only version tested.
;; - 2.0.0: Fork as th-tts.  Backends are `cl-defstruct' instances with
;;          generic functions (th-tts-backend.el); Kokoro-FastAPI and
;;          lemonade are presets of one OpenAI-compatible backend.  Voice
;;          and speed are backend-independent settings, applied from the
;;          session's buffer for every chunk.  The header-line controls are
;;          drawn by the core.  Starting a server is optional per backend.
;; - 1.2.1: Force curl to talk to kokoro endpoint over ipv4
;; - 1.2.0: Allow the customization of the extension of the generated audio
;;          files. Also default to wav.
;; - 1.1.0: Write on the minibuffer when Kokoro server has started.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'th-tts-backend)

(defgroup th-tts nil
  "Text-to-speech with pluggable backends."
  :group 'multimedia
  :prefix "th-tts-")

;;;; Backend selection and settings

(defcustom th-tts-backends
  (list (th-tts-make-lemonade)
        (th-tts-make-kokoro-fastapi))
  "Configured backends, offered by `th-tts-select-backend'.
The first one is used until another is selected."
  :type '(repeat sexp)
  :group 'th-tts)

(defvar th-tts-current-backend nil
  "The backend in use, or nil for the first of `th-tts-backends'.
Set it with `th-tts-select-backend'; it may be buffer-local.")

(defcustom th-tts-voice nil
  "Voice to use, or nil for the backend's default voice.
For backends without a fixed voice list this is free text (for example a
MOSS voice-design description).  `th-tts-set-voice' with a prefix
argument sets it buffer-locally."
  :type '(choice (const :tag "Backend default" nil) string)
  :group 'th-tts)

(defcustom th-tts-speed 1.1
  "Speech speed multiplier."
  :type 'number
  :group 'th-tts)

(defcustom th-tts-frontend 'ffplay
  "The TTS frontend currently in use for playing audio files."
  :type 'symbol
  :group 'th-tts)

(defcustom th-tts-frontend-play-function-alist
  '((ffplay . th-tts--ffplay-play-audio))
  "Alist mapping frontends to their audio playback functions."
  :type '(alist :key-type symbol :value-type function)
  :group 'th-tts)

(defcustom th-tts-pronunciations nil
  "Words to say differently, as an alist of (WRITTEN . SPOKEN).
WRITTEN is replaced by SPOKEN in the text sent to the backend, to fix a
mispronounced word, as in (\"alist\" . \"a-list\"), or to expand an
abbreviation, as in (\"e.g.\" . \"for example\").
WRITTEN matches as a whole word, not inside a longer one, and literally,
not as a regexp.  An entry without capital letters matches regardless of
case; one with them only exactly as written, so (\"US\" . \"U S\") does
not change \"us\".  All entries are replaced in a single pass, longest
first: SPOKEN is not itself replaced again.  Can be set buffer-locally.
Applied by `th-tts--preprocess-pronunciations', which must be in
`th-tts-preprocessing-functions' (it is by default)."
  :type '(alist :key-type (string :tag "Written")
                :value-type (string :tag "Spoken"))
  :group 'th-tts)

(defcustom th-tts-preprocessing-functions
  '(th-tts--preprocess-org-markup th-tts--preprocess-collapse-whitespace
    th-tts--preprocess-org-links th-tts--preprocess-pronunciations)
  "List of functions to preprocess TTS text per sentence, applied in order.
Each function takes a string (sentence text) and returns the transformed string.
The string has the text properties of the buffer, such as `face' from
syntax highlighting; those left at the end are removed.  Replaced text
loses them, so functions that use them should come first.  The functions
run in the buffer being read, with `th-tts-source-bounds' bound."
  :type '(repeat function)
  :group 'th-tts)

(defcustom th-tts-org-blocks
  '((src-block . announce) (example-block . announce) (fixed-width . announce)
    (export-block . announce) (table . announce)
    (comment . skip) (comment-block . skip)
    (quote-block . announce) (verse-block . read) (center-block . read)
    (special-block . read) (dynamic-block . read))
  "How to read blocks and similar elements in Org buffers.
An alist from the type of an Org element to one of:
- `announce': say only what it is, e.g. \"Code block, python, 3 lines.\"
  Quotes and other blocks of ordinary text are read, between \"Quote.\"
  and \"Unquote.\", or the name of the block and its end.
- `read': read the contents, without the lines that delimit the block.
  Verse is read line by line, and a table row by row.
- `skip': leave it out, without a word.
A type that is not listed is read as any other text, delimiters included.
When the text to read begins or ends within a code block, table or
comment, or is exactly one, that part is always read as it is."
  :type '(alist :key-type (symbol :tag "Element type")
                :value-type (choice (const announce) (const read) (const skip)))
  :group 'th-tts)

(defcustom th-tts-org-date-format "%A, %B %-d, %Y"
  "How dates in Org timestamps are read, as for `format-time-string'.
Day and month names are in English, as are the words around the date."
  :type 'string
  :group 'th-tts)

(defcustom th-tts-first-chunk-max-length 100
  "Split a first sentence longer than this many characters, or nil.
Playback waits for the first sentence to be synthesized; the following
ones are synthesized while it plays.  The wait grows with its length:
about 0.4 s for 25 characters, 0.9 s for 90 and 3 to 4.6 s for 320, on
lemonade and Kokoro-FastAPI on a CPU (2026-12-22).  A longer first
sentence is therefore split at its last comma, semicolon, colon or
spaced dash within this many characters of its start, so that a short
piece is heard sooner.  It is not split if there is no such place.
Intonation does not carry across the split, which may be audible."
  :type '(choice (natnum :tag "Characters")
                 (const :tag "Never split" nil))
  :group 'th-tts)

(defcustom th-tts-sentence-end-double-space 'buffer
  "Whether a sentence ends only at a period followed by two spaces.
This decides where text is split into chunks, and which sentence
`th-tts-read-sentence' reads.
- `buffer': use `sentence-end-double-space' of the buffer being read,
  as editing commands like \\[forward-sentence] do there.
- nil: a single space after a period ends a sentence.  Suits most text
  not written in Emacs.  Abbreviations such as \"e.g.\" or \"Dr.\" do not
  end one, see `th-tts-abbreviations'.
- t: two spaces are needed (or the end of a line).  Single-spaced text
  is then read a paragraph, not a sentence, at a time.
Has no effect in a buffer that sets the variable `sentence-end' to its
own regexp, which `sentence-end-double-space' does not influence."
  :type '(choice (const :tag "As the buffer's `sentence-end-double-space'" buffer)
                 (const :tag "One space ends a sentence" nil)
                 (const :tag "Two spaces end a sentence" t))
  :group 'th-tts)

(defcustom th-tts-abbreviations
  '(;; English
    "Mr" "Mrs" "Ms" "Dr" "Prof" "St" "Jr" "Sr" "Mt" "Capt" "Col" "Gen" "Lt"
    "Sgt" "Gov" "Sen" "Rep" "Rev" "vs" "etc" "cf" "al" "approx" "ca" "Fig"
    "No" "Nos" "Vol" "pp" "Ch" "Sec" "Ed" "Eds" "Inc" "Ltd" "Co" "Corp"
    "Dept" "Ave" "Rd" "Jan" "Feb" "Mar" "Apr" "Jun" "Jul" "Aug" "Sep"
    "Sept" "Oct" "Nov" "Dec"
    ;; Swedish
    "t.ex" "bl.a" "osv" "dvs" "mm" "m.fl" "mfl" "s.k" "resp" "jfr" "fr.o.m"
    "t.o.m" "f.d" "e.Kr" "f.Kr" "kl" "nr" "st" "kap" "sid" "obs" "tel"
    "ang" "enl" "inkl" "exkl" "ev" "pga" "p.g.a" "fil.dr" "doc" "ff")
  "Abbreviations after whose final period a sentence does not end.
Written without that period; inner periods are kept, as in \"t.ex\".
Matched without regard to case, as a whole word.  Runs of single letters
with periods (\"e.g.\", \"U.S.\", \"J.\") and a number alone at the start of
a line (\"1.\") are recognized without being listed.  A real sentence end
that looks like an abbreviation (\"…and so on, etc.\") only makes two
sentences one chunk.  Matters only where one space can end a sentence,
see `th-tts-sentence-end-double-space'."
  :type '(repeat string)
  :group 'th-tts)

(defmacro th-tts--with-sentence-rules (&rest body)
  "Run BODY with sentences ending as `th-tts-sentence-end-double-space' says."
  (declare (indent 0) (debug t))
  `(let ((sentence-end-double-space
          (if (eq th-tts-sentence-end-double-space 'buffer)
              sentence-end-double-space
            th-tts-sentence-end-double-space)))
     ,@body))

(defconst th-tts--word-boundary-before
  ;; Grouped: an ungrouped \\| would take everything concatenated after
  ;; it as the second alternative
  (concat "\\(?:" (rx (or bol (any " \t(\"'“‘[«"))) "\\)")
  "Regexp for what may precede an abbreviation.")

(defvar th-tts--abbreviations-regexp-cache nil
  "Cons of a copy of `th-tts-abbreviations' and the regexp made from it.")

(defun th-tts--abbreviations-regexp ()
  "Return a regexp matching any of `th-tts-abbreviations' and its period.
It is kept until the option changes: making it for every sentence created
so much garbage that collecting it took most of the time of splitting a
long text."
  (unless (equal (car th-tts--abbreviations-regexp-cache) th-tts-abbreviations)
    (setq th-tts--abbreviations-regexp-cache
          ;; a copy, to notice changes made to the list in place
          (cons (copy-sequence th-tts-abbreviations)
                (concat th-tts--word-boundary-before
                        (regexp-opt th-tts-abbreviations) "\\."))))
  (cdr th-tts--abbreviations-regexp-cache))

(defun th-tts--abbreviation-before-point-p ()
  "Return non-nil if the period just before point ends an abbreviation.
See `th-tts-abbreviations'."
  (let ((case-fold-search t)
        (bol (line-beginning-position)))
    (and (eq (char-before) ?.)
         (or (and th-tts-abbreviations
                  (looking-back (th-tts--abbreviations-regexp) bol))
             ;; single letters with periods: e.g. i.e. U.S. J.
             (looking-back (concat th-tts--word-boundary-before (rx (+ alpha "."))) bol)
             ;; a list number: "1." alone at the start of a line
             (looking-back (rx bol (* blank) (+ digit) ".") bol)))))

(defun th-tts--sentence-continues-p ()
  "Return non-nil if the sentence ending at point continues past it.
That is, if it ends in an abbreviation, and is not at the end of a line
that ends a block: one followed by a blank line, the end of the buffer or
a paragraph start (such as an Org heading or list item), or one that is
an outline heading itself."
  (and (th-tts--abbreviation-before-point-p)
       (not (save-excursion
              (skip-chars-forward " \t")
              (and (eolp)
                   (or (and (or (derived-mode-p 'outline-mode)
                                (bound-and-true-p outline-minor-mode))
                            (save-excursion (beginning-of-line)
                                            (looking-at outline-regexp)))
                       (progn (forward-line 1)
                              (or (eobp)
                                  (looking-at (rx (* blank) eol))
                                  (looking-at paragraph-start)))))))))

(defun th-tts--forward-sentence ()
  "Move to the end of the sentence, like `forward-sentence'.
Unlike it, do not stop after an abbreviation that continues the sentence,
see `th-tts--sentence-continues-p'."
  (forward-sentence)
  (while (and (not (eobp))
              (th-tts--sentence-continues-p)
              (let ((pos (point)))
                (forward-sentence)
                (> (point) pos)))))

(defun th-tts--backward-sentence ()
  "Move to the start of the sentence, like `backward-sentence'.
Unlike it, do not stop after an abbreviation that continues the sentence,
see `th-tts--sentence-continues-p'."
  (backward-sentence)
  (while (and (not (bobp))
              (save-excursion
                (skip-chars-backward " \t\n")
                (th-tts--sentence-continues-p))
              (let ((pos (point)))
                (backward-sentence)
                (< (point) pos)))))

(defface th-tts-highlight
  '((t (:inherit highlight)))
  "Face for highlighting sentences being spoken by TTS."
  :group 'th-tts)

(defcustom th-tts-enable-highlighting t
  "Enable highlighting of sentences being spoken by TTS."
  :type 'boolean
  :group 'th-tts)

(defcustom th-tts-enable-autoscroll t
  "Enable automatic scroll of the buffer window to keep spoken text visible."
  :type 'boolean
  :group 'th-tts)

(defcustom th-tts-enable-automode t
  "Automatically enable `th-tts-mode' when starting TTS playback."
  :type 'boolean
  :group 'th-tts)

(defvar th-tts--current-session nil
  "The active TTS session, instance of `th-tts--session', or nil if none.")

(defvar-local th-tts--region-active-p nil
  "Buffer-local flag tracking if a region is active for header-line updates.")

(defvar-local th-tts--original-header-line-format nil
  "The header line `th-tts-mode' replaced, restored when it is disabled.")

(defun th-tts--backend (&optional noerror)
  "Return the backend in use in the current buffer.
Signal a `user-error' if none is configured, unless NOERROR."
  (or th-tts-current-backend
      (car th-tts-backends)
      (unless noerror
        (user-error "TTS: no backend configured; see `th-tts-backends'"))))

(defun th-tts--effective-voice (backend)
  "Return the voice BACKEND will be asked for in the current buffer.
That is `th-tts-voice', unless it is nil or not one of BACKEND's voices,
in which case it is BACKEND's default voice."
  (let ((voice (or th-tts-voice (th-tts-backend-default-voice backend)))
        (voices (th-tts-voices backend)))
    (if (or (null voices) (member voice voices))
        voice
      (th-tts-backend-default-voice backend))))

(defun th-tts--resolve-settings (backend)
  "Return the request settings plist for BACKEND in the current buffer."
  (let ((voice (th-tts--effective-voice backend)))
    (when (and th-tts-voice (not (equal voice th-tts-voice)))
      ;; Typically a voice left over from another backend: say so rather
      ;; than send a voice the server would reject or misinterpret.
      (message "TTS: voice %S is not offered by %s; using %S"
               th-tts-voice (th-tts-backend-name backend) voice))
    (list :voice voice
          :speed th-tts-speed
          :format (th-tts-backend-audio-format backend))))

;;;; Frontend: ffplay

(defun th-tts--ffplay-play-audio (file callback)
  "Play the audio FILE using ffplay.
Call CALLBACK with error or nil when playback finishes."
  (make-process
   :name "th-tts-ffplay"
   :command (list "ffplay" "-nodisp" "-autoexit" "-v" "level+error" file)
   :noquery t
   :buffer (get-buffer-create th-tts-log-buffer-name)
   :filter #'th-tts--log-filter
   :sentinel (lambda (_proc event)
               (funcall callback
                        (unless (string= event "finished\n")
                          (string-trim event))))))

;;;; Data Structures

(cl-defstruct (th-tts--chunk (:constructor th-tts--chunk-create (index text &optional beg end)))
  "Represents a single unit of TTS synthesis and playback."
  index
  text
  (beg nil :documentation "Marker (or position) in the session's buffer where this chunk begins.
Used for highlighting and autoscroll.")
  (end nil :documentation "Marker (or position) in the session's buffer where this chunk ends.")
  (status 'pending :documentation "pending | requesting | ready | playing | error")
  (file nil :documentation "path to the generated audio file")
  (request-proc nil :documentation "Process for audio generation.")
  (audio-proc nil :documentation "Process for audio playback.")
  (overlay nil :documentation "Overlay for highlighting the sentence.")
  (error nil :documentation "Error string if status is error."))

(cl-defstruct (th-tts--session
               (:constructor th-tts--session-create
                             (sentences
                              buffer
                              &aux (chunks (cl-loop for sentence in sentences
                                                    for index from 0
                                                    collect (apply #'th-tts--chunk-create index sentence)
                                                    into lst
                                                    finally return (vconcat lst))))))
  "Represents a multi-chunk TTS streaming session."
  (id (format-time-string "%Y%m%d%H%M%S"))
  (current-chunk-index 0 :documentation "Index of currently playing chunk.")
  (status 'playing :documentation "playing | paused | stopped. Indicates session status.")
  (buffer nil :documentation "Buffer where TTS is playing; settings are read from it.")
  (chunks nil :type vector :documentation "Vector of `th-tts--chunk'.")
  (dir nil :documentation "Temporary directory holding the session's audio files.
Created on first use by `th-tts--session-directory', deleted with all its
files by `th-tts--session-delete-files'."))

(defun th-tts--session-directory (session)
  "Return SESSION's temporary directory for audio files, creating it if needed."
  (or (th-tts--session-dir session)
      (setf (th-tts--session-dir session)
            (make-temp-file (format "th-tts-%s-" (th-tts--session-id session)) t))))

(defun th-tts--own-temp-directory-p (dir)
  "Return non-nil if DIR looks like a session directory made by th-tts.
That is, a real directory (not a symlink) named th-tts-* directly inside
variable `temporary-file-directory'.  Guards the recursive delete against a
corrupted or unexpected path."
  (and (stringp dir)
       (file-directory-p dir)
       (not (file-symlink-p (directory-file-name dir)))
       (string-prefix-p "th-tts-" (file-name-nondirectory (directory-file-name dir)))
       (file-equal-p (file-name-directory (directory-file-name dir))
                     temporary-file-directory)))

(defun th-tts--session-delete-files (session)
  "Delete SESSION's temporary directory and the audio files in it.
Refuses, with a log entry, if the directory is not one th-tts made."
  (when-let* ((dir (th-tts--session-dir session)))
    (setf (th-tts--session-dir session) nil)
    (cond ((not (file-exists-p dir)))
          ((not (th-tts--own-temp-directory-p dir))
           (th-tts--log "th-tts--session-delete-files"
                        (format "refusing to delete unexpected directory %S" dir)))
          (t (condition-case err
                 (delete-directory dir t)
               (file-error
                (th-tts--log "th-tts--session-delete-files"
                             (format "could not delete %s: %s"
                                     dir (error-message-string err)))))))))

(defun th-tts--delete-session-files-on-exit ()
  "Delete the current session's audio files; for `kill-emacs-hook'."
  (when th-tts--current-session
    (th-tts--session-delete-files th-tts--current-session)))

(add-hook 'kill-emacs-hook #'th-tts--delete-session-files-on-exit)

(defun th-tts--current-session-active-p ()
  "Return t when a current session exists and it has not been stopped."
  (and th-tts--current-session
       (not (eq (th-tts--session-status th-tts--current-session) 'stopped))))

(defun th-tts--session-chunk (index)
  "Return chunk at INDEX of current session or nil."
  (aref (th-tts--session-chunks th-tts--current-session) index))

(defun th-tts--current-chunk ()
  "Return the current chunk of the current session."
  (when th-tts--current-session
    (when-let* ((current-index (th-tts--session-current-chunk-index th-tts--current-session)))
      (th-tts--session-chunk current-index))))

;;;; Pre-processing

(defvar th-tts-source-bounds nil
  "While preprocessing, the (BEG . END) of the text in the current buffer.
For functions in `th-tts-preprocessing-functions' that look at the buffer
itself, e.g. with `syntax-ppss', `org-element-at-point' or tree-sitter.
Offsets into the string match offsets from BEG only for the first
function, as earlier ones may have changed the text.")

(defvar org-effort-property)
(declare-function org-duration-p "org-duration" (duration &optional canonical))
(declare-function org-duration-to-minutes "org-duration" (duration &optional canonical))
(defvar org-emph-re)
(defvar org-verbatim-re)

(defun th-tts--face-at-p (pos text &rest faces)
  "Return non-nil if TEXT has one of FACES at POS."
  (let ((face (get-text-property pos 'face text)))
    (seq-intersection (ensure-list face) faces)))

(defun th-tts--org-strip-emphasis (text)
  "Remove the emphasis markers in TEXT, e.g. the asterisks of *bold*.
Only where Org fontified them as emphasis, so not in source blocks."
  ;; Verbatim last and once: markers inside =code= are not markup.  The
  ;; others repeatedly, as they nest.
  (pcase-dolist (`(,re . ,nested) `((,org-emph-re . t) (,org-verbatim-re)))
    (let ((start 0))
      (while (string-match re text start)
        (if (and (get-text-property (match-beginning 3) 'org-emphasis text)
                 ;; Org sets that property within blocks too
                 (not (th-tts--face-at-p (match-beginning 3) text 'org-block)))
            (let ((beg (match-beginning 2)))
              (setq start (if nested beg (+ beg (length (match-string 4 text))))
                    text (concat (substring text 0 beg)
                                 (match-string 4 text)
                                 (substring text (match-end 2)))))
          (setq start (match-end 3))))))
  text)

(defconst th-tts--org-timestamp-regexp
  (let ((timestamp (rx (any "<[") (= 4 digit) "-" (= 2 digit) "-" (= 2 digit)
                       (* (not (any "]>\n"))) (any "]>"))))
    (concat "\\(" timestamp "\\)"
            "\\(?:--\\(" timestamp "\\)"
            ;; the duration of a CLOCK line
            "\\(?:[ \t]*=>[ \t]*\\([0-9]+:[0-9][0-9]\\)\\)?\\)?"))
  "Matches an Org timestamp (1), or a range to (2) of a written duration (3).")

(defun th-tts--org-parse-timestamp (timestamp)
  "Return (DATE START END REPEATER) for the Org TIMESTAMP, a string.
DATE is a list (YEAR MONTH DAY), START and END are strings such as
\"10:00\" or nil, REPEATER is a string such as \"1w\" or nil."
  (let ((date (mapcar #'string-to-number
                      (split-string (substring timestamp 1 11) "-")))
        (time (rx (** 1 2 digit) ":" (= 2 digit)))
        start end repeater)
    (when (string-match (concat " \\(" time "\\)\\(?:-\\(" time "\\)\\)?") timestamp)
      (setq start (match-string-no-properties 1 timestamp)
            end (match-string-no-properties 2 timestamp)))
    (when (string-match (rx " " (or "+" "++" ".+") (group (+ digit) (any "hdwmy")))
                        timestamp)
      (setq repeater (match-string-no-properties 1 timestamp)))
    (list date start end repeater)))

(defun th-tts--org-encode-time (date time)
  "Return the Lisp time of DATE, a list (YEAR MONTH DAY), at TIME or midnight."
  (pcase-let ((`(,year ,month ,day) date)
              (`(,hour ,minute) (mapcar #'string-to-number
                                        (split-string (or time "0:00") ":"))))
    (encode-time (list 0 minute hour day month year nil -1 nil))))

(defun th-tts--count-noun (count noun)
  "Return COUNT and NOUN as text, with NOUN in the plural unless COUNT is 1."
  (format "%d %s%s" count noun (if (= count 1) "" "s")))

(defun th-tts--spoken-duration (minutes)
  "Return a duration of MINUTES in words, e.g. \"1 hour 30 minutes\"."
  (let* ((minutes (round minutes))
         (parts (cl-loop for (count . noun) in `((,(/ minutes 1440) . "day")
                                                 (,(/ (mod minutes 1440) 60) . "hour")
                                                 (,(mod minutes 60) . "minute"))
                         unless (zerop count) collect (th-tts--count-noun count noun))))
    (if parts (string-join parts " ") "0 minutes")))

(defun th-tts--org-spoken-timestamp (from &optional to duration)
  "Return the Org timestamp FROM, or the range from it to TO, in words.
DURATION is the one written after the range, as H:MM; without it the
duration is computed.  Between dates without times it counts both days."
  (pcase-let* ((`(,date ,start ,end ,repeater) (th-tts--org-parse-timestamp from))
               (`(,to-date ,to-time) (and to (th-tts--org-parse-timestamp to)))
               ;; <2026-12-24 Thu 10:00-11:30> is a range too
               (to-date (or to-date (and end date)))
               (to-time (if to to-time end))
               (say (lambda (date time)
                      (let ((system-time-locale "C"))
                        (concat (format-time-string th-tts-org-date-format
                                                    (th-tts--org-encode-time date nil))
                                (and time (concat " at " time))))))
               (repeat (and repeater
                            (let ((count (string-to-number repeater))
                                  (unit (cdr (assq (aref repeater (1- (length repeater)))
                                                   '((?h . "hour") (?d . "day") (?w . "week")
                                                     (?m . "month") (?y . "year"))))))
                              (concat ", repeating every "
                                      (if (= count 1) unit
                                        (th-tts--count-noun count unit)))))))
    (concat
     (if (not to-date)
         (funcall say date start)
       (let ((minutes
              (cond (duration (pcase-let ((`(,h ,m) (split-string duration ":")))
                                (+ (* 60 (string-to-number h)) (string-to-number m))))
                    ;; with a time on one side only, it is not known
                    ((eq (null start) (null to-time))
                     (+ (/ (float-time (time-subtract
                                        (th-tts--org-encode-time to-date to-time)
                                        (th-tts--org-encode-time date start)))
                           60)
                        (if start 0 1440))))))
         ;; across a change to or from summer time, a day is not 24 hours
         (when (and minutes (not start) (not duration))
           (setq minutes (* 1440 (round minutes 1440))))
         (concat "From " (funcall say date start) " to "
                 (if (and to-time (equal date to-date))
                     to-time
                   (funcall say to-date to-time))
                 (and minutes (>= minutes 0)
                      (concat ", duration " (th-tts--spoken-duration minutes))))))
     repeat)))

(defun th-tts--org-speak-timestamps (text)
  "Replace the Org timestamps and timestamp ranges in TEXT with words.
Only where Org fontified them as dates, and not in code."
  (let ((start 0))
    (while (string-match th-tts--org-timestamp-regexp text start)
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (if (and (th-tts--face-at-p (1+ beg) text 'org-date 'org-document-info)
                 (not (th-tts--face-at-p (1+ beg) text
                                         'org-block 'org-verbatim 'org-code)))
            (let ((spoken (save-match-data
                            (th-tts--org-spoken-timestamp (match-string 1 text)
                                                          (match-string 2 text)
                                                          (match-string 3 text)))))
              (setq start (+ beg (length spoken))
                    text (concat (substring text 0 beg) spoken (substring text end))))
          (setq start end)))))
  text)

(defun th-tts--org-line (line)
  "Return LINE of an Org buffer as it should be read, or nil to skip it.
What kind of line it is comes from the faces Org gave it."
  (let ((pos (string-match "[^ \t]" line))
        (case-fold-search t)
        structural)
    (cond
     ((null pos) line)
     ;; :PROPERTIES:, :END: and other drawer delimiters
     ((th-tts--face-at-p pos line 'org-drawer) nil)
     (t
      (cond
       ;; #+TITLE: text, and :PROPERTY: value
       ((or (and (th-tts--face-at-p pos line 'org-document-info-keyword 'org-meta-line)
                 (string-match (rx bos (* blank) "#+" (group (+ (not (any " \t:")))) ":")
                               line))
            (and (th-tts--face-at-p pos line 'org-special-keyword)
                 (string-match (rx bos (* blank) ":" (group (+ (not (any " \t:")))) (? "+") ":")
                               line)))
        (setq structural t
              line (let ((name (match-string 1 line))
                         (value (substring line (match-end 0))))
                     ;; the one property that is known to hold a duration
                     (when (and (string-equal-ignore-case name org-effort-property)
                                (org-duration-p (string-trim value)))
                       (setq value (concat " " (th-tts--spoken-duration
                                                (org-duration-to-minutes
                                                 (string-trim value))))))
                     (concat (string-replace "_" " " name) ":" value))))
       ;; SCHEDULED: and the like
       ((th-tts--face-at-p pos line 'org-special-keyword)
        (setq structural t))
       ;; * Heading
       ((string-match (rx bos (+ "*") (+ blank)) line)
        (setq structural t
              line (substring line (match-end 0)))))
      ;; :tag1:tag2: at the end, of a heading or #+FILETAGS:
      (when (and structural
                 (string-match (rx (+ blank) ":" (group (+ (any alnum "_@#%:"))) ":"
                                   (* blank) eos)
                               line))
        (setq line (concat (substring line 0 (match-beginning 0))
                           (if (eq ?: (aref line (1- (match-beginning 0)))) " " ", ")
                           (string-replace ":" ", " (match-string 1 line)))))
      ;; Lines are joined later: end this one, so that it does not run
      ;; into the next
      (if (and structural (string-match-p (rx (not (any ".!?:;, \t")) (* blank) eos) line))
          (concat (string-trim-right line) ".")
        line)))))

(defun th-tts--preprocess-org-markup (text)
  "Make the Org markup in TEXT natural to listen to, in `org-mode' buffers.
Keywords and properties lose their punctuation (\"#+TITLE: x\" is read
\"TITLE: x.\"), drawer delimiters are skipped, and headings lose their
stars and the colons around tags.  Emphasis markers are removed.
Timestamps, ranges of them and the Effort property are put into words,
see `th-tts-org-date-format'.
It mostly goes by the faces Org put on TEXT, so it must run before
functions that change the text, and in a buffer with highlighting turned
off only the headings are changed."
  (if (derived-mode-p 'org-mode)
      (string-join (delq nil (mapcar #'th-tts--org-line
                                     (split-string
                                      (th-tts--org-speak-timestamps
                                       (th-tts--org-strip-emphasis text))
                                      "\n")))
                   "\n")
    text))

(defun th-tts--preprocess-collapse-whitespace (text)
  "Replace each run of whitespace in TEXT, newlines included, with one space.
A sentence wrapped over several lines otherwise reaches the server with
newlines in it, and some servers pause at each: lemonade's Kokoro added
about 0.35 s per line break, Kokoro-FastAPI none (2026-12-22).  Run it
before `th-tts--preprocess-org-links', whose pattern does not cross lines."
  (replace-regexp-in-string (rx (+ (any " \t\n\r\f"))) " " text))

(defun th-tts--preprocess-org-links (text)
  "Replace `org-mode' links [[url][description]] with description in TEXT."
  (replace-regexp-in-string (rx "[[" (+? nonl) "][" (group (+? nonl)) "]]")
                            "\\1" text))

(defun th-tts--pronunciation-regexp (written)
  "Return a regexp matching WRITTEN as `th-tts-pronunciations' describes.
To be matched with `case-fold-search' nil and the standard syntax table."
  (let ((fold (string= written (downcase written)))
        (word-char (lambda (c) (string-match-p "[[:alnum:]]" (string c)))))
    (concat (if (funcall word-char (aref written 0)) "\\b" "")
            (mapconcat (lambda (c)
                         (if (and fold (/= c (upcase c)))
                             (format "[%c%c]" c (upcase c))
                           (regexp-quote (string c))))
                       written "")
            (if (funcall word-char (aref written (1- (length written)))) "\\b" ""))))

(defun th-tts--preprocess-pronunciations (text)
  "Replace words in TEXT as `th-tts-pronunciations' says."
  (let ((entries (sort (seq-remove (lambda (e) (string-empty-p (car e)))
                                   th-tts-pronunciations)
                       :key (lambda (e) (- (length (car e)))))))
    (if (null entries)
        text
      (let ((case-fold-search nil))
        (with-syntax-table (standard-syntax-table)
          (replace-regexp-in-string
           (mapconcat (lambda (e) (th-tts--pronunciation-regexp (car e)))
                      entries "\\|")
           (lambda (match)
             ;; an exact entry first, then one matching without case
             (or (cdr (assoc match entries))
                 (cdr (seq-find (lambda (e)
                                  (and (string= (car e) (downcase (car e)))
                                       (string= (car e) (downcase match))))
                                entries))
                 match))
           text t t))))))

(defun th-tts--chunk-entry (beg end)
  "Return (text beg end) for the buffer text from BEG to END, or nil.
The positions are trimmed of surrounding whitespace, and the text is
passed through `th-tts-preprocessing-functions'.  Nil if only whitespace
is left."
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t\n\r" end)
    (let ((actual-beg (point)))
      (goto-char end)
      ;; Not past actual-beg: a whitespace-only segment must trim to "",
      ;; not to itself with beg > end
      (skip-chars-backward " \t\n\r" actual-beg)
      (let ((actual-end (point))
            (text (buffer-substring actual-beg (point))))
        (let ((th-tts-source-bounds (cons actual-beg actual-end)))
          (dolist (func th-tts-preprocessing-functions)
            (setq text (funcall func text))))
        (unless (string-blank-p text)
          (list (substring-no-properties text) actual-beg actual-end))))))

(defun th-tts--split-into-sentences (beg end)
  "Split the text between BEG and END into a list of sentences.
Each sentence is returned as (text beg end), see `th-tts--chunk-entry'.
Sentences end as `th-tts-sentence-end-double-space' says."
  ;; Text not yet displayed has no faces, and preprocessing would depend on
  ;; how far the user has scrolled.  Not where highlighting is turned off.
  (when font-lock-mode
    (font-lock-ensure beg end))
  (let (sentences)
    (th-tts--with-sentence-rules
      (save-excursion
        (goto-char beg)
        (while (< (point) end)
          (let ((sentence-beg (point)))
            (th-tts--forward-sentence)
            (when-let* ((entry (th-tts--chunk-entry sentence-beg (min (point) end))))
              (push entry sentences))))))
    (nreverse sentences)))

;;;;; Blocks

(defvar th-tts-segment-functions '(th-tts--org-segments)
  "Functions that find the parts of a text not to be read as sentences.
Each is called with the bounds BEG and END of the text to read, in its
buffer, until one returns non-nil: a list of segments, in order and not
overlapping.  Text between them is split into sentences.  A segment is
one of:
- (BEG END say TEXT): say TEXT instead, as one chunk.
- (BEG END lines): make each line a chunk.
- (BEG END rows): the same for an Org table, reading only the cells.
- (BEG END text): split into sentences, separately from the text around it.
- (BEG END skip): leave it out.")

(declare-function org-element-at-point "org-element" (&optional epom cached-only))
(declare-function org-element-lineage "org-element-ast" (datum &optional types with-self))
(declare-function org-element-map "org-element"
                  (data types fun &optional info first-match no-recursion
                        with-affiliated no-undefer))
(declare-function org-element-parse-buffer "org-element"
                  (&optional granularity visible-only keep-deferred))
(declare-function org-element-property "org-element-ast"
                  (property node &optional dflt force-undefer))
(declare-function org-element-type "org-element-ast" (node &optional anonymous))

(defun th-tts--org-block-bounds (element)
  "Return (BEG . END) of the Org ELEMENT.
Without affiliated keywords such as #+CAPTION:, indentation before it and
blank lines after it."
  (save-excursion
    (goto-char (org-element-property :end element))
    (skip-chars-backward " \t\n\r")
    (let ((end (point)))
      (goto-char (org-element-property :post-affiliated element))
      (skip-chars-forward " \t" end)
      (cons (point) end))))

(defun th-tts--org-outermost-block (pos)
  "Return the bounds of the outermost block of `th-tts-org-blocks' at POS.
Nil if there is none."
  (when-let* ((element (seq-find (lambda (element)
                                   (assq (org-element-type element) th-tts-org-blocks))
                                 ;; from the outermost
                                 (reverse (org-element-lineage
                                           (save-excursion
                                             (goto-char pos)
                                             (org-element-at-point))
                                           nil t))))
              (bounds (th-tts--org-block-bounds element))
              ((<= (car bounds) pos (cdr bounds))))
    bounds))

(defun th-tts--org-announcement (element beg end)
  "Return what to say for the Org ELEMENT from BEG to END."
  (let* ((type (org-element-type element))
         (lines (count-lines beg end))
         (inner (th-tts--count-noun (max 0 (- lines 2)) "line")))
    (pcase type
      ('src-block (concat "Code block, "
                          (when-let* ((language (org-element-property :language element)))
                            (concat language ", "))
                          inner "."))
      ('example-block (format "Example block, %s." inner))
      ('export-block (format "Export block, %s." inner))
      ('fixed-width (format "Example, %s." (th-tts--count-noun lines "line")))
      ('table (format "Table, %s."
                      (th-tts--count-noun
                       ;; not the lines between rows
                       (how-many (rx bol (* blank) "|" (not (any "-"))) beg end)
                       "row")))
      (_ (format "%s." (capitalize (string-replace "-" " " (symbol-name type))))))))

(defun th-tts--org-element-segments (element action)
  "Return the segments for the Org ELEMENT, read as ACTION says.
ACTION is a value of `th-tts-org-blocks'."
  (pcase-let* ((`(,beg . ,end) (th-tts--org-block-bounds element))
               (type (org-element-type element))
               (inner-beg (save-excursion (goto-char beg) (forward-line 1) (point)))
               (inner-end (save-excursion (goto-char end) (line-beginning-position))))
    (pcase type
      ((guard (eq action 'skip)) `((,beg ,end skip)))
      ;; Blocks of ordinary text: replace only the delimiters, as there may
      ;; be other blocks inside
      ((or 'quote-block 'verse-block 'center-block 'special-block 'dynamic-block)
       (let ((name (pcase type
                     ('quote-block "quote")
                     ('verse-block "verse")
                     ('center-block "centered text")
                     ('special-block (org-element-property :type element))
                     ('dynamic-block (org-element-property :block-name element)))))
         `(,(if (eq action 'announce)
                `(,beg ,inner-beg say ,(concat (upcase-initials name) "."))
              `(,beg ,inner-beg skip))
           ,@(when (and (eq type 'verse-block) (< inner-beg inner-end))
               `((,inner-beg ,inner-end lines)))
           ,(if (eq action 'announce)
                `(,inner-end ,end say ,(if (eq type 'quote-block) "Unquote."
                                         (format "End of %s." name)))
              `(,inner-end ,end skip)))))
      ((guard (eq action 'announce))
       `((,beg ,end say ,(th-tts--org-announcement element beg end))))
      ('table `((,beg ,end rows)))
      ((or 'fixed-width 'comment) `((,beg ,end text)))
      ;; code: the contents, without the delimiters
      (_ `((,beg ,inner-beg skip)
           ,@(when (< inner-beg inner-end) `((,inner-beg ,inner-end text)))
           (,inner-end ,end skip))))))

(defun th-tts--org-segments (beg end)
  "Return the segments for the Org blocks between BEG and END.
See `th-tts-segment-functions' and `th-tts-org-blocks'."
  (when (and (derived-mode-p 'org-mode) th-tts-org-blocks (< beg end))
    (let* (;; Parse whole blocks: from within one, its contents could be
           ;; taken for something else, such as a shell comment for an Org one
           (parse-beg (min beg (or (car (th-tts--org-outermost-block beg)) beg)))
           (parse-end (max end (or (cdr (th-tts--org-outermost-block (1- end))) end)))
           segments)
      (save-restriction
        (narrow-to-region parse-beg parse-end)
        (org-element-map (org-element-parse-buffer 'element) (mapcar #'car th-tts-org-blocks)
          (lambda (element)
            (pcase-let ((`(,block-beg . ,block-end) (th-tts--org-block-bounds element))
                        (action (alist-get (org-element-type element) th-tts-org-blocks)))
              (when (and (< block-beg end) (> block-end beg))
                (if (and (or (< block-beg beg) (> block-end end)
                             (and (= block-beg beg) (= block-end end)))
                         (memq (org-element-type element)
                               '(src-block example-block fixed-width export-block
                                  table comment comment-block)))
                    ;; asked for a part of it, or for just this
                    (push (list block-beg block-end 'text) segments)
                  (dolist (segment (th-tts--org-element-segments element action))
                    (push segment segments))))))))
      (let ((done beg))
        (cl-loop for (seg-beg seg-end . rest) in (sort segments :key #'car)
                 for from = (max seg-beg beg)
                 for to = (min seg-end end)
                 ;; within one already handled, such as a quote that is skipped
                 when (and (< from to) (>= from done))
                 collect (progn (setq done to) `(,from ,to ,@rest)))))))

(defun th-tts--line-entries (beg end &optional rows)
  "Return an entry for each line between BEG and END that is not blank.
See `th-tts--chunk-entry'.  With ROWS non-nil the lines are those of an
Org table, of which only the cells are read."
  (when font-lock-mode
    (font-lock-ensure beg end))
  (save-excursion
    (goto-char beg)
    (cl-loop while (< (point) end)
             for line-beg = (point)
             for line-end = (min end (line-end-position))
             for entry = (unless (and rows (looking-at-p (rx (* blank) "|-")))
                           (th-tts--chunk-entry line-beg line-end))
             when entry
             collect (if rows
                         (cons (string-join (split-string (car entry) "|" t (rx (* blank)))
                                            ", ")
                               (cdr entry))
                       entry)
             do (forward-line 1))))

(defun th-tts--split-text (beg end)
  "Return the entries for everything to read between BEG and END.
See `th-tts--chunk-entry'.  These are sentences, except in the segments
that `th-tts-segment-functions' find."
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t\n\r" end)
    (setq beg (point))
    (goto-char end)
    (skip-chars-backward " \t\n\r" beg)
    (setq end (point)))
  (let ((pos beg)
        entries)
    (pcase-dolist (`(,seg-beg ,seg-end ,kind ,text)
                   (run-hook-with-args-until-success 'th-tts-segment-functions beg end))
      (when (< pos seg-beg)
        (push (th-tts--split-into-sentences pos seg-beg) entries))
      (push (pcase kind
              ('say (list (list text seg-beg
                                ;; not the line break, for highlighting
                                (save-excursion (goto-char seg-end)
                                                (skip-chars-backward " \t\n\r" seg-beg)
                                                (point)))))
              ('lines (th-tts--line-entries seg-beg seg-end))
              ('rows (th-tts--line-entries seg-beg seg-end t))
              ('text (th-tts--split-into-sentences seg-beg seg-end)))
            entries)
      (setq pos seg-end))
    (when (< pos end)
      (push (th-tts--split-into-sentences pos end) entries))
    (apply #'append (nreverse entries))))

(defconst th-tts--first-chunk-min-length 20
  "Shortest first piece `th-tts--split-first-chunk' splits off, in characters.
A shorter one would end before the rest of the sentence is synthesized,
leaving a pause after it.")

(defun th-tts--split-first-chunk (sentences)
  "Return SENTENCES with a long first one split at a clause boundary.
See `th-tts-first-chunk-max-length'.  SENTENCES is a list of entries as
`th-tts--chunk-entry' returns them, the first is split in the buffer it
came from, which must be current."
  (pcase-let ((`((,text ,beg ,end) . ,rest) sentences))
    (or (and th-tts-first-chunk-max-length
             sentences
             (> (length text) th-tts-first-chunk-max-length)
             (save-excursion
               (goto-char (min end (+ beg th-tts-first-chunk-max-length)))
               (let ((bound (+ beg th-tts--first-chunk-min-length))
                     split)
                 ;; The last clause boundary in reach: a comma, semicolon or
                 ;; colon, or a spaced dash, followed by whitespace
                 (while (and (not split)
                             (re-search-backward
                              (rx (or (any ",;:") (seq blank (any "—–-")))
                                  (any " \t\n"))
                              bound t))
                   ;; not inside an Org link, which preprocessing then
                   ;; would no longer recognize
                   (unless (string-search
                            "[[" (car (last (split-string
                                             (buffer-substring beg (point))
                                             "]]"))))
                     (setq split (1- (match-end 0)))))
                 (when-let* ((split)
                             (first (th-tts--chunk-entry beg split))
                             (second (th-tts--chunk-entry split end)))
                   (cons first (cons second rest))))))
        sentences)))

;;;; Processing

(defun th-tts--session-maybe-request-next-chunk ()
  "Request the next pending chunk in the current session.
Ensures that no chunk is currently being requested and the session is not
stopped."
  (when (th-tts--current-session-active-p)
    (cl-loop for chunk across (th-tts--session-chunks th-tts--current-session)
             for status = (th-tts--chunk-status chunk)
             until (eq status 'requesting)
             if (eq status 'pending)
             return (th-tts--chunk-generate-audio chunk))))

(defun th-tts--session-process-next-chunk ()
  "Advance the TTS session by requesting the next pending chunk if possible."
  (th-tts--session-maybe-request-next-chunk)
  (th-tts--update-header-line))

(defun th-tts--chunk-cleanup-overlay (chunk)
  "Clean up the overlay for CHUNK if it exists."
  (when-let* ((ov (th-tts--chunk-overlay chunk)))
    (delete-overlay ov)
    (setf (th-tts--chunk-overlay chunk) nil)))

(defun th-tts--chunk-generate-audio (chunk)
  "Generate the audio file for CHUNK using the backend in use."
  (let* ((session th-tts--current-session)
         (buffer (th-tts--session-buffer session))
         backend settings)
    ;; The backend and its settings are resolved for each chunk, in the
    ;; session's buffer, when that chunk is requested.  Requests run from
    ;; process sentinels, where the current buffer is arbitrary, hence the
    ;; explicit buffer.  Changing the backend, voice or speed mid-session
    ;; therefore affects only chunks not yet requested.  Since chunks are
    ;; prefetched one after another as fast as the backend allows, well
    ;; ahead of playback, a change may apply much later than expected, or
    ;; not at all; chunks already generated keep their old audio, also
    ;; when replayed with `th-tts-prev'.  Capturing everything once in the
    ;; session at `th-tts-read' would make sessions consistent instead.
    (with-current-buffer (if (buffer-live-p buffer) buffer (current-buffer))
      (setq backend (th-tts--backend)
            settings (th-tts--resolve-settings backend)))
    (let* ((chunk-text (th-tts--chunk-text chunk))
           (chunk-index (th-tts--chunk-index chunk))
           ;; In the session's directory, deleted when the session stops
           (temp-file (make-temp-file (expand-file-name
                                       (format "%d-" chunk-index)
                                       (th-tts--session-directory session))
                                      nil (concat "." (plist-get settings :format))))
           proc)
      (th-tts--log "th-tts--chunk-generate-audio"
                   (format "Requesting chunk %d from %s with %S..."
                           chunk-index (th-tts-backend-name backend) settings))
      (setf (th-tts--chunk-file chunk) temp-file
            (th-tts--chunk-status chunk) 'requesting
            proc
            (th-tts-generate
             backend chunk-text temp-file settings
             (lambda (err)
               ;; Act only if this request is still the chunk's request:
               ;; `th-tts--chunk-stop' clears it before killing the process,
               ;; so a cancelled request is not reported as a failure.
               (when (and (eq session th-tts--current-session)
                          (eq proc (th-tts--chunk-request-proc chunk)))
                 (setf (th-tts--chunk-request-proc chunk) nil)
                 (let ((waiting (and (= chunk-index (th-tts--session-current-chunk-index session))
                                     ;; not when paused while waiting for it
                                     (eq (th-tts--session-status session) 'playing))))
                   (cond
                    (err
                     (setf (th-tts--chunk-error chunk) err
                           (th-tts--chunk-status chunk) 'error)
                     (th-tts--log "th-tts--chunk-generate-audio"
                                  (format "chunk %d failed: %s" chunk-index err))
                     (message "TTS: Error while generating audio for chunk %s. Check buffer %s for details."
                              chunk-index th-tts-log-buffer-name)
                     (when waiting
                       (th-tts-next)))
                    (t
                     (setf (th-tts--chunk-status chunk) 'ready)
                     (th-tts--log "th-tts--chunk-generate-audio"
                                  (format "%s generated for chunk %d" temp-file
                                          chunk-index))
                     (when waiting
                       (th-tts-play)))))
                 (th-tts--session-process-next-chunk))))
            (th-tts--chunk-request-proc chunk) proc))))

(defun th-tts--chunk-play (chunk)
  "Play the audio file associated with CHUNK using the current TTS frontend."
  (let* ((session th-tts--current-session)
         (play-function (alist-get th-tts-frontend th-tts-frontend-play-function-alist))
         proc
         (callback
          (lambda (err)
            ;; As in `th-tts--chunk-generate-audio': ignore playback that
            ;; `th-tts--chunk-stop' cancelled (pause, next, prev, stop).
            (when (and (eq session th-tts--current-session)
                       (eq proc (th-tts--chunk-audio-proc chunk)))
              (setf (th-tts--chunk-audio-proc chunk) nil)
              (th-tts--chunk-cleanup-overlay chunk)
              (if (not err)
                  (setf (th-tts--chunk-status chunk) 'ready)
                (setf (th-tts--chunk-status chunk) 'error
                      (th-tts--chunk-error chunk) (format "playback failed: %s" err))
                (th-tts--log "th-tts--chunk-play"
                             (format "chunk %d: playback failed: %s"
                                     (th-tts--chunk-index chunk) err))
                (message "TTS: Error while playing chunk %d. Check buffer %s for details."
                         (th-tts--chunk-index chunk) th-tts-log-buffer-name))
              ;; Go on either way, as after a failed generation
              (th-tts-next)))))
    (pcase-let (((cl-struct th-tts--session buffer) session)
                ((cl-struct th-tts--chunk file beg end) chunk))
      (setf (th-tts--session-status session) 'playing)
      (setf (th-tts--chunk-status chunk) 'playing
            (th-tts--chunk-overlay chunk) (when (and th-tts-enable-highlighting (buffer-live-p buffer) beg end)
                                            (let ((overlay (make-overlay beg end buffer)))
                                              (overlay-put overlay 'face 'th-tts-highlight)
                                              overlay))
            proc (funcall play-function file callback)
            (th-tts--chunk-audio-proc chunk) proc)
      ;; Ensure the playing chunk is visible in its window if possible
      (when (and th-tts-enable-autoscroll (buffer-live-p buffer))
        (when-let* ((win (get-buffer-window buffer t)))
          (with-selected-window win
            (unless (pos-visible-in-window-p end win)
              (goto-char beg)
              (recenter 3))))))))

(defun th-tts--chunk-stop (chunk)
  "Stop any ongoing processes for CHUNK and reset its status appropriately.
The chunk forgets the process before it is killed: `delete-process' runs
the process sentinel, and the callbacks ignore processes their chunk no
longer refers to."
  (th-tts--chunk-cleanup-overlay chunk)
  (pcase (th-tts--chunk-status chunk)
    ('requesting
     (let ((proc (th-tts--chunk-request-proc chunk)))
       (setf (th-tts--chunk-request-proc chunk) nil
             (th-tts--chunk-status chunk) 'pending)
       (when (processp proc) (delete-process proc))))
    ('playing
     (let ((proc (th-tts--chunk-audio-proc chunk)))
       (setf (th-tts--chunk-audio-proc chunk) nil
             (th-tts--chunk-status chunk) 'ready)
       (when (processp proc) (delete-process proc))))))

(defun th-tts--playable-index (index direction)
  "Return the first index from INDEX on, stepping by DIRECTION, not failed.
DIRECTION is 1 or -1.  Return nil if every chunk that way has failed."
  (let ((chunks (th-tts--session-chunks th-tts--current-session)))
    (cl-loop for i = index then (+ i direction)
             while (< -1 i (length chunks))
             unless (eq (th-tts--chunk-status (aref chunks i)) 'error)
             return i)))

(defun th-tts--play-chunk-at (index &optional direction)
  "Play the chunk at INDEX now, or as soon as its audio is ready.
Failed chunks are skipped, going in DIRECTION: 1 (the default) or -1.
Stops the current chunk if it is playing.  The session is set to playing,
so a chunk still being generated starts when it is ready.  If every chunk
that way has failed, nothing changes but a message, unless nothing is
playing, in which case the session pauses."
  (let ((target (th-tts--playable-index index (or direction 1)))
        (current-chunk (th-tts--current-chunk)))
    (if (not target)
        (progn
          (message "TTS: No playable sentence %s." (if (eql direction -1) "before" "after"))
          (unless (and current-chunk (eq (th-tts--chunk-status current-chunk) 'playing))
            (setf (th-tts--session-status th-tts--current-session) 'paused)))
      (when (and current-chunk (eq (th-tts--chunk-status current-chunk) 'playing))
        (th-tts--chunk-stop current-chunk))
      (setf (th-tts--session-current-chunk-index th-tts--current-session) target
            (th-tts--session-status th-tts--current-session) 'playing)
      (let ((chunk (th-tts--session-chunk target)))
        (when (eq (th-tts--chunk-status chunk) 'ready)
          (th-tts--chunk-play chunk))))
    (th-tts--update-header-line)))

;;;; th-tts-mode

;;;###autoload
(define-minor-mode th-tts-mode
  "Toggle TTS header-line display."
  :init-value nil
  :lighter " TTS"
  :global nil
  (if th-tts-mode
      (progn
        (unless (local-variable-p 'th-tts--original-header-line-format)
          (setq-local th-tts--original-header-line-format header-line-format))
        (setq-local th-tts--region-active-p (use-region-p))
        (add-hook 'post-command-hook #'th-tts--check-region-change nil t)
        (th-tts--update-header-line))
    (when (local-variable-p 'th-tts--original-header-line-format)
      (setq header-line-format th-tts--original-header-line-format)
      (kill-local-variable 'th-tts--original-header-line-format))
    (when (local-variable-p 'th-tts--region-active-p)
      (kill-local-variable 'th-tts--region-active-p))
    (remove-hook 'post-command-hook #'th-tts--check-region-change t)))

(defun th-tts--check-region-change ()
  "Update header-line when the region selection status has changed."
  (let ((active (use-region-p)))
    (when (and th-tts-mode (not (eq active th-tts--region-active-p)))
      (setq th-tts--region-active-p active)
      (th-tts--update-header-line))))

(defcustom th-tts-header-labels
  '((prev . "▮◀") (play . "▶") (pause . "▮▮") (next . "▶▮") (stop . "■"))
  "Labels of the playback buttons in the `th-tts-mode' header line.
An alist from action (`prev', `play', `pause', `next', `stop') to the
string shown; an action left out gets a text label such as \"[Play]\".
The default glyphs are in common text fonts such as DejaVu; the media
symbols U+23EE to U+23F9 (⏮ ⏸ ⏹ ⏭) are mostly found only in emoji fonts,
whose glyphs can make the header line taller.  Hovering over a button
shows what it does."
  :type '(alist :key-type (choice (const prev) (const play) (const pause)
                                  (const next) (const stop))
                :value-type string)
  :group 'th-tts)

(defun th-tts--header-label (action)
  "Return the header-line label for playback ACTION."
  (or (alist-get action th-tts-header-labels)
      (format "[%s]" (capitalize (symbol-name action)))))

(defun th-tts--playback-button (action enabled command help &optional disabled-help)
  "Return the header-line button for playback ACTION, running COMMAND.
HELP is its tooltip.  If ENABLED is nil, return the label greyed out and
inactive instead, with DISABLED-HELP as its tooltip."
  (let ((label (string-replace "%" "%%" (th-tts--header-label action))))
    (if enabled
        (buttonize label (lambda (_) (funcall command)) nil help)
      (propertize label 'face 'shadow 'help-echo disabled-help))))

(defun th-tts--ui-button (label command help)
  "Return a header-line button LABEL running COMMAND buffer-locally, with HELP.
COMMAND is called interactively with a prefix argument, so settings
changed from the header line apply to the current buffer only.  A % in
LABEL is escaped, since header-line strings are %-constructs."
  (buttonize (string-replace "%" "%%" label)
             (lambda (_) (let ((current-prefix-arg '(4)))
                           (call-interactively command)))
             nil help))

(defun th-tts--ui-controls ()
  "Return the backend, voice and speed controls for the header line."
  (let ((backend (th-tts--backend t)))
    (concat
     (th-tts--ui-button (format "[%s]" (if backend (th-tts-backend-name backend) "no backend"))
                        #'th-tts-select-backend "Change TTS backend")
     (when backend
       (concat
        " "
        (th-tts--ui-button (format "[Voice: %s]"
                                   (truncate-string-to-width
                                    (or (th-tts--effective-voice backend) "default")
                                    30 nil nil "…"))
                           #'th-tts-set-voice "Change TTS voice")
        " "
        (th-tts--ui-button (format "[Speed: %s]" th-tts-speed)
                           #'th-tts-set-speed "Change TTS speed"))))))

(defun th-tts--header-line-format ()
  "Return the list for the TTS header-line with left and right aligned parts."
  (let* ((playing nil)
         (requesting nil)
         (total 0)
         (status 'stopped))
    (when th-tts--current-session
      (let ((chunks (th-tts--session-chunks th-tts--current-session)))
        (setq total (length chunks)
              playing (1+ (th-tts--session-current-chunk-index th-tts--current-session))
              status (th-tts--session-status th-tts--current-session)
              requesting (cl-loop for chunk across chunks
                                  for position from 1
                                  if (eq 'requesting (th-tts--chunk-status chunk))
                                  return position))))
    (let ((left-part (concat
                      (propertize " /TTS/ " 'face 'bold)
                      (buttonize (format "[Read %s]" (if (use-region-p) "Region" "Buffer"))
                                 (lambda (_) (th-tts-read))
                                 nil (if (use-region-p) "Read the region"
                                       "Read the whole buffer"))
                      " "
                      (buttonize "[Read Paragraph]"
                                 (lambda (_) (th-tts-read-paragraph))
                                 nil "Read the paragraph at point")
                      (when (and (not (eq status 'stopped))
                                 (> total 0))
                        (concat " | "
                                (th-tts--playback-button
                                 'prev (> playing 1) #'th-tts-prev
                                 "Previous sentence" "No previous sentence")
                                " "
                                (if (eq status 'playing)
                                    (th-tts--playback-button
                                     'pause t #'th-tts-pause "Pause")
                                  (th-tts--playback-button
                                   'play t #'th-tts-play "Play"))
                                " "
                                (th-tts--playback-button
                                 'next (< playing total) #'th-tts-next
                                 "Next sentence" "No next sentence")
                                "  "
                                (th-tts--playback-button
                                 'stop t #'th-tts-stop
                                 "Stop playback and prefetching")
                                (format " | %s" playing)
                                (when requesting (format " / %s" requesting))
                                (format " / %d" total)))))
          (right-part (concat (th-tts--ui-controls) " ")))
      (list left-part
            (propertize " " 'display
                        `(space :align-to
                                ;; its width on screen, where %% shows as %
                                (- right ,(string-width
                                           (string-replace "%%" "%" right-part)))))
            right-part))))

(defun th-tts--update-header-line ()
  "Update the header-line in all buffers where `th-tts-mode' is active."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when th-tts-mode
        (setq header-line-format (th-tts--header-line-format))))))

;;;; Interactive functions

;;;###autoload
(defun th-tts-select-backend (name &optional arg)
  "Use the backend called NAME from `th-tts-backends'.
With prefix ARG, only in the current buffer.  Also resets the voice in the
same scope, since voices rarely carry over between backends."
  (interactive
   (list (completing-read (format "%s TTS backend: "
                                  (if current-prefix-arg "Buffer-local" "Global"))
                          (mapcar #'th-tts-backend-name th-tts-backends) nil t)
         current-prefix-arg))
  (let ((backend (or (cl-find name th-tts-backends
                              :key #'th-tts-backend-name :test #'string=)
                     (user-error "TTS: no backend called %S" name))))
    (if arg
        (progn (setq-local th-tts-current-backend backend)
               (kill-local-variable 'th-tts-voice))
      (setq-default th-tts-current-backend backend)
      (customize-set-variable 'th-tts-voice nil))
    (message "%s TTS backend set to %s" (if arg "Buffer-local" "Global") name)
    (th-tts--update-header-line)))

(defun th-tts-set-voice (arg)
  "Set the TTS voice for the backend in use.  With prefix ARG, buffer-locally.
Backends with a voice list offer completion; for others the voice is free
text, and empty input selects the backend's default voice."
  (interactive "P")
  (let* ((backend (th-tts--backend))
         (voices (th-tts-voices backend))
         (current (th-tts--effective-voice backend))
         (scope (if arg "buffer-local" "global"))
         (voice
          (if voices
              (let* ((alist (mapcar (lambda (v) (cons (th-tts-format-voice backend v) v))
                                    voices))
                     (table (completion-table-with-metadata
                             alist `((display-sort-function . ,#'sort)))))
                (alist-get (completing-read
                            (format "Select %s voice (currently %s): " scope
                                    (and current (th-tts-format-voice backend current)))
                            table nil t)
                           alist nil nil #'string=))
            (let ((input (read-string (format "%s voice (empty for default): "
                                              (capitalize scope))
                                      current)))
              (unless (string-blank-p input) input)))))
    (if arg
        (setq-local th-tts-voice voice)
      (customize-set-variable 'th-tts-voice voice))
    (message "%s TTS voice set to %s" (capitalize scope) (or voice "the backend default"))
    (th-tts--update-header-line)))

(defun th-tts-set-speed (arg)
  "Set the TTS speed.  With prefix ARG, make it buffer-local."
  (interactive "P")
  (let ((speed (read-number (format "Set %s speed: " (if arg "buffer-local" "global"))
                            th-tts-speed)))
    (if arg
        (progn
          (setq-local th-tts-speed speed)
          (message "Buffer-local TTS speed set to %s" speed))
      (customize-set-variable 'th-tts-speed speed)
      (message "Global TTS speed set to %s" speed))
    (th-tts--update-header-line)))

;;;###autoload
(defun th-tts-start-server ()
  "Start the server of the backend in use, if it has a start command."
  (interactive)
  (th-tts-server-start (th-tts--backend)))

;;;###autoload
(defun th-tts-read (&optional text)
  "Read out loud the provided TEXT, the selected region, or the entire buffer.
The text is split into sentences and played sequentially as audio chunks become
available."
  (interactive)
  (save-current-buffer
    (when text
      (set-buffer (get-buffer-create "*th-tts-read*"))
      (setq-local th-tts-enable-automode t)
      (erase-buffer)
      (insert text))
    (let ((beg (if (use-region-p) (region-beginning) (point-min)))
          (end (if (use-region-p) (region-end) (point-max))))
      (when (use-region-p)
        (deactivate-mark))
      (th-tts--read-range beg end))))

(defun th-tts--unit-bounds (forward backward &optional previous)
  "Return (BEG . END) of the text unit at point.
FORWARD moves to the end of a unit, BACKWARD to its start, e.g.
`forward-paragraph' and `backward-paragraph'.  Inside a unit, including
at its very start, this is that unit.  Between two units it is the next
one, or with PREVIOUS non-nil the previous one, if there is one.  At the
end of the buffer it is the last one."
  (save-excursion
    (let* ((pt (point))
           (end (progn (funcall forward) (point)))
           (beg (progn (funcall backward) (point))))
      (if (or (not previous) (<= beg pt))
          (cons beg end)
        ;; Point is in the gap before the next unit.  Going backward first
        ;; finds the start of the previous one; this is not done from inside
        ;; a unit, where at its start it would skip to the one before.
        (goto-char pt)
        (let* ((beg (progn (funcall backward) (point)))
               (end (progn (funcall forward) (point))))
          (cons beg end))))))

(defun th-tts--paragraph-bounds ()
  "Return (BEG . END) of the paragraph at point.
Paragraphs are as the major mode defines them for `forward-paragraph'.
On a blank line between paragraphs this is the next paragraph, at the end
of the buffer the last one."
  (th-tts--unit-bounds #'forward-paragraph #'backward-paragraph))

(defun th-tts--sentence-bounds (&optional previous)
  "Return (BEG . END) of the sentence at point.
Sentences are as `forward-sentence' sees them under
`th-tts-sentence-end-double-space', but not ending at abbreviations (see
`th-tts-abbreviations'), the same as when text is split into chunks.
Between two sentences, including right after one's final punctuation and
across a paragraph break, this is the next sentence, or with PREVIOUS
non-nil the previous one.  At the end of the buffer it is the last one."
  (th-tts--with-sentence-rules
    (th-tts--unit-bounds #'th-tts--forward-sentence #'th-tts--backward-sentence
                         previous)))

;;;###autoload
(defun th-tts-read-paragraph ()
  "Read out loud the paragraph at point.
See `th-tts--paragraph-bounds' for which paragraph that is.  An active
region is ignored."
  (interactive)
  (pcase-let ((`(,beg . ,end) (th-tts--paragraph-bounds)))
    (th-tts--read-range beg end)))

;;;###autoload
(defun th-tts-read-sentence (&optional previous)
  "Read out loud the sentence at point.
When point is between sentences, e.g. right after one's final punctuation
or across a paragraph break, read the next sentence, or with prefix
argument PREVIOUS the previous one.  See `th-tts--sentence-bounds'.  An
active region is ignored."
  (interactive "P")
  (pcase-let ((`(,beg . ,end) (th-tts--sentence-bounds previous)))
    (th-tts--read-range beg end)))

(defun th-tts--read-range (beg end)
  "Start a session reading the current buffer from BEG to END.
Stops the current session first."
  (let ((sentences (th-tts--split-first-chunk
                    (th-tts--split-text beg end))))
    (unless sentences
      (user-error "TTS: No text to speak"))
    (th-tts-stop)
    (setq th-tts--current-session
          (th-tts--session-create
           ;; Markers, so highlighting follows edits made while reading.
           ;; Text inserted at either edge stays outside the sentence.
           (mapcar (pcase-lambda (`(,text ,beg ,end))
                     (list text (copy-marker beg t) (copy-marker end)))
                   sentences)
           (current-buffer)))
    (message "TTS: Session %s started with %d chunk(s)."
             (th-tts--session-id th-tts--current-session)
             (length (th-tts--session-chunks th-tts--current-session)))
    (th-tts--session-maybe-request-next-chunk)
    (cond (th-tts-mode (th-tts--update-header-line))
          (th-tts-enable-automode (th-tts-mode 1)))))

(defun th-tts-stop ()
  "Stop the current TTS session if one is active, and delete its audio files.
A stopped session cannot be resumed, so its files are no longer needed.  A
session that has played to the end keeps its files for replaying until it
is stopped, which `th-tts-read' also does before starting a new one."
  (interactive)
  (when (th-tts--current-session-active-p)
    (setf (th-tts--session-status th-tts--current-session) 'stopped)
    (mapc #'th-tts--chunk-stop (th-tts--session-chunks th-tts--current-session))
    (th-tts--session-delete-files th-tts--current-session)
    ;; Detach the chunks' markers: each live marker slows down editing of
    ;; its buffer a little, and a long session has two per sentence
    (cl-loop for chunk across (th-tts--session-chunks th-tts--current-session)
             do (dolist (m (list (th-tts--chunk-beg chunk) (th-tts--chunk-end chunk)))
                  (when (markerp m) (set-marker m nil))))
    (when (called-interactively-p 'interactive)
      (message "TTS: Session stopped."))
    (th-tts--update-header-line)))

(defun th-tts-play ()
  "Play or resume the current chunk in the TTS session.
If it failed, play the next one that did not."
  (interactive)
  (when (th-tts--current-session-active-p)
    (th-tts--play-chunk-at (th-tts--session-current-chunk-index th-tts--current-session) 1)))

(defun th-tts-pause ()
  "Pause the current TTS playback."
  (interactive)
  (when (th-tts--current-session-active-p)
    (setf (th-tts--session-status th-tts--current-session) 'paused)
    (when-let* ((chunk (th-tts--current-chunk)))
      (when (eq (th-tts--chunk-status chunk) 'playing)
        (th-tts--chunk-stop chunk)))
    (th-tts--update-header-line)))

(defun th-tts-next ()
  "Play the next chunk in the TTS session, skipping failed ones."
  (interactive)
  (when (th-tts--current-session-active-p)
    (let* ((max-index (1- (length (th-tts--session-chunks th-tts--current-session))))
           (current-index (th-tts--session-current-chunk-index th-tts--current-session))
           (next-index (min (1+ current-index) max-index)))
      (cond
       ((/= current-index next-index)
        (th-tts--play-chunk-at next-index 1))
       ;; On the last chunk while it plays or is on its way: there is no
       ;; next one, but pausing would show [Play] over playing audio
       ((memq (th-tts--chunk-status (th-tts--session-chunk current-index))
              '(playing requesting pending))
        (message "TTS: No next sentence."))
       ;; The last chunk finished or failed: the end of the session
       (t
        (setf (th-tts--session-status th-tts--current-session) 'paused)
        (th-tts--update-header-line))))))

(defun th-tts-prev ()
  "Play the previous chunk in the TTS session, skipping failed ones."
  (interactive)
  (when (th-tts--current-session-active-p)
    (let* ((current-index (th-tts--session-current-chunk-index th-tts--current-session))
           (prev-index (max 0 (1- current-index))))
      (th-tts--play-chunk-at prev-index -1))))

(provide 'th-tts)
;;; th-tts.el ends here
