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
;; set `th-tts-play-function' to it.  To transform text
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
(require 'th-tts-org)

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

(defcustom th-tts-play-function #'th-tts--ffplay-play-audio
  "Function that plays an audio file.
It is called with the file and a callback, and returns the process that
plays it.  It must call the callback once when that ends, with nil or an
error string.  Deleting the process must stop playback."
  :type 'function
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

(defcustom th-tts-prefetch-count 5
  "How many sentences to synthesize ahead of the one being played, or nil.
Nil means all of them, as fast as the server allows, also if you stop
long before the end.  A change of voice, speed or backend is heard once
the sentences already synthesized have been played.  Too low a number can
cause pauses, after short sentences or with a slow server."
  :type '(choice (natnum :tag "Sentences")
                 (const :tag "All" nil))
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
  ;; Grouped: an ungrouped \| would take everything concatenated after
  ;; it as the second alternative
  (concat "\\(?:" (rx (or bol (any " \t(\"'“‘[«"))) "\\)")
  "Regexp for what may precede an abbreviation.")

(defvar th-tts--regexp-cache nil
  "Alist from function to (LIST . REGEXP), see `th-tts--cached-regexp'.")

(defun th-tts--cached-regexp (function list)
  "Return the regexp that FUNCTION, a symbol, makes from LIST.
It is kept until LIST changes: making a regexp from a long list for every
sentence creates so much garbage that collecting it can take most of the
time of splitting a long text."
  (let ((cached (alist-get function th-tts--regexp-cache)))
    (unless (and cached (equal (car cached) list))
      ;; a copy, to notice changes made to the list in place
      (setq cached (cons (copy-tree list) (funcall function list)))
      (setf (alist-get function th-tts--regexp-cache) cached))
    (cdr cached)))

(defun th-tts--abbreviations-regexp (abbreviations)
  "Return a regexp matching any of ABBREVIATIONS and its period."
  (concat th-tts--word-boundary-before (regexp-opt abbreviations) "\\."))

(defun th-tts--abbreviation-before-point-p ()
  "Return non-nil if the period just before point ends an abbreviation.
See `th-tts-abbreviations'."
  (when (eq (char-before) ?.)
    (let* ((case-fold-search t)
           (bol (line-beginning-position))
           ;; Search no further back than needed: from every sentence to the
           ;; start of the line is slow if a long text is all on one line
           (limit (lambda (length) (max bol (- (point) length)))))
      (or (and th-tts-abbreviations
               (looking-back (th-tts--cached-regexp #'th-tts--abbreviations-regexp
                                                    th-tts-abbreviations)
                             ;; with the period and what is before the word
                             (funcall limit (+ 2 (apply #'max (mapcar #'length
                                                                      th-tts-abbreviations))))))
          ;; single letters with periods: e.g. i.e. U.S. J.
          (looking-back (concat th-tts--word-boundary-before (rx (+ alpha ".")))
                        (funcall limit (1+ (save-excursion
                                             (- (skip-chars-backward "[:alpha:]." bol))))))
          ;; a list number: "1." alone at the start of a line
          (let ((pos (point)))
            (save-excursion
              (goto-char bol)
              (and (looking-at (rx (* blank) (+ digit) "."))
                   (= (match-end 0) pos))))))))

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

(defvar th-tts--paragraph nil
  "While splitting text, (BEG . END) of the paragraph last looked at.
END is the end of its text, as seen from anywhere from BEG on.  Nil when
not splitting, to look it up each time.")

(defun th-tts--forward-sentence-1 ()
  "Do the same as `forward-sentence', faster in a long paragraph.
That looks for the end of the paragraph from every sentence, so use what
is in `th-tts--paragraph' if possible."
  (if (not (and th-tts--paragraph
                (eq forward-sentence-function #'forward-sentence-default-function)))
      (forward-sentence)
    (let ((pos (point)))
      (unless (and (<= (car th-tts--paragraph) pos)
                   (< pos (cdr th-tts--paragraph)))
        (setq th-tts--paragraph
              (cons pos (save-excursion (end-of-paragraph-text) (point)))))
      ;; From here on as `forward-sentence-default-function' does it
      (if (re-search-forward (sentence-end) (cdr th-tts--paragraph) t)
          (skip-chars-backward " \t\n")
        (goto-char (cdr th-tts--paragraph)))
      (constrain-to-field nil pos t))))

(defun th-tts--forward-sentence ()
  "Move to the end of the sentence, like `forward-sentence'.
Unlike it, do not stop after an abbreviation that continues the sentence,
see `th-tts--sentence-continues-p'."
  (th-tts--forward-sentence-1)
  (while (and (not (eobp))
              (th-tts--sentence-continues-p)
              (let ((pos (point)))
                (th-tts--forward-sentence-1)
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

;;;; Playing audio: ffplay

(defun th-tts--ffplay-play-audio (file callback)
  "Play the audio FILE using ffplay.
Call CALLBACK with error or nil when playback finishes."
  (let ((process-environment
         ;; What volume controls show instead of "ffplay"; these are
         ;; variables of SDL, which ffplay plays audio with
         (append '("SDL_AUDIO_DEVICE_APP_NAME=Emacs TTS"
                   "SDL_AUDIO_DEVICE_STREAM_NAME=Reading")
                 process-environment)))
    (make-process
     :name "th-tts-ffplay"
     :command (list "ffplay" "-nodisp" "-autoexit" "-v" "level+error" file)
     :noquery t
     :buffer (get-buffer-create th-tts-log-buffer-name)
     :filter #'th-tts--log-filter
     :sentinel (lambda (_proc event)
                 (funcall callback
                          (unless (string= event "finished\n")
                            (string-trim event)))))))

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
  (proc nil :documentation "Process generating the audio (status requesting) or
playing it (status playing).")
  (overlay nil :documentation "Overlay for highlighting the sentence."))

(cl-defstruct (th-tts--session
               (:constructor th-tts--session-create (chunks buffer)))
  "Represents a multi-chunk TTS streaming session."
  (id (format-time-string "%Y%m%d%H%M%S"))
  (current-chunk-index 0 :documentation "Index of currently playing chunk.")
  (last-requested nil :documentation "The chunk whose audio was requested last, or nil.
See `th-tts--requesting-chunk'.")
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
       ;; Not `file-equal-p': it compares the attributes of the two, which
       ;; differ if another program creates a file there in between
       (string= (file-truename (file-name-directory (directory-file-name dir)))
                (file-truename (file-name-as-directory temporary-file-directory)))))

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
                ;; Remember it, to try again when Emacs exits
                (setf (th-tts--session-dir session) dir)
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

(defun th-tts--preprocess-collapse-whitespace (text)
  "Replace each run of whitespace in TEXT, newlines included, with one space.
A sentence wrapped over several lines otherwise reaches the server with
newlines in it, and some servers pause at each: lemonade's Kokoro added
about 0.35 s per line break, Kokoro-FastAPI none (2026-12-22).  Run it
before `th-tts--preprocess-org-links', whose pattern does not cross lines."
  (replace-regexp-in-string (rx (+ (any " \t\n\r\f"))) " " text))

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

(defun th-tts--pronunciations-regexp (pronunciations)
  "Return a regexp matching any word in PRONUNCIATIONS, or nil if it has none.
Longer words come first.  See `th-tts--pronunciation-regexp'."
  (when-let* ((words (remove "" (mapcar #'car pronunciations))))
    (mapconcat #'th-tts--pronunciation-regexp
               (sort words :key #'length :reverse t)
               "\\|")))

(defun th-tts--preprocess-pronunciations (text)
  "Replace words in TEXT as `th-tts-pronunciations' says."
  (if-let* ((regexp (th-tts--cached-regexp #'th-tts--pronunciations-regexp
                                           th-tts-pronunciations)))
      (let ((case-fold-search nil))
        (with-syntax-table (standard-syntax-table)
          (replace-regexp-in-string
           regexp
           (lambda (match)
             ;; an exact entry first, then one matching without case, which
             ;; is written in lower case
             (or (cdr (assoc match th-tts-pronunciations))
                 (cdr (assoc (downcase match) th-tts-pronunciations))
                 ;; a few letters, such as the micro sign, change when
                 ;; converted to upper case and back
                 match))
           text t t)))
    text))

(defun th-tts--trim-bounds (beg end)
  "Return (BEG . END) without the whitespace at either end between them."
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t\n\r" end)
    (setq beg (point))
    (goto-char end)
    ;; Not past BEG, also if there is only whitespace
    (skip-chars-backward " \t\n\r" beg)
    (cons beg (point))))

(defun th-tts--chunk-entry (beg end)
  "Return (text beg end) for the buffer text from BEG to END, or nil.
The positions are trimmed of surrounding whitespace, and the text is
passed through `th-tts-preprocessing-functions'.  Nil if only whitespace
is left."
  (pcase-let* ((th-tts-source-bounds (th-tts--trim-bounds beg end))
               (`(,beg . ,end) th-tts-source-bounds)
               (text (buffer-substring beg end)))
    (dolist (func th-tts-preprocessing-functions)
      (setq text (funcall func text)))
    (unless (string-blank-p text)
      (list (substring-no-properties text) beg end))))

(defun th-tts--split-into-sentences (beg end)
  "Split the text between BEG and END into a list of sentences.
Each sentence is returned as (text beg end), see `th-tts--chunk-entry'.
Sentences end as `th-tts-sentence-end-double-space' says."
  (let ((th-tts--paragraph '(0 . 0))
        sentences)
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

(defun th-tts--line-entries (beg end &optional rows)
  "Return an entry for each line between BEG and END that is not blank.
See `th-tts--chunk-entry'.  With ROWS non-nil the lines are those of an
Org table, of which only the cells are read."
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
  ;; Text not yet displayed has no faces, and preprocessing would depend on
  ;; how far the user has scrolled.  Not where highlighting is turned off.
  (when font-lock-mode
    (font-lock-ensure beg end))
  (pcase-let* ((`(,beg . ,end) (th-tts--trim-bounds beg end))
               (pos beg)
               (entries nil))
    (pcase-dolist (`(,seg-beg ,seg-end ,kind ,text)
                   (run-hook-with-args-until-success 'th-tts-segment-functions beg end))
      (when (< pos seg-beg)
        (push (th-tts--split-into-sentences pos seg-beg) entries))
      (push (pcase kind
              ('say (pcase-let ((`(,beg . ,end) (th-tts--trim-bounds seg-beg seg-end)))
                      (list (list text beg end))))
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
             ;; Only if it is the buffer text as usual: the pieces are made
             ;; from that, which would undo e.g. how a table row is read
             (equal text (car (th-tts--chunk-entry beg end)))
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

(defun th-tts--requesting-chunk ()
  "Return the chunk of the current session being requested, or nil.
As only one is requested at a time, that can only be the last one."
  (when-let* ((chunk (th-tts--session-last-requested th-tts--current-session)))
    (and (eq (th-tts--chunk-status chunk) 'requesting) chunk)))

(defun th-tts--session-maybe-request-next-chunk ()
  "Request the next pending chunk in the current session, if it is time to.
That is the first one from the current chunk on, at most
`th-tts-prefetch-count' after it.  Does nothing while a chunk is being
requested, or if the session is stopped."
  (when (th-tts--current-session-active-p)
    (let* ((chunks (th-tts--session-chunks th-tts--current-session))
           (current (th-tts--session-current-chunk-index th-tts--current-session))
           (end (if th-tts-prefetch-count
                    (min (length chunks) (+ current th-tts-prefetch-count 1))
                  (length chunks))))
      (unless (th-tts--requesting-chunk)
        (when-let* ((chunk (cl-find 'pending chunks :key #'th-tts--chunk-status
                                    :start current :end end)))
          (th-tts--chunk-generate-audio chunk))))))

(defun th-tts--session-changed ()
  "Request the next chunk if it is time to, and update the header line.
To be called whenever a request ends or the current chunk changes."
  (th-tts--session-maybe-request-next-chunk)
  (th-tts--update-header-line))

(defun th-tts--chunk-cleanup-overlay (chunk)
  "Clean up the overlay for CHUNK if it exists."
  (when-let* ((ov (th-tts--chunk-overlay chunk)))
    (delete-overlay ov)
    (setf (th-tts--chunk-overlay chunk) nil)))

(defun th-tts--chunk-finished (chunk session proc err doing)
  "Record that PROC, generating or playing the audio of CHUNK, has ended.
ERR is nil or an error string, and DOING says what failed, for messages.
Return nil, having done nothing, if PROC is no longer the process of CHUNK
or SESSION not the current one.  `th-tts--chunk-stop' clears the process
before killing it, so what was cancelled is not taken for a failure."
  (when (and (eq session th-tts--current-session)
             (eq proc (th-tts--chunk-proc chunk)))
    (setf (th-tts--chunk-proc chunk) nil
          (th-tts--chunk-status chunk) (if err 'error 'ready))
    (th-tts--log "th-tts--chunk-finished"
                 (format "%s chunk %d: %s" doing (th-tts--chunk-index chunk) (or err "done")))
    (when err
      (message "TTS: Error while %s chunk %d. Check buffer %s for details."
               doing (th-tts--chunk-index chunk) th-tts-log-buffer-name))
    t))

(defun th-tts--call-with-callback (callback function &rest args)
  "Call FUNCTION with ARGS and CALLBACK, and return the process it starts.
If it signals an error, for example as a program is not installed, pass
that to CALLBACK like the errors of a process: later, so that errors in
many chunks in a row do not nest.  Then return the timer that does so,
which stands in for the process in the chunk."
  (condition-case err
      (apply function (append args (list callback)))
    (error (run-at-time 0 nil callback (error-message-string err)))))

(defun th-tts--chunk-generate-audio (chunk)
  "Generate the audio file for CHUNK using the backend in use."
  (let* ((session th-tts--current-session)
         (buffer (th-tts--session-buffer session))
         backend settings)
    ;; The backend and its settings are resolved for each chunk, in the
    ;; session's buffer, when that chunk is requested.  Requests run from
    ;; process sentinels, where the current buffer is arbitrary, hence the
    ;; explicit buffer.  Changing the backend, voice or speed mid-session
    ;; therefore affects only chunks not yet requested: it is heard after
    ;; the up to `th-tts-prefetch-count' chunks already prefetched, and
    ;; chunks already generated keep their old audio, also when replayed
    ;; with `th-tts-prev'.  Capturing everything once in the session at
    ;; `th-tts-read' would make sessions consistent instead.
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
            (th-tts--session-last-requested session) chunk
            proc
            (th-tts--call-with-callback
             (lambda (err)
               (when (th-tts--chunk-finished chunk session proc err
                                             "generating audio for")
                 (when (and (= chunk-index (th-tts--session-current-chunk-index session))
                            ;; not when paused while waiting for it
                            (eq (th-tts--session-status session) 'playing))
                   (if err (th-tts-next) (th-tts-play)))
                 (th-tts--session-changed)))
             #'th-tts-generate backend chunk-text temp-file settings)
            (th-tts--chunk-proc chunk) proc))))

(defun th-tts--chunk-play (chunk)
  "Play the audio file of CHUNK with `th-tts-play-function'."
  (let* ((session th-tts--current-session)
         proc
         (callback
          (lambda (err)
            (when (th-tts--chunk-finished chunk session proc err "playing")
              (th-tts--chunk-cleanup-overlay chunk)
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
            proc (th-tts--call-with-callback callback th-tts-play-function file)
            (th-tts--chunk-proc chunk) proc)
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
  (let ((proc (th-tts--chunk-proc chunk)))
    (setf (th-tts--chunk-proc chunk) nil)
    (pcase (th-tts--chunk-status chunk)
      ('requesting (setf (th-tts--chunk-status chunk) 'pending))
      ('playing (setf (th-tts--chunk-status chunk) 'ready)))
    (when (processp proc) (delete-process proc))))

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
    (th-tts--session-changed)))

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
  '((prev . "▮◀") (play . "▶") (pause . "▮▮") (next . "▶▮") (stop . "■")
    (voice . "♪") (speed . "»"))
  "Labels of the buttons in the `th-tts-mode' header line.
An alist from playback action (`prev', `play', `pause', `next', `stop')
or setting (`voice', `speed') to the string shown, for a setting before
its value.  One left out gets a text label, \"[Play]\" or \"Voice:\".
The default glyphs are in common text fonts such as DejaVu; the media
symbols U+23EE to U+23F9 (⏮ ⏸ ⏹ ⏭) are mostly found only in emoji fonts,
whose glyphs can make the header line taller.  Hovering over a button
shows what it does."
  :type '(alist :key-type (choice (const prev) (const play) (const pause)
                                  (const next) (const stop)
                                  (const voice) (const speed))
                :value-type string)
  :group 'th-tts)

(defun th-tts--header-label (action)
  "Return the header-line label for ACTION, a key of `th-tts-header-labels'."
  (or (alist-get action th-tts-header-labels)
      (format (if (memq action '(voice speed)) "%s:" "[%s]")
              (capitalize (symbol-name action)))))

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
                        #'th-tts-select-backend "Backend (click to change)")
     (when backend
       (concat
        " "
        (th-tts--ui-button (format "[%s %s]" (th-tts--header-label 'voice)
                                   (truncate-string-to-width
                                    (or (th-tts--effective-voice backend) "default")
                                    30 nil nil "…"))
                           #'th-tts-set-voice "Voice (click to change)")
        " "
        (th-tts--ui-button (format "[%s %s]" (th-tts--header-label 'speed) th-tts-speed)
                           #'th-tts-set-speed "Speed (click to change)"))))))

(defun th-tts--ui-read-buttons ()
  "Return the buttons that start reading, for the header line."
  (let ((region (use-region-p)))
    (concat (buttonize (if region "[Read Region]" "[Read Buffer]")
                       (lambda (_) (th-tts-read))
                       nil (if region "Read the region" "Read the whole buffer"))
            " "
            (buttonize "[Read Paragraph]"
                       (lambda (_) (th-tts-read-paragraph))
                       nil "Read the paragraph at point"))))

(defun th-tts--ui-playback ()
  "Return the playback buttons and progress of the session for the header line.
The progress is the chunk being played, the one being requested if any,
and how many there are."
  (let* ((chunks (th-tts--session-chunks th-tts--current-session))
         (total (length chunks))
         (current (1+ (th-tts--session-current-chunk-index th-tts--current-session)))
         (requesting (th-tts--requesting-chunk)))
    (concat (th-tts--playback-button 'prev (> current 1) #'th-tts-prev
                                     "Previous sentence" "No previous sentence")
            " "
            (if (eq (th-tts--session-status th-tts--current-session) 'playing)
                (th-tts--playback-button 'pause t #'th-tts-pause "Pause")
              (th-tts--playback-button 'play t #'th-tts-play "Play"))
            " "
            (th-tts--playback-button 'next (< current total) #'th-tts-next
                                     "Next sentence" "No next sentence")
            "  "
            (th-tts--playback-button 'stop t #'th-tts-stop
                                     "Stop playback and prefetching")
            (format " | %d" current)
            (when requesting (format " / %d" (1+ (th-tts--chunk-index requesting))))
            (format " / %d" total))))

(defun th-tts--header-line-format ()
  "Return the list for the TTS header-line with left and right aligned parts."
  (let ((left (concat (propertize " /TTS/ " 'face 'bold)
                      (th-tts--ui-read-buttons)
                      (when (th-tts--current-session-active-p)
                        (concat " | " (th-tts--ui-playback)))))
        (right (concat (th-tts--ui-controls) " ")))
    (list left
          (propertize " " 'display
                      `(space :align-to
                              ;; its width on screen, where %% shows as %
                              (- right ,(string-width (string-replace "%%" "%" right)))))
          right)))

(defun th-tts--update-header-line ()
  "Update the header-line in all buffers where `th-tts-mode' is active."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when th-tts-mode
        (setq header-line-format (th-tts--header-line-format))))))

;;;; Interactive functions

(defun th-tts--change-setting (variable value local name)
  "Set VARIABLE to VALUE, in the current buffer only if LOCAL.
Say so, with NAME describing the new setting, and update the header line."
  (cond (local (set (make-local-variable variable) value))
        ((custom-variable-p variable) (customize-set-variable variable value))
        (t (set-default variable value)))
  (message "%s TTS %s" (if local "Buffer-local" "Global") name)
  (th-tts--update-header-line))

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
        (kill-local-variable 'th-tts-voice)
      (customize-set-variable 'th-tts-voice nil))
    (th-tts--change-setting 'th-tts-current-backend backend arg
                            (format "backend set to %s" name))))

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
    (th-tts--change-setting 'th-tts-voice voice arg
                            (format "voice set to %s" (or voice "the backend default")))))

(defun th-tts-set-speed (arg)
  "Set the TTS speed.  With prefix ARG, make it buffer-local."
  (interactive "P")
  (let ((speed (read-number (format "Set %s speed: " (if arg "buffer-local" "global"))
                            th-tts-speed)))
    (th-tts--change-setting 'th-tts-speed speed arg (format "speed set to %s" speed))))

;;;###autoload
(defun th-tts-start-server ()
  "Start the server of the backend in use, if it has a start command."
  (interactive)
  (th-tts-server-start (th-tts--backend)))

;;;###autoload
(defun th-tts-read (&optional text from-point)
  "Read out loud the provided TEXT, the selected region, or the entire buffer.
With prefix argument FROM-POINT, read from the start of the word at point
to the end of the buffer instead, ignoring the region.
The text is split into sentences and played sequentially as audio chunks become
available."
  (interactive (list nil current-prefix-arg))
  (save-current-buffer
    (when text
      (set-buffer (get-buffer-create "*th-tts-read*"))
      (setq-local th-tts-enable-automode t)
      (erase-buffer)
      (insert text))
    (cond ((and from-point (not text))
           (th-tts--read-range (th-tts--word-start) (point-max)))
          ((use-region-p)
           (let ((beg (region-beginning))
                 (end (region-end)))
             (deactivate-mark)
             (th-tts--read-range beg end)))
          (t (th-tts--read-range (point-min) (point-max))))))

(defun th-tts--word-start ()
  "Return the start of the word at point, or point if it is not on a word.
A word is anything between whitespace, so that hyphenated words, URLs and
markup such as =code= are read whole."
  (save-excursion
    (unless (looking-at-p (rx (or (any " \t\n\r") eos)))
      (skip-chars-backward "^ \t\n\r"))
    (point)))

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
(defun th-tts-read-paragraph (&optional from-point)
  "Read out loud the paragraph at point.
With prefix argument FROM-POINT, start from the word at point.
See `th-tts--paragraph-bounds' for which paragraph that is.  An active
region is ignored."
  (interactive "P")
  (pcase-let ((`(,beg . ,end) (th-tts--paragraph-bounds)))
    ;; Between paragraphs, point is before the one to read
    (th-tts--read-range (if from-point (max beg (th-tts--word-start)) beg) end)))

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
           (cl-loop for (text beg end) in sentences
                    for index from 0
                    ;; Markers, so highlighting follows edits made while
                    ;; reading.  Text inserted at either edge stays outside.
                    vconcat (vector (th-tts--chunk-create index text (copy-marker beg t)
                                                          (copy-marker end))))
           (current-buffer)))
    (message "TTS: Session %s started with %d chunk(s)."
             (th-tts--session-id th-tts--current-session)
             (length (th-tts--session-chunks th-tts--current-session)))
    (th-tts--session-changed)
    (when (and th-tts-enable-automode (not th-tts-mode))
      (th-tts-mode 1))))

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
    ;; its buffer a little, and a long session has two per sentence.  Last
    ;; made first: Emacs searches for each from the newest one on
    (cl-loop for chunk across (reverse (th-tts--session-chunks th-tts--current-session))
             do (dolist (m (list (th-tts--chunk-end chunk) (th-tts--chunk-beg chunk)))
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
