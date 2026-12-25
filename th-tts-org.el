;;; th-tts-org.el --- Org support for th-tts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Peter Gille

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

;;; Commentary:

;; Makes Org buffers natural to listen to.  th-tts.el uses it through two
;; hooks, so nothing here is called by name from there:
;;
;; - `th-tts-segment-functions' has `th-tts--org-segments', which finds
;;   the blocks to announce, skip or read in their own way.
;; - `th-tts-preprocessing-functions' has `th-tts--preprocess-org-markup',
;;   for keywords, properties, headings, emphasis and timestamps, and
;;   `th-tts--preprocess-org-links'.
;;
;; Org itself is not loaded here: these do nothing outside `org-mode',
;; except for links.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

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

;;;; Markup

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

(defun th-tts--preprocess-org-links (text)
  "Replace `org-mode' links [[url][description]] with description in TEXT."
  (replace-regexp-in-string (rx "[[" (+? nonl) "][" (group (+? nonl)) "]]")
                            "\\1" text))

;;;; Blocks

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

(provide 'th-tts-org)
;;; th-tts-org.el ends here
