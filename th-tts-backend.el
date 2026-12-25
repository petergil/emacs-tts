;;; th-tts-backend.el --- Backend interface for th-tts  -*- lexical-binding: t; -*-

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

;; A backend is a `cl-defstruct' instance; behaviour is dispatched with
;; `cl-defgeneric' on the instance's type (the llm.el "provider" pattern),
;; so several configured instances of one backend type can coexist (two
;; servers, or one lemonade server with different models).
;;
;; Layering:
;;
;;   `th-tts-backend'      abstract base: name, voices, defaults, server
;;                         lifecycle (optional start command, health check)
;;     `th-tts-openai'     any OpenAI-compatible POST /v1/audio/speech
;;                         server: Kokoro-FastAPI and lemonade are presets
;;                         of this, not separate backends
;;
;; Contract between core (th-tts.el) and backend:
;;
;; - The core resolves per-request settings (voice, speed, audio format)
;;   in the session's buffer and passes them to `th-tts-generate' as a
;;   plist.  Backends never read user variables themselves, so
;;   buffer-local settings apply to every chunk of a session.
;; - `th-tts-generate' returns a process; the core cancels a request with
;;   `delete-process'.  It calls CALLBACK exactly once, with nil on success
;;   or an error string.
;; - Header-line controls (backend, voice, speed) are drawn by the core
;;   from `th-tts-voices' and `th-tts-format-voice'; backends have no UI
;;   hook.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

;;;; Logging

(defconst th-tts-log-buffer-name "*th-tts-log*"
  "Name of the buffer that collects th-tts logs and process output.")

(defun th-tts--log (prefix string)
  "Log STRING with PREFIX to the th-tts log buffer."
  (with-current-buffer (get-buffer-create th-tts-log-buffer-name)
    (save-excursion
      (goto-char (point-max))
      (insert (format "[%s] %s\n" prefix string)))))

(defun th-tts--log-filter (proc string)
  "Process filter logging STRING from PROC, prefixed with PROC's name."
  (th-tts--log (process-name proc) (string-trim-right string)))

;;;; Base type

(cl-defstruct (th-tts-backend (:constructor nil) (:copier nil))
  "Abstract TTS backend.  Instantiate a concrete subtype."
  (name nil :documentation "Display name, a string.")
  (voices nil :documentation "List of voice ids, or nil when the voice is free text.")
  (default-voice nil :documentation "Voice used when `th-tts-voice' is nil.")
  (voice-formatter nil :documentation "Function VOICE -> display string, or nil.")
  (audio-format "wav" :documentation "Audio format to request, also the temp file extension.")
  (start-command nil :documentation "Command list that starts the server, or nil.
nil means the server is managed outside Emacs (systemd, by hand, remote)."))

(cl-defgeneric th-tts-generate (backend text file settings callback)
  "Synthesize TEXT with BACKEND into FILE.
SETTINGS is a plist with :voice, :speed and :format, resolved by the core.
Call CALLBACK once with nil on success or an error string.  Return the
process doing the work, so the core can cancel it.")

(cl-defgeneric th-tts-voices (backend)
  "Return BACKEND's selectable voices, or nil if voices are free text.
Called for every chunk and every header-line refresh, so keep it cheap."
  (th-tts-backend-voices backend))

(cl-defgeneric th-tts-format-voice (backend voice)
  "Return a display string for VOICE of BACKEND."
  (if-let* ((f (th-tts-backend-voice-formatter backend)))
      (funcall f voice)
    voice))

(cl-defgeneric th-tts-server-check-health (backend callback)
  "Check whether BACKEND can serve requests; call CALLBACK with nil or an error.
The default cannot check anything and reports healthy."
  (ignore backend)
  (funcall callback nil))

(cl-defgeneric th-tts-server-start (backend)
  "Start BACKEND's server and report in the echo area when it is healthy."
  (let ((cmd (or (th-tts-backend-start-command backend)
                 (user-error "TTS backend %s has no start command; start its server yourself"
                             (th-tts-backend-name backend))))
        (name (th-tts-backend-name backend)))
    (message "TTS: starting %s..." name)
    (th-tts--poll-health
     backend
     (make-process :name (format "th-tts-server-%s" name)
                   :command cmd :noquery t
                   :buffer (get-buffer-create th-tts-log-buffer-name)
                   :filter #'th-tts--log-filter)
     30.0 (float-time))))

(defun th-tts--poll-health (backend process timeout start)
  "Poll BACKEND's health every second until healthy or TIMEOUT seconds after START.
Also stop if PROCESS, the start command, has failed.  That it has ended is
no failure in itself: it may have started the server in the background."
  (th-tts-server-check-health
   backend
   (lambda (err)
     (cond ((null err) (message "TTS: %s is ready." (th-tts-backend-name backend)))
           ((/= 0 (process-exit-status process))
            (message "TTS: %s failed to start (exit status %d). Check buffer %s for details."
                     (th-tts-backend-name backend) (process-exit-status process)
                     th-tts-log-buffer-name))
           ((< timeout (- (float-time) start))
            (message "TTS: %s did not become healthy within %ss: %s"
                     (th-tts-backend-name backend) timeout err))
           (t (run-at-time 1 nil #'th-tts--poll-health
                           backend process timeout start))))))

;;;; curl helper shared by HTTP backends

(defun th-tts--error-message (body)
  "Return the error message in the HTTP error BODY, or the trimmed body.
Understands OpenAI/lemonade {\"error\": {\"message\": ...}} and
{\"error\": \"...\"}, and FastAPI {\"detail\": ...} with a string, an
object with a message, or a list of validation errors."
  (let* ((json (ignore-errors (json-read-from-string body)))
         (err (and (consp json)
                   (or (alist-get 'error json) (alist-get 'detail json)))))
    (cond ((stringp err) err)
          ((and (consp err) (stringp (alist-get 'message err)))
           (alist-get 'message err))
          ((vectorp err)
           (mapconcat (lambda (e) (or (and (consp e) (alist-get 'msg e))
                                      (format "%S" e)))
                      err "; "))
          ((not (string-blank-p body)) (string-trim body)))))

(defun th-tts--curl-error-body (file)
  "Return the error message in the HTTP error body saved to FILE, and delete FILE."
  (when (file-exists-p file)
    (prog1 (th-tts--error-message
            (with-temp-buffer
              (insert-file-contents file)
              (buffer-string)))
      (delete-file file))))

(defun th-tts--curl-config (options)
  "Return OPTIONS as curl config file text, for reading with \"-K -\".
OPTIONS is an alist of (NAME . VALUE) strings, such as (\"header\" .
\"Authorization: ...\").  Values are quoted, with the escapes curl's config
syntax understands."
  (mapconcat (lambda (option)
               (format "%s = \"%s\"\n" (car option)
                       (replace-regexp-in-string
                        (rx (any "\\\"\n\r\t"))
                        (lambda (c) (pcase c
                                      ("\n" "\\n") ("\r" "\\r") ("\t" "\\t")
                                      (_ (concat "\\" c))))
                        (cdr option) nil t)))
             options ""))

(defun th-tts--curl (name args file callback &optional secret-options)
  "Run curl with ARGS writing the response to FILE; process named NAME.
HTTP errors fail the process (--fail-with-body), and the server's error
message is passed to CALLBACK.

SECRET-OPTIONS, an alist as for `th-tts--curl-config', are given to curl
on its standard input rather than its command line, which other local
users can read and which limits one argument to about 128 KiB on Linux.
Use it for the request body and credentials.  Values must be unibyte
strings (encode text first)."
  (let ((proc (make-process
               :name name
               :command (append (list "curl" "-s" "-S" "--fail-with-body" "-o" file)
                                (when secret-options (list "-K" "-"))
                                args)
               :noquery t
               ;; A pipe, not a pty: a pty would mangle long input lines
               :connection-type 'pipe
               ;; Decode curl's messages; send the encoded input as is
               :coding '(utf-8 . binary)
               :buffer (get-buffer-create th-tts-log-buffer-name)
               :filter #'th-tts--log-filter
               :sentinel (lambda (_proc event)
                           (funcall callback
                                    (unless (string= event "finished\n")
                                      (let ((body (th-tts--curl-error-body file)))
                                        (if body
                                            (format "%s: %s" (string-trim event) body)
                                          (string-trim event)))))))))
    (when secret-options
      (process-send-string proc (th-tts--curl-config secret-options)))
    (process-send-eof proc)
    proc))

;;;; OpenAI-compatible /v1/audio/speech

(cl-defstruct (th-tts-openai (:include th-tts-backend)
                             (:constructor th-tts-openai-create)
                             (:copier nil))
  "A server speaking OpenAI's POST /v1/audio/speech."
  (url "http://127.0.0.1:8880" :documentation "Base URL, without /v1.")
  (model nil :documentation "Value of the request's \"model\" field.")
  (api-key nil :documentation "nil, a string, or a function returning one (e.g. via auth-source).")
  (voice-key "voice" :documentation "Request field the voice goes into.
\"voice_design_description\" for lemonade's MOSS voice design.")
  (extra-params nil :documentation "Alist of extra request fields.
A value that is a function is called with the settings plist.")
  (curl-args nil :documentation "Extra curl arguments, e.g. (\"-4\").")
  (health-path nil :documentation "Path that answers 2xx when ready, or nil.
Must be an API endpoint: lemonade answers /health with its web UI's HTML."))

(defun th-tts--openai-url (backend path)
  "Join BACKEND's base URL and PATH."
  (concat (string-trim-right (th-tts-openai-url backend) "/") path))

(defun th-tts--openai-payload (backend text settings)
  "The JSON request body for TEXT with BACKEND and SETTINGS."
  (json-encode
   `(("model" . ,(th-tts-openai-model backend))
     ("input" . ,text)
     (,(th-tts-openai-voice-key backend) . ,(plist-get settings :voice))
     ("response_format" . ,(plist-get settings :format))
     ("speed" . ,(plist-get settings :speed))
     ,@(mapcar (lambda (kv)
                 (cons (car kv)
                       (if (functionp (cdr kv)) (funcall (cdr kv) settings) (cdr kv))))
               (th-tts-openai-extra-params backend)))))

(defun th-tts--openai-auth-options (backend)
  "Return curl config options carrying BACKEND's API key, if it has one."
  (when-let* ((key (th-tts-openai-api-key backend)))
    (list (cons "header"
                (encode-coding-string
                 (concat "Authorization: Bearer "
                         (if (functionp key) (funcall key) key))
                 'utf-8)))))

(cl-defmethod th-tts-generate ((backend th-tts-openai) text file settings callback)
  "Request TEXT from BACKEND's /v1/audio/speech into FILE.
SETTINGS and CALLBACK are as for the generic function.  The body and the
API key go to curl on its standard input, see `th-tts--curl'."
  (th-tts--curl
   (format "th-tts-%s" (th-tts-backend-name backend))
   (append (th-tts-openai-curl-args backend)
           (list "-X" "POST" "-H" "Content-Type: application/json"
                 (th-tts--openai-url backend "/v1/audio/speech")))
   file callback
   (append (th-tts--openai-auth-options backend)
           (list (cons "data-binary"
                       (encode-coding-string
                        (th-tts--openai-payload backend text settings) 'utf-8))))))

(cl-defmethod th-tts-server-check-health ((backend th-tts-openai) callback)
  "GET BACKEND's health path and call CALLBACK with nil or an error.
Without a health path, defer to the default, which reports healthy."
  (if-let* ((path (th-tts-openai-health-path backend)))
      (let ((file (make-temp-file "th-tts-health-")))
        (th-tts--curl (format "th-tts-health-%s" (th-tts-backend-name backend))
                      (append (th-tts-openai-curl-args backend)
                              (list (th-tts--openai-url backend path)))
                      file
                      (lambda (err)
                        (when (file-exists-p file) (delete-file file))
                        (funcall callback err))
                      (th-tts--openai-auth-options backend)))
    (cl-call-next-method)))

;;;; Kokoro voices (shared by every server that runs Kokoro)

(defconst th-tts-kokoro-voices
  '("af_heart" "af_alloy" "af_aoede" "af_bella" "af_jessica" "af_kore"
    "af_nicole" "af_nova" "af_river" "af_sarah" "af_sky" "am_adam" "am_echo"
    "am_eric" "am_fenrir" "am_liam" "am_michael" "am_onyx" "am_puck" "am_santa"
    "bf_alice" "bf_emma" "bf_isabell" "bf_lily" "bm_daniel" "bm_fable"
    "bm_george" "bm_lewis" "jf_alpha" "jf_gongitsune" "jf_nezumi"
    "jf_tebukuro" "jm_kumo" "zf_xiaobei" "zf_xiaoni" "zf_xiaoxiao" "zf_xiaoyi"
    "zm_yunjian" "zm_yunxi" "zm_yunxia" "zm_yunyang" "ef_dora" "em_alex"
    "em_santa" "ff_siwis" "hf_alpha" "hf_beta" "hm_omega" "hm_psi" "if_sara"
    "im_nicola" "pf_dora" "pm_alex" "pm_santa")
  "Voices of Kokoro-82M.")

(defun th-tts-kokoro-format-voice (voice)
  "Format a Kokoro VOICE id such as \"af_heart\" for display."
  (format "[%s] [%s] %s"
          (pcase (aref voice 0)
            (?a "American English") (?b "British English") (?j "Japanese")
            (?z "Mandarin Chinese") (?e "Spanish") (?f "French") (?h "Hindi")
            (?i "Italian") (?p "Brazilian Portuguese") (_ "?"))
          (if (eq (aref voice 1) ?f) "Female" "Male")
          (capitalize (substring voice 3))))

;;;; Presets

(defun th-tts-make-kokoro-fastapi (&rest args)
  "A Kokoro-FastAPI backend; ARGS override `th-tts-openai-create' slots.
The URL uses 127.0.0.1 rather than localhost: where localhost resolves to
::1 first, a container publishing the port on IPv4 only resets the
connection (this is what upstream's curl -4 worked around).

No start command by default; pass e.g.
  :start-command \\='(\"podman\" \"run\" \"--replace\" \"--name\" \"kokoro-tts\"
                   \"-d\" \"-p=8880:8880\"
                   \"ghcr.io/remsky/kokoro-fastapi-cpu:latest\")"
  (apply #'th-tts-openai-create
         (append args
                 (list :name "kokoro-fastapi"
                       :url "http://127.0.0.1:8880"
                       :model "kokoro"
                       :voices th-tts-kokoro-voices
                       :default-voice "af_heart"
                       :voice-formatter #'th-tts-kokoro-format-voice
                       :health-path "/health"
                       ;; Kokoro-FastAPI picks the G2P language from lang_code
                       :extra-params
                       `(("lang_code" . ,(lambda (s) (substring (plist-get s :voice) 0 1))))))))

(defun th-tts-make-lemonade (&rest args)
  "A lemonade backend running Kokoro; ARGS override `th-tts-openai-create' slots.
Sends no lang_code: with lang_code \"a\" lemonade returned 0.45 s instead of
1.45 s of audio for \"Hello there.\" (2026-12-21, not yet listened to)."
  (apply #'th-tts-openai-create
         (append args
                 (list :name "lemonade"
                       :url "http://localhost:13305"
                       :model "kokoro-v1"
                       :voices th-tts-kokoro-voices
                       :default-voice "af_heart"
                       :voice-formatter #'th-tts-kokoro-format-voice
                       :health-path "/v1/health"))))

(defun th-tts-make-lemonade-voice-design (&rest args)
  "A lemonade MOSS voice-design backend: the voice is a free-text description.
ARGS override `th-tts-openai-create' slots; :model must have a voice-design
component (MOSS-TTS-Local, OpenMOSS-TTS).  For MOSS-VoiceGen, which rejects
voice_design_description, pass :voice-key \"voice\".  MOSS models only
return wav or pcm, so keep :audio-format at \"wav\"."
  (apply #'th-tts-openai-create
         (append args
                 (list :name "lemonade-moss"
                       :url "http://localhost:13305"
                       :model "MOSS-TTS-Local"
                       :voice-key "voice_design_description"
                       :default-voice "a calm, clear narrator voice"
                       :health-path "/v1/health"))))

(provide 'th-tts-backend)
;;; th-tts-backend.el ends here
