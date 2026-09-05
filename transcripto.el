;;; transcripto.el --- Transcribe media files and URLs -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: September 04, 2026
;; Version: 0.1.0
;; Keywords: multimedia tools
;; URL: https://github.com/agzam/transcripto.el
;; Package-Requires: ((emacs "29.1") (transient "0.8.0"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; transcripto turns local video and audio files, directories and media
;; URLs into transcripts.  A speech recognition backend produces one
;; canonical list of `transcripto-segment' structs per job, and
;; transcripto writes every requested output format from that list:
;; subtitles (srt, vtt), plain prose (txt) and an Org outline (org).
;;
;; This file holds customization, the data model, the backend registry,
;; segment merging, the writers, output file naming, the job queue with
;; its log, and the entry commands `transcripto', `transcripto-directory'
;; and `transcripto-url'.  Backends and the yt-dlp transport live in
;; their own files.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)

(defgroup transcripto nil
  "Transcribe media files and URLs."
  :group 'multimedia
  :prefix "transcripto-")


;;;; Customization

(defcustom transcripto-backend 'whisper-cpp
  "Name of the speech recognition backend to run.
The symbol must name a backend registered in `transcripto-backends'."
  :type 'symbol)

(defcustom transcripto-ffmpeg-program "ffmpeg"
  "Name of, or path to, the ffmpeg executable.
ffmpeg normalizes every local file to the audio format backends read."
  :type 'string)

(defcustom transcripto-ytdlp-program "yt-dlp"
  "Name of, or path to, the yt-dlp executable.
yt-dlp fetches audio and existing captions for URL sources."
  :type 'string)

(defcustom transcripto-media-extensions
  '("mp4" "mkv" "mov" "webm" "avi" "m4v" "mpg" "mpeg"
    "mp3" "m4a" "wav" "flac" "ogg" "opus" "aac" "wma" "aiff")
  "File name extensions transcripto treats as media, without a leading dot.
Directory scans, Dired marks and buffer detection use this list."
  :type '(repeat string))

(defcustom transcripto-output-directory nil
  "Directory that receives transcripts, or nil to write next to the source."
  :type '(choice (const :tag "Next to the source" nil) directory))

(defcustom transcripto-formats '(srt txt)
  "Output formats written for every job.
Each symbol must be a member of `transcripto-supported-formats'."
  :type '(set (const srt) (const vtt) (const txt) (const org)))

(defcustom transcripto-cue-width 42
  "Column at which subtitle cue text wraps.
Set to nil, or to a value below one, to leave cue text on a single line."
  :type '(choice (const :tag "No wrapping" nil) integer))

(defcustom transcripto-language "auto"
  "Language code passed to the backend, or \"auto\" to detect it."
  :type 'string)

(defcustom transcripto-skip-existing t
  "Whether to keep an output file that already exists.
Every writing command takes a force argument that overrides this."
  :type 'boolean)

(defcustom transcripto-keep-downloads nil
  "Whether to keep the audio downloaded for a URL source, next to its transcripts."
  :type 'boolean)

(defcustom transcripto-paragraph-gap-seconds 2.0
  "Pause, in seconds, that ends a sentence and starts a new paragraph."
  :type 'number)

(defcustom transcripto-org-link-function #'transcripto-org-timestamp
  "Function producing the timestamp that prefixes a line in an Org transcript.
It is called with the source plist of the job and the start time of the
line in seconds, and returns a string."
  :type 'function)

(defcustom transcripto-after-job-functions nil
  "Functions run with the `transcripto-job' struct after a job finishes.
The `status' slot of the job is `done', `skipped' or `failed' by then;
a cancelled job does not reach the hook."
  :type 'hook)


;;;; Data model

(cl-defstruct (transcripto-segment (:constructor transcripto-segment-create)
                                   (:copier nil))
  "One timed piece of transcribed speech.
START-MS and END-MS are milliseconds from the start of the media."
  start-ms end-ms text)

(cl-defstruct (transcripto-job (:constructor transcripto-job-create)
                               (:copier nil))
  "One unit of work: a single source through a single backend.
SOURCE is a plist with `:type' (`file' or `url'), `:path' or `:url' and
an optional `:title'.  OPTIONS is a plist of recognition settings
\(`:model', `:language', `:translate', `:prompt', `:vad', `:offset',
`:duration', `:max-len') plus `:captions', which lets a URL source use
the captions its site already has.  AFTER-ACTION is nil, `open', `insert' or
`copy'; MARKER is where an insert lands, captured by `transcripto-enqueue'.
FORCE rewrites outputs that exist already.  STATUS moves from `queued'
through `running' to `done', `skipped', `failed' or `cancelled'.  WAV
holds the normalized audio, SEGMENTS the backend result, OUTPUTS an
alist of (FORMAT . FILE)."
  source backend options formats destination after-action marker force
  status wav segments outputs)

(defconst transcripto-supported-formats '(srt vtt txt org)
  "Output formats transcripto writes.  Each symbol doubles as the extension.")


;;;; Backend registry

(cl-defstruct (transcripto-backend (:constructor transcripto-backend-create)
                                   (:copier nil))
  "A speech recognition program transcripto can drive.
NAME is the symbol used by the `transcripto-backend' option.  AVAILABLE-P
is a function of no arguments returning non-nil when the backend can run
on this machine.  CAPABILITIES is a list of symbols out of `language',
`translate', `prompt', `vad', `time-range' and `max-len'.  MODELS is a
function of no arguments returning the model names to offer.  COMMAND is
a function of a job and an audio file returning the argv to run.  PARSE
is a function of a job returning a list of `transcripto-segment'."
  name available-p capabilities models command parse)

(defvar transcripto-backends nil
  "Alist mapping a backend name to its `transcripto-backend' struct.")

(defun transcripto-register-backend (backend)
  "Add BACKEND to `transcripto-backends', replacing one of the same name.
Registration order survives a replacement, so callers can rely on the
order backends are offered in.  Return BACKEND."
  (cl-check-type backend transcripto-backend)
  (let ((name (transcripto-backend-name backend)))
    (if-let* ((cell (assq name transcripto-backends)))
        (setcdr cell backend)
      (setq transcripto-backends
            (append transcripto-backends (list (cons name backend))))))
  backend)

(defun transcripto-get-backend (&optional name)
  "Return the registered backend called NAME, defaulting to `transcripto-backend'.
Return nil when no such backend is registered."
  (alist-get (or name transcripto-backend) transcripto-backends nil nil #'eq))

(defun transcripto-backend-usable-p (backend)
  "Return non-nil when BACKEND reports that it can run on this machine.
A backend without an `available-p' function counts as usable."
  (if-let* ((probe (transcripto-backend-available-p backend)))
      (funcall probe)
    t))

(defun transcripto-backend-supports-p (backend capability)
  "Return non-nil when BACKEND lists CAPABILITY among its capabilities."
  (and backend (memq capability (transcripto-backend-capabilities backend)) t))

(defun transcripto-available-backends ()
  "Return the registered backends that can run on this machine."
  (seq-filter #'transcripto-backend-usable-p (mapcar #'cdr transcripto-backends)))


;;;; Time formatting

(defun transcripto--format-timestamp (ms separator)
  "Format MS milliseconds as HH:MM:SS, SEPARATOR and milliseconds."
  (let* ((ms (max 0 (round ms)))
         (seconds (/ ms 1000))
         (millis (mod ms 1000)))
    (format "%02d:%02d:%02d%s%03d"
            (/ seconds 3600) (mod (/ seconds 60) 60) (mod seconds 60)
            separator millis)))

(defun transcripto--format-clock (seconds)
  "Format SECONDS as HH:MM:SS."
  (let ((seconds (max 0 (floor seconds))))
    (format "%02d:%02d:%02d"
            (/ seconds 3600) (mod (/ seconds 60) 60) (mod seconds 60))))


;;;; Segment merging

(defconst transcripto--sentence-end-regexp
  "[.!?…][]\"'”’)»]*\\'"
  "Regexp matching a sentence ending at the end of a cue.
Terminal punctuation may be followed by closing quotes or brackets.")

(defun transcripto--sentence-end-p (text)
  "Return non-nil when TEXT ends a sentence."
  (string-match-p transcripto--sentence-end-regexp (string-trim-right text)))

(defun transcripto--join-text (parts)
  "Join PARTS into one string, collapsing each whitespace run to a space."
  (string-trim
   (replace-regexp-in-string "[ \t\n\r]+" " " (string-join parts " "))))

(defun transcripto--blank-segment-p (segment)
  "Return non-nil when SEGMENT carries no text."
  (string-empty-p (string-trim (or (transcripto-segment-text segment) ""))))

(defun transcripto-merge-segments (segments &optional gap-seconds)
  "Join cue-sized SEGMENTS into sentence-sized ones.
Text accumulates until a cue ends a sentence, or until the pause before
the next cue is longer than GAP-SECONDS, which defaults to
`transcripto-paragraph-gap-seconds'."
  (let ((gap-ms (round (* 1000 (or gap-seconds transcripto-paragraph-gap-seconds))))
        (segments (seq-remove #'transcripto--blank-segment-p segments))
        (merged nil)
        (parts nil)
        (start nil)
        (end nil))
    (cl-flet ((flush ()
                (when parts
                  (push (transcripto-segment-create
                         :start-ms start :end-ms end
                         :text (transcripto--join-text (nreverse parts)))
                        merged)
                  (setq parts nil start nil end nil))))
      (dolist (segment segments)
        (when (and end (< gap-ms (- (transcripto-segment-start-ms segment) end)))
          (flush))
        (unless start (setq start (transcripto-segment-start-ms segment)))
        (setq end (transcripto-segment-end-ms segment))
        (push (transcripto-segment-text segment) parts)
        (when (transcripto--sentence-end-p (transcripto-segment-text segment))
          (flush)))
      (flush))
    (nreverse merged)))

(defun transcripto-group-paragraphs (segments &optional gap-seconds)
  "Group SEGMENTS into paragraphs and return a list of segment lists.
A pause longer than GAP-SECONDS, `transcripto-paragraph-gap-seconds' by
default, starts a new paragraph."
  (let ((gap-ms (round (* 1000 (or gap-seconds transcripto-paragraph-gap-seconds))))
        (paragraphs nil)
        (current nil)
        (end nil))
    (dolist (segment segments)
      (when (and end (< gap-ms (- (transcripto-segment-start-ms segment) end)))
        (push (nreverse current) paragraphs)
        (setq current nil))
      (push segment current)
      (setq end (transcripto-segment-end-ms segment)))
    (when current (push (nreverse current) paragraphs))
    (nreverse paragraphs)))


;;;; Writers

(defun transcripto--wrap-text (text width)
  "Wrap TEXT on word boundaries at WIDTH columns.
Return TEXT unchanged when WIDTH is nil or below one."
  (if (or (null width) (< width 1))
      text
    (let ((lines nil)
          (current ""))
      (dolist (word (split-string text nil t))
        (cond
         ((string-empty-p current)
          (setq current word))
         ((< width (+ (string-width current) 1 (string-width word)))
          (push current lines)
          (setq current word))
         (t (setq current (concat current " " word)))))
      (unless (string-empty-p current) (push current lines))
      (string-join (nreverse lines) "\n"))))

(defun transcripto--cue-segments (segments)
  "Return SEGMENTS without the ones carrying no text."
  (seq-remove #'transcripto--blank-segment-p segments))

(defun transcripto--render-srt (segments)
  "Render SEGMENTS as a SubRip (srt) document."
  (let ((index 0))
    (mapconcat
     (lambda (segment)
       (setq index (1+ index))
       (format "%d\n%s --> %s\n%s\n"
               index
               (transcripto--format-timestamp (transcripto-segment-start-ms segment) ",")
               (transcripto--format-timestamp (transcripto-segment-end-ms segment) ",")
               (transcripto--wrap-text (string-trim (transcripto-segment-text segment))
                                       transcripto-cue-width)))
     (transcripto--cue-segments segments)
     "\n")))

(defun transcripto--render-vtt (segments)
  "Render SEGMENTS as a WebVTT document."
  (concat "WEBVTT\n\n"
          (mapconcat
           (lambda (segment)
             (format "%s --> %s\n%s\n"
                     (transcripto--format-timestamp (transcripto-segment-start-ms segment) ".")
                     (transcripto--format-timestamp (transcripto-segment-end-ms segment) ".")
                     (transcripto--wrap-text (string-trim (transcripto-segment-text segment))
                                             transcripto-cue-width)))
           (transcripto--cue-segments segments)
           "\n")))

(defun transcripto--render-txt (segments)
  "Render SEGMENTS as prose, one paragraph per line."
  (let ((paragraphs (transcripto-group-paragraphs
                     (transcripto-merge-segments segments))))
    (concat (mapconcat
             (lambda (paragraph)
               (transcripto--join-text
                (mapcar #'transcripto-segment-text paragraph)))
             paragraphs
             "\n\n")
            "\n")))

(defun transcripto--url-at-seconds (url seconds)
  "Return URL carrying a start time of SECONDS.
The parameter lands in the query, ahead of any fragment."
  (let* ((seconds (max 0 (floor seconds)))
         (hash (or (string-search "#" url) (length url)))
         (base (substring url 0 hash))
         (fragment (substring url hash)))
    (concat
     (cond
      ((string-match-p "[?&]t=" base)
       (replace-regexp-in-string "\\([?&]t=\\)[^&]*" (format "\\1%d" seconds) base))
      ((string-search "?" base) (format "%s&t=%d" base seconds))
      (t (format "%s?t=%d" base seconds)))
     fragment)))

(defun transcripto-org-timestamp (source seconds)
  "Return the Org timestamp prefix for SOURCE at SECONDS.
A URL source gets a link that opens the media at that offset, a file
source a plain HH:MM:SS stamp."
  (let ((clock (transcripto--format-clock seconds)))
    (if-let* ((url (plist-get source :url)))
        (format "[[%s][%s]]" (transcripto--url-at-seconds url seconds) clock)
      clock)))

(defun transcripto--render-org (segments &optional job)
  "Render SEGMENTS as an Org subtree describing the source of JOB."
  (let* ((source (and job (transcripto-job-source job)))
         (title (or (and source (plist-get source :title))
                    (and source (transcripto-source-name source))
                    "Transcript"))
         (origin (and source (or (plist-get source :url)
                                 (plist-get source :path))))
         (paragraphs (transcripto-group-paragraphs
                      (transcripto-merge-segments segments))))
    (concat
     (format "* %s\n" title)
     (when origin (format ":PROPERTIES:\n:SOURCE: %s\n:END:\n" origin))
     "\n"
     (mapconcat
      (lambda (paragraph)
        (mapconcat
         (lambda (segment)
           (format "%s %s"
                   (funcall transcripto-org-link-function source
                            (/ (transcripto-segment-start-ms segment) 1000.0))
                   (transcripto-segment-text segment)))
         paragraph
         "\n"))
      paragraphs
      "\n\n")
     "\n")))

(defun transcripto-render (format segments &optional job)
  "Return SEGMENTS rendered as FORMAT for JOB.
FORMAT is one of `transcripto-supported-formats'.  JOB supplies the
title and the source of an Org transcript."
  (pcase format
    ('srt (transcripto--render-srt segments))
    ('vtt (transcripto--render-vtt segments))
    ('txt (transcripto--render-txt segments))
    ('org (transcripto--render-org segments job))
    (_ (error "Unknown transcript format: %S" format))))


;;;; Temporary files

(defvar transcripto--temp-directory nil
  "Directory holding the working files of this session, once created.")

(defun transcripto-temp-directory ()
  "Return the directory for working files and transcripts nobody asked to keep.
The directory is created on first use and lives until the system cleans
its temporary files."
  (unless (and transcripto--temp-directory
               (file-directory-p transcripto--temp-directory))
    (setq transcripto--temp-directory
          (file-name-as-directory (make-temp-file "transcripto" t))))
  transcripto--temp-directory)


;;;; Output naming

(defun transcripto--sanitize-name (name)
  "Return NAME reduced to characters a file name can hold."
  (let ((clean (string-trim
                (replace-regexp-in-string
                 "[ \t\n\r]+" "-"
                 (replace-regexp-in-string "[[:cntrl:]/\\\\:*?\"<>|]" "" name))
                "-+" "-+")))
    (if (string-empty-p clean) "transcript" clean)))

(defun transcripto--url-slug (url)
  "Return an identifier taken from URL, or nil when URL has none."
  (when (stringp url)
    (cond
     ((string-match "[?&]v=\\([^&#]+\\)" url) (match-string 1 url))
     ((string-match "\\`[a-z]+://[^/]+/\\(?:.*/\\)?\\([^/?#]+\\)" url)
      (match-string 1 url)))))

(defun transcripto-source-name (source)
  "Return the output base name for SOURCE, without directory or extension."
  (if (eq (plist-get source :type) 'file)
      (file-name-base (plist-get source :path))
    (transcripto--sanitize-name
     (or (plist-get source :title)
         (transcripto--url-slug (plist-get source :url))
         "transcript"))))

(defun transcripto-resolve-destination (job)
  "Return the directory the outputs of JOB go to.
The destination of JOB wins over `transcripto-output-directory'.  With
neither, a file source gets its own directory, unless JOB only inserts
or copies its transcript; then the files go to the temporary directory,
as the outputs of a URL source do."
  (or (transcripto-job-destination job)
      transcripto-output-directory
      (let ((source (transcripto-job-source job)))
        (if (and (eq (plist-get source :type) 'file)
                 (not (memq (transcripto-job-after-action job) '(insert copy))))
            (file-name-directory (expand-file-name (plist-get source :path)))
          (transcripto-temp-directory)))))

(defun transcripto-output-file (job format)
  "Return the absolute file name for the FORMAT output of JOB.
The directory comes from `transcripto-resolve-destination'."
  (expand-file-name
   (format "%s.%s" (transcripto-source-name (transcripto-job-source job)) format)
   (expand-file-name (transcripto-resolve-destination job))))

(defun transcripto-skip-output-p (file &optional force)
  "Return non-nil when FILE exists and transcripto must not rewrite it.
FORCE overrides `transcripto-skip-existing'."
  (and (not force) transcripto-skip-existing (file-exists-p file) t))

(defun transcripto-write-outputs (job segments &optional force)
  "Write every format of JOB from SEGMENTS and return an alist of (FORMAT . FILE).
Files that exist already survive unless FORCE is non-nil or
`transcripto-skip-existing' is nil.  The alist also lands in the
`outputs' slot of JOB."
  (let ((formats (or (transcripto-job-formats job) transcripto-formats))
        (outputs nil))
    (dolist (format formats)
      (let ((file (transcripto-output-file job format)))
        (unless (transcripto-skip-output-p file force)
          (make-directory (file-name-directory file) t)
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file file
              (insert (transcripto-render format segments job)))))
        (push (cons format file) outputs)))
    (setf (transcripto-job-outputs job) (nreverse outputs))))


;;;; Log

(defconst transcripto-log-buffer-name "*transcripto*"
  "Name of the buffer that collects log lines and process output.")

(defun transcripto-log-buffer ()
  "Return the log buffer, put into `special-mode' on first use."
  (let ((buffer (get-buffer-create transcripto-log-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'special-mode)
        (special-mode)))
    buffer))

(defun transcripto--log-insert (string)
  "Append STRING to the log buffer.
Point and the windows that sit at the end of the log move to the new
end, the way comint does it; other positions stay.  Markers are left
alone because `insert-before-markers' also drags along the start of a
window opened on an empty log, which then shows nothing but its last,
blank line."
  (with-current-buffer (transcripto-log-buffer)
    (let* ((end (point-max))
           (follow (= (point) end))
           (followers (seq-filter (lambda (window) (= (window-point window) end))
                                  (get-buffer-window-list (current-buffer) nil t)))
           (inhibit-read-only t))
      (save-excursion
        (goto-char end)
        (insert string))
      (when follow (goto-char (point-max)))
      (dolist (window followers)
        (set-window-point window (point-max))))))

(defun transcripto-log-message (format-string &rest args)
  "Log FORMAT-STRING formatted with ARGS as a timestamped line and echo it.
The line starts fresh even when process output left the log mid-line."
  (let ((line (apply #'format format-string args)))
    (transcripto--log-insert
     (concat (with-current-buffer (transcripto-log-buffer)
               (if (memq (char-before (point-max)) '(nil ?\n)) "" "\n"))
             (format-time-string "%H:%M:%S ") line "\n"))
    (message "transcripto: %s" line)))

;;;###autoload
(defun transcripto-log ()
  "Show the transcripto log in another window without selecting it."
  (interactive)
  (display-buffer (transcripto-log-buffer)))


;;;; Normalization

(defun transcripto-normalize-command (input output)
  "Return the ffmpeg argv that writes INPUT as 16 kHz mono 16-bit wav to OUTPUT.
Backends read this one format whatever container or codec INPUT has.
ffmpeg gets no terminal, so the argv also turns off its keyboard
handling and limits its output to errors."
  (list transcripto-ffmpeg-program "-nostdin" "-loglevel" "error" "-y"
        "-i" (expand-file-name input)
        "-vn" "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le"
        (expand-file-name output)))


;;;; Queue

(declare-function transcripto-ytdlp-download-command "transcripto-ytdlp"
                  (url directory &optional allow-playlist))
(declare-function transcripto-ytdlp-captions-command "transcripto-ytdlp"
                  (url directory &optional language))
(declare-function transcripto-ytdlp-parse-vtt "transcripto-ytdlp" (file))

(defvar transcripto--queue nil
  "Jobs waiting to run, in order.")

(defvar transcripto--current nil
  "The job being worked on, or nil when the queue is idle.")

(defvar transcripto--process nil
  "The process the current job waits on, or nil between steps.")

(defun transcripto-busy-p ()
  "Return non-nil while a job is running."
  (and transcripto--current t))

(defun transcripto--job-label (job)
  "Return the URL or file of JOB for log lines."
  (let ((source (transcripto-job-source job)))
    (if-let* ((url (plist-get source :url)))
        url
      (abbreviate-file-name (plist-get source :path)))))

(defun transcripto--url-job-p (job)
  "Return non-nil when the source of JOB is a URL."
  (eq (plist-get (transcripto-job-source job) :type) 'url))

(defun transcripto--job-formats (job)
  "Return the formats JOB writes, falling back to `transcripto-formats'."
  (or (transcripto-job-formats job) transcripto-formats))

(defun transcripto--job-directory (job)
  "Return the working directory of JOB, the one its wav lives in."
  (file-name-directory (transcripto-job-wav job)))

(defun transcripto--wav-file (job directory)
  "Return the wav file inside DIRECTORY that JOB normalizes into."
  (expand-file-name
   (concat (transcripto-source-name (transcripto-job-source job)) ".wav")
   directory))

(defun transcripto--make-job-directory ()
  "Create a working directory for one job and return it."
  (file-name-as-directory
   (make-temp-file (expand-file-name "job" (transcripto-temp-directory)) t)))

(defun transcripto--delete-job-directory (job)
  "Remove the working directory of JOB.
Only a directory strictly inside `transcripto-temp-directory' is
touched, so a wav the caller supplied stays where it is."
  (when-let* ((wav (transcripto-job-wav job))
              (directory (file-name-directory wav))
              (root transcripto--temp-directory))
    (when (and (string-prefix-p root directory)
               (not (string= root directory))
               (file-directory-p directory))
      (delete-directory directory t))))

(defun transcripto--prepare-job (job)
  "Resolve the backend of JOB, fill in option defaults and return the backend.
When the backend cuts cues to a length, `:max-len' defaults to
`transcripto-cue-width' so cues end where the subtitle writers would
wrap them; an explicit `:max-len', even nil, is kept."
  (let* ((name (or (transcripto-job-backend job) transcripto-backend))
         (backend (or (transcripto-get-backend name)
                      (user-error "No transcription backend called %s" name))))
    (setf (transcripto-job-backend job) name)
    (when (and transcripto-cue-width
               (< 0 transcripto-cue-width)
               (transcripto-backend-supports-p backend 'max-len)
               (not (plist-member (transcripto-job-options job) :max-len)))
      (setf (transcripto-job-options job)
            (plist-put (transcripto-job-options job) :max-len transcripto-cue-width)))
    backend))

(defun transcripto--skip-job-p (job)
  "Return non-nil when every output of JOB exists and JOB must not rewrite them."
  (and (not (transcripto-job-force job))
       transcripto-skip-existing
       (seq-every-p (lambda (format)
                      (file-exists-p (transcripto-output-file job format)))
                    (transcripto--job-formats job))))

(defun transcripto--process-filter (process output)
  "Append OUTPUT of PROCESS to the log and remember its tail for error reports."
  (transcripto--log-insert output)
  (let ((tail (concat (process-get process 'transcripto-tail) output)))
    (process-put process 'transcripto-tail
                 (substring tail (max 0 (- (length tail) 400))))))

(defun transcripto--process-last-line (process)
  "Return the last non-blank line PROCESS printed, or nil."
  (car (last (split-string (or (process-get process 'transcripto-tail) "")
                           "[\r\n]+" t "[ \t]+"))))

(defun transcripto--printed-value (process tag)
  "Return what PROCESS printed after `TAG=' at the start of a line, or nil."
  (let ((output (or (process-get process 'transcripto-tail) "")))
    (when (string-match (concat "^" (regexp-quote tag) "=\\(.*\\)$") output)
      (string-trim (match-string 1 output)))))

(defun transcripto--process-sentinel (process event job next)
  "Advance JOB once PROCESS has ended with EVENT.
A clean exit calls NEXT with PROCESS, whose output tail it may read;
anything else fails JOB.  A process that is no longer
`transcripto--process' was cancelled and changes nothing."
  (when (and (eq process transcripto--process)
             (memq (process-status process) '(exit signal)))
    (setq transcripto--process nil)
    (if (and (eq (process-status process) 'exit)
             (zerop (process-exit-status process)))
        (condition-case err
            (funcall next process)
          (error (transcripto--fail-job job (error-message-string err))))
      (transcripto--fail-job
       job (format "%s %s%s"
                   (car (process-command process))
                   (string-trim event)
                   (if-let* ((line (transcripto--process-last-line process)))
                       (concat ": " line)
                     ""))))
    (transcripto--start-next)))

(defun transcripto--run-process (job command next)
  "Start COMMAND for JOB with its output in the log, then call NEXT on success.
The process becomes `transcripto--process'; a failed start signals."
  (transcripto--log-insert (concat "$ " (combine-and-quote-strings command) "\n"))
  (setq transcripto--process
        (make-process :name "transcripto"
                      :command command
                      :connection-type 'pipe
                      :filter #'transcripto--process-filter
                      :sentinel (lambda (process event)
                                  (transcripto--process-sentinel process event job next)))))

(defun transcripto--transcribe (job)
  "Run the backend of JOB on its wav, then parse the result and finish JOB."
  (let ((backend (transcripto-get-backend (transcripto-job-backend job))))
    (transcripto-log-message "transcribing %s with %s"
                             (transcripto--job-label job)
                             (transcripto-backend-name backend))
    (transcripto--run-process
     job
     (funcall (transcripto-backend-command backend) job (transcripto-job-wav job))
     (lambda (_process)
       (setf (transcripto-job-segments job)
             (funcall (transcripto-backend-parse backend) job))
       (transcripto--finish-job job 'done)))))

(defun transcripto--normalize (job)
  "Convert the media file of JOB to wav, then hand JOB to its backend."
  (let ((path (or (plist-get (transcripto-job-source job) :path)
                  (error "No media file to transcribe"))))
    (transcripto-log-message "normalizing %s" (transcripto--job-label job))
    (transcripto--run-process
     job
     (transcripto-normalize-command path (transcripto-job-wav job))
     (lambda (_process) (transcripto--transcribe job)))))

(defun transcripto--adopt-title (job process)
  "Store the title PROCESS printed for JOB in its source, when it printed one."
  (when-let* ((title (transcripto--printed-value process "title")))
    (setf (transcripto-job-source job)
          (plist-put (copy-sequence (transcripto-job-source job)) :title title))))

(defun transcripto--keep-download (job file)
  "Move FILE next to the outputs of JOB when downloads are kept; return its path.
The file takes the output base name, so it sits beside its transcripts."
  (if transcripto-keep-downloads
      (let* ((directory (expand-file-name (transcripto-resolve-destination job)))
             (target (expand-file-name
                      (concat (transcripto-source-name (transcripto-job-source job))
                              "." (file-name-extension file))
                      directory)))
        (make-directory directory t)
        (rename-file file target t)
        (transcripto-log-message "kept %s" (abbreviate-file-name target))
        target)
    file))

(defun transcripto--download (job)
  "Fetch the audio of the URL of JOB with yt-dlp, then normalize it.
The tagged lines yt-dlp prints put the file into the source as `:path'
and the media title as `:title'."
  (let ((url (plist-get (transcripto-job-source job) :url)))
    (transcripto-log-message "downloading %s" url)
    (transcripto--run-process
     job
     (transcripto-ytdlp-download-command url (transcripto--job-directory job))
     (lambda (process)
       (let ((file (or (transcripto--printed-value process "file")
                       (error "No file named by yt-dlp"))))
         (transcripto--adopt-title job process)
         (setf (transcripto-job-source job)
               (plist-put (copy-sequence (transcripto-job-source job))
                          :path (transcripto--keep-download job file)))
         (transcripto--normalize job))))))

(defun transcripto--captions-command (job directory)
  "Return the yt-dlp argv that fetches the captions of JOB into DIRECTORY."
  (transcripto-ytdlp-captions-command
   (plist-get (transcripto-job-source job) :url)
   directory
   (or (plist-get (transcripto-job-options job) :language) transcripto-language)))

(defun transcripto--fetch-captions (job)
  "Fetch the captions of the URL of JOB; use them, or download the audio instead.
A WebVTT file in the job directory becomes the segments of JOB, which
then finishes without speech recognition."
  (let ((url (plist-get (transcripto-job-source job) :url))
        (directory (transcripto--job-directory job)))
    (transcripto-log-message "fetching captions for %s" url)
    (transcripto--run-process
     job
     (transcripto--captions-command job directory)
     (lambda (process)
       (transcripto--adopt-title job process)
       (if-let* ((vtt (car (directory-files directory t "\\.vtt\\'"))))
           (progn
             (transcripto-log-message "using captions %s" (file-name-nondirectory vtt))
             (setf (transcripto-job-segments job) (transcripto-ytdlp-parse-vtt vtt))
             (transcripto--finish-job job 'done))
         (transcripto-log-message "no captions for %s" url)
         (transcripto--download job))))))

(defun transcripto--fetch (job)
  "Start the URL job JOB: captions first when asked for, else the audio download."
  (if (plist-get (transcripto-job-options job) :captions)
      (transcripto--fetch-captions job)
    (transcripto--download job)))

(defun transcripto--run-job (job)
  "Start JOB: skip it when its outputs exist, else fetch or normalize it.
A failure before the first process starts fails JOB right here."
  (condition-case err
      (if (transcripto--skip-job-p job)
          (progn
            (transcripto-log-message "skipping %s: outputs exist" (transcripto--job-label job))
            (transcripto--finish-job job 'skipped))
        (setf (transcripto-job-status job) 'running
              (transcripto-job-wav job) (transcripto--wav-file
                                         job (transcripto--make-job-directory)))
        (if (transcripto--url-job-p job)
            (transcripto--fetch job)
          (transcripto--normalize job)))
    (error (transcripto--fail-job job (error-message-string err)))))

(defun transcripto--start-next ()
  "Run queued jobs until one waits on a process or none is left.
Nothing happens while a process is running."
  (unless transcripto--process
    (setq transcripto--current nil)
    (while (and transcripto--queue (not transcripto--current))
      (let ((job (pop transcripto--queue)))
        (setq transcripto--current job)
        (transcripto--run-job job)
        (unless transcripto--process
          (setq transcripto--current nil))))))

(defun transcripto--run-after-job-hook (job)
  "Run `transcripto-after-job-functions' with JOB, logging any error."
  (condition-case err
      (run-hook-with-args 'transcripto-after-job-functions job)
    (error (transcripto-log-message "after-job hook failed for %s: %s"
                                    (transcripto--job-label job)
                                    (error-message-string err)))))

(defun transcripto--fail-job (job reason)
  "Mark JOB failed for REASON, log it, clean up and run the after-job hook."
  (setf (transcripto-job-status job) 'failed)
  (transcripto--delete-job-directory job)
  (transcripto-log-message "%s failed: %s" (transcripto--job-label job) reason)
  (transcripto--run-after-job-hook job))

(defun transcripto--finish-job (job status)
  "Write the outputs of JOB, mark it STATUS, then run its after-action and hook.
The log names the files written and, apart, the existing ones kept."
  (let* ((force (transcripto-job-force job))
         (kept (seq-filter (lambda (format)
                             (transcripto-skip-output-p (transcripto-output-file job format) force))
                           (transcripto--job-formats job))))
    (transcripto-write-outputs job (transcripto-job-segments job) force)
    (setf (transcripto-job-status job) status)
    (transcripto--delete-job-directory job)
    (when (eq status 'done)
      (let ((outputs (transcripto-job-outputs job)))
        (transcripto-log-message
         "wrote %s%s"
         (mapconcat #'cdr (seq-remove (lambda (output) (memq (car output) kept)) outputs) ", ")
         (if kept
             (format "; kept %s"
                     (mapconcat #'cdr (seq-filter (lambda (output) (memq (car output) kept)) outputs) ", "))
           "")))))
  (transcripto--run-after-action job)
  (transcripto--run-after-job-hook job))

(defun transcripto--check-output-clash (jobs)
  "Signal a `user-error' when two of JOBS would write the same output file."
  (let ((seen nil))
    (dolist (job jobs)
      (dolist (format (transcripto--job-formats job))
        (let ((file (transcripto-output-file job format)))
          (if-let* ((other (assoc file seen)))
              (user-error "%s and %s would both write %s"
                          (transcripto--job-label (cdr other))
                          (transcripto--job-label job)
                          (abbreviate-file-name file))
            (push (cons file job) seen)))))))

(defun transcripto-enqueue (jobs)
  "Queue JOBS and start working through them unless a job is running already.
Every job gets its backend resolved and its option defaults filled in
by `transcripto--prepare-job'; a job that inserts its transcript
remembers point in the current buffer.  A backend that cannot run, a
missing ffmpeg or yt-dlp, and two jobs writing the same file are refused
with a `user-error' before anything is queued.  Return JOBS."
  (let ((backends (delete-dups (mapcar #'transcripto--prepare-job jobs))))
    (dolist (backend backends)
      (unless (transcripto-backend-usable-p backend)
        (user-error "Backend %s cannot run on this machine"
                    (transcripto-backend-name backend))))
    (unless (executable-find transcripto-ffmpeg-program)
      (user-error "%s is not on PATH" transcripto-ffmpeg-program))
    (when (seq-some #'transcripto--url-job-p jobs)
      (require 'transcripto-ytdlp)
      (unless (executable-find transcripto-ytdlp-program)
        (user-error "%s is not on PATH" transcripto-ytdlp-program)))
    (transcripto--check-output-clash jobs)
    (dolist (job jobs)
      (setf (transcripto-job-status job) 'queued)
      (when (and (eq (transcripto-job-after-action job) 'insert)
                 (not (transcripto-job-marker job)))
        (setf (transcripto-job-marker job) (point-marker))))
    (setq transcripto--queue (append transcripto--queue jobs))
    (transcripto-log-message "queued %d job%s" (length jobs)
                             (if (= 1 (length jobs)) "" "s"))
    (unless transcripto--current
      (transcripto--start-next))
    jobs))

;;;###autoload
(defun transcripto-cancel ()
  "Stop the running job and drop every queued one."
  (interactive)
  (let ((running transcripto--current)
        (jobs (delq nil (cons transcripto--current transcripto--queue)))
        (process transcripto--process))
    (setq transcripto--queue nil
          transcripto--current nil
          transcripto--process nil)
    (when (and process (process-live-p process))
      (delete-process process))
    (dolist (job jobs)
      (setf (transcripto-job-status job) 'cancelled))
    (when running
      (transcripto--delete-job-directory running))
    (if jobs
        (transcripto-log-message "cancelled %d job%s" (length jobs)
                                 (if (= 1 (length jobs)) "" "s"))
      (message "transcripto: nothing to cancel"))))

(defun transcripto-dry-run (jobs)
  "Log the commands JOBS would run and the files they would write; start nothing.
The paths shown stand in for the per-job directories a real run
creates.  The log buffer is shown at the end."
  (when (seq-some #'transcripto--url-job-p jobs)
    (require 'transcripto-ytdlp))
  (dolist (job jobs)
    (let* ((backend (transcripto--prepare-job job))
           (source (transcripto-job-source job))
           (path (plist-get source :path))
           (directory (transcripto-temp-directory))
           (wav (transcripto--wav-file job directory)))
      (transcripto-log-message "dry run: %s" (transcripto--job-label job))
      (if (transcripto--skip-job-p job)
          (transcripto--log-insert "  skipped: outputs exist\n")
        (when (transcripto--url-job-p job)
          (transcripto--log-insert
           (concat "  " (combine-and-quote-strings
                         (if (plist-get (transcripto-job-options job) :captions)
                             (transcripto--captions-command job directory)
                           (transcripto-ytdlp-download-command
                            (plist-get source :url) directory)))
                   "\n")))
        (when path
          (transcripto--log-insert
           (concat "  " (combine-and-quote-strings
                         (transcripto-normalize-command path wav))
                   "\n")))
        (transcripto--log-insert
         (concat "  " (combine-and-quote-strings
                       (funcall (transcripto-backend-command backend) job wav))
                 "\n"))
        (transcripto--log-insert
         (format "  writes %s\n"
                 (mapconcat (lambda (format) (transcripto-output-file job format))
                            (transcripto--job-formats job)
                            ", "))))))
  (transcripto-log))


;;;; After-actions

(defun transcripto--prose-output (job)
  "Return the txt or org file JOB wrote, or nil when it wrote neither."
  (let ((outputs (transcripto-job-outputs job)))
    (or (alist-get 'txt outputs) (alist-get 'org outputs))))

(defun transcripto--prose-text (job)
  "Return the transcript of JOB as text.
The txt or org file JOB wrote is used when there is one; otherwise the
segments of JOB are rendered as txt."
  (if-let* ((file (transcripto--prose-output job)))
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    (transcripto-render 'txt (transcripto-job-segments job) job)))

(defun transcripto--run-after-action (job)
  "Open, insert or copy the transcript of JOB as its after-action asks.
An error here is logged and leaves the status of JOB alone: the
transcript is written by then."
  (condition-case err
      (pcase (transcripto-job-after-action job)
        ('open
         (when-let* ((file (or (transcripto--prose-output job)
                               (cdar (transcripto-job-outputs job)))))
           (display-buffer (find-file-noselect file)
                           '(nil (inhibit-same-window . t)))))
        ('insert
         (let ((marker (transcripto-job-marker job)))
           (with-current-buffer (marker-buffer marker)
             (save-excursion
               (goto-char marker)
               (insert (transcripto--prose-text job))))
           (set-marker marker nil)))
        ('copy
         (kill-new (transcripto--prose-text job))
         (transcripto-log-message "copied the transcript of %s"
                                  (transcripto--job-label job))))
    (error (transcripto-log-message "after-action for %s failed: %s"
                                    (transcripto--job-label job)
                                    (error-message-string err)))))


;;;; Sources

(declare-function dired-get-marked-files "dired"
                  (&optional localp arg filter distinguish-one-marked error))

(defun transcripto--media-file-p (file)
  "Return non-nil when FILE has an extension in `transcripto-media-extensions'."
  (let ((extension (file-name-extension file)))
    (and extension (member (downcase extension) transcripto-media-extensions) t)))

(defun transcripto--url-p (string)
  "Return non-nil when STRING is a URL with a scheme and nothing else."
  (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*://[^ \t\n]+\\'" string))

(defun transcripto-job-for-file (path &rest slots)
  "Return a job transcribing the media file PATH, with the struct SLOTS applied."
  (apply #'transcripto-job-create
         :source (list :type 'file :path (expand-file-name path))
         slots))

(defun transcripto-job-for-url (url &rest slots)
  "Return a job transcribing the media at URL, with the struct SLOTS applied."
  (apply #'transcripto-job-create :source (list :type 'url :url url) slots))

(defun transcripto-jobs-for-targets (targets &rest slots)
  "Return one job per element of TARGETS, media files or URLs, with SLOTS applied."
  (mapcar (lambda (target)
            (apply (if (transcripto--url-p target)
                       #'transcripto-job-for-url
                     #'transcripto-job-for-file)
                   target slots))
          targets))

(defun transcripto-context-targets ()
  "Return the media files or URLs found in the current context, or nil.
In order: the marked media files in Dired, the media file the buffer
visits, a URL at point, a URL at the head of the kill ring."
  (or (and (derived-mode-p 'dired-mode)
           (seq-filter #'transcripto--media-file-p (dired-get-marked-files)))
      (and buffer-file-name
           (transcripto--media-file-p buffer-file-name)
           (list buffer-file-name))
      (when-let* ((url (thing-at-point 'url t))
                  ((transcripto--url-p url)))
        (list url))
      (when-let* ((text (ignore-errors (current-kill 0 t)))
                  (url (string-trim text))
                  ((transcripto--url-p url)))
        (list url))))

(defun transcripto-directory-media (directory &optional recursive)
  "Return the media files in DIRECTORY, in name order.
RECURSIVE non-nil descends into its subdirectories."
  (sort (seq-filter #'transcripto--media-file-p
                    (if recursive
                        (directory-files-recursively directory "")
                      (directory-files directory t)))
        #'string<))

(defun transcripto-read-urls ()
  "Return the URLs on the lines of the active region, or read them one by one.
Lines of the region that hold no URL are ignored; reading stops at an
empty answer."
  (if (use-region-p)
      (seq-filter #'transcripto--url-p
                  (split-string (buffer-substring-no-properties
                                 (region-beginning) (region-end))
                                "\n" t "[ \t]+"))
    (let ((urls nil)
          (url nil))
      (while (not (string-empty-p
                   (setq url (string-trim (read-string "URL (empty to finish): ")))))
        (unless (transcripto--url-p url)
          (user-error "Not a URL: %s" url))
        (push url urls))
      (nreverse urls))))

;;;###autoload
(defun transcripto (targets)
  "Transcribe TARGETS, media files or URLs, with the default settings.
Interactively, TARGETS come from `transcripto-context-targets': the
marked media files in Dired, the media file the buffer visits, a URL at
point or one at the head of the kill ring; failing all, a file is read
from the minibuffer."
  (interactive
   (list (or (transcripto-context-targets)
             (list (read-file-name "Transcribe media file: " nil nil t)))))
  (require 'transcripto-whisper-cpp)
  (transcripto-enqueue (transcripto-jobs-for-targets targets)))

;;;###autoload
(defun transcripto-directory (directory &optional recursive)
  "Transcribe the media files in DIRECTORY with the default settings.
RECURSIVE, the prefix argument interactively, descends into subdirectories."
  (interactive (list (read-directory-name "Transcribe media in: " nil nil t)
                     current-prefix-arg))
  (require 'transcripto-whisper-cpp)
  (let ((files (transcripto-directory-media directory recursive)))
    (unless files
      (user-error "No media files in %s" (abbreviate-file-name directory)))
    (transcripto-enqueue (transcripto-jobs-for-targets files))))

;;;###autoload
(defun transcripto-url (urls)
  "Transcribe the media at URLS with the default settings.
Interactively, an active region supplies one URL per line; otherwise
URLs are read one by one until an empty answer."
  (interactive (list (transcripto-read-urls)))
  (require 'transcripto-whisper-cpp)
  (unless urls (user-error "No URL given"))
  (transcripto-enqueue (transcripto-jobs-for-targets urls)))

(provide 'transcripto)
;;; transcripto.el ends here
