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
;; This file holds the parts that depend on neither a backend nor a
;; transport: customization, the data model, the backend registry,
;; segment merging, the writers, and output file naming.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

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
Directory scans and buffer detection use this list."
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
  "Whether to keep audio downloaded for URL sources after a job finishes."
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
  "Functions run with the `transcripto-job' struct after a job finishes."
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
`:duration', `:max-len').  WAV holds the normalized audio, SEGMENTS the
backend result, OUTPUTS an alist of (FORMAT . FILE)."
  source backend options formats destination status wav segments outputs)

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

(defun transcripto--source-directory (source)
  "Return the directory a transcript of SOURCE defaults to."
  (if (eq (plist-get source :type) 'file)
      (file-name-directory (expand-file-name (plist-get source :path)))
    default-directory))

(defun transcripto-output-file (job format)
  "Return the absolute file name for the FORMAT output of JOB.
The destination of JOB wins over `transcripto-output-directory', which
wins over the directory of the source."
  (let* ((source (transcripto-job-source job))
         (directory (or (transcripto-job-destination job)
                        transcripto-output-directory
                        (transcripto--source-directory source))))
    (expand-file-name (format "%s.%s" (transcripto-source-name source) format)
                      (expand-file-name directory))))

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

(provide 'transcripto)
;;; transcripto.el ends here
