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
;; its log, the source resolvers and `transcripto-transcribe', the entry
;; point for scripts.  The menu and its queue panel, the human entry
;; points `transcripto', `transcripto-directory' and `transcripto-url',
;; live in transcripto-menu.el; backends and the yt-dlp transport in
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

(defcustom transcripto-url-output-directory "~/Downloads/"
  "Directory that receives the transcripts of URL sources.
It applies when neither the job nor `transcripto-output-directory' names
a directory, since a URL has no directory of its own."
  :type 'directory)

(defcustom transcripto-formats '(srt txt)
  "Output formats written for every job.
Each symbol must be a member of `transcripto-supported-formats'."
  :type '(set (const srt) (const vtt) (const txt) (const org)))

(defcustom transcripto-cue-width 42
  "Column at which subtitle cue text wraps.
Set to nil, or to a value below one, to leave cue text on a single line."
  :type '(choice (const :tag "No wrapping" nil) integer))

(defcustom transcripto-cues 'paragraph
  "What one subtitle cue holds in the srt and vtt outputs.
`segment' keeps the cues the backend produced, a few seconds each, the
shape a video upload wants.  `sentence' joins them at sentence ends and
`paragraph' groups the sentences by the pauses of
`transcripto-paragraph-gap-seconds', the shape reading next to the
video wants.  A job's `:cues' option overrides this."
  :type '(choice (const segment) (const sentence) (const paragraph)))

(defcustom transcripto-max-cue-seconds 30
  "Longest cue, in seconds, the `paragraph' unit of `transcripto-cues' makes.
Talk without pauses would otherwise land in one cue, so a paragraph
running longer is cut between sentences.  Nil sets no limit."
  :type '(choice (const :tag "No limit" nil) number))

(defcustom transcripto-language "auto"
  "Language code passed to the backend, or \"auto\" to detect it."
  :type 'string)

(defcustom transcripto-skip-silence t
  "Whether the backend leaves silent stretches out of the recognition.
Voice activity detection keeps the model from inventing text for
silence; a job with its own `:vad' option, even nil, is left alone."
  :type 'boolean)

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

(defvar transcripto-queue-update-hook nil
  "Normal hook run whenever the queue or the status of a job changes.
The queue panel refreshes itself from here.")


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
\(`:model', `:language', `:translate', `:vocabulary-file', `:prompt',
`:vad', `:offset', `:duration', `:max-len'), `:cues' for the subtitle
writers, and `:captions', `uploader' or `any', which lets a URL source
use the captions its site already has.  NAME is an
explicit output base name; nil derives one from the source.
AFTER-ACTION is nil, `open', `insert' or `copy'; MARKER is where an
insert lands, captured by `transcripto-enqueue'.  FORCE rewrites outputs
that exist already.  STATUS starts as `draft' in the queue, moves to
`queued' and `running', and ends as `done', `skipped' or `failed'; a
cancelled job goes back to `draft'.  WAV holds the normalized audio,
SEGMENTS the backend result, OUTPUTS an alist of (FORMAT . FILE)."
  source backend options formats destination name after-action marker force
  status wav segments outputs)

(defconst transcripto-finished-statuses '(done skipped failed)
  "Statuses of a job the queue is through with.")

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
  "[.!?…。．？！؟۔।][]\"'”’)»」』）]*\\'"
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

(defun transcripto--chunk-words (words max-chars)
  "Group WORDS into lines of at most MAX-CHARS columns, breaking between words.
A single word longer than MAX-CHARS stands on its own line."
  (let ((lines nil) (line nil) (width 0))
    (dolist (word words)
      (let ((word-width (string-width word)))
        (when (and line (< max-chars (+ width 1 word-width)))
          (push (nreverse line) lines)
          (setq line nil width 0))
        (push word line)
        (setq width (if (= width 0) word-width (+ width 1 word-width)))))
    (when line (push (nreverse line) lines))
    (nreverse lines)))

(defun transcripto-chunk-segments (segments max-chars)
  "Split every segment of SEGMENTS whose text is wider than MAX-CHARS columns.
The pieces break between words and share the time span of the original
in proportion to their character counts, so captions a site supplies
end up as cues no wider than the ones a backend cuts with `:max-len'.
A nil or non-positive MAX-CHARS returns SEGMENTS unchanged."
  (if (not (and max-chars (< 0 max-chars)))
      segments
    (let ((chunked nil))
      (dolist (segment segments)
        (let* ((text (string-trim (or (transcripto-segment-text segment) "")))
               (lines (transcripto--chunk-words (split-string text "[ \t\n\r]+" t) max-chars)))
          (if (< (length lines) 2)
              (push segment chunked)
            (let* ((pieces (mapcar (lambda (line) (string-join line " ")) lines))
                   (start (transcripto-segment-start-ms segment))
                   (span (- (transcripto-segment-end-ms segment) start))
                   (total (apply #'+ (mapcar #'length pieces)))
                   (shown 0)
                   (at start))
              (dolist (piece pieces)
                (setq shown (+ shown (length piece)))
                (let ((end (+ start (round (* span (/ (float shown) total))))))
                  (push (transcripto-segment-create :start-ms at :end-ms end :text piece) chunked)
                  (setq at end)))))))
      (nreverse chunked))))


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

(defun transcripto--paragraph-segment (paragraph)
  "Return the segments of PARAGRAPH as one, from the first start to the last end."
  (transcripto-segment-create
   :start-ms (transcripto-segment-start-ms (car paragraph))
   :end-ms (transcripto-segment-end-ms (car (last paragraph)))
   :text (transcripto--join-text (mapcar #'transcripto-segment-text paragraph))))

(defun transcripto--split-paragraph (sentences max-seconds)
  "Split SENTENCES into stretches no longer than MAX-SECONDS, between sentences.
A sentence longer than that on its own is kept whole; a nil MAX-SECONDS
keeps SENTENCES as one stretch."
  (if (null max-seconds)
      (list sentences)
    (let ((max-ms (round (* 1000 max-seconds)))
          (runs nil) (run nil) (start nil))
      (dolist (sentence sentences)
        (when (and run (< max-ms (- (transcripto-segment-end-ms sentence) start)))
          (push (nreverse run) runs)
          (setq run nil start nil))
        (unless start (setq start (transcripto-segment-start-ms sentence)))
        (push sentence run))
      (when run (push (nreverse run) runs))
      (nreverse runs))))

(defun transcripto-cue-segments (segments unit)
  "Return SEGMENTS as cues of UNIT: `segment', `sentence' or `paragraph'.
Blank segments are dropped; a merged cue runs from the start of its
first segment to the end of its last.  A paragraph cue is cut between
sentences once it would run longer than `transcripto-max-cue-seconds'."
  (pcase unit
    ('segment (seq-remove #'transcripto--blank-segment-p segments))
    ('sentence (transcripto-merge-segments segments))
    ('paragraph (mapcar #'transcripto--paragraph-segment
                        (seq-mapcat (lambda (paragraph)
                                      (transcripto--split-paragraph
                                       paragraph transcripto-max-cue-seconds))
                                    (transcripto-group-paragraphs
                                     (transcripto-merge-segments segments)))))
    (_ (error "Unknown cue unit: %S" unit))))

(defun transcripto--cue-segments (segments &optional job)
  "Return SEGMENTS as the cues JOB asks for, or `transcripto-cues' by default."
  (transcripto-cue-segments
   segments
   (or (and job (plist-get (transcripto-job-options job) :cues)) transcripto-cues)))

(defun transcripto--cue-text (segment)
  "Return the text of SEGMENT as cue lines wrapped at `transcripto-cue-width'."
  (transcripto--wrap-text (transcripto--join-text (list (transcripto-segment-text segment)))
                          transcripto-cue-width))

(defun transcripto--render-srt (segments &optional job)
  "Render SEGMENTS as a SubRip (srt) document with the cues JOB asks for."
  (let ((index 0))
    (mapconcat
     (lambda (segment)
       (setq index (1+ index))
       (format "%d\n%s --> %s\n%s\n"
               index
               (transcripto--format-timestamp (transcripto-segment-start-ms segment) ",")
               (transcripto--format-timestamp (transcripto-segment-end-ms segment) ",")
               (transcripto--cue-text segment)))
     (transcripto--cue-segments segments job)
     "\n")))

(defun transcripto--escape-vtt (text)
  "Return TEXT with `&', `<' and `>', markup in WebVTT, replaced by entities."
  (replace-regexp-in-string
   "[&<>]"
   (lambda (char) (cdr (assoc char '(("&" . "&amp;") ("<" . "&lt;") (">" . "&gt;")))))
   text))

(defun transcripto--render-vtt (segments &optional job)
  "Render SEGMENTS as a WebVTT document with the cues JOB asks for."
  (concat "WEBVTT\n\n"
          (mapconcat
           (lambda (segment)
             (format "%s --> %s\n%s\n"
                     (transcripto--format-timestamp (transcripto-segment-start-ms segment) ".")
                     (transcripto--format-timestamp (transcripto-segment-end-ms segment) ".")
                     (transcripto--escape-vtt (transcripto--cue-text segment))))
           (transcripto--cue-segments segments job)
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
        (format "[[%s][%s]]"
                ;; Org ends a link target at a bracket without a backslash.
                (replace-regexp-in-string "[][]" "\\\\\\&" (transcripto--url-at-seconds url seconds))
                clock)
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
cue unit of a subtitle file and the title and source of an Org
transcript."
  (pcase format
    ('srt (transcripto--render-srt segments job))
    ('vtt (transcripto--render-vtt segments job))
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

(defconst transcripto--name-bytes 240
  "Longest base name made from a title, in bytes.
File systems stop at 255, and the extension needs a share of them.")

(defun transcripto--sanitize-name (name)
  "Return NAME reduced to the characters and the length a file name can have."
  (let* ((clean (replace-regexp-in-string
                 "[[:cntrl:] /\\\\:*?\"<>|]+"
                 (lambda (run) (if (string-match-p "[ \t\n\r]" run) "-" ""))
                 name))
         (fits-p (lambda (length)
                   (<= (string-bytes (substring clean 0 length)) transcripto--name-bytes)))
         (short (substring clean 0 (seq-find fits-p (number-sequence (length clean) 0 -1))))
         (trimmed (string-trim short "-+" "-+")))
    (if (string-empty-p trimmed) "transcript" trimmed)))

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

(defun transcripto-job-output-name (job)
  "Return the output base name of JOB: its `name' slot, else one from its source."
  (or (transcripto-job-name job)
      (transcripto-source-name (transcripto-job-source job))))

(defun transcripto-resolve-destination (job)
  "Return the directory the outputs of JOB go to.
The destination of JOB wins over `transcripto-output-directory'.  With
neither, a file source gets its own directory and a URL source
`transcripto-url-output-directory', unless JOB only inserts or copies
its transcript; then the files go to the temporary directory."
  (or (transcripto-job-destination job)
      transcripto-output-directory
      (let ((source (transcripto-job-source job)))
        (cond ((memq (transcripto-job-after-action job) '(insert copy))
               (transcripto-temp-directory))
              ((eq (plist-get source :type) 'file)
               (file-name-directory (expand-file-name (plist-get source :path))))
              (t transcripto-url-output-directory)))))

(defun transcripto-output-file (job format)
  "Return the absolute file name for the FORMAT output of JOB.
The directory comes from `transcripto-resolve-destination'."
  (expand-file-name
   (format "%s.%s" (transcripto-job-output-name job) format)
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
  "Show the end of the transcripto log in another window without selecting it.
The window starts at the end so that it follows the next lines, wherever
point was left in the buffer before."
  (interactive)
  (let ((buffer (transcripto-log-buffer)))
    (when-let* ((window (display-buffer buffer '(nil (inhibit-same-window . t)))))
      (set-window-point window (with-current-buffer buffer (point-max))))))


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
                  (url directory &optional language mode))
(declare-function transcripto-ytdlp-parse-vtt "transcripto-ytdlp" (file))

(defvar transcripto--queue nil
  "Every job in processing order: drafts, queued, running and finished ones.")

(defvar transcripto--current nil
  "The job being worked on, or nil when the queue is idle.")

(defvar transcripto--process nil
  "The process the current job waits on, or nil between steps.")

(defun transcripto-busy-p ()
  "Return non-nil while a job is running."
  (and transcripto--current t))

(defun transcripto-jobs ()
  "Return every job in the queue, in processing order."
  transcripto--queue)

(defun transcripto-jobs-with-status (&rest statuses)
  "Return the queued jobs whose status is one of STATUSES, in order."
  (seq-filter (lambda (job) (memq (transcripto-job-status job) statuses))
              transcripto--queue))

(defun transcripto-drafts ()
  "Return the jobs waiting to be committed."
  (transcripto-jobs-with-status 'draft))

(defun transcripto-unfinished-jobs ()
  "Return the drafts, the queued jobs and the running one, in order."
  (transcripto-jobs-with-status 'draft 'queued 'running))

(defun transcripto--queue-changed ()
  "Tell `transcripto-queue-update-hook' that the queue or a status changed."
  (run-hooks 'transcripto-queue-update-hook))

(defun transcripto--set-status (job status)
  "Give JOB the STATUS and announce the change."
  (setf (transcripto-job-status job) status)
  (transcripto--queue-changed))

(defun transcripto-job-source-string (job)
  "Return the URL or the expanded file name of JOB."
  (let ((source (transcripto-job-source job)))
    (or (plist-get source :url) (plist-get source :path))))

(defun transcripto--find-job (source)
  "Return the queued job on the URL or file name SOURCE, or nil."
  (seq-find (lambda (job) (equal (transcripto-job-source-string job) source))
            transcripto--queue))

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
  (expand-file-name (concat (transcripto-job-output-name job) ".wav") directory))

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
wrap them; when it detects voice activity, `:vad' defaults to
`transcripto-skip-silence'.  An explicit option, even nil, is kept."
  (let* ((name (or (transcripto-job-backend job) transcripto-backend))
         (backend (or (transcripto-get-backend name)
                      (user-error "No transcription backend called %s" name))))
    (setf (transcripto-job-backend job) name)
    (when (and transcripto-cue-width
               (< 0 transcripto-cue-width)
               (transcripto-backend-supports-p backend 'max-len)
               (not (plist-member (transcripto-job-options job) :max-len)))
      (setf (transcripto-job-options job)
            (append (transcripto-job-options job) (list :max-len transcripto-cue-width))))
    (when (and transcripto-skip-silence
               (transcripto-backend-supports-p backend 'vad)
               (not (plist-member (transcripto-job-options job) :vad)))
      (setf (transcripto-job-options job)
            (append (transcripto-job-options job) (list :vad t))))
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
                      (concat (transcripto-job-output-name job) "." (file-name-extension file))
                      directory)))
        (make-directory directory t)
        (rename-file file target t)
        (transcripto-log-message "kept %s" (abbreviate-file-name target))
        target)
    file))

(defun transcripto--downloaded-files (job)
  "Return the files yt-dlp left in the directory of JOB."
  (directory-files (transcripto--job-directory job) t
                   directory-files-no-dot-files-regexp))

(defun transcripto--download (job)
  "Fetch the audio of the URL of JOB with yt-dlp, then normalize it.
The tagged lines yt-dlp prints put the file into the source as `:path'
and the media title as `:title'.  A download that leaves more than one
file behind came from a playlist and fails the job.  With the title
known, outputs that exist already end the job as skipped."
  (let ((url (plist-get (transcripto-job-source job) :url)))
    (transcripto-log-message "downloading %s" url)
    (transcripto--run-process
     job
     (transcripto-ytdlp-download-command url (transcripto--job-directory job))
     (lambda (process)
       (let ((file (or (transcripto--printed-value process "file")
                       (error "No file named by yt-dlp"))))
         (when (< 1 (length (transcripto--downloaded-files job)))
           (error "Playlist URLs are not supported yet"))
         (transcripto--adopt-title job process)
         (if (transcripto--skip-job-p job)
             (progn
               (transcripto-log-message "skipping %s: outputs exist" (transcripto--job-label job))
               (transcripto--finish-job job 'skipped))
           (setf (transcripto-job-source job)
                 (plist-put (copy-sequence (transcripto-job-source job))
                            :path (transcripto--keep-download job file)))
           (transcripto--normalize job)))))))

(defun transcripto--captions-command (job directory)
  "Return the yt-dlp argv that fetches the captions of JOB into DIRECTORY."
  (let ((options (transcripto-job-options job)))
    (transcripto-ytdlp-captions-command
     (plist-get (transcripto-job-source job) :url)
     directory
     (or (plist-get options :language) transcripto-language)
     (plist-get options :captions))))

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
             (setf (transcripto-job-segments job)
                   (transcripto-chunk-segments
                    (transcripto-ytdlp-parse-vtt vtt)
                    (plist-get (transcripto-job-options job) :max-len)))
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
        (setf (transcripto-job-wav job)
              (transcripto--wav-file job (transcripto--make-job-directory)))
        (transcripto--set-status job 'running)
        (if (transcripto--url-job-p job)
            (transcripto--fetch job)
          (transcripto--normalize job)))
    (error (transcripto--fail-job job (error-message-string err)))))

(defun transcripto--start-next ()
  "Run queued jobs until one waits on a process or none is left.
Nothing happens while a process is running."
  (unless transcripto--process
    (setq transcripto--current nil)
    (let ((job nil))
      (while (and (not transcripto--current)
                  (setq job (car (transcripto-jobs-with-status 'queued))))
        (setq transcripto--current job)
        (transcripto--run-job job)
        (unless transcripto--process
          (setq transcripto--current nil))))
    (transcripto--queue-changed)))

(defun transcripto--stop-worker ()
  "Kill the running process, if any, and drop the working files of its job."
  (let ((running transcripto--current)
        (process transcripto--process))
    (setq transcripto--current nil
          transcripto--process nil)
    (when (and process (process-live-p process))
      (delete-process process))
    (when running
      (transcripto--delete-job-directory running))
    running))

(defun transcripto--run-after-job-hook (job)
  "Run `transcripto-after-job-functions' with JOB, logging any error."
  (condition-case err
      (run-hook-with-args 'transcripto-after-job-functions job)
    (error (transcripto-log-message "after-job hook failed for %s: %s"
                                    (transcripto--job-label job)
                                    (error-message-string err)))))

(defun transcripto--fail-job (job reason)
  "Mark JOB failed for REASON, log it, clean up and run the after-job hook."
  (transcripto--set-status job 'failed)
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
    (transcripto--set-status job status)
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

(defun transcripto--check-formats (jobs)
  "Refuse an unknown format among JOBS with a `user-error' and drop repeats.
The menu's format reader takes free text, so a typo would otherwise
fail the job at write time, and a repeated format would make the clash
check see one job writing the same file twice."
  (dolist (job jobs)
    (dolist (format (transcripto--job-formats job))
      (unless (memq format transcripto-supported-formats)
        (user-error "Unknown format %s for %s, use %s"
                    format (transcripto--job-label job)
                    (mapconcat #'symbol-name transcripto-supported-formats ", "))))
    (when-let* ((formats (transcripto-job-formats job)))
      (setf (transcripto-job-formats job) (delete-dups (copy-sequence formats))))))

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

(defun transcripto-playlist-url-p (url)
  "Return non-nil when URL names a YouTube playlist rather than one video."
  (and (string-match-p "youtube\\.com/" url)
       (or (string-match-p "/playlist\\(?:[?#]\\|\\'\\)" url)
           (and (string-match-p "[?&]list=" url)
                (not (string-match-p "[?&]v=" url))))
       t))

(defun transcripto-enqueue (jobs)
  "Queue JOBS and start working through them unless a job is running already.
Every job gets its backend resolved and its option defaults filled in
by `transcripto--prepare-job'; a job that inserts its transcript
remembers point in the current buffer.  A backend that cannot run, a
missing ffmpeg or yt-dlp, a playlist URL, an unknown format, and two
jobs writing the same file, among JOBS or against the jobs already
waiting, are refused with a `user-error' before anything is queued.
Finished jobs leave the queue here; a draft among JOBS keeps its place,
any other job is appended.  The log is shown in another window, so a
run started from anywhere can be watched.  Return JOBS."
  (let ((backends (delete-dups (mapcar #'transcripto--prepare-job jobs))))
    (dolist (backend backends)
      (unless (transcripto-backend-usable-p backend)
        (user-error "Backend %s cannot run on this machine"
                    (transcripto-backend-name backend))))
    (unless (executable-find transcripto-ffmpeg-program)
      (user-error "%s is not on PATH" transcripto-ffmpeg-program))
    (transcripto--check-formats jobs)
    (when (seq-some #'transcripto--url-job-p jobs)
      (require 'transcripto-ytdlp)
      (unless (executable-find transcripto-ytdlp-program)
        (user-error "%s is not on PATH" transcripto-ytdlp-program))
      (dolist (job jobs)
        (when (and (transcripto--url-job-p job)
                   (transcripto-playlist-url-p (transcripto-job-source-string job)))
          (user-error "Playlist URLs are not supported yet: %s"
                      (transcripto-job-source-string job)))))
    (transcripto--check-output-clash
     (append (seq-difference (transcripto-jobs-with-status 'queued 'running) jobs) jobs))
    (setq transcripto--queue
          (seq-remove (lambda (job) (memq (transcripto-job-status job) transcripto-finished-statuses))
                      transcripto--queue))
    (dolist (job jobs)
      (setf (transcripto-job-status job) 'queued)
      (when (and (eq (transcripto-job-after-action job) 'insert)
                 (not (transcripto-job-marker job)))
        (setf (transcripto-job-marker job) (point-marker)))
      (unless (memq job transcripto--queue)
        (setq transcripto--queue (append transcripto--queue (list job)))))
    (transcripto-log-message "queued %d job%s" (length jobs)
                             (if (= 1 (length jobs)) "" "s"))
    (transcripto-log)
    (if transcripto--current
        (transcripto--queue-changed)
      (transcripto--start-next))
    jobs))

(defun transcripto-add-drafts (sources &rest slots)
  "Add SOURCES to the queue as drafts and return the jobs that were added.
SOURCES are file names, directories or URLs; `transcripto-expand-sources'
turns them into files and URLs.  A source the queue already holds
unfinished is not added again; a finished job on the same source makes
way for the new draft.  SLOTS go to `transcripto-job-for-source'."
  (let ((added nil))
    (dolist (source (transcripto-expand-sources sources))
      (let ((known (transcripto--find-job source)))
        (unless (and known (not (memq (transcripto-job-status known)
                                      transcripto-finished-statuses)))
          (when known
            (setq transcripto--queue (delq known transcripto--queue)))
          (let ((job (apply #'transcripto-job-for-source source slots)))
            (setf (transcripto-job-status job) 'draft)
            (setq transcripto--queue (append transcripto--queue (list job)))
            (push job added)))))
    (transcripto--queue-changed)
    (nreverse added)))

(defun transcripto-replace-queue (jobs)
  "Make JOBS the whole queue, in that order.
A running job left out of JOBS is cancelled and the worker moves on to
the next queued job."
  (let ((running transcripto--current))
    (when (and running (not (memq running jobs)))
      (transcripto--stop-worker)
      (setf (transcripto-job-status running) 'draft)
      (transcripto-log-message "cancelled %s" (transcripto--job-label running)))
    (setq transcripto--queue jobs)
    (if transcripto--current
        (transcripto--queue-changed)
      (transcripto--start-next))))

;;;###autoload
(defun transcripto-cancel ()
  "Stop the running job and turn it and every queued job back into a draft."
  (interactive)
  (let ((jobs (transcripto-jobs-with-status 'running 'queued)))
    (transcripto--stop-worker)
    (dolist (job jobs)
      (setf (transcripto-job-status job) 'draft))
    (if jobs
        (transcripto-log-message "cancelled %d job%s" (length jobs)
                                 (if (= 1 (length jobs)) "" "s"))
      (message "transcripto: nothing to cancel"))
    (transcripto--queue-changed)))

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
        (let ((coding-system-for-read 'utf-8-unix))
          (insert-file-contents file))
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

(defun transcripto-source-kind (source)
  "Return `url', `directory' or `file' for the string SOURCE."
  (cond ((transcripto--url-p source) 'url)
        ((or (directory-name-p source) (file-directory-p source)) 'directory)
        (t 'file)))

(defun transcripto-job-for-file (path &rest slots)
  "Return a job transcribing the media file PATH, with the struct SLOTS applied."
  (apply #'transcripto-job-create
         :source (list :type 'file :path (expand-file-name path))
         slots))

(defun transcripto-job-for-url (url &rest slots)
  "Return a job transcribing the media at URL, with the struct SLOTS applied."
  (apply #'transcripto-job-create :source (list :type 'url :url url) slots))

(defun transcripto-job-for-source (source &rest slots)
  "Return a job on SOURCE, a media file or a URL, with the struct SLOTS applied."
  (apply (if (transcripto--url-p source)
             #'transcripto-job-for-url
           #'transcripto-job-for-file)
         source slots))

(defun transcripto-jobs-for-sources (sources &rest slots)
  "Return one job per element of SOURCES, media files or URLs, with SLOTS applied."
  (mapcar (lambda (source) (apply #'transcripto-job-for-source source slots)) sources))

(defun transcripto-directory-media (directory &optional recursive)
  "Return the media files in DIRECTORY, in name order.
RECURSIVE non-nil descends into its subdirectories, except those that
cannot be read."
  (sort (seq-filter #'transcripto--media-file-p
                    (if recursive
                        (directory-files-recursively directory "" nil t)
                      (seq-remove #'file-directory-p (directory-files directory t))))
        #'string<))

(defun transcripto-expand-sources (sources)
  "Return the files and URLs SOURCES stand for, without duplicates.
A URL stands for itself, a file for its expanded name, a directory for
its media files, found recursively; a directory without any is reported
in the echo area."
  (let ((expanded nil))
    (dolist (source sources)
      (dolist (item (pcase (transcripto-source-kind source)
                      ('url (list source))
                      ('directory
                       (or (transcripto-directory-media (expand-file-name source) t)
                           (ignore (message "transcripto: no media files in %s"
                                            (abbreviate-file-name source)))))
                      (_ (list (expand-file-name source)))))
        (unless (member item expanded)
          (push item expanded))))
    (nreverse expanded)))

(defun transcripto--region-sources ()
  "Return the lines of the active region that are URLs, files or directories."
  (seq-filter (lambda (line)
                (or (transcripto--url-p line)
                    (file-exists-p (expand-file-name line))))
              (split-string (buffer-substring-no-properties (region-beginning) (region-end))
                            "\n" t "[ \t]+")))

(defun transcripto-context-sources ()
  "Return the sources found in the current context, or nil; first match wins.
In order: the marked media files and directories in Dired, the media
file the buffer visits, the lines of the active region that are URLs,
files or directories, a URL at point, a URL at the head of the kill
ring.  Directories come back as they are; `transcripto-expand-sources'
turns them into files."
  (or (and (derived-mode-p 'dired-mode)
           (seq-filter (lambda (file)
                         (or (file-directory-p file) (transcripto--media-file-p file)))
                       (dired-get-marked-files)))
      (and buffer-file-name
           (transcripto--media-file-p buffer-file-name)
           (list buffer-file-name))
      (and (use-region-p) (transcripto--region-sources))
      (when-let* ((url (thing-at-point 'url t))
                  ((transcripto--url-p url)))
        (list url))
      (when-let* ((text (ignore-errors (current-kill 0 t)))
                  (url (string-trim text))
                  ((transcripto--url-p url)))
        (list url))))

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

(defun transcripto-transcribe (sources &rest slots)
  "Queue SOURCES, media files, directories or URLs, and start the worker.
SLOTS are `transcripto-job' slots applied to every job (`:formats',
`:destination', `:after-action', `:force', `:options', `:backend',
`:name'); unset ones take the defaults.  This is the entry point for
scripts, so unlike the menu it opens no transcript unless
`:after-action' asks for it; `transcripto' opens the menu instead.
Return the jobs."
  (require 'transcripto-whisper-cpp)
  (transcripto-enqueue
   (apply #'transcripto-jobs-for-sources (transcripto-expand-sources sources) slots)))

(provide 'transcripto)
;;; transcripto.el ends here
