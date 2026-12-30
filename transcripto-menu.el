;;; transcripto-menu.el --- The transcripto menu and queue panel -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: September 05, 2026
;; Version: 0.1.0
;; Keywords: multimedia tools
;; URL: https://github.com/agzam/transcripto.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; `transcripto' is the human entry point: a transient menu that shows
;; the one queue on top, the recognition options and the output
;; defaults, and commits the drafts on RET.  `e' opens the queue panel,
;; an editable buffer with one item per line, whose C-c C-c brings the
;; menu back.  `M' opens the models menu.  `transcripto-directory' and
;; `transcripto-url' prompt for sources and open the same menu.  Scripts
;; use `transcripto-transcribe' from transcripto.el instead.

;;; Code:

(require 'transient)
(require 'transcripto)
(require 'transcripto-whisper-cpp)


;;;; Menu state

(defun transcripto-menu--args ()
  "Return the current argument strings, during setup or later."
  (cond ((and transient--prefix (slot-boundp transient--prefix 'value))
         (oref transient--prefix value))
        (transient--suffixes (transient-get-value))
        (t (transient-args 'transcripto))))

(defun transcripto-menu--model ()
  "Return the model the menu currently names."
  (or (transient-arg-value "--model=" (transcripto-menu--args))
      transcripto-whisper-cpp-default-model))

(defun transcripto-menu--no-translate-p ()
  "Return non-nil when the current model cannot translate.
English-only models have nothing to translate and the turbo model was
tuned without translation data."
  (and (string-match-p "\\.en\\'\\|turbo" (transcripto-menu--model)) t))

(defun transcripto-menu--has-kind-p (kind)
  "Return non-nil when a draft's source is of KIND, `url' or `file'."
  (seq-some (lambda (job) (eq (plist-get (transcripto-job-source job) :type) kind))
            (transcripto-drafts)))

(defun transcripto-menu--origin-read-only-p ()
  "Return non-nil when the buffer the menu was opened from cannot take an insert."
  (with-current-buffer (if (buffer-live-p transient--original-buffer)
                           transient--original-buffer
                         (current-buffer))
    (or buffer-read-only (derived-mode-p 'dired-mode 'special-mode))))

(defun transcripto-menu--missing-models ()
  "Return the model files the run needs and the disk lacks, one string each.
The current model's file and, with skip silence on, the VAD model."
  (let ((model (transcripto-menu--model)))
    (delq nil
          (list
           (unless (file-exists-p (transcripto-whisper-cpp-model-file model))
             (format "model %s is not downloaded" model))
           (when (and (member "--vad" (transcripto-menu--args))
                      (not (file-exists-p (transcripto-whisper-cpp-vad-model-file))))
             "the VAD model for skip silence is not downloaded")))))

(defun transcripto-menu--model-missing-p ()
  "Return non-nil when a model file is missing; RET opens the models menu then."
  (and (transcripto-menu--missing-models) t))

(defun transcripto-menu-problems ()
  "Return the obstacles to transcribing, one string each, or nil.
Checked: whisper-cli and ffmpeg on PATH, yt-dlp when a URL is drafted,
at least one format on, the model file of the current model, the VAD
model when skip silence is on."
  (delq nil
        (append
         (list
          (unless (executable-find transcripto-whisper-cpp-program)
            (format "%s is not on PATH" transcripto-whisper-cpp-program))
          (unless (executable-find transcripto-ffmpeg-program)
            (format "%s is not on PATH" transcripto-ffmpeg-program))
          (when (and (transcripto-menu--has-kind-p 'url)
                     (not (executable-find transcripto-ytdlp-program)))
            (format "%s is not on PATH, URL sources need it" transcripto-ytdlp-program))
          (unless (transcripto-menu--formats (transcripto-menu--args))
            "no output format is on: press s, v, t or o"))
         (mapcar (lambda (missing) (concat missing ": press RET or M"))
                 (transcripto-menu--missing-models)))))

(defun transcripto-menu--plural (count singular)
  "Return COUNT with SINGULAR, pluralized by an s."
  (format "%d %s%s" count singular (if (= count 1) "" "s")))

(defun transcripto-menu--draft-count-label ()
  "Return what RET would commit, such as \"2 files and 1 URL\", or nil."
  (let ((files 0) (urls 0))
    (dolist (job (transcripto-drafts))
      (if (transcripto--url-job-p job) (cl-incf urls) (cl-incf files)))
    (cond ((and (= files 0) (= urls 0)) nil)
          ((= urls 0) (transcripto-menu--plural files "file"))
          ((= files 0) (transcripto-menu--plural urls "URL"))
          (t (format "%s and %s"
                     (transcripto-menu--plural files "file")
                     (transcripto-menu--plural urls "URL"))))))


;;;; Header

(defun transcripto-menu--display-source (job)
  "Return the source of JOB the way the menu and the panel show it."
  (if (transcripto--url-job-p job)
      (transcripto-job-source-string job)
    (abbreviate-file-name (transcripto-job-source-string job))))

(defun transcripto-menu--queue-line ()
  "Return the queue line: up to three unfinished items quoted, or their count."
  (let* ((jobs (transcripto-unfinished-jobs))
         (count (length jobs)))
    (concat (propertize "Queue:" 'face 'transient-heading) " "
            (cond ((= count 0)
                   (propertize "empty, press e to add sources" 'face 'transient-inactive-value))
                  ((<= count 3)
                   (mapconcat (lambda (job) (format "%S" (transcripto-menu--display-source job)))
                              jobs " "))
                  (t (format "%d items" count))))))

(defun transcripto-menu--busy-line ()
  "Return the line naming the running item and the waiting count, or nil."
  (and-let* ((running (car (transcripto-jobs-with-status 'running))))
    (format "transcribing %S, %d waiting"
            (transcripto-menu--display-source running)
            (length (transcripto-jobs-with-status 'queued)))))

(defun transcripto-menu--header-lines (_children)
  "Return the header: the queue line at column 0, then the worker and the problems.
A group with no children is not shown, so the queue line is a child."
  (transient-parse-suffixes
   'transcripto
   (cons (list :info* (transcripto-menu--queue-line) :format "%d")
         (mapcar (lambda (line) (list :info* line))
                 (append
                  (and-let* ((line (transcripto-menu--busy-line)))
                    (list (propertize line 'face 'warning)))
                  (mapcar (lambda (problem) (propertize (concat "! " problem) 'face 'error))
                          (transcripto-menu-problems)))))))


;;;; Labels

(defun transcripto-menu--label (label value &optional default)
  "Render LABEL with VALUE, or with DEFAULT greyed when VALUE is nil."
  (concat label ": "
          (if value
              (propertize value 'face 'transient-value)
            (propertize (or default "none") 'face 'transient-inactive-value))))

(defun transcripto-menu--tail (string width)
  "Return the last WIDTH columns of STRING behind an ellipsis when it is longer.
A file name is told apart by its end, not its start."
  (if (<= (string-width string) width)
      string
    (concat "…" (truncate-string-to-width string (string-width string)
                                          (- (string-width string) (1- width))))))

(defun transcripto-menu--switch-label (obj label)
  "Render the switch LABEL of OBJ, lit when it is on."
  (if (oref obj value) (propertize label 'face 'transient-value) label))

(defun transcripto-menu--choice-value (obj)
  "Return the chosen value of a `transient-switches' OBJ, without the argument."
  (and-let* ((value (oref obj value)))
    (if-let* ((at (string-search "=" value)))
        (substring value (1+ at))
      value)))


;;;; Infixes

(transient-define-infix transcripto-menu--model-infix ()
  :class 'transient-option
  :key "-m" :argument "--model="
  :prompt "Model: "
  :choices (lambda ()
             (delete-dups (append (transcripto-whisper-cpp-models)
                                  (copy-sequence transcripto-whisper-cpp-model-catalog))))
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label "model" (oref obj value)
                                          transcripto-whisper-cpp-default-model)))

(transient-define-infix transcripto-menu--language ()
  :class 'transient-option
  :key "-l" :argument "--language="
  :prompt "Language (auto or a code): "
  :choices '("auto" "en" "de" "es" "fr" "it" "ja" "pt" "ru" "zh")
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label "language" (oref obj value) transcripto-language)))

(transient-define-infix transcripto-menu--translate ()
  :class 'transient-switch
  :key "-t" :argument "--translate"
  :format " %k %d"
  :inapt-if #'transcripto-menu--no-translate-p
  :description (lambda (obj)
                 (transcripto-menu--switch-label
                  obj (let ((model (transcripto-menu--model)))
                        (cond ((string-suffix-p ".en" model)
                               "translate to English (English-only model)")
                              ((string-match-p "turbo" model)
                               "translate to English (turbo cannot)")
                              (t "translate to English"))))))

(transient-define-infix transcripto-menu--vocabulary ()
  :class 'transient-option
  :key "-p" :argument "--vocabulary="
  :prompt "File with names and jargon whisper should spell right: "
  :reader #'transient-read-existing-file
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label
                  "vocabulary"
                  (and-let* ((value (oref obj value)))
                    (transcripto-menu--tail (abbreviate-file-name value) 32)))))

(transient-define-infix transcripto-menu--skip-silence ()
  :class 'transient-switch
  :key "-s" :argument "--vad"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "skip silence")))

(transient-define-infix transcripto-menu--cues ()
  :class 'transient-switches
  :key "-c"
  :argument-format "--cues=%s"
  :argument-regexp "\\`\\(--cues=\\(?:segment\\|sentence\\|paragraph\\)\\)\\'"
  :choices '("segment" "sentence" "paragraph")
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label "cues" (transcripto-menu--choice-value obj)
                                          (symbol-name transcripto-cues))))

;; One switch per format, on a row of their own: the state of all four
;; stays visible and one key toggles one of them.
(transient-define-infix transcripto-menu--srt ()
  :class 'transient-switch
  :key "s" :argument "--srt"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "srt")))

(transient-define-infix transcripto-menu--vtt ()
  :class 'transient-switch
  :key "v" :argument "--vtt"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "vtt")))

(transient-define-infix transcripto-menu--txt ()
  :class 'transient-switch
  :key "t" :argument "--txt"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "txt")))

(transient-define-infix transcripto-menu--org ()
  :class 'transient-switch
  :key "o" :argument "--org"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "org")))

(defun transcripto-menu--formats (args)
  "Return the formats switched on in the menu ARGS, in the writers' order."
  (seq-filter (lambda (format) (member (concat "--" (symbol-name format)) args))
              transcripto-supported-formats))

(defun transcripto-menu--output-default ()
  "Return where outputs go when -o is unset, for the current drafts."
  (let ((files (transcripto-menu--has-kind-p 'file))
        (urls (transcripto-menu--has-kind-p 'url))
        (url-directory (abbreviate-file-name transcripto-url-output-directory)))
    (cond (transcripto-output-directory (abbreviate-file-name transcripto-output-directory))
          ((and files urls) (format "next to each file, URLs to %s" url-directory))
          (urls url-directory)
          (t "next to each file"))))

(transient-define-infix transcripto-menu--output ()
  :class 'transient-option
  :key "-o" :argument "--output="
  :prompt "Write transcripts to: "
  :reader #'transient-read-existing-directory
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label
                  "write to"
                  (and-let* ((value (oref obj value))) (abbreviate-file-name value))
                  (transcripto-menu--output-default))))

(defclass transcripto-menu-after (transient-switches) ()
  "The after-action choices, without insert when the origin buffer cannot take it.")

(cl-defmethod transient-infix-read ((obj transcripto-menu-after))
  "Cycle through the after-actions of OBJ, skipping insert in a read-only origin."
  (let* ((choices (mapcar (apply-partially #'format (oref obj argument-format))
                          (if (transcripto-menu--origin-read-only-p)
                              (remove "insert" (oref obj choices))
                            (oref obj choices))))
         (value (oref obj value)))
    (if value
        (cadr (member value choices))
      (car choices))))

(transient-define-infix transcripto-menu--after ()
  :class 'transcripto-menu-after
  :key "-a"
  :argument-format "--after=%s"
  ;; group 1 must be the whole argument: transient re-reads every infix
  ;; from it after each key, and the reader compares against the
  ;; formatted choices
  :argument-regexp "\\`\\(--after=\\(?:open\\|insert\\|copy\\|nothing\\)\\)\\'"
  :choices '("open" "insert" "copy" "nothing")
  :format " %k %d"
  :description (lambda (obj)
                 (transcripto-menu--label "afterwards"
                                          (transcripto-menu--choice-value obj) "open")))

(transient-define-infix transcripto-menu--overwrite ()
  :class 'transient-switch
  :key "-F" :argument "--overwrite"
  :format " %k %d"
  :description (lambda (obj) (transcripto-menu--switch-label obj "overwrite existing")))

(defun transcripto-menu--captions-text (choice)
  "Return what the site captions CHOICE does, for the label.
Captions the site has spare the download and the recognition; the
auto-generated ones carry no punctuation or casing."
  (pcase choice
    ("uploader" "the uploader's, if any")
    ("any" "any, even auto-generated")
    ("off" "ignored, always transcribe")))

(transient-define-infix transcripto-menu--captions ()
  :class 'transient-switches
  :key "-e"
  :argument-format "--captions=%s"
  :argument-regexp "\\`\\(--captions=\\(?:off\\|uploader\\|any\\)\\)\\'"
  :choices '("off" "uploader" "any")
  :format " %k %d"
  :inapt-if (lambda () (not (transcripto-menu--has-kind-p 'url)))
  :description (lambda (obj)
                 (transcripto-menu--label
                  "site captions"
                  (and-let* ((choice (transcripto-menu--choice-value obj)))
                    (transcripto-menu--captions-text choice))
                  (transcripto-menu--captions-text "uploader"))))


;;;; From the menu to jobs

(defun transcripto-menu--choice (argument args)
  "Return the choice of the `transient-switches' ARGUMENT in ARGS, or nil."
  (and-let* ((value (seq-find (lambda (arg) (and (stringp arg) (string-prefix-p argument arg)))
                              args)))
    (substring value (length argument))))

(defun transcripto-menu--options (args)
  "Return the options plist the menu ARGS stand for, without the unset ones.
`:vad' is always there, on or off: a switch has no unset state, and the
queue would fill in `transcripto-skip-silence' for a missing key."
  (let ((options nil))
    (pcase-dolist (`(,key . ,value)
                   (list (cons :model (transient-arg-value "--model=" args))
                         (cons :language (transient-arg-value "--language=" args))
                         (cons :translate (and (transient-arg-value "--translate" args) t))
                         (cons :vocabulary-file (transient-arg-value "--vocabulary=" args))
                         (cons :vad (and (transient-arg-value "--vad" args) t))
                         (cons :cues (and-let* ((unit (transcripto-menu--choice "--cues=" args)))
                                       (intern unit)))
                         (cons :captions (pcase (transcripto-menu--choice "--captions=" args)
                                           ("off" nil)
                                           ("any" 'any)
                                           (_ 'uploader)))))
      (when (or value (eq key :vad))
        (setq options (append options (list key value)))))
    options))

(defun transcripto-menu-apply (job args)
  "Fill the slots of JOB from the menu ARGS and return JOB.
The options, the destination, the after-action and the force flag come
from ARGS; the formats only when JOB has none of its own.  The
transcript opens when ARGS name no after-action."
  (let ((after (transcripto-menu--choice "--after=" args)))
    (setf (transcripto-job-options job) (transcripto-menu--options args))
    (unless (transcripto-job-formats job)
      (setf (transcripto-job-formats job) (transcripto-menu--formats args)))
    (setf (transcripto-job-destination job) (transient-arg-value "--output=" args))
    (setf (transcripto-job-after-action job)
          (cond ((equal after "nothing") nil)
                (after (intern after))
                (t 'open)))
    (setf (transcripto-job-force job) (and (transient-arg-value "--overwrite" args) t))
    job))

(defun transcripto-menu--origin-buffer ()
  "Return the buffer the menu was opened from, or the current one."
  (if (buffer-live-p transient--original-buffer)
      transient--original-buffer
    (current-buffer)))


;;;; Actions

(defun transcripto-menu-transcribe ()
  "Commit every draft with the options in effect and start the worker if idle."
  (interactive)
  (let ((args (transient-args 'transcripto))
        (drafts (transcripto-drafts)))
    (dolist (job drafts)
      (transcripto-menu-apply job args))
    (with-current-buffer (transcripto-menu--origin-buffer)
      (transcripto-enqueue drafts))))

(defun transcripto-menu-dry-run ()
  "Log the commands every draft would run, with the options in effect."
  (interactive)
  (let ((args (transient-args 'transcripto)))
    (transcripto-dry-run
     (mapcar (lambda (job) (transcripto-menu-apply job args)) (transcripto-drafts)))))

(defun transcripto-menu-edit-queue ()
  "Open the queue panel, from which submit and abort return to the suspended menu."
  (interactive)
  (transcripto-queue (mapcar #'symbol-name (transcripto-menu--formats (transient-args 'transcripto)))))

(defun transcripto-menu--transcribe-inapt-p ()
  "Return non-nil when RET has nothing to commit or a program is missing.
A missing model is not checked here: RET opens the models menu then."
  (or (null (transcripto-drafts)) (transcripto-menu-problems)))

(defun transcripto-menu--transcribe-label ()
  "Return the RET label, naming what it would commit."
  (if-let* ((label (transcripto-menu--draft-count-label)))
      (concat "transcribe " label)
    "transcribe"))

;; The suffixes on RET and on the <return> event are chosen when the menu
;; is set up or refreshed: a suffix excluded through :if stays in the
;; keymap as an inactive binding, so the choice is made before parsing.
(defun transcripto-menu--return-spec (key)
  "Return the suffix spec on KEY: commit the drafts, or the models menu.
While a model file is missing the models menu is the only useful step."
  (if (transcripto-menu--model-missing-p)
      (list key "models" 'transcripto-models)
    (list key 'transcripto-menu-transcribe
          :description 'transcripto-menu--transcribe-label
          :inapt-if 'transcripto-menu--transcribe-inapt-p)))

(defun transcripto-menu--actions (_children)
  "Return the action row, RET first."
  (transient-parse-suffixes
   'transcripto
   (cons (transcripto-menu--return-spec "RET")
         '(("e" "queue" transcripto-menu-edit-queue :transient transient--do-suspend)
           ("n" "dry run" transcripto-menu-dry-run
            :inapt-if (lambda () (null (transcripto-drafts))))
           ("l" "log" transcripto-log :transient t)
           ("K" "cancel queue" transcripto-cancel :transient t
            :inapt-if (lambda () (not (transcripto-busy-p))))
           ("M" "models" transcripto-models)))))

(defun transcripto-menu--return-event (_children)
  "Return the hidden suffix on the <return> event, the same as RET.
The Return key arrives as that event, which Emacs turns into RET only
while no active map binds <return> itself; evil's Dired map does."
  (transient-parse-suffixes 'transcripto (list (transcripto-menu--return-spec "<return>"))))


;;;; Models menu

(defconst transcripto-menu--model-sizes
  '(("tiny" . "75 MB") ("tiny.en" . "75 MB") ("base" . "142 MB") ("base.en" . "142 MB")
    ("small" . "466 MB") ("small.en" . "466 MB") ("medium" . "1.5 GB") ("medium.en" . "1.5 GB")
    ("large-v3" . "2.9 GB") ("large-v3-turbo" . "1.5 GB"))
  "Approximate download sizes of the catalog models.")

(defun transcripto-menu--model-lines (_children)
  "Return one info line per catalog model plus the VAD model."
  (let ((on-disk (transcripto-whisper-cpp-models))
        (default transcripto-whisper-cpp-default-model)
        (state (lambda (present)
                 (if present
                     (propertize "on disk" 'face 'transient-value)
                   (propertize "not downloaded" 'face 'transient-inactive-value)))))
    (transient-parse-suffixes
     'transcripto-models
     (append
      (mapcar (lambda (name)
                (list :info*
                      (format "%-16s %7s  %s%s" name
                              (alist-get name transcripto-menu--model-sizes "" nil #'equal)
                              (funcall state (member name on-disk))
                              (if (equal name default) "  (default)" ""))))
              transcripto-whisper-cpp-model-catalog)
      (list (list :info*
                  (format "%-16s %7s  %s" "VAD (silero)" "885 KB"
                          (funcall state (file-exists-p (transcripto-whisper-cpp-vad-model-file))))))))))

(defun transcripto-menu-set-default-model (name)
  "Make NAME, a model on disk, the default model for this session."
  (interactive
   (list (completing-read "Default model: " (transcripto-whisper-cpp-models) nil t)))
  (setq transcripto-whisper-cpp-default-model name)
  (message "transcripto: default model is %s for this session; customize %s to keep it"
           name 'transcripto-whisper-cpp-default-model))

(defun transcripto-menu-set-model-directory (directory)
  "Read the models from DIRECTORY for this session."
  (interactive
   (list (read-directory-name "Model directory: " transcripto-whisper-cpp-model-directory)))
  (setq transcripto-whisper-cpp-model-directory (expand-file-name directory))
  (message "transcripto: models are read from %s for this session; customize %s to keep it"
           (abbreviate-file-name directory) 'transcripto-whisper-cpp-model-directory))

(defun transcripto-menu-open-model-directory ()
  "Open the model directory in Dired, creating it first when it is missing."
  (interactive)
  (make-directory transcripto-whisper-cpp-model-directory t)
  (dired transcripto-whisper-cpp-model-directory))

(transient-define-prefix transcripto-models ()
  "Show the whisper.cpp models on disk, download more, choose where they sit."
  [:class transient-column
   :description (lambda ()
                  (format "Models in %s"
                          (abbreviate-file-name transcripto-whisper-cpp-model-directory)))
   :setup-children transcripto-menu--model-lines]
  [:class transient-row
   ("d" "download model…" transcripto-whisper-cpp-download-model)
   ("v" "download VAD model" transcripto-whisper-cpp-download-vad-model)
   ("s" "set default model…" transcripto-menu-set-default-model)
   ("c" "set model directory…" transcripto-menu-set-model-directory)
   ;; Dired is the destination, so every menu closes instead of resuming.
   ("o" "open in Dired" transcripto-menu-open-model-directory
    :transient transient--do-quit-all)])


;;;; The menu

(defun transcripto-menu--default-value ()
  "Return the menu's starting arguments from the transcripto settings.
Model, language and cues start unset: their labels show the setting
they fall back to, and transient unsets a valued option on the first
press instead of prompting, so pre-filling `-m' and `-l' would make
them need two presses."
  (delq nil
        (append
         (mapcar (lambda (format) (concat "--" (symbol-name format))) transcripto-formats)
         (list (and transcripto-skip-silence "--vad")
               "--captions=uploader"))))

(defclass transcripto-menu-prefix (transient-prefix) ()
  "The menu's prefix, which a resume brings back with its values.")

(cl-defmethod transient-init-value ((obj transcripto-menu-prefix))
  "Give OBJ the value handed to `transient-setup', else the usual one.
`transient-resume' passes the suspended value through `:value', which
lands in the `default-value' slot next to the menu's default function;
the parent method ignores it once `transient-set' or `transient-reset'
has stored a value on the prototype, and the panel round trip would
lose every unsaved option."
  (let ((handed (and (slot-boundp obj 'default-value) (oref obj default-value))))
    (if (and handed (not (functionp handed)))
        (oset obj value handed)
      (cl-call-next-method))))

(cl-defmethod transient-default-value ((_obj transcripto-menu-prefix))
  "Return the defaults from the settings, not the `default-value' slot.
After a resume that slot carries the suspended value, and
`transient-reset' would otherwise reset the menu to it."
  (transcripto-menu--default-value))

(defun transcripto-menu--context-origin (sources)
  "Return (ORIGIN . DROPPED) describing where the context SOURCES came from."
  (cond ((derived-mode-p 'dired-mode) (cons "Dired marks" 0))
        ((and buffer-file-name (member buffer-file-name sources)) (cons "this buffer" 0))
        ((use-region-p)
         (cons "the region"
               (- (length (split-string (buffer-substring-no-properties
                                         (region-beginning) (region-end))
                                        "\n" t "[ \t]+"))
                  (length sources))))
        ((let ((url (thing-at-point 'url t))) (and url (member url sources)))
         (cons "URL at point" 0))
        (t (cons "the kill ring" 0))))

(defun transcripto-menu-add (sources origin &optional dropped)
  "Add SOURCES to the queue as drafts and say how many came from ORIGIN.
DROPPED, a count, names the lines that were not sources."
  (let ((added (transcripto-add-drafts sources)))
    (message "transcripto: %s from %s%s"
             (transcripto-menu--plural (length added) "item")
             origin
             (if (and dropped (< 0 dropped))
                 (format ", %s dropped" (transcripto-menu--plural dropped "line"))
               ""))
    added))

;;;###autoload (autoload 'transcripto "transcripto-menu" nil t)
(transient-define-prefix transcripto ()
  "Transcribe the queued sources: media files, directories and URLs.
Opening the menu adds the sources of the context as drafts: the Dired
marks, the visited media file, the region's lines, a URL at point or
one on the kill ring.  RET commits the drafts and starts the worker."
  :class 'transcripto-menu-prefix
  :refresh-suffixes t
  :value #'transcripto-menu--default-value
  [:class transient-column
   :setup-children transcripto-menu--header-lines]
  [["Recognition"
    (transcripto-menu--model-infix)
    (transcripto-menu--language)
    (transcripto-menu--translate)
    (transcripto-menu--vocabulary)
    (transcripto-menu--skip-silence)
    (transcripto-menu--cues)]
   ["Output"
    (transcripto-menu--output)
    (transcripto-menu--after)
    (transcripto-menu--overwrite)
    (transcripto-menu--captions)]]
  [:class transient-row
   (:info (lambda () (propertize "Formats" 'face 'transient-heading)) :format "%d")
   (transcripto-menu--srt)
   (transcripto-menu--vtt)
   (transcripto-menu--txt)
   (transcripto-menu--org)]
  [:class transient-row
   :setup-children transcripto-menu--actions]
  [:class transient-column :hide always
   :setup-children transcripto-menu--return-event]
  (interactive)
  (when-let* ((sources (transcripto-context-sources)))
    (pcase-let ((`(,origin . ,dropped) (transcripto-menu--context-origin sources)))
      (transcripto-menu-add sources origin dropped)))
  (transient-setup 'transcripto))

;;;###autoload
(defun transcripto-directory (directory)
  "Queue the media files in DIRECTORY, found recursively, and open the menu."
  (interactive (list (read-directory-name "Transcribe media in: " nil nil t)))
  (unless (transcripto-directory-media (expand-file-name directory) t)
    (user-error "No media files in %s" (abbreviate-file-name directory)))
  (transcripto-menu-add (list (file-name-as-directory directory))
                        (abbreviate-file-name directory))
  (transient-setup 'transcripto))

;;;###autoload
(defun transcripto-url (urls)
  "Queue the media at URLS and open the menu.
Interactively, an active region supplies one URL per line; otherwise
URLs are read one by one until an empty answer."
  (interactive (list (transcripto-read-urls)))
  (unless urls (user-error "No URL given"))
  (transcripto-menu-add urls (if (= 1 (length urls)) "the URL" "the URLs"))
  (transient-setup 'transcripto))


;;;; The queue panel

(defconst transcripto-queue-buffer-name "*transcripto-queue*"
  "Name of the queue panel buffer.")

(defvar-local transcripto-queue--columns nil
  "Buffer columns the name, formats and status fields align to.")

(defvar-local transcripto-queue--default-formats nil
  "Format names shown on every item without formats of its own.")

(defun transcripto-queue--tab-spec (n)
  "Return the font-lock spec that aligns the Nth tab of a line to its column.
The tab is group 1 of the match.  After text that reaches the column
already, it is two columns wide, so the fields stay apart."
  (let ((column (nth (1- n) transcripto-queue--columns))
        (at (save-excursion (goto-char (match-beginning 1)) (current-column))))
    (list 'face nil 'display
          (if (< at column) (list 'space :align-to column) '(space :width 2)))))

(defun transcripto-queue--status-face ()
  "Return the face of the status word just matched."
  (pcase (match-string-no-properties 1)
    ("running" 'warning)
    ("done" 'success)
    ("failed" 'error)
    ((or "skipped" "queued") 'shadow)
    (_ 'default)))

(defvar transcripto-queue--font-lock-keywords
  '(("^#.*$" . 'font-lock-comment-face)
    ("^[^\t\n]*\\(\t\\)" 1 (transcripto-queue--tab-spec 1))
    ("^[^\t\n]*\t[^\t\n]*\\(\t\\)" 1 (transcripto-queue--tab-spec 2))
    ("^[^\t\n]*\t[^\t\n]*\t[^\t\n]*\\(\t\\)" 1 (transcripto-queue--tab-spec 3))
    ("^[^\t\n]*\t[^\t\n]*\t[^\t\n]*\t *\\([a-z]+\\)" 1 (transcripto-queue--status-face)))
  "Comment lines, the three aligned tabs, the status word.")

(defun transcripto-queue--fields (job)
  "Return the four field strings of JOB: source, name, formats, status."
  (list (transcripto-menu--display-source job)
        (transcripto-job-output-name job)
        (if-let* ((formats (transcripto-job-formats job)))
            (mapconcat #'symbol-name formats " ")
          (string-join transcripto-queue--default-formats " "))
        (symbol-name (transcripto-job-status job))))

(defun transcripto-queue--compute-columns (rows)
  "Return the three alignment columns for ROWS, lists of field strings."
  (let* ((width (lambda (n floor)
                  (apply #'max floor (mapcar (lambda (row) (string-width (nth n row))) rows))))
         (source (min 72 (funcall width 0 8)))
         (name (funcall width 1 4))
         (formats (funcall width 2 7)))
    (list (+ source 2)
          (+ source 2 name 2)
          (+ source 2 name 2 formats 2))))

(defun transcripto-queue--render ()
  "Fill the buffer from the queue, one line per job under a comment row."
  (let* ((rows (cons (list "# source" "name" "formats" "status")
                     (mapcar #'transcripto-queue--fields (transcripto-jobs))))
         (line (line-number-at-pos))
         (inhibit-read-only t))
    (setq transcripto-queue--columns (transcripto-queue--compute-columns rows))
    (erase-buffer)
    (dolist (row rows)
      (insert (string-join row "\t") "\n"))
    (font-lock-ensure)
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (forward-line (max 1 (1- line)))))

(defun transcripto-queue--refresh ()
  "Render the panel again, unless the user is editing it.
On `transcripto-queue-update-hook'."
  (when-let* ((buffer (get-buffer transcripto-queue-buffer-name)))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'transcripto-queue-mode)
                 (not (buffer-modified-p)))
        (transcripto-queue--render)))))

(add-hook 'transcripto-queue-update-hook #'transcripto-queue--refresh)

(defun transcripto-queue--path-like-p (string)
  "Return non-nil when STRING has the shape of a file name."
  (or (string-match-p "\\`[~/.]" string)
      (file-exists-p (expand-file-name string))))

(defun transcripto-queue--parse-formats (text)
  "Return the format symbols in TEXT, nil for the menu's -f, or a problem string."
  (let ((words (split-string text "[ ,]+" t))
        (known (mapcar #'symbol-name transcripto-supported-formats)))
    (if-let* ((unknown (seq-find (lambda (word) (not (member word known))) words)))
        (format "unknown format %S, use %s" unknown (string-join known ", "))
      (and (not (equal words transcripto-queue--default-formats))
           (mapcar #'intern words)))))

(defun transcripto-queue--derived-name (source)
  "Return the output name SOURCE gets without an explicit one.
A queued job supplies its source, which may carry a title by now."
  (transcripto-source-name
   (transcripto-job-source (or (transcripto--find-job source)
                               (transcripto-job-for-source source)))))

(defun transcripto-queue--parse-line (line)
  "Return the entries of LINE, (SOURCE NAME FORMATS) each, or a problem string.
A directory line yields one entry per media file, without the name."
  (seq-let (source name formats) (mapcar #'string-trim (split-string line "\t"))
    (let* ((source-p (or (transcripto--url-p source)
                         (transcripto-queue--path-like-p source)))
           (formats (transcripto-queue--parse-formats (or formats "")))
           (sources (and source-p
                         (condition-case err
                             (transcripto-expand-sources (list source))
                           (file-error (error-message-string err))))))
      (cond ((not source-p) (format "%S is neither a URL nor a path" source))
            ((stringp formats) formats)
            ((stringp sources) sources)
            ((null sources) (format "no media files in %s" source))
            (t (mapcar (lambda (expanded)
                         (list expanded
                               (and (= 1 (length sources))
                                    (not (string-empty-p (or name "")))
                                    (not (equal name (string-trim (transcripto-queue--derived-name expanded))))
                                    name)
                               formats))
                       sources))))))

(defun transcripto-queue--job-for (entry)
  "Return the job of ENTRY, (SOURCE NAME FORMATS): the known job or a new draft."
  (seq-let (source name formats) entry
    (let ((job (or (transcripto--find-job source)
                   (let ((new (transcripto-job-for-source source)))
                     (setf (transcripto-job-status new) 'draft)
                     new))))
      (setf (transcripto-job-name job) name
            (transcripto-job-formats job) formats)
      job)))

(defun transcripto-queue--parse-buffer ()
  "Return the jobs the buffer describes, in order.
A bad line signals a `user-error' with point left on it, before any job
takes a name or formats from the buffer."
  (let ((entries nil) (origin (point)))
    (goto-char (point-min))
    (while (not (eobp))
      (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
        (unless (or (string-blank-p line) (string-prefix-p "#" line))
          (let ((parsed (transcripto-queue--parse-line line)))
            (when (stringp parsed)
              (user-error "%s" parsed))
            (dolist (entry parsed)
              (unless (assoc (car entry) entries)
                (push entry entries))))))
      (forward-line 1))
    (goto-char origin)
    (mapcar #'transcripto-queue--job-for (nreverse entries))))

(defun transcripto-queue--leave ()
  "Close the panel and bring the menu back, resumed when it was suspended."
  (quit-window t)
  (if (and transient--stack (eq (caar transient--stack) 'transcripto))
      (transient-resume)
    (transient-setup 'transcripto)))

(defun transcripto-queue-submit ()
  "Read the buffer back into the queue and return to the menu.
Known sources keep their job and status, new lines become drafts, a
running job whose line is gone is cancelled."
  (interactive)
  (transcripto-replace-queue (transcripto-queue--parse-buffer))
  (transcripto-queue--leave))

(defun transcripto-queue-abort ()
  "Drop the edits and return to the menu."
  (interactive)
  (transcripto-queue--leave))

(defun transcripto-queue--item-line-p ()
  "Return non-nil when the line at point describes an item."
  (save-excursion
    (beginning-of-line)
    (not (or (looking-at-p "#") (looking-at-p "[ \t]*$")))))

(defun transcripto-queue--set-field (n value &optional every-line)
  "Set field N of the item lines the command covers to VALUE.
The region's lines when it is active, every item line with EVERY-LINE,
else the line at point."
  (let ((start (cond ((use-region-p) (region-beginning))
                     (every-line (point-min))
                     (t (line-beginning-position))))
        (end (copy-marker (cond ((use-region-p) (region-end))
                                (every-line (point-max))
                                (t (line-end-position))))))
    (save-excursion
      (goto-char start)
      (while (and (< (point) end) (not (eobp)))
        (when (transcripto-queue--item-line-p)
          (let* ((fields (split-string (buffer-substring-no-properties
                                        (line-beginning-position) (line-end-position))
                                       "\t"))
                 (fields (append fields (make-list (max 0 (- 4 (length fields))) ""))))
            (setf (nth n fields) value)
            (delete-region (line-beginning-position) (line-end-position))
            (insert (string-join fields "\t"))))
        (forward-line 1)))))

(defun transcripto-queue-set-formats (formats &optional every-line)
  "Set FORMATS on the line at point or the region's lines.
With EVERY-LINE, the prefix argument, on every line.  An empty answer
goes back to the menu's -f."
  (interactive (list (completing-read-multiple
                      (format "Formats (empty for the menu's %s): "
                              (string-join transcripto-queue--default-formats " "))
                      (mapcar #'symbol-name transcripto-supported-formats))
                     current-prefix-arg))
  (transcripto-queue--set-field
   2 (string-join (or formats transcripto-queue--default-formats) " ") every-line))

(defun transcripto-queue-set-name (name)
  "Set the output NAME of the item on the line at point."
  (interactive
   (list (read-string "Output name: "
                      (nth 1 (split-string (buffer-substring-no-properties
                                            (line-beginning-position) (line-end-position))
                                           "\t")))))
  (unless (transcripto-queue--item-line-p)
    (user-error "Not on an item line"))
  (let ((mark-active nil))
    (transcripto-queue--set-field 1 (string-trim name))))

(defun transcripto-queue--neighbor-item-p (n)
  "Return non-nil when there is a line N lines away and it describes an item."
  (save-excursion
    (and (zerop (forward-line n)) (bolp) (transcripto-queue--item-line-p))))

(defun transcripto-queue-move-down ()
  "Move the line at point one line down."
  (interactive)
  (let ((column (current-column)))
    (when (and (transcripto-queue--item-line-p) (transcripto-queue--neighbor-item-p 1))
      (forward-line 1)
      (transpose-lines 1)
      (forward-line -1)
      (move-to-column column))))

(defun transcripto-queue-move-up ()
  "Move the line at point one line up."
  (interactive)
  (let ((column (current-column)))
    (when (and (transcripto-queue--item-line-p) (transcripto-queue--neighbor-item-p -1))
      (transpose-lines 1)
      (forward-line -2)
      (move-to-column column))))

(defun transcripto-queue-next-field ()
  "Move to the next field, or to the start of the next line after the last."
  (interactive)
  (unless (search-forward "\t" (line-end-position) t)
    (forward-line 1)))

(defvar transcripto-queue-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'transcripto-queue-submit)
    (define-key map (kbd "C-c C-k") #'transcripto-queue-abort)
    (define-key map (kbd "C-c C-f") #'transcripto-queue-set-formats)
    (define-key map (kbd "C-c C-n") #'transcripto-queue-set-name)
    (define-key map (kbd "M-<up>") #'transcripto-queue-move-up)
    (define-key map (kbd "M-<down>") #'transcripto-queue-move-down)
    (define-key map (kbd "TAB") #'transcripto-queue-next-field)
    map)
  "Keys of the queue panel.")

(defun transcripto-queue--header-line ()
  "Return the header line naming the panel's keys."
  (let ((sep (propertize " │ " 'face 'shadow))
        (key (lambda (text face) (propertize text 'face (list :weight 'bold :inherit face))))
        (what (lambda (text) (propertize (concat " " text) 'face 'shadow))))
    (list (propertize " transcripto queue" 'face '(:weight bold :inherit font-lock-function-name-face))
          sep (funcall key "C-c C-c" 'success) (funcall what "submit")
          sep (funcall key "C-c C-k" 'error) (funcall what "abort")
          sep (funcall key "C-c C-f" 'default) (funcall what "formats")
          sep (funcall key "C-c C-n" 'default) (funcall what "name")
          sep (funcall key "M-up M-down" 'default) (funcall what "move"))))

(define-derived-mode transcripto-queue-mode nil "Transcripto-Queue"
  "Edit the transcripto queue, one item per line.
Fields are SOURCE, NAME, FORMATS and STATUS, separated by tabs that
display as columns.  Paste paths, directories or URLs as new lines,
delete lines to drop items, move lines to reorder.  \\<transcripto-queue-mode-map>
\\[transcripto-queue-submit] reads the buffer back into the queue and
returns to the menu, \\[transcripto-queue-abort] drops the edits."
  (setq-local font-lock-defaults '(transcripto-queue--font-lock-keywords t))
  (setq-local font-lock-extra-managed-props '(display))
  (setq-local truncate-lines t)
  (setq header-line-format (transcripto-queue--header-line)))

;;;###autoload
(defun transcripto-queue (&optional default-formats)
  "Open the queue panel, one editable line per job.
DEFAULT-FORMATS, format names, are shown on jobs without formats of
their own; the menu passes its formats row, otherwise
`transcripto-formats' stand in."
  (interactive)
  (let ((buffer (get-buffer-create transcripto-queue-buffer-name)))
    (with-current-buffer buffer
      (transcripto-queue-mode)
      (setq transcripto-queue--default-formats
            (or default-formats (mapcar #'symbol-name transcripto-formats)))
      (transcripto-queue--render))
    (pop-to-buffer buffer)))

(provide 'transcripto-menu)
;;; transcripto-menu.el ends here
