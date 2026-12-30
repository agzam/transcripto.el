;;; transcripto-whisper-cpp.el --- Speech recognition through whisper.cpp -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: September 04, 2026
;; Version: 0.1.0
;; Keywords: multimedia tools
;; URL: https://github.com/agzam/transcripto.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; The whisper.cpp backend drives `whisper-cli', the command line program
;; of whisper.cpp.  It builds the argv for a job, reads the JSON file
;; whisper-cli writes back into `transcripto-segment' structs, lists the
;; ggml models on disk and downloads models and the silero VAD model from
;; the whisper.cpp repositories on Hugging Face.
;;
;; Loading this file registers the backend under the name `whisper-cpp'.

;;; Code:

(require 'transcripto)
(require 'xdg)


;;;; Customization

(defcustom transcripto-whisper-cpp-program "whisper-cli"
  "Name of, or path to, the whisper.cpp command line program.
Homebrew, Arch and Debian install it as whisper-cli; a source build
leaves it in the build directory as whisper-cli too."
  :type 'string
  :group 'transcripto)

(defcustom transcripto-whisper-cpp-model-directory
  (expand-file-name "transcripto/models" (xdg-data-home))
  "Directory holding the ggml model files whisper-cli loads.
A model called NAME lives there as ggml-NAME.bin, the layout of the
whisper.cpp download script, so a directory filled by that script or by
another whisper.cpp front end works as is."
  :type 'directory
  :group 'transcripto)

(defcustom transcripto-whisper-cpp-default-model "large-v3-turbo"
  "Model used when a job names none.
See `transcripto-whisper-cpp-model-catalog' for the downloadable names."
  :type 'string
  :group 'transcripto)

(defcustom transcripto-whisper-cpp-vad-model "ggml-silero-v5.1.2.bin"
  "File name of the voice activity detection model.
A relative name is looked up in `transcripto-whisper-cpp-model-directory'."
  :type 'string
  :group 'transcripto)

(defcustom transcripto-whisper-cpp-default-prompt "Hello, and welcome. Let's get started."
  "Cased and punctuated text that primes the writing style of every run.
whisper decodes each window with the previous window's text as context,
so a start without punctuation perpetuates itself for hours; a prompt
in the wanted style sets the first window right and the rest follows.
A job's vocabulary, from its `:vocabulary-file' and `:prompt' options,
goes ahead of it.  Nil or an empty string turns the priming off."
  :type '(choice (const :tag "None" nil) string)
  :group 'transcripto)

(defcustom transcripto-whisper-cpp-extra-arguments nil
  "Arguments appended to every whisper-cli command, one string each.
The place for threads, processors, no-GPU and the like, for example
\(\"-t\" \"8\" \"-ng\")."
  :type '(repeat string)
  :group 'transcripto)


;;;; Models

(defconst transcripto-whisper-cpp-model-catalog
  '("tiny" "tiny.en" "base" "base.en" "small" "small.en"
    "medium" "medium.en" "large-v3" "large-v3-turbo")
  "Model names `transcripto-whisper-cpp-download-model' offers.
Any other name in the ggerganov/whisper.cpp repository, such as a
quantized variant, works too when typed in.")

(defconst transcripto-whisper-cpp-model-url
  "https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-%s.bin"
  "URL of the model file called NAME, with NAME substituted by `format'.")

(defconst transcripto-whisper-cpp-vad-model-url
  "https://huggingface.co/ggml-org/whisper-vad/resolve/main/ggml-silero-v5.1.2.bin"
  "URL of the silero VAD model whisper.cpp ships.")

(defun transcripto-whisper-cpp-model-file (name)
  "Return the path of the model called NAME in the model directory."
  (expand-file-name (format "ggml-%s.bin" name)
                    transcripto-whisper-cpp-model-directory))

(defun transcripto-whisper-cpp-vad-model-file ()
  "Return the path of the VAD model named by `transcripto-whisper-cpp-vad-model'."
  (expand-file-name transcripto-whisper-cpp-vad-model
                    transcripto-whisper-cpp-model-directory))

(defun transcripto-whisper-cpp-models ()
  "Return the names of the models present in the model directory.
The VAD model is not a speech model and stays out of the list."
  (let ((directory transcripto-whisper-cpp-model-directory)
        (vad (file-name-nondirectory (transcripto-whisper-cpp-vad-model-file))))
    (when (file-directory-p directory)
      (delq nil
            (mapcar (lambda (file)
                      (and (not (equal file vad))
                           (string-match "\\`ggml-\\(.+\\)\\.bin\\'" file)
                           (match-string 1 file)))
                    (directory-files directory nil "\\`ggml-.*\\.bin\\'"))))))

(defun transcripto-whisper-cpp-available-p ()
  "Return non-nil when `transcripto-whisper-cpp-program' is on the path."
  (and (executable-find transcripto-whisper-cpp-program) t))


;;;; Downloads

(defun transcripto-whisper-cpp--finish-download (process event part file &optional retry-url)
  "Move PART to FILE when PROCESS exited cleanly, else drop PART.
EVENT is the sentinel's description of the state change.  A partial file
therefore never passes for a model.  When PROCESS died by a signal and
RETRY-URL is set, the fetch starts once more from that URL: endpoint
security agents kill the first curl of a file they have not seen and let
the next one through."
  (unless (process-live-p process)
    (let ((name (file-name-nondirectory file))
          (killed (eq (process-status process) 'signal)))
      (cond
       ((and (eq (process-status process) 'exit)
             (zerop (process-exit-status process)))
        (rename-file part file t)
        (transcripto-log-message "downloaded %s" file))
       (t
        (when (file-exists-p part) (delete-file part))
        (if (and killed retry-url)
            (progn
              (transcripto-log-message "download of %s died (%s), retrying once"
                                       name (string-trim event))
              (transcripto-whisper-cpp--download retry-url file t))
          (transcripto-log-message "download of %s failed (%s%s)%s"
                                   name
                                   (string-trim event)
                                   (if-let* ((line (transcripto--process-last-line process)))
                                       (concat ": " line)
                                     "")
                                   (if killed ", run the download again" ""))))))))

(defun transcripto-whisper-cpp--download (url file &optional retrying)
  "Fetch URL into FILE with curl in the background and return the process.
The model files weigh up to 1.6 GB, so curl streams them straight to disk
under a `.part' suffix and the sentinel renames the result.  What curl
prints goes to the end of the `*transcripto*' buffer through the queue's
filter, so it lands after whatever a running job logged meanwhile.  A
fetch killed by a signal is started again once; RETRYING marks that
second attempt, which is not retried."
  (make-directory (file-name-directory file) t)
  (let ((part (concat file ".part")))
    (unless retrying
      (transcripto-log-message "downloading %s" url))
    (make-process
     :name "transcripto-download"
     :command (list "curl" "--location" "--fail" "--silent" "--show-error"
                    "--output" part url)
     :connection-type 'pipe
     :filter #'transcripto--process-filter
     :sentinel (lambda (process event)
                 (transcripto-whisper-cpp--finish-download
                  process event part file (unless retrying url))))))

;;;###autoload
(defun transcripto-whisper-cpp-download-model (name &optional force)
  "Download the whisper.cpp model called NAME into the model directory.
Interactively, complete NAME from `transcripto-whisper-cpp-model-catalog'.
A model already on disk is kept unless FORCE, the prefix argument, is
non-nil.  Return the download process, or nil when nothing was started."
  (interactive
   (list (completing-read "Download whisper.cpp model: "
                          transcripto-whisper-cpp-model-catalog
                          nil nil nil nil transcripto-whisper-cpp-default-model)
         current-prefix-arg))
  (let ((file (transcripto-whisper-cpp-model-file name)))
    (if (and (file-exists-p file) (not force))
        (progn (message "transcripto: %s is already there" file) nil)
      (transcripto-whisper-cpp--download
       (format transcripto-whisper-cpp-model-url name) file))))

;;;###autoload
(defun transcripto-whisper-cpp-download-vad-model (&optional force)
  "Download the silero VAD model into the model directory.
A model already on disk is kept unless FORCE, the prefix argument, is
non-nil.  Return the download process, or nil when nothing was started."
  (interactive "P")
  (let ((file (transcripto-whisper-cpp-vad-model-file)))
    (if (and (file-exists-p file) (not force))
        (progn (message "transcripto: %s is already there" file) nil)
      (transcripto-whisper-cpp--download transcripto-whisper-cpp-vad-model-url file))))


;;;; Backend protocol

(defun transcripto-whisper-cpp--output-base (wav)
  "Return the path whisper-cli derives its output files from for WAV.
whisper-cli appends the extension itself, so the base carries none."
  (file-name-sans-extension (expand-file-name wav)))

(defun transcripto-whisper-cpp--language (job)
  "Return the language code JOB asks for, or `transcripto-language'."
  (or (plist-get (transcripto-job-options job) :language) transcripto-language))

(defun transcripto-whisper-cpp--vocabulary (job)
  "Return the contents of the `:vocabulary-file' of JOB as one line, or nil."
  (and-let* ((file (plist-get (transcripto-job-options job) :vocabulary-file)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name file))
      (transcripto--join-text (list (buffer-string))))))

(defun transcripto-whisper-cpp--prompt (job)
  "Return the initial prompt for JOB, or nil when there is nothing to say.
The vocabulary of JOB, the contents of its `:vocabulary-file' and then
its `:prompt', comes first and `transcripto-whisper-cpp-default-prompt'
last: whisper keeps the tail of a prompt longer than its limit and
continues from it, so the style prompt is the part that must survive
and be nearest to the speech.  Blank parts are left out."
  (let ((parts (seq-remove (lambda (part) (or (null part) (string-blank-p part)))
                           (list (transcripto-whisper-cpp--vocabulary job)
                                 (plist-get (transcripto-job-options job) :prompt)
                                 transcripto-whisper-cpp-default-prompt))))
    (and parts (mapconcat #'string-trim parts " "))))

(defun transcripto-whisper-cpp-command (job wav)
  "Return the whisper-cli argv that transcribes WAV for JOB.
Options come from the options plist of JOB: `:model' (a name from the
model directory), `:language', `:translate', `:vocabulary-file' and
`:prompt' (both ahead of `transcripto-whisper-cpp-default-prompt'),
`:vad', `:offset' and `:duration' in milliseconds, and `:max-len' in
characters.  The JSON
result lands next to WAV, where `transcripto-whisper-cpp-parse' reads it.
`transcripto-whisper-cpp-extra-arguments' come last."
  (let* ((options (transcripto-job-options job))
         (model (or (plist-get options :model) transcripto-whisper-cpp-default-model))
         (prompt (transcripto-whisper-cpp--prompt job))
         (offset (plist-get options :offset))
         (duration (plist-get options :duration))
         (max-len (plist-get options :max-len)))
    (append
     (list transcripto-whisper-cpp-program
           "-m" (transcripto-whisper-cpp-model-file model)
           "-f" (expand-file-name wav)
           "-l" (transcripto-whisper-cpp--language job))
     (when (plist-get options :translate) (list "-tr"))
     (when prompt (list "--prompt" prompt))
     (when (plist-get options :vad)
       (list "--vad" "-vm" (transcripto-whisper-cpp-vad-model-file)))
     (when offset (list "-ot" (number-to-string offset)))
     (when duration (list "-d" (number-to-string duration)))
     (when max-len (list "-ml" (number-to-string max-len)))
     (list "-sow" "-oj" "-of" (transcripto-whisper-cpp--output-base wav) "-pp")
     transcripto-whisper-cpp-extra-arguments)))

(defun transcripto-whisper-cpp--read-json (file)
  "Return the JSON document in FILE as nested alists and lists."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (json-parse-buffer :object-type 'alist :array-type 'list)))

(defun transcripto-whisper-cpp-parse (job)
  "Return the segments whisper-cli wrote for JOB.
The JSON file sits next to the wav of JOB.  Timestamps come from the
millisecond `offsets' of each item.  When JOB asked for language
detection, the detected code lands in its options as `:detected-language'."
  (let* ((json (transcripto-whisper-cpp--read-json
                (concat (transcripto-whisper-cpp--output-base (transcripto-job-wav job))
                        ".json")))
         (detected (alist-get 'language (alist-get 'result json))))
    (when (and detected (equal (transcripto-whisper-cpp--language job) "auto"))
      (setf (transcripto-job-options job)
            (plist-put (copy-sequence (transcripto-job-options job)) :detected-language detected)))
    (mapcar (lambda (item)
              (let ((offsets (alist-get 'offsets item)))
                (transcripto-segment-create
                 :start-ms (alist-get 'from offsets)
                 :end-ms (alist-get 'to offsets)
                 :text (string-trim (alist-get 'text item)))))
            (alist-get 'transcription json))))

(transcripto-register-backend
 (transcripto-backend-create
  :name 'whisper-cpp
  :available-p #'transcripto-whisper-cpp-available-p
  :capabilities '(language translate prompt vad time-range max-len)
  :models #'transcripto-whisper-cpp-models
  :command #'transcripto-whisper-cpp-command
  :parse #'transcripto-whisper-cpp-parse))

(provide 'transcripto-whisper-cpp)
;;; transcripto-whisper-cpp.el ends here
