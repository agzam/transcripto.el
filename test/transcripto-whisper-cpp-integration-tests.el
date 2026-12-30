;;; transcripto-whisper-cpp-integration-tests.el --- whisper-cli on jfk.wav -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Runs the installed whisper-cli on whisper.cpp's jfk.wav sample with the
;;  real tiny.en model, since the one Homebrew ships carries no weights.  The
;;  package's own download code fetches what is missing once into .models/.
;;  Without whisper-cli every spec is skipped.
;;
;;; Code:

(require 'buttercup)
(require 'spec-test)
(require 'transcripto-specs)
(require 'transcripto-whisper-cpp)

(defconst transcripto-whisper-cpp-itest--model-directory
  (expand-file-name "../.models" (file-name-directory (or load-file-name buffer-file-name)))
  "Repo-local cache for the model and the sample; not a build artifact.")

(defconst transcripto-whisper-cpp-itest--model "tiny.en"
  "Smallest whisper.cpp model with real weights, 75 MB.")

(defconst transcripto-whisper-cpp-itest--sample-url
  "https://raw.githubusercontent.com/ggml-org/whisper.cpp/v1.8.2/samples/jfk.wav"
  "Eleven seconds of speech, for a whisper-cli installed without its sample.")

(defun transcripto-whisper-cpp-itest--downloading-p ()
  "Return non-nil until the sentinel of the package's last download has run.
Emacs takes a process off its list right before the sentinel, which
starts a second curl when the first one was killed."
  (seq-some (lambda (process) (string-prefix-p "transcripto-download" (process-name process)))
            (process-list)))

(defun transcripto-whisper-cpp-itest--ensure (file download)
  "Return FILE, fetched by the function DOWNLOAD unless it is there already."
  (unless (file-exists-p file)
    (funcall download)
    (let ((deadline (+ (float-time) 300)))
      ;; waiting for a process: there is no sequence to map over
      (while (and (transcripto-whisper-cpp-itest--downloading-p) (< (float-time) deadline))
        (accept-process-output nil 0.2)))
    (unless (file-exists-p file)
      (buttercup-fail "Could not download %s" file)))
  file)

(defun transcripto-whisper-cpp-itest--ensure-model ()
  "Download the test model into the cache unless it is there already."
  (transcripto-whisper-cpp-itest--ensure
   (transcripto-whisper-cpp-model-file transcripto-whisper-cpp-itest--model)
   (lambda () (transcripto-whisper-cpp-download-model transcripto-whisper-cpp-itest--model))))

(defun transcripto-whisper-cpp-itest--sample ()
  "Return the jfk.wav installed next to whisper-cli, or else a downloaded one."
  (let* ((bin (file-name-directory (file-truename (executable-find transcripto-whisper-cpp-program))))
         (prefix (file-name-directory (directory-file-name bin)))
         (installed (expand-file-name "share/whisper-cpp/jfk.wav" prefix))
         (cached (expand-file-name "jfk.wav" transcripto-whisper-cpp-itest--model-directory)))
    (if (file-exists-p installed)
        installed
      (transcripto-whisper-cpp-itest--ensure
       cached (lambda () (transcripto-whisper-cpp--download transcripto-whisper-cpp-itest--sample-url cached))))))

(defun transcripto-whisper-cpp-itest--transcribe (options)
  "Run whisper-cli on the sample for a job with OPTIONS.
Return the job with its segments parsed."
  (unless (transcripto-whisper-cpp-available-p)
    (buttercup-skip "%s is not on PATH" transcripto-whisper-cpp-program))
  (let ((dir (file-name-as-directory (make-temp-file "transcripto-itest" t)))
        (transcripto-whisper-cpp-model-directory transcripto-whisper-cpp-itest--model-directory))
    (unwind-protect
        (let* ((wav (expand-file-name "jfk.wav" dir))
               (job (transcripto-job-create :source `(:type file :path ,wav)
                                            :backend 'whisper-cpp
                                            :options options
                                            :wav wav)))
          (transcripto-whisper-cpp-itest--ensure-model)
          (copy-file (transcripto-whisper-cpp-itest--sample) wav)
          (let* ((argv (transcripto-whisper-cpp-command job wav))
                 (status (with-temp-buffer
                           (apply #'call-process (car argv) nil (current-buffer) nil (cdr argv)))))
            (expect status :to-equal 0))
          (expect (transcripto-whisper-cpp--read-json (expand-file-name "jfk.json" dir))
                  :to-conform-to :whisper/document)
          (setf (transcripto-job-segments job) (transcripto-whisper-cpp-parse job))
          job)
      (delete-directory dir t))))

(describe "whisper-cli"
  (it "knows every flag the backend passes"
    (unless (transcripto-whisper-cpp-available-p)
      (buttercup-skip "%s is not on PATH" transcripto-whisper-cpp-program))
    (let ((help (with-temp-buffer
                  (call-process transcripto-whisper-cpp-program nil t nil "--help")
                  (buffer-string)))
          (argv (transcripto-whisper-cpp-command
                 (transcripto-job-create :options '(:translate t :vad t :offset 1 :duration 1 :max-len 1))
                 "talk.wav")))
      (dolist (flag (seq-filter (lambda (argument) (string-prefix-p "-" argument)) argv))
        (expect help :to-match (concat "^ *\\(?:-[a-z]+[ ,].*\\)?" (regexp-quote flag) "[ ,]"))))))

(describe "whisper-cpp on jfk.wav"
  (it "renders an srt with the JFK line and reports the language"
    (let* ((job (transcripto-whisper-cpp-itest--transcribe
                 `(:model ,transcripto-whisper-cpp-itest--model :language "auto")))
           (srt (transcripto-render 'srt (transcripto-job-segments job))))
      (expect srt :to-match "ask not\\|your country")
      (expect (plist-get (transcripto-job-options job) :detected-language) :to-equal "en")))

  (it "splits cues at the requested length on word boundaries"
    (let* ((job (transcripto-whisper-cpp-itest--transcribe
                 `(:model ,transcripto-whisper-cpp-itest--model :language "en" :max-len 20)))
           (segments (transcripto-job-segments job)))
      (expect (length segments) :to-be-greater-than 2)
      (dolist (segment segments)
        (expect (length (transcripto-segment-text segment)) :to-be-less-than 21))
      (expect (transcripto-render 'txt segments) :to-match "ask not what your country"))))

(provide 'transcripto-whisper-cpp-integration-tests)
;;; transcripto-whisper-cpp-integration-tests.el ends here
