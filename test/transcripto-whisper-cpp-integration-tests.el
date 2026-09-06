;;; transcripto-whisper-cpp-integration-tests.el --- whisper-cli on jfk.wav -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Runs the installed whisper-cli on the jfk.wav sample that Homebrew
;;  installs next to it.  The for-tests-ggml-tiny.bin shipped alongside
;;  carries no weights, so the specs use the real tiny.en model, fetched
;;  once into .models/ through the package's own download command.  Every
;;  spec is skipped when whisper-cli or the sample is absent.
;;
;;; Code:

(require 'buttercup)
(require 'transcripto-whisper-cpp)

(defconst transcripto-whisper-cpp-itest--model-directory
  (expand-file-name "../.models" (file-name-directory (or load-file-name buffer-file-name)))
  "Repo-local cache for the model the specs run; not a build artifact.")

(defconst transcripto-whisper-cpp-itest--model "tiny.en"
  "Smallest whisper.cpp model with real weights, 75 MB.")

(defun transcripto-whisper-cpp-itest--sample ()
  "Return the jfk.wav sample installed next to whisper-cli, or nil."
  (when-let* ((program (executable-find transcripto-whisper-cpp-program))
              (bin (file-name-directory (file-truename program)))
              (prefix (file-name-directory (directory-file-name bin)))
              (wav (expand-file-name "share/whisper-cpp/jfk.wav" prefix)))
    (and (file-exists-p wav) wav)))

(defun transcripto-whisper-cpp-itest--download-live-p ()
  "Return non-nil while a download process of the package is alive.
The package starts a second curl when the first one is killed, so the
returned process alone does not tell when the fetch is over."
  (seq-some (lambda (process)
              (and (process-live-p process)
                   (string-prefix-p "transcripto-download" (process-name process))))
            (process-list)))

(defun transcripto-whisper-cpp-itest--download-model ()
  "Fetch the test model through the package command and wait for it.
Return non-nil when the model file is in place afterwards."
  (let ((file (transcripto-whisper-cpp-model-file transcripto-whisper-cpp-itest--model))
        (deadline (+ (float-time) 300))
        (tries 100))
    (when (transcripto-whisper-cpp-download-model transcripto-whisper-cpp-itest--model)
      (while (and (transcripto-whisper-cpp-itest--download-live-p)
                  (< (float-time) deadline))
        (accept-process-output nil 0.2))
      ;; The sentinel that renames the file may run one wait later.
      (while (and (not (file-exists-p file)) (< 0 tries))
        (setq tries (1- tries))
        (accept-process-output nil 0.1)))
    (file-exists-p file)))

(defun transcripto-whisper-cpp-itest--ensure-model ()
  "Download the test model into the cache unless it is there already."
  (let ((file (transcripto-whisper-cpp-model-file transcripto-whisper-cpp-itest--model)))
    (unless (or (file-exists-p file)
                (transcripto-whisper-cpp-itest--download-model))
      (buttercup-fail "Could not download %s" file))))

(defun transcripto-whisper-cpp-itest--transcribe (options)
  "Run whisper-cli on the sample for a job with OPTIONS.
Return the job with its segments parsed."
  (unless (transcripto-whisper-cpp-available-p)
    (buttercup-skip "%s is not on PATH" transcripto-whisper-cpp-program))
  (let ((sample (transcripto-whisper-cpp-itest--sample)))
    (unless sample
      (buttercup-skip "jfk.wav is not installed next to %s" transcripto-whisper-cpp-program))
    (let ((dir (file-name-as-directory (make-temp-file "transcripto-itest" t)))
          (transcripto-whisper-cpp-model-directory transcripto-whisper-cpp-itest--model-directory))
      (unwind-protect
          (let* ((wav (expand-file-name "jfk.wav" dir))
                 (job (transcripto-job-create :source `(:type file :path ,wav)
                                              :backend 'whisper-cpp
                                              :options options
                                              :wav wav)))
            (transcripto-whisper-cpp-itest--ensure-model)
            (copy-file sample wav)
            (let* ((argv (transcripto-whisper-cpp-command job wav))
                   (status (with-temp-buffer
                             (apply #'call-process (car argv) nil (current-buffer) nil (cdr argv)))))
              (expect status :to-equal 0))
            (setf (transcripto-job-segments job) (transcripto-whisper-cpp-parse job))
            job)
        (delete-directory dir t)))))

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
