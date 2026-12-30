;;; transcripto-whisper-cpp-tests.el --- Tests for transcripto-whisper-cpp.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the whisper.cpp backend: argv, JSON parsing, models, downloads.
;;  No whisper-cli run happens here; see the integration tests for that.
;;
;;; Code:

(require 'buttercup)
(require 'json)
(require 'spec-test)
(require 'test-check)
(require 'transcripto-specs)
(require 'transcripto-whisper-cpp)

;;; Helpers

(defconst transcripto-whisper-cpp-test--fixture
  (expand-file-name "fixtures/whisper-cpp.json"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "JSON whisper-cli 1.9.2 wrote for jfk.wav with -l auto -ml 20 -sow -oj.")

(defmacro transcripto-whisper-cpp-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun transcripto-whisper-cpp-test--job (wav &rest options)
  "Return a job on WAV whose options plist is OPTIONS."
  (transcripto-job-create :source `(:type file :path ,wav)
                          :backend 'whisper-cpp
                          :options options
                          :wav wav))

(defun transcripto-whisper-cpp-test--argv (&rest options)
  "Return the argv for a job with OPTIONS under fixed program and model settings."
  (let ((transcripto-whisper-cpp-program "whisper-cli")
        (transcripto-whisper-cpp-model-directory "/models")
        (transcripto-whisper-cpp-default-model "large-v3-turbo")
        (transcripto-whisper-cpp-vad-model "ggml-silero-v5.1.2.bin")
        (transcripto-whisper-cpp-default-prompt "Hello, and welcome. Let's get started."))
    (transcripto-whisper-cpp-command
     (apply #'transcripto-whisper-cpp-test--job "/tmp/media/talk.wav" options)
     "/tmp/media/talk.wav")))

(defun transcripto-whisper-cpp-test--value (argv flag)
  "Return the argument that follows FLAG in ARGV."
  (cadr (member flag argv)))

(defun transcripto-whisper-cpp-test--tuples (segments)
  "Return SEGMENTS as (START-MS END-MS TEXT) tuples."
  (mapcar (lambda (segment)
            (list (transcripto-segment-start-ms segment)
                  (transcripto-segment-end-ms segment)
                  (transcripto-segment-text segment)))
          segments))

(defun transcripto-whisper-cpp-test--parse (options &optional language)
  "Parse the fixture for a job with OPTIONS while `transcripto-language' is LANGUAGE.
Return the job and its segments as a cons."
  (transcripto-whisper-cpp-test-with-temp-dir dir
    (copy-file transcripto-whisper-cpp-test--fixture (expand-file-name "talk.json" dir))
    (let ((transcripto-language (or language "auto"))
          (job (transcripto-whisper-cpp-test--job (expand-file-name "talk.wav" dir))))
      (setf (transcripto-job-options job) options)
      (cons job (transcripto-whisper-cpp-parse job)))))

(defun transcripto-whisper-cpp-test--finish (command part file &optional retry-url)
  "Run COMMAND and hand its exit to the download sentinel for PART and FILE.
RETRY-URL reaches the sentinel as the URL to fetch again after a signal."
  (let ((done nil))
    (make-process :name "transcripto-test"
                  :command command
                  :connection-type 'pipe
                  :filter #'transcripto--process-filter
                  :sentinel (lambda (process event)
                              (transcripto-whisper-cpp--finish-download
                               process event part file retry-url)
                              (setq done t)))
    (while (not done)
      (accept-process-output nil 0.01))))

(defconst transcripto-whisper-cpp-test--killed-command '("sh" "-c" "kill -9 $$")
  "A command that dies by SIGKILL, the way an endpoint agent ends curl.")

;;; Argv

(describe "transcripto-whisper-cpp-command"
  (it "names the program, model, wav, language and style prompt, then the fixed output flags"
    (let ((transcripto-language "auto"))
      (expect (transcripto-whisper-cpp-test--argv)
              :to-equal '("whisper-cli"
                          "-m" "/models/ggml-large-v3-turbo.bin"
                          "-f" "/tmp/media/talk.wav"
                          "-l" "auto"
                          "--prompt" "Hello, and welcome. Let's get started."
                          "-sow" "-oj" "-of" "/tmp/media/talk" "-pp"))))

  (it "takes the model and language of the job"
    (let ((argv (transcripto-whisper-cpp-test--argv :model "small.en" :language "de")))
      (expect (transcripto-whisper-cpp-test--value argv "-m")
              :to-equal "/models/ggml-small.en.bin")
      (expect (transcripto-whisper-cpp-test--value argv "-l") :to-equal "de")))

  (it "falls back to `transcripto-language'"
    (let ((transcripto-language "fr"))
      (expect (transcripto-whisper-cpp-test--value (transcripto-whisper-cpp-test--argv) "-l")
              :to-equal "fr")))

  (it "appends `transcripto-whisper-cpp-extra-arguments' after the fixed flags"
    (let ((transcripto-whisper-cpp-extra-arguments '("-t" "8" "-ng")))
      (expect (last (transcripto-whisper-cpp-test--argv) 4) :to-equal '("-pp" "-t" "8" "-ng"))))

  (it "puts the vocabulary ahead of the style prompt"
    (expect (transcripto-whisper-cpp-test--value
             (transcripto-whisper-cpp-test--argv :prompt "Emacs, Elisp, transient.")
             "--prompt")
            :to-equal "Emacs, Elisp, transient. Hello, and welcome. Let's get started.")
    (expect (transcripto-whisper-cpp-test--value
             (transcripto-whisper-cpp-test--argv :prompt " \n")
             "--prompt")
            :to-equal "Hello, and welcome. Let's get started."))

  (it "reads the vocabulary file as one line, ahead of the prompt text"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((file (expand-file-name "vocabulary.txt" dir)))
        (with-temp-file file (insert "Emacs\nElisp,  transient.\n\nMagit.\n"))
        (expect (transcripto-whisper-cpp-test--value
                 (transcripto-whisper-cpp-test--argv :vocabulary-file file :prompt "GPTel.")
                 "--prompt")
                :to-equal "Emacs Elisp, transient. Magit. GPTel. Hello, and welcome. Let's get started."))))

  (it "fails on a vocabulary file that is missing"
    (expect (transcripto-whisper-cpp-test--argv :vocabulary-file "/nowhere/vocabulary.txt")
            :to-throw 'file-missing))

  (it "passes the vocabulary alone, or no prompt at all, when the style prompt is off"
    ;; the helper pins the default prompt, so the command is called directly
    (let ((transcripto-whisper-cpp-model-directory "/models")
          (wav "/tmp/media/talk.wav"))
      (dolist (off '(nil ""))
        (let ((transcripto-whisper-cpp-default-prompt off))
          (expect (member "--prompt" (transcripto-whisper-cpp-command
                                      (transcripto-whisper-cpp-test--job wav) wav))
                  :to-be nil)
          (expect (transcripto-whisper-cpp-test--value
                   (transcripto-whisper-cpp-command
                    (transcripto-whisper-cpp-test--job wav :prompt "Emacs") wav)
                   "--prompt")
                  :to-equal "Emacs")))))

  (it "puts the cue length before the split-on-word switch"
    (let ((argv (transcripto-whisper-cpp-test--argv :max-len 40)))
      (expect (transcripto-whisper-cpp-test--value argv "-ml") :to-equal "40")
      (expect (member "-sow" (member "-ml" argv)) :to-be-truthy)))

  (it "adds the flag of each option and changes nothing else in the argv"
    (spy-on 'transcripto-whisper-cpp--vocabulary)
    (tc/checking "argv" 200 [options (s/gen :transcripto/options)]
      (let ((lines (lambda (&rest first)
                     (concat (string-join (apply #'transcripto-whisper-cpp-test--argv (append first options)) "\n")
                             "\n"))))
        (expect (funcall lines) :to-equal (funcall lines :cues nil :captions nil))
        (pcase-dolist (`(,key . ,flags) '((:translate . "-tr\n")
                                          (:vad . "--vad\n-vm\n/models/ggml-silero-v5.1.2.bin\n")
                                          (:offset . "-ot\n%d\n") (:duration . "-d\n%d\n") (:max-len . "-ml\n%d\n")))
          (when-let* ((value (plist-get options key))
                      (flags (format flags value)))
            (expect (funcall lines) :to-match (regexp-quote flags))
            (expect (string-replace flags "" (funcall lines)) :to-equal (funcall lines key nil)))))))

  (it "derives the output base from the wav path"
    (let ((transcripto-whisper-cpp-model-directory "/models"))
      (expect (transcripto-whisper-cpp-test--value
               (transcripto-whisper-cpp-command
                (transcripto-whisper-cpp-test--job "/tmp/media/a.b/clip.wav")
                "/tmp/media/a.b/clip.wav")
               "-of")
              :to-equal "/tmp/media/a.b/clip"))))

;;; Models

(describe "transcripto-whisper-cpp-model-file"
  (it "maps a name to ggml-NAME.bin in the model directory"
    (let ((transcripto-whisper-cpp-model-directory "/models"))
      (expect (transcripto-whisper-cpp-model-file "large-v3-turbo")
              :to-equal "/models/ggml-large-v3-turbo.bin"))))

(describe "transcripto-whisper-cpp-vad-model-file"
  (it "resolves a bare file name in the model directory"
    (let ((transcripto-whisper-cpp-model-directory "/models")
          (transcripto-whisper-cpp-vad-model "ggml-silero-v5.1.2.bin"))
      (expect (transcripto-whisper-cpp-vad-model-file)
              :to-equal "/models/ggml-silero-v5.1.2.bin")))

  (it "keeps an absolute path"
    (let ((transcripto-whisper-cpp-model-directory "/models")
          (transcripto-whisper-cpp-vad-model "/elsewhere/vad.bin"))
      (expect (transcripto-whisper-cpp-vad-model-file) :to-equal "/elsewhere/vad.bin"))))

(describe "transcripto-whisper-cpp-models"
  (it "lists the ggml models on disk, without the VAD model or partial downloads"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (dolist (name '("ggml-base.en.bin" "ggml-large-v3-turbo.bin"
                      "ggml-silero-v5.1.2.bin" "ggml-medium.bin.part" "notes.txt"))
        (write-region "" nil (expand-file-name name dir) nil 'silent))
      (let ((transcripto-whisper-cpp-model-directory dir)
            (transcripto-whisper-cpp-vad-model "ggml-silero-v5.1.2.bin"))
        (expect (transcripto-whisper-cpp-models) :to-equal '("base.en" "large-v3-turbo")))))

  (it "is nil for a missing directory"
    (let ((transcripto-whisper-cpp-model-directory "/nonexistent/transcripto"))
      (expect (transcripto-whisper-cpp-models) :to-be nil))))

(describe "transcripto-whisper-cpp-model-catalog"
  (it "holds the default model"
    (expect (member transcripto-whisper-cpp-default-model transcripto-whisper-cpp-model-catalog)
            :to-be-truthy)))

(describe "transcripto-whisper-cpp-available-p"
  (it "probes the program name"
    (let ((transcripto-whisper-cpp-program "transcripto-no-such-program"))
      (expect (transcripto-whisper-cpp-available-p) :to-be nil))
    (let ((transcripto-whisper-cpp-program "sh"))
      (expect (transcripto-whisper-cpp-available-p) :to-be t))))

(describe "whisper-cpp registration"
  (it "registers under the default backend name with every capability"
    (let ((backend (transcripto-get-backend 'whisper-cpp)))
      (expect backend :to-be-truthy)
      (expect transcripto-backend :to-equal 'whisper-cpp)
      (expect (transcripto-backend-capabilities backend)
              :to-equal '(language translate prompt vad time-range max-len))
      (expect (transcripto-backend-command backend) :to-be #'transcripto-whisper-cpp-command)
      (expect (transcripto-backend-parse backend) :to-be #'transcripto-whisper-cpp-parse))))

;;; Parsing

(describe "transcripto-whisper-cpp--read-json"
  (it "reads what whisper-cli writes in the shape the parser expects"
    (expect (transcripto-whisper-cpp--read-json transcripto-whisper-cpp-test--fixture)
            :to-conform-to :whisper/document)))

(describe "transcripto-whisper-cpp-parse"
  (it "returns the segments whisper-cli wrote, their texts trimmed"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (tc/checking "json" (:num-tests 100 :max-size 20) [segments (s/gen :transcripto/segments)]
        (let ((tuples (transcripto-whisper-cpp-test--tuples segments))
              (coding-system-for-write 'utf-8-unix)
              (json-encoding-pretty-print nil))
          (with-temp-file (expand-file-name "talk.json" dir)
            (insert (json-encode
                     `((result . ((language . "en")))
                       (transcription
                        . ,(vconcat
                            (mapcar (pcase-lambda (`(,start ,end ,text))
                                      `((offsets . ((from . ,start) (to . ,end))) (text . ,text)))
                                    tuples)))))))
          (expect (transcripto-whisper-cpp-test--tuples
                   (transcripto-whisper-cpp-parse
                    (transcripto-whisper-cpp-test--job (expand-file-name "talk.wav" dir))))
                  :to-equal (mapcar (pcase-lambda (`(,start ,end ,text)) (list start end (string-trim text)))
                                    tuples))))))

  (it "reads offsets and trimmed text from the JSON next to the wav"
    (let ((segments (cdr (transcripto-whisper-cpp-test--parse '(:language "en")))))
      (expect (length segments) :to-equal 6)
      (expect (transcripto-whisper-cpp-test--tuples (seq-take segments 2))
              :to-equal '((0 1590 "And so my fellow") (1590 5030 "Americans, ask not")))
      (expect (transcripto-segment-text (car (last segments))) :to-equal "your country.")))

  (it "records the detected language when the job asked for auto"
    (let ((job (car (transcripto-whisper-cpp-test--parse '(:language "auto")))))
      (expect (plist-get (transcripto-job-options job) :detected-language) :to-equal "en")))

  (it "records the detected language when auto comes from `transcripto-language'"
    (let ((job (car (transcripto-whisper-cpp-test--parse nil "auto"))))
      (expect (plist-get (transcripto-job-options job) :detected-language) :to-equal "en")))

  (it "records it on the job alone, not in an options list that other jobs share"
    (let ((options (list :language "auto")))
      (transcripto-whisper-cpp-test--parse options)
      (expect options :to-equal '(:language "auto"))))

  (it "leaves the options alone when the job named a language"
    (let ((job (car (transcripto-whisper-cpp-test--parse '(:language "en")))))
      (expect (plist-member (transcripto-job-options job) :detected-language) :to-be nil)))

  (it "feeds the writers a text that merges back into the sentence"
    (let ((segments (cdr (transcripto-whisper-cpp-test--parse '(:language "en")))))
      (expect (transcripto-render 'txt segments)
              :to-equal (concat "And so my fellow Americans, ask not what your country "
                                "can do for you, ask what you can do for your country.\n")))))

;;; Downloads

(describe "transcripto-whisper-cpp-download-model"
  (before-each (setq inhibit-message t))
  (after-each (setq inhibit-message nil))

  (it "starts curl on the model URL into a .part file"
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory dir))
        (expect (transcripto-whisper-cpp-download-model "tiny.en") :to-be 'fake-process)
        (let ((args (spy-calls-args-for 'make-process 0)))
          (expect (plist-get args :name) :to-equal "transcripto-download")
          (expect (plist-get args :command)
                  :to-equal (list "curl" "--location" "--fail" "--silent" "--show-error"
                                  "--output" (expand-file-name "ggml-tiny.en.bin.part" dir)
                                  "https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-tiny.en.bin"))))))

  (it "sends what curl prints through the log filter, not a process buffer"
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory dir))
        (transcripto-whisper-cpp-download-model "tiny.en")
        (let ((args (spy-calls-args-for 'make-process 0)))
          (expect (plist-get args :filter) :to-be #'transcripto--process-filter)
          (expect (plist-member args :buffer) :to-be nil)))))

  (it "keeps a model already on disk, and says so, unless forced"
    (spy-on 'make-process :and-return-value 'fake-process)
    (spy-on 'message :and-return-value "shown")
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory dir)
            (file (expand-file-name "ggml-tiny.en.bin" dir)))
        (write-region "" nil file nil 'silent)
        (expect (transcripto-whisper-cpp-download-model "tiny.en") :to-be nil)
        (expect 'make-process :not :to-have-been-called)
        (expect 'message :to-have-been-called-with "transcripto: %s is already there" file)
        (expect (transcripto-whisper-cpp-download-model "tiny.en" 'force) :to-be 'fake-process))))

  (it "reads the name with the default model offered, and the force flag from the prefix argument"
    (spy-on 'completing-read :and-return-value "tiny.en")
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory dir)
            (transcripto-whisper-cpp-default-model "base"))
        (write-region "" nil (expand-file-name "ggml-tiny.en.bin" dir) nil 'silent)
        (expect (call-interactively #'transcripto-whisper-cpp-download-model) :to-be nil)
        (expect (car (last (spy-calls-args-for 'completing-read 0))) :to-equal "base")
        (let ((current-prefix-arg '(4)))
          (expect (call-interactively #'transcripto-whisper-cpp-download-model) :to-be 'fake-process)))))

  (it "creates the model directory"
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory (expand-file-name "nested/models" dir)))
        (transcripto-whisper-cpp-download-model "tiny")
        (expect (file-directory-p transcripto-whisper-cpp-model-directory) :to-be t)))))

(describe "transcripto-whisper-cpp-download-vad-model"
  (before-each (setq inhibit-message t))
  (after-each (setq inhibit-message nil))

  (it "fetches the silero model into the model directory"
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((transcripto-whisper-cpp-model-directory dir)
            (transcripto-whisper-cpp-vad-model "ggml-silero-v5.1.2.bin"))
        (expect (transcripto-whisper-cpp-download-vad-model) :to-be 'fake-process)
        (let ((command (plist-get (spy-calls-args-for 'make-process 0) :command)))
          (expect (car (last command)) :to-equal transcripto-whisper-cpp-vad-model-url)
          (expect (transcripto-whisper-cpp-test--value command "--output")
                  :to-equal (expand-file-name "ggml-silero-v5.1.2.bin.part" dir))))))

  (it "keeps a model already on disk, and says so, unless forced"
    (spy-on 'make-process :and-return-value 'fake-process)
    (spy-on 'message :and-return-value "shown")
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let* ((transcripto-whisper-cpp-model-directory dir)
             (transcripto-whisper-cpp-vad-model "vad.bin")
             (file (expand-file-name "vad.bin" dir)))
        (write-region "" nil file nil 'silent)
        (expect (transcripto-whisper-cpp-download-vad-model) :to-be nil)
        (expect 'make-process :not :to-have-been-called)
        (expect 'message :to-have-been-called-with "transcripto: %s is already there" file)
        (expect (transcripto-whisper-cpp-download-vad-model 'force) :to-be 'fake-process)))))

(defun transcripto-whisper-cpp-test--clear-log ()
  "Empty the `*transcripto*' buffer so a spec reads only its own lines."
  (with-current-buffer (get-buffer-create "*transcripto*")
    (let ((inhibit-read-only t)) (erase-buffer))))

(describe "transcripto-whisper-cpp--finish-download"
  (before-each (setq inhibit-message t) (transcripto-whisper-cpp-test--clear-log))
  (after-each (setq inhibit-message nil))

  (it "renames the part file after a clean exit and logs it"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (write-region "weights" nil part nil 'silent)
        (transcripto-whisper-cpp-test--finish '("true") part file)
        (expect (file-exists-p file) :to-be t)
        (expect (file-exists-p part) :to-be nil)
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match (regexp-quote (concat "downloaded " file))))))

  (it "replaces the model it was forced to fetch again"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (write-region "old" nil file nil 'silent)
        (write-region "new" nil part nil 'silent)
        (transcripto-whisper-cpp-test--finish '("true") part file)
        (expect (with-temp-buffer (insert-file-contents file) (buffer-string)) :to-equal "new"))))

  (it "drops the part file after a failure"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (write-region "half" nil part nil 'silent)
        (transcripto-whisper-cpp-test--finish '("false") part file)
        (expect (file-exists-p file) :to-be nil)
        (expect (file-exists-p part) :to-be nil))))

  (it "names the last line curl printed in the failure"
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (transcripto-whisper-cpp-test--finish
         '("sh" "-c" "echo 'curl: (56) The requested URL returned error: 404' >&2; exit 56")
         part file)
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match (regexp-quote
                           "download of ggml-x.bin failed (exited abnormally with code 56: curl: (56) The requested URL returned error: 404)")))))

  (it "fetches once more when curl died by a signal and a retry URL is given"
    (spy-on 'transcripto-whisper-cpp--download)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (write-region "half" nil part nil 'silent)
        (transcripto-whisper-cpp-test--finish
         transcripto-whisper-cpp-test--killed-command part file "https://x/ggml-x.bin")
        (expect 'transcripto-whisper-cpp--download
                :to-have-been-called-with "https://x/ggml-x.bin" file t)
        (expect (file-exists-p part) :to-be nil)
        ;; Emacs spells the event "killed: 9" on macOS and "killed" on Linux
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match "download of ggml-x\\.bin died (killed\\(: 9\\)?), retrying once"))))

  (it "asks the user to run the download again when the retry dies too"
    (spy-on 'transcripto-whisper-cpp--download)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (transcripto-whisper-cpp-test--finish
         transcripto-whisper-cpp-test--killed-command part file)
        (expect 'transcripto-whisper-cpp--download :not :to-have-been-called)
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match "download of ggml-x\\.bin failed (killed\\(: 9\\)?), run the download again"))))

  (it "leaves a curl error alone even with a retry URL"
    (spy-on 'transcripto-whisper-cpp--download)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((part (expand-file-name "ggml-x.bin.part" dir))
            (file (expand-file-name "ggml-x.bin" dir)))
        (transcripto-whisper-cpp-test--finish '("false") part file "https://x/ggml-x.bin")
        (expect 'transcripto-whisper-cpp--download :not :to-have-been-called)
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match "download of ggml-x.bin failed (exited abnormally with code 1)\n")))))

(describe "transcripto-whisper-cpp--download"
  (before-each (setq inhibit-message t) (transcripto-whisper-cpp-test--clear-log))
  (after-each (setq inhibit-message nil))

  (it "arms the sentinel with the URL for one retry, and not on the retry"
    (spy-on 'make-process :and-return-value 'fake-process)
    (spy-on 'transcripto-whisper-cpp--finish-download)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((file (expand-file-name "ggml-x.bin" dir)))
        (transcripto-whisper-cpp--download "https://x/ggml-x.bin" file)
        (funcall (plist-get (spy-calls-args-for 'make-process 0) :sentinel) 'first "killed: 9\n")
        (expect (spy-calls-args-for 'transcripto-whisper-cpp--finish-download 0)
                :to-equal (list 'first "killed: 9\n" (concat file ".part") file "https://x/ggml-x.bin"))
        (transcripto-whisper-cpp--download "https://x/ggml-x.bin" file t)
        (funcall (plist-get (spy-calls-args-for 'make-process 1) :sentinel) 'second "killed: 9\n")
        (expect (spy-calls-args-for 'transcripto-whisper-cpp--finish-download 1)
                :to-equal (list 'second "killed: 9\n" (concat file ".part") file nil)))))

  (it "logs the URL for the first attempt only"
    (spy-on 'make-process :and-return-value 'fake-process)
    (transcripto-whisper-cpp-test-with-temp-dir dir
      (let ((file (expand-file-name "ggml-x.bin" dir)))
        (transcripto-whisper-cpp--download "https://x/ggml-x.bin" file t)
        (expect (with-current-buffer "*transcripto*" (buffer-string)) :not :to-match "downloading")
        (transcripto-whisper-cpp--download "https://x/ggml-x.bin" file)
        (expect (with-current-buffer "*transcripto*" (buffer-string))
                :to-match "downloading https://x/ggml-x.bin\n")))))

(provide 'transcripto-whisper-cpp-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-whisper-cpp-tests.el ends here
