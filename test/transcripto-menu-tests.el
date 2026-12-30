;;; transcripto-menu-tests.el --- Tests for the transcripto menu and queue panel -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the menu rendered in batch through transient's own
;;  objects, the mapping from menu arguments to jobs, the prerequisite
;;  lines, the entry commands, and the queue panel with its parser.
;;  `transient-setup' and the queue are spied on, so nothing runs and no
;;  menu is displayed.
;;
;;; Code:

(require 'buttercup)
(require 'dired)
(require 'spec-test)
(require 'test-check)
(require 'transcripto-menu)
(require 'transcripto-specs)

;;; Helpers

(defmacro transcripto-menu-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun transcripto-menu-test--touch (dir &rest names)
  "Create empty files called NAMES inside DIR and return their paths."
  (mapcar (lambda (name)
            (let ((file (expand-file-name name dir)))
              (make-directory (file-name-directory file) t)
              (write-region "" nil file nil 'silent)
              file))
          names))

(defun transcripto-menu-test--catch-failures ()
  "Let a failure inside transient's code fail the spec that runs.
transient puts a debugger of its own around that code, which would end
the whole run instead."
  (spy-on 'transient--exit-and-debug :and-call-fake #'buttercup--debugger))

(defmacro transcripto-menu-test-with-setup (dir &rest body)
  "Run BODY with an empty queue, every program found and the models in DIR."
  (declare (indent 1))
  `(transcripto-menu-test-with-temp-dir ,dir
     (transcripto-menu-test--catch-failures)
     (transcripto-menu-test--touch ,dir "ggml-large-v3-turbo.bin" "ggml-base.bin" "ggml-silero-v5.1.2.bin")
     (let ((transcripto--queue nil)
           (transcripto--current nil)
           (transcripto--process nil)
           (transcripto-queue-update-hook nil)
           (transcripto-whisper-cpp-program "true")
           (transcripto-ffmpeg-program "true")
           (transcripto-ytdlp-program "true")
           (transcripto-whisper-cpp-model-directory ,dir)
           (transcripto-whisper-cpp-default-model "large-v3-turbo")
           (transcripto-url-output-directory "/dl/")
           (transcripto-formats '(srt txt))
           (transcripto-language "auto")
           (transcripto-cue-width 42)
           (transcripto-cues 'paragraph)
           (transcripto-skip-silence t)
           (transient-values nil)
           (inhibit-message t))
       (unwind-protect (progn ,@body)
         (setq transient--prefix nil
               transient--layout nil
               transient--suffixes nil)))))

(defun transcripto-menu-test--render (&optional prefix)
  "Return the text of the menu of PREFIX, `transcripto' by default."
  (transient--init-objects (or prefix 'transcripto))
  (with-temp-buffer
    (transient--insert-groups)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun transcripto-menu-test--inapt-p (command)
  "Return non-nil when the suffix COMMAND of the initialized menu is greyed."
  (oref (seq-find (lambda (obj) (eq (oref obj command) command)) transient--suffixes) inapt))

(defun transcripto-menu-test--value (command)
  "Return the value of the infix COMMAND of the initialized menu."
  (oref (seq-find (lambda (obj) (eq (oref obj command) command)) transient--suffixes) value))

(defun transcripto-menu-test--draft (source &rest slots)
  "Add a draft on SOURCE with SLOTS and return it."
  (let ((job (apply #'transcripto-job-for-source source slots)))
    (unless (transcripto-job-status job)
      (setf (transcripto-job-status job) 'draft))
    (setq transcripto--queue (append transcripto--queue (list job)))
    job))

(defvar transcripto-menu-test--args
  '("--model=base" "--language=fr" "--translate" "--vocabulary=/v.txt" "--vad"
    "--cues=sentence" "--srt" "--org" "--output=/out/" "--after=copy"
    "--overwrite" "--captions=any")
  "Every option set, the way `transient-args' hands them over.")

;;; Rendering

(describe "the menu"
  (it "shows an empty queue and greys RET"
    (transcripto-menu-test-with-setup dir
      (let ((text (transcripto-menu-test--render)))
        (expect text :to-match "\\`Queue: empty, press e to add sources\n")
        (expect text :to-match "\n RET transcribe    e queue    n dry run    l log    K cancel queue    M models")
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be t)
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu-dry-run) :to-be t)
        (expect (transcripto-menu-test--inapt-p 'transcripto-cancel) :to-be t))))

  (it "binds the <return> event next to RET, hidden and under the same gate"
    (transcripto-menu-test-with-setup dir
      (let ((text (transcripto-menu-test--render))
            (map (transient--make-transient-map))
            (gates (lambda ()
                     (mapcar (lambda (obj) (oref obj inapt))
                             (seq-filter (lambda (obj) (eq (oref obj command) 'transcripto-menu-transcribe))
                                         transient--suffixes)))))
        (expect (lookup-key map (kbd "RET")) :to-be 'transcripto-menu-transcribe)
        (expect (lookup-key map [return]) :to-be 'transcripto-menu-transcribe)
        (expect text :not :to-match "<return>")
        (expect (funcall gates) :to-equal '(t t))
        (transcripto-menu-test--draft "/media/a.mp4")
        (transcripto-menu-test--render)
        (expect (funcall gates) :to-equal '(nil nil)))))

  (it "binds each key to the command its label names"
    (transcripto-menu-test-with-setup dir
      (pcase-dolist (`(,prefix . ,keys)
                     '((transcripto
                        ("e" . transcripto-menu-edit-queue) ("n" . transcripto-menu-dry-run) ("l" . transcripto-log)
                        ("K" . transcripto-cancel) ("M" . transcripto-models)
                        ("-m" . transcripto-menu--model-infix) ("-l" . transcripto-menu--language)
                        ("-t" . transcripto-menu--translate) ("-p" . transcripto-menu--vocabulary)
                        ("-s" . transcripto-menu--skip-silence) ("-c" . transcripto-menu--cues)
                        ("-o" . transcripto-menu--output) ("-a" . transcripto-menu--after)
                        ("-F" . transcripto-menu--overwrite) ("-e" . transcripto-menu--captions)
                        ("s" . transcripto-menu--srt) ("v" . transcripto-menu--vtt)
                        ("t" . transcripto-menu--txt) ("o" . transcripto-menu--org))
                       (transcripto-models
                        ("d" . transcripto-whisper-cpp-download-model)
                        ("v" . transcripto-whisper-cpp-download-vad-model)
                        ("s" . transcripto-menu-set-default-model)
                        ("c" . transcripto-menu-set-model-directory)
                        ("o" . transcripto-menu-open-model-directory))))
        (transcripto-menu-test--render prefix)
        (let ((map (transient--make-transient-map)))
          (expect (mapcar (lambda (key) (cons (car key) (lookup-key map (kbd (car key))))) keys)
                  :to-equal keys)))))

  (it "offers the models on disk next to the catalog, each once"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--touch dir "ggml-my-tuned.bin")
      (transcripto-menu-test--render)
      (let ((choices (funcall (oref (seq-find (lambda (obj) (eq (oref obj command) 'transcripto-menu--model-infix))
                                              transient--suffixes)
                                    choices))))
        (expect choices :to-contain "my-tuned")
        (expect (seq-difference transcripto-whisper-cpp-model-catalog choices) :to-be nil)
        (expect (delete-dups (copy-sequence choices)) :to-equal choices))))

  (it "greys translation, with the reason, for the models that cannot do it"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (pcase-dolist (`(,model ,label ,inapt)
                     '(("base" "translate to English +-F" nil)
                       ("tiny.en" "translate to English (English-only model) " t)
                       ("large-v3-turbo" "translate to English (turbo cannot) " t)))
        (let ((transcripto-whisper-cpp-default-model model))
          (expect (transcripto-menu-test--render) :to-match (concat "\n -t " label))
          (expect (and (transcripto-menu-test--inapt-p 'transcripto-menu--translate) t) :to-be inapt)))))

  (it "quotes up to three unfinished items and counts more"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (transcripto-menu-test--draft "https://x.com/v")
      (expect (transcripto-menu-test--render)
              :to-match "\\`Queue: \"/media/a.mp4\" \"https://x.com/v\"\n")
      (transcripto-menu-test--draft "/media/b.mp4")
      (transcripto-menu-test--draft "/media/c.mp4" :status 'done)
      (expect (transcripto-menu-test--render) :to-match "\\`Queue: \"/media/a.mp4\" \"https://x.com/v\" \"/media/b.mp4\"\n")
      (transcripto-menu-test--draft "/media/d.mp4")
      (let ((text (transcripto-menu-test--render)))
        (expect text :to-match "\\`Queue: 4 items\n")
        (expect text :to-match " RET transcribe 3 files and 1 URL ")
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be nil))))

  (it "renders the two option columns with the defaults greyed in the labels"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (let ((text (transcripto-menu-test--render)))
        (expect text :to-match "\nRecognition +Output\n")
        (expect text :to-match "\n -m model: large-v3-turbo +-o write to: next to each file\n")
        (expect text :to-match "\n -l language: auto +-a afterwards: open\n")
        (expect text :to-match "\n -t translate to English (turbo cannot) +-F overwrite existing\n")
        (expect text :to-match "\n -p vocabulary: none +-e site captions: the uploader's, if any\n")
        (expect text :to-match "\n -s skip silence\n")
        (expect text :to-match "\n -c cues: paragraph\n")
        (expect text :to-match "\nFormats +s srt +v vtt +t txt +o org *\n")
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu--translate) :to-be t)
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu--captions) :to-be t)
        (expect (transcripto-menu-test--value 'transcripto-menu--skip-silence) :to-equal "--vad")
        (expect (mapcar #'transcripto-menu-test--value
                        '(transcripto-menu--srt transcripto-menu--vtt transcripto-menu--txt transcripto-menu--org))
                :to-equal '("--srt" nil "--txt" nil)))))

  (it "shows the vocabulary file abbreviated in its label"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (let ((proto (get 'transcripto 'transient--prefix)))
        (unwind-protect
            (progn
              (oset proto value (list "--srt" (concat "--vocabulary=" (expand-file-name "jargon.txt" "~"))))
              (expect (transcripto-menu-test--render) :to-match "\n -p vocabulary: ~/jargon.txt +-e ")
              (oset proto value (list "--srt" "--vocabulary=/a/rather/long/directory/name/for/the/label/jargon.txt"))
              (expect (transcripto-menu-test--render) :to-match "\n -p vocabulary: …y/name/for/the/label/jargon.txt +-e "))
          (slot-makeunbound proto 'value)))))

  (it "greys RET while no format is on"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (let ((transcripto-formats nil))
        (let ((text (transcripto-menu-test--render)))
          (expect text :to-match "\n ! no output format is on: press s, v, t or o\n")
          (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be t)))
      (expect (transcripto-menu-test--render) :not :to-match "\n !")
      (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be nil)))

  (it "starts skip silence off when `transcripto-skip-silence' is off"
    (transcripto-menu-test-with-setup dir
      (let ((transcripto-skip-silence nil))
        (expect (transcripto-menu--default-value)
                :to-equal '("--srt" "--txt" "--captions=uploader"))
        (transcripto-menu-test--render)
        (expect (transcripto-menu-test--value 'transcripto-menu--skip-silence) :to-be nil))))

  (it "starts model, language and cues unset, so the first press prompts"
    ;; transient unsets a valued option on the first press and prompts
    ;; on the second, so the defaults live in the labels, not the value
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (expect (transcripto-menu--default-value)
              :to-equal '("--srt" "--txt" "--vad" "--captions=uploader"))
      (let ((transcripto-language "fr")
            (transcripto-cues 'sentence))
        (let ((text (transcripto-menu-test--render)))
          (expect text :to-match "\n -m model: large-v3-turbo ")
          (expect text :to-match "\n -l language: fr ")
          (expect text :to-match "\n -c cues: sentence\n")))
      (spy-on 'transient--show)
      (spy-on 'completing-read :and-return-value "base")
      (let ((model (seq-find (lambda (obj) (eq (oref obj command) 'transcripto-menu--model-infix))
                             transient--suffixes)))
        (expect (oref model value) :to-be nil)
        (expect (transient-infix-read model) :to-equal "base")
        (expect (car (spy-calls-args-for 'completing-read 0)) :to-equal "Model: ")
        (expect (cadr (spy-calls-args-for 'completing-read 0)) :to-contain "base"))))

  (it "comes back from the panel with its values even after a set value exists"
    ;; `transient-resume' hands the suspended value to `transient-setup'
    ;; as :value; transient's own prefix class drops it once `C-x s' or
    ;; `C-x C-k' stored a value on the prototype.
    (let ((proto (get 'transcripto 'transient--prefix)))
      (unwind-protect
          (progn
            (oset proto value '("--model=small" "--srt" "--txt"))
            (let ((resumed (transient--init-prefix 'transcripto (list :value '("--cues=sentence" "--org"))))
                  (fresh (transient--init-prefix 'transcripto)))
              (expect (oref resumed value) :to-equal '("--cues=sentence" "--org"))
              (expect (oref fresh value) :to-equal '("--model=small" "--srt" "--txt"))
              ;; and C-x C-k in the resumed menu still means the settings' defaults
              (expect (transient-default-value resumed) :to-equal (transcripto-menu--default-value))))
        (slot-makeunbound proto 'value))))

  (it "shows `transcripto-output-directory' as the write-to default when it is set"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "https://x.com/v")
      (let ((transcripto-output-directory "/out/"))
        (expect (transcripto-menu-test--render) :to-match "-o write to: /out/\n"))))

  (it "changes the defaults and the caption gate for a URL draft"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "https://x.com/v")
      (let ((text (transcripto-menu-test--render)))
        (expect text :to-match "-o write to: /dl/\n")
        (expect text :to-match "-a afterwards: open\n")
        (expect text :to-match " RET transcribe 1 URL ")
        (expect (transcripto-menu-test--inapt-p 'transcripto-menu--captions) :to-be nil))
      (let ((proto (get 'transcripto 'transient--prefix)))
        (unwind-protect
            (progn
              (oset proto value '("--srt" "--captions=any"))
              (expect (transcripto-menu-test--render) :to-match "-e site captions: any, even auto-generated\n")
              (oset proto value '("--srt" "--captions=off"))
              (expect (transcripto-menu-test--render) :to-match "-e site captions: ignored, always transcribe\n"))
          (slot-makeunbound proto 'value)))))

  (it "names the running item and the waiting count"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4" :status 'running)
      (transcripto-menu-test--draft "/media/b.mp4" :status 'queued)
      (transcripto-menu-test--draft "/media/c.mp4")
      (let* ((transcripto--current (car transcripto--queue))
             (text (transcripto-menu-test--render)))
        (expect text :to-match "\\`Queue: \"/media/a.mp4\" \"/media/b.mp4\" \"/media/c.mp4\"\n transcribing \"/media/a.mp4\", 1 waiting\n")
        (expect text :to-match " RET transcribe 1 file ")
        (expect (transcripto-menu-test--inapt-p 'transcripto-cancel) :to-be nil))))

  (it "lists a missing program and greys RET until it is there"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "https://x.com/v")
      (let ((transcripto-ytdlp-program "transcripto-no-such-program"))
        (let ((text (transcripto-menu-test--render)))
          (expect text :to-match "\n ! transcripto-no-such-program is not on PATH, URL sources need it\n")
          (expect text :to-match " RET transcribe 1 URL ")
          (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be t)))
      (expect (transcripto-menu-test--render) :not :to-match "\n !")
      (expect (transcripto-menu-test--inapt-p 'transcripto-menu-transcribe) :to-be nil)))

  (it "turns RET into the models menu while a model is missing"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (let ((transcripto-whisper-cpp-default-model "tiny"))
        (let ((text (transcripto-menu-test--render))
              (map (transient--make-transient-map)))
          (expect text :to-match "\n ! model tiny is not downloaded: press RET or M\n")
          (expect text :to-match "\n RET models    e queue ")
          (expect text :not :to-match "transcribe")
          (expect (lookup-key map (kbd "RET")) :to-be 'transcripto-models)
          (expect (lookup-key map [return]) :to-be 'transcripto-models)
          (expect (seq-some (lambda (obj) (eq (oref obj command) 'transcripto-menu-transcribe))
                            transient--suffixes)
                  :to-be nil)))
      (let ((map (progn (transcripto-menu-test--render) (transient--make-transient-map))))
        (expect (lookup-key map (kbd "RET")) :to-be 'transcripto-menu-transcribe)
        (expect (lookup-key map [return]) :to-be 'transcripto-menu-transcribe))))

  (it "lists the models with their state in the models menu"
    (transcripto-menu-test-with-setup dir
      (let ((text (transcripto-menu-test--render 'transcripto-models)))
        (expect text :to-match (concat "\\`Models in " (regexp-quote (abbreviate-file-name dir)) "\n"))
        (expect text :to-match "\n tiny +75 MB  not downloaded\n")
        (expect text :to-match "\n base +142 MB  on disk\n")
        (expect text :to-match "\n large-v3-turbo +1.5 GB  on disk  (default)\n")
        (expect text :to-match "\n VAD (silero) +885 KB  on disk\n")
        (expect text :to-match "\n d download model…    v download VAD model    s set default model…    c set model directory…    o open in Dired"))))

  (it "changes the default model for the session"
    (transcripto-menu-test-with-setup dir
      (spy-on 'completing-read :and-return-value "base")
      (spy-on 'message)
      (call-interactively #'transcripto-menu-set-default-model)
      (expect (seq-take (spy-calls-args-for 'completing-read 0) 4)
              :to-equal '("Default model: " ("base" "large-v3-turbo") nil t))
      (expect transcripto-whisper-cpp-default-model :to-equal "base")
      (expect 'message :to-have-been-called-with
              "transcripto: default model is %s for this session; customize %s to keep it"
              "base" 'transcripto-whisper-cpp-default-model)))

  (it "changes the model directory for the session and opens it in Dired"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test-with-temp-dir other
        (transcripto-menu-test--touch other "ggml-tiny.bin")
        (spy-on 'read-directory-name :and-return-value other)
        (spy-on 'message)
        (call-interactively #'transcripto-menu-set-model-directory)
        (expect transcripto-whisper-cpp-model-directory :to-equal (expand-file-name other))
        (expect 'message :to-have-been-called-with
                "transcripto: models are read from %s for this session; customize %s to keep it"
                (abbreviate-file-name other) 'transcripto-whisper-cpp-model-directory)
        (expect (transcripto-menu-test--render 'transcripto-models)
                :to-match (concat "\\`Models in " (regexp-quote (abbreviate-file-name other)) "\n tiny +75 MB  on disk\n"))
        (let ((fresh (expand-file-name "fresh/models/" other)))
          (setq transcripto-whisper-cpp-model-directory fresh)
          (spy-on 'dired)
          (dotimes (_ 2) (transcripto-menu-open-model-directory))
          (expect (file-directory-p fresh) :to-be t)
          (expect 'dired :to-have-been-called-with fresh))
        (expect (oref (seq-find (lambda (obj) (eq (oref obj command) 'transcripto-menu-open-model-directory))
                                transient--suffixes)
                      transient)
                :to-be 'transient--do-quit-all)))))

(describe "transcripto-menu--draft-count-label"
  (it "counts the kinds of drafts there are"
    (transcripto-menu-test-with-setup dir
      (expect (transcripto-menu--draft-count-label) :to-be nil)
      (transcripto-menu-test--draft "/media/a.mp4")
      (expect (transcripto-menu--draft-count-label) :to-equal "1 file")
      (transcripto-menu-test--draft "https://x.com/v")
      (transcripto-menu-test--draft "https://x.com/w")
      (expect (transcripto-menu--draft-count-label) :to-equal "1 file and 2 URLs"))))

(describe "transcripto-menu--output-default"
  (it "names both places when files and URLs are drafted"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (transcripto-menu-test--draft "https://x.com/v")
      (expect (transcripto-menu--output-default) :to-equal "next to each file, URLs to /dl/"))))

(describe "transcripto-menu--tail"
  (it "keeps the end of a string that is too wide, as much as fits behind an ellipsis"
    (tc/checking "tail" 200
        [string (gen/fmap #'string-join (gen/list (gen/elements '("a" "/" "." "日本" "ñ"))))
         width (gen/choose 1 20)]
      (let ((tail (transcripto-menu--tail string width)))
        (if (<= (string-width string) width)
            (expect tail :to-equal string)
          (expect (string-width tail) :not :to-be-greater-than width)
          (expect (substring tail 0 1) :to-equal "…")
          (expect (string-suffix-p (substring tail 1) string) :to-be t)
          ;; one character more would not fit
          (expect (+ (string-width tail)
                     (string-width (substring string (- (length tail)) (- (length string) (1- (length tail))))))
                  :to-be-greater-than width))))))

(describe "transcripto-menu--switch-label"
  (it "lights the label of a switch that is on"
    (let ((obj (transient-switch :argument "--srt")))
      (oset obj value nil)
      (expect (get-text-property 0 'face (transcripto-menu--switch-label obj "srt")) :to-be nil)
      (oset obj value "--srt")
      (expect (get-text-property 0 'face (transcripto-menu--switch-label obj "srt"))
              :to-be 'transient-value))))

(describe "transcripto-menu-problems"
  (it "checks the programs, the model file and the VAD file"
    (transcripto-menu-test-with-setup dir
      (expect (transcripto-menu-problems) :to-be nil)
      (let ((transcripto-whisper-cpp-program "transcripto-no-such-program")
            (transcripto-ffmpeg-program "transcripto-no-such-ffmpeg"))
        (expect (transcripto-menu-problems)
                :to-equal '("transcripto-no-such-program is not on PATH"
                            "transcripto-no-such-ffmpeg is not on PATH")))
      (spy-on 'transcripto-menu--args :and-return-value '("--vad" "--model=base" "--srt"))
      (expect (transcripto-menu-problems) :to-be nil)
      (let ((transcripto-whisper-cpp-vad-model "ggml-nope.bin"))
        (expect (transcripto-menu-problems)
                :to-equal '("the VAD model for skip silence is not downloaded: press RET or M"))))))

;;; From the menu to jobs

(defconst transcripto-menu-test--choices
  '((:model ("--model=base" . "base") ("--model=tiny.en" . "tiny.en") (nil))
    (:language ("--language=fr" . "fr") (nil))
    (:translate ("--translate" . t) (nil))
    (:vocabulary-file ("--vocabulary=/my=notes.txt" . "/my=notes.txt") (nil))
    (:vad ("--vad" . t) (nil . :off))
    (:cues ("--cues=segment" . segment) ("--cues=paragraph" . paragraph) (nil))
    (:captions ("--captions=any" . any) ("--captions=uploader" . uploader) ("--captions=off") (nil . uploader))
    (:srt ("--srt" . srt) (nil))
    (:vtt ("--vtt" . vtt) (nil))
    (:txt ("--txt" . txt) (nil))
    (:org ("--org" . org) (nil))
    (:destination ("--output=/out=1/" . "/out=1/") (nil))
    (:after ("--after=copy" . copy) ("--after=insert" . insert) ("--after=nothing") (nil . open))
    (:force ("--overwrite" . t) (nil)))
  "What each key may be set to, (ARGUMENT . VALUE) each; a nil ARGUMENT is unset.")

(describe "transcripto-menu-apply"
  (it "turns any set of arguments into the settings they name, in any order"
    (tc/checking "arguments" 200
        [picks (apply #'gen/tuple (mapcar (lambda (key) (gen/elements (cdr key))) transcripto-menu-test--choices))
         turn (gen/choose 0 20)]
      (let* ((args (delq nil (mapcar #'car picks)))
             (cut (if args (mod turn (length args)) 0))
             (job (transcripto-menu-apply (transcripto-job-for-file "/media/a.mp4")
                                          (append (nthcdr cut args) (seq-take args cut))))
             (value (seq-mapn (lambda (key pick) (cons (car key) (cdr pick))) transcripto-menu-test--choices picks))
             (options (transcripto-job-options job)))
        (expect options :to-conform-to :transcripto/options)
        (dolist (key '(:model :language :translate :vocabulary-file :cues :captions))
          (expect (plist-get options key) :to-equal (alist-get key value))
          (expect (and (plist-member options key) t) :to-be (and (alist-get key value) t)))
        ;; the queue fills in a missing :vad, so an unset switch says so
        (expect (plist-member options :vad) :to-be-truthy)
        (expect (plist-get options :vad) :to-be (eq (alist-get :vad value) t))
        (expect (transcripto-job-formats job)
                :to-equal (seq-keep (lambda (key) (alist-get key value)) '(:srt :vtt :txt :org)))
        (expect (transcripto-job-destination job) :to-equal (alist-get :destination value))
        (expect (transcripto-job-after-action job) :to-be (alist-get :after value))
        (expect (transcripto-job-force job) :to-be (alist-get :force value)))))

  (it "keeps the formats of a job that has its own"
    (transcripto-menu-test-with-setup dir
      (let ((job (transcripto-menu-apply (transcripto-job-for-file "/media/a.mp4" :formats '(vtt))
                                         transcripto-menu-test--args)))
        (expect (transcripto-job-formats job) :to-equal '(vtt))))))

(describe "the after-action reader"
  (it "cycles through every choice from a writable buffer and skips insert from a read-only one"
    ;; The :around method of `transient-infix-read' redraws the menu,
    ;; which needs a live transient; there is none here.
    (spy-on 'transient--show)
    (transcripto-menu-test--catch-failures)
    (let ((obj (transcripto-menu-after :argument-format "--after=%s"
                                       :choices '("open" "insert" "copy" "nothing"))))
      (with-temp-buffer
        (let ((transient--original-buffer (current-buffer))
              (values nil))
          (oset obj value nil)
          (dotimes (_ 5)
            (oset obj value (transient-infix-read obj))
            (push (oref obj value) values))
          (expect (nreverse values)
                  :to-equal '("--after=open" "--after=insert" "--after=copy" "--after=nothing" nil))
          (setq buffer-read-only t)
          (oset obj value "--after=open")
          (expect (transient-infix-read obj) :to-equal "--after=copy")))))

  (it "keeps cycling -a, -e and -c across the refresh that re-reads the prefix value"
    ;; `:refresh-suffixes' rebuilds the prefix value from the suffixes
    ;; after every key and extracts each value again through group 1 of
    ;; `argument-regexp'; a group around the bare choice froze the cycle.
    (spy-on 'transient--show)
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--draft "https://x.com/v")
      (transient--init-objects 'transcripto)
      (let ((values nil))
        (dolist (command '(transcripto-menu--after transcripto-menu--captions transcripto-menu--cues))
          (let ((cycle nil))
            (dotimes (_ 5)
              (let ((obj (seq-find (lambda (obj) (eq (oref obj command) command)) transient--suffixes)))
                (transient-infix-set obj (transient-infix-read obj)))
              (oset transient--prefix value (transient--get-extended-value))
              (transient--init-objects)
              (push (oref (seq-find (lambda (obj) (eq (oref obj command) command)) transient--suffixes) value)
                    cycle))
            (push (nreverse cycle) values)))
        (expect (nreverse values)
                :to-equal '(("--after=open" "--after=insert" "--after=copy" "--after=nothing" nil)
                            ("--captions=any" nil "--captions=off" "--captions=uploader" "--captions=any")
                            ("--cues=segment" "--cues=sentence" "--cues=paragraph" nil "--cues=segment")))))))

;;; Actions

(describe "transcripto-menu-transcribe"
  (it "commits every draft with the arguments in effect"
    (transcripto-menu-test-with-setup dir
      (spy-on 'transient-args :and-return-value transcripto-menu-test--args)
      (spy-on 'transcripto-enqueue :and-call-fake #'identity)
      (let ((first (transcripto-menu-test--draft "/media/a.mp4"))
            (second (transcripto-menu-test--draft "https://x.com/v" :formats '(vtt)))
            (done (transcripto-menu-test--draft "/media/z.mp4" :status 'done)))
        (transcripto-menu-transcribe)
        (expect (car (spy-calls-args-for 'transcripto-enqueue 0)) :to-equal (list first second))
        (expect (transcripto-job-options first) :to-equal (transcripto-job-options second))
        (expect (transcripto-job-formats first) :to-equal '(srt org))
        (expect (transcripto-job-formats second) :to-equal '(vtt))
        (expect (transcripto-job-options done) :to-be nil)))))

(describe "transcripto-menu-dry-run"
  (it "hands the drafts, with the arguments applied, to the dry run"
    (transcripto-menu-test-with-setup dir
      (spy-on 'transient-args :and-return-value transcripto-menu-test--args)
      (spy-on 'transcripto-dry-run)
      (let ((draft (transcripto-menu-test--draft "/media/a.mp4")))
        (transcripto-menu-dry-run)
        (expect (car (spy-calls-args-for 'transcripto-dry-run 0)) :to-equal (list draft))
        (expect (transcripto-job-destination draft) :to-equal "/out/")
        (expect (transcripto-job-status draft) :to-equal 'draft)))))

(describe "transcripto-menu-edit-queue"
  (it "opens the panel with the formats switched on in the menu"
    (spy-on 'transient-args :and-return-value transcripto-menu-test--args)
    (spy-on 'transcripto-queue)
    (transcripto-menu-edit-queue)
    (expect 'transcripto-queue :to-have-been-called-with '("srt" "org"))))

;;; Entry commands

(defun transcripto-menu-test--opening ()
  "Call `transcripto' and return what it says about the sources it adds."
  (spy-on 'message)
  (call-interactively #'transcripto)
  (apply #'format (spy-calls-args-for 'message 0)))

(describe "transcripto"
  (before-each
    (spy-on 'transient-setup))

  (it "adds the sources of the context as drafts and opens the menu"
    (transcripto-menu-test-with-setup dir
      (spy-on 'message)
      (with-temp-buffer
        (setq buffer-file-name "/media/talk.mp4")
        (call-interactively #'transcripto)
        (setq buffer-file-name nil))
      (expect (mapcar #'transcripto-job-source-string (transcripto-drafts))
              :to-equal '("/media/talk.mp4"))
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "1 item" "this buffer" "")
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "says where the sources come from"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--touch dir "a.mp4" "b.mp4")
      (with-current-buffer (dired-noselect dir)
        (unwind-protect
            (progn
              (dired-mark-files-regexp "mp4\\'")
              (expect (transcripto-menu-test--opening) :to-equal "transcripto: 2 items from Dired marks"))
          (kill-buffer)))
      (with-temp-buffer
        (setq buffer-file-name "/notes/talk.org")
        (insert "https://a.com/1")
        (goto-char 3)
        (expect (transcripto-menu-test--opening) :to-equal "transcripto: 1 item from URL at point")
        (setq buffer-file-name nil)
        ;; a URL at point that is no source is not where they come from
        (erase-buffer)
        (insert "mailto:me@x.com")
        (goto-char 3)
        (let ((kill-ring '("https://b.com/2"))
              (interprogram-paste-function nil))
          (expect (transcripto-menu-test--opening) :to-equal "transcripto: 1 item from the kill ring")))))

  (it "opens the menu on an empty queue when the context offers nothing"
    (transcripto-menu-test-with-setup dir
      (let ((kill-ring nil) (interprogram-paste-function nil))
        (with-temp-buffer
          (call-interactively #'transcripto)))
      (expect (transcripto-jobs) :to-be nil)
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "counts the dropped lines of a region"
    (transcripto-menu-test-with-setup dir
      (spy-on 'message)
      (with-temp-buffer
        (insert "https://a.com/1\nnot a source\n  \nhttps://b.com/2\n")
        (let ((transient-mark-mode t))
          (push-mark (point-min) t t)
          (goto-char (point-max))
          (call-interactively #'transcripto)))
      (expect (length (transcripto-drafts)) :to-equal 2)
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "2 items" "the region"
              ", 1 line dropped"))))

(describe "transcripto-menu-add"
  (it "returns the drafts it added"
    (transcripto-menu-test-with-setup dir
      (let ((added (transcripto-menu-add '("/media/a.mp4" "/media/b.mp4") "a test")))
        (expect added :to-equal (transcripto-drafts))
        (expect (length added) :to-equal 2)))))

(describe "transcripto-directory"
  (before-each
    (spy-on 'transient-setup))

  (it "queues the media files of the directory, found recursively, and opens the menu"
    (transcripto-menu-test-with-setup dir
      (pcase-let ((`(,a ,_notes ,c) (transcripto-menu-test--touch dir "a.mp4" "notes.txt" "sub/c.wav")))
        (spy-on 'read-directory-name :and-return-value dir)
        (call-interactively #'transcripto-directory)
        (expect (mapcar #'transcripto-job-source-string (transcripto-drafts)) :to-equal (list a c))
        (expect 'transient-setup :to-have-been-called-with 'transcripto))))

  (it "takes a directory whose media all sit in its subdirectories"
    (transcripto-menu-test-with-setup dir
      (let ((files (transcripto-menu-test--touch dir "sub/c.wav")))
        (transcripto-directory dir)
        (expect (mapcar #'transcripto-job-source-string (transcripto-drafts)) :to-equal files))))

  (it "refuses a directory without media"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--touch dir "notes.txt")
      (expect (transcripto-directory dir) :to-throw 'user-error)
      (expect 'transient-setup :not :to-have-been-called))))

(describe "transcripto-url"
  (before-each
    (spy-on 'transient-setup))

  (it "queues a draft per URL and opens the menu"
    (transcripto-menu-test-with-setup dir
      (spy-on 'message)
      (transcripto-url '("https://a.com/1" "https://b.com/2"))
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "2 items" "the URLs" "")
      (transcripto-url '("https://c.com/3"))
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "1 item" "the URL" "")
      (expect (mapcar #'transcripto-job-source-string (transcripto-drafts))
              :to-equal '("https://a.com/1" "https://b.com/2" "https://c.com/3"))
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "reads its URLs interactively"
    (transcripto-menu-test-with-setup dir
      (spy-on 'transcripto-read-urls :and-return-value '("https://a.com/1"))
      (call-interactively #'transcripto-url)
      (expect (mapcar #'transcripto-job-source-string (transcripto-drafts))
              :to-equal '("https://a.com/1"))))

  (it "refuses to run without a URL"
    (expect (transcripto-url nil) :to-throw 'user-error)
    (expect 'transient-setup :not :to-have-been-called)))

;;; The queue panel

(defun transcripto-menu-test--panel-lines ()
  "Return the lines of the panel buffer, their tabs replaced by ` | '."
  (with-current-buffer transcripto-queue-buffer-name
    (mapcar (lambda (line) (replace-regexp-in-string "\t" " | " line))
            (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))))

(defun transcripto-menu-test--panel-goto (regexp)
  "Move to the first panel line matching REGEXP."
  (goto-char (point-min))
  (re-search-forward regexp)
  (beginning-of-line))

(defmacro transcripto-menu-test-with-panel (dir &rest body)
  "Run BODY in the panel opened on the queue of the setup, then kill it."
  (declare (indent 1))
  `(transcripto-menu-test-with-setup ,dir
     (spy-on 'transient-setup)
     (spy-on 'transient-resume)
     (unwind-protect
         (progn
           (transcripto-queue '("srt" "txt"))
           (with-current-buffer transcripto-queue-buffer-name ,@body))
       (when (get-buffer transcripto-queue-buffer-name)
         (kill-buffer transcripto-queue-buffer-name)))))

(defun transcripto-menu-test--fill-panel (text)
  "Make TEXT the panel's, with point at its start."
  (erase-buffer)
  (insert text)
  (goto-char (point-min)))

(defconst transcripto-menu-test--panel-row
  (gen/frequency
   [[4 (gen/fmap (lambda (fields) (string-join fields "\t"))
                 (gen/tuple (gen/elements '("/media/a.mp4" "https://x.com/v"))
                            (gen/elements '("a" "my talk" ""))
                            (gen/elements '("srt" "srt txt" ""))
                            (gen/elements '("draft" "done"))))]
    [1 (gen/elements '("/media/b.mp4" "/media/c.mp4\tc" "# source\tname" "" "  "))]])
  "Generator of panel lines: items with all fields or some, comments, blank ones.")

(defun transcripto-menu-test--item-p (row)
  "Return non-nil when the panel line ROW describes an item."
  (not (or (string-prefix-p "#" row) (string-blank-p row))))

(describe "the lines of the queue panel"
  (it "parse to entries or to a problem, never to an error"
    (transcripto-menu-test-with-setup dir
      (let ((transcripto-queue--default-formats '("srt" "txt"))
            (default-directory dir))
        (stest/checking 'transcripto-queue--parse-line '(:spec-test-check/opts (:num-tests 200))))))

  (it "say what is wrong with a directory that is missing or holds no media"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test--touch dir "notes/a.org")
      (let ((notes (expand-file-name "notes/" dir)))
        (expect (transcripto-queue--parse-line notes) :to-equal (concat "no media files in " notes))
        (expect (transcripto-queue--parse-line "/nowhere/raw/")
                :to-match "[Nn]o such file or directory, /nowhere/raw"))))

  (it "read back as the jobs they show"
    (transcripto-menu-test-with-panel dir
      (tc/checking "round trip" 100
          [jobs (gen/fmap
                 (lambda (jobs) (seq-uniq jobs (lambda (a b) (equal (aref a 0) (aref b 0)))))
                 (gen/list
                  (gen/tuple (gen/elements '("/media/a.mp4" "/media/ b .mp4" "/media/c d.mp4" "https://x.com/v"
                                             "https://x.com/w?list=1#x"))
                             (gen/elements '(nil "talk" "My talk"))
                             (gen/elements '(nil (org) (txt srt) (srt vtt txt org)))
                             (gen/elements '(draft queued running done failed skipped)))))]
        (setq transcripto--queue nil)
        (dolist (job jobs)
          (seq-let (source name formats status) job
            (transcripto-menu-test--draft source :name name :formats formats :status status)))
        (let ((snapshot (lambda ()
                          (mapcar (lambda (job)
                                    (list job (transcripto-job-name job) (transcripto-job-formats job)
                                          (transcripto-job-status job)))
                                  (transcripto-jobs)))))
          (let ((before (funcall snapshot)))
            (transcripto-queue--render)
            (setq transcripto--queue (transcripto-queue--parse-buffer))
            (expect (funcall snapshot) :to-equal before))))))

  (it "take no name from a file whose own begins or ends with a space"
    (transcripto-menu-test-with-setup dir
      (expect (transcripto-queue--parse-line "/media/ b .mp4\tb\torg\tdraft")
              :to-equal '(("/media/ b .mp4" nil (org))))))

  (it "change nothing in the queue when one of them is refused"
    (transcripto-menu-test-with-panel dir
      (let ((job (transcripto-menu-test--draft "/media/a.mp4" :name "talk")))
        (transcripto-menu-test--fill-panel "/media/a.mp4\trenamed\torg\tdraft\nhello world\n")
        (expect (transcripto-queue-submit) :to-throw 'user-error)
        (expect (transcripto-job-name job) :to-equal "talk")
        (expect (transcripto-job-formats job) :to-be nil)
        (expect (transcripto-jobs) :to-equal (list job)))))

  (it "keep point where it was when they are read"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--fill-panel "/media/a.mp4\n/media/b.mp4\n")
      (goto-char 5)
      (transcripto-queue--parse-buffer)
      (expect (point) :to-equal 5))))

(describe "a field edit in the queue panel"
  (it "sets the field on the item lines it covers and on no other line"
    (transcripto-menu-test-with-panel dir
      (tc/checking "edit" 200
          [rows (gen/not-empty (gen/list transcripto-menu-test--panel-row))
           place (gen/tuple gen/nat gen/nat)
           mark (gen/tuple gen/nat gen/nat)
           scope (gen/elements '(line region every-line))
           field (gen/elements '(1 2))]
        (transcripto-menu-test--fill-panel (concat (string-join rows "\n") "\n"))
        (let* ((transient-mark-mode t)
               (at (lambda (place)
                     (goto-char (point-min))
                     (forward-line (mod (aref place 0) (length rows)))
                     (+ (point) (mod (aref place 1) (1+ (- (line-end-position) (point)))))))
               (start (funcall at mark))
               (point (funcall at place))
               (covered (lambda (row)
                          (goto-char (point-min))
                          (forward-line row)
                          (pcase scope
                            ('every-line t)
                            ('region (and (< (line-beginning-position) (max start point))
                                          (<= (min start point) (line-end-position))))
                            ('line (<= (line-beginning-position) point (line-end-position))))))
               (covers (mapcar covered (number-sequence 0 (1- (length rows))))))
          (goto-char point)
          (if (and (eq scope 'region) (/= start point))
              (push-mark start t t)
            (deactivate-mark))
          (unless (and (eq scope 'region) (= start point))
            (transcripto-queue--set-field field "NEW" (eq scope 'every-line))
            (expect (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n")
                    :to-equal
                    (append (seq-mapn (lambda (row cover)
                                        (if (not (and cover (transcripto-menu-test--item-p row)))
                                            row
                                          (let ((fields (split-string row "\t")))
                                            (string-join
                                             (seq-map-indexed (lambda (old i) (if (= i field) "NEW" old))
                                                              (append fields (make-list (- 4 (length fields)) "")))
                                             "\t"))))
                                      rows covers)
                            '(""))))))))

  (it "leaves out the line at whose start the region ends"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--fill-panel "/media/a.mp4\ta\tsrt\n/media/b.mp4\tb\tsrt\n")
      (let ((transient-mark-mode t))
        (push-mark (point) t t)
        (forward-line 1)
        (transcripto-queue-set-formats '("org"))
        (expect (transcripto-menu-test--panel-lines)
                :to-equal '("/media/a.mp4 | a | org | " "/media/b.mp4 | b | srt")))))

  (it "names the item at point alone, whatever the region holds"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--fill-panel "/media/a.mp4\ta\n/media/b.mp4\tb\n")
      (let ((transient-mark-mode t))
        (push-mark (point-max) t t)
        (transcripto-queue-set-name " first ")
        (expect (transcripto-menu-test--panel-lines)
                :to-equal '("/media/a.mp4 | first |  | " "/media/b.mp4 | b")))))

  (it "offers the current name and refuses a line without an item"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--fill-panel "# source\tname\n/media/a.mp4\ttalk\n")
      (expect (transcripto-queue-set-name "x") :to-throw 'user-error '("Not on an item line"))
      (forward-line 1)
      (forward-char 3)
      (spy-on 'read-string :and-return-value "keynote")
      (call-interactively #'transcripto-queue-set-name)
      (expect 'read-string :to-have-been-called-with "Output name: " "talk")
      (expect (transcripto-menu-test--panel-lines)
              :to-equal '("# source | name" "/media/a.mp4 | keynote |  | "))))

  (it "reads the formats, every line with the prefix argument"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--fill-panel "/media/a.mp4\ta\tsrt\n/media/b.mp4\tb\tsrt\n")
      (spy-on 'completing-read-multiple :and-return-value '("txt" "org"))
      (call-interactively #'transcripto-queue-set-formats)
      (expect 'completing-read-multiple :to-have-been-called-with
              "Formats (empty for the menu's srt txt): " '("srt" "vtt" "txt" "org"))
      (expect (transcripto-menu-test--panel-lines)
              :to-equal '("/media/a.mp4 | a | txt org | " "/media/b.mp4 | b | srt"))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'transcripto-queue-set-formats))
      (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-equal "/media/b.mp4 | b | txt org | "))))

(describe "a move in the queue panel"
  (it "swaps the item with its neighbor, point along, and stops at any other line"
    (transcripto-menu-test-with-panel dir
      (tc/checking "move" 200
          [rows (gen/not-empty (gen/list transcripto-menu-test--panel-row))
           place (gen/tuple gen/nat gen/nat)
           down gen/boolean
           end (gen/elements '("\n" ""))]
        (transcripto-menu-test--fill-panel (concat (string-join rows "\n") end))
        (let* ((row (mod (aref place 0) (length rows)))
               (other (if down (1+ row) (1- row)))
               (line (nth row rows))
               (column (mod (aref place 1) (1+ (length line))))
               (moves (and (<= 0 other) (nth other rows)
                           (transcripto-menu-test--item-p line)
                           (transcripto-menu-test--item-p (nth other rows)))))
          (forward-line row)
          (forward-char column)
          (if down (transcripto-queue-move-down) (transcripto-queue-move-up))
          (expect (line-number-at-pos) :to-equal (1+ (if moves other row)))
          (expect (- (point) (line-beginning-position)) :to-equal column)
          (expect (split-string (string-trim-right (buffer-substring-no-properties (point-min) (point-max)) "\n+") "\n")
                  :to-equal
                  (split-string (string-trim-right
                                 (string-join (seq-map-indexed (lambda (old i)
                                                                 (cond ((not moves) old)
                                                                       ((= i row) (nth other rows))
                                                                       ((= i other) line)
                                                                       (t old)))
                                                               rows)
                                              "\n")
                                 "\n+")
                                "\n")))))))

(describe "a move past the ends of the queue panel"
  (it "changes nothing on the first line or on a last line without a newline"
    (transcripto-menu-test-with-panel dir
      (let ((text "/media/a.mp4\ta\n/media/b.mp4\tb"))
        (transcripto-menu-test--fill-panel text)
        (transcripto-queue-move-up)
        (expect (buffer-string) :to-equal text)
        (forward-line 1)
        (transcripto-queue-move-down)
        (expect (buffer-string) :to-equal text)))))

(describe "transcripto-queue--compute-columns"
  (it "fits each column to its widest field, within the bounds of the source column"
    (expect (transcripto-queue--compute-columns '(("a" "b" "c" "a long status"))) :to-equal '(10 16 25))
    (expect (transcripto-queue--compute-columns (list (list "a source" "a name" "srt vtt txt org" "draft")))
            :to-equal '(10 18 35))
    (expect (transcripto-queue--compute-columns (list (list (make-string 100 ?a) "b" "c" "d")))
            :to-equal '(74 80 89))))

(describe "the queue panel"
  (it "colors each status and leaves the tabs plain"
    (transcripto-menu-test-with-panel dir
      (let ((statuses '(draft queued running done failed skipped)))
        (dolist (status statuses)
          (transcripto-menu-test--draft (format "/media/%s.mp4" status) :status status))
        (transcripto-queue--render)
        (expect (mapcar (lambda (status)
                          (transcripto-menu-test--panel-goto (format "/%s\\.mp4" status))
                          (end-of-line)
                          (get-text-property (1- (point)) 'face))
                        statuses)
                :to-equal '(default shadow warning success error shadow))
        (search-backward "\t")
        (expect (get-text-property (point) 'face) :to-be nil))))

  (it "leaves a gap after a source that runs past the source column"
    (transcripto-menu-test-with-panel dir
      (dolist (width '(72 73 74 100))
        (transcripto-menu-test--draft (concat "/" (make-string (- width 5) ?a) ".mp4") :name "talk"))
      (transcripto-queue--render)
      (expect (mapcar (lambda (_)
                        (forward-line 1)
                        (search-forward "\t")
                        (prog1 (get-text-property (1- (point)) 'display) (beginning-of-line)))
                      (progn (goto-char (point-min)) (transcripto-jobs)))
              :to-equal '((space :align-to 74) (space :align-to 74) (space :width 2) (space :width 2)))))

  (it "keeps point on its line when it draws the queue again"
    (transcripto-menu-test-with-panel dir
      (dolist (file '("/media/a.mp4" "/media/b.mp4" "/media/c.mp4"))
        (transcripto-menu-test--draft file))
      (transcripto-queue--render)
      (expect (line-number-at-pos) :to-equal 2)
      (transcripto-menu-test--panel-goto "c\\.mp4")
      (transcripto-queue--render)
      (expect (line-number-at-pos) :to-equal 4)
      (goto-char (point-min))
      (transcripto-queue--render)
      (expect (line-number-at-pos) :to-equal 2)))

  (it "shows `transcripto-formats' when no menu opened it"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (let ((transcripto-formats '(vtt org)))
        (transcripto-queue)
        (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-equal "/media/a.mp4 | a | vtt org | draft"))))

  (it "names its keys in the header line, each bound to what it says"
    (transcripto-menu-test-with-panel dir
      (expect (substring-no-properties (string-join header-line-format))
              :to-equal " transcripto queue │ C-c C-c submit │ C-c C-k abort │ C-c C-f formats │ C-c C-n name │ M-up M-down move")
      (pcase-dolist (`(,key . ,command) '(("C-c C-c" . transcripto-queue-submit) ("C-c C-k" . transcripto-queue-abort)
                                          ("C-c C-f" . transcripto-queue-set-formats)
                                          ("C-c C-n" . transcripto-queue-set-name)
                                          ("M-<up>" . transcripto-queue-move-up)
                                          ("M-<down>" . transcripto-queue-move-down)
                                          ("TAB" . transcripto-queue-next-field)))
        (expect (key-binding (kbd key)) :to-be command))))

  (it "renders a comment row and one aligned line per job"
    (transcripto-menu-test-with-panel dir
      (expect (transcripto-menu-test--panel-lines) :to-equal '("# source | name | formats | status"))
      (transcripto-menu-test--draft "/media/a.mp4")
      (transcripto-menu-test--draft "https://x.com/v" :name "talk" :formats '(org) :status 'running)
      (transcripto-queue--render)
      (expect (transcripto-menu-test--panel-lines)
              :to-equal '("# source | name | formats | status"
                          "/media/a.mp4 | a | srt txt | draft"
                          "https://x.com/v | talk | org | running"))
      (expect transcripto-queue--columns :to-equal '(17 23 32))
      (expect (get-text-property (save-excursion (goto-char (point-min)) (forward-line 1)
                                                 (search-forward "\t") (1- (point)))
                                 'display)
              :to-equal '(space :align-to 17))
      (expect (buffer-modified-p) :to-be nil)
      (expect header-line-format :to-be-truthy)))

  (it "reads the lines back into the queue, keeping known jobs, and returns to the menu"
    (transcripto-menu-test-with-panel dir
      (spy-on 'transcripto--start-next)
      (let ((known (transcripto-menu-test--draft "/media/a.mp4" :status 'queued)))
        (transcripto-queue--render)
        (goto-char (point-max))
        (insert "https://x.com/v\n"
                "/media/b.mp4\tsecond\tvtt org\twhatever\n"
                "/media/a.mp4\n")
        (transcripto-queue-submit)
        (let ((jobs (transcripto-jobs)))
          (expect (mapcar #'transcripto-job-source-string jobs)
                  :to-equal '("/media/a.mp4" "https://x.com/v" "/media/b.mp4"))
          (expect (car jobs) :to-be known)
          (expect (mapcar #'transcripto-job-status jobs) :to-equal '(queued draft draft))
          (expect (mapcar #'transcripto-job-name jobs) :to-equal '(nil nil "second"))
          (expect (mapcar #'transcripto-job-formats jobs) :to-equal '(nil nil (vtt org))))
        (expect (get-buffer transcripto-queue-buffer-name) :to-be nil)
        (expect 'transient-setup :to-have-been-called-with 'transcripto))))

  (it "folds a name equal to the derived one and formats equal to the menu's back to nil"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--draft "/media/a.mp4" :name "custom" :formats '(org))
      (transcripto-queue--render)
      (transcripto-menu-test--panel-goto "a\\.mp4")
      (transcripto-queue-set-name "a")
      (transcripto-queue-set-formats '("srt" "txt"))
      (transcripto-queue-submit)
      (let ((job (car (transcripto-jobs))))
        (expect (transcripto-job-name job) :to-be nil)
        (expect (transcripto-job-formats job) :to-be nil))))

  (it "drops the lines that were deleted and expands a pasted directory"
    (transcripto-menu-test-with-panel dir
      (pcase-let ((`(,a ,b) (transcripto-menu-test--touch dir "raw/a.mp4" "raw/b.mp3")))
        (transcripto-menu-test--draft "/media/gone.mp4")
        (transcripto-queue--render)
        (transcripto-menu-test--panel-goto "gone")
        (delete-region (line-beginning-position) (line-beginning-position 2))
        (goto-char (point-max))
        (insert (expand-file-name "raw/" dir) "\tignored\torg\n")
        (transcripto-queue-submit)
        (expect (mapcar #'transcripto-job-source-string (transcripto-jobs)) :to-equal (list a b))
        (expect (mapcar #'transcripto-job-name (transcripto-jobs)) :to-equal '(nil nil))
        (expect (mapcar #'transcripto-job-formats (transcripto-jobs)) :to-equal '((org) (org))))))

  (it "refuses a bad line with point on it and keeps the queue"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (transcripto-queue--render)
      (goto-char (point-max))
      (insert "hello world\n" "/media/b.mp4\t\tpdf\n")
      (goto-char (point-min))
      (expect (transcripto-queue-submit) :to-throw 'user-error '("\"hello world\" is neither a URL nor a path"))
      (expect (line-number-at-pos) :to-equal 3)
      (delete-region (line-beginning-position) (line-beginning-position 2))
      (goto-char (point-min))
      (expect (transcripto-queue-submit) :to-throw 'user-error '("unknown format \"pdf\", use srt, vtt, txt, org"))
      (expect (line-number-at-pos) :to-equal 3)
      (expect (length (transcripto-jobs)) :to-equal 1)
      (expect (get-buffer transcripto-queue-buffer-name) :to-be-truthy)))

  (it "aborts without touching the queue"
    (transcripto-menu-test-with-panel dir
      (transcripto-menu-test--draft "/media/a.mp4")
      (transcripto-queue--render)
      (goto-char (point-max))
      (insert "/media/b.mp4\n")
      (transcripto-queue-abort)
      (expect (length (transcripto-jobs)) :to-equal 1)
      (expect (get-buffer transcripto-queue-buffer-name) :to-be nil)
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "resumes the suspended menu when it is on the stack"
    (transcripto-menu-test-with-panel dir
      (let ((transient--stack (list (list 'transcripto nil nil))))
        (transcripto-queue-submit)
        (expect 'transient-resume :to-have-been-called)
        (expect 'transient-setup :not :to-have-been-called))))

  (it "opens the menu anew when another menu is on the stack"
    (transcripto-menu-test-with-panel dir
      (let ((transient--stack (list (list 'other-menu nil nil))))
        (transcripto-queue-abort)
        (expect 'transient-resume :not :to-have-been-called)
        (expect 'transient-setup :to-have-been-called-with 'transcripto))))

  (it "moves lines, sets fields on the region or every line, and hops between fields"
    (transcripto-menu-test-with-panel dir
      (dolist (file '("/media/a.mp4" "/media/b.mp4" "/media/c.mp4"))
        (transcripto-menu-test--draft file))
      (transcripto-queue--render)
      (transcripto-menu-test--panel-goto "c\\.mp4")
      (transcripto-queue-move-up)
      (transcripto-queue-move-up)
      (transcripto-queue-move-up)
      (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-match "\\`/media/c.mp4")
      (expect (line-number-at-pos) :to-equal 2)
      (transcripto-queue-move-down)
      (expect (nth 2 (transcripto-menu-test--panel-lines)) :to-match "\\`/media/c.mp4")
      (transcripto-queue-set-formats '("org") t)
      (expect (mapcar (lambda (line) (nth 2 (split-string line " | ")))
                      (cdr (transcripto-menu-test--panel-lines)))
              :to-equal '("org" "org" "org"))
      (transcripto-menu-test--panel-goto "a\\.mp4")
      (transcripto-queue-set-name "first")
      (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-equal "/media/a.mp4 | first | org | draft")
      (let ((transient-mark-mode t))
        (transcripto-menu-test--panel-goto "c\\.mp4")
        (push-mark (point) t t)
        (goto-char (point-max))
        (transcripto-queue-set-formats nil))
      (expect (mapcar (lambda (line) (nth 2 (split-string line " | ")))
                      (cdr (transcripto-menu-test--panel-lines)))
              :to-equal '("org" "srt txt" "srt txt"))
      (transcripto-menu-test--panel-goto "a\\.mp4")
      (transcripto-queue-next-field)
      (expect (looking-at "first") :to-be t)
      (transcripto-queue-next-field)
      (transcripto-queue-next-field)
      (transcripto-queue-next-field)
      (expect (line-number-at-pos) :to-equal 3)
      (expect (bolp) :to-be t)))

  (it "re-renders on queue changes while it holds no edits"
    (transcripto-menu-test-with-panel dir
      (add-hook 'transcripto-queue-update-hook #'transcripto-queue--refresh)
      (let ((job (transcripto-menu-test--draft "/media/a.mp4")))
        (transcripto--set-status job 'running)
        (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-match "running\\'")
        (goto-char (point-max))
        (insert "/media/b.mp4\n")
        (transcripto--set-status job 'done)
        (expect (nth 1 (transcripto-menu-test--panel-lines)) :to-match "running\\'")
        (expect (nth 2 (transcripto-menu-test--panel-lines)) :to-equal "/media/b.mp4")))))

(provide 'transcripto-menu-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-menu-tests.el ends here
