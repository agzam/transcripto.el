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
(require 'transcripto-menu)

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

(defmacro transcripto-menu-test-with-setup (dir &rest body)
  "Run BODY with an empty queue, every program found and the models in DIR."
  (declare (indent 1))
  `(transcripto-menu-test-with-temp-dir ,dir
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

  (it "changes the model directory for the session and opens it in Dired"
    (transcripto-menu-test-with-setup dir
      (transcripto-menu-test-with-temp-dir other
        (transcripto-menu-test--touch other "ggml-tiny.bin")
        (spy-on 'read-directory-name :and-return-value other)
        (call-interactively #'transcripto-menu-set-model-directory)
        (expect transcripto-whisper-cpp-model-directory :to-equal (expand-file-name other))
        (expect (transcripto-menu-test--render 'transcripto-models)
                :to-match (concat "\\`Models in " (regexp-quote (abbreviate-file-name other)) "\n tiny +75 MB  on disk\n"))
        (let ((fresh (expand-file-name "fresh/" other)))
          (setq transcripto-whisper-cpp-model-directory fresh)
          (spy-on 'dired)
          (transcripto-menu-open-model-directory)
          (expect (file-directory-p fresh) :to-be t)
          (expect 'dired :to-have-been-called-with fresh))
        (expect (oref (seq-find (lambda (obj) (eq (oref obj command) 'transcripto-menu-open-model-directory))
                                transient--suffixes)
                      transient)
                :to-be 'transient--do-quit-all)))))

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

(describe "transcripto-menu-apply"
  (it "fills the options, formats, destination, after-action and force from the arguments"
    (transcripto-menu-test-with-setup dir
      (let ((job (transcripto-menu-apply (transcripto-job-for-file "/media/a.mp4")
                                         transcripto-menu-test--args)))
        (expect (transcripto-job-options job)
                :to-equal '(:model "base" :language "fr" :translate t :vocabulary-file "/v.txt" :vad t
                            :cues sentence :captions any))
        (expect (transcripto-job-formats job) :to-equal '(srt org))
        (expect (transcripto-job-destination job) :to-equal "/out/")
        (expect (transcripto-job-after-action job) :to-equal 'copy)
        (expect (transcripto-job-force job) :to-be t))))

  (it "keeps the formats of a job that has its own"
    (transcripto-menu-test-with-setup dir
      (let ((job (transcripto-menu-apply (transcripto-job-for-file "/media/a.mp4" :formats '(vtt))
                                         transcripto-menu-test--args)))
        (expect (transcripto-job-formats job) :to-equal '(vtt)))))

  (it "leaves unset arguments out, with uploader captions and open for every source"
    (transcripto-menu-test-with-setup dir
      (let ((args '("--model=base" "--txt")))
        (let ((file (transcripto-menu-apply (transcripto-job-for-file "/media/a.mp4") args))
              (url (transcripto-menu-apply (transcripto-job-for-url "https://x.com/v") args)))
          ;; :vad nil is explicit: the queue would fill in the setting otherwise
          (expect (transcripto-job-options file) :to-equal '(:model "base" :vad nil :captions uploader))
          (expect (transcripto-job-after-action file) :to-equal 'open)
          (expect (transcripto-job-after-action url) :to-equal 'open)
          (expect (transcripto-job-destination url) :to-be nil)
          (expect (transcripto-job-force url) :to-be nil)))))

  (it "turns captions off and an explicit nothing into no after-action"
    (transcripto-menu-test-with-setup dir
      (let ((job (transcripto-menu-apply (transcripto-job-for-url "https://x.com/v")
                                         '("--captions=off" "--after=nothing" "--txt"))))
        (expect (plist-member (transcripto-job-options job) :captions) :to-be nil)
        (expect (transcripto-job-after-action job) :to-be nil)))))

(describe "the after-action reader"
  (it "cycles through every choice from a writable buffer and skips insert from a read-only one"
    ;; The :around method of `transient-infix-read' redraws the menu,
    ;; which needs a live transient; there is none here.
    (spy-on 'transient--show)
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

;;; Entry commands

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
        (insert "https://a.com/1\nnot a source\nhttps://b.com/2\n")
        (let ((transient-mark-mode t))
          (push-mark (point-min) t t)
          (goto-char (point-max))
          (call-interactively #'transcripto)))
      (expect (length (transcripto-drafts)) :to-equal 2)
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "2 items" "the region"
              ", 1 line dropped"))))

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
      (transcripto-url '("https://a.com/1" "https://b.com/2"))
      (expect (mapcar #'transcripto-job-source-string (transcripto-drafts))
              :to-equal '("https://a.com/1" "https://b.com/2"))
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

(describe "the queue panel"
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
;;; transcripto-menu-tests.el ends here
