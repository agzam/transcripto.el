;;; transcripto-queue-tests.el --- Tests for the transcripto pipeline -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the log, the ffmpeg argv, the job queue, cancel, dry run,
;;  the after-actions and URL jobs.  A fake backend stands in for
;;  whisper-cli, and every command the queue hands to `make-process' is
;;  swapped for a shell stand-in, so neither ffmpeg, whisper-cli nor
;;  yt-dlp runs here.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'transcripto)
(require 'transcripto-ytdlp)

;;; Helpers

(defmacro transcripto-queue-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defvar transcripto-queue-test--segments
  (list (transcripto-segment-create :start-ms 0 :end-ms 1000 :text "Hello there.")
        (transcripto-segment-create :start-ms 1000 :end-ms 2000 :text "Bye."))
  "Segments the fake backend returns for every job.")

(defun transcripto-queue-test--backend (&rest overrides)
  "Return a fake backend called `fake', with OVERRIDES applied.
OVERRIDES come first: a constructor keyword takes its leftmost value."
  (apply #'transcripto-backend-create
         (append overrides
                 (list :name 'fake
                       :available-p (lambda () t)
                       :capabilities '(language max-len)
                       :models (lambda () '("fake-model"))
                       :command (lambda (_job wav) (list "fake" wav))
                       :parse (lambda (_job) transcripto-queue-test--segments)))))

(defvar transcripto-queue-test--commands nil
  "Commands the queue asked `make-process' for, newest first.")

(defvar transcripto-queue-test--stand-in nil
  "Function mapping a requested command to the one that really runs.")

(defconst transcripto-queue-test--real-make-process (symbol-function 'make-process)
  "The real `make-process', called by the stand-in.")

(defun transcripto-queue-test--make-process (&rest args)
  "Record the :command in ARGS and start its stand-in instead."
  (let ((command (plist-get args :command)))
    (push command transcripto-queue-test--commands)
    (apply transcripto-queue-test--real-make-process
           (plist-put (copy-sequence args) :command
                      (funcall transcripto-queue-test--stand-in command)))))

(defun transcripto-queue-test--drain ()
  "Wait until the queue is idle, for at most ten seconds."
  (let ((deadline (+ (float-time) 10)))
    (while (and (transcripto-busy-p) (< (float-time) deadline))
      (accept-process-output nil 0.01))))

(defun transcripto-queue-test--command-summary ()
  "Return the recorded commands, oldest first, as (PROGRAM . LAST-ARG-NAME)."
  (mapcar (lambda (command)
            (cons (car command) (file-name-nondirectory (car (last command)))))
          (reverse transcripto-queue-test--commands)))

(defun transcripto-queue-test--log ()
  "Return the text of the log buffer."
  (with-current-buffer (transcripto-log-buffer) (buffer-string)))

(defun transcripto-queue-test--log-lines (dir)
  "Return the lines of the log without their times.
DIR reads as DIR/ and a job directory inside it as JOB/."
  (mapcar (lambda (line)
            (thread-last line
                         (replace-regexp-in-string "\\`[0-9][0-9]:[0-9][0-9]:[0-9][0-9] " "")
                         (string-replace dir "DIR/")
                         (replace-regexp-in-string "DIR/job[^/]+/" "JOB/")))
          (split-string (transcripto-queue-test--log) "\n" t)))

(defun transcripto-queue-test--clear-log ()
  "Empty the log buffer."
  (with-current-buffer (transcripto-log-buffer)
    (let ((inhibit-read-only t)) (erase-buffer))))

(defun transcripto-queue-test--read (file)
  "Return the contents of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun transcripto-queue-test--job (dir name &rest overrides)
  "Return a job on NAME.mp4 in DIR writing srt and txt there, with OVERRIDES."
  (apply #'transcripto-job-create
         (append overrides
                 (list :source (list :type 'file
                                     :path (expand-file-name (concat name ".mp4") dir))
                       :backend 'fake
                       :formats '(srt txt)))))

(defun transcripto-queue-test--url-job (&rest overrides)
  "Return a job on a URL writing srt and txt, with OVERRIDES."
  (apply #'transcripto-job-create
         (append overrides
                 (list :source (list :type 'url :url "https://x.com/v")
                       :backend 'fake
                       :formats '(srt txt)))))

(defun transcripto-queue-test--fetch-directory (command)
  "Return the directory the yt-dlp COMMAND writes into."
  (file-name-directory (cadr (member "-o" command))))

(defun transcripto-queue-test--download-stand-in (command)
  "Return a stand-in for the yt-dlp download COMMAND.
It leaves an empty audio file behind and prints the two tagged lines."
  (let ((file (shell-quote-argument
               (expand-file-name "abc.webm" (transcripto-queue-test--fetch-directory command)))))
    (list "sh" "-c" (format "touch %s && echo 'title=My Video' && echo file=%s" file file))))

(defun transcripto-queue-test--captions-stand-in (command)
  "Return a stand-in for the yt-dlp captions COMMAND.
It leaves a two-cue caption file behind and prints the title line."
  (let ((file (shell-quote-argument
               (expand-file-name "abc.en.vtt" (transcripto-queue-test--fetch-directory command)))))
    (list "sh" "-c"
          (format "printf 'WEBVTT\\n\\n00:00:00.000 --> 00:00:01.000\\nHello there.\\n\\n00:00:01.000 --> 00:00:02.000\\nBye.\\n' > %s && echo 'title=My Video'"
                  file))))

(defun transcripto-queue-test--url-stand-in (command)
  "Map COMMAND to the captions or download stand-in, or `true' for anything else."
  (cond
   ((member "--skip-download" command) (transcripto-queue-test--captions-stand-in command))
   ((member "--print" command) (transcripto-queue-test--download-stand-in command))
   (t '("true"))))

(defmacro transcripto-queue-test-with-backend (&rest body)
  "Run BODY with the fake backend as the only registered one."
  (declare (indent 0))
  `(let ((transcripto-backends nil))
     (transcripto-register-backend (transcripto-queue-test--backend))
     ,@body))

(defmacro transcripto-queue-test-with-queue (dir &rest body)
  "Run BODY with an empty queue, the fake backend and DIR as temp directory.
Every command the queue starts is replaced by `true' unless BODY rebinds
`transcripto-queue-test--stand-in'."
  (declare (indent 1))
  `(transcripto-queue-test-with-temp-dir ,dir
     (let ((transcripto-backends nil)
           (transcripto--queue nil)
           (transcripto--current nil)
           (transcripto--process nil)
           (transcripto--temp-directory ,dir)
           (transcripto-ffmpeg-program "true")
           (transcripto-ytdlp-program "true")
           (transcripto-output-directory nil)
           (transcripto-url-output-directory ,dir)
           (transcripto-keep-downloads nil)
           (transcripto-skip-existing t)
           (transcripto-cue-width 42)
           (transcripto-after-job-functions nil)
           (transcripto-queue-test--commands nil)
           (transcripto-queue-test--stand-in (lambda (_command) '("true")))
           (inhibit-message t))
       (transcripto-register-backend (transcripto-queue-test--backend))
       (transcripto-queue-test--clear-log)
       (spy-on 'make-process :and-call-fake #'transcripto-queue-test--make-process)
       ,@body)))

;;; Log

(describe "transcripto-log-message"
  (before-each
    (transcripto-queue-test--clear-log)
    (spy-on 'message))

  (it "appends a timestamped line and echoes it with the package prefix"
    (transcripto-log-message "hello %d" 42)
    (expect (transcripto-queue-test--log)
            :to-match "\\`[0-9][0-9]:[0-9][0-9]:[0-9][0-9] hello 42\n\\'")
    (expect 'message :to-have-been-called-with "transcripto: %s" "hello 42"))

  (it "starts a fresh line after process output that ended mid-line"
    (transcripto--log-insert "partial")
    (transcripto-log-message "next")
    (expect (transcripto-queue-test--log) :to-match "\\`partial\n[0-9:]+ next\n\\'"))

  (it "keeps the log read-only for the user"
    (transcripto-log-message "x")
    (expect (with-current-buffer (transcripto-log-buffer) buffer-read-only) :to-be t)
    (expect (with-current-buffer (transcripto-log-buffer) (derived-mode-p 'special-mode))
            :to-be-truthy))

  (it "moves a window sitting at the end of the log along, not its start"
    (let ((window (selected-window))
          (buffer (transcripto-log-buffer)))
      (with-current-buffer buffer
        (set-window-buffer window buffer)
        (transcripto-log-message "one")
        (transcripto-log-message "two")
        (expect (window-start window) :to-equal 1)
        (expect (window-point window) :to-equal (point-max))
        (expect (point) :to-equal (point-max)))))

  (it "appends the text with point anywhere, and moves a point at the end along"
    ;; a new log, which no window shows: a window would move the point itself
    (kill-buffer (transcripto-log-buffer))
    (with-current-buffer (transcripto-log-buffer)
      (transcripto--log-insert "one\n")
      (goto-char (point-max))
      (transcripto--log-insert "two\n")
      (expect (point) :to-equal (point-max))
      (goto-char 2)
      (transcripto--log-insert "three\n")
      (expect (point) :to-equal 2)
      (expect (buffer-string) :to-equal "one\ntwo\nthree\n")))

  (it "moves every window at the end of the log along"
    (save-window-excursion
      (let* ((buffer (transcripto-log-buffer))
             (window (split-window)))
        (set-window-buffer window buffer)
        (transcripto-log-message "one")
        (transcripto-log-message "two")
        (expect (window-point window) :to-equal (with-current-buffer buffer (point-max))))))

  (it "leaves a window that reads an earlier part of the log where it is"
    (let ((window (selected-window))
          (buffer (transcripto-log-buffer)))
      (with-current-buffer buffer
        (transcripto-log-message "one")
        (set-window-buffer window buffer)
        (set-window-point window 1)
        (transcripto-log-message "two")
        (expect (window-point window) :to-equal 1)))))

(describe "transcripto-log-buffer"
  (it "puts a new log into `special-mode'"
    (kill-buffer (get-buffer-create transcripto-log-buffer-name))
    (with-current-buffer (transcripto-log-buffer)
      (expect major-mode :to-be 'special-mode)
      (expect buffer-read-only :to-be t))))

(describe "transcripto-log"
  (it "displays the log buffer in another window"
    (spy-on 'display-buffer)
    (transcripto-log)
    (expect 'display-buffer :to-have-been-called-with
            (transcripto-log-buffer) '(nil (inhibit-same-window . t))))

  (it "shows the end of the log, so the window follows the next lines"
    (let ((window (selected-window))
          (buffer (transcripto-log-buffer)))
      (spy-on 'display-buffer :and-return-value window)
      (transcripto-log-message "one")
      (transcripto-log-message "two")
      (with-current-buffer buffer
        (set-window-buffer window buffer)
        (goto-char (point-min))
        (set-window-point window (point-min))
        (transcripto-log)
        (expect (window-point window) :to-equal (point-max))
        (transcripto-log-message "three")
        (expect (window-point window) :to-equal (point-max))))))

;;; Normalization

(describe "transcripto-normalize-command"
  (it "asks ffmpeg for 16 kHz mono 16-bit wav without a terminal"
    (let ((transcripto-ffmpeg-program "ffmpeg"))
      (expect (transcripto-normalize-command "/media/talk.mkv" "/tmp/work/talk.wav")
              :to-equal '("ffmpeg" "-nostdin" "-loglevel" "error" "-y"
                          "-i" "/media/talk.mkv"
                          "-vn" "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le"
                          "/tmp/work/talk.wav")))))

;;; Process output

(describe "transcripto--printed-value"
  (it "returns the line after the tag, whatever yt-dlp prints around it"
    (tc/checking "tagged line" 100
        [before (gen/list (gen/elements '("WARNING: title=no\n" "subtitle=no\n" "[info] x\r\n" "\n")))
         title (gen/fmap #'string-join (gen/list (gen/elements '("a" " " "=" "title=" "é" "語" "%"))))
         end (gen/elements '("\n" "\r\n"))
         after (gen/list (gen/elements '("file=/x\n" "done\n")))]
      (spy-on 'process-get :and-return-value
              (concat (string-join before) "title=" title end (string-join after)))
      (expect (transcripto--printed-value 'process "title") :to-equal (string-trim title))))

  (it "is nil when no line starts with the tag or nothing was printed"
    (spy-on 'process-get :and-return-value "subtitle=no\n")
    (expect (transcripto--printed-value 'process "title") :to-be nil)
    (spy-on 'process-get)
    (expect (transcripto--printed-value 'process "title") :to-be nil)))

(describe "transcripto--process-last-line"
  (it "is the last line with text, trimmed"
    (spy-on 'process-get :and-return-value "one\n  two\t \r\n \n")
    (expect (transcripto--process-last-line 'process) :to-equal "two")))

(describe "transcripto--process-filter"
  (before-each (transcripto-queue-test--clear-log))

  (it "logs the output and keeps its last 400 characters for the sentinels"
    (let ((process (make-pipe-process :name "transcripto-test" :noquery t))
          (chunks (list (make-string 300 ?a) (make-string 299 ?b) "c")))
      (unwind-protect
          (progn
            (dolist (chunk chunks) (transcripto--process-filter process chunk))
            (expect (transcripto-queue-test--log) :to-equal (string-join chunks))
            (expect (process-get process 'transcripto-tail)
                    :to-equal (concat (make-string 100 ?a) (make-string 299 ?b) "c")))
        (delete-process process)))))

(describe "transcripto--delete-job-directory"
  (it "removes a directory inside the temporary one and no other"
    (transcripto-queue-test-with-temp-dir dir
      (let* ((transcripto--temp-directory (file-name-as-directory (expand-file-name "work" dir)))
             (inside (expand-file-name "work/job1/" dir))
             (outside (expand-file-name "media/" dir)))
        (make-directory inside t)
        (make-directory outside)
        (dolist (directory (list inside outside transcripto--temp-directory))
          (transcripto--delete-job-directory
           (transcripto-job-create :wav (expand-file-name "a.wav" directory))))
        (expect (file-exists-p inside) :to-be nil)
        (expect (file-exists-p outside) :to-be t)
        (expect (file-exists-p transcripto--temp-directory) :to-be t)))))

;;; Destination

(describe "transcripto-resolve-destination"
  (it "sends a URL job without a destination to `transcripto-url-output-directory'"
    (let ((transcripto-url-output-directory "/dl/")
          (transcripto-output-directory nil))
      (expect (transcripto-resolve-destination
               (transcripto-job-create :source '(:type url :url "https://x.com/a")))
              :to-equal "/dl/")))

  (it "keeps a file job next to its source"
    (let ((transcripto-output-directory nil))
      (expect (transcripto-resolve-destination
               (transcripto-job-create :source '(:type file :path "/media/talk.mkv")))
              :to-equal "/media/")))

  (it "sends a job that only inserts or copies to the temporary directory"
    (transcripto-queue-test-with-temp-dir dir
      (let ((transcripto--temp-directory dir)
            (transcripto-output-directory nil))
        (dolist (action '(insert copy))
          (expect (transcripto-resolve-destination
                   (transcripto-job-create :source '(:type file :path "/media/talk.mkv")
                                           :after-action action))
                  :to-equal dir)))))

  (it "lets `transcripto-output-directory' and the job destination win"
    (let ((transcripto-output-directory "/out/"))
      (expect (transcripto-resolve-destination
               (transcripto-job-create :source '(:type url :url "https://x.com/a")
                                       :after-action 'copy))
              :to-equal "/out/")
      (expect (transcripto-resolve-destination
               (transcripto-job-create :source '(:type url :url "https://x.com/a")
                                       :destination "/dest/"))
              :to-equal "/dest/"))))

;;; Job preparation

(describe "transcripto--prepare-job"
  (it "defaults :max-len to the cue width for a backend that cuts cues"
    (transcripto-queue-test-with-backend
      (let ((transcripto-cue-width 42)
            (job (transcripto-job-create :backend 'fake)))
        (transcripto--prepare-job job)
        (expect (plist-get (transcripto-job-options job) :max-len) :to-equal 42))))

  (it "keeps an explicit :max-len, even nil"
    (transcripto-queue-test-with-backend
      (let ((transcripto-cue-width 42)
            (explicit (transcripto-job-create :backend 'fake :options '(:max-len 20)))
            (off (transcripto-job-create :backend 'fake :options '(:max-len nil))))
        (transcripto--prepare-job explicit)
        (transcripto--prepare-job off)
        (expect (plist-get (transcripto-job-options explicit) :max-len) :to-equal 20)
        (expect (plist-get (transcripto-job-options off) :max-len) :to-be nil))))

  (it "leaves the options list it was given alone, since jobs of one call share it"
    (transcripto-queue-test-with-backend
      (let* ((options (list :language "en"))
             (job (transcripto-job-create :backend 'fake :options options)))
        (transcripto--prepare-job job)
        (expect (plist-get (transcripto-job-options job) :max-len) :to-equal transcripto-cue-width)
        (expect options :to-equal '(:language "en")))))

  (it "adds no :max-len when wrapping is off or the backend cannot cut"
    (transcripto-queue-test-with-backend
      (transcripto-register-backend
       (transcripto-queue-test--backend :name 'plain :capabilities '(language)))
      (pcase-dolist (`(,transcripto-cue-width . ,max-len) '((nil . nil) (0 . nil) (1 . 1)))
        (let ((job (transcripto-job-create :backend 'fake)))
          (transcripto--prepare-job job)
          (expect (plist-get (transcripto-job-options job) :max-len) :to-equal max-len)))
      (let ((transcripto-cue-width 42)
            (job (transcripto-job-create :backend 'plain)))
        (transcripto--prepare-job job)
        (expect (plist-member (transcripto-job-options job) :max-len) :to-be nil))))

  (it "defaults :vad to `transcripto-skip-silence' for a backend that detects voice"
    (transcripto-queue-test-with-backend
      ;; the fake backend lists no vad capability
      (transcripto-register-backend
       (transcripto-queue-test--backend :name 'hearing :capabilities '(language max-len vad)))
      (let ((transcripto-skip-silence t)
            (on (transcripto-job-create :backend 'hearing))
            (off (transcripto-job-create :backend 'hearing :options '(:vad nil)))
            (deaf (transcripto-job-create :backend 'fake)))
        (mapc #'transcripto--prepare-job (list on off deaf))
        (expect (plist-get (transcripto-job-options on) :vad) :to-be t)
        (expect (plist-get (transcripto-job-options off) :vad) :to-be nil)
        (expect (plist-member (transcripto-job-options deaf) :vad) :to-be nil))
      (let ((transcripto-skip-silence nil)
            (job (transcripto-job-create :backend 'hearing)))
        (transcripto--prepare-job job)
        (expect (plist-member (transcripto-job-options job) :vad) :to-be nil))))

  (it "fills in the default backend name"
    (transcripto-queue-test-with-backend
      (let ((transcripto-backend 'fake)
            (job (transcripto-job-create)))
        (expect (transcripto-backend-name (transcripto--prepare-job job)) :to-equal 'fake)
        (expect (transcripto-job-backend job) :to-equal 'fake))))

  (it "rejects an unregistered backend"
    (transcripto-queue-test-with-backend
      (expect (transcripto--prepare-job (transcripto-job-create :backend 'nope))
              :to-throw 'user-error))))

;;; Queue

(describe "transcripto-enqueue"
  (it "logs each step, the commands, what they print and the files written"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (command) (list "echo" (concat "output of " (car command))))))
        (transcripto-enqueue (list (transcripto-queue-test--job dir "a")
                                   (transcripto-queue-test--job dir "b" :formats '(txt))))
        (transcripto-queue-test--drain)
        (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
        (expect (transcripto-queue-test--log-lines dir)
                :to-equal
                '("queued 2 jobs"
                  "normalizing DIR/a.mp4"
                  "$ true -nostdin -loglevel error -y -i DIR/a.mp4 -vn -ac 1 -ar 16000 -c:a pcm_s16le JOB/a.wav"
                  "output of true"
                  "transcribing DIR/a.mp4 with fake"
                  "$ fake JOB/a.wav"
                  "output of fake"
                  "wrote DIR/a.srt, DIR/a.txt"
                  "normalizing DIR/b.mp4"
                  "$ true -nostdin -loglevel error -y -i DIR/b.mp4 -vn -ac 1 -ar 16000 -c:a pcm_s16le JOB/b.wav"
                  "output of true"
                  "transcribing DIR/b.mp4 with fake"
                  "$ fake JOB/b.wav"
                  "output of fake"
                  "wrote DIR/b.txt"
                  "queued 1 job"
                  "skipping DIR/a.mp4: outputs exist")))))

  (it "runs normalize then the backend for each job, in order"
    (transcripto-queue-test-with-queue dir
      (let ((jobs (list (transcripto-queue-test--job dir "a")
                        (transcripto-queue-test--job dir "b"))))
        (transcripto-enqueue jobs)
        (expect (transcripto-busy-p) :to-be t)
        (transcripto-queue-test--drain)
        (expect (transcripto-busy-p) :to-be nil)
        (expect (transcripto-queue-test--command-summary)
                :to-equal '(("true" . "a.wav") ("fake" . "a.wav")
                            ("true" . "b.wav") ("fake" . "b.wav")))
        (expect (mapcar #'transcripto-job-status jobs) :to-equal '(done done))
        (expect (transcripto-queue-test--read (expand-file-name "a.txt" dir))
                :to-equal "Hello there. Bye.\n")
        (expect (file-exists-p (expand-file-name "b.srt" dir)) :to-be t))))

  (it "passes the normalize argv and the wav in a per-job directory it removes after"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--job dir "a")))
        (transcripto-enqueue (list job))
        (let ((wav (transcripto-job-wav job))
              (ffmpeg (car (last transcripto-queue-test--commands))))
          (expect (string-prefix-p dir wav) :to-be t)
          (expect (file-directory-p (file-name-directory wav)) :to-be t)
          (expect (member "-ar" ffmpeg) :to-be-truthy)
          (expect (cadr (member "-i" ffmpeg)) :to-equal (expand-file-name "a.mp4" dir))
          (expect (car (last ffmpeg)) :to-equal wav)
          (transcripto-queue-test--drain)
          (expect (file-directory-p (file-name-directory wav)) :to-be nil)
          (expect (transcripto-job-segments job) :to-equal transcripto-queue-test--segments)))))

  (it "marks a job failed when a step exits non-zero, logs its last line and goes on"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (command)
               (if (seq-some (lambda (arg) (string-suffix-p "bad.mp4" arg)) command)
                   '("sh" "-c" "echo boom >&2; exit 3")
                 '("true"))))
            (jobs (list (transcripto-queue-test--job dir "bad")
                        (transcripto-queue-test--job dir "good"))))
        (transcripto-enqueue jobs)
        (transcripto-queue-test--drain)
        (expect (mapcar #'transcripto-job-status jobs) :to-equal '(failed done))
        (expect (transcripto-queue-test--command-summary)
                :to-equal '(("true" . "bad.wav") ("true" . "good.wav") ("fake" . "good.wav")))
        (expect (transcripto-queue-test--log) :to-match "bad\\.mp4 failed: .*code 3: boom\n")
        (expect (directory-files dir nil "\\`job") :to-be nil)
        (expect (file-exists-p (expand-file-name "bad.srt" dir)) :to-be nil)
        (expect (file-exists-p (expand-file-name "good.srt" dir)) :to-be t))))

  (it "names the exit alone when the failed program printed nothing"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in (lambda (_command) '("sh" "-c" "exit 3"))))
        (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
        (transcripto-queue-test--drain)
        (expect (car (last (transcripto-queue-test--log-lines dir)))
                :to-equal "DIR/a.mp4 failed: sh exited abnormally with code 3"))))

  (it "marks a job failed when its process cannot start and goes on"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (_command) '("transcripto-no-such-program")))
            (jobs (list (transcripto-queue-test--job dir "a")
                        (transcripto-queue-test--job dir "b"))))
        (transcripto-enqueue jobs)
        (expect (transcripto-busy-p) :to-be nil)
        (expect (mapcar #'transcripto-job-status jobs) :to-equal '(failed failed))
        (expect (transcripto-queue-test--log) :to-match "a\\.mp4 failed: .*[Nn]o such file"))))

  (it "marks a job failed when parsing fails"
    (transcripto-queue-test-with-queue dir
      (transcripto-register-backend
       (transcripto-queue-test--backend :parse (lambda (_job) (error "Broken JSON"))))
      (let ((job (transcripto-queue-test--job dir "a")))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'failed)
        (expect (transcripto-queue-test--log) :to-match "failed: Broken JSON"))))

  (it "skips a job whose outputs exist unless it is forced"
    (transcripto-queue-test-with-queue dir
      (write-region "old" nil (expand-file-name "a.srt" dir) nil 'silent)
      (write-region "old" nil (expand-file-name "a.txt" dir) nil 'silent)
      (let ((job (transcripto-queue-test--job dir "a")))
        (transcripto-enqueue (list job))
        (expect (transcripto-busy-p) :to-be nil)
        (expect (transcripto-job-status job) :to-equal 'skipped)
        (expect transcripto-queue-test--commands :to-be nil)
        (expect (mapcar #'car (transcripto-job-outputs job)) :to-equal '(srt txt))
        (expect (transcripto-queue-test--read (expand-file-name "a.txt" dir)) :to-equal "old"))
      (let ((job (transcripto-queue-test--job dir "a" :force t)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (length transcripto-queue-test--commands) :to-equal 2)
        (expect (transcripto-queue-test--read (expand-file-name "a.txt" dir))
                :to-equal "Hello there. Bye.\n"))))

  (it "runs a job whose outputs exist only in part and says which files it kept"
    (transcripto-queue-test-with-queue dir
      (write-region "old" nil (expand-file-name "a.srt" dir) nil 'silent)
      (write-region "old" nil (expand-file-name "a.vtt" dir) nil 'silent)
      (let ((job (transcripto-queue-test--job dir "a" :formats '(srt vtt txt))))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (transcripto-queue-test--read (expand-file-name "a.srt" dir)) :to-equal "old")
        (expect (file-exists-p (expand-file-name "a.txt" dir)) :to-be t)
        (expect (transcripto-queue-test--log)
                :to-match (regexp-quote (format "wrote %s; kept %s, %s\n"
                                                (expand-file-name "a.txt" dir)
                                                (expand-file-name "a.srt" dir)
                                                (expand-file-name "a.vtt" dir))))
        (expect (transcripto-queue-test--log)
                :not :to-match (regexp-quote (format "wrote %s, " (expand-file-name "a.srt" dir)))))))

  (it "shows the log in another window once the jobs are queued"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (expect (transcripto-enqueue (list (transcripto-queue-test--job dir "a" :backend 'nope)))
              :to-throw 'user-error)
      (expect 'display-buffer :not :to-have-been-called)
      (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
      (expect 'display-buffer :to-have-been-called-with
              (transcripto-log-buffer) '(nil (inhibit-same-window . t)))
      (transcripto-queue-test--drain)))

  (it "appends to a running queue"
    (transcripto-queue-test-with-queue dir
      (let ((first (transcripto-queue-test--job dir "a"))
            (second (transcripto-queue-test--job dir "b")))
        (transcripto-enqueue (list first))
        (transcripto-enqueue (list second))
        (expect (transcripto-jobs-with-status 'queued) :to-equal (list second))
        (expect (transcripto-jobs) :to-equal (list first second))
        (transcripto-queue-test--drain)
        (expect (mapcar #'transcripto-job-status (list first second)) :to-equal '(done done))
        (expect (mapcar #'cdr (transcripto-queue-test--command-summary))
                :to-equal '("a.wav" "a.wav" "b.wav" "b.wav")))))

  (it "runs `transcripto-after-job-functions' with every finished job"
    (transcripto-queue-test-with-queue dir
      (let* ((seen nil)
             (transcripto-queue-test--stand-in
              (lambda (command)
                (if (seq-some (lambda (arg) (string-suffix-p "bad.mp4" arg)) command)
                    '("false")
                  '("true"))))
             (transcripto-after-job-functions
              (list (lambda (job) (push (transcripto-job-status job) seen)))))
        (write-region "" nil (expand-file-name "old.srt" dir) nil 'silent)
        (write-region "" nil (expand-file-name "old.txt" dir) nil 'silent)
        (transcripto-enqueue (list (transcripto-queue-test--job dir "a")
                                   (transcripto-queue-test--job dir "bad")
                                   (transcripto-queue-test--job dir "old")))
        (transcripto-queue-test--drain)
        (expect (nreverse seen) :to-equal '(done failed skipped)))))

  (it "logs a failing hook without failing the job"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-after-job-functions (list (lambda (_job) (error "Hook broke"))))
            (job (transcripto-queue-test--job dir "a")))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (transcripto-queue-test--log) :to-match "hook failed for .*: Hook broke"))))

  (it "rejects a backend that cannot run before queuing anything"
    (transcripto-queue-test-with-queue dir
      (transcripto-register-backend
       (transcripto-queue-test--backend :available-p (lambda () nil)))
      (expect (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
              :to-throw 'user-error)
      (expect transcripto--queue :to-be nil)
      (expect (transcripto-busy-p) :to-be nil)))

  (it "rejects a missing ffmpeg before queuing a file job"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-ffmpeg-program "transcripto-no-such-program"))
        (expect (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
                :to-throw 'user-error)
        (expect 'make-process :not :to-have-been-called))))

  (it "rejects a missing yt-dlp before queuing a URL job"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-ytdlp-program "transcripto-no-such-program"))
        (expect (transcripto-enqueue (list (transcripto-queue-test--job dir "a")
                                           (transcripto-queue-test--url-job)))
                :to-throw 'user-error '("transcripto-no-such-program is not on PATH"))
        (expect transcripto--queue :to-be nil)
        (expect 'make-process :not :to-have-been-called))))

  (it "refuses two jobs that would write the same file, naming both"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-output-directory dir)
            (jobs (list (transcripto-queue-test--job dir "a")
                        (transcripto-queue-test--job (expand-file-name "sub/" dir) "a"))))
        (expect (transcripto-enqueue jobs)
                :to-throw 'user-error
                (list (format "%s and %s would both write %s"
                              (abbreviate-file-name (expand-file-name "a.mp4" dir))
                              (abbreviate-file-name (expand-file-name "sub/a.mp4" dir))
                              (abbreviate-file-name (expand-file-name "a.srt" dir)))))
        (expect transcripto--queue :to-be nil)
        (expect (transcripto-busy-p) :to-be nil)
        (expect 'make-process :not :to-have-been-called))))

  (it "refuses an unknown format before queuing anything"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--job dir "a" :formats '(srt orgsrt))))
        (expect (transcripto-enqueue (list job))
                :to-throw 'user-error
                (list (format "Unknown format orgsrt for %s, use srt, vtt, txt, org"
                              (abbreviate-file-name (expand-file-name "a.mp4" dir)))))
        (expect transcripto--queue :to-be nil)
        (expect 'make-process :not :to-have-been-called))))

  (it "drops a repeated format instead of seeing a job clash with itself"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--job dir "a" :formats '(txt srt txt))))
        (transcripto-enqueue (list job))
        (expect (transcripto-job-formats job) :to-equal '(txt srt))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (mapcar #'car (transcripto-job-outputs job)) :to-equal '(txt srt)))))

  (it "lets jobs of the same name write into different directories"
    (transcripto-queue-test-with-queue dir
      (let ((sub (file-name-as-directory (expand-file-name "sub" dir))))
        (make-directory sub)
        (let ((jobs (list (transcripto-queue-test--job dir "a")
                          (transcripto-queue-test--job sub "a"))))
          (transcripto-enqueue jobs)
          (transcripto-queue-test--drain)
          (expect (mapcar #'transcripto-job-status jobs) :to-equal '(done done))
          (expect (file-exists-p (expand-file-name "a.txt" dir)) :to-be t)
          (expect (file-exists-p (expand-file-name "a.txt" sub)) :to-be t))))))

;;; The queue next to its model

(defconst transcripto-queue-test--steps
  (gen/vector
   (gen/frequency
    [[4 (gen/tuple (gen/return 'add) (gen/elements '("a" "b" "c")))]
     [4 (gen/return [commit])]
     [7 (gen/return [exit ok])]
     [1 (gen/return [exit fail])]
     [2 (gen/return [late-exit])]
     [1 (gen/return [cancel])]
     [1 (gen/tuple (gen/return 'replace) (gen/vector (gen/choose 0 9) 0 4))]])
   0 40)
  "Generator of what a user and the running program do to the queue.
`late-exit' is the end of a program the queue killed before.")

(defun transcripto-queue-test--pick (picks jobs)
  "Return the JOBS that the numbers PICKS stand for, each once."
  (and jobs (seq-uniq (mapcar (lambda (pick) (nth (mod pick (length jobs)) jobs)) picks) #'eq)))

(defun transcripto-queue-test--model-start (model)
  "Return MODEL with its first queued job running, unless one runs already.
MODEL is (:jobs ((NAME . STATUS)...) :written (NAME...) :step N); a job
whose files are written already is skipped on the way."
  (pcase-let ((`(:jobs ,jobs :written ,written :step ,_) model))
    (if-let* (((not (rassq 'running jobs)))
              (next (rassq 'queued jobs)))
        (let ((status (if (member (car next) written) 'skipped 'running)))
          (transcripto-queue-test--model-start
           (list :jobs (mapcar (lambda (job) (if (eq job next) (cons (car job) status) job)) jobs)
                 :written written :step 1)))
      model)))

(defun transcripto-queue-test--model-step (model step)
  "Return MODEL after STEP."
  (pcase-let* ((`(:jobs ,jobs :written ,written :step ,at) model)
               (running (car (rassq 'running jobs)))
               (relabel (lambda (jobs from to)
                          (mapcar (lambda (job) (if (memq (cdr job) from) (cons (car job) to) job)) jobs)))
               (with (lambda (jobs &optional written-too)
                       (transcripto-queue-test--model-start
                        (list :jobs jobs :written (append written-too written) :step at)))))
    (pcase step
      (`[add ,name]
       (if (memq (cdr (assoc name jobs)) '(draft queued running))
           model
         (list :jobs (append (seq-remove (lambda (job) (equal (car job) name)) jobs) (list (cons name 'draft)))
               :written written :step at)))
      ('[commit]
       (if (rassq 'draft jobs)
           (funcall with (funcall relabel (seq-remove (lambda (job) (memq (cdr job) '(done skipped failed))) jobs)
                                  '(draft) 'queued))
         model))
      ('[exit ok]
       (cond ((null running) model)
             ((= at 1) (list :jobs jobs :written written :step 2))
             (t (funcall with (funcall relabel jobs '(running) 'done) (list running)))))
      ('[exit fail] (funcall with (funcall relabel jobs '(running) 'failed)))
      ('[cancel] (list :jobs (funcall relabel jobs '(running queued) 'draft) :written written :step at))
      (`[replace ,picks]
       (funcall with (transcripto-queue-test--pick picks jobs)))
      (_ model))))

(defvar transcripto-queue-test--programs nil
  "The programs the queue started, newest first.")

(defun transcripto-queue-test--running-p (program)
  "Return non-nil while PROGRAM runs."
  (eq (get program :status) 'run))

(defmacro transcripto-queue-test-with-programs (&rest body)
  "Run BODY with programs that end when `transcripto-queue-test--exit' says so.
A symbol stands in for each process."
  (declare (indent 0))
  `(let ((transcripto-queue-test--programs nil))
     (spy-on 'make-process :and-call-fake
             (lambda (&rest args)
               (let ((program (make-symbol "program")))
                 (put program :status 'run)
                 (put program :sentinel (plist-get args :sentinel))
                 (push program transcripto-queue-test--programs)
                 program)))
     (spy-on 'process-get :and-call-fake #'get)
     (spy-on 'process-put :and-call-fake #'put)
     (spy-on 'process-command :and-return-value '("program"))
     (spy-on 'process-status :and-call-fake (lambda (program) (get program :status)))
     (spy-on 'process-exit-status :and-call-fake (lambda (program) (get program :code)))
     (spy-on 'process-live-p :and-call-fake #'transcripto-queue-test--running-p)
     (spy-on 'delete-process :and-call-fake (lambda (program) (put program :status 'killed)))
     ,@body))

(defun transcripto-queue-test--exit (program code)
  "End PROGRAM with the exit CODE and tell its sentinel."
  (put program :status 'exit)
  (put program :code code)
  (funcall (get program :sentinel) program "finished\n"))

(defun transcripto-queue-test--do-step (dir step)
  "Do STEP to the queue; its media sit in DIR."
  (pcase step
    (`[add ,name] (transcripto-add-drafts (list (expand-file-name (concat name ".mp4") dir))
                                          :backend 'fake :formats '(txt)))
    ('[commit] (when-let* ((drafts (transcripto-drafts))) (transcripto-enqueue drafts)))
    ('[exit ok] (when transcripto--process (transcripto-queue-test--exit transcripto--process 0)))
    ('[exit fail] (when transcripto--process (transcripto-queue-test--exit transcripto--process 1)))
    ('[late-exit] (when-let* ((killed (seq-find (lambda (program) (eq (get program :status) 'killed))
                                                transcripto-queue-test--programs)))
                    (transcripto-queue-test--exit killed 0)))
    ('[cancel] (transcripto-cancel))
    (`[replace ,picks]
     (transcripto-replace-queue (transcripto-queue-test--pick picks (transcripto-jobs))))))

(describe "the queue"
  (it "follows its model through any run of steps, one program and one job directory at a time"
    (tc/checking "queue" (:num-tests 60) [steps transcripto-queue-test--steps]
      (transcripto-queue-test-with-queue dir
        (transcripto-queue-test-with-programs
          (let* ((snapshot (lambda ()
                             (mapcar (lambda (job)
                                       (cons (file-name-base (transcripto-job-source-string job))
                                             (transcripto-job-status job)))
                                     (transcripto-jobs))))
                 (shown nil)
                 (transcripto-queue-update-hook (list (lambda () (setq shown (funcall snapshot)))))
                 (model '(:jobs nil :written nil :step 1)))
            (spy-on 'display-buffer)
            (seq-doseq (step steps)
              (transcripto-queue-test--do-step dir step)
              (setq model (transcripto-queue-test--model-step model step))
              (let ((running (seq-filter #'transcripto-queue-test--running-p transcripto-queue-test--programs)))
                (expect (funcall snapshot) :to-equal (plist-get model :jobs))
                ;; the panel redraws from the hook, so its last call saw the end state
                (expect shown :to-equal (plist-get model :jobs))
                (expect (length running) :to-equal (if (rassq 'running (plist-get model :jobs)) 1 0))
                (expect (car running) :to-be transcripto--process)
                (expect (transcripto-busy-p) :to-be (and running t))
                (expect (length (directory-files dir nil "\\`job")) :to-equal (length running))))))))))

;;; URL jobs

(describe "the queue with drafts"
  (it "commits drafts in place and drops finished jobs at the next commit"
    (transcripto-queue-test-with-queue dir
      (let ((done (transcripto-queue-test--job dir "old" :status 'done))
            (first (transcripto-queue-test--job dir "a"))
            (second (transcripto-queue-test--job dir "b")))
        (setq transcripto--queue (list done first second))
        (dolist (job (list first second)) (setf (transcripto-job-status job) 'draft))
        (expect (transcripto-drafts) :to-equal (list first second))
        (expect (transcripto-unfinished-jobs) :to-equal (list first second))
        (transcripto-enqueue (list second))
        (expect (transcripto-jobs) :to-equal (list first second))
        (expect (transcripto-job-status first) :to-equal 'draft)
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status second) :to-equal 'done)
        (expect (transcripto-job-status first) :to-equal 'draft)
        (expect (mapcar #'cdr (transcripto-queue-test--command-summary))
                :to-equal '("b.wav" "b.wav")))))

  (it "adds sources as drafts once, replacing a finished job on the same source"
    (transcripto-queue-test-with-queue dir
      (let* ((done (transcripto-queue-test--job dir "a" :status 'done))
             (path (plist-get (transcripto-job-source done) :path)))
        (setq transcripto--queue (list done))
        (write-region "" nil path nil 'silent)
        (let ((added (transcripto-add-drafts (list path "https://x.com/v" path) :formats '(txt))))
          (expect (length added) :to-equal 2)
          (expect (transcripto-jobs) :to-equal added)
          (expect (mapcar #'transcripto-job-status added) :to-equal '(draft draft))
          (expect (mapcar #'transcripto-job-formats added) :to-equal '((txt) (txt)))
          (expect (transcripto-add-drafts (list "https://x.com/v")) :to-be nil)
          (expect (length (transcripto-jobs)) :to-equal 2)))))

  (it "runs the update hook when the queue or a status changes"
    (transcripto-queue-test-with-queue dir
      (let ((calls 0)
            (transcripto-queue-update-hook nil))
        (add-hook 'transcripto-queue-update-hook (lambda () (cl-incf calls)))
        (transcripto-add-drafts (list (expand-file-name "a.mp4" dir)) :backend 'fake)
        (expect calls :to-equal 1)
        (transcripto-enqueue (transcripto-drafts))
        (transcripto-queue-test--drain)
        (expect (< 2 calls) :to-be t))))

  (it "replaces the queue, cancelling a running job that is left out"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in (lambda (_command) '("sleep" "30")))
            (first (transcripto-queue-test--job dir "a"))
            (second (transcripto-queue-test--job dir "b"))
            (third (transcripto-queue-test--job dir "c")))
        (unwind-protect
            (progn
              (transcripto-enqueue (list first second))
              (expect (transcripto-job-status first) :to-equal 'running)
              (let ((wav (transcripto-job-wav first)))
                (setf (transcripto-job-status third) 'draft)
                (transcripto-replace-queue (list third second))
                (expect (transcripto-jobs) :to-equal (list third second))
                (expect (transcripto-job-status first) :to-equal 'draft)
                (expect (file-directory-p (file-name-directory wav)) :to-be nil)
                (expect transcripto--current :to-equal second)
                (expect (transcripto-job-status second) :to-equal 'running)
                (expect (transcripto-job-status third) :to-equal 'draft)
                (expect (transcripto-queue-test--log) :to-match "cancelled .*a\\.mp4")))
          (transcripto-cancel)))))

  (it "refuses a new job that would write the file of a waiting one"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in (lambda (_command) '("sleep" "30")))
            (first (transcripto-queue-test--job dir "a"))
            (second (transcripto-queue-test--job dir "b"))
            ;; Built outside `expect': a bare :type in there reads as the
            ;; OClosure type on Emacs 29.
            (clashing (transcripto-job-create :source (list :type 'file :path "/elsewhere/b.mp4")
                                              :backend 'fake :formats '(srt)
                                              :destination dir)))
        (unwind-protect
            (progn
              (transcripto-enqueue (list first second))
              (expect (transcripto-enqueue (list clashing)) :to-throw 'user-error)
              (expect (length (transcripto-jobs)) :to-equal 2))
          (transcripto-cancel)))))

  (it "writes under the name a job carries instead of the derived one"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--job dir "a" :name "renamed")))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (mapcar #'cdr (transcripto-job-outputs job))
                :to-equal (list (expand-file-name "renamed.srt" dir)
                                (expand-file-name "renamed.txt" dir)))
        (expect (mapcar #'cdr (transcripto-queue-test--command-summary))
                :to-equal '("renamed.wav" "renamed.wav"))))))

(describe "transcripto-playlist-url-p"
  (it "recognizes YouTube playlist URLs and nothing else"
    (expect (transcripto-playlist-url-p "https://www.youtube.com/playlist?list=PLx") :to-be t)
    (expect (transcripto-playlist-url-p "https://www.youtube.com/watch?list=PLx") :to-be t)
    (expect (transcripto-playlist-url-p "https://www.youtube.com/watch?v=abc&list=PLx") :to-be nil)
    (expect (transcripto-playlist-url-p "https://www.youtube.com/@channel") :to-be nil)
    (expect (transcripto-playlist-url-p "https://youtu.be/abc") :to-be nil)
    (expect (transcripto-playlist-url-p "https://vimeo.com/playlist") :to-be nil)))

(describe "a URL job"
  (it "is refused at enqueue when its URL names a playlist"
    (transcripto-queue-test-with-queue dir
      (expect (transcripto-enqueue
               (list (transcripto-job-create
                      :source '(:type url :url "https://www.youtube.com/playlist?list=PLx")
                      :backend 'fake :formats '(srt))))
              :to-throw 'user-error)
      (expect (transcripto-jobs) :to-be nil)))

  (it "fails when the download leaves more than one file behind"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (command)
               (let ((directory (transcripto-queue-test--fetch-directory command)))
                 (list "sh" "-c" (format "touch %s %s && echo file=%s"
                                         (shell-quote-argument (expand-file-name "1.webm" directory))
                                         (shell-quote-argument (expand-file-name "2.webm" directory))
                                         (shell-quote-argument (expand-file-name "1.webm" directory)))))))
            (job (transcripto-queue-test--url-job)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'failed)
        (expect (length transcripto-queue-test--commands) :to-equal 1)
        (expect (transcripto-queue-test--log) :to-match "failed: Playlist URLs are not supported yet"))))

  (it "skips after the download when the title-named outputs exist already"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in #'transcripto-queue-test--url-stand-in)
            (job (transcripto-queue-test--url-job)))
        (dolist (name '("My-Video.srt" "My-Video.txt"))
          (write-region "old" nil (expand-file-name name dir) nil 'silent))
        (transcripto-enqueue (list job))
        (let ((wav (transcripto-job-wav job)))
          (transcripto-queue-test--drain)
          (expect (transcripto-job-status job) :to-equal 'skipped)
          (expect (length transcripto-queue-test--commands) :to-equal 1)
          (expect (transcripto-queue-test--read (expand-file-name "My-Video.txt" dir)) :to-equal "old")
          (expect (file-directory-p (file-name-directory wav)) :to-be nil)
          (expect (transcripto-queue-test--log) :to-match "skipping https://x\\.com/v: outputs exist")))))

  (it "cuts long captions to the cue length"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (command)
               (let ((file (shell-quote-argument
                            (expand-file-name "abc.en.vtt" (transcripto-queue-test--fetch-directory command)))))
                 (list "sh" "-c"
                       (format "printf 'WEBVTT\\n\\n00:00:00.000 --> 00:00:04.000\\none two three four five six seven eight\\n' > %s"
                               file)))))
            (job (transcripto-queue-test--url-job :options '(:captions uploader :max-len 15))))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (mapcar #'transcripto-segment-text (transcripto-job-segments job))
                :to-equal '("one two three" "four five six" "seven eight")))))

  (it "downloads the audio, then normalizes and transcribes it under the title"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in #'transcripto-queue-test--url-stand-in)
            (job (transcripto-queue-test--url-job)))
        (transcripto-enqueue (list job))
        (let ((wav (transcripto-job-wav job)))
          (transcripto-queue-test--drain)
          (expect (transcripto-job-status job) :to-equal 'done)
          (let ((commands (reverse transcripto-queue-test--commands)))
            (expect (length commands) :to-equal 3)
            (expect (member "--print" (nth 0 commands)) :to-be-truthy)
            (expect (car (last (nth 0 commands))) :to-equal "https://x.com/v")
            (expect (transcripto-queue-test--fetch-directory (nth 0 commands))
                    :to-equal (file-name-directory wav))
            (expect (cadr (member "-i" (nth 1 commands)))
                    :to-equal (expand-file-name "abc.webm" (file-name-directory wav)))
            (expect (nth 2 commands) :to-equal (list "fake" wav)))
          ;; A bare :type inside `expect' reads as the OClosure type on
          ;; Emacs 29; backquote quotes the keyword.
          (expect (transcripto-job-source job)
                  :to-equal `(:type url :url "https://x.com/v" :title "My Video"
                              :path ,(expand-file-name "abc.webm" (file-name-directory wav))))
          (expect (transcripto-job-outputs job)
                  :to-equal `((srt . ,(expand-file-name "My-Video.srt" dir))
                              (txt . ,(expand-file-name "My-Video.txt" dir))))
          (expect (file-exists-p (expand-file-name "My-Video.txt" dir)) :to-be t)
          (expect (file-directory-p (file-name-directory wav)) :to-be nil)
          (expect (transcripto-queue-test--log) :to-match "downloading https://x\\.com/v")))))

  (it "keeps the download next to the outputs when asked"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in #'transcripto-queue-test--url-stand-in)
            (transcripto-keep-downloads t)
            (job (transcripto-queue-test--url-job)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (file-exists-p (expand-file-name "My-Video.webm" dir)) :to-be t)
        (expect (plist-get (transcripto-job-source job) :path)
                :to-equal (expand-file-name "My-Video.webm" dir))
        (expect (cadr (member "-i" (nth 1 (reverse transcripto-queue-test--commands))))
                :to-equal (expand-file-name "My-Video.webm" dir))
        (expect (transcripto-queue-test--log)
                :to-match (regexp-quote (format "kept %s" (abbreviate-file-name
                                                           (expand-file-name "My-Video.webm" dir))))))))

  (it "keeps the download in a destination that does not exist yet, over an older copy"
    (transcripto-queue-test-with-queue dir
      (let* ((transcripto-queue-test--stand-in #'transcripto-queue-test--url-stand-in)
             (transcripto-keep-downloads t)
             (out (expand-file-name "out/" dir))
             (kept (expand-file-name "My-Video.webm" out)))
        (dotimes (_ 2)
          (let ((job (transcripto-queue-test--url-job :destination out :force t)))
            (transcripto-enqueue (list job))
            (transcripto-queue-test--drain)
            (expect (transcripto-job-status job) :to-equal 'done)
            (expect (transcripto-queue-test--read kept) :to-equal "")
            (write-region "older" nil kept nil 'silent))))))

  (it "uses the captions the site has and skips recognition"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in #'transcripto-queue-test--url-stand-in)
            (job (transcripto-queue-test--url-job :options '(:captions any))))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (length transcripto-queue-test--commands) :to-equal 1)
        (let ((command (car transcripto-queue-test--commands)))
          (expect (member "--skip-download" command) :to-be-truthy)
          (expect (member "--write-auto-subs" command) :to-be-truthy)
          (expect (member "--sub-langs" command) :to-be nil))
        (expect (mapcar #'transcripto-segment-text (transcripto-job-segments job))
                :to-equal '("Hello there." "Bye."))
        (expect (plist-get (transcripto-job-source job) :title) :to-equal "My Video")
        (expect (transcripto-queue-test--read (expand-file-name "My-Video.txt" dir))
                :to-equal "Hello there. Bye.\n")
        (expect (seq-remove (lambda (line) (string-prefix-p "$" line)) (transcripto-queue-test--log-lines dir))
                :to-equal '("queued 1 job" "fetching captions for https://x.com/v" "title=My Video"
                            "using captions abc.en.vtt" "wrote DIR/My-Video.srt, DIR/My-Video.txt")))))

  (it "falls back to the download when no captions appear"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in
             (lambda (command)
               (if (member "--skip-download" command)
                   '("sh" "-c" "echo 'title=My Video'")
                 (transcripto-queue-test--url-stand-in command))))
            (job (transcripto-queue-test--url-job :options '(:captions uploader :language "fr"))))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (let ((commands (reverse transcripto-queue-test--commands)))
          (expect (length commands) :to-equal 4)
          (expect (cadr (member "--sub-langs" (nth 0 commands))) :to-equal "fr")
          (expect (member "--write-auto-subs" (nth 0 commands)) :to-be nil)
          (expect (member "--print" (nth 1 commands)) :to-be-truthy)
          (expect (member "--skip-download" (nth 1 commands)) :to-be nil))
        (expect (transcripto-job-segments job) :to-equal transcripto-queue-test--segments)
        (expect (file-exists-p (expand-file-name "My-Video.srt" dir)) :to-be t)
        (expect (transcripto-queue-test--log) :to-match "no captions for https://x\\.com/v"))))

  (it "fails when yt-dlp names no file"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--url-job)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'failed)
        (expect (length transcripto-queue-test--commands) :to-equal 1)
        (expect (transcripto-queue-test--log) :to-match "failed: No file named by yt-dlp"))))

  (it "shows its fetch command ahead of the backend line in a dry run"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (transcripto-dry-run (list (transcripto-queue-test--url-job)
                                 (transcripto-queue-test--url-job :options '(:captions uploader))))
      (expect 'make-process :not :to-have-been-called)
      (expect (transcripto-queue-test--log-lines dir)
              :to-equal
              '("dry run: https://x.com/v"
                "  true -f bestaudio/best --no-playlist -o DIR/%(id)s.%(ext)s --print after_move:title=%(title)s --print after_move:file=%(filepath)s https://x.com/v"
                "  fake DIR/v.wav"
                "  writes DIR/v.srt, DIR/v.txt"
                "dry run: https://x.com/v"
                "  true --skip-download --no-simulate --write-subs --sub-format vtt -o DIR/%(id)s --print title=%(title)s https://x.com/v"
                "  fake DIR/v.wav"
                "  writes DIR/v.srt, DIR/v.txt")))))

(describe "transcripto-cancel"
  (it "kills the running process and turns it and the queued jobs into drafts"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in (lambda (_command) '("sleep" "30")))
            (jobs (list (transcripto-queue-test--job dir "a")
                        (transcripto-queue-test--job dir "b"))))
        (expect (transcripto-enqueue jobs) :to-be jobs)
        (let ((wav (transcripto-job-wav (car jobs))))
          (expect (process-name transcripto--process) :to-match "\\`transcripto")
          (expect (transcripto-busy-p) :to-be t)
          (transcripto-cancel)
          (expect (transcripto-busy-p) :to-be nil)
          (expect (transcripto-drafts) :to-equal jobs)
          (expect (mapcar #'transcripto-job-status jobs) :to-equal '(draft draft))
          (expect (file-directory-p (file-name-directory wav)) :to-be nil)
          (expect (seq-some (lambda (process)
                              (string-prefix-p "transcripto" (process-name process)))
                            (process-list))
                  :to-be nil)
          (accept-process-output nil 0.2)
          (expect (length transcripto-queue-test--commands) :to-equal 1)
          (expect (transcripto-queue-test--log) :to-match "cancelled 2 jobs")))))

  (it "logs a single job as one"
    (transcripto-queue-test-with-queue dir
      (let ((transcripto-queue-test--stand-in (lambda (_command) '("sleep" "30"))))
        (transcripto-enqueue (list (transcripto-queue-test--job dir "a")))
        (transcripto-cancel)
        (expect (car (last (transcripto-queue-test--log-lines dir))) :to-equal "cancelled 1 job"))))

  (it "says so when nothing is running"
    (transcripto-queue-test-with-queue dir
      (spy-on 'message)
      (transcripto-cancel)
      (expect 'message :to-have-been-called-with "transcripto: nothing to cancel"))))

(describe "transcripto-dry-run"
  (it "logs the commands and outputs of every job and starts nothing"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (let ((job (transcripto-queue-test--job dir "a")))
        (transcripto-dry-run (list job))
        (expect 'make-process :not :to-have-been-called)
        (expect (transcripto-job-status job) :to-be nil)
        (expect (transcripto-busy-p) :to-be nil)
        (let ((log (transcripto-queue-test--log)))
          (expect log :to-match "dry run: .*a\\.mp4")
          (expect log :to-match "^  true -nostdin .* -ar 16000 .*a\\.wav$")
          (expect log :to-match "^  fake .*a\\.wav$")
          (expect log :to-match (format "^  writes %sa\\.srt, %sa\\.txt$"
                                        (regexp-quote dir) (regexp-quote dir))))
        (expect 'display-buffer :to-have-been-called-with
                (transcripto-log-buffer) '(nil (inhibit-same-window . t))))))

  (it "reports a job it would skip"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (write-region "" nil (expand-file-name "a.srt" dir) nil 'silent)
      (write-region "" nil (expand-file-name "a.txt" dir) nil 'silent)
      (transcripto-dry-run (list (transcripto-queue-test--job dir "a")))
      (expect (transcripto-queue-test--log) :to-match "^  skipped: outputs exist$"))))

;;; After-actions

(describe "after-actions"
  (it "open shows the txt in another window"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (let ((job (transcripto-queue-test--job dir "a" :after-action 'open))
            (txt (expand-file-name "a.txt" dir)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (unwind-protect
            ;; call 0 shows the log when the job is queued
            (let ((args (spy-calls-args-for 'display-buffer 1)))
              (expect (buffer-file-name (car args)) :to-equal txt)
              (expect (cadr args) :to-equal '(nil (inhibit-same-window . t))))
          (when-let* ((buffer (get-file-buffer txt)))
            (kill-buffer buffer))))))

  (it "open falls back to the first output when no prose was written"
    (transcripto-queue-test-with-queue dir
      (spy-on 'display-buffer)
      (let ((job (transcripto-queue-test--job dir "a" :after-action 'open :formats '(srt)))
            (srt (expand-file-name "a.srt" dir)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (unwind-protect
            (expect (buffer-file-name (car (spy-calls-args-for 'display-buffer 1)))
                    :to-equal srt)
          (when-let* ((buffer (get-file-buffer srt)))
            (kill-buffer buffer))))))

  (it "inserts and copies the transcript as it was written, whatever coding system Emacs prefers"
    (transcripto-queue-test-with-queue dir
      (transcripto-register-backend
       (transcripto-queue-test--backend
        :parse (lambda (_job) (list (transcripto-segment-create :start-ms 0 :end-ms 1000 :text "más libros")))))
      (with-coding-priority '(iso-latin-1)
        (with-temp-buffer
          (transcripto-enqueue (list (transcripto-queue-test--job dir "a" :after-action 'insert)))
          (transcripto-queue-test--drain)
          (expect (buffer-string) :to-equal "más libros\n")))))

  (it "keeps the marker an insert job came with and gives other jobs none"
    (transcripto-queue-test-with-queue dir
      (with-temp-buffer
        (insert "before after")
        (let* ((marker (copy-marker 8))
               (insert-job (transcripto-queue-test--job dir "a" :after-action 'insert :marker marker))
               (open-job (transcripto-queue-test--job dir "b")))
          (transcripto-enqueue (list insert-job open-job))
          (expect (transcripto-job-marker insert-job) :to-be marker)
          (expect (transcripto-job-marker open-job) :to-be nil)
          (transcripto-queue-test--drain)
          (expect (buffer-string) :to-equal "before Hello there. Bye.\nafter")))))

  (it "insert puts the text where point was when the job was queued"
    (transcripto-queue-test-with-queue dir
      (with-temp-buffer
        (insert "before after")
        (goto-char 8)
        (let ((job (transcripto-queue-test--job dir "a" :after-action 'insert)))
          (transcripto-enqueue (list job))
          (expect (marker-buffer (transcripto-job-marker job)) :to-be (current-buffer))
          (goto-char (point-min))
          (transcripto-queue-test--drain)
          (expect (buffer-string) :to-equal "before Hello there. Bye.\nafter")
          (expect (marker-buffer (transcripto-job-marker job)) :to-be nil)))))

  (it "insert into a killed buffer is logged and leaves the job done"
    (transcripto-queue-test-with-queue dir
      (let ((job (transcripto-queue-test--job dir "a" :after-action 'insert)))
        (with-temp-buffer
          (transcripto-enqueue (list job)))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-status job) :to-equal 'done)
        (expect (transcripto-queue-test--log) :to-match "after-action for .* failed"))))

  (it "copy puts the text on the kill ring"
    (transcripto-queue-test-with-queue dir
      (let ((kill-ring nil)
            (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil)
            (interprogram-paste-function nil)
            (job (transcripto-queue-test--job dir "a" :after-action 'copy)))
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (current-kill 0) :to-equal "Hello there. Bye.\n")
        (expect (transcripto-queue-test--log) :to-match "copied the transcript"))))

  (it "insert and copy write their files into the temporary directory"
    (transcripto-queue-test-with-queue dir
      (let* ((media (file-name-as-directory (expand-file-name "media" dir)))
             (job (transcripto-job-create
                   :source (list :type 'file :path (expand-file-name "a.mp4" media))
                   :backend 'fake :formats '(txt) :after-action 'copy))
             (kill-ring nil)
             (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil)
             (interprogram-paste-function nil))
        (make-directory media)
        (transcripto-enqueue (list job))
        (transcripto-queue-test--drain)
        (expect (transcripto-job-outputs job)
                :to-equal `((txt . ,(expand-file-name "a.txt" dir))))
        (expect (directory-files media nil "\\.txt\\'") :to-be nil)))))

(provide 'transcripto-queue-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-queue-tests.el ends here
