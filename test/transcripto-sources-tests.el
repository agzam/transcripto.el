;;; transcripto-sources-tests.el --- Tests for the transcripto entry commands -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the target resolvers, the directory scan, the URL reader,
;;  the job constructors and the three entry commands.  The queue is
;;  spied on, so nothing runs.
;;
;;; Code:

(require 'buttercup)
(require 'dired)
(require 'transcripto)

;;; Helpers

(defmacro transcripto-sources-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun transcripto-sources-test--touch (dir &rest names)
  "Create empty files called NAMES inside DIR and return their paths.
A name with a directory part gets that directory created."
  (mapcar (lambda (name)
            (let ((file (expand-file-name name dir)))
              (make-directory (file-name-directory file) t)
              (write-region "" nil file nil 'silent)
              file))
          names))

(defmacro transcripto-sources-test-with-dired (dir &rest body)
  "Run BODY in a Dired buffer on DIR, then kill the buffer."
  (declare (indent 1))
  `(let ((buffer (dired-noselect ,dir)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer))))

(defun transcripto-sources-test--mark (&rest files)
  "Mark FILES in the current Dired buffer."
  (dolist (file files)
    (dired-goto-file file)
    (dired-mark 1)))

(defmacro transcripto-sources-test-with-kill-ring (kills &rest body)
  "Run BODY with KILLS as the kill ring and the system clipboard out of reach."
  (declare (indent 1))
  `(let ((kill-ring ,kills)
         (kill-ring-yank-pointer nil)
         (interprogram-paste-function nil))
     ,@body))

(defmacro transcripto-sources-test-without-context (&rest body)
  "Run BODY in an empty buffer with an empty kill ring."
  (declare (indent 0))
  `(transcripto-sources-test-with-kill-ring nil
     (with-temp-buffer ,@body)))

(defun transcripto-sources-test--sources (jobs)
  "Return the source plists of JOBS."
  (mapcar #'transcripto-job-source jobs))

;;; Context

(describe "transcripto-context-targets"
  (it "takes the marked media files in Dired and leaves other marked files alone"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,a ,b ,_c ,d)
                   (transcripto-sources-test--touch dir "a.mp4" "b.txt" "c.mp3" "d.MKV")))
        (transcripto-sources-test-with-dired dir
          (transcripto-sources-test--mark a b d)
          (expect (transcripto-context-targets) :to-equal (list a d))))))

  (it "takes the media file at point in Dired when nothing is marked"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,_a ,b ,c) (transcripto-sources-test--touch dir "a.mp4" "b.txt" "c.mp3")))
        (transcripto-sources-test-with-kill-ring nil
          (transcripto-sources-test-with-dired dir
            (dired-goto-file c)
            (expect (transcripto-context-targets) :to-equal (list c))
            (dired-goto-file b)
            (expect (transcripto-context-targets) :to-be nil))))))

  (it "takes the media file the buffer visits"
    (with-temp-buffer
      (setq buffer-file-name "/media/talk.mp4")
      (expect (transcripto-context-targets) :to-equal '("/media/talk.mp4"))
      (setq buffer-file-name nil)))

  (it "ignores a visited file that is not media"
    (transcripto-sources-test-without-context
      (setq buffer-file-name "/notes/talk.org")
      (expect (transcripto-context-targets) :to-be nil)
      (setq buffer-file-name nil)))

  (it "takes the URL at point"
    (with-temp-buffer
      (insert "see https://youtu.be/abc123 now")
      (goto-char 10)
      (expect (transcripto-context-targets) :to-equal '("https://youtu.be/abc123"))))

  (it "prefers the visited media file to a URL at point"
    (with-temp-buffer
      (insert "https://youtu.be/abc123")
      (goto-char 3)
      (setq buffer-file-name "/media/talk.mp4")
      (expect (transcripto-context-targets) :to-equal '("/media/talk.mp4"))
      (setq buffer-file-name nil)))

  (it "takes a URL from the head of the kill ring, trimmed"
    (with-temp-buffer
      (insert "plain text")
      (transcripto-sources-test-with-kill-ring '(" https://x.com/v \n" "https://old.com/")
        (expect (transcripto-context-targets) :to-equal '("https://x.com/v")))))

  (it "offers nothing when the kill ring holds no URL or is empty"
    (with-temp-buffer
      (insert "plain text")
      (transcripto-sources-test-with-kill-ring '("not a url" "https://old.com/")
        (expect (transcripto-context-targets) :to-be nil))
      (transcripto-sources-test-with-kill-ring nil
        (expect (transcripto-context-targets) :to-be nil)))))

;;; Directories

(describe "transcripto-directory-media"
  (it "lists the media files of a directory by extension, in name order"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,b ,a ,_notes ,_c)
                   (transcripto-sources-test--touch dir "b.mp4" "A.MP3" "notes.txt" "sub/c.wav")))
        (expect (transcripto-directory-media dir) :to-equal (list a b)))))

  (it "descends into subdirectories when asked"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,b ,a ,_notes ,c)
                   (transcripto-sources-test--touch dir "b.mp4" "A.MP3" "notes.txt" "sub/c.wav")))
        (expect (transcripto-directory-media dir t) :to-equal (list a b c))))))

;;; URLs

(describe "transcripto-read-urls"
  (it "takes the URLs on the lines of the active region"
    (with-temp-buffer
      (insert "https://a.com/1\n  a note \n  https://b.com/2  \n\n")
      (let ((transient-mark-mode t))
        (push-mark (point-min) t t)
        (goto-char (point-max))
        (expect (transcripto-read-urls) :to-equal '("https://a.com/1" "https://b.com/2")))))

  (it "reads URLs until an empty answer"
    (let ((answers '("https://a.com/1" "  https://b.com/2 " "")))
      (spy-on 'read-string :and-call-fake (lambda (&rest _) (pop answers)))
      (with-temp-buffer
        (expect (transcripto-read-urls) :to-equal '("https://a.com/1" "https://b.com/2")))))

  (it "refuses an answer that is not a URL"
    (spy-on 'read-string :and-return-value "nope")
    (with-temp-buffer
      (expect (transcripto-read-urls) :to-throw 'user-error))))

;;; Jobs

(describe "the job constructors"
  (it "build a file job on the expanded path with the slots applied"
    (let ((job (transcripto-job-for-file "~/x/a.mp4" :formats '(txt) :backend 'fake)))
      ;; A bare :type inside `expect' reads as the OClosure type on Emacs 29;
      ;; backquote quotes the keyword.
      (expect (transcripto-job-source job)
              :to-equal `(:type file :path ,(expand-file-name "~/x/a.mp4")))
      (expect (transcripto-job-formats job) :to-equal '(txt))
      (expect (transcripto-job-backend job) :to-equal 'fake)))

  (it "build a URL job"
    (let ((job (transcripto-job-for-url "https://x.com/v" :destination "/out/")))
      (expect (transcripto-job-source job) :to-equal '(:type url :url "https://x.com/v"))
      (expect (transcripto-job-destination job) :to-equal "/out/")))

  (it "route targets by their shape"
    (let* ((jobs (transcripto-jobs-for-targets '("/media/a.mp4" "https://x.com/v") :formats '(srt)))
           ;; Read outside `expect': a bare :type in there reads as the
           ;; OClosure type on Emacs 29.
           (types (mapcar (lambda (job) (plist-get (transcripto-job-source job) :type)) jobs)))
      (expect types :to-equal '(file url))
      (expect (mapcar #'transcripto-job-formats jobs) :to-equal '((srt) (srt))))))

;;; Commands

(describe "transcripto"
  (before-each
    (spy-on 'transcripto-enqueue :and-call-fake #'identity))

  (it "queues a job for every target the context offers"
    (with-temp-buffer
      (setq buffer-file-name "/media/talk.mp4")
      (call-interactively #'transcripto)
      (setq buffer-file-name nil))
    (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 0)))
            :to-equal '((:type file :path "/media/talk.mp4"))))

  (it "asks for a file when the context offers nothing"
    (spy-on 'read-file-name :and-return-value "/media/other.mp3")
    (transcripto-sources-test-without-context
      (call-interactively #'transcripto))
    (expect 'read-file-name :to-have-been-called)
    (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 0)))
            :to-equal '((:type file :path "/media/other.mp3"))))

  (it "loads the default backend"
    (transcripto '("/media/talk.mp4"))
    (expect (featurep 'transcripto-whisper-cpp) :to-be t)))

(describe "transcripto-directory"
  (before-each
    (spy-on 'transcripto-enqueue :and-call-fake #'identity))

  (it "queues the media files of the directory, descending on a prefix argument"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,a ,_notes ,c) (transcripto-sources-test--touch dir "a.mp4" "notes.txt" "sub/c.wav")))
        (spy-on 'read-directory-name :and-return-value dir)
        (let ((current-prefix-arg nil))
          (call-interactively #'transcripto-directory))
        (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 0)))
                :to-equal `((:type file :path ,a)))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'transcripto-directory))
        (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 1)))
                :to-equal `((:type file :path ,a) (:type file :path ,c))))))

  (it "refuses a directory without media"
    (transcripto-sources-test-with-temp-dir dir
      (transcripto-sources-test--touch dir "notes.txt")
      (expect (transcripto-directory dir) :to-throw 'user-error)
      (expect 'transcripto-enqueue :not :to-have-been-called))))

(describe "transcripto-url"
  (before-each
    (spy-on 'transcripto-enqueue :and-call-fake #'identity))

  (it "queues a URL job per URL"
    (transcripto-url '("https://a.com/1" "https://b.com/2"))
    (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 0)))
            :to-equal '((:type url :url "https://a.com/1") (:type url :url "https://b.com/2"))))

  (it "reads its URLs interactively"
    (spy-on 'transcripto-read-urls :and-return-value '("https://a.com/1"))
    (call-interactively #'transcripto-url)
    (expect (transcripto-sources-test--sources (car (spy-calls-args-for 'transcripto-enqueue 0)))
            :to-equal '((:type url :url "https://a.com/1"))))

  (it "refuses to run without a URL"
    (expect (transcripto-url nil) :to-throw 'user-error)
    (expect 'transcripto-enqueue :not :to-have-been-called)))

(provide 'transcripto-sources-tests)
;;; transcripto-sources-tests.el ends here
