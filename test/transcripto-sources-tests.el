;;; transcripto-sources-tests.el --- Tests for the transcripto entry commands -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the source resolvers, the directory scan and expansion,
;;  the URL reader, the job constructors and `transcripto-transcribe'.
;;  The queue is spied on, so nothing runs.
;;
;;; Code:

(require 'buttercup)
(require 'dired)
(require 'test-check)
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

(describe "transcripto-context-sources"
  (it "takes the marked media files and directories in Dired, other marks aside"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,a ,b ,_c ,d ,_e)
                   (transcripto-sources-test--touch dir "a.mp4" "b.txt" "c.mp3" "d.MKV" "sub/e.wav")))
        (transcripto-sources-test-with-dired dir
          (transcripto-sources-test--mark a b d (expand-file-name "sub" dir))
          (expect (transcripto-context-sources)
                  :to-equal (list a d (expand-file-name "sub" dir)))))))

  (it "takes the media file at point in Dired when nothing is marked"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,_a ,b ,c) (transcripto-sources-test--touch dir "a.mp4" "b.txt" "c.mp3")))
        (transcripto-sources-test-with-kill-ring nil
          (transcripto-sources-test-with-dired dir
            (dired-goto-file c)
            (expect (transcripto-context-sources) :to-equal (list c))
            (dired-goto-file b)
            (expect (transcripto-context-sources) :to-be nil))))))

  (it "takes the media file the buffer visits"
    (with-temp-buffer
      (setq buffer-file-name "/media/talk.mp4")
      (expect (transcripto-context-sources) :to-equal '("/media/talk.mp4"))
      (setq buffer-file-name nil)))

  (it "ignores a visited file that is not media"
    (transcripto-sources-test-without-context
      (setq buffer-file-name "/notes/talk.org")
      (expect (transcripto-context-sources) :to-be nil)
      (setq buffer-file-name nil)))

  (it "takes the URLs, files and directories on the lines of the active region"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,a) (transcripto-sources-test--touch dir "a.mp4")))
        (with-temp-buffer
          (insert "  https://a.com/1\t\n  a note \n" a "\n" dir "\n/nowhere/x.mp4\n")
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (expect (transcripto-context-sources) :to-equal (list "https://a.com/1" a dir)))))))

  (it "takes the URL at point"
    (with-temp-buffer
      (insert "see https://youtu.be/abc123 now")
      (goto-char 10)
      (expect (transcripto-context-sources) :to-equal '("https://youtu.be/abc123"))))

  (it "prefers the visited media file to a URL at point"
    (with-temp-buffer
      (insert "https://youtu.be/abc123")
      (goto-char 3)
      (setq buffer-file-name "/media/talk.mp4")
      (expect (transcripto-context-sources) :to-equal '("/media/talk.mp4"))
      (setq buffer-file-name nil)))

  (it "takes a URL from the head of the kill ring, trimmed"
    (with-temp-buffer
      (insert "plain text")
      (transcripto-sources-test-with-kill-ring '(" https://x.com/v \n" "https://old.com/")
        (expect (transcripto-context-sources) :to-equal '("https://x.com/v")))))

  (it "offers nothing when the kill ring holds no URL or is empty"
    (with-temp-buffer
      (insert "plain text")
      (transcripto-sources-test-with-kill-ring '("not a url" "https://old.com/")
        (expect (transcripto-context-sources) :to-be nil))
      (transcripto-sources-test-with-kill-ring nil
        (expect (transcripto-context-sources) :to-be nil)))))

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
        (expect (transcripto-directory-media dir t) :to-equal (list a b c)))))

  (it "takes no directory for a media file, whatever its name"
    (transcripto-sources-test-with-temp-dir dir
      (let ((files (transcripto-sources-test--touch dir "clips.mp4/a.mp4")))
        (expect (transcripto-directory-media dir t) :to-equal files)
        (expect (transcripto-directory-media dir) :to-be nil))))

  (it "goes on past a subdirectory it may not read"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let* ((`(,a ,hidden) (transcripto-sources-test--touch dir "a.mp4" "locked/b.mp4"))
                   (locked (file-name-directory hidden)))
        (unwind-protect
            (progn
              (set-file-modes locked 0)
              (assume (not (file-readable-p locked)) "root reads every directory")
              (expect (transcripto-directory-media dir t) :to-equal (list a)))
          (set-file-modes locked #o700))))))

(describe "transcripto-expand-sources"
  (it "returns each file and URL once, and the same list when it expands that again"
    (transcripto-sources-test-with-temp-dir dir
      (transcripto-sources-test--touch dir "a.mp4" "b.txt" "sub/c.wav" "sub/deep/d.MKV" "empty/notes.org")
      (tc/checking "expand" 50
          [sources (gen/list (gen/elements '("a.mp4" "b.txt" "sub/" "sub" "sub/c.wav" "./sub/../a.mp4" "gone.mp4" "empty/"
                                             "https://x.com/v" "https://x.com/v?t=1")))]
        (let* ((default-directory dir)
               (inhibit-message t)
               (expanded (transcripto-expand-sources sources)))
          (expect (delete-dups (copy-sequence expanded)) :to-equal expanded)
          (expect (transcripto-expand-sources expanded) :to-equal expanded)
          (dolist (source sources)
            (cond ((string-prefix-p "https" source) (expect expanded :to-contain source))
                  ((string-suffix-p "a.mp4" source) (expect expanded :to-contain (expand-file-name "a.mp4" dir)))
                  ((string-prefix-p "sub" source) (expect expanded :to-contain (expand-file-name "sub/c.wav" dir)))))))))

  (it "keeps URLs, expands files and scans directories recursively, once each"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,b ,a ,_notes ,c)
                   (transcripto-sources-test--touch dir "b.mp4" "A.MP3" "notes.txt" "sub/c.wav")))
        (expect (transcripto-expand-sources (list "https://x.com/v" dir b "https://x.com/v"))
                :to-equal (list "https://x.com/v" a b c))
        (expect (transcripto-expand-sources (list "~/x/a.mp4"))
                :to-equal (list (expand-file-name "~/x/a.mp4"))))))

  (it "reports a directory without media and yields nothing for it"
    (transcripto-sources-test-with-temp-dir dir
      (transcripto-sources-test--touch dir "notes.txt")
      (spy-on 'message)
      (expect (transcripto-expand-sources (list dir)) :to-be nil)
      (expect 'message :to-have-been-called-with "transcripto: no media files in %s"
              (abbreviate-file-name dir)))))

(describe "transcripto-source-kind"
  (it "tells URLs, directories and files apart"
    (transcripto-sources-test-with-temp-dir dir
      (expect (transcripto-source-kind "https://x.com/v") :to-equal 'url)
      (expect (transcripto-source-kind dir) :to-equal 'directory)
      (expect (transcripto-source-kind "/nowhere/raw/") :to-equal 'directory)
      (expect (transcripto-source-kind "/nowhere/a.mp4") :to-equal 'file))))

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
        (expect (transcripto-read-urls) :to-equal '("https://a.com/1" "https://b.com/2")))
      (expect 'read-string :to-have-been-called-with "URL (empty to finish): ")))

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

  (it "route sources by their shape"
    (let* ((jobs (transcripto-jobs-for-sources '("/media/a.mp4" "https://x.com/v") :formats '(srt)))
           ;; Read outside `expect': a bare :type in there reads as the
           ;; OClosure type on Emacs 29.
           (types (mapcar (lambda (job) (plist-get (transcripto-job-source job) :type)) jobs)))
      (expect types :to-equal '(file url))
      (expect (mapcar #'transcripto-job-formats jobs) :to-equal '((srt) (srt))))))

;;; Scripts

(describe "transcripto-transcribe"
  (before-each
    (spy-on 'transcripto-enqueue :and-call-fake #'identity))

  (it "queues a job per expanded source with the slots applied and loads the backend"
    (transcripto-sources-test-with-temp-dir dir
      (pcase-let ((`(,a ,_notes ,c) (transcripto-sources-test--touch dir "a.mp4" "notes.txt" "sub/c.wav")))
        (let ((jobs (transcripto-transcribe (list dir "https://x.com/v") :formats '(org) :name "n")))
          (expect (transcripto-sources-test--sources jobs)
                  :to-equal `((:type file :path ,a) (:type file :path ,c) (:type url :url "https://x.com/v")))
          (expect (mapcar #'transcripto-job-formats jobs) :to-equal '((org) (org) (org)))
          (expect (mapcar #'transcripto-job-name jobs) :to-equal '("n" "n" "n"))
          ;; a script opens nothing unless it asks, unlike the menu
          (expect (mapcar #'transcripto-job-after-action jobs) :to-equal '(nil nil nil))
          (expect (featurep 'transcripto-whisper-cpp) :to-be t)))))

  (it "finds the backend and the yt-dlp commands from a script that loads transcripto.el alone"
    (transcripto-sources-test-with-temp-dir dir
      (let ((script '(progn
                       (setq transcripto-ffmpeg-program "true"
                             transcripto-ytdlp-program "true"
                             transcripto-whisper-cpp-program "true")
                       (transcripto-transcribe '("https://x.com/v"))
                       (while (transcripto-busy-p) (accept-process-output nil 0.01))
                       (princ (with-current-buffer transcripto-log-buffer-name (buffer-string))))))
        (expect (with-temp-buffer
                  (call-process (expand-file-name invocation-name invocation-directory) nil '(t nil) nil
                                "-Q" "--batch" "--init-directory" dir
                                "-L" (file-name-directory (locate-library "transcripto"))
                                "-l" "transcripto" "--eval" (prin1-to-string script))
                  (buffer-string))
                :to-match "\\$ true -f bestaudio/best .* https://x\\.com/v\n.* failed: No file named by yt-dlp\n")))))

(provide 'transcripto-sources-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-sources-tests.el ends here
