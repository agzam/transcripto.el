;;; transcripto-embark-tests.el --- Tests for the transcripto Embark action -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests against a real Embark, which `make test-embark' installs: the
;;  registration into Embark's maps, the action on each kind of target
;;  with `transient-setup' spied, the targets Embark's own finders hand
;;  over from org links, plain URLs and Dired, and the generated
;;  autoloads that arm the binding once Embark loads.
;;
;;; Code:

(require 'buttercup)
(require 'dired)
(require 'embark)
(require 'embark-org)
(require 'loaddefs-gen)
(require 'transcripto-embark)

;;; Helpers

(defmacro transcripto-embark-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun transcripto-embark-test--touch (dir &rest names)
  "Create empty files called NAMES inside DIR and return their paths."
  (mapcar (lambda (name)
            (let ((file (expand-file-name name dir)))
              (make-directory (file-name-directory file) t)
              (write-region "" nil file nil 'silent)
              file))
          names))

(defmacro transcripto-embark-test-with-queue (&rest body)
  "Run BODY on an empty queue with `transient-setup' spied."
  (declare (indent 0))
  `(let ((transcripto--queue nil)
         (transcripto--current nil)
         (transcripto--process nil)
         (transcripto-queue-update-hook nil)
         (inhibit-message t))
     (spy-on 'transient-setup)
     ,@body))

(defun transcripto-embark-test--unregister ()
  "Take the T binding out of both Embark maps again."
  (keymap-unset embark-file-map "T" t)
  (keymap-unset embark-url-map "T" t))

(defun transcripto-embark-test--drafts ()
  "Return the source strings of the drafts in the queue."
  (mapcar #'transcripto-job-source-string (transcripto-drafts)))

(defun transcripto-embark-test--first-target ()
  "Return (TYPE TARGET T-BINDING) for Embark's first target at point."
  (let* ((target (car (embark--targets)))
         (type (plist-get target :type)))
    (list type
          (plist-get target :target)
          (keymap-lookup (embark--action-keymap type nil) "T"))))

(defmacro transcripto-embark-test-with-autoloads (var &rest body)
  "Bind VAR to a freshly generated autoloads file of the package and run BODY.
The file sits in its own temporary directory: `loaddefs-generate' skips
every source older than an existing output file, so it must not exist."
  (declare (indent 1))
  `(let ((,var (expand-file-name "transcripto-autoloads.el"
                                 (make-temp-file "transcripto-autoloads" t))))
     (unwind-protect
         (progn
           (loaddefs-generate (file-name-directory (locate-library "transcripto-embark")) ,var)
           ,@body)
       (delete-directory (file-name-directory ,var) t))))

(defun transcripto-embark-test--file-text (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

;;; Registration

(describe "transcripto-embark-register"
  (after-each (transcripto-embark-test--unregister))

  (it "binds the action on T in the file and URL maps"
    (expect (keymap-lookup embark-file-map "T") :to-be nil)
    (expect (keymap-lookup embark-url-map "T") :to-be nil)
    (transcripto-embark-register)
    (expect (keymap-lookup embark-file-map "T") :to-be #'transcripto-embark-transcribe)
    (expect (keymap-lookup embark-url-map "T") :to-be #'transcripto-embark-transcribe))

  (it "changes nothing when called again"
    (transcripto-embark-register)
    (let ((file-map (copy-keymap embark-file-map))
          (url-map (copy-keymap embark-url-map)))
      (transcripto-embark-register)
      (expect embark-file-map :to-equal file-map)
      (expect embark-url-map :to-equal url-map)))

  (it "is autoloaded together with the hook that runs it once Embark loads"
    (transcripto-embark-test-with-autoloads file
      (let ((text (transcripto-embark-test--file-text file)))
        (expect text :to-match "(autoload 'transcripto-embark-register \"[^\"]*transcripto-embark\"")
        (expect text :to-match "(with-eval-after-load 'embark (transcripto-embark-register))"))))

  (it "binds T when the autoloads load with Embark already present"
    (transcripto-embark-test-with-autoloads file
      (load file nil 'nomessage)
      (expect (keymap-lookup embark-file-map "T") :to-be #'transcripto-embark-transcribe)
      (expect (keymap-lookup embark-url-map "T") :to-be #'transcripto-embark-transcribe))))

;;; The action

(describe "transcripto-embark-transcribe"
  (it "is a command, the way Embark calls actions"
    (expect (commandp #'transcripto-embark-transcribe) :to-be-truthy))

  (it "queues a file as a draft and opens the menu"
    (transcripto-embark-test-with-queue
      (spy-on 'message)
      (transcripto-embark-transcribe "/media/talk.mp4")
      (expect (transcripto-embark-test--drafts) :to-equal '("/media/talk.mp4"))
      (expect (transcripto-job-status (car (transcripto-jobs))) :to-be 'draft)
      (expect 'message :to-have-been-called-with "transcripto: %s from %s%s" "1 item" "embark" "")
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "expands the abbreviated file name Embark hands over"
    (transcripto-embark-test-with-queue
      (transcripto-embark-transcribe "~/media/talk.mp4")
      (expect (transcripto-embark-test--drafts)
              :to-equal (list (expand-file-name "~/media/talk.mp4")))))

  (it "queues the media files of a directory, found recursively"
    (transcripto-embark-test-with-queue
      (transcripto-embark-test-with-temp-dir dir
        (pcase-let ((`(,a ,_notes ,c) (transcripto-embark-test--touch dir "a.mp4" "notes.txt" "sub/c.wav")))
          (transcripto-embark-transcribe dir)
          (expect (transcripto-embark-test--drafts) :to-equal (list a c))
          (expect 'transient-setup :to-have-been-called-with 'transcripto)))))

  (it "queues a URL as a draft and opens the menu"
    (transcripto-embark-test-with-queue
      (transcripto-embark-transcribe "https://www.youtube.com/watch?v=jNQXAC9IVRw")
      (expect (transcripto-embark-test--drafts)
              :to-equal '("https://www.youtube.com/watch?v=jNQXAC9IVRw"))
      (expect 'transient-setup :to-have-been-called-with 'transcripto)))

  (it "accumulates drafts over the calls embark-act-all makes"
    (transcripto-embark-test-with-queue
      (transcripto-embark-transcribe "/media/a.mp4")
      (transcripto-embark-transcribe "/media/b.mp4")
      (transcripto-embark-transcribe "/media/a.mp4")
      (expect (transcripto-embark-test--drafts) :to-equal '("/media/a.mp4" "/media/b.mp4"))
      (expect 'transient-setup :to-have-been-called-times 3))))

;;; Embark's own targets

(describe "Embark's targets"
  (before-each (transcripto-embark-register))
  (after-each (transcripto-embark-test--unregister))

  (it "reach the action from an org link to a URL, with point anywhere on it"
    (with-temp-buffer
      (org-mode)
      (insert "see [[https://www.youtube.com/watch?v=jNQXAC9IVRw][zoo]] now")
      (goto-char 8)
      (expect (transcripto-embark-test--first-target)
              :to-equal '(org-url-link "https://www.youtube.com/watch?v=jNQXAC9IVRw"
                                       transcripto-embark-transcribe))
      (search-forward "zoo")
      (backward-char 1)
      (expect (transcripto-embark-test--first-target)
              :to-equal '(org-url-link "https://www.youtube.com/watch?v=jNQXAC9IVRw"
                                       transcripto-embark-transcribe))))

  (it "reach the action from an org link to a file"
    (with-temp-buffer
      (org-mode)
      (insert "[[file:/media/talk.mp4][talk]]")
      (goto-char 4)
      (expect (transcripto-embark-test--first-target)
              :to-equal '(org-file-link "/media/talk.mp4" transcripto-embark-transcribe))))

  (it "reach the action from a plain URL and from the URL part of a markdown link"
    (with-temp-buffer
      (insert "see https://www.youtube.com/watch?v=jNQXAC9IVRw now")
      (goto-char 10)
      (expect (transcripto-embark-test--first-target)
              :to-equal '(url "https://www.youtube.com/watch?v=jNQXAC9IVRw"
                              transcripto-embark-transcribe)))
    (with-temp-buffer
      (insert "[zoo](https://www.youtube.com/watch?v=jNQXAC9IVRw)")
      (goto-char 12)
      (expect (transcripto-embark-test--first-target)
              :to-equal '(url "https://www.youtube.com/watch?v=jNQXAC9IVRw"
                              transcripto-embark-transcribe))
      ;; Embark has no markdown finder: on the link text it sees a word.
      (goto-char 3)
      (expect (car (transcripto-embark-test--first-target)) :to-be 'identifier)))

  (it "reach the action from a Dired line, the file name abbreviated"
    (transcripto-embark-test-with-temp-dir dir
      (let ((file (car (transcripto-embark-test--touch dir "a.mp4"))))
        (with-current-buffer (dired-noselect dir)
          (dired-goto-file file)
          ;; Embark hands over `abbreviate-file-name' of the file, which
          ;; starts with ~ whenever the temporary directory sits under HOME.
          (expect (transcripto-embark-test--first-target)
                  :to-equal (list 'file (abbreviate-file-name file) 'transcripto-embark-transcribe))
          (kill-buffer))))))

;;; transcripto-embark-tests.el ends here
