;;; transcripto-keys.el --- Keys typed into emacs -nw, with the real programs -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Types each case into terminal Emacsen of their own, plain and evil, on
;;  ptys, and reads the results through their servers.  ffmpeg, whisper-cli
;;  and yt-dlp run for real; a server in this Emacs plays the media site.
;;  TRANSCRIPTO_KEYS_REV tries the sources of a revision, such as origin/main.
;;
;;; Code:

(require 'cl-lib)
(require 'server)
(require 'subr-x)
;; for the sample, the model and the command that fetches it
(require 'transcripto-whisper-cpp-integration-tests)

(defconst transcripto-keys--root
  (file-name-directory (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "The checkout.")

(defconst transcripto-keys--rev (getenv "TRANSCRIPTO_KEYS_REV")
  "The revision whose sources to try, or nil for the working tree.")

(defconst transcripto-keys--dir (file-name-as-directory (make-temp-file "transcripto-keys" t))
  "Where the run keeps its homes, sockets, media and transcripts.")

(defconst transcripto-keys--sockets (expand-file-name "sockets" transcripto-keys--dir)
  "Where the Emacsen listen.")

(defconst transcripto-keys--long-title (make-string 100 ?語)
  "A title of a hundred characters, YouTube's limit, and 300 bytes.")

;;; The media site

(defconst transcripto-keys--captions
  (concat "WEBVTT\n\n1\n00:01.000 --> 00:02.000\n\n"
          "2\n00:02.000\t-->\t00:03.000\n<b>Tom</b> &amp; Ann &lt;3\n\n"
          "3\n00:03.000 --> 00:04.000\n&quot;Yes.&quot;\n")
  "Captions with an empty cue, tabs, markup and entities.")

(defun transcripto-keys--answer (path media)
  "Return (TYPE . BODY), what the site answers at PATH; MEDIA is its audio file."
  (let ((page (lambda (title track)
                (cons "text/html; charset=utf-8"
                      (encode-coding-string
                       (format "<html><head><title>%s</title></head><body><video><source src=\"/v.mp3\" type=\"audio/mpeg\">%s</video></body></html>"
                               title track)
                       'utf-8)))))
    (pcase path
      ("/long" (funcall page transcripto-keys--long-title ""))
      ("/captioned" (funcall page "Captioned" "<track kind=\"captions\" srclang=\"en\" src=\"/c.vtt\">"))
      ("/c.vtt" (cons "text/vtt" transcripto-keys--captions))
      (_ (cons "audio/mpeg" (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally media)
                              (buffer-string)))))))

(defun transcripto-keys--serve (media)
  "Start the media site with the audio file MEDIA and return its address."
  (let ((site (make-network-process
               :name "transcripto-keys-site" :server t :host "127.0.0.1" :service t :coding 'binary :noquery t
               :filter (lambda (process request)
                         (when (string-match "\\`\\([A-Z]+\\) \\([^ ]+\\) " request)
                           (let ((head (equal (match-string 1 request) "HEAD")))
                             (pcase-let ((`(,type . ,body) (transcripto-keys--answer (match-string 2 request) media)))
                               (process-send-string
                                process (format "HTTP/1.1 200 OK\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                                type (length body) (if head "" body))))
                             (process-send-eof process)))))))
    (format "http://127.0.0.1:%d" (process-contact site :service))))

;;; The Emacsen typed into

(defun transcripto-keys--source ()
  "Return the directory of the sources to try."
  (if (not transcripto-keys--rev)
      transcripto-keys--root
    (let ((dir (expand-file-name "source/" transcripto-keys--dir))
          (default-directory transcripto-keys--root))
      (make-directory dir)
      (unless (zerop (call-process-shell-command
                      (format "git archive %s | tar -x -C %s" (shell-quote-argument transcripto-keys--rev)
                              (shell-quote-argument dir))))
        (error "No revision %s" transcripto-keys--rev))
      dir)))

(defun transcripto-keys--init (profile source)
  "Return the setup form of the Emacs of PROFILE, with transcripto from SOURCE."
  `(progn
     (setq package-user-dir ,package-user-dir
           native-comp-jit-compilation nil
           inhibit-startup-screen t
           ring-bell-function #'ignore
           server-name ,profile
           server-socket-dir ,transcripto-keys--sockets)
     (package-activate-all)
     (add-to-list 'load-path ,source)
     (require 'transcripto-menu)
     (require 'dired)
     (setq transcripto-whisper-cpp-model-directory ,transcripto-whisper-cpp-itest--model-directory
           transcripto-whisper-cpp-default-model ,transcripto-whisper-cpp-itest--model
           transcripto-skip-silence nil
           transcripto-url-output-directory ,(expand-file-name (concat profile "/out/") transcripto-keys--dir)
           evil-want-keybinding nil)
     (defun transcripto-keys-rows ()
       "Return the lines of the panel as lists of fields."
       (with-current-buffer transcripto-queue-buffer-name
         (mapcar (lambda (line) (split-string line "\t"))
                 (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))))
     (defun transcripto-keys-text (extension)
       "Return the transcript with EXTENSION of the first job in the queue."
       (with-temp-buffer
         (insert-file-contents (alist-get extension (transcripto-job-outputs (car (transcripto-jobs)))))
         (buffer-string)))
     (when (equal ,profile "evil")
       (require 'evil)
       (evil-mode 1))
     (server-start)))

(defun transcripto-keys--eval (profile form)
  "Return the value of FORM in the Emacs of PROFILE."
  (let ((server-socket-dir transcripto-keys--sockets))
    (with-timeout (20 (error "No answer from the Emacs of %s" profile))
      (server-eval-at profile form))))

(defun transcripto-keys--wait (profile form seconds)
  "Return non-nil once FORM is non-nil in the Emacs of PROFILE, within SECONDS."
  (with-timeout (seconds nil)
    (while (not (ignore-errors (transcripto-keys--eval profile form)))
      (accept-process-output nil 0.1))
    t))

(defun transcripto-keys--start (profile source)
  "Start the Emacs of PROFILE, with SOURCE, on a pty and return its process."
  (let* ((default-directory transcripto-keys--dir)
         (home (expand-file-name (concat profile "/")))
         (process-environment (list (concat "PATH=" (getenv "PATH")) (concat "HOME=" home) (concat "TMPDIR=" home)
                                    "TERM=xterm-256color" "LANG=C.UTF-8"))
         (process (progn
                    (make-directory (concat home "init") t)
                    (make-process :name profile :connection-type 'pty :filter #'ignore :noquery t
                                  :command (list (expand-file-name invocation-name invocation-directory)
                                                 "-nw" "-Q" "--init-directory" (concat home "init")
                                                 "--eval" (prin1-to-string (transcripto-keys--init profile source)))))))
    (set-process-window-size process 40 140)
    (unless (transcripto-keys--wait profile t 30)
      (error "The Emacs of %s did not start" profile))
    process))

(defun transcripto-keys--bytes (event)
  "Return what a terminal sends for EVENT."
  (pcase event
    ('M-up "\e[1;3A")
    (?\C-\s "\0")
    ((and (pred integerp) (guard (/= 0 (logand event ?\M-\0))))
     (concat "\e" (string (logxor event ?\M-\0))))
    (_ (encode-coding-string (string event) 'utf-8))))

(defun transcripto-keys--type (process keys)
  "Type KEYS, in the notation of `kbd', into the Emacs of PROCESS."
  (dolist (event (append (kbd keys) nil))
    (process-send-string process (transcripto-keys--bytes event))
    (accept-process-output nil 0.05))
  (accept-process-output nil 0.3))

;;; The cases

(defun transcripto-keys--cases (media site)
  "Return the cases on the audio file MEDIA and the media site SITE.
Each is a plist: :name, :setup, a form; :keys, a string or an alist by
profile; :until, a form to wait for; :check, a form; :value, what it
returns."
  (let ((panel (lambda (&rest sources) `(progn (transcripto-add-drafts ',sources) (transcripto-queue) (goto-char (point-min))
                                               (forward-line 1))))
        (idle '(and (transcripto-jobs) (not (transcripto-busy-p)) (not (transcripto-drafts))))
        (statuses '(mapcar #'transcripto-job-status (transcripto-jobs))))
    `((:name "writes every format of a file marked in Dired"
       :setup (progn (dired ,(file-name-directory media)) (dired-goto-file ,media))
       :keys "M-x transcripto RET v o RET"
       :until ,idle
       :check (list (car ,statuses)
                    (mapcar #'car (transcripto-job-outputs (car (transcripto-jobs))))
                    (mapcar (lambda (format) (and (string-match-p "ask not" (transcripto-keys-text format)) t)) '(srt vtt txt org)))
       :value (done (srt vtt txt org) (t t t t)))
      (:name "reads the captions of a site and writes them as WebVTT"
       :keys ,(concat "M-x transcripto-url RET " site "/captioned RET RET v RET")
       :until ,idle
       :check (list ,statuses (transcripto-keys-text 'txt) (string-search "Tom &amp; Ann &lt;3" (transcripto-keys-text 'vtt)))
       :value ((done) "Tom & Ann <3 \"Yes.\"\n" ,(length "WEBVTT\n\n00:00:02.000 --> 00:00:04.000\n")))
      (:name "transcribes a download whose title is longer than a file name can be"
       :keys ,(concat "M-x transcripto-url RET " site "/long RET RET RET")
       :until ,idle
       :check (list ,statuses (file-name-base (alist-get 'txt (transcripto-job-outputs (car (transcripto-jobs))))))
       :value ((done) ,(make-string 80 ?語)))
      (:name "keeps a long source and its name apart in the panel"
       :setup ,(funcall panel (concat "/" (make-string 75 ?a) ".mp4"))
       :keys ""
       :check (with-selected-window (get-buffer-window transcripto-queue-buffer-name)
                (redisplay t)
                (let ((column (lambda (at) (car (posn-col-row (posn-at-point at)))))
                      (name (save-excursion (search-forward "\t"))))
                  (- (funcall column name) (funcall column (- name 2)))))
       :value 3)
      (:name "sets the formats of the selected line alone"
       :setup ,(funcall panel "/media/a.mp4" "/media/b.mp4")
       :keys (("plain" . "C-SPC C-n C-c C-f org RET") ("evil" . "V C-c C-f org RET"))
       :check (mapcar (lambda (row) (nth 2 row)) (cdr (transcripto-keys-rows)))
       :value ("org" "srt txt"))
      (:name "leaves the first item first when it is moved up"
       :setup ,(funcall panel "/media/a.mp4" "/media/b.mp4")
       :keys (("plain" . "M-< C-k C-k M-<up>") ("evil" . "g g d d M-<up>"))
       :check (mapcar #'cadr (transcripto-keys-rows))
       :value ("a" "b"))
      (:name "drops every edit on abort, after a refused submit too"
       :setup ,(funcall panel "/media/a.mp4")
       :keys (("plain" . "C-c C-n C-a C-k new RET M-> no SPC path C-c C-c C-c C-k")
              ("evil" . "C-c C-n C-a C-k new RET G i no SPC path ESC C-c C-c C-c C-k"))
       :check (list (get-buffer transcripto-queue-buffer-name) (transcripto-job-name (car (transcripto-jobs))))
       :value (nil nil)))))

(defun transcripto-keys--run (profile process case)
  "Run CASE in the Emacs of PROFILE, PROCESS, print its line and return its verdict."
  (transcripto-keys--type process "C-g C-g C-g")
  (transcripto-keys--eval profile '(progn (transcripto-cancel)
                                          (transcripto-replace-queue nil)
                                          (when (get-buffer "*transcripto-queue*") (kill-buffer "*transcripto-queue*"))
                                          (delete-other-windows)
                                          (switch-to-buffer "*scratch*")
                                          t))
  (when-let* ((setup (plist-get case :setup)))
    (transcripto-keys--eval profile (list 'progn setup t)))
  (let ((keys (plist-get case :keys)))
    (transcripto-keys--type process (if (stringp keys) keys (cdr (assoc profile keys)))))
  (let* ((ended (transcripto-keys--wait profile (or (plist-get case :until) t) 60))
         (value (condition-case err
                    (transcripto-keys--eval profile (plist-get case :check))
                  (error err)))
         (pass (and ended (equal value (plist-get case :value)))))
    (message "%-4s %-5s %s" (if pass "ok" "FAIL") profile (plist-get case :name))
    (unless pass
      (message "     expected %S\n     got      %S%s" (plist-get case :value) value
               (if ended "" ", still running after 60 s")))
    pass))

(defun transcripto-keys-main ()
  "Type every case in both profiles and exit, with status 1 when one failed."
  (add-hook 'kill-emacs-hook (lambda () (delete-directory transcripto-keys--dir t)))
  (when-let* ((missing (seq-remove #'executable-find '("whisper-cli" "ffmpeg" "yt-dlp"))))
    (message "Skipped: no %s" (string-join missing ", "))
    (kill-emacs 0))
  (let ((transcripto-whisper-cpp-model-directory transcripto-whisper-cpp-itest--model-directory))
    (transcripto-whisper-cpp-itest--ensure-model))
  (let* ((audio (expand-file-name "jfk.mp3" transcripto-keys--dir))
         (site (progn (call-process "ffmpeg" nil nil nil "-loglevel" "error"
                                    "-i" (transcripto-whisper-cpp-itest--sample) audio)
                      (transcripto-keys--serve audio)))
         (source (transcripto-keys--source))
         (verdicts (mapcan (lambda (profile)
                             (let ((media (expand-file-name (concat profile "/media/jfk.mp3") transcripto-keys--dir)))
                               (make-directory (file-name-directory media) t)
                               (copy-file audio media)
                               (let ((process (transcripto-keys--start profile source)))
                                 (unwind-protect
                                     (mapcar (lambda (case) (transcripto-keys--run profile process case))
                                             (transcripto-keys--cases media site))
                                   (delete-process process)))))
                           (list "plain" "evil"))))
    (message "%d of %d cases pass with the sources of %s" (seq-count #'identity verdicts) (length verdicts)
             (or transcripto-keys--rev "the working tree"))
    (kill-emacs (if (memq nil verdicts) 1 0))))

(provide 'transcripto-keys)
;;; transcripto-keys.el ends here
