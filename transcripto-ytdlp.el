;;; transcripto-ytdlp.el --- URL sources through yt-dlp -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: September 04, 2026
;; Version: 0.1.0
;; Keywords: multimedia tools
;; URL: https://github.com/agzam/transcripto.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; yt-dlp turns a media URL into something the pipeline can work on: the
;; audio track, which ffmpeg then normalizes like any local file, or the
;; captions the site already has, which skip speech recognition
;; altogether.  This file builds the two yt-dlp command lines and reads
;; WebVTT caption files back into `transcripto-segment' structs.

;;; Code:

(require 'transcripto)

(defcustom transcripto-ytdlp-extra-arguments nil
  "Arguments appended to every yt-dlp command, one string each.
The place for cookies, proxies and extractor arguments, for example
\(\"--cookies-from-browser\" \"firefox\")."
  :type '(repeat string)
  :group 'transcripto)


;;;; Command lines

(defun transcripto-ytdlp--output-template (directory pattern)
  "Return the yt-dlp output template PATTERN placed inside DIRECTORY."
  (concat (file-name-as-directory (expand-file-name directory)) pattern))

(defun transcripto-ytdlp-download-command (url directory &optional allow-playlist)
  "Return the yt-dlp argv for saving the best audio of URL into DIRECTORY.
The file is named after the media id.  Once it is in place yt-dlp prints
two tagged lines, `title=TITLE' and then `file=PATH', for the queue to
read back; the tags tell them apart from the warnings that share the
pipe, and the path comes last because the queue keeps only the tail of
the output.  Without ALLOW-PLAYLIST a URL naming both a video and a
playlist yields the video alone.  `transcripto-ytdlp-extra-arguments'
come last."
  (append (list transcripto-ytdlp-program "-f" "bestaudio/best")
          (unless allow-playlist (list "--no-playlist"))
          (list "-o" (transcripto-ytdlp--output-template directory "%(id)s.%(ext)s")
                "--print" "after_move:title=%(title)s"
                "--print" "after_move:file=%(filepath)s"
                url)
          transcripto-ytdlp-extra-arguments))

(defun transcripto-ytdlp-captions-command (url directory &optional language mode)
  "Return the yt-dlp argv for saving the captions of URL as WebVTT into DIRECTORY.
MODE `uploader', the default, asks for the captions the uploader wrote;
`any' also accepts generated ones, which yt-dlp only takes when no
uploader track exists.  LANGUAGE picks the track; nil or \"auto\" leaves
the choice to yt-dlp, which takes English or else the first track.  The
file is named ID.LANGUAGE.vtt.  A `--print' alone would turn the run
into a dry one, hence `--no-simulate'; the tagged `title=' line names
the media for the queue.  `transcripto-ytdlp-extra-arguments' come last."
  (append (list transcripto-ytdlp-program "--skip-download" "--no-simulate" "--write-subs")
          (when (eq mode 'any) (list "--write-auto-subs"))
          (when (and language (not (string= language "auto")))
            (list "--sub-langs" language))
          (list "--sub-format" "vtt"
                "-o" (transcripto-ytdlp--output-template directory "%(id)s")
                "--print" "title=%(title)s"
                url)
          transcripto-ytdlp-extra-arguments))


;;;; WebVTT

(defconst transcripto-ytdlp--timestamp-regexp
  "\\(?:\\([0-9]+\\):\\)?\\([0-9][0-9]\\):\\([0-9][0-9]\\)\\.\\([0-9][0-9][0-9]\\)"
  "Regexp matching a WebVTT timestamp, whose hours are optional.")

(defconst transcripto-ytdlp--karaoke-regexp
  "<[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\.[0-9][0-9][0-9]>"
  "Regexp matching the word timestamps of YouTube's generated captions.")

(defun transcripto-ytdlp--timestamp-ms (string)
  "Return the milliseconds of the WebVTT timestamp at the start of STRING, or nil."
  (when (string-match (concat "\\`" transcripto-ytdlp--timestamp-regexp) string)
    (+ (* 3600000 (string-to-number (or (match-string 1 string) "0")))
       (* 60000 (string-to-number (match-string 2 string)))
       (* 1000 (string-to-number (match-string 3 string)))
       (string-to-number (match-string 4 string)))))

(defconst transcripto-ytdlp--entities
  '(("amp" . "&") ("lt" . "<") ("gt" . ">") ("quot" . "\"") ("apos" . "'") ("nbsp" . " ")
    ("lrm" . "\u200e") ("rlm" . "\u200f"))
  "Alist mapping the named HTML entities found in captions to their text.")

(defun transcripto-ytdlp--decode-entities (text)
  "Return TEXT with its HTML entities replaced by the characters they stand for.
An entity that is neither a number nor in `transcripto-ytdlp--entities'
stays as it is."
  (replace-regexp-in-string
   "&\\(?:\\([a-z]+\\)\\|#\\([0-9]+\\)\\|#x\\([0-9a-f]+\\)\\);"
   (lambda (entity)
     (let ((name (match-string 1 entity))
           (decimal (match-string 2 entity))
           (hex (match-string 3 entity)))
       (or (if name
               (cdr (assoc name transcripto-ytdlp--entities))
             (let ((code (if hex (string-to-number hex 16) (string-to-number decimal))))
               (and (characterp code) (string code))))
           entity)))
   text t t))

(defun transcripto-ytdlp--clean-line (line)
  "Return the text of the cue LINE, or nil when no text is left.
Tags go first, entities after, so an escaped angle bracket survives."
  (let ((text (string-trim
               (replace-regexp-in-string
                "[ \t]+" " "
                (transcripto-ytdlp--decode-entities
                 (replace-regexp-in-string "<[^>]*>" "" line))))))
    (unless (string-empty-p text) text)))

(defun transcripto-ytdlp--vtt-cues (text)
  "Return the cues of the WebVTT document TEXT as lists (START-MS END-MS LINE...).
Anything outside a cue, such as the header, cue identifiers and NOTE
blocks, is ignored, and so is a cue whose times cannot be read.  An
empty line ends a cue; a line of spaces does not, because generated
YouTube captions pad their cues with such lines."
  (let ((cues nil)
        (cue nil))
    (dolist (line (split-string text "\r?\n"))
      (cond
       ((string-match "\\`[ \t]*\\([0-9:.]+\\)[ \t]+-->[ \t]+\\([0-9:.]+\\)" line)
        (when cue (push (nreverse cue) cues))
        (let ((start (match-string 1 line))
              (end (match-string 2 line)))
          (setq cue (when-let* ((start-ms (transcripto-ytdlp--timestamp-ms start))
                                (end-ms (transcripto-ytdlp--timestamp-ms end)))
                      (list end-ms start-ms)))))
       ((string-empty-p line)
        (when cue
          (push (nreverse cue) cues)
          (setq cue nil)))
       (cue
        (when-let* ((clean (transcripto-ytdlp--clean-line line)))
          (push clean cue)))))
    (when cue (push (nreverse cue) cues))
    (nreverse cues)))

(defun transcripto-ytdlp-parse-vtt (file)
  "Return the cues of the WebVTT FILE as `transcripto-segment' structs.
Formatting tags, word timestamps and HTML entities are stripped from the
text.  Generated YouTube captions roll: each cue repeats the last line of
the one before, and a 10 ms holding cue repeats the whole text.  When
the file carries word timestamps, the mark of such captions, every line
the previous cue already showed is dropped, along with cues left empty."
  (let* ((text (with-temp-buffer
                 (let ((coding-system-for-read 'utf-8))
                   (insert-file-contents file))
                 (buffer-string)))
         (rolling (string-match-p transcripto-ytdlp--karaoke-regexp text))
         (previous nil)
         (segments nil))
    (pcase-dolist (`(,start ,end . ,lines) (transcripto-ytdlp--vtt-cues text))
      (let ((fresh (if rolling (seq-difference lines previous) lines)))
        (setq previous lines)
        (when fresh
          (push (transcripto-segment-create :start-ms start :end-ms end
                                            :text (string-join fresh " "))
                segments))))
    (nreverse segments)))

(provide 'transcripto-ytdlp)
;;; transcripto-ytdlp.el ends here
