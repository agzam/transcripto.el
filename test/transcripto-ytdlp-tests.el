;;; transcripto-ytdlp-tests.el --- Tests for transcripto-ytdlp.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the yt-dlp command lines and the WebVTT parser.  yt-dlp
;;  never runs here; the parser reads caption files YouTube served.
;;
;;; Code:

(require 'buttercup)
(require 'transcripto-ytdlp)

;;; Helpers

(defconst transcripto-ytdlp-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory holding the caption files.")

(defun transcripto-ytdlp-test--fixture (name)
  "Return the path of the fixture NAME."
  (expand-file-name name transcripto-ytdlp-test--fixtures))

(defun transcripto-ytdlp-test--tuples (segments)
  "Return SEGMENTS as (START-MS END-MS TEXT) tuples."
  (mapcar (lambda (segment)
            (list (transcripto-segment-start-ms segment)
                  (transcripto-segment-end-ms segment)
                  (transcripto-segment-text segment)))
          segments))

(defun transcripto-ytdlp-test--parse-string (vtt)
  "Parse the WebVTT document VTT from a temporary file."
  (let ((file (make-temp-file "transcripto-test" nil ".vtt" vtt)))
    (unwind-protect
        (transcripto-ytdlp-test--tuples (transcripto-ytdlp-parse-vtt file))
      (delete-file file))))

;;; Command lines

(describe "transcripto-ytdlp-download-command"
  (it "fetches the best audio of one video into the directory, printing tagged lines"
    (let ((transcripto-ytdlp-program "yt-dlp"))
      (expect (transcripto-ytdlp-download-command "https://youtu.be/abc" "/tmp/work")
              :to-equal '("yt-dlp" "-f" "bestaudio/best" "--no-playlist"
                          "-o" "/tmp/work/%(id)s.%(ext)s"
                          "--print" "after_move:title=%(title)s"
                          "--print" "after_move:file=%(filepath)s"
                          "https://youtu.be/abc"))))

  (it "drops --no-playlist when playlists are allowed"
    (let ((argv (transcripto-ytdlp-download-command "https://youtu.be/abc" "/tmp/work" t)))
      (expect (member "--no-playlist" argv) :to-be nil)
      (expect (car (last argv)) :to-equal "https://youtu.be/abc")))

  (it "expands the directory and uses the configured program"
    (let ((transcripto-ytdlp-program "/opt/yt-dlp"))
      (expect (cadr (member "-o" (transcripto-ytdlp-download-command "https://x.com/v" "~/dl")))
              :to-equal (expand-file-name "~/dl/%(id)s.%(ext)s"))
      (expect (car (transcripto-ytdlp-download-command "https://x.com/v" "/tmp"))
              :to-equal "/opt/yt-dlp"))))

(describe "transcripto-ytdlp-captions-command"
  (it "writes the uploader's captions of a language as vtt and prints the title"
    (let ((transcripto-ytdlp-program "yt-dlp"))
      (expect (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp/work" "en")
              :to-equal '("yt-dlp" "--skip-download" "--no-simulate" "--write-subs"
                          "--sub-langs" "en"
                          "--sub-format" "vtt" "-o" "/tmp/work/%(id)s"
                          "--print" "title=%(title)s"
                          "https://youtu.be/abc"))))

  (it "accepts generated captions too in mode any"
    (let ((argv (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp" "en" 'any)))
      (expect (member "--write-auto-subs" argv) :to-be-truthy)
      (expect (member "--write-subs" argv) :to-be-truthy))
    (expect (member "--write-auto-subs"
                    (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp" "en" 'uploader))
            :to-be nil))

  (it "leaves the language to yt-dlp for auto or no language"
    (expect (member "--sub-langs" (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp" "auto"))
            :to-be nil)
    (expect (member "--sub-langs" (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp"))
            :to-be nil)))

(describe "transcripto-ytdlp-extra-arguments"
  (it "come last on both commands"
    (let ((transcripto-ytdlp-extra-arguments '("--cookies-from-browser" "firefox")))
      (expect (last (transcripto-ytdlp-download-command "https://youtu.be/abc" "/tmp") 3)
              :to-equal '("https://youtu.be/abc" "--cookies-from-browser" "firefox"))
      (expect (last (transcripto-ytdlp-captions-command "https://youtu.be/abc" "/tmp") 3)
              :to-equal '("https://youtu.be/abc" "--cookies-from-browser" "firefox")))))

;;; WebVTT parsing

(describe "transcripto-ytdlp-parse-vtt on captions the uploader wrote"
  :var (segments)
  (before-all
    (setq segments (transcripto-ytdlp-parse-vtt
                    (transcripto-ytdlp-test--fixture "sample.en.vtt"))))

  (it "returns one segment per cue, its lines joined by a space"
    (expect (length segments) :to-equal 118)
    (expect (transcripto-ytdlp-test--tuples (seq-take segments 2))
            :to-equal '((8000 12290 "Every once in a while there comes a time when Mike wakes up and he wants to make a change")
                        (12290 14090 "in his life."))))

  (it "keeps millisecond times through the last cue"
    (expect (transcripto-ytdlp-test--tuples (last segments))
            :to-equal '((523770 525430 "better than yesterday."))))

  (it "keeps a cue that repeats the one before it"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n00:00:01.000 --> 00:00:02.000\nNo.\n\n00:00:02.000 --> 00:00:03.000\nNo.\n")
            :to-equal '((1000 2000 "No.") (2000 3000 "No.")))))

(describe "transcripto-ytdlp-parse-vtt on a Spanish track"
  (it "keeps non-ASCII text intact"
    (let ((segments (transcripto-ytdlp-parse-vtt
                     (transcripto-ytdlp-test--fixture "sample.es.vtt"))))
      (expect (length segments) :to-equal 118)
      (expect (transcripto-segment-text (nth 3 segments))
              :to-equal "más libros, o comenzar una práctica de meditación."))))

(describe "transcripto-ytdlp-parse-vtt on generated captions"
  :var (segments tuples)
  (before-all
    (setq segments (transcripto-ytdlp-parse-vtt
                    (transcripto-ytdlp-test--fixture "sample-autogen.en.vtt"))
          tuples (transcripto-ytdlp-test--tuples segments)))

  (it "drops the holding cues and the line each cue repeats from the one before"
    (expect (length segments) :to-equal 195)
    (expect (seq-take tuples 4)
            :to-equal '((0 7260 "[Music]")
                        (7270 9730 "every once in a while there comes a time")
                        (9740 11830 "when Mike wakes up and wants to make a")
                        (11840 15010 "change in his life sometimes he wants to")))
    (expect (last tuples 2)
            :to-equal '((523490 526570 "make you better than yesterday")
                        (526580 544830 "[Music]"))))

  (it "leaves no consecutive duplicates"
    (let ((previous nil)
          (repeats 0))
      (dolist (tuple tuples)
        (when (equal (nth 2 tuple) previous) (setq repeats (1+ repeats)))
        (setq previous (nth 2 tuple)))
      (expect repeats :to-equal 0)))

  (it "strips the word timestamps and cue tags"
    (expect (seq-some (lambda (tuple) (string-match-p "[<>]" (nth 2 tuple))) tuples)
            :to-be nil)))

(describe "transcripto-ytdlp-parse-vtt on hand-written documents"
  (it "decodes entities, strips formatting tags and squeezes spaces"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n00:00:01.000 --> 00:00:02.500\n<b>Tom</b> &amp; <i>Jerry</i>&nbsp;&lt;3\n")
            :to-equal '((1000 2500 "Tom & Jerry <3"))))

  (it "ignores the header, cue identifiers and NOTE blocks"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\nKind: captions\n\nNOTE\nmade by hand\n\nintro\n00:00.500 --> 00:02.000 line:0\nHi there\n\n2\n00:02.000 --> 01:00:03.250\nBye\n")
            :to-equal '((500 2000 "Hi there") (2000 3603250 "Bye"))))

  (it "returns nothing for a document without cues"
    (expect (transcripto-ytdlp-test--parse-string "WEBVTT\n\n") :to-equal nil)))

(provide 'transcripto-ytdlp-tests)
;;; transcripto-ytdlp-tests.el ends here
