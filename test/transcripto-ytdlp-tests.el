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
(require 'test-check)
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
  (let ((file (make-temp-file "transcripto-test" nil ".vtt"))
        (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region vtt nil file nil 'silent)
          (transcripto-ytdlp-test--tuples (transcripto-ytdlp-parse-vtt file)))
      (delete-file file))))

;;; Generated documents

(defconst transcripto-ytdlp-test--line
  (gen/fmap (lambda (pieces)
              (cons (mapconcat #'car pieces " ")
                    (string-join (remove "" (mapcar #'cdr pieces)) " ")))
            (gen/not-empty
             (gen/list
              (gen/elements '(("Hi" . "Hi") ("más" . "más") ("10:30" . "10:30") ("a > b" . "a > b")
                              ("<b>Tom</b>" . "Tom") ("<v Ann>yes" . "yes") ("<c></c>" . "")
                              ("&amp;" . "&") ("AT&T;" . "AT&T;") ("&lt;i&gt;" . "<i>")
                              ("&amp;lt;" . "&lt;") ("x&nbsp;y" . "x y") ("\t  " . "")
                              ("&#39;n&quot;" . "'n\"") ("&#x263A;" . "☺") ("&#92;1" . "\\1"))))))
  "Generator of (MARKUP . TEXT): a cue line and what it says.")

(defconst transcripto-ytdlp-test--cue
  (gen/let [before (gen/elements '("" "  " "7\n" "intro\n"))
            start (gen/choose 0 8000000)
            length (gen/choose 0 9000)
            short gen/boolean
            arrow (gen/elements '(" --> " "  -->  " "\t-->\t"))
            settings (gen/elements '("" " line:0" " align:start position:0%"))
            lines (gen/vector transcripto-ytdlp-test--line 0 3)]
    (let ((stamp (lambda (ms)
                   (let ((full (transcripto--format-timestamp ms ".")))
                     (if short (string-remove-prefix "00:" full) full))))
          (text (string-join (remove "" (mapcar #'cdr lines)) " ")))
      (cons (concat before (funcall stamp start) arrow (funcall stamp (+ start length)) settings
                    (mapconcat (lambda (line) (concat "\n" (car line))) lines ""))
            (unless (string-empty-p text) (list start (+ start length) text)))))
  "Generator of (BLOCK . TUPLE): a cue and its segment, nil for a cue without text.")

(defconst transcripto-ytdlp-test--document
  (gen/let [header (gen/elements '("WEBVTT" "WEBVTT - a title" "WEBVTT\nKind: captions\nLanguage: en"))
            blocks (gen/list
                    (gen/tuple
                     (gen/elements '("\n\n" "\n\n\n"))
                     (gen/frequency
                      [[4 transcripto-ytdlp-test--cue]
                       [1 (gen/elements '(("NOTE") ("NOTE made by hand\non two lines")
                                          ("STYLE\n::cue { color: red }") ("not a cue")))]])))
            end (gen/elements '("" "\n" "\n\n"))
            eol (gen/elements '("\n" "\r\n"))]
    (cons (concat (string-replace "\n" eol header)
                  (mapconcat (pcase-lambda (`[,gap (,block . ,_)]) (string-replace "\n" eol (concat gap block)))
                             blocks "")
                  end)
          (seq-keep (pcase-lambda (`[,_ (,_ . ,tuple)]) tuple) blocks)))
  "Generator of (DOCUMENT . TUPLES): a WebVTT file and its segments.")

(defconst transcripto-ytdlp-test--rolling-lines
  (gen/fmap (lambda (counts)
              (seq-map-indexed (lambda (count i)
                                 (mapcar (lambda (n) (format "w%d.%d" i n)) (number-sequence 0 count)))
                               ;; one line of two words, so the file has a word timestamp
                               (cons 1 counts)))
            (gen/list (gen/choose 0 4)))
  "Generator of caption lines, lists of words, none like another.")

(defun transcripto-ytdlp-test--rolling-document (lines)
  "Return LINES the way YouTube writes generated captions.
Each cue repeats the line before and spells the new one with word
timestamps, a 10 ms cue holds the new line, and a line of one space
pads both."
  (concat
   "WEBVTT\nKind: captions\nLanguage: en\n\n"
   (mapconcat
    (lambda (i)
      (let ((stamp (lambda (ms) (transcripto--format-timestamp (+ (* 2000 i) ms) ".")))
            (line (nth i lines))
            (settings " align:start position:0%\n"))
        (concat (funcall stamp 0) " --> " (funcall stamp 1990) settings
                (if (= i 0) " " (string-join (nth (1- i) lines) " ")) "\n"
                (car line)
                (mapconcat (lambda (word) (format "<%s><c> %s</c>" (funcall stamp 500) word)) (cdr line) "")
                "\n\n"
                (funcall stamp 1990) " --> " (funcall stamp 2000) settings
                (string-join line " ") "\n \n")))
    (number-sequence 0 (1- (length lines)))
    "\n")))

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

(describe "transcripto-ytdlp--timestamp-ms"
  (it "reads back every timestamp the vtt writer makes, with or without hours"
    (tc/checking "timestamp" 200 [ms (gen/choose 0 400000000)]
      (let ((stamp (transcripto--format-timestamp ms ".")))
        (expect (transcripto-ytdlp--timestamp-ms stamp) :to-equal ms)
        (expect (transcripto-ytdlp--timestamp-ms (substring stamp (1+ (string-search ":" stamp))))
                :to-equal (% ms 3600000)))))

  (it "is nil unless the string starts with a timestamp"
    (expect (transcripto-ytdlp--timestamp-ms "at 00:01.000") :to-be nil)
    (expect (transcripto-ytdlp--timestamp-ms "1.000") :to-be nil)))

(describe "transcripto-ytdlp--decode-entities"
  (it "agrees with libxml on named and numeric references"
    (assume (libxml-available-p) "Emacs has no libxml")
    (tc/checking "entities" 200
        [parts (gen/list (gen/elements '("&amp;" "&lt;" "&gt;" "&quot;" "&apos;" "&#39;" "&#x27;" "&#XE9;"
                                         "&#92;" "&lrm;" "&rlm;" "&" ";" "b" " ")))]
      (let ((text (concat "a" (string-join parts) "z")))
        (expect (transcripto-ytdlp--decode-entities text)
                :to-equal (with-temp-buffer
                            (insert "<p>" text "</p>")
                            (nth 2 (nth 2 (nth 2 (libxml-parse-html-region (point-min) (point-max))))))))))

  (it "leaves an entity it does not know as it is"
    (expect (transcripto-ytdlp--decode-entities "&AMP; &nope; AT&T; &#99999999;")
            :to-equal "&AMP; &nope; AT&T; &#99999999;")))

(describe "transcripto-ytdlp-parse-vtt on generated documents"
  (it "returns the cues with text and nothing else"
    (tc/checking "document" (:num-tests 150 :max-size 40) [document transcripto-ytdlp-test--document]
      (expect (transcripto-ytdlp-test--parse-string (car document)) :to-equal (cdr document))))

  (it "returns each line of rolling captions once, for as long as it was new"
    (tc/checking "rolling" (:num-tests 50 :max-size 20) [lines transcripto-ytdlp-test--rolling-lines]
      (expect (transcripto-ytdlp-test--parse-string (transcripto-ytdlp-test--rolling-document lines))
              :to-equal (seq-map-indexed (lambda (line i)
                                           (list (* 2000 i) (+ (* 2000 i) 1990) (string-join line " ")))
                                         lines)))))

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
  (it "takes no text for an empty cue from the block after it"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n1\n00:01.000 --> 00:02.000\n\n2\n00:02.000 --> 00:03.000\nHi\n")
            :to-equal '((2000 3000 "Hi")))
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n00:01.000 --> 00:02.000\n\nNOTE made by hand\n")
            :to-be nil))

  (it "reads a cue that follows another without a blank line"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n00:01.000 --> 00:02.000\nHi\n00:02.000 --> 00:03.000\nBye\n")
            :to-equal '((1000 2000 "Hi") (2000 3000 "Bye"))))

  (it "reads a timing line with tabs around the arrow"
    (expect (transcripto-ytdlp-test--parse-string "WEBVTT\n\n00:01.000\t-->\t00:02.000\nHi\n")
            :to-equal '((1000 2000 "Hi"))))

  (it "skips a cue whose times it cannot read"
    (expect (transcripto-ytdlp-test--parse-string
             "WEBVTT\n\n0:01.000 --> 0:02.000\nHi\n\n00:02.000 --> 00:03.000\nBye\n")
            :to-equal '((2000 3000 "Bye"))))

  (it "reads UTF-8 whatever coding system Emacs prefers"
    (with-coding-priority '(iso-latin-1)
      (expect (transcripto-ytdlp-test--parse-string "WEBVTT\n\n00:01.000 --> 00:02.000\nmás libros\n")
              :to-equal '((1000 2000 "más libros"))))))

(provide 'transcripto-ytdlp-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-ytdlp-tests.el ends here
