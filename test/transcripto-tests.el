;;; transcripto-tests.el --- Tests for transcripto.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for transcripto - transcribe media files and URLs.
;;
;;; Code:

(require 'buttercup)
(require 'org-element)
(require 'spec-test)
(require 'test-check)
(require 'transcripto)
(require 'transcripto-specs)
(require 'transcripto-ytdlp)
(require 'url-parse)
(require 'url-util)

;;; Helpers

(defun transcripto-test--segments (&rest specs)
  "Build a segment list out of SPECS, each (START-MS END-MS TEXT)."
  (mapcar (lambda (spec)
            (transcripto-segment-create
             :start-ms (nth 0 spec) :end-ms (nth 1 spec) :text (nth 2 spec)))
          specs))

(defun transcripto-test--tuples (segments)
  "Return SEGMENTS as (START-MS END-MS TEXT) tuples."
  (mapcar (lambda (segment)
            (list (transcripto-segment-start-ms segment)
                  (transcripto-segment-end-ms segment)
                  (transcripto-segment-text segment)))
          segments))

(defmacro transcripto-test-with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "transcripto-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defvar transcripto-test--cues
  (transcripto-test--segments
   '(0 1000 "Hello there")
   '(1000 2000 "friend.")
   '(10000 11000 "New paragraph here."))
  "Cue-sized segments spanning two paragraphs.")

(defun transcripto-test--file-job (&rest overrides)
  "Return a job on a local file, with OVERRIDES applied to the constructor."
  (apply #'transcripto-job-create
         :source '(:type file :path "/tmp/media/talk.mkv")
         overrides))

(defun transcripto-test--url-job (&rest overrides)
  "Return a job on a URL, with OVERRIDES applied to the constructor."
  (apply #'transcripto-job-create
         :source '(:type url
                   :url "https://www.youtube.com/watch?v=abc123"
                   :title "Some Talk")
         overrides))

;;; Reading the outputs back

(defun transcripto-test--words (segments)
  "Return the words of SEGMENTS in order."
  (seq-mapcat (lambda (segment) (transcripto-specs-words (transcripto-segment-text segment))) segments))

(defun transcripto-test--expect-wrapped (lines words width)
  "Expect LINES to hold WORDS, each line as many as fit into WIDTH columns."
  (expect (seq-mapcat #'transcripto-specs-words lines) :to-equal words)
  (seq-do-indexed
   (lambda (line i)
     (let ((words (transcripto-specs-words line))
           (next (nth (1+ i) lines)))
       (expect line :to-equal (string-join words " "))
       (when (< 1 (length words))
         (expect (string-width line) :not :to-be-greater-than width))
       (when next
         (expect (string-width (concat line " " (car (transcripto-specs-words next))))
                 :to-be-greater-than width))))
   lines))

(defun transcripto-test--read-srt (srt)
  "Return the cues of SRT, a SubRip document, as (START-MS END-MS TEXT) lists.
Every cue must be a block of its own, numbered from one."
  (seq-map-indexed
   (lambda (block i)
     (seq-let (number timing &rest text) (split-string block "\n")
       (expect number :to-equal (number-to-string (1+ i)))
       (append (mapcar (lambda (stamp) (transcripto-ytdlp--timestamp-ms (string-replace "," "." stamp)))
                       (split-string timing " --> "))
               (list (string-join text " ")))))
   (split-string (string-trim srt) "\n\n" t)))

(defun transcripto-test--read-vtt (vtt)
  "Return the cues of VTT, a WebVTT document, as (START-MS END-MS TEXT) lists."
  (transcripto-test-with-temp-dir dir
    (let ((file (expand-file-name "talk.vtt" dir))
          (coding-system-for-write 'utf-8-unix))
      (write-region vtt nil file nil 'silent)
      (transcripto-test--tuples (transcripto-ytdlp-parse-vtt file)))))

;;; Timestamps

(describe "transcripto--format-timestamp"
  (it "renders milliseconds with the given separator"
    (expect (transcripto--format-timestamp 1500 ",") :to-equal "00:00:01,500")
    (expect (transcripto--format-timestamp 1500 ".") :to-equal "00:00:01.500"))

  (it "rolls over into minutes and hours, a hundred of them too"
    (expect (transcripto--format-timestamp 3723456 ",") :to-equal "01:02:03,456")
    (expect (transcripto--format-timestamp 360000000 ",") :to-equal "100:00:00,000"))

  (it "clamps negative offsets to zero"
    (expect (transcripto--format-timestamp -5 ",") :to-equal "00:00:00,000")))

(describe "transcripto--format-clock"
  (it "drops the fractional part"
    (expect (transcripto--format-clock 3723.9) :to-equal "01:02:03"))

  (it "agrees with `format-seconds'"
    (tc/checking "clock" 100 [seconds (gen/choose 0 400000)]
      (expect (transcripto--format-clock seconds) :to-equal (format-seconds "%.2h:%.2m:%.2s" seconds)))
    (expect (transcripto--format-clock 360000) :to-equal "100:00:00")))

;;; Segment chunking

(describe "transcripto-chunk-segments"
  (it "cuts the text like a wrapped line and shares its time by character count"
    (tc/checking "chunk" (:num-tests 100 :max-size 30)
        [text transcripto-specs-text
         start (gen/choose 0 5000)
         span (gen/choose 0 5000)
         width (gen/choose 1 40)]
      (let* ((pieces (transcripto-test--tuples
                      (transcripto-chunk-segments
                       (transcripto-test--segments (list start (+ start span) text)) width)))
             (words (transcripto-specs-words text))
             (texts (if (cdr pieces) (mapcar (lambda (piece) (nth 2 piece)) pieces) (list (string-join words " "))))
             (total (length (string-join texts))))
        (transcripto-test--expect-wrapped texts words width)
        (unless (cdr pieces)
          (expect pieces :to-equal (list (list start (+ start span) text))))
        ;; each piece starts where the one before ends
        (expect (mapcar #'car (cdr pieces)) :to-equal (mapcar #'cadr (butlast pieces)))
        (expect (car (car pieces)) :to-equal start)
        (expect (cadr (car (last pieces))) :to-equal (+ start span))
        (seq-do-indexed
         (pcase-lambda (`(,_ ,end ,_) i)
           (let ((share (/ (float (length (string-join (seq-take texts (1+ i))))) total)))
             (expect (abs (- end start (* span share))) :not :to-be-greater-than 0.5)))
         pieces))))

  (it "keeps the pieces inside a span too short for them"
    (expect (transcripto-test--tuples
             (transcripto-chunk-segments (transcripto-test--segments '(0 3 "a b c d e")) 1))
            :to-equal '((0 1 "a") (1 1 "b") (1 2 "c") (2 2 "d") (2 3 "e"))))

  (it "leaves segments that fit, and blank ones, alone"
    (let ((segments (transcripto-test--segments '(0 1000 "short") '(1000 2000 "") '(2000 3000 nil))))
      (expect (transcripto-chunk-segments segments 10) :to-equal segments)))

  (it "does nothing without a positive limit"
    (let ((segments (transcripto-test--segments '(0 1000 "one two three four"))))
      (expect (transcripto-chunk-segments segments nil) :to-equal segments)
      (expect (transcripto-chunk-segments segments 0) :to-equal segments)
      (expect (length (transcripto-chunk-segments segments 1)) :to-equal 4))))

;;; Segment merging

(defun transcripto-test--sentence-end-p (text)
  "Return non-nil when the last word of TEXT is one that ends a sentence."
  (member (car (last (transcripto-specs-words text)))
          '("Stop." "\"No!\"" "wait…" "(really?)" "語。")))

(describe "transcripto-merge-segments"
  (it "keeps every word and cuts only at sentence ends and long pauses"
    (tc/checking "merge" (:num-tests 100 :max-size 40) [segments (s/gen :transcripto/segments)]
      (let* ((spoken (seq-filter (pcase-lambda (`(,_ ,_ ,text)) (transcripto-specs-words text))
                                 (transcripto-test--tuples segments)))
             (cuts (seq-mapn (pcase-lambda (`(,_ ,end ,text) `(,start ,_ ,_))
                               (or (transcripto-test--sentence-end-p text) (< 2000 (- start end))))
                             spoken (cdr spoken)))
             (merged (transcripto-merge-segments segments 2)))
        (expect (transcripto-test--words merged) :to-equal (transcripto-test--words segments))
        (dolist (text (mapcar #'transcripto-segment-text merged))
          (expect text :to-equal (string-join (transcripto-specs-words text) " ")))
        (expect (mapcar #'transcripto-segment-start-ms merged)
                :to-equal (seq-keep (pcase-lambda (`(,cut (,start . ,_))) (and cut start))
                                    (seq-mapn #'list (cons t cuts) spoken)))
        (expect (mapcar #'transcripto-segment-end-ms merged)
                :to-equal (seq-keep (pcase-lambda (`(,cut (,_ ,end . ,_))) (and cut end))
                                    (seq-mapn #'list (append cuts '(t)) spoken))))))

  (it "ends a sentence at the full stop of any script"
    (dolist (text '("终于到了。" "行きますか？」" "وصلنا؟" "ہم پہنچ گئے۔" "हम पहुँच गए।"))
      (expect (length (transcripto-merge-segments
                       (transcripto-test--segments (list 0 1000 text) '(1000 2000 "next"))))
              :to-equal 2)))

  (it "honors an explicit gap argument"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "one") '(9000 10000 "two"))
              30))
            :to-equal '((0 10000 "one two")))))

(describe "transcripto-group-paragraphs"
  (it "keeps every segment and cuts exactly where a pause is longer than the gap"
    (tc/checking "paragraphs" (:num-tests 100 :max-size 40) [segments (s/gen :transcripto/segments)]
      (let ((paragraphs (transcripto-group-paragraphs segments 2))
            (pause (lambda (segment next)
                     (- (transcripto-segment-start-ms next) (transcripto-segment-end-ms segment)))))
        (expect (apply #'append paragraphs) :to-equal segments)
        (dolist (paragraph paragraphs)
          (dolist (inside (seq-mapn pause paragraph (cdr paragraph)))
            (expect inside :not :to-be-greater-than 2000)))
        (dolist (between (seq-mapn (lambda (paragraph next) (funcall pause (car (last paragraph)) (car next)))
                                   paragraphs (cdr paragraphs)))
          (expect between :to-be-greater-than 2000))))))

;;; Writers

(defvar transcripto-test--talk
  (transcripto-test--segments
   '(0 1000 "Hello there")
   '(1000 2000 "friend.")
   '(2500 3500 "How are you?")
   '(10000 11000 "New paragraph here."))
  "Cue-sized segments: two sentences close together, one after a pause.")

(describe "transcripto--wrap-text"
  (it "breaks between words, each line as full as the width allows"
    (tc/checking "wrap" (:num-tests 100 :max-size 40)
        [text transcripto-specs-text
         width (gen/choose 1 40)]
      (transcripto-test--expect-wrapped (split-string (transcripto--wrap-text text width) "\n")
                                        (transcripto-specs-words text) width)))

  (it "returns the text unchanged without a width of one or more"
    (expect (transcripto--wrap-text "one  two" nil) :to-equal "one  two")
    (expect (transcripto--wrap-text "one  two" 0) :to-equal "one  two")))

(describe "transcripto-cue-segments"
  (it "fills a paragraph cue with sentences up to the limit, losing no word"
    (tc/checking "cues" (:num-tests 100 :max-size 30) [segments (s/gen :transcripto/segments)]
      (let* ((transcripto-max-cue-seconds 20)
             (sentences (transcripto-test--tuples (transcripto-merge-segments segments)))
             (cues (transcripto-cue-segments segments 'paragraph))
             (tuples (transcripto-test--tuples cues)))
        (expect (transcripto-test--words cues) :to-equal (transcripto-test--words segments))
        (seq-mapn
         (pcase-lambda (`(,start ,end ,_) next-cue)
           (let ((inside (seq-filter (pcase-lambda (`(,at . ,_))
                                       (and (<= start at) (or (null next-cue) (< at (car next-cue)))))
                                     sentences))
                 (next (assoc (car next-cue) sentences)))
             (when (cdr inside)
               (expect (- end start) :not :to-be-greater-than 20000))
             (when next
               (expect (or (< 2000 (- (car next) end)) (< 20000 (- (cadr next) start))) :to-be t))))
         tuples (append (cdr tuples) '(nil))))))

  (it "fills a paragraph cue to the very limit"
    (let ((transcripto-max-cue-seconds 10))
      (expect (mapcar #'transcripto-segment-text
                      (transcripto-cue-segments
                       (transcripto-test--segments '(500 6000 "One.") '(6000 10500 "Two.") '(10500 11000 "Three."))
                       'paragraph))
              :to-equal '("One. Two." "Three."))
      (expect (length (transcripto-cue-segments
                       (transcripto-test--segments '(500 6000 "One.") '(6000 10501 "Two.")) 'paragraph))
              :to-equal 2)))

  (it "keeps the segments as they are, minus blank ones"
    (expect (transcripto-test--tuples
             (transcripto-cue-segments (append transcripto-test--talk
                                               (transcripto-test--segments '(11000 12000 " ") '(12000 13000 nil)))
                                       'segment))
            :to-equal '((0 1000 "Hello there") (1000 2000 "friend.")
                        (2500 3500 "How are you?") (10000 11000 "New paragraph here."))))

  (it "joins them into sentences"
    (expect (transcripto-test--tuples (transcripto-cue-segments transcripto-test--talk 'sentence))
            :to-equal '((0 2000 "Hello there friend.") (2500 3500 "How are you?")
                        (10000 11000 "New paragraph here."))))

  (it "joins them into paragraphs spanning the first start to the last end"
    (expect (transcripto-test--tuples (transcripto-cue-segments transcripto-test--talk 'paragraph))
            :to-equal '((0 3500 "Hello there friend. How are you?")
                        (10000 11000 "New paragraph here."))))

  (it "cuts a paragraph between sentences once it runs past `transcripto-max-cue-seconds'"
    (let ((long (transcripto-test--segments
                 '(0 12000 "One.") '(12000 24000 "Two.") '(24000 36000 "Three.")
                 '(36000 70000 "Four, a long one.") '(70000 72000 "Five."))))
      (let ((transcripto-max-cue-seconds 30))
        (expect (transcripto-test--tuples (transcripto-cue-segments long 'paragraph))
                :to-equal '((0 24000 "One. Two.") (24000 36000 "Three.")
                            (36000 70000 "Four, a long one.") (70000 72000 "Five."))))
      (let ((transcripto-max-cue-seconds nil))
        (expect (transcripto-test--tuples (transcripto-cue-segments long 'paragraph))
                :to-equal '((0 72000 "One. Two. Three. Four, a long one. Five."))))))

  (it "rejects an unknown unit"
    (expect (transcripto-cue-segments transcripto-test--talk 'word) :to-throw 'error)))

(describe "the subtitle writers"
  (it "write cues a player reads back as they were"
    (tc/checking "subtitles" (:num-tests 100 :max-size 30)
        [segments (s/gen :transcripto/segments)
         unit (gen/elements '(segment sentence paragraph))
         width (gen/elements '(nil 0 5 42))]
      (let* ((transcripto-cues unit)
             (transcripto-cue-width width)
             (cues (mapcar (pcase-lambda (`(,start ,end ,text))
                             (list start end (string-join (transcripto-specs-words text) " ")))
                           (transcripto-test--tuples (transcripto-cue-segments segments unit)))))
        (expect (transcripto-test--read-srt (transcripto-render 'srt segments)) :to-equal cues)
        (expect (transcripto-test--read-vtt (transcripto-render 'vtt segments)) :to-equal cues))))

  (it "keep a cue on one line when wrapping is off, whatever its text holds"
    (let ((transcripto-cues 'segment)
          (transcripto-cue-width nil))
      (expect (transcripto-render 'srt (transcripto-test--segments '(0 1000 "one\n\ntwo")))
              :to-equal "1\n00:00:00,000 --> 00:00:01,000\none two\n"))))

(describe "transcripto-render srt"
  (it "numbers cues and separates them with a blank line"
    (let ((transcripto-cues 'segment))
      (expect (transcripto-render
               'srt (transcripto-test--segments '(0 1500 "Hello there.") '(2000 3000 "Bye.")))
              :to-equal (concat "1\n00:00:00,000 --> 00:00:01,500\nHello there.\n"
                                "\n"
                                "2\n00:00:02,000 --> 00:00:03,000\nBye.\n"))))

  (it "wraps cue text at `transcripto-cue-width'"
    (let ((transcripto-cue-width 10))
      (expect (transcripto-render 'srt (transcripto-test--segments '(0 1000 "one two three four")))
              :to-equal "1\n00:00:00,000 --> 00:00:01,000\none two\nthree four\n")))

  (it "holds a paragraph per cue by default, wrapped at the cue width"
    (let ((transcripto-cues 'paragraph)
          (transcripto-cue-width 20))
      (expect (transcripto-render 'srt transcripto-test--talk)
              :to-equal (concat "1\n00:00:00,000 --> 00:00:03,500\nHello there friend.\nHow are you?\n"
                                "\n"
                                "2\n00:00:10,000 --> 00:00:11,000\nNew paragraph here.\n"))))

  (it "lets the `:cues' option of the job choose the unit"
    (let ((transcripto-cues 'paragraph))
      (expect (transcripto-render 'srt transcripto-test--talk
                                  (transcripto-test--file-job :options '(:cues sentence)))
              :to-equal (concat "1\n00:00:00,000 --> 00:00:02,000\nHello there friend.\n"
                                "\n"
                                "2\n00:00:02,500 --> 00:00:03,500\nHow are you?\n"
                                "\n"
                                "3\n00:00:10,000 --> 00:00:11,000\nNew paragraph here.\n")))))

(describe "transcripto-render vtt"
  (it "escapes the characters WebVTT reads as markup"
    (let ((transcripto-cues 'segment))
      (expect (transcripto-render 'vtt (transcripto-test--segments '(0 1000 "R&D: a <b> --> &lt;")))
              :to-equal "WEBVTT\n\n00:00:00.000 --> 00:00:01.000\nR&amp;D: a &lt;b&gt; --&gt; &amp;lt;\n")))

  (it "writes the WEBVTT header and dot separators"
    (let ((transcripto-cues 'segment))
      (expect (transcripto-render
               'vtt (transcripto-test--segments '(0 1500 "Hello there.") '(2000 3000 "Bye.")))
              :to-equal (concat "WEBVTT\n\n"
                                "00:00:00.000 --> 00:00:01.500\nHello there.\n"
                                "\n"
                                "00:00:02.000 --> 00:00:03.000\nBye.\n"))))

  (it "holds the cues of the job's unit like srt"
    (expect (transcripto-render 'vtt transcripto-test--talk
                                (transcripto-test--file-job :options '(:cues paragraph)))
            :to-equal (concat "WEBVTT\n\n"
                              "00:00:00.000 --> 00:00:03.500\nHello there friend. How are you?\n"
                              "\n"
                              "00:00:10.000 --> 00:00:11.000\nNew paragraph here.\n"))))

(describe "transcripto-render txt"
  (it "writes every word, a line per paragraph and a blank line between two"
    (tc/checking "txt" (:num-tests 50 :max-size 30) [segments (s/gen :transcripto/segments)]
      (let ((paragraphs (transcripto-group-paragraphs (transcripto-merge-segments segments))))
        (expect (split-string (string-remove-suffix "\n" (transcripto-render 'txt segments)) "\n\n" t)
                :to-equal (mapcar (lambda (paragraph) (string-join (transcripto-test--words paragraph) " "))
                                  paragraphs)))))

  (it "writes one paragraph per line"
    (expect (transcripto-render 'txt transcripto-test--cues)
            :to-equal "Hello there friend.\n\nNew paragraph here.\n")))

(defconst transcripto-test--url
  (gen/let [base (gen/elements '("https://www.youtube.com/watch" "https://youtu.be/abc" "https://x.com/a%20b.mp4"
                                 "http://[::1]/v.mp4" "https://x.com/talk[1080p].mp4"))
            query (gen/list-distinct (gen/elements '("v=abc" "t=1m2s" "list=PL1" "at=3"))
                                     '(:max-elements 3))
            fragment (gen/elements '("" "#frag" "#t=5"))]
    (concat base (if query (concat "?" (string-join query "&")) "") fragment))
  "Generator of URLs with start times, other parameters, fragments and brackets.")

(describe "transcripto-render org"
  (it "writes a subtree Org reads back: the title, the source and a link before each sentence"
    (tc/checking "org" (:num-tests 40 :max-size 15)
        [segments (s/gen :transcripto/segments)
         url transcripto-test--url]
      (with-temp-buffer
        (insert (transcripto-render 'org segments (transcripto-job-create
                                                   :source (list :type 'url :url url :title "A talk"))))
        (delay-mode-hooks (org-mode))
        (let* ((tree (org-element-parse-buffer))
               (headline (org-element-map tree 'headline #'identity nil t)))
          (expect (org-element-property :raw-value headline) :to-equal "A talk")
          (expect (org-element-property :SOURCE headline) :to-equal url)
          (expect (org-element-map tree 'link
                    (lambda (link)
                      (goto-char (org-element-property :end link))
                      (list (org-element-property :raw-link link)
                            (buffer-substring-no-properties (org-element-property :contents-begin link)
                                                            (org-element-property :contents-end link))
                            (buffer-substring-no-properties (point) (line-end-position)))))
                  :to-equal (mapcar (pcase-lambda (`(,start ,_ ,text))
                                      (let ((seconds (/ start 1000)))
                                        (list (transcripto--url-at-seconds url seconds)
                                              (transcripto--format-clock seconds)
                                              text)))
                                    (transcripto-test--tuples (transcripto-merge-segments segments))))))))

  (it "heads the subtree with the source name and a plain clock"
    (expect (transcripto-render 'org transcripto-test--cues (transcripto-test--file-job))
            :to-equal (concat "* talk\n"
                              ":PROPERTIES:\n:SOURCE: /tmp/media/talk.mkv\n:END:\n"
                              "\n"
                              "00:00:00 Hello there friend.\n"
                              "\n"
                              "00:00:10 New paragraph here.\n")))

  (it "links every line to the URL at its offset"
    (expect (transcripto-render 'org transcripto-test--cues (transcripto-test--url-job))
            :to-equal (concat "* Some Talk\n"
                              ":PROPERTIES:\n"
                              ":SOURCE: https://www.youtube.com/watch?v=abc123\n"
                              ":END:\n"
                              "\n"
                              "[[https://www.youtube.com/watch?v=abc123&t=0][00:00:00]]"
                              " Hello there friend.\n"
                              "\n"
                              "[[https://www.youtube.com/watch?v=abc123&t=10][00:00:10]]"
                              " New paragraph here.\n")))

  (it "escapes the brackets of a URL, which would end the link"
    (expect (transcripto-org-timestamp '(:type url :url "https://x.com/talk[1080p].mp4") 5)
            :to-equal "[[https://x.com/talk\\[1080p\\].mp4?t=5][00:00:05]]"))

  (it "obeys `transcripto-org-link-function'"
    (let ((transcripto-org-link-function (lambda (_source seconds) (format "<%d>" seconds))))
      (expect (transcripto-render 'org transcripto-test--cues (transcripto-test--file-job))
              :to-match "^<0> Hello there friend\\.$")))

  (it "works without a job"
    (expect (transcripto-render 'org (transcripto-test--segments '(0 1000 "Alone.")))
            :to-equal "* Transcript\n\n00:00:00 Alone.\n")))

(describe "transcripto-render"
  (it "rejects an unknown format"
    (expect (transcripto-render 'docx nil) :to-throw 'error)))

(describe "transcripto--url-at-seconds"
  (it "sets the start time and leaves the rest of the URL alone"
    (tc/checking "url" 200 [url transcripto-test--url seconds (gen/choose 0 40000)]
      (let* ((parse (lambda (url)
                      (pcase-let* ((parsed (url-generic-parse-url url))
                                   (`(,path . ,query) (url-path-and-query parsed)))
                        (list (list (url-type parsed) (url-host parsed) path (url-target parsed))
                              (and query (url-parse-query-string query))))))
             (before (funcall parse url))
             (after (funcall parse (transcripto--url-at-seconds url seconds))))
        (expect (car after) :to-equal (car before))
        (expect (assoc "t" (cadr after)) :to-equal (list "t" (number-to-string seconds)))
        (expect (assoc-delete-all "t" (cadr after)) :to-equal (assoc-delete-all "t" (cadr before))))))

  (it "appends to a URL that already carries a query"
    (expect (transcripto--url-at-seconds "https://x.com/w?v=1" 42)
            :to-equal "https://x.com/w?v=1&t=42"))

  (it "starts a query on a bare URL"
    (expect (transcripto--url-at-seconds "https://youtu.be/abc" 7)
            :to-equal "https://youtu.be/abc?t=7"))

  (it "replaces an existing start time"
    (expect (transcripto--url-at-seconds "https://youtu.be/abc?t=99&x=1" 7)
            :to-equal "https://youtu.be/abc?t=7&x=1"))

  (it "keeps a fragment after the query"
    (expect (transcripto--url-at-seconds "https://x.com/a#frag" 5)
            :to-equal "https://x.com/a?t=5#frag")
    (expect (transcripto--url-at-seconds "https://x.com/a?t=99#frag" 5)
            :to-equal "https://x.com/a?t=5#frag")))

;;; Temporary files

(describe "transcripto-temp-directory"
  (it "creates a directory once and again when it is gone"
    (let* ((transcripto--temp-directory nil)
           (directory (transcripto-temp-directory)))
      (expect (file-name-nondirectory (directory-file-name directory)) :to-match "\\`transcripto")
      (expect (directory-name-p directory) :to-be-truthy)
      (expect (file-directory-p directory) :to-be t)
      (expect (transcripto-temp-directory) :to-equal directory)
      (delete-directory directory)
      (let ((again (transcripto-temp-directory)))
        (expect (file-directory-p again) :to-be t)
        (delete-directory again)))))

;;; Output naming

(describe "transcripto--sanitize-name"
  (it "makes any title a name for a file inside the directory"
    (transcripto-test-with-temp-dir dir
      (tc/checking "name" (:num-tests 100 :max-size 150)
          [title (gen/fmap #'string-join
                           (gen/list (gen/elements '("a" "Talk" "." ".." "/" "\\" ":" "*" "?" "\"" "<" ">" "|" " " "\n"
                                                     "\t" "\0" "-" "%" "~" "$" "#" "語" "👩‍🚀" "ñ"))))]
        (let ((file (expand-file-name (concat (transcripto--sanitize-name title) ".json") dir)))
          (expect (file-name-directory file) :to-equal dir)
          (expect (file-name-base file) :not :to-equal "")
          (write-region "" nil file nil 'silent)
          (expect (file-exists-p file) :to-be t)
          (delete-file file)))))

  (it "keeps the words of a title apart and names a title without any `transcript'"
    (expect (transcripto--sanitize-name "What's new?  Part 1/2\n(live)") :to-equal "What's-new-Part-12-(live)")
    (expect (transcripto--sanitize-name "???") :to-equal "transcript"))

  (it "cuts a title longer than a file name can be"
    (expect (transcripto--sanitize-name (make-string 100 ?語)) :to-equal (make-string 80 ?語))
    (expect (transcripto--sanitize-name (concat (make-string 79 ?語) " " (make-string 20 ?語)))
            :to-equal (make-string 79 ?語))))

(describe "transcripto-source-name"
  (it "takes the base name of a file"
    (expect (transcripto-source-name '(:type file :path "/tmp/media/talk.mkv"))
            :to-equal "talk"))

  (it "sanitizes the title of a URL"
    (expect (transcripto-source-name '(:type url :url "https://x.com/a" :title "My Talk / Part 1"))
            :to-equal "My-Talk-Part-1"))

  (it "drops dash runs at both ends of a title"
    (expect (transcripto-source-name '(:type url :url "https://x.com/a" :title " - Foo - "))
            :to-equal "Foo"))

  (it "falls back to the video id"
    (expect (transcripto-source-name '(:type url :url "https://www.youtube.com/watch?v=abc123"))
            :to-equal "abc123"))

  (it "falls back to the last path segment"
    (expect (transcripto-source-name '(:type url :url "https://youtu.be/xyz789"))
            :to-equal "xyz789"))

  (it "is `transcript' for a URL without a path"
    (expect (transcripto-source-name '(:type url :url "https://x.com/")) :to-equal "transcript")))

(describe "transcripto-output-file"
  (it "writes next to the source by default"
    (let ((transcripto-output-directory nil))
      (expect (transcripto-output-file (transcripto-test--file-job) 'srt)
              :to-equal "/tmp/media/talk.srt")))

  (it "honors `transcripto-output-directory'"
    (let ((transcripto-output-directory "/tmp/out"))
      (expect (transcripto-output-file (transcripto-test--file-job) 'txt)
              :to-equal "/tmp/out/talk.txt")))

  (it "lets the destination of the job win"
    (let ((transcripto-output-directory "/tmp/out"))
      (expect (transcripto-output-file (transcripto-test--file-job :destination "/tmp/dest") 'org)
              :to-equal "/tmp/dest/talk.org")))

  (it "uses the title of a URL source"
    (let ((transcripto-output-directory "/tmp/out"))
      (expect (transcripto-output-file (transcripto-test--url-job) 'vtt)
              :to-equal "/tmp/out/Some-Talk.vtt")))

  (it "lets the name of the job win over the derived one"
    (let ((transcripto-output-directory "/tmp/out"))
      (expect (transcripto-output-file (transcripto-test--url-job :name "keynote") 'vtt)
              :to-equal "/tmp/out/keynote.vtt")
      (expect (transcripto-job-output-name (transcripto-test--file-job)) :to-equal "talk"))))

(describe "transcripto-skip-output-p"
  (it "is nil for a file that does not exist"
    (expect (transcripto-skip-output-p "/tmp/transcripto-absent.srt") :to-be nil))

  (it "is non-nil for an existing file"
    (transcripto-test-with-temp-dir dir
      (let ((file (expand-file-name "x.srt" dir))
            (transcripto-skip-existing t))
        (write-region "" nil file nil 'silent)
        (expect (transcripto-skip-output-p file) :to-be t)
        (expect (transcripto-skip-output-p file 'force) :to-be nil))))

  (it "is nil when `transcripto-skip-existing' is off"
    (transcripto-test-with-temp-dir dir
      (let ((file (expand-file-name "x.srt" dir))
            (transcripto-skip-existing nil))
        (write-region "" nil file nil 'silent)
        (expect (transcripto-skip-output-p file) :to-be nil)))))

(describe "transcripto-write-outputs"
  (it "writes one file per format and records them on the job"
    (transcripto-test-with-temp-dir dir
      (let* ((job (transcripto-test--file-job :destination dir :formats '(srt txt)))
             (outputs (transcripto-write-outputs job transcripto-test--cues)))
        (expect outputs :to-equal `((srt . ,(expand-file-name "talk.srt" dir))
                                    (txt . ,(expand-file-name "talk.txt" dir))))
        (expect (transcripto-job-outputs job) :to-equal outputs)
        (expect (with-temp-buffer
                  (insert-file-contents (expand-file-name "talk.txt" dir))
                  (buffer-string))
                :to-equal "Hello there friend.\n\nNew paragraph here.\n"))))

  (it "falls back to `transcripto-formats'"
    (transcripto-test-with-temp-dir dir
      (let* ((transcripto-formats '(vtt))
             (job (transcripto-test--file-job :destination dir))
             (outputs (transcripto-write-outputs job transcripto-test--cues)))
        (expect (mapcar #'car outputs) :to-equal '(vtt))
        (expect (file-exists-p (expand-file-name "talk.vtt" dir)) :to-be t))))

  (it "keeps an existing file"
    (transcripto-test-with-temp-dir dir
      (let ((file (expand-file-name "talk.srt" dir))
            (job (transcripto-test--file-job :destination dir :formats '(srt)))
            (transcripto-skip-existing t))
        (write-region "keep me" nil file nil 'silent)
        (transcripto-write-outputs job transcripto-test--cues)
        (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
                :to-equal "keep me"))))

  (it "overwrites when forced"
    (transcripto-test-with-temp-dir dir
      (let ((file (expand-file-name "talk.srt" dir))
            (job (transcripto-test--file-job :destination dir :formats '(srt)))
            (transcripto-skip-existing t))
        (write-region "keep me" nil file nil 'silent)
        (transcripto-write-outputs job transcripto-test--cues 'force)
        (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
                :not :to-equal "keep me"))))

  (it "creates a missing destination directory"
    (transcripto-test-with-temp-dir dir
      (let* ((nested (expand-file-name "a/b" dir))
             (job (transcripto-test--file-job :destination nested :formats '(txt))))
        (transcripto-write-outputs job transcripto-test--cues)
        (expect (file-exists-p (expand-file-name "talk.txt" nested)) :to-be t)))))

;;; Backend registry

(defun transcripto-test--backend (name &rest overrides)
  "Return a fake backend called NAME, with OVERRIDES applied.
OVERRIDES come first: a constructor keyword takes its leftmost value."
  (apply #'transcripto-backend-create
         (append overrides
                 (list :name name
                       :available-p (lambda () t)
                       :capabilities '(language translate)
                       :models (lambda () '("fake-model"))
                       :command (lambda (_job wav) (list "fake" wav))
                       :parse (lambda (_job) nil)))))

(describe "transcripto-register-backend"
  (it "registers a backend under its name"
    (let ((transcripto-backends nil))
      (let ((backend (transcripto-test--backend 'fake)))
        (expect (transcripto-register-backend backend) :to-be backend)
        (expect (transcripto-get-backend 'fake) :to-be backend))))

  (it "replaces a backend of the same name"
    (let ((transcripto-backends nil))
      (transcripto-register-backend (transcripto-test--backend 'fake))
      (transcripto-register-backend (transcripto-test--backend 'fake :capabilities '(vad)))
      (expect (length transcripto-backends) :to-equal 1)
      (expect (transcripto-backend-capabilities (transcripto-get-backend 'fake))
              :to-equal '(vad))))

  (it "rejects anything that is not a backend"
    (let ((transcripto-backends nil))
      (expect (transcripto-register-backend 'fake) :to-throw))))

(describe "transcripto-get-backend"
  (it "defaults to `transcripto-backend'"
    (let* ((transcripto-backends nil)
           (transcripto-backend 'fake))
      (transcripto-register-backend (transcripto-test--backend 'fake))
      (expect (transcripto-backend-name (transcripto-get-backend)) :to-equal 'fake)))

  (it "returns nil for an unregistered name"
    (let ((transcripto-backends nil))
      (expect (transcripto-get-backend 'nope) :to-be nil))))

(describe "transcripto-backend-supports-p"
  (it "reports listed capabilities"
    (let ((backend (transcripto-test--backend 'fake)))
      (expect (transcripto-backend-supports-p backend 'translate) :to-be t)
      (expect (transcripto-backend-supports-p backend 'vad) :to-be nil)))

  (it "is nil for no backend"
    (expect (transcripto-backend-supports-p nil 'vad) :to-be nil)))

(describe "transcripto-available-backends"
  (it "drops backends that cannot run"
    (let ((transcripto-backends nil))
      (transcripto-register-backend (transcripto-test--backend 'here))
      (transcripto-register-backend
       (transcripto-test--backend 'gone :available-p (lambda () nil)))
      (expect (mapcar #'transcripto-backend-name (transcripto-available-backends))
              :to-equal '(here))))

  (it "counts a backend without a probe as usable"
    (let ((transcripto-backends nil))
      (transcripto-register-backend (transcripto-test--backend 'bare :available-p nil))
      (expect (length (transcripto-available-backends)) :to-equal 1))))

(provide 'transcripto-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-tests.el ends here
