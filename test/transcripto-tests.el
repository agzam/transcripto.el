;;; transcripto-tests.el --- Tests for transcripto.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for transcripto - transcribe media files and URLs.
;;
;;; Code:

(require 'buttercup)
(require 'transcripto)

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

;;; Timestamps

(describe "transcripto--format-timestamp"
  (it "renders milliseconds with the given separator"
    (expect (transcripto--format-timestamp 1500 ",") :to-equal "00:00:01,500")
    (expect (transcripto--format-timestamp 1500 ".") :to-equal "00:00:01.500"))

  (it "rolls over into minutes and hours"
    (expect (transcripto--format-timestamp 3723456 ",") :to-equal "01:02:03,456"))

  (it "clamps negative offsets to zero"
    (expect (transcripto--format-timestamp -5 ",") :to-equal "00:00:00,000")))

(describe "transcripto--format-clock"
  (it "drops the fractional part"
    (expect (transcripto--format-clock 3723.9) :to-equal "01:02:03")))

;;; Segment chunking

(describe "transcripto-chunk-segments"
  (it "splits a wide segment between words and shares its time by character count"
    (expect (transcripto-test--tuples
             (transcripto-chunk-segments
              (transcripto-test--segments '(0 3000 "one two three four five six")) 13))
            :to-equal '((0 1500 "one two three") (1500 3000 "four five six"))))

  (it "leaves segments that fit, and blank ones, alone"
    (let ((segments (transcripto-test--segments '(0 1000 "short") '(1000 2000 ""))))
      (expect (transcripto-chunk-segments segments 10) :to-equal segments)))

  (it "puts a word wider than the limit on a line of its own"
    (expect (mapcar #'transcripto-segment-text
                    (transcripto-chunk-segments
                     (transcripto-test--segments '(0 1000 "a supercalifragilistic b")) 5))
            :to-equal '("a" "supercalifragilistic" "b")))

  (it "does nothing without a positive limit"
    (let ((segments (transcripto-test--segments '(0 1000 "one two three four"))))
      (expect (transcripto-chunk-segments segments nil) :to-equal segments)
      (expect (transcripto-chunk-segments segments 0) :to-equal segments))))

;;; Segment merging

(describe "transcripto-merge-segments"
  (it "joins cues until one ends a sentence"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "Hello there") '(1000 2000 "friend."))))
            :to-equal '((0 2000 "Hello there friend."))))

  (it "keeps sentences apart"
    (expect (length (transcripto-merge-segments transcripto-test--cues)) :to-equal 2))

  (it "splits on a pause even without punctuation"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "one") '(9000 10000 "two"))))
            :to-equal '((0 1000 "one") (9000 10000 "two"))))

  (it "honors an explicit gap argument"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "one") '(9000 10000 "two"))
              30))
            :to-equal '((0 10000 "one two"))))

  (it "accepts a closing quote after the period"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "\"Stop.\"") '(1000 2000 "He left."))))
            :to-equal '((0 1000 "\"Stop.\"") (1000 2000 "He left."))))

  (it "collapses whitespace runs"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "  Hello \n there ") '(1000 2000 "friend."))))
            :to-equal '((0 2000 "Hello there friend."))))

  (it "drops blank cues"
    (expect (transcripto-test--tuples
             (transcripto-merge-segments
              (transcripto-test--segments '(0 1000 "   ") '(1000 2000 "Alone."))))
            :to-equal '((1000 2000 "Alone."))))

  (it "returns nil for no segments"
    (expect (transcripto-merge-segments nil) :to-be nil)))

(describe "transcripto-group-paragraphs"
  (it "starts a paragraph after a long pause"
    (expect (mapcar #'length
                    (transcripto-group-paragraphs
                     (transcripto-merge-segments transcripto-test--cues)))
            :to-equal '(1 1)))

  (it "keeps close sentences in one paragraph"
    (expect (length (transcripto-group-paragraphs
                     (transcripto-test--segments '(0 1000 "One.") '(1500 2000 "Two."))))
            :to-equal 1)))

;;; Writers

(defvar transcripto-test--talk
  (transcripto-test--segments
   '(0 1000 "Hello there")
   '(1000 2000 "friend.")
   '(2500 3500 "How are you?")
   '(10000 11000 "New paragraph here."))
  "Cue-sized segments: two sentences close together, one after a pause.")

(describe "transcripto-cue-segments"
  (it "keeps the segments as they are, minus blank ones"
    (expect (transcripto-test--tuples
             (transcripto-cue-segments (append transcripto-test--talk
                                               (transcripto-test--segments '(11000 12000 " ")))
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

  (it "measures cue width in columns, not characters"
    (let ((transcripto-cue-width 5))
      (expect (transcripto-render 'srt (transcripto-test--segments '(0 1000 "日本 語")))
              :to-equal "1\n00:00:00,000 --> 00:00:01,000\n日本\n語\n")))

  (it "leaves cue text alone when wrapping is off"
    (let ((transcripto-cue-width nil))
      (expect (transcripto-render 'srt (transcripto-test--segments '(0 1000 "one two three four")))
              :to-equal "1\n00:00:00,000 --> 00:00:01,000\none two three four\n")))

  (it "skips blank cues"
    (let ((transcripto-cues 'segment))
      (expect (transcripto-render
               'srt (transcripto-test--segments '(0 1000 " ") '(1000 2000 "Only one.")))
              :to-equal "1\n00:00:01,000 --> 00:00:02,000\nOnly one.\n")))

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
  (it "writes one paragraph per line"
    (expect (transcripto-render 'txt transcripto-test--cues)
            :to-equal "Hello there friend.\n\nNew paragraph here.\n")))

(describe "transcripto-render org"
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

;;; Output naming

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
            :to-equal "xyz789")))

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
      (transcripto-register-backend (transcripto-test--backend 'fake))
      (expect (transcripto-backend-name (transcripto-get-backend 'fake)) :to-equal 'fake)))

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
;;; transcripto-tests.el ends here
