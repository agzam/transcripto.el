;;; transcripto-specs.el --- Generators and specs of transcripto's data -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Segments, recognition options, lines of the queue panel and
;;  whisper-cli's JSON as test-check generators and specs, and the
;;  contract of the function that reads a panel line.
;;
;;; Code:

(require 'json)
(require 'seq)
(require 'spec-test)
(require 'subr-x)
(require 'test-check)
(require 'transcripto)
(require 'transcripto-whisper-cpp)

;;; Text

(defconst transcripto-specs-word
  (gen/elements '("a" "to" "the" "talk" "Stop." "\"No!\"" "wait…" "(really?)" "3.5" "R&D" "&lt;"
                  "x<y" "<i>" "3>2" "-->" "日本" "語。" "supercalifragilistic"))
  "Generator of words: sentence ends, wide characters, subtitle markup.")

(defconst transcripto-specs-blank
  (gen/elements '("" " " "\n" " \t "))
  "Generator of text without a word.")

(defconst transcripto-specs-text
  (gen/let [words (gen/not-empty (gen/list (gen/tuple transcripto-specs-word
                                                      (gen/elements '(" " "  " "\n" "\n\n" "\t")))))
            before transcripto-specs-blank]
    (concat before (mapconcat (pcase-lambda (`[,word ,space]) (concat word space)) words "")))
  "Generator of segment text: words with whitespace runs between and around.")

(defun transcripto-specs-words (text)
  "Return the words of TEXT."
  (split-string text "[ \t\n\r]+" t))

;;; Segments

(defun transcripto-specs-segments (text)
  "Return a generator of segments in time order, the text of each from TEXT.
No two start at once, and the pauses sit around the default paragraph
gap of two seconds."
  (gen/fmap
   (lambda (parts)
     (let ((at 0))
       (mapcar (pcase-lambda (`[,pause ,length ,text])
                 (let ((start (+ at pause)))
                   (setq at (+ start length))
                   (transcripto-segment-create :start-ms start :end-ms at :text text)))
               parts)))
   (gen/list (gen/tuple (gen/elements '(0 1 500 1999 2000 2001 9000))
                        (gen/choose 1 12000)
                        text))))

(defconst transcripto-specs-any-text
  (gen/frequency [[5 transcripto-specs-text] [1 transcripto-specs-blank]])
  "Generator of segment text, blank now and then.")

(defun transcripto-specs-segment-p (segment)
  "Return non-nil when SEGMENT has a text and a span that does not run backwards."
  (and (transcripto-segment-p segment)
       (natnump (transcripto-segment-start-ms segment))
       (natnump (transcripto-segment-end-ms segment))
       (<= (transcripto-segment-start-ms segment) (transcripto-segment-end-ms segment))
       (stringp (transcripto-segment-text segment))))

(defun transcripto-specs-segments-p (segments)
  "Return non-nil when SEGMENTS is a list of segments."
  (and (proper-list-p segments) (seq-every-p #'transcripto-specs-segment-p segments)))

(s/def :transcripto/segments
  (s/with-gen #'transcripto-specs-segments-p
              (lambda () (transcripto-specs-segments transcripto-specs-any-text))))

;;; Recognition options

(defun transcripto-specs-strings (&rest strings)
  "Return a spec of strings with a generator of STRINGS."
  (s/with-gen #'stringp (lambda () (gen/elements strings))))

(s/def :transcripto.options/model (transcripto-specs-strings "base" "tiny.en" "large-v3-turbo"))
(s/def :transcripto.options/language (transcripto-specs-strings "auto" "en" "fr"))
(s/def :transcripto.options/translate booleanp)
(s/def :transcripto.options/vocabulary-file (transcripto-specs-strings "/my/names.txt"))
(s/def :transcripto.options/prompt (s/with-gen #'stringp (lambda () transcripto-specs-any-text)))
(s/def :transcripto.options/vad booleanp)
(s/def :transcripto.options/offset (s/int-in 0 100000))
(s/def :transcripto.options/duration (s/int-in 1 100000))
(s/def :transcripto.options/max-len (s/nilable (s/int-in 1 200)))
(s/def :transcripto.options/cues '(segment sentence paragraph))
(s/def :transcripto.options/captions '(uploader any))
(s/def :transcripto/options
  (s/keys :opt-un [:transcripto.options/model :transcripto.options/language
                   :transcripto.options/translate :transcripto.options/vocabulary-file
                   :transcripto.options/prompt
                   :transcripto.options/vad :transcripto.options/offset
                   :transcripto.options/duration :transcripto.options/max-len
                   :transcripto.options/cues :transcripto.options/captions]))

;;; Lines of the queue panel

(defconst transcripto-specs-panel-line
  (gen/fmap #'string-join
            ;; no piece names a directory that exists: a scan would read all of it
            (gen/list (gen/elements '("/media/a.mp4" "https://x.com/v" "~/b.mp3" "/nowhere/raw/" "~no-such-user/"
                                      "./raw/" "#" "talk" "srt" "txt org" "pdf" "," " " "\t" "\t\t"))))
  "Generator of what a user may type on a line.")

(s/def :transcripto.panel/source (s/and stringp (lambda (%) (not (string-empty-p %)))))
(s/def :transcripto.panel/name (s/nilable (s/and stringp (lambda (%) (not (string-empty-p %))))))
(s/def :transcripto.panel/formats (s/coll-of '(srt vtt txt org) :kind listp))
(s/def :transcripto.panel/entry
  (s/nest (s/cat :source :transcripto.panel/source
                 :name :transcripto.panel/name
                 :formats :transcripto.panel/formats)))

(s/fdef transcripto-queue--parse-line
  :args (s/cat :line (s/with-gen #'stringp (lambda () transcripto-specs-panel-line)))
  :ret (s/or :problem stringp
             :entries (s/coll-of :transcripto.panel/entry :kind listp :min-count 1)))

;;; whisper-cli's JSON

(s/def :whisper.offsets/from natnump)
(s/def :whisper.offsets/to natnump)
(s/def :whisper.item/offsets (s/keys :req-un [:whisper.offsets/from :whisper.offsets/to]))
(s/def :whisper.item/text stringp)
(s/def :whisper/item (s/keys :req-un [:whisper.item/offsets :whisper.item/text]))
(s/def :whisper.document/transcription (s/coll-of :whisper/item :kind listp))
(s/def :whisper.result/language stringp)
(s/def :whisper.document/result (s/keys :req-un [:whisper.result/language]))
(s/def :whisper/document
  (s/keys :req-un [:whisper.document/result :whisper.document/transcription]))

(provide 'transcripto-specs)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; transcripto-specs.el ends here
