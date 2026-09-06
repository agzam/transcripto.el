;;; transcripto-embark.el --- Embark action for transcripto -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: September 06, 2026
;; Version: 0.1.0
;; Keywords: multimedia tools
;; URL: https://github.com/agzam/transcripto.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; One Embark action, `transcripto-embark-transcribe', on file,
;; directory and URL targets: it queues the target as a draft and opens
;; the `transcripto' menu, so `embark-act' on a media file, a Dired
;; line or a link is another way in.  `embark-act-all' on Dired marks
;; queues every mark and leaves the menu open on all of them.
;;
;; Embark is not a dependency.  `transcripto-embark-register' binds the
;; action on T in `embark-file-map' and `embark-url-map'; the autoload
;; cookie at the end of this file arranges for that to happen as soon as
;; Embark loads, without loading this file first.  A session that loads
;; this file by hand calls `transcripto-embark-register' itself.

;;; Code:

(require 'transcripto)
(require 'transcripto-menu)

;; Declared so the file byte-compiles without Embark; Embark defines them.
(defvar embark-file-map)
(defvar embark-url-map)

(defun transcripto-embark-transcribe (target)
  "Queue TARGET, a media file, a directory or a URL, and open the menu.
`embark-act-all' calls this once per target; every call adds its
draft and the last one leaves the menu open on all of them."
  (interactive "sTranscribe: ")
  (transcripto-menu-add (list target) "embark")
  (transient-setup 'transcripto))

;;;###autoload
(defun transcripto-embark-register ()
  "Bind `transcripto-embark-transcribe' on T in Embark's file and URL maps.
Calling it more than once changes nothing."
  (keymap-set embark-file-map "T" #'transcripto-embark-transcribe)
  (keymap-set embark-url-map "T" #'transcripto-embark-transcribe))

;; Copied into the autoloads file by the cookie, so the binding appears as
;; soon as Embark loads while this file stays unloaded until then.
;;;###autoload (with-eval-after-load 'embark (transcripto-embark-register))

(provide 'transcripto-embark)
;;; transcripto-embark.el ends here
