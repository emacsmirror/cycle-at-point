;;; cycle-at-point.el --- Cycle (rotate) the word at point -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2022-2024 Campbell Barton

;; Author: Campbell Barton <ideasman42@gmail.com>
;; Maintainer: Campbell Barton <ideasman42@gmail.com>
;; URL: https://codeberg.org/ideasman42/emacs-cycle-at-point
;; Version: 0.2
;; Created: 2022-02-05
;; Keywords: convenience
;; Package-Requires: ((emacs "29.1") (recomplete "0.2"))

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; M-x cycle-at-point cycles the word at point.
;; This command should be bound to a key.

;;; Code:

;; ---------------------------------------------------------------------------
;; Require Dependencies

(require 'recomplete) ; `recomplete-with-callback'.
(require 'seq) ; `seq-subseq'.

(eval-when-compile
  (require 'cycle-at-point-find-alphabet)
  (require 'cycle-at-point-find-integer)
  (require 'cycle-at-point-preset-c++-mode)
  (require 'cycle-at-point-preset-c-mode)
  (require 'cycle-at-point-preset-cmake-mode)
  (require 'cycle-at-point-preset-emacs-lisp-mode)
  (require 'cycle-at-point-preset-lang-en)
  (require 'cycle-at-point-preset-python-mode))


;; ---------------------------------------------------------------------------
;; Compatibility

(eval-when-compile
  (when (version< emacs-version "31.1")
    (defmacro incf (place &optional delta)
      "Increment PLACE by DELTA or 1."
      (declare (debug (gv-place &optional form)))
      (gv-letplace (getter setter) place
        (funcall setter `(+ ,getter ,(or delta 1)))))
    (defmacro decf (place &optional delta)
      "Decrement PLACE by DELTA or 1."
      (declare (debug (gv-place &optional form)))
      (gv-letplace (getter setter) place
        (funcall setter `(- ,getter ,(or delta 1)))))))


;; ---------------------------------------------------------------------------
;; Custom Variables

(defgroup cycle-at-point nil
  "Cycle through alternative values at point."
  :group 'convenience)

(defcustom cycle-at-point-preset-override nil
  "The preset name to use, when nil the `major-mode' name is used.
You may wish to override this value to use a preset from a different major mode.
Cycling raises an error when this preset can't be loaded."
  :type '(choice (const nil) string))

(defvar-local cycle-at-point-list nil
  "Buffer local list of literals to cycle.

When left unset, this is auto-detected from the mode.

Each list item can contain keyword/value pairs:

`:data'
  Where the value is a list of strings,
  or a function that returns a list of strings when called (required).
`:case-fold'
  Where the value is a boolean for case insensitive matching
  (optional, nil by default).

  When non-nil, matching the literals is case insensitive.
  Replacements follow the current case: lower, upper or title-case.")


;; ---------------------------------------------------------------------------
;; Private Functions

(defun cycle-at-point--call (fn)
  "Return the result of calling FN, keeping the point & match data."
  (declare (important-return-value t))
  (save-match-data (save-excursion (funcall fn))))

(defun cycle-at-point--parse-arguments (item)
  "Return (WORDS . CASE-FOLD) from the keyword arguments of ITEM."
  (declare (important-return-value t))
  (let ((words nil)
        (case-fold nil))
    ;; May be callable.
    (when (functionp item)
      (setq item (cycle-at-point--call item)))

    (while item
      (let ((key (pop item)))
        (unless (keywordp key)
          (user-error "All arguments must be keyword, value pairs, found %S" (type-of key)))
        (unless item
          (user-error "Keyword argument %S has no value" key))
        (let ((v (pop item)))
          (pcase key
            (:data
             ;; May be callable.
             (when (functionp v)
               (setq v (cycle-at-point--call v)))
             (unless (and (listp v) (seq-every-p #'stringp v))
               (user-error "Expected `:data' to be a list of strings, found %S" v))
             (setq words v))
            (:case-fold
             (unless (booleanp v)
               (user-error "Expected `:case-fold' to be nil or t"))
             (setq case-fold v))
            (_ (user-error "Unknown argument %S" key))))))
    (cons words case-fold)))

(defun cycle-at-point--cycle-words (cycle-data)
  "Return (WORDS . (BEG . END)) for cycleable thing at point, or nil.
Argument CYCLE-DATA is the list of cycle definitions to search."
  (declare (important-return-value t))
  (let ((cycle-data-index 0) ; Only for error messages.
        (pt (point))
        (line-beg (pos-bol))
        (line-end (pos-eol))

        (result nil))

    (while (and (null result) cycle-data)
      (pcase-let ((`(,arg-words . ,arg-case-fold)
                   (condition-case-unless-debug err
                       (cycle-at-point--parse-arguments (pop cycle-data))
                     (error
                      (user-error "cycle-at-point: (error at index %d) %s"
                                  cycle-data-index
                                  (error-message-string err))))))

        (let* ((case-fold-search arg-case-fold)
               (words-max 0)
               (words-length 0)
               (words-regex
                (concat
                 (mapconcat (lambda (literal)
                              (setq words-max (max words-max (length literal)))
                              (incf words-length)
                              ;; Use groups so they can be checked.
                              (concat "\\(" (regexp-quote literal) "\\)"))
                            arg-words
                            "\\|")))

               ;; Anything outside this range won't overlap `pt'.
               (search-min (max (- pt words-max) line-beg))
               (search-max (min (+ pt words-max) line-end)))

          (save-match-data
            (save-excursion
              (goto-char search-min)
              (while (and (< (point) search-max) (re-search-forward words-regex search-max t))
                (let ((beg (match-beginning 0))
                      (end (match-end 0)))

                  ;; Even if the point has been found,
                  ;; it's possible the word found was shorter, meaning the point is not over it.
                  (cond
                   ;; Keep searching.
                   ((< end pt)
                    (goto-char (1+ beg)))
                   ;; Stop searching (past the point).
                   ((< pt beg)
                    (goto-char search-max))

                   ;; Overlapping match, now check delimiters (via syntax table).

                   ;; Delimit on unchanged syntax-class at the beginning.
                   ((and (< line-beg beg) (eq (syntax-after beg) (syntax-after (1- beg))))
                    ;; This match doesn't end at delimiters, keep searching.
                    (goto-char (1+ beg)))

                   ;; Delimit on unchanged syntax-class at the end.
                   ((and (< end line-end) (eq (syntax-after end) (syntax-after (1- end))))
                    ;; This match doesn't end at delimiters, keep searching.
                    (goto-char (1+ beg)))

                   ;; Cycle word list!
                   (t
                    ;; Find which regex group matched.
                    ;; Groups are 1-indexed, so (match-string (1+ i)) checks word i.
                    (let ((i 0)
                          (not-found t))
                      (while (and not-found (< i words-length))
                        (cond
                         ((match-string-no-properties (1+ i))
                          ;; Found! Decrement so (1+ i) below gives current word index.
                          (decf i)
                          (setq not-found nil))
                         (t
                          (incf i))))

                      ;; Move the current word last.
                      (setq i (mod (1+ i) words-length))
                      (let ((word-orig (buffer-substring-no-properties beg end)))
                        ;; Match the case of the existing word (when case is folded).
                        (when arg-case-fold
                          (setq arg-words
                                (cond
                                 ((string-equal (upcase word-orig) word-orig)
                                  (mapcar #'upcase arg-words))
                                 ((string-equal (downcase word-orig) word-orig)
                                  (mapcar #'downcase arg-words))
                                 (t
                                  (mapcar
                                   (lambda (w) (upcase-initials (downcase w))) arg-words)))))

                        (setq arg-words
                              (append (seq-subseq arg-words i) (seq-subseq arg-words 0 i)))

                        ;; Include this literal word
                        ;; in case of minor differences in case or spacing.
                        (setq arg-words (cons word-orig (cdr arg-words)))

                        (unless (string-equal (downcase (car arg-words)) (downcase word-orig))
                          (error
                           "Internal error: rotated word list does not start with matched word"))))

                    (setq result (cons arg-words (cons beg end)))))))))))
      (incf cycle-data-index))

    result))

(defun cycle-at-point--impl-cycle-get-data-for-mode ()
  "Return data associated with a major mode."
  (declare (important-return-value t))
  (cond
   (cycle-at-point-list
    cycle-at-point-list)
   (t
    (let ((preset (cycle-at-point-preset nil t)))
      (unless preset
        ;; Don't fall back to another preset when one was explicitly requested.
        (when cycle-at-point-preset-override
          (user-error
           "cycle-at-point: unable to load preset %S from `cycle-at-point-preset-override'"
           cycle-at-point-preset-override))
        ;; TODO: detect language.
        (setq preset (cycle-at-point-preset "lang-en")))
      preset))))

(defun cycle-at-point--impl (cycle-index fn-cache)
  "Cycle through word alternatives using CYCLE-INDEX.
Argument FN-CACHE stores the result for reuse."
  (declare (important-return-value t))
  ;; Call when not cached.
  (unless fn-cache
    (let ((cycle-data (cycle-at-point--impl-cycle-get-data-for-mode)))
      (cond
       ((null cycle-data)
        (message "No cycle for mode %S" major-mode))
       (t
        (setq fn-cache (cycle-at-point--cycle-words cycle-data))
        (unless fn-cache
          (message "No cycleable word found at point"))))))

  (when fn-cache
    (pcase-let ((`(,result-choices . (,word-beg . ,word-end)) fn-cache))
      (let ((word-at-index (nth (mod cycle-index (length result-choices)) result-choices)))
        (recomplete-replace-in-region word-at-index word-beg word-end))

      (list result-choices fn-cache))))


;; ---------------------------------------------------------------------------
;; Public Functions

;;;###autoload
(defun cycle-at-point-preset (&optional preset-id quiet)
  "Load a preset for current mode.
Optional argument PRESET-ID overrides the current `major-mode'.
Optional argument QUIET, when non-nil, suppresses messages
when the preset is not found."
  (declare (important-return-value t))
  (unless preset-id
    (setq preset-id
          (cond
           (cycle-at-point-preset-override
            cycle-at-point-preset-override)
           (t
            (symbol-name major-mode)))))
  (let ((preset-sym (intern (concat "cycle-at-point-preset-" preset-id))))
    (when (condition-case err
              (cond
               ((require preset-sym nil 'noerror)
                t)
               (quiet
                nil)
               (t
                (message "cycle-at-point: preset %S not found!" preset-id)
                nil))
            (error
             (lwarn
              'cycle-at-point
              :error "preset %S failed: %s" preset-id (error-message-string err))
             nil))
      (cond
       ((fboundp preset-sym)
        (funcall preset-sym))
       (t
        (lwarn
         'cycle-at-point
         :error "preset %S loaded but did not define function `%S'" preset-id preset-sym)
        nil)))))

;;;###autoload
(defun cycle-at-point (arg)
  "Cycle through a list of known values.
ARG is the offset to cycle, default is 1, -1 to cycle backwards."
  (declare (important-return-value nil))
  (interactive "*p")
  ;; Pass 1 to start at the second item (the current word is always the first).
  (recomplete-with-callback #'cycle-at-point--impl arg 1))

(provide 'cycle-at-point)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; cycle-at-point.el ends here
