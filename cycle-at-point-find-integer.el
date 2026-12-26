;;; cycle-at-point-find-integer.el --- Integer finder -*- lexical-binding: t -*-
;; URL: https://codeberg.org/ideasman42/emacs-cycle-at-point
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Finder for integer number (handy for showing different representations).

;;; Code:

(require 'seq) ; `seq-filter' & `seq-find'.

;; ---------------------------------------------------------------------------
;; Private Variables

(defconst cycle-at-point-find-integer--bases
  '((2 ?b "0-1") (8 ?o "0-7") (10 nil "0-9") (16 ?x "0-9a-fA-F"))
  "List of (BASE PREFIX DIGITS), in the order they're cycled.
PREFIX is the lower-case character that follows the zero, nil when there is no prefix.
DIGITS is the range of digits to use in a regular expression.")


;; ---------------------------------------------------------------------------
;; Private Functions

(defun cycle-at-point-find-integer--format-binary (number &optional width fillchar)
  "Format NUMBER as binary.
Fill up to WIDTH with FILLCHAR (defaults to ?0) if binary
representation of NUMBER is smaller."
  (declare (important-return-value t))
  (let ((nums (list))
        (fillchar (or fillchar ?0)))
    (while (> number 0)
      (push (number-to-string (% number 2)) nums)
      (setq number (truncate number 2)))
    (let ((len (length nums)))
      (apply #'concat
             (cond
              ((and width (< len width))
               (make-string (- width len) fillchar))
              (t
               ""))
             nums))))

(defun cycle-at-point-find-integer--format (num width base)
  "Format NUM with at least WIDTH space in BASE."
  (declare (important-return-value t))
  (cond
   ((eq base 2)
    (cycle-at-point-find-integer--format-binary num width))
   ((eq base 8)
    (format (format "%%0%do" width) num))
   ((eq base 16)
    (format (format "%%0%dX" width) num))
   ((eq base 10)
    (format (format "%%0%dd" width) num))
   (t
    (error "Invalid base"))))


;; ---------------------------------------------------------------------------
;; Public Functions

(defun cycle-at-point-find-integer-bases (&rest args)
  "Return alternate bases at point.
Optional keyword ARGS:
:bases
  A list of bases which this mode supports.
`:underscore-sep'
  When non-nil, ignore underscores."
  (declare (important-return-value t))
  (let ((supported-bases
         (seq-filter
          (lambda (item) (memq (car item) (plist-get args :bases)))
          cycle-at-point-find-integer--bases))
        (underscore-sep (plist-get args :underscore-sep))
        (any-chars "")
        (any-prefix nil) ; Nil when none of the bases use a prefix.
        (pt-init (point))
        (pt-beg (pos-bol))
        (result nil))

    (pcase-dolist (`(,_ ,prefix ,digits) supported-bases)
      (when prefix
        (setq any-prefix (concat any-prefix (string prefix (upcase prefix)))))
      (setq any-chars (concat any-chars digits)))

    (save-excursion
      ;; Important not to skip over non-numbers.
      (goto-char (min (1+ (point)) (pos-eol)))
      (when (zerop
             (skip-chars-backward (concat
                                   any-chars any-prefix
                                   (cond
                                    (underscore-sep
                                     "_")
                                    (t
                                     "")))
                                  pt-beg))
        (goto-char pt-init))
      (let ((base nil)
            (pt-start (point))
            (c nil)
            (c-is-upper nil)
            (digits nil))

        (when (and any-prefix (looking-at (concat "0[" any-prefix "]")))
          (let ((c-orig (aref (match-string-no-properties 0) 1)))
            (setq c (downcase c-orig))
            (setq c-is-upper (not (eq c c-orig))))
          ;; Skip the prefix.
          (forward-char 2))

        ;; Without a prefix this is base 10.
        (pcase-setq `(,base ,_ ,digits)
                    (seq-find
                     (lambda (item) (eq c (nth 1 item))) cycle-at-point-find-integer--bases))

        (cond
         ;; A number that follows an underscore is part of an identifier, e.g. "foo_12".
         ((eq (char-before pt-start) ?_)
          nil)
         ;; Always require a digit, otherwise a lone "_" would be read as zero.
         ;; A separator may directly follow the prefix, e.g. "0x_ff".
         ((looking-at
           (concat
            (and underscore-sep c "_?") "[" digits "][" digits (and underscore-sep "_") "]*"))
          (let ((text (buffer-substring-no-properties pt-start (match-end 0))))
            ;; Strip prefix, also remove "_"
            (let ((text-eval (substring text (- (point) pt-start) nil)))
              (when underscore-sep
                (setq text-eval (string-replace "_" "" text-eval)))

              (let ((num (string-to-number text-eval base)))
                (setq result
                      (mapcar
                       (pcase-lambda (`(,base-iter ,prefix ,_))
                         (cond
                          ((eq base base-iter)
                           text)
                          (t
                           (when (and prefix c-is-upper)
                             (setq prefix (upcase prefix)))
                           (concat
                            (and prefix (string ?0 prefix))
                            (cycle-at-point-find-integer--format num 1 base-iter)))))
                       supported-bases)))))))))
    (list :data result)))

(provide 'cycle-at-point-find-integer)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; cycle-at-point-find-integer.el ends here
