;;; cycle-at-point-tests.el --- Cycle at point tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-2.0-or-later
;; Copyright (C) 2022  Campbell Barton

;;; Usage:

;; These tests are typically executed by the Makefile, e.g:
;;
;;    make test
;;
;; TIP: to run tests on file change (on Linux).
;;
;;    bash -c 'while true; do inotifywait -e close_write $(find . -name "*.el") ; make test ; done'
;;

;;; Code:

(require 'ert-x) ; `ert-with-message-capture'.


;; ---------------------------------------------------------------------------
;; Setup Environment

;; FIXME: The mere act of loading a file shouldn't cause such changes.
(setq python-indent-guess-indent-offset nil)

(add-to-list 'load-path (concat (file-name-directory load-file-name) ".."))
(require 'cycle-at-point)
(require 'cycle-at-point-find-integer)


;; ---------------------------------------------------------------------------
;; Test Macros

;; Simplify test declaration.
(defmacro ert-deftest-decl-pair (test-id text-initial text-expected char-index mode)
  "Create a test named TEST-ID using TEXT-INITIAL TEXT-EXPECTED as a result."
  `(ert-deftest ,test-id ()
     (with-temp-buffer
       (buffer-enable-undo)
       (funcall ,mode)
       (insert ,text-initial)
       (goto-char (+ (point-min) ,char-index))
       (call-interactively 'cycle-at-point)
       (should (equal ,text-expected (buffer-string))))))

;; ---------------------------------------------------------------------------
;; Test (Basic)
;;
;; Tests that should meet an expected output.

;; Single words.
(ert-deftest-decl-pair py-boolean "True" "False" 0 'python-mode)
(ert-deftest-decl-pair c-boolean "true" "false" 0 'c-mode)
(ert-deftest-decl-pair c++-boolean "true" "false" 0 'c++-mode)
(ert-deftest-decl-pair emacs-boolean "nil" "t" 0 'emacs-lisp-mode)
(ert-deftest-decl-pair text-day-upper "WEDNESDAY" "THURSDAY" 0 'text-mode)
(ert-deftest-decl-pair text-day-lower "friday" "saturday" 0 'text-mode)
(ert-deftest-decl-pair text-day-mixed-case "Saturday" "Sunday" 0 'text-mode)
(ert-deftest-decl-pair py-is-isnot "is" "is not" 0 'python-mode)
(ert-deftest-decl-pair py-isnot-is "is not" "is" 0 'python-mode)

;; ---------------------------------------------------------------------------
;; Test (Complex)
;;
;; More complex words.

(ert-deftest-decl-pair py-is-isnot-complex "if A is B:" "if A is not B:" 5 'python-mode)
(ert-deftest-decl-pair c-and "(A)&&(B)" "(A)||(B)" 3 'c-mode)
(ert-deftest-decl-pair c-less-equal "(A)>=(B)" "(A)<=(B)" 3 'c-mode)
(ert-deftest-decl-pair c-equals "(A)!=(B)" "(A)==(B)" 3 'c-mode)
(ert-deftest-decl-pair c-greater "A>B" "A<B" 1 'c-mode)

(ert-deftest number-base-10-only ()
  "Check finding an integer when none of the bases use a prefix."
  (with-temp-buffer
    (insert "10")
    (goto-char (point-min))
    (should
     (equal (list :data (list "10")) (cycle-at-point-find-integer-bases :bases (list 10))))))

(ert-deftest-decl-pair py-number-decimal-to-nex "65536" "0x10000" 0 'python-mode)
(ert-deftest-decl-pair py-number-binary-to-octal "0b101010" "0o52" 0 'python-mode)
(ert-deftest-decl-pair py-number-underscore-sep "1_000" "0x3E8" 0 'python-mode)
(ert-deftest-decl-pair py-number-underscore-after-prefix "0x_ff" "0b11111111" 0 'python-mode)
(ert-deftest-decl-pair c++-number-literal-suffix "12_km" "0xC_km" 0 'c++-mode)

;; Underscores without digits aren't numbers, leave the text as-is.
(ert-deftest-decl-pair py-underscore-not-number "for _ in x:" "for _ in x:" 4 'python-mode)
(ert-deftest-decl-pair c-underscore-not-number "foo_bar" "foo_bar" 3 'c-mode)

;; Numbers ending an identifier aren't integers, leave the text as-is.
(ert-deftest-decl-pair c-identifier-number-suffix "foo_12" "foo_12" 4 'c-mode)
(ert-deftest-decl-pair c-identifier-hex-suffix "foo_0x1F" "foo_0x1F" 4 'c-mode)

;; ---------------------------------------------------------------------------
;; Test (Presets)

(ert-deftest preset-not-found ()
  "Check a missing preset is reported, unless QUIET is set."
  (ert-with-message-capture messages
    (should (null (cycle-at-point-preset "does-not-exist")))
    (should (string-search "preset \"does-not-exist\" not found" messages)))
  (ert-with-message-capture messages
    (should (null (cycle-at-point-preset "does-not-exist" t)))
    (should (string-empty-p messages))))

(ert-deftest preset-override ()
  "Check the override is used instead of the preset for the major mode."
  (let ((cycle-at-point-preset-override "python-mode"))
    (with-temp-buffer
      (buffer-enable-undo)
      (insert "True")
      (goto-char (point-min))
      (call-interactively 'cycle-at-point)
      (should (equal "False" (buffer-string))))))

(ert-deftest preset-override-not-found ()
  "Check a missing override is an error, without using another preset."
  (let ((cycle-at-point-preset-override "does-not-exist"))
    (with-temp-buffer
      (buffer-enable-undo)
      (insert "monday")
      (goto-char (point-min))
      (should-error (call-interactively 'cycle-at-point) :type 'user-error)
      (should (equal "monday" (buffer-string))))))

(provide 'cycle-at-point-tests)
;; Local Variables:
;; fill-column: 99
;; indent-tabs-mode: nil
;; End:
;;; cycle-at-point-tests.el ends here
