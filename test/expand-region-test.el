;;; expand-region-test.el --- Tests for goedev-expand-region  -*- lexical-binding: t -*-

;;; Commentary:

;; emacs --batch -l test/expand-region-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'treesit)
(require 'markdown-ts-mode)

;; Evaluate only the command: loading init.el would install packages.
(with-temp-buffer
  (insert-file-contents (expand-file-name "../init.el" (file-name-directory load-file-name)))
  (search-forward "(defun goedev-expand-region ")
  (goto-char (match-beginning 0))
  (eval (read (current-buffer)) t))

(defun expand-region-test--grow (mode text at times)
  "In MODE, insert TEXT, put point in AT and return the first TIMES selections."
  (with-temp-buffer
    (insert text)
    (funcall mode)
    (setq-local transient-mark-mode t)
    (goto-char (point-min))
    (search-forward at)
    (backward-char)
    (let (selections)
      (dotimes (_ times (nreverse selections))
        (goedev-expand-region)
        (push (buffer-substring-no-properties (region-beginning) (region-end)) selections)))))

(ert-deftest expand-region-elisp ()
  (should (equal (expand-region-test--grow 'emacs-lisp-mode "(f (list \"foo bar\" x))\n" "bar" 4)
                 '("bar" "\"foo bar\"" "(list \"foo bar\" x)" "(f (list \"foo bar\" x))"))))

(ert-deftest expand-region-markdown ()
  (skip-unless (and (treesit-ready-p 'markdown t) (treesit-ready-p 'markdown-inline t)))
  (should (equal (car (expand-region-test--grow 'markdown-ts-mode "some *bold word* here\n" "bold" 1))
                 "bold")))

(ert-deftest expand-region-syntax-node ()
  (skip-unless (treesit-ready-p 'python t))
  (should (equal (expand-region-test--grow 'python-ts-mode "return g(x, [1, abc])\n" "abc" 4)
                 '("abc" "[1, abc]" "(x, [1, abc])" "g(x, [1, abc])"))))

;;; expand-region-test.el ends here
