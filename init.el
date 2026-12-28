;;; init.el --- GOEDEV personal emacs configuration file  -*- lexical-binding: t -*-

;; Copyright (c) 2010 Gökmen Görgen
;;
;; Author: Gökmen Görgen <gkmngrgn@gmail.com>
;; URL: https://github.com/gkmngrgn/emacs.d/

;;; Commentary:

;; Take a look at README.md file for more information.

;;; Code:

;; INIT
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 2 1024 1024)))) ; 2mb

;; THEME
(setq modus-themes-common-palette-overrides
      '((border-mode-line-active   unspecified)
        (border-mode-line-inactive unspecified)))
(load-theme 'modus-vivendi :no-confirm)
(dolist (spec '((mode-line-buffer-id   . blue-warmer)
                (vc-up-to-date-state   . green-cooler)
                (vc-edited-state       . yellow-warmer)
                (vc-locally-added-state . cyan-cooler)
                (vc-conflict-state     . red-warmer)
                (vc-needs-update-state . magenta-warmer)))
  (set-face-attribute (car spec) nil :foreground (modus-themes-get-color-value (cdr spec))))

(when (display-graphic-p)
  (tool-bar-mode   0)
  (scroll-bar-mode 0)
  (set-face-attribute 'default     nil :family "JetBrains Mono" :height 110)
  (set-face-attribute 'fixed-pitch nil :family "JetBrains Mono" :height 110)
  ;; Emacs on Windows finds no font for symbols such as ⏵ by itself.
  (when (eq system-type 'windows-nt)
    (set-fontset-font t 'symbol "Segoe UI Symbol" nil 'append)
    (set-fontset-font t 'emoji  "Segoe UI Emoji")))

;; KEY TRANSLATIONS
;; M-[ and M-] act as M-{ and M-}, so major modes keep their own paragraph commands.
(define-key key-translation-map (kbd "M-]") (kbd "M-}"))
(when (display-graphic-p)
  (define-key key-translation-map (kbd "M-[") (kbd "M-{")))

;; In a terminal, arrows and pastes also start with "ESC [": it is M-[ only if nothing follows.
(add-hook 'tty-setup-hook
          (lambda ()
            (define-key input-decode-map "\e["
                        `(menu-item "" ,(lookup-key input-decode-map "\e[")
                                    :filter ,(lambda (map)
                                               (if (sit-for 0.05) (kbd "M-{") map))))))

;; COMMANDS
(defun goedev-expand-region ()
  "Grow the selection to the next enclosing word, symbol, string, pair or syntax node.
Press \\`w' to grow it again."
  (interactive)
  (let* ((beg (if (use-region-p) (region-beginning) (point)))
         (end (if (use-region-p) (region-end) (point)))
         (larger-p (lambda (b)
                     (and b (<= (car b) beg) (>= (cdr b) end)
                          (> (- (cdr b) (car b)) (- end beg)))))
         (node (and (treesit-parser-list)
                    (treesit-parent-until
                     (treesit-node-on beg end)
                     (lambda (n) (funcall larger-p (cons (treesit-node-start n) (treesit-node-end n))))
                     t)))
         (pair (ignore-errors
                 (save-excursion
                   (goto-char beg)
                   (let (p-beg p-end)
                     (while (progn (up-list -1 t t)
                                   (setq p-beg (point)
                                         p-end (save-excursion (forward-sexp) (point)))
                                   (< p-end end)))
                     (let ((inner (cons (1+ p-beg) (1- p-end))))
                       (when (eq (syntax-class (syntax-after p-beg)) 15)
                         (let ((q (char-to-string (char-after p-beg))))
                           (goto-char p-beg)
                           (skip-chars-backward q)
                           (setq p-beg (point))
                           (goto-char p-end)
                           (skip-chars-forward q)
                           (setq p-end (point))))
                       (list inner (cons p-beg p-end)))))))
         (enclosing (append (list (bounds-of-thing-at-point 'word)
                                  (bounds-of-thing-at-point 'symbol)
                                  (bounds-of-thing-at-point 'sexp)
                                  (and node (cons (treesit-node-start node) (treesit-node-end node))))
                            pair))
         (next (or (car (sort (seq-filter larger-p enclosing)
                              :key (lambda (b) (- (cdr b) (car b)))))
                   (seq-find larger-p (list (bounds-of-thing-at-point 'paragraph)
                                            (cons (point-min) (point-max)))))))
    (when next
      (goto-char (car next))
      (set-mark (cdr next))
      (activate-mark))
    (set-transient-map (define-keymap "w" #'goedev-expand-region))))

;; INTERNAL PACKAGES
(use-package emacs
  :hook ((before-save . (lambda ()
                          ;; Trailing spaces have a meaning in Markdown and patches.
                          (when (derived-mode-p 'prog-mode)
                            (delete-trailing-whitespace))))
         (text-mode   . visual-line-mode)
         (prog-mode   . hs-minor-mode))
  :bind (("C-c SPC"   . comment-line)
         ("C-c o"     . maximize-window)
         ("C-c w"     . goedev-expand-region)
         ("C-x O"     . previous-window-any-frame)
         ("C-x C-b"   . ibuffer)
         ("C-z"       . undo-only))
  :custom
  (completions-detailed t)
  (completion-styles    '(basic flex)))

(use-package eglot
  :bind (("C-c l l" . eglot)
         ("C-c l a" . eglot-code-actions)
         ("C-c l r" . eglot-rename)
         ("C-c l f" . eglot-format)))

;; The global limit of 3 lines would hide most of the candidates.
(use-package icomplete
  :init (fido-vertical-mode)
  :hook (icomplete-minibuffer-setup . (lambda () (setq-local max-mini-window-height 11))))

(use-package savehist
  :init (savehist-mode))

(use-package markdown-ts-mode
  :mode "\\.md\\'")

(use-package org
  :hook (org-mode . org-indent-mode))

(use-package treesit
  :custom
  (treesit-auto-install-grammar 'ask)
  (treesit-enabled-modes        t))

(use-package which-func
  :custom (which-func-display 'header)
  :preface
  (defun goedev-which-func ()
    "Return a nested breadcrumb at point for Org and tree-sitter modes."
    (let ((parts
           (cond
            ((derived-mode-p 'org-mode)
             (ignore-errors (org-get-outline-path t)))
            ((treesit-parser-list)
             (let ((node (treesit-node-at (point) (when (treesit-parser-list nil 'markdown) 'markdown)))
                   acc)
               (while node
                 (when-let* ((name (or (treesit-defun-name node)
                                       (and (equal (treesit-node-type node) "section")
                                            (when-let* ((h (treesit-node-child node 0))
                                                        (c (treesit-node-child-by-field-name h "heading_content")))
                                              (string-trim (treesit-node-text c t)))))))
                   (unless (string-empty-p name)
                     (push name acc)))
                 (setq node (treesit-node-parent node)))
               acc)))))
      (when parts (string-join parts " > "))))
  :config
  (add-hook 'which-func-functions #'goedev-which-func)
  (which-function-mode))

(use-package which-key
  :config (which-key-mode))

;; EXTERNAL PACKAGES
(require 'package)
;; The low priority keeps the other packages on GNU ELPA.
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archive-priorities '("melpa" . -1))

(use-package consult
  :ensure t
  :bind (("C-x b"   . consult-buffer)
         ("C-x p b" . consult-project-buffer)
         ("M-g f"   . consult-flymake)
         ("M-g g"   . consult-goto-line)
         ("M-s d"   . consult-find)
         ("M-g i"   . consult-imenu)
         ("M-g I"   . consult-imenu-multi)
         ("M-s s"   . consult-line)
         ("M-s S"   . consult-line-multi)
         ("M-s r"   . consult-git-grep)
         ("M-y"     . consult-yank-pop))
  :custom (consult-find-args "find . -not ( -wholename */.* -prune -o -name node_modules -prune )")
  ;; Search new files too, before they are added to git.
  :config (setq consult-git-grep-args (concat consult-git-grep-args " --untracked")))

(use-package magit
  :ensure t
  :defer t
  ;; Not :hook, which would load magit on the first save.
  :config (add-hook 'after-save-hook #'magit-after-save-refresh-status))

;; Remote files: /rpc:host:/path
(use-package tramp-rpc
  :ensure t
  :after tramp
  ;; Windows OpenSSH cannot share connections.
  :custom (tramp-rpc-use-controlmaster (not (eq system-type 'windows-nt))))

;; Coding agents run in Herdr Core (hc), so they survive an Emacs restart.
(use-package ghostel
  :ensure t
  :defer t
  ;; Paste an image from the clipboard.
  :bind (:map ghostel-mode-map ("C-c C-v" . yank-media)))

(use-package herdrel
  :vc (:url "https://github.com/ChyuWei/herdrel.git" :rev "v0.2.2")
  :custom
  ;; Let only these agents write to the clipboard.
  (herdrel-vt-osc52-agents '("claude-code" "antigravity"))
  ;; The default columns and the session title.
  (herdrel-agents-columns
   '(pin program group name (title 10 50) cwd-name address status-duration status))
  :bind-keymap ("C-c h" . herdrel-command-map))

;; Settings saved by M-x customize.
(load custom-file t)

;;; init.el ends here
