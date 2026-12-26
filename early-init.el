;;; early-init.el --- GOEDEV personal emacs configuration file  -*- lexical-binding: t -*-

;; Copyright (c) 2010 Gökmen Görgen
;;
;; Author: Gökmen Görgen <gkmngrgn@gmail.com>
;; URL: https://github.com/gkmngrgn/emacs.d/

;;; Commentary:

;; Take a look at README.md file for more information.

;;; Code:

(set-language-environment "UTF-8")

;; INTERFACE
(global-auto-revert-mode)
(menu-bar-mode           0)
(electric-pair-mode      1)
(delete-selection-mode   1)
(temp-buffer-resize-mode t)
(xterm-mouse-mode        1)

;; CUSTOMISATIONS
(setq-default truncate-lines   t
              indent-tabs-mode nil)

(setq ring-bell-function              'ignore
      inhibit-splash-screen           t
      initial-scratch-message         nil
      select-enable-primary           t
      tty-select-active-regions       t
      xterm-extra-capabilities        '(setSelection getSelection)
      max-mini-window-height          3
      warning-minimum-level           :error

      ;; MODE LINE
      column-number-mode              t
      mode-line-collapse-minor-modes  '(not flymake-mode defining-kbd-macro)
      mode-line-collapse-minor-modes-to ""
      mode-line-modes-delimiters      '("" . "")
      vc-display-status               'no-backend
      isearch-lazy-count              t

      ;; SCROLLING
      scroll-conservatively           100000
      scroll-preserve-screen-position 1
      auto-window-vscroll             nil

      ;; EDIT MODE
      require-final-newline           t

      ;; PERFORMANCE
      gc-cons-threshold               100000000
      read-process-output-max         (* 1024 1024)  ;; 1mb

      ;; BACKUP
      backup-directory-alist         `((".*" . ,(expand-file-name "backups/" user-emacs-directory)))
      auto-save-file-name-transforms `((".*" ,(expand-file-name "backups/" user-emacs-directory) t))
      create-lockfiles               nil
      custom-file                    (expand-file-name "custom.el" user-emacs-directory))

;; Emacs does not create the auto-save directory itself.
(make-directory (expand-file-name "backups/" user-emacs-directory) t)

;; A terminal fills the mode line with dashes: let its background do that.
;; Mark only modified or read-only buffers, in color.
(setq-default mode-line-front-space " "
              mode-line-end-spaces  ""
              mode-line-remote      '(:eval (when (file-remote-p default-directory) "@ "))
              mode-line-frame-identification ""
              mode-line-buffer-identification (propertized-buffer-identification "%b")
              ;; Name the encoding (UTF-8), and the line ending only if it is not LF.
              mode-line-mule-info
              '((current-input-method ("" current-input-method-title " "))
                (:eval (let ((cs buffer-file-coding-system))
                         (concat (upcase (symbol-name (or (coding-system-get cs :mime-charset)
                                                          (coding-system-base cs))))
                                 (pcase (coding-system-eol-type cs) (1 " CRLF") (2 " CR"))
                                 " "))))
              mode-line-modified    '(:eval (cond (buffer-read-only    (propertize "RO " 'face 'warning))
                                                  ((buffer-modified-p) (propertize "* "  'face 'error)))))

;; Left: buffer, position, selection size, project.
;; Right: misc info, encoding, major mode (no parens/minor modes), git branch.
(setq-default mode-line-format
              '("%e"
                mode-line-front-space
                mode-line-client
                mode-line-modified
                mode-line-remote
                mode-line-window-dedicated
                mode-line-buffer-identification
                "  "
                mode-line-position
                (:eval (when (use-region-p)
                         (format " %dL %dC"
                                 (count-lines (region-beginning) (region-end))
                                 (- (region-end) (region-beginning)))))
                (project-mode-line project-mode-line-format)
                mode-line-format-right-align
                mode-line-misc-info
                mode-line-mule-info
                " "
                mode-line-modes
                (:eval (when vc-mode
                         (let ((branch (string-trim (replace-regexp-in-string "\\` ?[-:!@?]" "" vc-mode))))
                           (unless (string-empty-p branch)
                             (concat " " (truncate-string-to-width branch 20 nil nil "…") " ")))))
                mode-line-end-spaces))

;;; early-init.el ends here
