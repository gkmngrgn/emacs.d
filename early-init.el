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
      xterm-tmux-extra-capabilities   '(setSelection getSelection)
      xterm-screen-extra-capabilities '(setSelection getSelection)
      max-mini-window-height          3
      warning-minimum-level           :error

      ;; MODE LINE
      column-number-mode              t
      mode-line-collapse-minor-modes  t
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
      default-directory              "~/"
      create-lockfiles               nil
      custom-file                    (expand-file-name "custom.el" user-emacs-directory))

;; Emacs does not create the auto-save directory itself.
(make-directory (expand-file-name "backups/" user-emacs-directory) t)

;; Show the size of the selection in the mode line.
(add-to-list 'mode-line-misc-info
             '(:eval (when (use-region-p)
                       (format " %dL %dC"
                               (count-lines (region-beginning) (region-end))
                               (- (region-end) (region-beginning)))))
             t)

;; WSL has no OSC 52 paste, read the Windows clipboard directly.
(when (and (not (display-graphic-p))
           (eq system-type 'gnu/linux)
           (file-exists-p "/proc/version")
           (string-match "Microsoft"
                         (with-temp-buffer
                           (insert-file-contents "/proc/version")
                           (buffer-string))))
  (setq interprogram-paste-function
        (lambda ()
          (shell-command-to-string
           "powershell.exe -NoProfile -Command 'Get-Clipboard'"))))

;;; early-init.el ends here
