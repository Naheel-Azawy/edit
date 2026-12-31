;;; config-emacs.el --- Personal config file  -*- lexical-binding: t; -*-

;;; Commentary:

;; Copyright 2020-present Naheel Azawy.  All rights reserved.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;; Author: Naheel Azawy
;; Version: 2.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: init
;; URL: https://github.com/Naheel-Azawy/naheel-dotfiles
;;
;; This file is not part of GNU Emacs.
;;
;; Environment variables:
;;   TINY=t                 skip the heavy packages
;;   FONT, FONT_SIZE_NUM    font for graphical frames
;;   ORG_TODO               org agenda file
;;   TERMINAL               terminal used by `run-program-term'

;;; Code:

;; the `edit' wrapper needs this to interrupt a starting daemon
(when (daemonp)
  (message "edit-pid: %d" (emacs-pid)))

;; ---- TINY ----
;; option for tiny installations
(defvar my/tiny (equal (getenv "TINY") "t")
  "Non-nil means skip the heavy packages.")

;; ---- PERFORMANCE ----
;; No garbage collection while starting.  Afterwards collect rarely while
;; working, and when idle, where the pause is not noticeable.
(setq gc-cons-threshold most-positive-fixnum)
(defun my/gc-setup ()
  "Set the garbage collection settings for normal use."
  (setq gc-cons-threshold (if my/tiny 16000000 100000000)))
(add-hook 'emacs-startup-hook #'my/gc-setup 90)
(run-with-idle-timer 10 t #'garbage-collect)

(setq read-process-output-max (* 1024 1024))      ; faster language servers
(setq redisplay-skip-fontification-on-input t)    ; typing before coloring
(setq fast-but-imprecise-scrolling t)
(setq auto-window-vscroll nil)
(setq load-prefer-newer t)

;; ---- WARNINGS ----
;; Warnings go to the *Warnings* buffer without popping up a window.  Errors
;; still pop up, except those of the compilers and the package installer:
;; run `my/report-missing-packages' for the latter.
(require 'warnings)
(setq warning-minimum-level :error)
(setq warning-suppress-types
      '((bytecomp) (comp) (native-compiler) (package) (use-package)))
(add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie))
(setq native-comp-async-report-warnings-errors 'silent)
(setq ad-redefinition-action 'accept)

;; ---- QUIET ----
(setq inhibit-startup-screen t)
(advice-add 'display-startup-echo-area-message :override #'ignore)
(setq server-client-instructions nil)
(setq ring-bell-function #'ignore)
(setq vc-follow-symlinks t)             ; do not ask about symlinked dotfiles

;; ---- CUSTOM VARS ----
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file 'noerror 'nomessage)

;; ---- SET SHELL ----
(let ((sh (or (executable-find "dash")
              (executable-find "sh"))))
  (setq shell-file-name sh)
  (setq explicit-shell-file-name sh))

;; ---- MELPA and USE_PACKAGE ----
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Emacs already activates the packages before loading init.el
(unless (bound-and-true-p package--activated)
  (package-initialize))

(require 'cl-lib)
(defvar my/config-file (or load-file-name buffer-file-name)
  "This file.")
(defvar my/missing-packages nil
  "Packages that could not be installed in this session.")
(defvar my/package-refreshed nil
  "Non-nil when the package lists were refreshed in this session.")
(defvar my/package-failures 0
  "Number of consecutive failures.  Give up on the network after a few.")

(defun my/package-lists-old-p ()
  "Non-nil if a package list was never downloaded, or not since a day."
  (seq-some (lambda (archive)
              (let ((time (file-attribute-modification-time
                           (file-attributes
                            (expand-file-name
                             (concat "archives/" (car archive)
                                     "/archive-contents")
                             package-user-dir)))))
                (or (null time)
                    (time-less-p (time-add time 86400) nil))))
            package-archives))

;; The `edit' wrapper prints the lines that start with "edit: "
(defvar my/package-total nil
  "Number of packages to install in this session.")
(defvar my/package-count 0
  "Number of packages processed so far, out of `my/package-total'.")

(defun my/packages-to-install ()
  "List the packages declared in this file that are not installed."
  (let (packages)
    (cl-labels
        ((walk (form)
           (cond
            ((not (proper-list-p form)) nil)
            ((and my/tiny (equal (take 2 form) '(unless my/tiny))) nil)
            ((eq (car form) 'use-package)
             (let* ((ensure (plist-member (cddr form) :ensure))
                    (package (if ensure (cadr ensure) (cadr form))))
               (when (and package (not (package-installed-p package)))
                 (push package packages))))
            (t (mapc #'walk form)))))
      (with-temp-buffer
        (insert-file-contents my/config-file)
        (condition-case nil
            (while t (walk (read (current-buffer))))
          (end-of-file nil))))
    (delete-dups packages)))

(defun my/package-install (package)
  "Install PACKAGE if needed.  Return non-nil if it is available.
Never signal an error, so Emacs starts normally without a network."
  (or (package-installed-p package)
      (condition-case err
          (when (< my/package-failures 3)
            ;; refresh once, and only when something has to be installed
            (unless my/package-refreshed
              (setq my/package-refreshed t)
              (setq my/package-total (length (my/packages-to-install)))
              (when (my/package-lists-old-p)
                (message "edit: Downloading the package lists")
                (package-refresh-contents))
              (unless package-archive-contents
                (package-read-all-archive-contents)))
            (setq my/package-count (1+ my/package-count))
            (when (assq package package-archive-contents)
              (message "edit: [%d/%d] Installing %s"
                       my/package-count my/package-total package)
              (package-install package)
              (setq my/package-failures 0)
              (package-installed-p package)))
        (error
         (setq my/package-failures (1+ my/package-failures))
         (message "edit: Could not install %s: %s"
                  package (error-message-string err))
         nil))))

(defun my/use-package-ensure (name args _state &optional _no-refresh)
  "Install what the `:ensure' ARGS of the package NAME ask for."
  (dolist (arg args)
    (let ((package (if (eq arg t) name (if (consp arg) (car arg) arg))))
      (when package
        (unless (my/package-install package)
          (add-to-list 'my/missing-packages name))))))

(defun my/report-missing-packages ()
  "Show the packages that could not be installed."
  (interactive)
  (if my/missing-packages
      (message "Missing packages, restart to retry: %s"
               (mapconcat #'symbol-name (reverse my/missing-packages) " "))
    (message "All packages are installed")))

(unless (my/package-install 'use-package)
  (error "Emacs 29.1 or newer is required"))
(require 'use-package)
(require 'use-package-ensure)
(setq use-package-always-ensure t)
(setq use-package-ensure-function #'my/use-package-ensure)
;; Skip the whole declaration of a missing package.  Otherwise its keys and
;; hooks would signal errors later.
(add-to-list 'use-package-defaults
             '(:when (lambda (name _args)
                       `(not (memq ',name my/missing-packages)))
                     t))

;; ---- SCRATCH ----
(setq initial-major-mode 'fundamental-mode)
(setq initial-scratch-message nil)

;; ---- KEYS ----
(global-set-key (kbd "C-x <up>")    #'windmove-up)
(global-set-key (kbd "C-x <down>")  #'windmove-down)
(global-set-key (kbd "C-x <right>") #'windmove-right)
(global-set-key (kbd "C-x <left>")  #'windmove-left)
;; because no one knows how to use emacs...
(cua-mode 1)
(setq cua-keep-region-after-copy t)
(global-set-key (kbd "C-a") #'mark-whole-buffer)
(global-set-key (kbd "C-f") #'isearch-forward-regexp)
(global-set-key (kbd "C-M-f") #'isearch-forward)
(define-key isearch-mode-map (kbd "C-f") #'isearch-repeat-forward)
(define-key isearch-mode-map (kbd "C-v") #'isearch-yank-kill)
(global-set-key (kbd "C-s") #'save-buffer)
(global-set-key (kbd "C-q") #'save-buffers-kill-terminal)

;; Emacs 31 highlights the text that replaced a selection until the cursor
;; leaves it, which looks like a mistake after a paste.  Hide only the
;; highlight: M-v still repeats the replacement on the next match.
(with-eval-after-load 'delsel
  (when (facep 'delete-selection-replacement)
    (face-spec-set 'delete-selection-replacement '((t))
                   'face-defface-spec)))

;; undo and redo, built-in unless undo-tree is available
(defun my/bind-undo (undo redo)
  "Bind the UNDO and REDO commands."
  (dolist (key '("C-z" "C-ئ"))
    (global-set-key (kbd key) undo))
  (dolist (key '("M-z" "C-y" "M-ئ" "C-غ"))
    (global-set-key (kbd key) redo)))
(my/bind-undo #'undo-only #'undo-redo)
(use-package undo-tree
  :init
  (let ((dir (expand-file-name "undo" user-emacs-directory)))
    (make-directory dir t)
    (setq undo-tree-history-directory-alist `(("." . ,dir))))
  :config
  (global-undo-tree-mode)
  (my/bind-undo #'undo-tree-undo #'undo-tree-redo)
  ;; no "Wrote ..." message after every save
  (advice-add 'undo-tree-save-history :around
              (lambda (fn &rest args)
                (let ((inhibit-message t))
                  (apply fn args)))))

;; zoom
(global-set-key (kbd "C-S-<prior>") #'text-scale-increase)
(global-set-key (kbd "C-S-<next>")  #'text-scale-decrease)

;; arabic, same physical keys as above (undo and redo are bound there)
(global-set-key (kbd "C-ش") #'mark-whole-buffer)          ; a
(global-set-key (kbd "C-ب") #'isearch-forward-regexp)     ; f
(global-set-key (kbd "C-M-ب") #'isearch-forward)
(define-key isearch-mode-map (kbd "C-ب") #'isearch-repeat-forward)
(define-key isearch-mode-map (kbd "C-ر") #'isearch-yank-kill)
(global-set-key (kbd "C-س") #'save-buffer)                ; s
(global-set-key (kbd "C-ض") #'save-buffers-kill-terminal) ; q
(global-set-key (kbd "C-ء") #'kill-region)                ; x
(global-set-key (kbd "C-ؤ") #'kill-ring-save)             ; c
(global-set-key (kbd "C-ر") #'yank)                       ; v

(with-eval-after-load 'org
  (defvar org-mode-map)
  (define-key org-mode-map (kbd "C-a") #'mark-whole-buffer)
  (define-key org-mode-map (kbd "C-ش") #'mark-whole-buffer))

;; ---- VISUALS ----
(menu-bar-mode -1)
;; these two do not exist in terminal-only builds
(when (fboundp 'tool-bar-mode)   (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(show-paren-mode)
(global-hl-line-mode 1)
(xterm-mouse-mode)
(global-set-key (kbd "<mouse-4>") #'scroll-down-line)
(global-set-key (kbd "<mouse-5>") #'scroll-up-line)
(setq-default tab-width 4)
;; only where text is edited, not in menus, popups, and terminals
(defun my/show-trailing-whitespace ()
  "Show the trailing whitespace in this buffer."
  (setq show-trailing-whitespace t))
(dolist (hook '(prog-mode-hook text-mode-hook conf-mode-hook))
  (add-hook hook #'my/show-trailing-whitespace))

;; ---- THEME ----
(load-theme 'tsdh-dark t)
(set-face-background 'hl-line "#111")
(set-face-foreground 'highlight 'unspecified)
(set-face-attribute 'region nil :background "#333")
(add-to-list 'default-frame-alist '(background-color . "black"))

;; ---- FRAMES: BACKGROUND and FONT ----
(defun my/frame-env (name &optional frame)
  "Value of the environment variable NAME for FRAME, or nil if empty.
Prefer the environment of the client over that of the daemon."
  (let ((value (or (getenv name (or frame (selected-frame)))
                   (getenv name))))
    (and value (not (string-empty-p value)) value)))

(defun my/setup-frame (&optional frame)
  "Set the background and the font of FRAME.
Terminals keep their own background."
  (let ((frame (or frame (selected-frame))))
    (if (not (display-graphic-p frame))
        (set-face-background 'default "unspecified-bg" frame)
      (set-face-background 'default "#000000" frame)
      (let ((font (my/frame-env "FONT" frame))
            (size (my/frame-env "FONT_SIZE_NUM" frame)))
        (when font
          (condition-case err
              (dolist (face '(default mode-line))
                (set-face-attribute face frame :font
                                    (if size (concat font " " size) font)))
            (error (message "Font not applied: %s"
                            (error-message-string err)))))))))
;; Once per frame.  Doing it on every window change is slow, and resets zoom.
(add-hook 'after-make-frame-functions #'my/setup-frame)
(unless (daemonp) (my/setup-frame))
;;(set-fontset-font t 'arabic (font-spec :family "Kawkab Mono" :size 20))

;; ---- TITLE ----
(setq-default frame-title-format '("%b - emacs"))
(defvar my/title-timer nil
  "Pending call to `my/update-terminal-title'.")
(defun my/schedule-terminal-title (&rest _)
  "Update the title soon, once for a series of buffer changes."
  (unless (memq my/title-timer timer-list)
    (setq my/title-timer
          (run-with-timer 0.1 nil #'my/update-terminal-title))))
(defun my/update-terminal-title ()
  "Set the title of the terminal and of the tmux window."
  (let* ((frame (selected-frame))
         (buffer (window-buffer (frame-selected-window frame))))
    (when (and (tty-type frame)
               (not (minibufferp buffer)))
      (let ((title (concat (replace-regexp-in-string
                            "[[:cntrl:]]" "?" (buffer-name buffer))
                           " - emacs")))
        (unless (equal title (frame-parameter frame 'my/title))
          (set-frame-parameter frame 'my/title title)
          ;; xterm
          (send-string-to-terminal (concat "\033]2;" title "\007") frame)
          ;; tmux.  Never go through a shell: the title contains a file name.
          ;; tmux itself runs "#(command)" in names, hence the "##".
          (let ((tmux (my/frame-env "TMUX" frame))
                (pane (my/frame-env "TMUX_PANE" frame)))
            (when (and tmux pane (executable-find "tmux"))
              (let ((process-environment
                     (cons (concat "TMUX=" tmux) process-environment))
                    (default-directory temporary-file-directory))
                (call-process "tmux" nil 0 nil "rename-window" "-t" pane "--"
                              (string-replace "#" "##" title))))))))))
(add-hook 'window-buffer-change-functions    #'my/schedule-terminal-title)
(add-hook 'window-selection-change-functions #'my/schedule-terminal-title)

;; ---- MODELINE ----
(set-face-attribute 'mode-line nil
                    :background "#222222"
                    :box '(:line-width 1 :color "#222222"))
(setq-default mode-line-format
      `(
        " "
        mode-line-mule-info
        mode-line-modified
        ;; mode-line-frame-identification
        "   "
        mode-line-buffer-identification
        "   "
        mode-line-position
        " "
        (vc-mode vc-mode)
        "   "
        ;; mode-line-modes
        (:propertize ("" mode-name)
                     help-echo "Major mode\n\
mouse-1: Display major mode menu\n\
mouse-2: Show help for major mode\n\
mouse-3: Toggle minor modes"
                     mouse-face mode-line-highlight
                     local-map ,mode-line-major-mode-keymap)
        (which-function-mode ("" which-func-format "--"))
        (global-mode-string ("--" global-mode-string))
        " "
        ;; "-%-"
        ))
(column-number-mode)

;; ---- SCROLL ----
(setq scroll-step 1
      scroll-conservatively 10000
      scroll-margin 0)
(pixel-scroll-precision-mode)

;; ---- WINDOW SPLIT TOGGLE ----
;; https://stackoverflow.com/a/33456622/3825872
(defun toggle-window-split ()
  "Toggle between a horizontal and a vertical split of two windows."
  (interactive)
  (if (= (count-windows) 2)
      (let* ((this-win-buffer (window-buffer))
             (next-win-buffer (window-buffer (next-window)))
             (this-win-edges (window-edges (selected-window)))
             (next-win-edges (window-edges (next-window)))
             (this-win-2nd (not (and (<= (car this-win-edges)
                                         (car next-win-edges))
                                     (<= (cadr this-win-edges)
                                         (cadr next-win-edges)))))
             (splitter
              (if (= (car this-win-edges)
                     (car (window-edges (next-window))))
                  'split-window-horizontally
                'split-window-vertically)))
        (delete-other-windows)
        (let ((first-win (selected-window)))
          (funcall splitter)
          (if this-win-2nd (other-window 1))
          (set-window-buffer (selected-window) this-win-buffer)
          (set-window-buffer (next-window) next-win-buffer)
          (select-window first-win)
          (if this-win-2nd (other-window 1))))))
(global-set-key (kbd "C-x |") #'toggle-window-split)

;; ---- SPACES ----
(setq-default indent-tabs-mode nil)
(defvar c-basic-offset)
(defun infer-indentation-style ()
  "Use tabs if the file uses tabs, and spaces if it uses spaces.
If neither, keep the current `indent-tabs-mode'.
https://www.emacswiki.org/emacs/NoTabs"
  (interactive)
  (let ((space-count (how-many "^  " (point-min) (point-max)))
        (tab-count (how-many "^\t" (point-min) (point-max))))
    (if (> space-count tab-count) (setq indent-tabs-mode nil))
    (if (> tab-count space-count) (setq indent-tabs-mode t)))
  (setq-local c-basic-offset tab-width))

(defun tabs-indentation-style ()
  "Use tabs only."
  (interactive)
  (setq indent-tabs-mode t)
  (setq-local c-basic-offset tab-width))

;; ---- FILE COMMANDS ----
(defun my/buffer-file ()
  "File of the current buffer, or an explanation if there is none."
  (or buffer-file-name
      (user-error "This buffer is not visiting a file")))

;; ---- ROOT ----
(defun sudo-reopen ()
  "Edit currently visited file as root."
  (interactive)
  (find-file (concat "/sudo::" (my/buffer-file))))

;; ---- GIT ----
(use-package git-gutter
  :if (executable-find "git")
  :config (global-git-gutter-mode 1))

(unless my/tiny
  ;; ---- LSP ----
  ;; Installed here and loaded by M-x lsp, which also loads lsp-ui, lsp-java,
  ;; and lsp-dart when needed.
  (use-package lsp-mode
    :defer t
    :init
    (setq lsp-completion-provider :capf)
    (setq lsp-idle-delay 0.500)
    (setq lsp-log-io nil)
    ;; (setq lsp-enable-links nil)
    ;; (setq lsp-signature-render-documentation nil)
    ;; (setq lsp-headerline-breadcrumb-enable nil)
    ;; (setq lsp-ui-doc-enable nil)
    ;; (setq lsp-completion-enable-additional-text-edit nil)
    )
  (use-package lsp-ui   :defer t)
  (use-package lsp-java :defer t)
  (use-package lsp-dart :defer t)

  ;; ---- WEB ----
  (use-package web-mode
    :mode "\\.html?\\'"
    :init
    (setq web-mode-engines-alist '(("django" . "\\.html\\'")))
    (setq web-mode-enable-auto-closing t)
    (setq web-mode-enable-auto-quoting t)
    (setq web-mode-enable-current-element-highlight t)
    (setq web-mode-enable-current-column-highlight t))
  (use-package web-beautify :defer t)

  ;; ---- OTHER LANGS ----
  ;; `:defer t' loads each of these when a matching file is opened
  (use-package php-mode        :defer t)
  (use-package lua-mode        :defer t)
  (use-package basic-mode      :defer t)
  (use-package vala-mode       :defer t)
  (use-package dart-mode       :defer t)
  (use-package go-mode         :defer t)
  (use-package rust-mode       :defer t)
  (use-package zig-mode        :defer t)
  (use-package typescript-mode :defer t)
  (use-package julia-mode      :defer t)
  (use-package kotlin-mode     :defer t)
  (use-package gnuplot-mode    :defer t)
  (use-package sparql-mode     :mode ("\\.rpg\\'" "\\.rq\\'" "\\.sparql\\'"))
  ;; (use-package ttl-mode :mode "\\.ttl\\'")
  (use-package protobuf-mode   :defer t)
  (use-package yaml-mode       :defer t)
  (use-package glsl-mode       :defer t)
  (use-package haxe-mode       :defer t)
  (use-package solidity-mode   :defer t)
  (use-package dockerfile-mode :defer t)
  (use-package fish-mode       :defer t)
  (use-package elvish-mode     :defer t)
  (use-package xonsh-mode      :defer t)
  (use-package cmake-mode      :defer t)
  (use-package ein             :defer t)
  (use-package ess             :defer t)

  (setq-default c-basic-offset 4)
  (defun my/c-setup ()
    "Do not indent inside extern \"C\" blocks."
    (c-set-offset 'inextern-lang 0))
  (add-hook 'c-mode-common-hook #'my/c-setup)

  (defun insert-c-header-guard ()
    "Wrap the buffer in a header guard named after the file."
    (interactive)
    (let ((upper-name
           (replace-regexp-in-string
            "[^A-Z0-9_]" "_"
            (upcase (file-name-base (my/buffer-file))))))
      (save-excursion
        (goto-char (point-min))
        (insert "#ifndef " upper-name "_H_\n")
        (insert "#define " upper-name "_H_\n\n")
        (goto-char (point-max))
        (insert "\n#endif // " upper-name "_H_\n"))))

  (defun insert-c-if-cpp ()
    "Wrap the buffer in an extern \"C\" block for C++."
    (interactive)
    (save-excursion
      (goto-char (point-min))
      (insert "#ifdef __cplusplus\nextern \"C\"\n{\n#endif\n\n")
      (goto-char (point-max))
      (insert "\n#ifdef __cplusplus\n}\n#endif\n")))

  (use-package clang-format :defer t)

  (use-package js2-mode
    :defer t
    :custom-face
    (js2-external-variable ((t (:foreground "gray50")))))

  (use-package rjsx-mode
    :mode ("\\.js\\'" "\\.mjs\\'" "\\.jsx\\'"))

  (use-package octave
    :ensure nil
    :mode ("\\.m\\'" . octave-mode))

  (use-package python
    :ensure nil
    :mode ("\\.pyx\\'" . python-mode)
    :init
    (setq python-indent-guess-indent-offset-verbose nil)
    :bind
    (:map python-mode-map
          ("M-<left>"  . python-indent-shift-left)
          ("M-<right>" . python-indent-shift-right)))

  ;; https://emacs.stackexchange.com/a/58341
  (add-to-list 'display-buffer-alist
               '("\\`\\*Async Shell Command\\*" display-buffer-no-window
                 (allow-no-window . t)))
  (defun scad-gui ()
    "Open the current file in OpenSCAD."
    (interactive)
    (async-shell-command
     (concat "openscad " (shell-quote-argument (my/buffer-file)))))
  ;; (use-package scad-mode) ;; :bind ("C-x C-e" . scad-gui))
  ;; (use-package scad-preview
  ;;   :custom
  ;;   (scad-preview-colorscheme "Starnight")
  ;;   (scad-preview-image-size '(900 . 900))
  ;;   (scad-preview-window-size 80)) ;; TODO: fix

  ;; ---- ARDUINO ----
  (defun my/arduino-mode ()
    "C++ without flycheck, which does not know the Arduino headers."
    (c++-mode)
    (when (fboundp 'flycheck-mode)
      (flycheck-mode -1)))
  (add-to-list 'auto-mode-alist '("\\.ino\\'" . my/arduino-mode))

  ;; ---- SVG and XSD ----
  (add-to-list 'auto-mode-alist '("\\.svg\\'" . xml-mode))
  (add-to-list 'auto-mode-alist '("\\.xsd\\'" . xml-mode))

  ;; ---- PLATFORMIO ----
  ;; (use-package ccls)
  ;; (use-package platformio-mode)
  ;; (add-hook 'c++-mode-hook (lambda ()
  ;;                            (lsp-deferred)
  ;;                            (platformio-conditionally-enable)))

  ;; ---- CSV ----
  (use-package csv-mode
    :hook
    (csv-mode . csv-align-mode))

  ;; --- MORE SYNTAX HIGHLIGHT ----
  (dolist (mode-iter
           '(c-mode c++-mode java-mode
                    js-mode js2-mode rjsx-mode
                    octave-mode python-mode scad-mode glsl-mode
                    rust-mode go-mode vala-mode vlang-mode))
    (font-lock-add-keywords
     mode-iter
     '(
       ;; numbers
       ("\\_<[0-9.]+\\_>"        . font-lock-constant-face)
       ("\\_<0x[0-9a-fA-F]+\\_>" . font-lock-constant-face)
       ("\\_<0o[0-7]+\\_>"       . font-lock-constant-face)
       ("\\_<0b[01]+\\_>"        . font-lock-constant-face)

       ;; functions
       ;; ("\\([_a-zA-Z][_a-zA-Z0-9]*\\)[\t\s]*(" 1 font-lock-function-name-face)
       ))))

;; ---- RUN ----
(defun run-program ()
  "Execute a source file."
  (interactive)
  (shell-command (concat "rn " (shell-quote-argument (my/buffer-file)))))
(global-set-key [C-f5] #'run-program)
(defun run-program-term ()
  "Execute a source file in a new terminal."
  (interactive)
  (let ((terminal (or (my/frame-env "TERMINAL")
                      (user-error "The variable TERMINAL is not set")))
        (cmd (concat "rn " (shell-quote-argument (my/buffer-file))
                     "; echo press return to exit; read foo")))
    ;; TERMINAL may contain arguments, so it is not quoted
    (call-process-shell-command
     (concat terminal " -e " (shell-quote-argument cmd)) nil 0)))
(global-set-key [C-f6] #'run-program-term)

;; ---- TOYS ----
(use-package iedit :bind ("C-x e" . iedit-mode))
(use-package anzu :config (global-anzu-mode +1))
(use-package adaptive-wrap :defer t)
(global-so-long-mode 1)
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(use-package titlecase :defer t)
(unless my/tiny
  (use-package flycheck
    :init
    (setq flycheck-emacs-lisp-load-path 'inherit)
    :config
    (global-flycheck-mode))
  (use-package rainbow-mode :defer t)
  (use-package dumb-jump
    :defer t
    :init
    (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
    (global-set-key (kbd "C-j") #'xref-find-definitions)
    (global-set-key (kbd "M-j") #'xref-go-back))
  (use-package writeroom-mode
    :defer t
    :custom
    (writeroom-fullscreen-effect 'maximized)
    (writeroom-width 0.6)
    (writeroom-bottom-divider-width 0)
    (writeroom-extra-line-spacing nil)
    (writeroom-fringes-outside-margins nil))
  (use-package which-key :config (which-key-mode))
  (use-package visual-regexp :defer t)
  (use-package visual-regexp-steroids :defer t)
  (use-package academic-phrases :defer t))

(defun now ()
  "Insert string for today's date and time."
  (interactive)
  (insert (format-time-string "<%Y-%m-%d %H:%M>")))

(defun today ()
  "Insert string for today's date."
  (interactive)
  (insert (format-time-string "<%Y-%m-%d>")))

;; ---- MULTIPLE CURSERS ----
(use-package multiple-cursors
  :bind ("C-]" . mc/mark-next-like-this)
  :custom-face
  ;; the second one is for when the cursor is a bar
  (mc/cursor-face     ((t (:background "#ffaf00" :foreground "black"
                          :inverse-video nil))))
  (mc/cursor-bar-face ((t (:background "#ffaf00" :height 1)))))

;; By default, every command that is new to multiple-cursors asks "Do ... for
;; all cursors?".  Instead, run it for all cursors, except for commands that
;; work on the whole buffer, on windows, or on files.
(defvar my/mc-once-regexp
  (concat
   "\\`\\(?:"
   (regexp-opt
    '("helm" "isearch" "anzu" "vr/" "iedit" "query-replace" "replace-"
      "xref-" "undo" "mouse-" "scroll-" "pixel-scroll" "recenter" "text-scale"
      "windmove" "other-" "split-" "delete-window" "delete-other" "delete-frame"
      "find-" "save-" "write-" "revert-" "sudo-" "switch-" "next-buffer"
      "previous-buffer" "kill-buffer" "kill-current-buffer" "kill-emacs"
      "suspend" "mark-whole-buffer" "beginning-of-buffer" "end-of-buffer"
      "run-program" "scad-" "compile" "recompile" "shell-command"
      "async-shell-command" "eval-" "describe-" "toggle-" "menu-bar" "tmm-"
      "origami" "outline" "flycheck" "flyspell" "git-gutter" "lsp" "magit"
      "org-export" "org-agenda" "TeX-command" "customize" "package-"
      "keyboard-escape-quit" "mc/" "ignore" "infer-" "tabs-indentation-style"
      "insert-c-"
      ;; these only wait for the second key of C-c and C-x.  The actual copy
      ;; and cut come after them, and run for all cursors
      "cua--prefix" "cua-copy-handler" "cua-cut-handler"))
   "\\)\\|-mode\\'")
  "Commands that run only once when there are multiple cursors.")
(defun my/mc-run-for-all-p (command)
  "Non-nil if COMMAND should run for all of the multiple cursors."
  (not (string-match-p my/mc-once-regexp (symbol-name command))))
(with-eval-after-load 'multiple-cursors-core
  (advice-add 'mc/prompt-for-inclusion-in-whitelist
              :override #'my/mc-run-for-all-p)
  (setq mc/always-repeat-command t))

;; ---- ORIGAMI ----
(use-package origami
  :init
  ;; origami needs the old `cl' library.  Load it here to hide the
  ;; "Package cl is deprecated" message.
  (let ((inhibit-message t))
    (require 'cl nil t))
  :config (global-origami-mode)
  :bind ("C-c SPC" . origami-recursively-toggle-node)
  :demand t)

;; ---- DOS EOL ----
(defun remove-dos-eol ()
  "Do not show ^M in files containing mixed UNIX and DOS line endings."
  (interactive)
  (setq buffer-display-table (make-display-table))
  (aset buffer-display-table ?\^M []))

;; ---- ANSI COLORS ----
;; Originally based on https://stackoverflow.com/a/76014429/3825872
(defvar ansi-color-context-region)
(defun my/ansi-color-region (beg end)
  "Color the ANSI codes between BEG and END without changing the text."
  (require 'ansi-color)
  (remove-overlays beg end 'my/ansi t)
  (let ((old (overlays-in beg end))
        (ansi-color-context-region nil))
    (ansi-color-apply-on-region beg end t)
    ;; mark the new overlays, to replace them when the text changes
    (dolist (ov (overlays-in beg end))
      (unless (memq ov old)
        (overlay-put ov 'my/ansi t)
        (overlay-put ov 'evaporate t)))))
(define-minor-mode ansi-color-mode
  "A very primitive minor mode to view log files containing ANSI color codes.
Only the visible parts are processed, and only once."
  :global nil
  :lighter ""
  (if ansi-color-mode
      (jit-lock-register #'my/ansi-color-region)
    (jit-lock-unregister #'my/ansi-color-region)
    (remove-overlays nil nil 'my/ansi t)))
(add-to-list 'auto-mode-alist '("\\.log\\'" . ansi-color-mode))

;; ---- DUPLICATE LINE ----
;; not named `duplicate-line', which is built-in since Emacs 29
(defun my/duplicate-line (arg)
  "Duplicate current line ARG times, leaving point in lower line."
  (interactive "*p")
  (let ((column (current-column))
        (line (buffer-substring (line-beginning-position)
                                (line-end-position))))
    (end-of-line)
    (dotimes (_ arg)
      (insert "\n" line))
    (move-to-column column)))
(global-set-key (kbd "C-c d") #'my/duplicate-line)

;; ---- XCLIP ----
;; without a display the clipboard programs only fail
(use-package xclip
  :if (or (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy"))
          (and (getenv "DISPLAY") (or (executable-find "xclip")
                                      (executable-find "xsel"))))
  :config
  (xclip-mode 1))

;; ---- BACKUP ----
;; backups (file~) and auto-saves (#file#) out of the way
(let ((dir (expand-file-name "~/.cache/emacs-saves/")))
  (with-file-modes #o700
    (make-directory (concat dir "auto/") t))
  (setq backup-directory-alist `(("." . ,dir)))
  (setq auto-save-file-name-transforms `((".*" ,(concat dir "auto/") t))))

;; ---- FIX MINIBUFFER ----
(defun stop-using-minibuffer ()
  "Kill the minibuffer.
https://trey-jackson.blogspot.com/2010/04/emacs-tip-36-abort-minibuffer-when.html"
  (when (and (>= (recursion-depth) 1) (active-minibuffer-window))
    (abort-recursive-edit)))
(add-hook 'mouse-leave-buffer-hook #'stop-using-minibuffer)

;; ---- COMPANY ----
(use-package company
  :config (global-company-mode))

;; ---- HELM ----
(use-package helm
  :demand t
  :config (helm-mode 1)
  :bind
  ("M-x"     . helm-M-x)
  ("C-x r b" . helm-filtered-bookmarks)
  ("C-x C-f" . helm-find-files))

;; ---- SPELLING ----
(defun my/flyspell-maybe ()
  "Enable `flyspell-mode' if a spell checker is installed."
  (when (seq-some #'executable-find '("aspell" "hunspell" "ispell" "enchant-2"))
    (flyspell-mode 1)))
(setq flyspell-issue-message-flag nil)  ; much faster on whole buffers
(unless my/tiny
  (use-package flyspell-correct-helm
    :bind ("C-\\" . flyspell-correct-wrapper)))

;; ---- WRAPPING ----
(defun my/wrap-lines ()
  "Wrap long lines at words, aligned with the start of the line."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (when (fboundp 'adaptive-wrap-prefix-mode)
    (adaptive-wrap-prefix-mode 1)))

;; ---- CALFW ----
(unless my/tiny
  ;; Version 2.0 renamed everything from cfw:* to calfw-*.
  ;; Set both to support both.
  (use-package calfw
    :defer t
    :init
    (pcase-dolist (`(,name . ,char)
                   '((junction         . ?╋)
                     (vertical-line    . ?┃)
                     (horizontal-line  . ?━)
                     (left-junction    . ?┣)
                     (right-junction   . ?┫)
                     (top-junction     . ?┯)
                     (top-left-corner  . ?┏)
                     (top-right-corner . ?┓)))
      (set (intern (format "calfw-fchar-%s" name)) char)
      (set (intern (format "cfw:fchar-%s" name)) char))
    :config
    (dolist (prefix '("calfw-" "cfw:"))
      (let ((day-title (intern (concat prefix "face-day-title")))
            (new (equal prefix "calfw-")))
        (pcase-dolist
            (`(,name . ,attributes)
             `((title        :foreground "#f0dfaf" :weight bold :height 2.0
                             :inherit variable-pitch)
               (header       :foreground "#ffffff" :weight bold)
               (sunday       :foreground "#ffffff" :weight bold)
               (saturday     :foreground "#ffffff" :weight bold)
               (holiday      :foreground "#ffffff" :weight bold
                             :background "grey10")
               (grid         :foreground "DarkGrey")
               (default-content :foreground "#ffffff")
               (periods      :foreground "cyan")
               (day-title    :background "grey10")
               (default-day  :weight bold :inherit ,day-title)
               (annotation   :foreground "#ffffff" :inherit ,day-title)
               (disable      :foreground "DarkGray" :inherit ,day-title)
               (today-title  :background "#5f5f87" :weight bold)
               (today        :background "grey10" :weight bold)
               (select       :background "#2f2f2f")
               (toolbar      :foreground "#000000" :background "#000000")
               (toolbar-button-off :foreground "#555555" :weight bold)
               (toolbar-button-on  :foreground "#ffffff" :weight bold)))
          (let ((face (intern (if new
                                  (format "calfw-%s-face" name)
                                (format "cfw:face-%s" name)))))
            (when (facep face)
              (face-spec-set face `((t ,@attributes)))))))))
  (use-package calfw-org :defer t))

;; ---- LATEX ----
(unless my/tiny
  (use-package tex
    :ensure auctex
    :defer t

    :init
    (setq
     TeX-parse-self t
     reftex-plug-into-AUCTeX t)

    :hook
    (LaTeX-mode . my/wrap-lines)
    (LaTeX-mode . my/flyspell-maybe)
    (LaTeX-mode . LaTeX-math-mode)
    (LaTeX-mode . turn-on-reftex)
    (LaTeX-mode . outline-minor-mode)

    :custom
    (TeX-PDF-mode t)
    (TeX-source-correlate-method 'synctex)
    (TeX-source-correlate-mode t)
    (TeX-source-correlate-start-server t)
    (TeX-command-list
     ;; https://github.com/Naheel-Azawy/latexwrapper
     '(("LaTeX" "latexwrapper -a %s" TeX-run-TeX nil
        (latex-mode doctex-mode)
        :help "Quick LaTeX compile")
       ("View" "%V" TeX-run-discard-or-function t t :help "Run Viewer")))))

;; ---- ORG ----
(setq org-support-shift-select t)
(unless my/tiny
  (use-package org
    :ensure nil
    :defer t
    :init
    (setq
     org-agenda-files (when-let* ((todo (my/frame-env "ORG_TODO")))
                        (list todo))
     org-log-done 'time
     org-image-actual-width 500
     org-export-in-background nil
     org-tags-column 0

     org-latex-pdf-process '("latexwrapper %f")
     org-highlight-latex-and-related '(native)

     org-preview-latex-default-process 'dvipng

     org-todo-keywords '((sequence "TODO" "PROG" "|" "DONE" "CNCL"))
     org-todo-keyword-faces '(("PROG" . "yellow") ("CNCL" . "blue")))

    :hook
    (org-mode . my/wrap-lines)
    (org-mode . my/flyspell-maybe)
    ;;(org-mode . org-toggle-pretty-entities)

    :config
    (setq org-format-latex-options
          (plist-put org-format-latex-options :scale 1.7))

    ;; -- BABEL LANGS --
    ;; skip a language if this version of org does not have it
    (org-babel-do-load-languages
     'org-babel-load-languages
     (mapcan (lambda (lang)
               (when (locate-library (format "ob-%s" lang))
                 (list (cons lang t))))
             '(C python js R octave emacs-lisp java latex awk sed
                 gnuplot perl ditaa sql sqlite shell)))
    (defun my-org-confirm-babel-evaluate (lang _body)
      "Ask before running a block unless LANG is SQL."
      (not (member lang '("sql" "sqlite"))))
    (setq org-confirm-babel-evaluate #'my-org-confirm-babel-evaluate)

    ;; -- RUNNERS --
    (dolist (ext '("\\.pdf\\'" "\\.html\\'" "\\.x?html?\\'"))
      (setq org-file-apps (assoc-delete-all ext org-file-apps)))
    (add-to-list 'org-file-apps '("\\.pdf\\'" . "xdg-open %s"))
    (add-to-list 'org-file-apps '("\\.x?html?\\'" . "xdg-open %s"))

    ;; -- TEMPO --
    (require 'org-tempo))

  (use-package org-ref :after org)
  (use-package org-download :after org)

  ;; exporters, loaded with the export menu
  (use-package ox-beamer :ensure nil :after ox)
  (use-package ox-reveal
    :after ox
    :init
    (setq org-reveal-root "https://cdn.jsdelivr.net/npm/reveal.js"
          org-reveal-mathjax t))
  (use-package ox-pandoc
    :if (executable-find "pandoc")
    :after ox))

(defvar org-latex-hyperref-template)
(defvar org-latex-classes)
(with-eval-after-load 'ox-latex
  (setq org-latex-hyperref-template "
\\hypersetup{\n pdfauthor={%a},\n pdftitle={%t},
 pdfsubject={%d},\n pdfcreator={%c}, \n pdflang={%L},
 hidelinks=true,\n draft=false\n}\n")

  (add-to-list 'org-latex-classes
               '("IEEEtran"
                 "\\documentclass{IEEEtran}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("article"
                 "\\documentclass{article}
\\usepackage{geometry}
\\geometry{a4paper, margin=1in}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("usual"
                 "\\documentclass{article}
\\usepackage[backend=biber,sorting=none,style=ieee]{biblatex}
\\usepackage{geometry}
\\geometry{a4paper, margin=1in}
\\setlength{\\parindent}{0pt}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("ieee"
                 "\\documentclass{IEEEtran}
\\usepackage[backend=biber,sorting=none,style=ieee]{biblatex}
\\usepackage{geometry}
\\geometry{a4paper, margin=1in}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("qutad"
                 "\\documentclass{qutad}"
                 ("\\chapter{%s}" . "\\chapter*{%s}")
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}"))))

;; ---- OUTLINE ----
(unless my/tiny
  (use-package outline
    :ensure nil
    :defer t
    :config
    (defun outline-body-p ()
      (save-excursion
        (outline-back-to-heading)
        (outline-end-of-heading)
        (and (not (eobp))
             (progn (forward-char 1)
                    (not (outline-on-heading-p))))))

    (defun outline-body-visible-p ()
      (save-excursion
        (outline-back-to-heading)
        (outline-end-of-heading)
        (not (outline-invisible-p))))

    (defun outline-subheadings-p ()
      (save-excursion
        (outline-back-to-heading)
        (let ((level (funcall outline-level)))
          (outline-next-heading)
          (and (not (eobp))
               (< level (funcall outline-level))))))

    (defun outline-subheadings-visible-p ()
      (interactive)
      (save-excursion
        (outline-next-heading)
        (not (outline-invisible-p))))

    (defun outline-hide-more ()
      "Hide the body of this heading, then its subtree."
      (interactive)
      (when (outline-on-heading-p)
        (cond ((and (outline-body-p)
                    (outline-body-visible-p))
               (outline-hide-entry)
               (outline-hide-leaves))
              (t
               (outline-hide-subtree)))))

    (defun outline-show-more ()
      "Show one more level under this heading."
      (interactive)
      (when (outline-on-heading-p)
        (cond ((and (outline-subheadings-p)
                    (not (outline-subheadings-visible-p)))
               (outline-show-children))
              ((and (not (outline-subheadings-p))
                    (not (outline-body-visible-p)))
               (outline-show-subtree))
              ((and (outline-body-p)
                    (not (outline-body-visible-p)))
               (outline-show-entry))
              (t
               (outline-show-subtree)))))

    (dolist (map (list outline-mode-map outline-minor-mode-map))
      (define-key map (kbd "M-<left>")  #'outline-hide-more)
      (define-key map (kbd "M-<right>") #'outline-show-more)
      (define-key map (kbd "M-<up>")    #'outline-previous-visible-heading)
      (define-key map (kbd "M-<down>")  #'outline-next-visible-heading)
      (define-key map (kbd "C-c J")     #'outline-hide-more)
      (define-key map (kbd "C-c L")     #'outline-show-more)
      (define-key map (kbd "C-c I")     #'outline-previous-visible-heading)
      (define-key map (kbd "C-c K")     #'outline-next-visible-heading))))

;; ---- EXTRA LISP ----
;; not named `lisp-directory', which is a built-in variable
(defvar my/lisp-directory (expand-file-name "lisp" user-emacs-directory)
  "Directory of the elisp files which are not in a package archive.")
(make-directory my/lisp-directory t)
(add-to-list 'load-path my/lisp-directory)

(defun my/extra-lisp-download (url name hash)
  "Download and compile the elisp file NAME at URL if it matches HASH."
  (let ((target (expand-file-name name my/lisp-directory))
        (tmp (make-temp-file "emacs-extra-lisp")))
    (unwind-protect
        (progn
          (with-timeout (15 (error "Timeout"))
            (url-copy-file (concat url "/" name) tmp t))
          (unless (equal hash (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally tmp)
                                (secure-hash 'sha256 (current-buffer))))
            (error "Unexpected content"))
          (copy-file tmp target t)
          (set-file-modes target #o644)
          (let ((inhibit-message t))
            (byte-compile-file target)))
      (delete-file tmp))))

(defun extra-lisp-load (url name hash)
  "Load the elisp file NAME, downloading it from URL if needed.
The download must match the SHA256 HASH.  Never signal an error."
  (condition-case err
      (progn
        (unless (file-exists-p (expand-file-name name my/lisp-directory))
          (when (>= my/package-failures 3)
            (error "No network"))
          (my/extra-lisp-download url name hash))
        (require (intern (file-name-sans-extension name))))
    (error
     (add-to-list 'my/missing-packages
                  (intern (file-name-sans-extension name)))
     (message "Could not load %s: %s" name (error-message-string err)))))

;; --- LACARTE ---
;; (extra-lisp-load
;;  "https://www.emacswiki.org/emacs/download"
;;  "lacarte.el"
;;  "3694f37c5c5554882cf98b32b9322d8c243c9856aa735b1022ef30d3f0e954c3")
;; (global-set-key [?\e ?\M-x] 'lacarte-execute-menu-command)

;; --- VLANG ---
(extra-lisp-load
 "https://raw.githubusercontent.com/naheel-azawy/vlang-mode.el/master"
 "vlang-mode.el"
 "1806bd479e47773a3f91f13ccd6e15b3aa4088dd83c38c4d9a139db153513b2f")

;; --- HOLYC ---
(extra-lisp-load
 "https://raw.githubusercontent.com/naheel-azawy/holyc-mode.el/master"
 "holyc-mode.el"
 "6ce8777e55e01ff852f24f91fbc02b04e50fb0924a0f2df07414ff4e23dc0033")

;; --- SMALI ---
(extra-lisp-load
 "https://raw.githubusercontent.com/strazzere/Emacs-Smali/16c50ca2ab3159fb9f2d9b938ab7cbbf860bd14f"
 "smali-mode.el"
 "a5215884faf3feae341a32455c486077bed2a90d7e19142bc3b371759e89d212")

;; --- TOUCH ---
;; (extra-lisp-load
;;  "https://raw.githubusercontent.com/naheel-azawy/touch-handler.el/master"
;;  "touch-handler.el"
;;  "1876efc5d944ce55000eceb57323304e2cd51a67ca13e2793706a802fe66bd69")

;; ---- PRELOAD ----
;; The daemon starts once, so load the slow libraries there and not when the
;; first org, C, or python file is opened.
(when (and (daemonp) (not my/tiny))
  (dolist (feature '(org cc-mode python flyspell))
    (with-demoted-errors "Preload: %S"
      (require feature nil t)))
  ;; the link types of org, which include all of gnus
  (when (fboundp 'org-load-modules-maybe)
    (with-demoted-errors "Preload: %S"
      (org-load-modules-maybe))))

(when my/missing-packages
  (message "edit: %d packages are missing, restart to retry: %s"
           (length my/missing-packages)
           (mapconcat #'symbol-name (reverse my/missing-packages) " ")))

(provide 'config-emacs)
;;; config-emacs.el ends here
