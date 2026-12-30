;;; config-emacs-early.el --- Settings applied before the first frame  -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded from early-init.el, which the `edit' wrapper generates.
;; This file is optional: config-emacs.el works without it.  It only makes
;; startup faster and avoids drawing UI elements that are removed later.

;;; Code:

;; Fewer garbage collections during startup.  config-emacs.el sets the final
;; value; this one is finite in case that file is never loaded.
(setq gc-cons-threshold (* 256 1024 1024))

;; Do not load an outdated .elc when the .el next to it is newer.
(setq load-prefer-newer t)

;; Warnings about the code of third-party packages are not actionable here.
(setq native-comp-async-report-warnings-errors 'silent)
;; Emacs 31 warns about every old package while activating the packages.
(defvar warning-suppress-log-types)
(setq warning-suppress-log-types '((files missing-lexbind-cookie)))

;; Never draw the bars, instead of drawing then removing them.
(setq default-frame-alist
      (append '((menu-bar-lines . 0)
                (tool-bar-lines . 0)
                (vertical-scroll-bars . nil)
                (background-color . "black"))
              default-frame-alist))

(setq frame-inhibit-implied-resize t)
(setq inhibit-startup-screen t)

;;; config-emacs-early.el ends here
