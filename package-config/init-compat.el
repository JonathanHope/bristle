;; -*- lexical-binding: t; -*-

;; Corfu 2.11 requires Compat 31.  The Compat bundled with this Emacs 31
;; snapshot does not yet provide `set-local', so use the current Compat package.
(straight-use-package
 '(compat :type git :host github :repo "emacs-compat/compat"))

(use-package compat :straight nil)

;; Emacs 31.0.50 predates `set-local', although Compat 31 treats that
;; development snapshot as new enough to provide it.  Backport the tiny helper
;; until the installed Emacs supplies it itself.
(unless (fboundp 'set-local)
  (defun set-local (variable value)
    "Make VARIABLE buffer-local and set it to VALUE."
    (set (make-local-variable variable) value)))

(provide 'init-compat)
