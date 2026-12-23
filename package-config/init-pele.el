;; -*- lexical-binding: t; -*-

(defun bristle--pele-cursor-scrolling ()
  "Allow a preview line to scroll partially offscreen with point on it."
  (if pele-preview-mode
      (setq-local make-cursor-line-fully-visible nil)
    (kill-local-variable 'make-cursor-line-fully-visible)))

(use-package pele
  :straight (pele :type git :repo "https://git.natsukium.com/natsukium/pele.el.git"
                  :files (:defaults "js" "vendor"))
  :hook (((org-mode markdown-mode) . pele-preview-mode)
         (pele-preview-mode . bristle--pele-cursor-scrolling))
  :init
  (with-eval-after-load 'org
    (require 'pele-babel)
    (pele-babel-enable))
  :config
  (require 'pele-sliced-images))

(provide 'init-pele)
