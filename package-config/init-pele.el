;; -*- lexical-binding: t; -*-

(use-package pele
  :straight (pele :type git :repo "https://git.natsukium.com/natsukium/pele.el.git"
                  :files (:defaults "js" "vendor"))
  :hook ((org-mode markdown-mode) . pele-preview-mode)
  :init
  (with-eval-after-load 'org
    (require 'pele-babel)
    (pele-babel-enable)))

(provide 'init-pele)
