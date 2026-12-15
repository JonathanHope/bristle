;; -*- lexical-binding: t; -*-

(require 'treesit)

(use-package astro-ts-mode
  :straight t
  :defer t

  :mode (("\\.astro\\'" . astro-ts-mode)))

(provide 'init-astro-mode)
