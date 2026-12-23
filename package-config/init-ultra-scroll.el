;; -*- lexical-binding: t; -*-

(use-package ultra-scroll
  :straight t
  :demand t
  :custom
  ;; Limit project lookups and line counts during trackpad scrolling.
  (ultra-scroll-throttle-mode-line t)
  :config
  (ultra-scroll-mode 1))

(provide 'init-ultra-scroll)
