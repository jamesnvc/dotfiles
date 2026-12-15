;;; -*- lexical-binding: t -*-

(require 'cogent-package)

(use-package emureader
  :defer t
  :config
  (add-to-list 'magic-mode-alist '("%PDF" . emureader-mode))
  (evil-set-initial-state 'emureader-mode 'emacs)
  (add-hook 'emureader-mode-hook (lambda () (display-line-numbers-mode -1))))

(provide 'cogent-reading)
