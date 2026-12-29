;; -*- lexical-binding: t; -*-
(setenv "PATH" (concat (expand-file-name "~/.local/bin") ":"
		       (expand-file-name "/opt/homebrew/bin") ":"
		       (getenv "PATH")))
(setq exec-path (split-string (getenv "PATH") path-separator))
(setq gnutls-verify-error t)
(setq gnutls-min-prime-bits 3072)
(setq-default mode-line-format nil)
(setq package-enable-at-startup nil)
(setq package-quickstart nil)
