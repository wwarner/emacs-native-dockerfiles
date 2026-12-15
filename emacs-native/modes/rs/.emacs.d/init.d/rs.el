;; Copyright 2026 William Warner
;; SPDX-License-Identifier: GPL-3.0-only

;; Enable Tree-sitter mode for .rs files
(add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))

;; Automatically install the Rust tree-sitter grammar if missing
(setq treesit-language-source-alist
      '((rust "https://github.com/tree-sitter/tree-sitter-rust")))

(unless (treesit-language-available-p 'rust)
  (treesit-install-language-grammar 'rust))

(use-package rust-mode
  :ensure t
  :mode "\\.rs\\'"
  :init
  (setq rust-format-on-save t)
  (setq-default eglot-workspace-configuration
                '(:rust-analyzer (:files (:watcher "server"))))
  :config
  (with-eval-after-load 'project
    (add-to-list 'project-vc-extra-root-markers "Cargo.toml")))

;; Eglot is started by prog-mode-hook in init.el and uses rust-analyzer
;; automatically for rust-mode.  rust-mode uses rustfmt for formatting.
