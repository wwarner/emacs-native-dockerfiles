;; Copyright 2026 William Warner
;; SPDX-License-Identifier: GPL-3.0-only

(use-package rust-mode
  :ensure t
  :mode "\\.rs\\'"
  :init
  ;; Rust crates can be nested below the Git root.  Start Eglot where
  ;; rust-analyzer can discover Cargo.toml, including outside Git repos.
  (require 'project)
  (add-to-list 'project-vc-extra-root-markers "Cargo.toml")
  (setq rust-format-on-save t))

;; Eglot is started by prog-mode-hook in init.el and uses rust-analyzer
;; automatically for rust-mode.  rust-mode uses rustfmt for formatting.
