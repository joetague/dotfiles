;;; config.el --- personal-lsp layer config file for Spacemacs. -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2025 Sylvain Benner & Contributors
;;
;; Author: Joe Tague <joetague@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Personal LSP configuration and performance tweaks.

;;; Code:

(with-eval-after-load 'json
  (advice-add (if (fboundp 'json-parse-buffer)
                  'json-parse-buffer
                'json-read)
              :around
              #'lsp-booster--advice-json-parse))

;; Clients lsp-mode requires the first time `lsp' runs.  The default lists
;; ~150, and loading them all took ~2s on the first file opened each
;; session.  Keep to the languages the layers in .spacemacs start LSP for.
;; Set before lsp-mode loads, so the defcustom keeps this value.
(setq lsp-client-packages
      '(lsp-bash lsp-clojure lsp-css lsp-dockerfile lsp-eslint
        lsp-java lsp-javascript lsp-json lsp-markdown lsp-python-ty lsp-ruff
        lsp-toml lsp-yaml))

(with-eval-after-load 'lsp-mode
  (advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command)
  ;; Extra watch ignores; lsp-mode's defaults (`lsp-file-watch-ignored-directories')
  ;; already cover .git, .venv, node_modules, __pycache__, .mypy_cache, dist,
  ;; target, etc.  Use "[/\\\\]name\\'": no backslash before the name, since
  ;; "\\b" and "\\c" are regexp escapes (word boundary, category).
  (dolist (dir '("build" "bin" "coverage" "\\.ruff_cache"))
    (add-to-list 'lsp-file-watch-ignored-directories
                 (concat "[/\\\\]" dir "\\'")))
  (setopt
   ;; Use Projectile's root (e.g. ~/proj/<repo>) without prompting, ahead of
   ;; saved session folders, so a stray `~' folder can't capture projects.
   ;; Files outside any project don't start LSP rather than prompting.
   lsp-auto-guess-root t

   lsp-enable-on-type-formatting nil
   lsp-enable-indentation nil
   lsp-enable-snippet nil
   lsp-enable-suggest-server-download nil

   ;; symbol highlighting - `lsp-toggle-symbol-highlight` toggles highlighting
   lsp-enable-symbol-highlighting t

   ;; Show lint error indicator in the mode line
   lsp-modeline-diagnostics-enable nil

   ;; Reference-count lenses: off, they add requests and overlay redraws
   ;; after edits.
   lsp-lens-enable nil

   ;; Efficient use of space in treemacs-lsp display
   treemacs-space-between-root-nodes nil
   lsp-treemacs-error-list-current-project-only t  ; limit errors to current project

   ;; Optimization for large files
   lsp-file-watch-threshold 10000
   ;; Turn off as much debug/logging to improve performance
   lsp-log-io nil
   lsp-use-plists t))

(with-eval-after-load 'lsp-treemacs
  (lsp-treemacs-sync-mode 1))

(with-eval-after-load 'lsp-java
  (setopt lsp-java-jdt-download-url "https://download.eclipse.org/jdtls/milestones/1.58.0/jdt-language-server-1.58.0-202604151538.tar.gz")
  ;; Run jdtls process on the mise shim for java - e.g. whatever mise -g java@temurin-25 ran
  (setq lsp-java-java-path
        (expand-file-name "~/.local/share/mise/shims/java"))
  (setopt lsp-java-vmargs
          '("-XX:+UseParallelGC"
            "-XX:GCTimeRatio=4"
            "-XX:AdaptiveSizePolicyWeight=90"
            "-Dsun.zip.disableMemoryMapping=true"
            "-Xmx4G")
          lsp-java-progress-reports-enabled nil
          lsp-java-completion-max-results 50
          lsp-java-autobuild-enabled nil)
  ;; One runtime per JDK major version installed by mise; default follows
  ;; mise's global java.
  (setq lsp-java-configuration-runtimes (personal-lsp--mise-java-runtimes))
  ;; Java indentation defaults — applied globally, scoped to lsp-java load
  ;; since this is the only place we care about Java style on this machine.
  (setopt c-basic-offset 4
          tab-width 4
          indent-tabs-mode nil))

(with-eval-after-load 'lsp-ruff
  (setopt lsp-ruff-advertize-organize-imports t
          lsp-ruff-advertize-fix-all t))

;;; config.el ends here
