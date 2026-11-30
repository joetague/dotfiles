;;; funcs.el --- personal-lsp layer functions file for Spacemacs. -*- lexical-binding: t -*-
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

;; LSP helper functions and advice used by the personal-lsp layer.

;;; Code:

(defun lsp-booster--advice-json-parse (old-fn &rest args)
  "Try to parse bytecode instead of json."
  (or
   (when (equal (following-char) ?#)
     (let ((bytecode (read (current-buffer))))
       (when (byte-code-function-p bytecode)
         (funcall bytecode))))
   (apply old-fn args)))

(defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
  "Prepend emacs-lsp-booster command to LSP CMD."
  (let ((orig-result (funcall old-fn cmd test?)))
    (if (and (not test?)                             ;; for check lsp-server-present?
             (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
             lsp-use-plists
             (not (functionp 'json-rpc-connection))  ;; native json-rpc
             (executable-find "emacs-lsp-booster"))
        (progn
          (when-let* ((command-from-exec-path (executable-find (car orig-result)))) ;; resolve command from exec-path
            (setcar orig-result command-from-exec-path))
          (message "Using emacs-lsp-booster for %s!" orig-result)
          (cons "emacs-lsp-booster" orig-result))
      orig-result)))

(require 'seq)

(defun personal-lsp--mise-java-runtimes ()
  "Return `lsp-java-configuration-runtimes' for JDKs installed by mise.
Uses mise's major-version links (`temurin-NN') so patch upgrades need no
edit.  The runtime that mise's `global' link resolves to is the default,
otherwise the highest version.  Returns [] when mise has no Java installs."
  (let* ((dir (expand-file-name
               "installs/java"
               (or (getenv "MISE_DATA_DIR") "~/.local/share/mise")))
         (global (let ((link (expand-file-name "global" dir)))
                   (and (file-exists-p link) (file-truename link))))
         (runtimes
          (when (file-directory-p dir)
            (sort
             (delq nil
                   (mapcar
                    (lambda (name)
                      (when (string-match "\\`temurin-\\([0-9]+\\)\\'" name)
                        (let ((path (expand-file-name name dir)))
                          (when (file-directory-p path)
                            (list (string-to-number (match-string 1 name))
                                  path)))))
                    (directory-files dir)))
             (lambda (a b) (< (car a) (car b))))))
         (default (or (seq-find (lambda (r) (equal (file-truename (cadr r)) global))
                                runtimes)
                      (car (last runtimes)))))
    (vconcat
     (mapcar (lambda (r)
               (let ((major (car r)))
                 (append (list :name (if (= major 8)
                                         "JavaSE-1.8"
                                       (format "JavaSE-%d" major))
                               :path (cadr r))
                         (when (eq r default) '(:default t)))))
             runtimes))))

;;; funcs.el ends here
