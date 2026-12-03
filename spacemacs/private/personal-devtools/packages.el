;;; packages.el --- personal-devtools layer packages file for Spacemacs. -*- lexical-binding: t -*-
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

;;; Code:

(defconst personal-devtools-packages
  '(mise
    treesit-auto)
  "The list of Lisp packages required by the personal-devtools layer.")

(defun personal-devtools/init-mise ()
  "Initialize mise."
  (use-package mise
    :hook (after-init . global-mise-mode)
    :config
    (advice-add 'ghostel :around #'mise-propagate-env)))

(defun personal-devtools/init-treesit-auto ()
  "Initialize treesit-auto."
  (use-package treesit-auto
    :demand t
    :init
    ;; Only consider grammars we use.  treesit-auto checks every listed
    ;; language with `treesit-language-available-p' each time a file is
    ;; opened; a missing grammar costs a failed dlopen search, and the
    ;; default (all ~60 recipes) added ~1s to every `find-file'.
    ;; Matches `personal-devtools--ts-mode-parents' in config.el.
    (setq treesit-auto-langs
          '(python javascript typescript tsx json yaml bash java css
            dockerfile markdown html toml))
    :config
    (treesit-auto-add-to-auto-mode-alist 'all)
    (global-treesit-auto-mode)))

;;; packages.el ends here
