;;; packages.el --- personal-magit layer packages file for Spacemacs. -*- lexical-binding: t -*-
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

;; consult-gh: search and act on GitHub through the `gh' CLI (all of GitHub,
;; no clone needed), next to Forge for repos you work in.  Pinned to
;; melpa-stable in .spacemacs (user-init), like the rest of the magit stack.
;; https://github.com/armindarvish/consult-gh

;;; Code:

(defconst personal-magit-packages
  '(consult-gh
    consult-gh-embark
    consult-gh-forge)
  "The list of Lisp packages required by the personal-magit layer.")

(defun personal-magit/init-consult-gh ()
  (use-package consult-gh
    :defer t
    ;; Loading consult-gh loads org and markdown-mode, so only on first use.
    :commands (consult-gh-dashboard consult-gh-search-repos consult-gh-search-issues
               consult-gh-search-prs consult-gh-search-code consult-gh-notifications
               consult-gh-auth-switch consult-gh-issue-list consult-gh-pr-list)
    :init
    (spacemacs/declare-prefix "og" "github")
    (spacemacs/set-leader-keys
      "ogd" #'consult-gh-dashboard
      "ogr" #'consult-gh-search-repos
      "ogi" #'consult-gh-search-issues
      "ogp" #'consult-gh-search-prs
      "ogc" #'consult-gh-search-code
      "ogn" #'consult-gh-notifications
      "oga" #'consult-gh-auth-switch
      "ogl" #'consult-gh-issue-list
      "ogL" #'consult-gh-pr-list
      "ogF" #'consult-gh-forge-mode)))

(defun personal-magit/init-consult-gh-embark ()
  (use-package consult-gh-embark
    :after (consult-gh embark)
    :config
    (consult-gh-embark-mode 1)))

(defun personal-magit/init-consult-gh-forge ()
  ;; Off by default: the mode makes consult-gh open issues and PRs in Forge,
  ;; and overrides `ghub--token' so Forge takes its token from `gh auth
  ;; token' instead of auth-source, for Forge everywhere.  Toggle with
  ;; SPC o g F.
  (use-package consult-gh-forge
    :defer t
    :commands consult-gh-forge-mode))

;;; packages.el ends here
