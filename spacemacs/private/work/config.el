;;; config.el --- work layer config file for Spacemacs. -*- lexical-binding: t -*-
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

;; Work configuration: org-capture feedback templates and clocktables.
;; The work CLI tools (consult-databricks, consult-newrelic) are in
;; packages.el.  Merged from the former work-org layer.

;;; Code:

;; Old names, so a work-org-* setq in an existing ~/.spacemacs.local keeps
;; working.  Drop once the local file uses the new names.
(define-obsolete-variable-alias 'work-org-team-members 'work-team-members "2026-12-14")
(define-obsolete-variable-alias 'work-org-feedback-file 'work-feedback-file "2026-12-14")
(define-obsolete-variable-alias 'work-org-feedback-template 'work-feedback-template "2026-12-14")

(defvar work-team-members '()
  "List of team members used to generate feedback capture templates.
Each entry is a plist with :key (single-character string appended to
the `f' capture prefix), :name (display label and OLP leaf), and
:group (`\"Squad\"' or `\"Tribe\"', used as the OLP grouping under
`Feedback' in `work-feedback-file'), for example:

  (:key \"A\" :name \"Alex\" :group \"Squad\")

Colleagues' names stay out of this public repo: set the real list in
the untracked `~/.spacemacs.local', then re-run
`work--install-feedback-templates' after `org-capture' loads.")

(defvar work-feedback-file
  "~/org/work.org"
  "Org file where work feedback entries are stored.")

(defvar work-feedback-template
  "** %<%Y-%m-%d %H:%M> %^{something} %(org-set-tags \"crypt\")
    EVENT: %<%Y-%m-%d %H:%M>
    *Great:*
    *Workon:*
    "
  "Capture template body for `work' feedback entries.")

(with-eval-after-load 'org-capture
  (work--install-feedback-templates))

(with-eval-after-load 'org
  (setq org-clock-clocktable-default-properties
        `(:scope (,work-feedback-file ,(concat work-feedback-file "_archive"))
          :maxlevel 2 :narrow 200! :block today)))

;;; config.el ends here
