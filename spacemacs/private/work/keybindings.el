;;; keybindings.el --- work layer key bindings for Spacemacs. -*- lexical-binding: t -*-

;;; Commentary:

;; SPC o w: work org files.  The CLI tools bind SPC o d (databricks) and
;; SPC o n (newrelic) in packages.el, next to their use-package forms.

;;; Code:

(spacemacs/declare-prefix "ow" "work")
(spacemacs/set-leader-keys
  "owf" #'work/find-feedback-file)

;;; keybindings.el ends here
