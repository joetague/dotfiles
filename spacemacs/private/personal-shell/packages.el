;;; packages.el --- personal-shell layer packages file for Spacemacs. -*- lexical-binding: t -*-

;; Author: Joe Tague <joetague@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Rexel: Rex multiplexer sessions in ghostel buffers.
;; https://github.com/dakra/rexel
;;
;; Sources:
;; - sebhahn: https://github.com/sebhahn/dotfiles/blob/9e3e632b8/spacemacs/.spacemacs.d/layers/my-rexel/packages.el
;; - corruptmemory: https://github.com/corruptmemory/emacs-by-ai/blob/3e4cf5bc4/init.el#L1133-L1371
;;
;; The upstream `shell' layer owns ghostel, evil-ghostel, shell-pop,
;; terminal-here and the rest; this layer owns only packages upstream
;; does not declare.  A layer listed later that defines `init-<pkg>' takes
;; the package from the earlier owner (core-configuration-layer.el), so
;; never add an `init-' function or `:toggle' for an upstream package here.

;;; Code:

(defconst personal-shell-packages
  ;; Recipes verbatim from sebhahn's my-rexel layer.  Not on MELPA yet, so
  ;; quelpa builds them from the git repo; ghostel (pinned to melpa-stable
  ;; in .spacemacs, rexel needs >= 0.66) and websocket come in through
  ;; rexel's Package-Requires.
  '((rexel :location (recipe
                      :fetcher github
                      :repo "dakra/rexel"
                      :files ("lisp/*.el")))
    (consult-rexel :location (recipe
                              :fetcher github
                              :repo "dakra/rexel"
                              :files ("extensions/consult-rexel/consult-rexel.el")))
    (rexel-dashboard :location local)
    ;; ghostel's `ghostel-default-notify' sends program status (blocked,
    ;; done, error) through `alert' when it is installed.
    alert
    ;; Owned by the upstream `shell' layer: post-init only, no :toggle.
    evil-ghostel))

(defun personal-shell/init-rexel ()
  (use-package rexel
    :defer t
    ;; Global prefix, as in both sources.  Org, Python and Magit bind C-c C-r
    ;; themselves and keep it; the SPC o r leader keys work everywhere.
    :bind-keymap ("C-c C-r" . rexel-prefix-map)
    :init
    (spacemacs/declare-prefix "or" "rexel")
    (spacemacs/set-leader-keys
      "ora" #'rexel-attach
      "orc" #'jpt/rexel-connect-hosts
      "ord" #'rexel-dashboard
      "orn" #'rexel-new-session
      "orp" #'rexel-project
      "orP" #'rexel-project-new
      "orr" #'consult-rexel
      "ors" #'jpt/rexel-push
      "ort" #'consult-rexel-tab)
    :custom
    ;; From both sources: attach shows the session's focused block instead
    ;; of asking which, and in a project M-x rexel uses the session labelled
    ;; with the project's name.
    (rexel-attach-display 'focused)
    (rexel-default-session-function #'rexel-project-session-label)
    ;; From corruptmemory (init.el L1156-L1161): killing a block buffer lets
    ;; go of the block, and its program (an agent mid-task) keeps running on
    ;; the server.  Close a block on purpose with C-c C-r x.
    (rexel-kill-buffer-action 'keep)
    :config
    ;; Verbatim from corruptmemory (init.el L1275-L1282, push renamed):
    ;; C-c C-r p pushes text to an agent's block; C-c C-r y pastes the
    ;; clipboard's image into a block (ghostel saves it and rexel types its
    ;; path, which Claude Code turns into an [Image #N]).
    (keymap-set rexel-prefix-map "p" #'jpt/rexel-push)
    (keymap-set rexel-prefix-map "y" #'yank-media)
    ;; rexel-dashboard.el binds these itself, but only once it is loaded.
    (keymap-set rexel-prefix-map "D" #'rexel-dashboard)
    (keymap-set rexel-prefix-map "C-S-d" #'rexel-dashboard)))

(defun personal-shell/init-consult-rexel ()
  ;; Verbatim from sebhahn's my-rexel layer, without its
  ;; `project-switch-commands' entry (Projectile switches projects here).
  (use-package consult-rexel
    ;; :bind would defer :config until a bound key is used
    :demand t
    :after (consult rexel)
    :bind (:map rexel-prefix-map
           ("r" . consult-rexel)
           ("t" . consult-rexel-tab))
    :config
    (consult-rexel-mode 1)))

(defun personal-shell/init-rexel-dashboard ()
  ;; local/rexel-dashboard/rexel-dashboard.el, from sebhahn's my-rexel
  ;; layer.  Evilify bindings verbatim from there.
  (use-package rexel-dashboard
    :commands rexel-dashboard
    :config
    (evilified-state-evilify-map rexel-dashboard-mode-map
      :mode rexel-dashboard-mode
      :bindings
      "g" 'rexel-dashboard-refresh)))

(defun personal-shell/post-init-evil-ghostel ()
  ;; evil-ghostel binds C-c C-r to `evil-ghostel-toggle-send-escape', which
  ;; clashes with `rexel-prefix-key' in rexel block buffers (ghostel buffers
  ;; with both minor modes on).  Move the toggle to C-c M-e ("escape"; ghostel
  ;; already uses C-c C-e) so rexel keeps its default prefix, and add
  ;; SPC m e for normal state.
  (with-eval-after-load 'evil-ghostel
    (define-key evil-ghostel-mode-map (kbd "C-c C-r") nil)
    (define-key evil-ghostel-mode-map (kbd "C-c M-e")
                #'evil-ghostel-toggle-send-escape))
  (spacemacs/set-leader-keys-for-major-mode 'ghostel-mode
    "e" #'evil-ghostel-toggle-send-escape))

(defun personal-shell/init-alert ()
  (use-package alert
    :defer t
    :config
    ;; The default style only messages.  osx-notifier shows a macOS
    ;; notification through osascript.  This replaces corruptmemory's
    ;; `cm/ghostel-desktop-notify' (init.el L1284-L1370), which needs D-Bus.
    (when (spacemacs/system-is-mac)
      (setq alert-default-style 'osx-notifier))))

;;; packages.el ends here
