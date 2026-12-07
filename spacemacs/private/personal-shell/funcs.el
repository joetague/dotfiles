;;; funcs.el --- personal-shell layer functions file for Spacemacs. -*- lexical-binding: t -*-

;;; Commentary:

;; Rexel helpers from corruptmemory's init.el:
;; https://github.com/corruptmemory/emacs-by-ai/blob/3e4cf5bc4/init.el#L1133-L1371

;;; Code:

(defvar rexel--conns)
(declare-function rexel--hosts "rexel")
(declare-function rexel--connect "rexel")
(declare-function rexel--conn-endpoints "rexel")
(declare-function rexel-block-buffers "rexel")
(declare-function ghostel-paste-string "ghostel")
(declare-function ghostel-send-string "ghostel")

;; Verbatim from `cm/rexel-connect-hosts' (init.el L1175-L1188), renamed.
;; consult-rexel lists the sessions of the servers rexel is connected to;
;; this connects to every server rexel knows without attaching anything.
;; corruptmemory runs it on an idle timer after startup; here it is a
;; command (SPC o r c), keeping rexel and ghostel out of startup.
(defun jpt/rexel-connect-hosts ()
  "Connect rexel to every Rex server it knows and is not connected to.
No session is attached.  A server that cannot be dialled is named in a
message, by rexel or here."
  (interactive)
  (require 'rexel)
  (dolist (host (rexel--hosts))
    (unless (seq-find (lambda (conn) (equal (rexel--conn-endpoints conn) (cdr host)))
                      rexel--conns)
      (condition-case err
          (rexel--connect host #'ignore)
        (error (message "rexel: cannot connect to %s: %s"
                        (or (car host) "this machine")
                        (error-message-string err)))))))

;; Verbatim from `cm/rexel-agent-buffer' (init.el L1241-L1251), renamed and
;; with the hint pointing at SPC o r p.
(defun personal-shell--rexel-agent-buffer ()
  "The rexel block buffer of the coding agent to push to.
The only attached block, else one picked by name."
  (require 'rexel)                      ; `rexel-block-buffers' isn't autoloaded
  (let ((buffers (or (rexel-block-buffers)
                     (user-error "No Rex block is attached: SPC o r p or M-x rexel-attach"))))
    (if (cdr buffers)
        (get-buffer (completing-read "Agent's block: "
                                     (mapcar #'buffer-name buffers) nil t))
      (car buffers))))

;; Adapted from `cm/rexel-push' (init.el L1259-L1273): without
;; `cm/rexel-push--default', whose default text belongs to corruptmemory's
;; own code-review mode.
(defun jpt/rexel-push (text)
  "Type TEXT into the coding agent's Rex block and press RET.
TEXT goes in as a bracketed paste, so a multi-line region stays one
prompt.  Interactively, TEXT is the active region, else read from the
minibuffer."
  (interactive
   (list (if (use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end))
           (read-string "Push to agent: "))))
  (let ((buffer (personal-shell--rexel-agent-buffer)))
    (with-current-buffer buffer
      (ghostel-paste-string text)
      (ghostel-send-string "\r"))
    (message "Pushed to %s" (buffer-name buffer))))

;;; funcs.el ends here
