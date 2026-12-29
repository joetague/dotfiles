;;; merino-dark-theme.el --- Rex's Merino Dark, built on Modus Vivendi -*- lexical-binding: t; -*-

;;; Commentary:

;; Rex (Superlogical's terminal) ships the Merino Dark theme.  Its colours
;; come from Rex.app (1.0.1):
;;
;;   /Applications/Rex.app/Contents/Resources/SuperUI_SuperDesignTokens.bundle/
;;     Contents/Resources/themes.json  (id merino-dark)
;;
;; A Rex theme only defines terminal colours: background, foreground,
;; cursor, selection and the 16 ANSI colours.  `merino-dark-palette'
;; hands those to `modus-themes-generate-palette', which derives the rest
;; (syntax, mode line, diffs, ...) and fills any gap from Modus Vivendi.
;; The 16 ANSI colours are set exactly, so ghostel and rexel buffers
;; (whose faces inherit `ansi-color-*') render like Rex.
;;
;; Needs Modus themes 5 (built into Emacs 31) for derivative themes.  The
;; palette maths needs a GUI frame: in --batch it rounds to 8 colours.

;;; Code:

;; An ELPA modus-themes on `load-path' wins; otherwise use the copy Emacs
;; ships in etc/themes/, which only `require-theme' can find.
(eval-and-compile
  (unless (require 'modus-themes nil t)
    (require-theme 'modus-themes)))

(defconst merino-dark-palette
  (let* ((ansi ["#484f58" "#ff7b72" "#3fb950" "#d29922"
                "#58a6ff" "#bc8cff" "#39c5cf" "#b1bac4"
                "#6e7681" "#ffa198" "#56d364" "#e3b341"
                "#79c0ff" "#d2a8ff" "#56d4dd" "#ffffff"])
         (term (seq-mapcat
                (lambda (pair)
                  (pcase-let ((`(,i . ,name) pair))
                    (mapcar (lambda (entry)
                              (list (intern (format (car entry) name))
                                    (aref ansi (+ i (cdr entry)))))
                            '(("fg-term-%s" . 0) ("bg-term-%s" . 0)
                              ("fg-term-%s-bright" . 8) ("bg-term-%s-bright" . 8)))))
                (seq-map-indexed
                 (lambda (name i) (cons i name))
                 '(black red green yellow blue magenta cyan white)))))
    (modus-themes-generate-palette
     `((bg-main "#0d1117")
       (fg-main "#e6edf3")
       (cursor "#2f81f7")
       (bg-region "#e6edf3")
       (fg-region "#0d1117")
       (red ,(aref ansi 1))
       (green ,(aref ansi 2))
       (yellow ,(aref ansi 3))
       (blue ,(aref ansi 4))
       (magenta ,(aref ansi 5))
       (cyan ,(aref ansi 6))
       ,@term)
     nil modus-themes-vivendi-palette))
  "Palette of `merino-dark', from Rex's Merino Dark.")

(defcustom merino-dark-palette-user nil
  "Extra named colours for `merino-dark'.
Same format as `modus-themes-common-palette-user'."
  :group 'modus-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom merino-dark-palette-overrides nil
  "Overrides for `merino-dark-palette'.
Same format as `modus-themes-common-palette-overrides'."
  :group 'modus-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'merino-dark
 'merino-themes
 "Rex's Merino Dark terminal colours on top of Modus Vivendi."
 'dark
 'merino-dark-palette
 'merino-dark-palette-user
 'merino-dark-palette-overrides)

;;; merino-dark-theme.el ends here
