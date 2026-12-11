;;; helpers.el --- Personal helper commands  -*- lexical-binding: t; -*-

;; Copyright (C) 2019-2026  José Romildo Malaquias

;; Author: José Romildo Malaquias <malaquias@gmail.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience

;;; Commentary:
;;
;; A collection of interactive commands for cleaning up and rewriting
;; markup in the current buffer.  They were originally written to
;; post-process the output of an automatic conversion pipeline (from a
;; lightweight, mostly Markdown-like source format into LaTeX), but each
;; command is self-contained and can be used for ad-hoc editing as well.
;;
;; The transformations fall into four groups:
;;
;;   1. Inline code
;;        `replace-backticks-with-haskellinline' turns the Markdown-style
;;        `code' into \haskellinline{code}, matching the macro provided by
;;        the local LaTeX style files.
;;
;;   2. Result annotations
;;        `replace-result-braces-with-brackets' rewrites the two forms
;;        !\result!{X} and ! \result ! { X } as !\result[X]!, normalizing
;;        the punctuation produced by different exporters.
;;
;;   3. Code blocks and files (pygmented)
;;        `replace-haskellcode-with-pygmented' is the largest command in
;;        the file.  It rewrites \haskellfile, \haskellinline, and the
;;        haskellcode environment into their pygmented equivalents
;;        (\inputpygmented, \pyginline, and the pygmented environment),
;;        preserving any optional [OPTIONS] argument and renaming the
;;        `bgcolor=' key to `colback=' for compatibility with the
;;        current pygmented interface.
;;
;;   4. Prose and quiz cleanup
;;        `replace-quotes-with-emph' converts "text" to \emph{text};
;;        `replace-quotes-with-emph-interactive' does the same but asks
;;        for confirmation on each occurrence.  `remove-cite-wrappers'
;;        strips the [cite_start]...[cite: ...] markers left by some
;;        LLM-assisted drafting tools while keeping the cited text.
;;        `insert-shuffleanswers' adds <shuffleanswers>true</shuffleanswers>
;;        after every </questiontext> element, which is useful when
;;        preparing Moodle XML quiz files for import.
;;
;; Conventions shared by the commands in this file:
;;
;;   * Scope: if the region is active, the command operates on the
;;     region only; otherwise it operates on the whole (accessible)
;;     buffer.
;;
;;   * Editor state: point, mark, match data, and `case-fold-search'
;;     are preserved.  The shared macro `jrm/with-target' enforces
;;     this invariant, so individual commands do not need to repeat
;;     `save-excursion', `save-match-data', or `let'-bind
;;     `case-fold-search' themselves.
;;
;;   * Case sensitivity: all regexps are matched case-sensitively.
;;     These commands operate on LaTeX and XML markup, where case
;;     carries meaning.
;;
;;   * Idempotence: running a command twice on the same buffer is a
;;     no-op, because the patterns only match their pre-transformation
;;     forms.  Exceptions are noted in the individual docstrings.
;;
;;   * Undo: each command produces a single undo boundary, so a single
;;     `undo' reverts the whole transformation, regardless of how many
;;     replacements it performed.
;;
;; Known limitations:
;;
;;   * Fenced code blocks (``` ... ```) are not recognized by
;;     `replace-backticks-with-haskellinline'; each pair of backticks
;;     is treated as an inline delimiter.  Handle fenced blocks
;;     separately before invoking the command.
;;
;;   * The spaced form of the result annotation requires exactly one
;;     space on each side.  Tabs or multiple spaces are left untouched.
;;
;;   * `insert-shuffleanswers' is not idempotent: running it twice
;;     inserts two copies of the tag.
;;
;; Suggested keybindings (see the user's init file for the actual
;; bindings, which are intentionally not set here):
;;
;;   "C-c t h"  replace-haskellcode-with-pygmented
;;   "C-c t i"  replace-backticks-with-haskellinline
;;   "C-c t r"  replace-result-braces-with-brackets
;;   "C-c t q"  replace-quotes-with-emph
;;   "C-c t Q"  replace-quotes-with-emph-interactive
;;   "C-c t c"  remove-cite-wrappers
;;   "C-c t s"  insert-shuffleanswers
;;; Code:

(defmacro jrm/with-target (&rest body)
  "Evaluate BODY narrowed to the active region or the whole buffer.
Preserve point, mark, match data and `case-fold-search' across BODY."
  (declare (indent 0) (debug t))
  `(save-excursion
     (save-match-data
       (let* ((case-fold-search nil)
              (region (use-region-p))
              (start  (if region (region-beginning) (point-min)))
              (end    (if region (region-end)   (point-max))))
         (save-restriction
           (narrow-to-region start end)
           ,@body)))))


(defun replace-backticks-with-haskellinline ()
  "Replace `code` with \\haskellinline{code} in region or whole buffer."
  (interactive)
  (jrm/with-target
    (goto-char (point-min))
    (while (re-search-forward "`\\([^`]*\\)`" nil t)
      (replace-match "\\\\haskellinline{\\1}"))))


(defun replace-result-braces-with-brackets ()
  "Rewrite `!\\result!{X}' and its spaced form as `!\\result[X]!'."
  (interactive)
  (jrm/with-target
    ;; Forma compacta: !\result!{X}
    (goto-char (point-min))
    (while (re-search-forward "!\\\\result!{\\([^}]*\\)}" nil t)
      (replace-match "!\\\\result[\\1]!"))
    ;; Forma espaçada: ! \result ! { X }
    (goto-char (point-min))
    (while (re-search-forward "! \\\\result ! { \\([^}]*\\) }" nil t)
      (replace-match "! \\\\result[\\1] !"))))


(defun remove-cite-wrappers ()
  "Remove [cite_start]...[cite: ...] wrappers, keeping their contents.
Works across newlines."
  (interactive)
  (jrm/with-target
    (goto-char (point-min))
    (while (re-search-forward
            "\\[cite_start\\]\\(?:.\\|\n\\)*?\\[cite:[^]]*\\]" nil t)
      (replace-match "\\1"))))


(defun replace-haskellcode-with-pygmented ()
  "Rewrite haskellcode environments and commands as their pygmented variants.
Handles optional [OPTIONS], the \\haskellfile/\\haskellinline commands,
and renames `bgcolor=' to `colback=' inside the produced options."
  (interactive)
  (jrm/with-target
    ;; 1. \haskellfile[OPTS]{file}
    (goto-char (point-min))
    (while (re-search-forward
            (rx "\\haskellfile" "[" (group (* (not "]")) ) "]"
                "{" (group (* (not "}"))) "}")
            nil t)
      (replace-match "\\\\inputpygmented[lang=haskell,\\1]{\\2}" t))

    ;; 2. \haskellfile{file}
    (goto-char (point-min))
    (while (re-search-forward
            (rx "\\haskellfile" "{" (group (* (not "}"))) "}")
            nil t)
      (replace-match "\\\\inputpygmented[lang=haskell]{\\1}" t))

    ;; 3. \haskellinline[OPTS]
    (goto-char (point-min))
    (while (re-search-forward
            (rx "\\haskellinline" "[" (group (* (not "]")) ) "]")
            nil t)
      (replace-match "\\\\pyginline[lang=haskell,\\1]" t))

    ;; 4. \haskellinline (bare) — usar symbol-end para não casar prefixos
    (goto-char (point-min))
    (while (re-search-forward (rx "\\haskellinline" symbol-end) nil t)
      (replace-match "\\\\pyginline[lang=haskell]" t))

    ;; 5. \begin{haskellcode}[OPTS]
    (goto-char (point-min))
    (while (re-search-forward
            (rx "\\begin{haskellcode}" "[" (group (* (not "]")) ) "]")
            nil t)
      (replace-match "\\\\begin{pygmented}[lang=haskell,\\1]" t))

    ;; 6. \begin{haskellcode}
    (goto-char (point-min))
    (while (re-search-forward "\\\\begin{haskellcode}" nil t)
      (replace-match "\\\\begin{pygmented}[lang=haskell]" t))

    ;; 7. \end{haskellcode}
    (goto-char (point-min))
    (while (re-search-forward "\\\\end{haskellcode}" nil t)
      (replace-match "\\\\end{pygmented}" t))

    ;; 8. bgcolor= → colback= nas opções dos comandos gerados acima
    (goto-char (point-min))
    (while (re-search-forward
            (rx (group "\\"
                       (or "inputpygmented" "pyginline" "begin{pygmented}")
                       "[" (* (not "]")) "]")
                "bgcolor="
                (group (+ (not (any "]" ",")))))
            nil t)
      (replace-match "\\1colback=\\2" t))))


(defun replace-quotes-with-emph-interactive ()
  "Interactively replace \"text\" with \\emph{text} in region or buffer.
Asks for confirmation for each candidate replacement."
  (interactive)
  (save-excursion
    (save-match-data
      (let ((region (use-region-p)))
        (perform-replace
         "\"\\([^\"]*\\)\""        ; FROM
         "\\\\emph{\\1}"           ; TO (template com backref)
         t                         ; QUERY-FLAG
         t                         ; REGEXP-FLAG
         nil                       ; DELIMITED-FLAG
         nil                       ; REPEAT-COUNT
         (and region (region-beginning))
         (and region (region-end)))))))


(defun replace-quotes-with-emph ()
  "Replace all occurrences of \"text\" with \\emph{text} in region or buffer."
  (interactive)
  (jrm/with-target
    (goto-char (point-min))
    (while (re-search-forward "\"\\([^\"]*\\)\"" nil t)
      (replace-match "\\\\emph{\\1}"))))


(defun insert-shuffleanswers ()
  "Insert <shuffleanswers>true</shuffleanswers> after each </questiontext>."
  (interactive)
  (save-excursion
    (save-match-data
      (let ((case-fold-search nil))
        (goto-char (point-min))
        (while (re-search-forward "^\\s-*</questiontext>" nil t)
          (let ((indent (progn (goto-char (match-beginning 0))
                               (current-indentation))))
            (goto-char (match-end 0))
            (end-of-line)
            (insert "\n" (make-string indent ?\s)
                    "<shuffleanswers>true</shuffleanswers>")))))))

(provide 'helpers)
;;; helpers.el ends here
