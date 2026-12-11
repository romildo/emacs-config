;;; helpers.el --- Personal helper commands  -*- lexical-binding: t; -*-

;; Copyright (C) 2019-2026  José Romildo Malaquias

;; Author: José Romildo Malaquias <malaquias@gmail.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience

;;; Commentary:
;;
;; Helpers interativos que transformam marcação LaTeX-like na região
;; ativa ou, quando não há região, no buffer inteiro.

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
