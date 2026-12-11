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

(defun replace-backticks-with-haskellinline ()
  "Replace `code` with \\haskellinline{code} in region or entire buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (while (re-search-forward "`\\([^`]*\\)`" nil t)
        (replace-match "\\\\haskellinline{\\1}")))))

(defun replace-result-braces-with-brackets ()
  "Replace ! \\result ! { XXXX } with ! \\result[XXXX] ! in region or entire buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      ;; Replace with flexible whitespace handling
      (while (re-search-forward "!\\\\result!{\\([^}]*\\)}" nil t)
        (replace-match "!\\\\result[\\1]!"))
      ;; Also handle cases with spaces
      (goto-char (point-min))
      (while (re-search-forward "! \\\\result ! { \\([^}]*\\) }" nil t)
        (replace-match "! \\\\result[\\1] !")))))

(defun remove-cite-wrappers ()
  "Remove [cite_start]... [cite: ...] wrappers while keeping the content between them in region or entire buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      ;; Remove [cite_start]... [cite: ...] wrappers
      (while (re-search-forward "\\[cite_start\\]\\(.*?\\)\\[cite:[^]]*\\]" nil t)
        (replace-match "\\1")))))

(defun replace-haskellcode-with-pygmented ()
  "Replace haskellcode environments and commands with pygmented equivalents in region or entire buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (save-restriction
      (narrow-to-region start end)
      ;; First pass: Replace \haskellfile[OPTIONS]{file}
      (goto-char (point-min))
      (while (re-search-forward "\\\\haskellfile\\\[\\\([^]]*\\\)\\\]{\\([^}]*\\)}" nil t)
        (replace-match "\\\\inputpygmented[lang=haskell,\\1]{\\2}" t))
      ;; Second pass: Replace \haskellfile{file} (without options)
      (goto-char (point-min))
      (while (re-search-forward "\\\\haskellfile{\\([^}]*\\)}" nil t)
        (replace-match "\\\\inputpygmented[lang=haskell]{\\1}" t))
      ;; Third pass: Replace \haskellinline[OPTIONS]
      (goto-char (point-min))
      (while (re-search-forward "\\\\haskellinline\\\[\\\([^]]*\\\)\\\]" nil t)
        (replace-match "\\\\pyginline[lang=haskell,\\1]" t))
      ;; Fourth pass: Replace \haskellinline (without options)
      (goto-char (point-min))
      (while (re-search-forward "\\\\haskellinline" nil t)
        (replace-match "\\\\pyginline[lang=haskell]" t))
      ;; Fifth pass: Replace opening haskellcode environments with options [OPTIONS]
      (goto-char (point-min))
      (while (re-search-forward "\\\\begin{haskellcode}\\[\\\([^]]*\\\)\\\]" nil t)
        (replace-match "\\\\begin{pygmented}[lang=haskell,\\1]" t))
      ;; Sixth pass: Replace opening haskellcode environments without options
      (goto-char (point-min))
      (while (re-search-forward "\\\\begin{haskellcode}" nil t)
        (replace-match "\\\\begin{pygmented}[lang=haskell]" t))
      ;; Seventh pass: Replace closing haskellcode environments
      (goto-char (point-min))
      (while (re-search-forward "\\\\end{haskellcode}" nil t)
        (replace-match "\\\\end{pygmented}" t))
      ;; Eighth pass: Replace bgcolor with colback in all pygmented options
      (goto-char (point-min))
      (while (re-search-forward "\\\(\\\\\\(?:inputpygmented\\|pyginline\\|begin{pygmented}\\)\\\[[^]]*\\)bgcolor=\\([^],]+\\)" nil t)
        (replace-match "\\1colback=\\2" t)))))

(defun replace-quotes-with-emph-interactive ()
  "Interactively replace \"text\" with \\emph{text} in the region or buffer.
This command provides a query for each potential replacement."
  (interactive)
  (save-excursion
    ;; The `perform-replace` function is the correct, idiomatic tool for this.
    ;; It accepts optional START and END arguments. If they are nil, it operates
    ;; on the whole buffer. This avoids the complexity and potential errors
    ;; of manually narrowing the buffer, which was the source of the bug.
    (perform-replace
     "\"\\([^\"]*\\)\""        ; FROM: The search regexp.
     "\\\\emph{\\1}"           ; TO: The replacement string.
     t                         ; QUERY-FLAG: t means ask for each.
     t                         ; REGEXP-FLAG: t means FROM is a regexp.
     nil                       ; DELIMITED-FLAG: nil as we're not selecting boundaries.
     nil                       ; REPEAT-COUNT
     ;; If a region is active, pass its boundaries. Otherwise, pass nil.
     (if (use-region-p) (region-beginning)) ; START position
     (if (use-region-p) (region-end)))))    ; END position

(defun replace-quotes-with-emph ()
  "Replace all occurrences of \"text\" with \\emph{text} in region or buffer."
  (interactive)
  (let ((start (if (use-region-p) (region-beginning) (point-min)))
        (end (if (use-region-p) (region-end) (point-max))))
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (while (re-search-forward "\"\\([^\"]*\\)\"" nil t)
        (replace-match "\\\\emph{\\1}")))))

(defun insert-shuffleanswers ()
  "Insert <shuffleanswers>true</shuffleanswers> after each </questiontext> line."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^\\s-*</questiontext>" nil t)
      (let ((indent (progn (goto-char (match-beginning 0))
                           (current-indentation))))
        (goto-char (match-end 0))
        (end-of-line)
        (insert "\n" (make-string indent ?\s) "<shuffleanswers>true</shuffleanswers>")))))

(provide 'helpers)
;;; helpers.el ends here
