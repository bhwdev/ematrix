;; Replace obsolete `if-let'/`when-let' (Emacs 31) in the files given as arguments:
;;   scripts/emacs-batch -l scripts/starify.el FILES...
;; Replace obsolete `if-let'/`when-let' with `if-let*'/`when-let*' in FILES,
;; wrapping the single-binding shorthand (SYMBOL VALUEFORM) in a list.
(dolist (file command-line-args-left)
  (with-current-buffer (find-file-noselect file)
    (emacs-lisp-mode)
    (goto-char (point-min))
    (let ((count 0))
      (while (re-search-forward "(\\(if-let\\|when-let\\)[ \n]" nil t)
        (let ((name-end (1- (point)))
              (ppss (save-excursion (syntax-ppss (match-beginning 0)))))
          (unless (or (nth 3 ppss) (nth 4 ppss))
            ;; At the varlist.
            (skip-chars-forward " \t\n")
            (when (looking-at "(\\([^() \t\n]\\)")
              ;; Shorthand (SYMBOL VALUEFORM): wrap it.
              (let ((start (point)))
                (forward-sexp)
                (insert ")")
                (goto-char start)
                (insert "(")))
            (goto-char name-end)
            (insert "*")
            (setq count (1+ count)))))
      (save-buffer)
      (message "%s: %d" file count))))
