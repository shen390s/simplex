;;; simplex-ts-mode-test.el --- batch tests for simplex-ts-mode  -*- lexical-binding: t; -*-

;; Run with emacs/run-tests.sh, which compiles the grammar and sets
;; SIMPLEX_TS_LIB to the directory that holds the shared library:
;;
;;   emacs/run-tests.sh
;;
;; The tests check that the mode loads against the committed grammar, that the
;; grammar parses a document using the newer constructs without errors, and
;; that highlighting, imenu, outline and paragraph formatting work on it.

(setq treesit-extra-load-path
      (list (or (getenv "SIMPLEX_TS_LIB")
                (error "Set SIMPLEX_TS_LIB to the directory with libtree-sitter-simplex"))))
(load (expand-file-name "simplex-ts-mode.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defvar failures 0)

(defun check (name ok)
  (princ (format "  %s %s\n" (if ok "PASS" "FAIL") name))
  (unless ok (setq failures (1+ failures))))

(defun face-at (s)
  "Face(s) at the first occurrence of S in the buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward s)
    (get-text-property (match-beginning 0) 'face)))

(defun has-face (face s)
  (let ((f (face-at s)))
    (or (eq f face) (and (listp f) (memq face f)))))

(defun tree-has-error-p ()
  (treesit-search-subtree (treesit-buffer-root-node 'simplex)
                          (lambda (n) (treesit-node-check n 'has-error)) nil t))

(princ "simplex-ts-mode in Emacs batch mode\n")
(check "grammar library loads" (treesit-ready-p 'simplex t))

(with-temp-buffer
  (insert "=   Title\n\n"
          ".   **bold *em* x** and *em **b** y* and //a/b// and a literal _ mark.\n\n"
          "*   one\n**  two\n*** three\n\n"
          ">   a\n>\n>red\n>$  \\sum_{i=1}^n n^2\n>#  *\n>-  \n>   b\n\n"
          ".code\n    int x;\n\n"
          "----\n\n"
          "%   a comment paragraph\n\n"
          ".section   Aliased heading\n\n"
          ".   an *unclosed marker\n")
  (simplex-ts-mode)
  (font-lock-ensure)
  (check "mode is active" (eq major-mode 'simplex-ts-mode))
  (check "no ERROR nodes in the tree" (not (tree-has-error-p)))
  (check "heading marker highlighted" (has-face 'simplex-ts-marker-face "="))
  (check "deep list marker highlighted (***)" (has-face 'simplex-ts-marker-face "***"))
  (check "bold text is bold" (has-face 'bold "bold"))
  (check "emphasis nested in bold is italic" (has-face 'italic "em"))
  (check "bold nested in emphasis is bold" (has-face 'bold "b"))
  (check "small caps containing a slash highlighted" (has-face 'italic "a/b"))
  (check "raw math cell body uses the verbatim face"
         (has-face 'simplex-ts-verbatim-face "\\sum"))
  (check "raw verbatim cell body uses the verbatim face"
         (progn (goto-char (point-min)) (search-forward ">#  ")
                (has-face 'simplex-ts-verbatim-face "*\n>-")))
  (check "code block body uses the verbatim face"
         (has-face 'simplex-ts-verbatim-face "int x"))
  (check "horizontal rule marker highlighted" (has-face 'simplex-ts-marker-face "----"))
  (check "comment paragraph uses the comment face"
         (has-face 'font-lock-comment-face "a comment paragraph"))
  (check "word alias heading is a heading, not verbatim"
         (has-face 'simplex-ts-marker-face ".section"))
  (check "imenu builds an index"
         (and (condition-case e (funcall imenu-create-index-function)
                (error (princ (format "    imenu error: %S\n" e)) nil))
              t))
  (check "outline level of a heading"
         (progn (goto-char (point-min))
                (condition-case nil (numberp (funcall outline-level)) (error nil))))
  (check "a paragraph can be reformatted"
         (progn (goto-char (point-min)) (search-forward "literal")
                (condition-case e
                    (progn (simplex-ts-mode-format-paragraph-or-region
                            (line-beginning-position) (line-end-position))
                           t)
                  (error (princ (format "    format error: %S\n" e)) nil)))))

;; macros: definitions, uses with arguments, and the name in the imenu index
(with-temp-buffer
  (insert "define note\n    .   *Note:* %1 (%2)\n\n"
          "define tm inline latex\n    Simplex(TM)\n\n"
          "define tm html inline\n    Simplex(web)\n\n"
          "note Do not panic. | page 3\n\n"
          ".   We use \\tm{} and \\b{x|y} and \\alpha here.\n\n"
          ".   A bare \\tm end.\n")
  (simplex-ts-mode)
  (font-lock-ensure)
  (check "macro document has no ERROR nodes" (not (tree-has-error-p)))
  (check "define is a keyword" (has-face 'font-lock-keyword-face "define"))
  (check "the name of a macro is highlighted"
         (has-face 'font-lock-function-name-face "note"))
  (check "inline marks an inline macro" (has-face 'font-lock-keyword-face "inline"))
  (check "the text of a macro uses the verbatim face"
         (has-face 'simplex-ts-verbatim-face "Simplex(TM)"))
  (check "a use with arguments is a macro, not a symbol"
         (progn (goto-char (point-min)) (search-forward "We use ")
                (has-face 'font-lock-function-name-face "\\b")))
  (check "a symbol is still a symbol"
         (has-face 'font-lock-constant-face "\\alpha"))
  (check "a use of a macro of blocks is highlighted"
         (progn (goto-char (point-min)) (search-forward "\n\nnote")
                (has-face 'font-lock-function-name-face "note Do")))
  (check "a use of an inline macro without arguments is highlighted"
         (has-face 'font-lock-function-name-face "\\tm end"))
  (check "a name that is not defined stays a command or a symbol"
         (let ((inhibit-read-only t))
           (goto-char (point-max))
           (insert "\nnewpage\n\n.   \\beta and \\tmx\n")
           (font-lock-ensure)
           (and (has-face 'font-lock-builtin-face "newpage")
                (has-face 'font-lock-constant-face "\\beta")
                (has-face 'font-lock-constant-face "\\tmx"))))
  (check "a use before the definition is not highlighted"
         (let ((inhibit-read-only t))
           (goto-char (point-max))
           (insert "\nlater x\n\n.   \\late\n\ndefine later\n    .   x\n\n"
                   "define late inline\n    y\n")
           (font-lock-ensure)
           (and (not (has-face 'font-lock-function-name-face "later x"))
                (not (has-face 'font-lock-function-name-face "\\late\n")))))
  (check "imenu lists the macros"
         (let ((index (funcall imenu-create-index-function)))
           (and (assoc "Macro" index)
                (assoc "note" (cdr (assoc "Macro" index)))
                (assoc "tm" (cdr (assoc "Macro" index)))
                t)))
  (check "a macro definition is not reflowed"
         (progn (goto-char (point-min))
                (let ((before (buffer-string)))
                  (simplex-ts-mode-format-paragraph-or-region
                   (point-min) (line-end-position 2))
                  (string= before (buffer-string))))))

;; citations and the list of references
(with-temp-buffer
  (insert ".   See \\ref{eq:e} and \\eqref{eq:e}.\n")
  (simplex-ts-mode)
  (font-lock-ensure)
  (check "references of TeX have no ERROR nodes" (not (tree-has-error-p)))
  (check "\\ref{ is highlighted like a command"
         (progn (goto-char (point-min)) (search-forward "See ")
                (has-face 'font-lock-builtin-face "\\ref{")))
  (check "the label of \\eqref is a constant"
         (progn (goto-char (point-min)) (search-forward "\\eqref{")
                (has-face 'font-lock-constant-face "eq:e}"))))

(with-temp-buffer
  (insert "@bibliography refs\n\n"
          ".   See \\cite{knuth84,lamport94|chapter 2} and \\nocite{*} and \\cite{}.\n\n"
          "bibliography\n")
  (simplex-ts-mode)
  (font-lock-ensure)
  (check "citations have no ERROR nodes" (not (tree-has-error-p)))
  (check "the opening of a citation is highlighted"
         (has-face 'font-lock-builtin-face "\\cite{knuth84"))
  (check "the keys of a citation are constants"
         (has-face 'font-lock-constant-face "knuth84"))
  (check "the note of a citation is a string"
         (has-face 'font-lock-string-face "chapter 2"))
  (check "the keys of a nocite are highlighted too"
         (progn (goto-char (point-min)) (search-forward "\\nocite{")
                (has-face 'font-lock-constant-face "*}")))
  (check "the command bibliography is a keyword"
         (progn (goto-char (point-min)) (search-forward "\n\nbibliography")
                (has-face 'font-lock-keyword-face "bibliography\n"))))

;; the same kind of document with CR LF line endings parses without errors
(with-temp-buffer
  (insert "=   Title\r\n\r\n.   text *em* and **b**\r\n\r\n"
          "*   one\r\n**  two\r\n\r\n>   a\r\n>-  \r\n>   b\r\n")
  (simplex-ts-mode)
  (font-lock-ensure)
  (check "CR LF document has no ERROR nodes" (not (tree-has-error-p))))

(princ (format "%d failure(s)\n" failures))
(kill-emacs (if (zerop failures) 0 1))
