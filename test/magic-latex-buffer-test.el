;;; magic-latex-buffer-test.el --- Tests for Magic LaTeX -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-2.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Behavioral-contract tests for Magic LaTeX's filtered regexp search.
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'magic-latex-buffer)

(defun ml-test/reference-search-regexp
    (regex &optional bound backward point-safe)
  "Original recursive implementation of `ml/search-regexp'."
  (ml/safe-excursion
   (let ((case-fold-search nil))
     (if backward
         (search-backward-regexp regex bound)
       (search-forward-regexp regex bound)))
   (or (save-match-data
         (save-excursion
           (and (goto-char (match-beginning 0))
                (not (and point-safe
                          (< (point) ml/jit-point)
                          (< ml/jit-point (match-end 0))))
                (looking-back "\\([^\\\\]\\|^\\)\\(\\\\\\\\\\)*" (point-min))
                (not (ml/skip-comments-and-verbs backward)))))
       (ml-test/reference-search-regexp
        regex bound backward point-safe))))

(defun ml-test/search-outcome (search regex backward point-safe)
  "Capture the observable result of calling SEARCH."
  (condition-case error-data
      (let ((value (funcall search regex nil backward point-safe)))
        (list 'success value (point) (match-data t) (match-string 0)))
    (error
     (list 'error (car error-data) (error-message-string error-data) (point)))))

(defun ml-test/compare-searches
    (content regex start jit-point &optional backward point-safe ignored-range)
  "Compare reference and iterative searches over CONTENT from START."
  (with-temp-buffer
    (insert content)
    (when ignored-range
      (put-text-property (car ignored-range) (cdr ignored-range)
                         'face 'font-lock-comment-face))
    (let ((ml/jit-point jit-point))
      (goto-char start)
      (let ((reference
             (ml-test/search-outcome
              #'ml-test/reference-search-regexp regex backward point-safe)))
        (goto-char start)
        (should
         (equal reference
                (ml-test/search-outcome
                 #'ml/search-regexp regex backward point-safe)))))))

(ert-deftest ml-test/search-regexp-preserves-reference-contract ()
  (let ((alpha "\\\\alpha\\>"))
    ;; Forward and backward matches.
    (ml-test/compare-searches "\\alpha and \\alpha" alpha 1 1)
    (ml-test/compare-searches "\\alpha and \\alpha" alpha 18 1 t)
    ;; Escaped matches are skipped in both directions.
    (ml-test/compare-searches "\\\\alpha then \\alpha" alpha 1 1)
    (ml-test/compare-searches "\\alpha then \\\\alpha" alpha 20 1 t)
    ;; A match containing the JIT point is skipped.
    (ml-test/compare-searches "\\alpha then \\alpha" alpha 1 4 nil t)
    ;; Fontified comments and verbatim regions are skipped.
    (ml-test/compare-searches
     "x\\alpha then \\alpha" alpha 1 1 nil nil '(1 . 8))
    ;; Ordinary failure and invalid regexps preserve the original behavior.
    (ml-test/compare-searches "\\\\alpha" alpha 1 1)
    (ml-test/compare-searches "text" "[" 3 1)))

(ert-deftest ml-test/search-regexp-handles-backslash-parity ()
  (with-temp-buffer
    (let (one three)
      (dolist (count '(1 2 3 4))
        (let ((begin (point)))
          (insert (make-string count ?\\) "alpha ")
          (pcase count
            (1 (setq one begin))
            (3 (setq three (+ begin 2))))))
      (let ((ml/jit-point (point-min)))
        (goto-char (point-min))
        (should (ml/search-regexp "\\\\alpha\\>"))
        (should (= one (match-beginning 0)))
        (should (ml/search-regexp "\\\\alpha\\>"))
        (should (= three (match-beginning 0)))
        (should-error (ml/search-regexp "\\\\alpha\\>"))))))

(ert-deftest ml-test/search-regexp-noerror-reports-ordinary-failure ()
  (with-temp-buffer
    (insert "plain text")
    (goto-char (point-min))
    (let ((ml/jit-point (point-min)))
      (should-not (ml/search-regexp-noerror "\\\\alpha\\>")))))

(ert-deftest ml-test/search-regexp-handles-many-rejected-matches ()
  (with-temp-buffer
    (dotimes (_ 2000)
      (insert "\\\\alpha "))
    (let ((expected (point)))
      (insert "\\alpha")
      (goto-char (point-min))
      (let ((ml/jit-point (point-min)))
        (should (ml/search-regexp "\\\\alpha\\>"))
        (should (= expected (match-beginning 0)))))))

(ert-deftest ml-test/skip-blocks-preserves-match-data ()
  (with-temp-buffer
    (insert "{outer {inner} tail}")
    (goto-char (point-min))
    (set-match-data '(1 1))
    (should (ml/skip-blocks 0))
    (should (= (point) (point-max)))
    (should (equal '(1 1) (match-data t)))))

(defconst ml-test/root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defconst ml-test/fixture
  (expand-file-name "test/fixtures/large-document.tex" ml-test/root))

(defun ml-test/reference-prettify-symbols (beg end)
  "Run the original one-regexp-per-symbol implementation from BEG to END."
  (dolist (symbol ml/symbols)
    (save-excursion
      (goto-char beg)
      (let ((regex (car symbol)))
        (while (ignore-errors (ml/search-regexp regex end nil t))
          (let* ((old-overlay
                  (ml/overlay-at
                   (match-beginning 0) 'category 'ml/ov-pretty))
                 (priority-base
                  (and old-overlay
                       (or (overlay-get old-overlay 'priority) 1)))
                 (old-display
                  (and old-overlay (overlay-get old-overlay 'display))))
            (unless (stringp old-display)
              (ml/make-pretty-overlay
               (match-beginning 0) (match-end 0)
               'priority (when old-overlay (1+ priority-base))
               'display
               (propertize
                (eval (cdr symbol)) 'display old-display)))))))))

(defun ml-test/symbol-snapshot (prettifier content)
  "Run PRETTIFIER over CONTENT and return canonical symbol overlays."
  (with-temp-buffer
    (insert content)
    (setq buffer-file-name "magic-latex-symbol-parity.tex")
    (latex-mode)
    (font-lock-mode 1)
    (magic-latex-buffer 1)
    (font-lock-ensure)
    (remove-overlays)
    (let ((ml/jit-point (point-max)))
      (set-syntax-table ml/syntax-table)
      (goto-char (point-min))
      (funcall prettifier (point-min) (point-max))
      (sort
       (mapcar
        (lambda (overlay)
          (list
           (overlay-start overlay)
           (overlay-end overlay)
           (buffer-substring-no-properties
            (overlay-start overlay) (overlay-end overlay))
           (format "%S" (overlay-get overlay 'display))
           (format "%S" (overlay-get overlay 'priority))))
        (cl-remove-if-not
         (lambda (overlay)
           (eq (overlay-get overlay 'category) 'ml/ov-pretty))
         (overlays-in (point-min) (point-max))))
       (lambda (left right)
         (or (< (car left) (car right))
             (and (= (car left) (car right))
                  (< (cadr left) (cadr right)))))))))

(ert-deftest ml-test/symbol-plan-preserves-every-rule ()
  (let* ((ordered (ml/build-ordered-symbol-plan))
         (ordered-rules
          (apply
           #'+
           (mapcar
            (lambda (segment)
              (if (eq 'exact (car segment))
                  (hash-table-count (nth 2 segment))
                1))
            ordered)))
         (default-plan (ml/build-symbol-plan)))
    (should (= (length ml/symbols) ordered-rules))
    (should (< (length ordered) (length ml/symbols)))
    (should (< (length default-plan) 10))))

(ert-deftest ml-test/symbol-plan-specializes-only-built-in-table ()
  (let ((plan (ml/build-symbol-plan)))
    (should (= 4 (cl-count 'exact plan :key #'car)))
    (should (eq 'exact (car (car plan)))))
  (let* ((ml/symbols (append ml/symbols '(("\\\\foo\\>" . "F"))))
         (plan (ml/build-symbol-plan)))
    (should (eq 'regexp (car (car plan))))))

(ert-deftest ml-test/default-symbol-plan-matches-reference-on-all-batched-rules ()
  (let ((content
         (concat
          ;; Negated alternations
          "$\\not\\le \\not\\leq \\not\\ge \\not\\geq \\not\\bowtie \\not\\Join$\n"
          ;; Decoration commands
          "\\textmd{a} \\textrm{a} \\textsf{a} \\texttt{a} "
          "\\mathmd{a} \\mathrm{a} \\mathsf{a} \\mathtt{a} \\verb|a|\n"
          "\\emph{a} \\textit{a} \\textsl{a} \\mathit{a} \\mathsl{a}\n"
          "\\bm{a} \\boldsymbol{a} \\pmb{a} \\textbf{a} \\textsc{a} \\textup{a}\n"
          ;; Word alternations & duplicate \wp
          "$\\le \\leq \\ge \\geq \\bowtie \\Join \\minus \\setminus "
          "\\cup \\bigcup \\cap \\bigcap \\sqcup \\bigsqcup \\sqcap \\bigsqcap "
          "\\uplus \\biguplus \\neg \\lnot \\wedge \\bigwedge \\vee \\bigvee "
          "\\odot \\bigodot \\otimes \\bigotimes \\oplus \\bigoplus "
          "\\surd \\sqrt \\wp \\epsilon \\varepsilon \\theta \\vartheta "
          "\\pi \\varpi \\rho \\varrho \\sigma \\varsigma \\phi \\varphi$\n"
          ;; Other word alternations
          "\\item \\bibitem \\cite{a} \\Cite{a} \\footnote{a} \\footnotemark "
          "\\hspace{1em} \\hskip 1em \\quad \\qquad \\newline "
          "\\lbrace \\rbrace \\lBrack \\rBrack \\backslash \\textbackslash "
          "\\qed \\Box \\dag \\dagger \\ddag \\ddagger\n"
          ;; Non-word literals and backslash interactions
          "a~b a\\,b a\\;b a\\ b a\\\\b \\$ \\% \\# \\_ a&b "
          "\\{ \\} \\| \\double[ \\double] \\\\\\$ \\\\alpha\n"
          ;; Remaining literal regexps
          "\\div) \\rgroup \\texistregistered?\n"
          ;; All 12 accent rules (including duplicate `\` syntax)
          "$\\mathbb{R} \\vec{x} \\tilde{x} \\~{x} \\bar{x} \\={x} "
          "\\dot{x} \\.{x} \\hat{x} \\^{x} \\acute{a} \\'{a} "
          "\\\"{a} \\H{a} \\ddot{a} \\grave{a} \\`{a} \\check{a} \\breve{a} \\r{a}$\n")))
    (should
     (equal (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
            (ml-test/symbol-snapshot #'ml/prettify-symbols content)))))

(ert-deftest ml-test/prettify-symbols-handles-partial-region-escaped-backslash ()
  (with-temp-buffer
    (insert "\\\\\\")
    (insert "%")
    (latex-mode)
    (font-lock-mode 1)
    (magic-latex-buffer 1)
    (font-lock-ensure)
    (remove-overlays)
    (let ((ml/jit-point (point-max)))
      ;; Starting at the second backslash in \\\% must still prettify \%.
      (ml/prettify-symbols 2 (point-max))
      (let ((ovs (cl-remove-if-not
                  (lambda (ov) (eq (overlay-get ov 'category) 'ml/ov-pretty))
                  (overlays-in (point-min) (point-max)))))
        (should (= 1 (length ovs)))
        (should (= 3 (overlay-start (car ovs))))
        (should (= 5 (overlay-end (car ovs))))
        (should (equal "％" (overlay-get (car ovs) 'display))))))
  ;; Starting at the second backslash in \\\newline must still prettify \newline.
  (with-temp-buffer
    (insert "\\\\\\newline")
    (latex-mode)
    (font-lock-mode 1)
    (magic-latex-buffer 1)
    (font-lock-ensure)
    (remove-overlays)
    (let ((ml/jit-point (point-max)))
      (ml/prettify-symbols 2 (point-max))
      (let ((ovs (cl-remove-if-not
                  (lambda (ov) (eq (overlay-get ov 'category) 'ml/ov-pretty))
                  (overlays-in (point-min) (point-max)))))
        (should (= 1 (length ovs)))
        (should (= 3 (overlay-start (car ovs))))
        (should (= 11 (overlay-end (car ovs))))
        (should (equal "⏎" (overlay-get (car ovs) 'display)))))))

(ert-deftest ml-test/symbol-plan-edge-cases ()
  ;; Reject top-level \| and empty branches in command expansion.
  (should-not (ml/expand-command-sources '("\\\\foo\\|bar\\>" . "x")))
  (should-not (ml/expand-command-sources '("\\\\\\(?:foo\\|\\)\\>" . "x")))
  ;; Every entry in `ml/accents' is covered by `ml/default-accent-segment'.
  (let* ((accent-seg (ml/default-accent-segment))
         (accent-rx (cadr accent-seg))
         (accent-tbl (nth 2 accent-seg))
         (accent-samples '("\\mathbb{R}" "\\vec{x}" "\\tilde{x}" "\\~{x}" "\\bar{x}"
                           "\\={x}" "\\dot{x}" "\\.{x}" "\\hat{x}" "\\^{x}"
                           "\\acute{a}" "\\'{a}" "\\\"{a}" "\\H{a}" "\\ddot{a}"
                           "\\grave{a}" "\\`{a}" "\\check{a}" "\\breve{a}" "\\r{a}")))
    (should (= (length ml/accents) 12))
    (dolist (entry ml/accents)
      (should (cl-some (lambda (s) (string-match-p (car entry) s)) accent-samples)))
    (dolist (sample accent-samples)
      (should (string-match accent-rx sample))
      (should (functionp (gethash (match-string 1 sample) accent-tbl)))))
  ;; `ml/jit-point' inside a combined segment match skips prettifying that match.
  (with-temp-buffer
    (insert "$\\alpha \\vec{x} \\%$")
    (latex-mode)
    (font-lock-mode 1)
    (magic-latex-buffer 1)
    (font-lock-ensure)
    (remove-overlays)
    (let ((ml/jit-point 11)) ; inside \vec{x}
      (ml/prettify-symbols (point-min) (point-max))
      (let ((texts (mapcar (lambda (ov)
                             (buffer-substring-no-properties
                              (overlay-start ov) (overlay-end ov)))
                           (cl-remove-if-not
                            (lambda (ov) (eq (overlay-get ov 'category) 'ml/ov-pretty))
                            (overlays-in (point-min) (point-max))))))
        (should (member "\\alpha" texts))
        (should (member "\\%" texts))
        (should-not (member "\\vec{x}" texts)))))
  ;; A build error must not poison `ml/symbol-plan-source'.
  (let ((ml/symbol-plan-source nil)
        (ml/symbol-plan-cache nil))
    (cl-letf (((symbol-function 'ml/build-symbol-plan)
               (lambda () (error "boom"))))
      (should-error (ml/symbol-plan))
      (should-not ml/symbol-plan-source))))

(ert-deftest ml-test/segmented-symbols-match-reference-on-generic-fixture ()
  (let ((content (with-temp-buffer
                   (insert-file-contents ml-test/fixture)
                   (buffer-string))))
    (let ((snapshot (ml-test/symbol-snapshot #'ml/prettify-symbols content)))
      (should (> (string-bytes content) (* 120 1024)))
      (dolist (source '("\\alpha" "\\sum" "\\mathbb{R}" "\\vec{x}" "~"))
        (should (cl-find source snapshot :key #'caddr :test #'equal)))
      (should
       (equal (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
              snapshot)))))

(ert-deftest ml-test/comments-and-verbatim-remain-literal ()
  (let ((snapshot
         (ml-test/symbol-snapshot
           #'ml/prettify-symbols
          (concat
           "Visible: $\\alpha$.\n"
           "% Hidden: \\alpha.\n"
           "\\begin{verbatim}\n\\alpha\n\\end{verbatim}\n"))))
    (should (= 1 (cl-count "\\alpha" snapshot :key #'caddr :test #'equal)))))

(ert-deftest ml-test/symbol-plan-preserves-overlapping-rule-order ()
  (dolist
      (symbols
       '((("\\\\f\\(?:oo\\)\\>" . "regexp-first")
          ("\\\\foo\\>" . "exact-second"))
         (("\\\\foo\\>" . "exact-first")
          ("\\\\f\\(?:oo\\)\\>" . "regexp-second"))
         (("\\\\foo\\>" . "duplicate-first")
          ("\\\\foo\\>" . "duplicate-second"))
         (("\\\\\\([[:alpha:]]+\\)\\>" . (upcase (match-string 1)))
          ("\\\\foo\\>" . "exact-after-capture"))))
    (let ((ml/symbols symbols)
          (ml/symbol-plan-cache nil)
          (ml/symbol-plan-source nil)
          (content "\\foo \\\\foo % \\foo\n\\begin{verbatim}\\foo\\end{verbatim}\n"))
      (should
       (equal
        (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
        (ml-test/symbol-snapshot #'ml/prettify-symbols content))))))

(ert-deftest ml-test/symbol-plan-tracks-in-place-edits ()
  ;; Start each case with a populated cache, then edit without replacing
  ;; the top-level list.  Include destructive string edits as well as conses.
  (dolist (edit
           (list
            (lambda () (setcar (car ml/symbols) "\\\\bar\\>"))
            (lambda () (aset (caar ml/symbols) 2 ?b))
            (lambda () (setcar ml/symbols
                              (cons "\\\\foo\\>" "replacement")))
            (lambda () (setcdr (car ml/symbols) "new display"))
            (lambda () (setcdr ml/symbols
                              (list (cons "\\\\bar\\>" "added"))))))
    (let ((ml/symbols (list (cons (copy-sequence "\\\\foo\\>") "original")))
          (ml/symbol-plan-source nil)
          (ml/symbol-plan-cache nil))
      (ml/symbol-plan)
      (funcall edit)
      (should (equal (mapcar #'cadr (ml/symbol-plan))
                     (mapcar #'cadr (ml/build-symbol-plan))))
      (let ((content "\\foo \\bar \\boo"))
        (should
         (equal
          (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
          (ml-test/symbol-snapshot #'ml/prettify-symbols content)))))))

(ert-deftest ml-test/symbol-plan-reuses-unchanged-cache ()
  (let ((ml/symbols (list (cons "\\\\foo\\>" "display")))
        (ml/symbol-plan-source nil)
        (ml/symbol-plan-cache nil))
    (let ((plan (ml/symbol-plan)))
      (should (eq plan (ml/symbol-plan))))))

(defmacro ml-test/with-reference-search (&rest body)
  "Run BODY with every `ml/search-regexp' call routed to the original search."
  `(cl-letf (((symbol-function 'ml/search-regexp)
              #'ml-test/reference-search-regexp))
     ,@body))

(defconst ml-test/reference-block-commands
  (let ((tiny (ml/block-matcher "\\\\tiny\\>" nil nil))
        (script (ml/block-matcher "\\\\scriptsize\\>" nil nil))
        (footnote (ml/block-matcher "\\\\footnotesize\\>" nil nil))
        (small (ml/block-matcher "\\\\small\\>" nil nil))
        (large (ml/block-matcher "\\\\large\\>" nil nil))
        (llarge (ml/block-matcher "\\\\Large\\>" nil nil))
        (xlarge (ml/block-matcher "\\\\LARGE\\>" nil nil))
        (huge (ml/block-matcher "\\\\huge\\>" nil nil))
        (hhuge (ml/block-matcher "\\\\Huge\\>" nil nil))
        (type (ml/block-matcher "\\\\tt\\>" nil nil))
        (italic (ml/block-matcher "\\\\\\(?:em\\|it\\|sl\\)\\>" nil nil))
        (bold (ml/block-matcher "\\\\bf\\(?:series\\)?\\>" nil nil))
        (color (ml/block-matcher "\\\\color" nil 1)))
    `((,tiny . 'ml/tiny)
      (,script . 'ml/script)
      (,footnote . 'ml/footnote)
      (,small . 'ml/small)
      (,large . 'ml/large)
      (,llarge . 'ml/llarge)
      (,xlarge . 'ml/xlarge)
      (,huge . 'ml/huge)
      (,hhuge . 'ml/hhuge)
      (,type . 'ml/type)
      (,italic . 'italic)
      (,bold . 'bold)
      (,color . (let ((col (match-string 2)))
                  (cond ((string= col "black") 'ml/black)
                        ((string= col "white") 'ml/white)
                        ((string= col "red") 'ml/red)
                        ((string= col "green") 'ml/green)
                        ((string= col "blue") 'ml/blue)
                        ((string= col "cyan") 'ml/cyan)
                        ((string= col "magenta") 'ml/magenta)
                        ((string= col "yellow") 'ml/yellow))))))
  "The original (MATCHER . FACE) alist driving the reference highlighter.")

(defun ml-test/reference-jit-block-highlighter (_ end)
  "Run the original one-pass-per-command block highlighter to END."
  (when magic-latex-enable-block-highlight
    (ml-test/with-reference-search
     (condition-case nil
         (progn (ml/skip-blocks 1 nil t) (point))
       (error (goto-char 1)))
     (ml/remove-block-overlays (point) end)
     (dolist (command ml-test/reference-block-commands)
       (save-excursion
         (while (funcall (car command) end)
           (ml/make-block-overlay (match-beginning 0) (match-end 0)
                                  (match-beginning 1) (match-end 1)
                                  'face (eval (cdr command)))))))))

(defun ml-test/block-snapshot (highlighter content)
  "Run HIGHLIGHTER over CONTENT and capture block rendering semantics."
  (with-temp-buffer
    (insert content)
    (setq buffer-file-name "magic-latex-block-parity.tex")
    (latex-mode)
    (font-lock-mode 1)
    (magic-latex-buffer 1)
    (font-lock-ensure)
    (remove-overlays)
    (let ((ml/jit-point (point-max))
          (magic-latex-enable-block-align nil))
      (set-syntax-table ml/syntax-table)
      (goto-char (point-min))
      (funcall highlighter (point-min) (point-max))
      (list
       (sort
        (mapcar
         (lambda (overlay)
           (let ((partner (overlay-get overlay 'partner)))
             (list
              (overlay-start overlay)
              (overlay-end overlay)
              (buffer-substring-no-properties
               (overlay-start overlay) (overlay-end overlay))
              (overlay-start partner)
              (overlay-end partner)
              (format "%S" (overlay-get partner 'face)))))
         (cl-remove-if-not
          (lambda (overlay)
            (eq (overlay-get overlay 'category) 'ml/ov-block))
          (overlays-in (point-min) (point-max))))
        (lambda (left right)
          (or (< (car left) (car right))
              (and (= (car left) (car right))
                   (< (cadr left) (cadr right))))))
       (cl-loop for position from (point-min) below (point-max)
                collect (format "%S" (get-char-property position 'face)))))))

(ert-deftest ml-test/block-highlighter-preserves-nesting-and-command-order ()
  (let ((content
         (concat
          "{\\large outer {\\bfseries bold {\\color{blue} blue}} tail}\n"
          "{\\small one \\large two \\bfseries three}\n"
          "{\\tiny a} {\\scriptsize b} {\\footnotesize c} {\\small d} "
          "{\\large e} {\\Large f} {\\LARGE g} {\\huge h} {\\Huge i} "
          "{\\tt j} {\\em k} {\\it l} {\\sl m} {\\bf n} "
          "{\\bfseries o} {\\color{black} p} {\\color{white} q} "
          "{\\color{red} r} {\\color{green} s} {\\color{blue} t} "
          "{\\color{cyan} u} {\\color{magenta} v} {\\color{yellow} w} "
          "{\\color{purple} unsupported} {\\color{tiny} not-a-size} "
          "% \\large ignored\n"
          "{\\colorbox{red}{not-a-declaration}} {\\color missing-braces} "
          "{\\large unterminated\n"
          "\\\\large escaped\n")))
    (should
     (equal
      (ml-test/block-snapshot
       #'ml-test/reference-jit-block-highlighter content)
      (ml-test/block-snapshot #'ml/jit-block-highlighter content)))))

(ert-deftest ml-test/block-highlighter-matches-reference-on-generic-fixture ()
  (let ((content (with-temp-buffer
                   (insert-file-contents ml-test/fixture)
                   (buffer-string))))
    (should
     (equal
      (ml-test/block-snapshot
       #'ml-test/reference-jit-block-highlighter content)
      (ml-test/block-snapshot #'ml/jit-block-highlighter content)))))

(ert-deftest ml-test/negated-symbols-match-reference-on-dense-input ()
  (let ((content
         (concat
          "$\\not\\subset \\not \\supseteq \\not\n\\in "
          "\\not\\rightarrow \\not \\Leftrightarrow$ "
          "\\\\not\\subset % \\not\\supset\n"
          ;; Commands that continue past a word boundary, and rules
          ;; that are not a plain negated command.
          "$\\not\\subset@x \\not\\in_1 \\not\\to1 "
          "\\not\\le \\not \\geq \\not\\bowtie \\not \\Join$\n")))
    (should
     (equal
      (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
      (ml-test/symbol-snapshot #'ml/prettify-symbols content)))))

(ert-deftest ml-test/lhd-is-prettified ()
  (should
   (equal '("\\lhd" "\\not\\lhd")
          (mapcar #'caddr
                  (ml-test/symbol-snapshot
                   #'ml/prettify-symbols "$\\lhd \\not\\lhd$")))))

(ert-deftest ml-test/search-regexp-handles-narrowed-point-min ()
  (with-temp-buffer
    (insert "% comment\n\\textbf{bold}\n")
    (put-text-property (point-min) (point-max) 'face 'font-lock-comment-face)
    (let ((start (save-excursion (goto-char (point-min))
                                 (search-forward "\\textbf")
                                 (match-beginning 0))))
      (narrow-to-region start (point-max))
      (goto-char (point-min))
      (let ((ml/jit-point (point-max)))
        (should (ml/search-regexp-noerror "\\\\textbf\\>" (point-max)))
        (should (= (point-min) (match-beginning 0)))))))

(ert-deftest ml-test/matchers-are-iterative-and-restore-point ()
  (with-temp-buffer
    (dotimes (_ 2000)
      (insert "\\textbf no-brace "))
    (let ((expected (point))
          (matcher (ml/command-matcher "\\\\textbf\\>" nil 1))
          (ml/jit-point (point-min)))
      (insert "\\textbf{ok}")
      (goto-char (point-min))
      (should (funcall matcher (point-max)))
      (should (= expected (match-beginning 0)))
      (should (equal "ok" (match-string 1)))
      (let ((pos (point)))
        (should-not (funcall matcher (point-max)))
        (should (= pos (point)))
        (should-error (ml/search-command "\\\\textbf\\>" nil 1 nil (point-max)))
        (should (= pos (point))))))
  (with-temp-buffer
    (dotimes (_ 2000)
      (insert "\\color no-brace "))
    (let ((expected (point))
          (matcher (ml/block-matcher "\\\\color" nil 1))
          (ml/jit-point (point-min)))
      (insert "{\\color{red} text}")
      (goto-char (point-min))
      (should (funcall matcher (point-max)))
      (should (= (1+ expected) (match-beginning 0)))
      (should (equal "red" (match-string 2)))
      (should (equal " text" (match-string 1)))
      (let ((pos (point)))
        (should-not (funcall matcher (point-max)))
        (should (= pos (point)))
        (should-error (ml/search-block "\\\\color" nil 1 nil (point-max)))
        (should (= pos (point))))))
  (with-temp-buffer
    (insert "a_{unterminated b_2")
    (let ((ml/jit-point (point-min)))
      (goto-char (point-min))
      (should (ml/search-suscript-noerror nil (point-max)))
      (should (equal "_" (match-string 0)))
      (should (equal "2" (match-string 1)))
      (let ((pos (point)))
        (should-not (ml/search-suscript-noerror nil (point-max)))
        (should (= pos (point)))
        (should-error (ml/search-suscript nil (point-max)))
        (should (= pos (point))))))
  (with-temp-buffer
    (insert "{\\large inside}\ntrailing outside narrow\n")
    (let ((matcher (ml/block-matcher "\\\\large\\>" nil nil))
          (ml/jit-point (point-min)))
      (narrow-to-region 1 14)
      (goto-char (point-min))
      (should (funcall matcher (point-max)))
      (should (= (point-max) (match-end 1))))))

(ert-deftest ml-test/apply-symbol-preserves-match-bounds-across-eval ()
  (let ((ml/symbols '(("\\\\foo\\>" .
                       (if (string-match "foo" (match-string 0)) "F" "other"))))
        (ml/symbol-plan-cache nil)
        (ml/symbol-plan-source nil)
        (content "before \\foo after"))
    (should
     (equal (ml-test/symbol-snapshot #'ml-test/reference-prettify-symbols content)
            (ml-test/symbol-snapshot #'ml/prettify-symbols content)))))

(ert-deftest ml-test/overlay-at-selects-highest-priority-without-sorting ()
  (with-temp-buffer
    (insert "abcdef")
    (let ((other (make-overlay 1 6))
          (no-prio (make-overlay 1 6))
          (low (make-overlay 1 6))
          (high (make-overlay 1 6)))
      (overlay-put other 'category 'other)
      (overlay-put other 'priority 999)
      (overlay-put no-prio 'category 'ml/ov-pretty)
      (overlay-put low 'category 'ml/ov-pretty)
      (overlay-put low 'priority 1)
      (overlay-put high 'category 'ml/ov-pretty)
      (overlay-put high 'priority 5)
      (should (eq high (ml/overlay-at 3 'category 'ml/ov-pretty)))
      (delete-overlay high)
      (should (eq low (ml/overlay-at 3 'category 'ml/ov-pretty)))
      (delete-overlay low)
      (should (eq no-prio (ml/overlay-at 3 'category 'ml/ov-pretty)))
      (delete-overlay no-prio)
      (should-not (ml/overlay-at 3 'category 'ml/ov-pretty)))))

(ert-deftest ml-test/make-pretty-overlay-shares-hook-and-deletes-on-edit ()
  (with-temp-buffer
    (insert "\\alpha \\beta")
    (let ((ov1 (ml/make-pretty-overlay 1 7 'display "α"))
          (ov2 (ml/make-pretty-overlay 8 13 'display "β")))
      (should (eq (overlay-get ov1 'modification-hooks)
                  (overlay-get ov2 'modification-hooks)))
      (goto-char 3)
      (insert "x")
      (should-not (overlay-buffer ov1))
      (should (overlay-buffer ov2))
      (goto-char (overlay-start ov2))
      (insert "y")
      (should-not (overlay-buffer ov2)))))

(ert-deftest ml-test/post-command-function-handles-percent-and-disabled-echo ()
  (with-temp-buffer
    (insert "\\%")
    (ml/make-pretty-overlay 1 3 'display "％")
    (goto-char 1)
    (let ((inhibit-message t)
          (magic-latex-enable-minibuffer-echo t))
      (should (equal "\\%" (ml/post-command-function))))
    (let ((magic-latex-enable-minibuffer-echo nil))
      (cl-letf (((symbol-function 'ml/overlay-at)
                 (lambda (&rest _) (error "should not be called"))))
        (should-not (ml/post-command-function))))))

;;; magic-latex-buffer-test.el ends here
