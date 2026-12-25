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

(ert-deftest ml-test/skip-blocks-handles-many-siblings-and-errors ()
  (with-temp-buffer
    (insert "\\begin{document}\n")
    (let ((doc-start (point-min)))
      (dotimes (_ 2000)
        (insert "{x} "))
      (let ((tail (point)))
        (insert "\n\\end{document}\n")
        ;; Forward across >2000 sibling blocks without exceeding eval depth.
        (goto-char (1+ doc-start))
        (should (ml/skip-blocks 1 t))
        (should (looking-at-p "\\\\end{document}"))
        ;; Backward across >2000 sibling blocks back to \begin{document}.
        (goto-char tail)
        (should (ml/skip-blocks 1 nil t))
        (should (= (point) doc-start))
        ;; Bound stops the backward scan and restores point.
        (goto-char tail)
        (should-not (ml/skip-blocks-noerror 1 nil t nil (- tail 100)))
        (should (= (point) tail))
        ;; Unmatched and unexpected errors preserve point.
        (goto-char tail)
        (should-error (ml/skip-blocks 1 nil t nil (- tail 100)))
        (should (= (point) tail)))))
  (with-temp-buffer
    (insert "}")
    (goto-char (point-min))
    (should-not (ml/skip-blocks-noerror 0))
    (should (= (point) (point-min)))
    (let ((err (should-error (ml/skip-blocks 0))))
      (should (equal "unexpected end-of-block" (error-message-string err))))
    (should (= (point) (point-min)))))

(ert-deftest ml-test/jit-block-highlighter-stays-local-at-top-level ()
  (with-temp-buffer
    (insert "\\begin{document}\n")
    (let ((early-beg (point)))
      (insert "{\\large early}\n")
      (let ((early-end (point)))
        (dotimes (_ 300)
          (insert "Plain paragraph text with {braces} and more words.\n"))
        (let ((late-beg (point)))
          (insert "{\\color{blue} late}\n")
          (let ((late-end (point)))
            (insert "{\\large line1\n")
            (let ((inside-beg (point)))
              (insert "line2\n")
              (let ((inside-end (point)))
                (insert "line3}\n\\end{document}\n")
                (latex-mode)
                (font-lock-mode 1)
                (magic-latex-buffer 1)
                (font-lock-ensure)
                (remove-overlays)
                (let ((ml/jit-point (point-max)))
                  ;; Highlight only the early block first.
                  (ml/jit-block-highlighter early-beg early-end)
                  (let ((early-ov (ml/overlay-at (+ early-beg 1) 'category 'ml/ov-block)))
                    (should early-ov)
                    ;; Highlighting a far top-level chunk near EOF preserves early-ov.
                    (ml/jit-block-highlighter late-beg late-end)
                    (should (overlay-buffer early-ov))
                    (should (ml/overlay-at (+ late-beg 1) 'category 'ml/ov-block))
                    ;; Highlighting inside a local block DOES back up to its opener.
                    (ml/jit-block-highlighter inside-beg inside-end)
                    (should (eq 'ml/large (get-char-property inside-beg 'face))))))))))))
  ;; Top-level declaration right after \begin{document} is picked up within lookback.
  (with-temp-buffer
    (insert "\\begin{document}\n\\large\n")
    (let ((hello-beg (point)))
      (insert "hello\n")
      (let ((hello-end (point)))
        (insert "\\end{document}\n")
        (latex-mode)
        (font-lock-mode 1)
        (magic-latex-buffer 1)
        (font-lock-ensure)
        (remove-overlays)
        (let ((ml/jit-point (point-max)))
          (ml/jit-block-highlighter hello-beg hello-end)
          (should (eq 'ml/large (get-char-property hello-beg 'face)))))))
  ;; Inserting a closing brace >5000 chars into an already-highlighted block
  ;; refreshes the enclosing overlay and removes the stale face after the brace.
  (with-temp-buffer
    (insert "{\\large\n")
    (dotimes (_ 200)
      (insert "Long text inside an already highlighted large block.\n"))
    (let ((split-pos (point)))
      (insert "after split text\n}\n")
      (latex-mode)
      (font-lock-mode 1)
      (magic-latex-buffer 1)
      (font-lock-ensure)
      (remove-overlays)
      (let ((ml/jit-point (point-max)))
        (ml/jit-block-highlighter (point-min) (point-max))
        (should (eq 'ml/large (get-char-property (+ split-pos 2) 'face)))
        (goto-char split-pos)
        (insert "}\n")
        (ml/jit-block-highlighter (- split-pos 10) (+ split-pos 20))
        (should-not (eq 'ml/large (get-char-property (+ split-pos 3) 'face))))))
  ;; Bare declaration right above target works even when \begin{document} is >5000 chars away,
  ;; and in standalone fragments without \begin{document}.
  (dolist (with-doc '(t nil))
    (with-temp-buffer
      (when with-doc
        (insert "\\begin{document}\n")
        (dotimes (_ 120)
          (insert "Filler text line with {balanced} braces to exceed lookback.\n")))
      (insert "\\large\n")
      (let ((hello-beg (point)))
        (insert "hello\n")
        (let ((hello-end (point)))
          (when with-doc (insert "\\end{document}\n"))
          (latex-mode)
          (font-lock-mode 1)
          (magic-latex-buffer 1)
          (font-lock-ensure)
          (remove-overlays)
          (let ((ml/jit-point (point-max)))
            (ml/jit-block-highlighter hello-beg hello-end)
            (should (eq 'ml/large (get-char-property hello-beg 'face)))))))))

(ert-deftest ml-test/jit-block-aligner-stays-local-at-top-level ()
  (with-temp-buffer
    (insert "\\begin{document}\n")
    (let ((early-beg (point)))
      (insert "\\begin{center}\nearly line\n\\end{center}\n")
      (let ((early-end (point)))
        (dotimes (_ 300)
          (insert "Plain paragraph text with {braces} and more words.\n"))
        (let ((late-beg (point)))
          (insert "Top level line near EOF.\n")
          (let ((late-end (point)))
            (insert "\\begin{center}\n")
            (let ((inside-beg (point)))
              (insert "centered line\n")
              (let ((inside-end (point)))
                (insert "\\end{center}\n\\end{document}\n")
                (latex-mode)
                (font-lock-mode 1)
                (magic-latex-buffer 1)
                (font-lock-ensure)
                (remove-overlays)
                (let ((ml/jit-point (point-max)))
                  (ml/jit-block-aligner early-beg early-end)
                  (let ((early-ov (ml/overlay-at early-beg 'category 'ml/ov-align)))
                    (should early-ov)
                    ;; Top-level chunk near EOF must not wipe earlier align overlay.
                    (ml/jit-block-aligner late-beg late-end)
                    (should (overlay-buffer early-ov))
                    ;; Inside a local center block backs up to \begin{center}.
                    (ml/jit-block-aligner inside-beg inside-end)
                    (should (cl-some
                             (lambda (ov)
                               (eq (overlay-get ov 'category)
                                   'ml/ov-align-alignment))
                             (overlays-in inside-beg inside-end))))))))))))
  ;; Inserting \end{center} >5000 chars into an already-aligned environment
  ;; removes stale alignment overlays after the new \end{center}.
  (with-temp-buffer
    (insert "\\begin{center}\n")
    (dotimes (_ 200)
      (insert "Long centered paragraph line inside center environment.\n"))
    (let ((split-pos (point)))
      (insert "trailing line\n\\end{center}\n")
      (latex-mode)
      (font-lock-mode 1)
      (magic-latex-buffer 1)
      (font-lock-ensure)
      (remove-overlays)
      (let ((ml/jit-point (point-max)))
        (ml/jit-block-aligner (point-min) (point-max))
        (should (cl-some (lambda (ov)
                           (eq (overlay-get ov 'category) 'ml/ov-align-alignment))
                         (overlays-in split-pos (+ split-pos 10))))
        (goto-char split-pos)
        (insert "\\end{center}\n")
        (let ((after-end (point)))
          (ml/jit-block-aligner (- split-pos 10) (+ after-end 15))
          (should-not (cl-some (lambda (ov)
                                 (eq (overlay-get ov 'category) 'ml/ov-align-alignment))
                               (overlays-in after-end (+ after-end 10))))))))
  ;; Appending a line immediately before \end{center} (>5000 chars after opener)
  ;; aligns the new line, and deleting \end{center} extends alignment to trailing lines.
  (with-temp-buffer
    (insert "\\begin{center}\n")
    (dotimes (_ 200)
      (insert "Long centered paragraph line inside center environment.\n"))
    (let ((end-env-pos (point)))
      (insert "\\end{center}\nafter end line\n")
      (latex-mode)
      (font-lock-mode 1)
      (magic-latex-buffer 1)
      (font-lock-ensure)
      (remove-overlays)
      (let ((ml/jit-point (point-max)))
        (ml/jit-block-aligner (point-min) (point-max))
        ;; Insert new line immediately before \end{center} and fontify only the new line.
        (goto-char end-env-pos)
        (insert "new line\n")
        (ml/jit-block-aligner end-env-pos (+ end-env-pos 9))
        (should (cl-some (lambda (ov)
                           (eq (overlay-get ov 'category) 'ml/ov-align-alignment))
                         (overlays-in end-env-pos (+ end-env-pos 1))))
        ;; Delete \end{center} and fontify around the deletion.
        (let ((del-pos (+ end-env-pos 9)))
          (delete-region del-pos (+ del-pos (length "\\end{center}\n")))
          (ml/jit-block-aligner del-pos (+ del-pos 14))
          (should (cl-some (lambda (ov)
                             (eq (overlay-get ov 'category) 'ml/ov-align-alignment))
                           (overlays-in del-pos (+ del-pos 1))))))))
  ;; Refreshing an outer center alignment must preserve nested flushright
  ;; alignments both before and after the edited region.
  (with-temp-buffer
    (insert "\\begin{center}\n\\begin{flushright}\n")
    (let ((right-before (point)))
      (insert "right before\n\\end{flushright}\n{multi\n")
      (let ((group-line2 (point)))
        (insert "line}\n\\begin{flushright}\n")
        (let ((right-after (point)))
          (insert "right after\n\\end{flushright}\n\\end{center}\n")
          (latex-mode)
          (font-lock-mode 1)
          (magic-latex-buffer 1)
          (font-lock-ensure)
          (remove-overlays)
          (let ((ml/jit-point (point-max)))
            (ml/jit-block-aligner (point-min) (point-max))
            (ml/jit-block-aligner group-line2 (+ group-line2 5))
            (dolist (pos (list right-before right-after))
              (let* ((ov (cl-find-if
                          (lambda (o)
                            (eq (overlay-get o 'category) 'ml/ov-align-alignment))
                          (overlays-in pos (1+ pos))))
                     (disp (and ov (get-text-property 0 'display (overlay-get ov 'before-string)))))
                (should ov)
                (should (eq 'right (cadr (plist-get (cdar disp) :align-to))))))))))))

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

(ert-deftest ml-test/minor-mode-strips-and-restores-font-latex-extend-hooks ()
  (with-temp-buffer
    (insert "\\begin{document}\n$\\alpha'$\n\\end{document}\n")
    (latex-mode)
    (font-lock-mode 1)
    (let ((custom-1 (lambda () nil))
          (custom-2 (lambda () nil)))
      (setq-local font-lock-extend-region-functions
                  (list 'font-lock-extend-region-wholelines
                        'font-lock-extend-region-multiline
                        'font-latex-extend-region-backwards-command-with-args
                        'font-latex-extend-region-backwards-command-in-braces
                        'font-latex-extend-region-backwards-quotation
                        'font-latex-extend-region-backwards-math
                        custom-1))
      (magic-latex-buffer 1)
      ;; Only the unused math extend-region hook is removed; multiline command/quote hooks stay.
      (should-not (memq 'font-latex-extend-region-backwards-math
                        font-lock-extend-region-functions))
      (should (memq 'font-latex-extend-region-backwards-command-with-args
                    font-lock-extend-region-functions))
      (should (memq 'font-latex-extend-region-backwards-command-in-braces
                    font-lock-extend-region-functions))
      (should (memq 'font-latex-extend-region-backwards-quotation
                    font-lock-extend-region-functions))
      ;; Intervening hook edits while active are preserved on disable.
      (remove-hook 'font-lock-extend-region-functions custom-1 t)
      (add-hook 'font-lock-extend-region-functions custom-2 t t)
      (magic-latex-buffer 1)
      (magic-latex-buffer -1)
      (should (memq 'font-latex-extend-region-backwards-math
                    font-lock-extend-region-functions))
      (should-not (memq custom-1 font-lock-extend-region-functions))
      (should (memq custom-2 font-lock-extend-region-functions))))
  ;; Inherited (non-local) hook list is not made buffer-local on enable/disable.
  (let ((font-lock-extend-region-functions
         '(font-lock-extend-region-wholelines
           font-lock-extend-region-multiline
           font-latex-extend-region-backwards-math)))
    (with-temp-buffer
      (insert "\\begin{document}\n$x$\n\\end{document}\n")
      (latex-mode)
      (kill-local-variable 'font-lock-extend-region-functions)
      (should-not (local-variable-p 'font-lock-extend-region-functions))
      (magic-latex-buffer 1)
      (should-not (local-variable-p 'font-lock-extend-region-functions))
      (magic-latex-buffer -1)
      (should-not (local-variable-p 'font-lock-extend-region-functions)))))

(ert-deftest ml-test/minor-mode-syntax-table-auctex-and-restore ()
  ;; Built-in latex-mode keeps ml/syntax-table ($ as string quote) and restores prior table.
  (with-temp-buffer
    (insert "$x + \\alpha'$\n")
    (latex-mode)
    (let ((orig (syntax-table)))
      (magic-latex-buffer 1)
      (should (eq (syntax-table) ml/syntax-table))
      (should (eq ?\" (char-syntax ?$)))
      (should (eq ?. (char-syntax ?\')))
      (magic-latex-buffer -1)
      (should (eq orig (syntax-table)))))
  ;; AUCTeX-style syntactic face function keeps $ as math delimiter, sets ' as punctuation,
  ;; restores the buffer's original syntax table on disable, and repeated disable is idempotent.
  (with-temp-buffer
    (insert "$x + \\alpha'$\n")
    (latex-mode)
    (let ((auctex-st (copy-syntax-table tex-mode-syntax-table)))
      (modify-syntax-entry ?$ "$" auctex-st)
      (set-syntax-table auctex-st)
      (setq-local font-lock-syntactic-face-function 'font-latex-syntactic-face-function)
      (magic-latex-buffer 1)
      (should (eq ?$ (char-syntax ?$)))
      (should (eq ?. (char-syntax ?\')))
      (should-not (nth 3 (syntax-ppss 3)))
      (magic-latex-buffer -1)
      (should (eq auctex-st (syntax-table)))
      (magic-latex-buffer -1)
      (should (eq auctex-st (syntax-table))))))

(defun ml-test/block-content-at (pos)
  "Return a content overlay at POS."
  (cl-find-if (lambda (ov) (overlay-get ov 'ml/block-owner)) (overlays-at pos)))

(ert-deftest ml-test/cache-reuses-unchanged-endpoint ()
  (with-temp-buffer
    (insert "{\\large text}")
    (let ((ov (ml/make-block-overlay 2 8 8 13))
          (scan (symbol-function 'ml/skip-blocks-noerror))
          (calls 0))
      (cl-letf (((symbol-function 'ml/skip-blocks-noerror)
                 (lambda (&rest args)
                   (cl-incf calls)
                   (apply scan args))))
        (dotimes (_ 2) (ml/refresh-enclosing-block-overlays 9 12))
        (should (= (overlay-end ov) 13))
        (let ((first calls))
          (dotimes (_ 5) (ml/refresh-enclosing-block-overlays 9 12))
          (should (= first calls))
          (goto-char 10)
          (insert "}")
          (ml/refresh-enclosing-block-overlays 9 12)
          (should (= calls (1+ first)))
          (should (= (overlay-end ov) 10)))))))

(ert-deftest ml-test/cache-handles-face-only-changes-and-edits ()
  (with-temp-buffer
    (insert "{\\large ")
    (insert (make-string 6100 ?a))
    (let ((first (point)))
      (insert "} body ")
      (let ((second (point)))
        (insert "} after")
        (let* ((beg (- first 4))
               (end (+ first 1))
               (tick (buffer-chars-modified-tick))
               (magic-latex-enable-block-highlight t))
          (ml/jit-block-highlighter (point-min) 15)
          (let ((ov (ml-test/block-content-at beg)))
            (should (overlayp ov))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (should (= first (overlay-end ov)))
            (with-silent-modifications
              (put-text-property (1- first) (1+ first) 'face 'font-lock-comment-face))
            (should (= (buffer-chars-modified-tick) tick))
            (ml/jit-block-highlighter beg end)
            (should (= second (overlay-end ov)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (with-silent-modifications
              (put-text-property (1- first) first 'face nil))
            (should (= (buffer-chars-modified-tick) tick))
            (ml/jit-block-highlighter beg end)
            (should (= first (overlay-end ov)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (goto-char first)
            (delete-char 1)
            (ml/jit-block-highlighter beg end)
            (should (= (1- second) (overlay-end ov)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (insert "}")
            (ml/jit-block-highlighter beg end)
            (should (= first (overlay-end ov)))))))))

(ert-deftest ml-test/cache-handles-begin-and-end-ignored-faces ()
  (with-temp-buffer
    (insert "\\begin{document}\\small ")
    (insert (make-string 6500 ?a))
    (let ((first (point)))
      (insert "\\end{document} some")
      (let ((second (point)))
        (insert "\\end{document}")
        (let ((beg (- first 4))
              (end (+ first 5))
              (magic-latex-enable-block-highlight t))
          (ml/jit-block-highlighter (point-min) 40)
          (let ((ov (ml-test/block-content-at beg)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (should (= first (overlay-end ov)))
            (with-silent-modifications
              (put-text-property (1- first) (+ first 4) 'face 'tex-verbatim))
            (ml/jit-block-highlighter beg end)
            (should (= second (overlay-end ov)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (let ((magic-latex-ignored-properties nil))
              (ml/jit-block-highlighter beg end)
              (should (= first (overlay-end ov))))))))))

(ert-deftest ml-test/cache-respects-narrowing ()
  (with-temp-buffer
    (insert "{\\large ")
    (insert (make-string 6500 ?a))
    (let ((beg (point)))
      (insert "text more body }")
      (let ((end (+ beg 5))
            (finish (1- (point-max)))
            (magic-latex-enable-block-highlight t))
        (ml/jit-block-highlighter (point-min) 15)
        (let ((ov (ml-test/block-content-at beg)))
          (dotimes (_ 4) (ml/jit-block-highlighter beg end))
          (should (= finish (overlay-end ov)))
          (save-restriction
            (narrow-to-region 1 (+ end 3))
            (ml/jit-block-highlighter beg end)
            (should (= (point-max) (overlay-end ov))))
          (ml/jit-block-highlighter beg end)
          (should (= finish (overlay-end ov))))))))

(ert-deftest ml-test/cache-randomized-ignored-positions-agree-with-fresh-scan ()
  (with-temp-buffer
    (insert "{\\large ")
    (dotimes (_ 300) (insert "The {quick} [fox] \\begin{env} \\end{env} jumps.\n"))
    (insert "}")
    (let ((magic-latex-enable-block-highlight t)
          (step 12345)
          (beg (point-min)))
      (ml/jit-block-highlighter 1 20)
      (let ((ov (ml-test/block-content-at 11)))
        (setq beg (overlay-start ov))
        (dotimes (_ 150)
          (setq step (mod (+ (* 1103515245 step) 12345) 2147483648))
          (let ((pos (+ beg (mod step (- (point-max) beg 8)))))
            (with-silent-modifications
              (put-text-property pos (+ pos 8) 'face
                                 (when (> (mod step 3) 0) 'font-lock-comment-face))))
          (dotimes (_ 3) (ml/refresh-enclosing-block-overlays (1+ beg) (+ 5 beg)))
          (goto-char beg)
          (should (= (overlay-end ov)
                     (if (ml/skip-blocks-noerror 1 t) (point) (point-max)))))))))

(ert-deftest ml-test/cache-respects-closing-word-boundary-changes ()
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table))
    (setq-local parse-sexp-lookup-properties t)
    (insert "\\begin{document}\\small ")
    (insert (make-string 6500 ?a))
    (let ((first (point)))
      (insert "\\end{document} some")
      (let ((second (point)))
        (insert "\\end{document}")
        (let ((beg (- first 4))
              (end (+ first 5))
              (magic-latex-enable-block-highlight t))
          (ml/jit-block-highlighter (point-min) 40)
          (let ((ov (ml-test/block-content-at beg)))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (should (= first (overlay-end ov)))
            (with-silent-modifications
              (put-text-property (+ first 4) (+ first 5)
                                 'syntax-table (string-to-syntax "w")))
            (ml/jit-block-highlighter beg end)
            (should (= second (overlay-end ov)))
            (with-silent-modifications
              (put-text-property (+ first 4) (+ first 5) 'syntax-table nil))
            (dotimes (_ 4) (ml/jit-block-highlighter beg end))
            (should (= first (overlay-end ov)))
            (modify-syntax-entry ?d ".")
            (ml/jit-block-highlighter beg end)
            (should (= (point-max) (overlay-end ov)))))))))

;;; magic-latex-buffer-test.el ends here
