;;; -*- lexical-binding: t -*-
;;; magic-latex-buffer.el --- Magically enhance LaTeX-mode font-locking for semi-WYSIWYG editing

;; Copyright (C) 2014-2015 zk_phi

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 51 Franklin St, Fifth Floor, Boston, MA 02110-1301 USA

;; Author: zk_phi
;; URL: http://zk-phi.github.io/
;; Version: 0.4.0
;; Package-Requires: ((cl-lib "0.5") (emacs "25.1"))

;;; Commentary:

;; Put this script into a "load-path"ed directory, and load it in your
;; init file.
;;
;;   (require 'magic-latex-buffer)
;;
;; Then you can enable highlighting with "M-x magic-latex-buffer" in a
;; latex-mode-buffer. If you may enable highlighting automatically,
;; add to the mode hook.
;;
;;   (add-hook 'latex-mode-hook 'magic-latex-buffer)
;;
;; For more informations, see Readme.org.

;;; Change Log:
;; 0.0.0 test release
;; 0.1.0 add highlights, fix fatal bugs
;; 0.1.1 implement nested sub/super-scripts
;; 0.2.0 add option to disable some prettifiers
;; 0.3.0 add support for alignment commands
;; 0.4.0 add option `magic-latex-enable-minibuffer-echo'
;; 0.4.1 migrate to nadvice.el

;;; Code:

(require 'font-lock)
(require 'jit-lock)
(require 'tex-mode)
(require 'iimage)
(require 'cl-lib)

(defconst magic-latex-buffer-version "0.4.1")

;; + customizable vars

(defgroup magic-latex-buffer nil
  "magical syntax highlighting for LaTeX-mode buffers"
  :group 'emacs)

(defcustom magic-latex-ignored-properties
  '(font-lock-comment-face
    font-lock-comment-delimiter-face
    font-lock-constant-face
    tex-verbatim)
  "List of faces which magic-latex should ignore."
  :type '(list face)
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-block-highlight t
  "When non-nil, prettify blocks like \"{\\large ...}\"."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-block-align t
  "When non-nil, align blocks like \"{\\centering ...}\"."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-suscript t
  "When non-nil, prettify subscripts and superscripts like
\"a_1\", \"e^{-x}\"."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-pretty-symbols t
  "When non-nil, prettify symbols with unicode characters and
character composition."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-inline-image t
  "When non-nil, `iimage-mode' is enabled automatically."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-enable-minibuffer-echo t
  "When non-nil, actual command is displayed in the modeline."
  :type 'boolean
  :group 'magic-latex-buffer)

(defcustom magic-latex-block-lookback-limit 5000
  "Maximum number of characters to scan backward for an enclosing block.
When nil, scan backward without a character limit.  Existing
enclosing block and alignment overlays are still refreshed on
edits regardless of this limit, while cold-start fontification
only scans back this many characters."
  :type '(choice (integer :tag "Characters")
                 (const :tag "Unlimited" nil))
  :group 'magic-latex-buffer)

;; + vars, consts

(defconst ml/syntax-table
  (let ((st (copy-syntax-table tex-mode-syntax-table)))
    (modify-syntax-entry ?$ "\"" st)
    (modify-syntax-entry ?\' "." st)
    st)
  "like `tex-mode-syntax-table' but treat $ as a string quote,
for correct inline-math recognition. Also make the quote ' be considered a delimiter (to correctly detect symbols)")

(defvar-local ml/jit-point nil
  "store the point while font-locking")
(define-advice jit-lock-fontify-now (:around (fn &rest args) ml/ad-jit-lock)
  (let ((ml/jit-point (point)))
    (apply fn args)))

;; + faces

(defface ml/title '((t (:inherit font-lock-function-name-face :height 2.0)))
  "Face used for title command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/chapter '((t (:inherit font-lock-function-name-face :height 1.8)))
  "Face used for chapter command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/section '((t (:inherit font-lock-function-name-face :height 1.6)))
  "Face used for section command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/subsection '((t (:inherit font-lock-function-name-face :height 1.2)))
  "Face used for subsection command in magic LaTeX buffers."
  :group 'magic-latex-buffer)

(defface ml/box '((t (:box t)))
  "Face used for box command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/overline '((t (:overline t)))
  "Face used for overline command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/type '((t (:inherit 'fixed-pitch)))
  "Face used for type command in magic LaTeX buffers."
  :group 'magic-latex-buffer)

(defface ml/black '((t (:foreground "black")))
  "Face used for color{black} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/white '((t (:foreground "white")))
  "Face used for color{white} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/red '((t (:foreground "red")))
  "Face used for color{red} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/green '((t (:foreground "green")))
  "Face used for color{green} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/blue '((t (:foreground "blue")))
  "Face used for color{blue} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/cyan '((t (:foreground "cyan")))
  "Face used for color{cyan} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/magenta '((t (:foreground "magenta")))
  "Face used for color{magenta} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/yellow '((t (:foreground "yellow")))
  "Face used for color{yellow} command in magic LaTeX buffers."
  :group 'magic-latex-buffer)

(defface ml/tiny '((t (:height 0.7)))
  "Face used for tiny command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/script '((t (:height 0.8)))
  "Face used for script command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/footnote '((t (:height 0.8)))
  "Face used for footnote command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/small '((t (:height 0.9)))
  "Face used for small command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/large '((t (:height 1.2)))
  "Face used for large command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/llarge '((t (:height 1.44)))
  "Face used for Large command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/xlarge '((t (:height 1.72)))
  "Face used for LARGE command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/huge '((t (:height 2.07)))
  "Face used for huge command in magic LaTeX buffers."
  :group 'magic-latex-buffer)
(defface ml/hhuge '((t (:height 2.49)))
  "Face used for Huge command in magic LaTeX buffers."
  :group 'magic-latex-buffer)

(defface ml/lbar '((t (:background "red")))
  "Face used to render vertical line for quote environments in
  magic LaTeX buffers."
  :group 'magic-latex-buffer)

;; + utilities
;;   + general

(defmacro ml/safe-excursion (&rest body)
  "Like `progn' but moves the point only when BODY succeeded."
  `(let ((pos (point)))
     (condition-case err (progn ,@body)
       (error (goto-char pos) (error (error-message-string err))))))

(defun ml/command-regexp-opt (strings)
  "Like `regexp-opt' but for LaTeX command names."
  (concat "\\\\" (regexp-opt strings) "\\>"))

(defun ml/overlay-at (point prop val)
  "Return an overlay at point, whose property PROP is VAL. If
some overlays satisfy the condition, overlay with the highest
priority is returned. If there's no such overlays, return nil."
  (let (best best-prio)
    (dolist (ov (overlays-at point))
      (when (equal (overlay-get ov prop) val)
        (let ((prio (overlay-get ov 'priority)))
          (when (or (null best)
                    (and prio (or (null best-prio) (> prio best-prio))))
            (setq best ov
                  best-prio prio)))))
    best))

(defun ml/column-at-eol ()
  (save-excursion (end-of-line) (current-column)))

(defun ml/column-at-indentation ()
  (save-excursion (back-to-indentation) (current-column)))

;;   + LaTeX-specific

(defun ml/skip-comments-and-verbs (&optional backward)
  "Skip forward this comment or verbish environment. Return
non-nil iff the cursor is moved."
  (when (and (not (eobp))             ; return non-nil only when moved
             (> (point) (point-min))
             (memq (get-text-property (point) 'face)
                   magic-latex-ignored-properties)
             (memq (get-text-property (1- (point)) 'face)
                   magic-latex-ignored-properties))
    (let ((pos (if backward
                   (previous-single-property-change (point) 'face)
                 (next-single-property-change (point) 'face))))
      (goto-char (or pos (if backward (point-min) (point-max))))
      (when pos (ml/skip-comments-and-verbs backward))
      t)))

(defun ml/unescaped-p (position)
  "Return non-nil when POSITION follows an even number of backslashes."
  (let ((cursor position)
        (backslashes 0))
    (while (and (> cursor (point-min))
                (eq ?\\ (char-before cursor)))
      (setq cursor (1- cursor)
            backslashes (1+ backslashes)))
    (zerop (% backslashes 2))))

(defun ml/search-regexp-noerror (regex &optional bound backward point-safe)
  "Search for a valid REGEX match and return nil on ordinary failure.

BOUND, BACKWARD, and POINT-SAFE have the meanings documented by
`ml/search-regexp'."
  (let ((case-fold-search nil)
        found
        valid)
    (while
        (progn
          (setq found
                (if backward
                    (re-search-backward regex bound t)
                  (re-search-forward regex bound t)))
          (when found
            (let ((beg (match-beginning 0)))
              (setq valid
                    (and
                     (not
                      (and point-safe
                           (< beg ml/jit-point)
                           (< ml/jit-point (match-end 0))))
                     (ml/unescaped-p beg)
                     (not
                      (and (< beg (point-max))
                           (> beg (point-min))
                           (memq (get-text-property beg 'face)
                                 magic-latex-ignored-properties)
                           (memq (get-text-property (1- beg) 'face)
                                 magic-latex-ignored-properties)))))))
          (and found (not valid))))
    valid))

(defun ml/search-regexp (regex &optional bound backward point-safe)
  "Like `search-regexp' but skips escaped chars, comments and
verbish environments. This function raise an error on
failure. When POINT-SAFE is non-nil, the point must not be in the
matching string."
  (ml/safe-excursion
   (or (ml/search-regexp-noerror regex bound backward point-safe)
       (signal 'search-failed (list regex)))))

(defun ml/skip-blocks-1 (n &optional exclusive backward brace-only bound)
  "Internal iterative implementation for `ml/skip-blocks'.
Return `ok' on success, or `unmatched' / `unexpected' after
restoring point on failure."
  (let ((pos (point))
        (regex (if brace-only
                   "[{}]"
                 "[][{}]\\|\\\\\\(?:begin\\|end\\)\\>"))
        (open-delta (if backward -1 1))
        (close-delta (if backward 1 -1))
        status)
    (save-match-data
      (while (not status)
        (if (not (ml/search-regexp-noerror regex bound backward))
            (setq status 'unmatched)
          (let* ((beg (match-beginning 0))
                 (ch (char-after beg))
                 (open (or (eq ch ?{)
                           (eq ch ?\[)
                           (and (eq ch ?\\)
                                (eq (char-after (1+ beg)) ?b)))))
            (setq n (+ n (if open open-delta close-delta)))
            (cond ((< n 0)
                   (setq status 'unexpected))
                  ((= n 0)
                   (when exclusive
                     (goto-char (if backward (match-end 0) beg)))
                   (setq status 'ok)))))))
    (unless (eq status 'ok)
      (goto-char pos))
    status))

(defun ml/skip-blocks-noerror (n &optional exclusive backward brace-only bound)
  "Like `ml/skip-blocks', but return nil on failure instead of signaling."
  (eq 'ok (ml/skip-blocks-1 n exclusive backward brace-only bound)))

(defun ml/skip-blocks (n &optional exclusive backward brace-only bound)
  "Skip blocks forward until the point reaches n-level upwards.
examples:
 [n=1]
   inclusive (a b (|c d (e f) g) h) -> (a b (c d (e f) g)| h)
   exclusive (a b (|c d (e f) g) h) -> (a b (c d (e f) g|) h)
 [n=0]
   inclusive (a b (|c d (e f) g) h) -> (a b (c d (e f)| g) h)
   exclusive (a b (|c d (e f) g) h) -> (a b (c d (e f|) g) h)"
  (pcase (ml/skip-blocks-1 n exclusive backward brace-only bound)
    ('ok (if exclusive (point) t))
    ('unexpected (error "unexpected end-of-block"))
    (_ (error "unmatched blocks"))))

(defun ml/read-args-noerror (&optional option args)
  "Like `ml/read-args', but return (t . MATCH-DATA) or nil on failure."
  (let ((ok t)
        res)
    (while (and ok option (looking-at " *\\["))
      (unless (ml/skip-blocks-noerror 0)
        (setq ok nil)))
    (when (and ok args)
      (let ((i 0))
        (while (and ok (< i args))
          (if (not (looking-at " *{"))
              (setq ok nil)
            (push (match-end 0) res)
            (if (ml/skip-blocks-noerror 0 nil nil t)
                (push (1- (point)) res)
              (setq ok nil)))
          (setq i (1+ i)))))
    (when ok
      (when args
        (setq res (nreverse res))
        (set-match-data res))
      (cons t res))))

(defun ml/read-args (&optional option args)
  "Look forward something like \"[OPT]{ARG0}...{ARGn}}\" and
set (match-string k) to K-th ARG. this function does not moves
the point."
  (while (and option (looking-at " *\\["))
    (ml/skip-blocks 0))
  (when args
    (let (res)
      (dotimes (_ args)
        (unless (looking-at " *{")
          (error "too few arguments"))
        (push (match-end 0) res)
        (ml/skip-blocks 0 nil nil t)
        (push (1- (point)) res))
      (setq res (nreverse res))
      (set-match-data res)
      res)))

;; + basic keyword highlighting via font-lock

(defun ml/command-matcher (regex &optional option args point-safe)
  "Generate a forward search function that matches something like
\"REGEX[OPT]{ARG1}...{ARGn}\" and moves the cursor just after the
NAME. (match-string 0) will be NAME and (match-string k) will be
K-th ARG if succeeded."
  (lambda (&optional limit)
    (ml/search-command-noerror regex option args point-safe limit)))

(defun ml/search-command-noerror (regex &optional option args point-safe limit)
  "Like `ml/search-command', but return nil on failure instead of signaling."
  (let ((pos (point))
        found)
    (while (and (not found)
                (ml/search-regexp-noerror regex limit nil point-safe))
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (if (and (not option) (not args))
            (progn
              (setq found (list beg end))
              (set-match-data found))
          (let ((parsed (save-excursion (ml/read-args-noerror option args))))
            (when parsed
              (setq found (cons beg (cons end (cdr parsed))))
              (set-match-data found))))))
    (if found
        found
      (goto-char pos)
      nil)))

(defun ml/search-command (regex &optional option args point-safe limit)
  "(Internal function for `ml/command-matcher')"
  (or (ml/search-command-noerror regex option args point-safe limit)
      (signal 'search-failed (list regex))))

(defconst ml/keywords-1
  (let ((headings
         (ml/command-matcher
          (ml/command-regexp-opt
           '("title"  "begin" "end" "chapter" "part" "section" "subsection"
             "subsubsection" "paragraph" "subparagraph" "subsubparagraph"
             "newcommand" "renewcommand" "providecommand" "newenvironment"
             "renewenvironment" "newtheorem" "renewtheorem"
             "title*"  "begin*" "end*" "chapter*" "part*" "section*" "subsection*"
             "subsubsection*" "paragraph*" "subparagraph*" "subsubparagraph*"
             "newcommand*" "renewcommand*" "providecommand*" "newenvironment*"
             "renewenvironment*" "newtheorem*" "renewtheorem*")) t 1))
        (variables
         (ml/command-matcher
          (ml/command-regexp-opt
           '("newcounter" "newcounter*" "setcounter" "addtocounter"
             "setlength" "addtolength" "settowidth")) nil 1))
        (includes
         (ml/command-matcher
          (ml/command-regexp-opt
           '("input" "include" "includeonly" "bibliography"
             "epsfig" "psfig" "epsf" "nofiles" "usepackage"
             "documentstyle" "documentclass" "verbatiminput"
             "includegraphics" "includegraphics*")) t 1))
        (verbish
         (ml/command-matcher
          (ml/command-regexp-opt '("url" "nolinkurl" "path")) t 1))
        (definitions                    ; i have no idea what this is
          "^[ \t]*\\\\def *\\\\\\(\\(\\w\\|@\\)+\\)"))
    `((,headings 1 font-lock-function-name-face keep)
      (,variables 1 font-lock-variable-name-face)
      (,includes 1 font-lock-constant-face)
      (,verbish 1 'tex-verbatim)
      (,definitions 1 font-lock-function-name-face)))
  "Highlighting keywords based on `tex-font-lock-keywords-1'.")

(defconst ml/keywords-2
  (let ((bold
         (ml/command-matcher
          (ml/command-regexp-opt
           '("textbf" "mathbf" "textsc" "textup" "boldsymbol" "pmb" "bm")) nil 1))
        (italic
         (ml/command-matcher
          (ml/command-regexp-opt '("textit" "mathit" "textsl" "emph")) nil 1))
        (citations
         (ml/command-matcher
          (ml/command-regexp-opt
           '("label" "ref" "pageref" "vref" "eqref" "cite" "Cite"
             "nocite" "index" "glossary" "bibitem" "citep" "citet")) t 1))
        (quotes
         (concat (regexp-opt `("``" "\"<" "\"`" "<<" "«") t)
                 "[^'\">{]+" (regexp-opt `("''" "\">" "\"'" ">>" "»") t)))
        (specials-1
         (ml/command-matcher "\\\\\\(?:\\\\\\*?\\)" nil nil))
        (specials-2
         (ml/command-matcher
          (ml/command-regexp-opt
           '("linebreak" "nolinebreak" "pagebreak" "nopagebreak"
             "newline" "newpage" "clearpage" "cleardoublepage"
             "displaybreak" "allowdisplaybreaks" "enlargethispage")) nil nil))
        (other-commands
         (ml/command-matcher "\\\\\\(?:[a-zA-Z@]+\\**\\|[^ \t\n]\\)")))
    `((,bold 1 'bold append)
      (,italic 1 'italic append)
      (,citations 1 font-lock-constant-face)
      (,quotes . font-lock-string-face)
      (,specials-1 . font-lock-warning-face)
      (,specials-2 . font-lock-warning-face)
      (,other-commands . font-lock-keyword-face)))
  "Highlighting keywords based on `tex-font-lock-keywords-2'.")

(defconst ml/keywords-3
  (let ((title (ml/command-matcher "\\\\title\\>\\*?" nil 1))
        (chapter (ml/command-matcher "\\\\chapter\\>\\*?" t 1))
        (section (ml/command-matcher "\\\\section\\>\\*?" t 1))
        (subsection (ml/command-matcher "\\\\subsection\\>\\*?" t 1))
        (diminish "{}\\|&")
        (underline (ml/command-matcher "\\\\underline\\>" nil 1))
        (overline (ml/command-matcher "\\\\overline\\>" nil 1))
        (color (ml/command-matcher "\\\\textcolor\\>" nil 2))
        (type
         (ml/command-matcher
          (ml/command-regexp-opt
           '("texttt" "mathtt" "textmd" "textrm" "mathrm" "textsf" "mathsf")) nil 1))
        (box
         (ml/command-matcher
          (ml/command-regexp-opt
           '("ovalbox" "Ovalbox" "fbox" "doublebox" "shadowbox")) nil 1)))
    `((,title 1 'ml/title append)
      (,chapter 1 'ml/chapter append)
      (,section 1 'ml/section append)
      (,subsection 1 'ml/subsection append)
      (,diminish 0 'shadow append)
      (,underline 1 'underline append)
      (,overline 1 'ml/overline append)
      (,color 2 (let ((str (match-string 1)))
                  (cond ((string= str "black") 'ml/black)
                        ((string= str "white") 'ml/white)
                        ((string= str "red") 'ml/red)
                        ((string= str "green") 'ml/green)
                        ((string= str "blue") 'ml/blue)
                        ((string= str "cyan") 'ml/cyan)
                        ((string= str "magenta") 'ml/magenta)
                        ((string= str "yellow") 'ml/yellow))) append)
      (,type 1 'ml/type append)
      (,box 1 'ml/box append)))
  "Extra highlighting keywords.")

(defconst ml/keywords
  (append ml/keywords-1 ml/keywords-2 ml/keywords-3)
  "Font lock keywords for `latex-mode' buffers.")

;; + block highlighter

(defun ml/block-matcher (regex &optional option args point-safe)
  "Generate a forward search function that matches something like
\"REGEX[OPT]{ARG1}...{ARGn} ... BODY ... \\end{env}\" and moves
the cursor just after the NAME. (match-string 0) will be
NAME, (match-string 1) will be BODY, and (match-string (1+ k))
will be K-th ARG if succeeded."
  (lambda (&optional limit)
    (ml/search-block-noerror regex option args point-safe limit)))

(defun ml/search-block-noerror (regex &optional option args point-safe limit)
  "Like `ml/search-block', but return nil on failure instead of signaling."
  (let ((pos (point))
        found)
    (while (and (not found)
                (ml/search-regexp-noerror regex limit nil point-safe))
      (let ((command-beg (match-beginning 0))
            (command-end (match-end 0)))
        (save-excursion
          (let ((parsed (if (or option args)
                            (ml/read-args-noerror option args)
                          '(t))))
            (when parsed
              (let* ((content-beg (point))
                     (content-end (if (ml/skip-blocks-noerror 1 t)
                                      (point)
                                    (point-max)))
                     (res (cons command-beg
                                (cons command-end
                                      (cons content-beg
                                            (cons content-end (cdr parsed)))))))
                (set-match-data res)
                (setq found res)))))))
    (if found
        found
      (goto-char pos)
      nil)))

(defun ml/search-block (regex &optional option args point-safe limit)
  "(Internal function for `ml/block-matcher')"
  (or (ml/search-block-noerror regex option args point-safe limit)
      (signal 'search-failed (list regex))))

(defconst ml/block-faces
  '(("tiny" . ml/tiny)
    ("scriptsize" . ml/script)
    ("footnotesize" . ml/footnote)
    ("small" . ml/small)
    ("large" . ml/large)
    ("Large" . ml/llarge)
    ("LARGE" . ml/xlarge)
    ("huge" . ml/huge)
    ("Huge" . ml/hhuge)
    ("tt" . ml/type)
    ("em" . italic)
    ("it" . italic)
    ("sl" . italic)
    ("bf" . bold)
    ("bfseries" . bold))
  "An alist of (COMMAND . FACE) for block declarations \\COMMAND.")

(defconst ml/block-colors
  '(("black" . ml/black)
    ("white" . ml/white)
    ("red" . ml/red)
    ("green" . ml/green)
    ("blue" . ml/blue)
    ("cyan" . ml/cyan)
    ("magenta" . ml/magenta)
    ("yellow" . ml/yellow))
  "An alist of (COLOR . FACE) for \\color{COLOR} declarations.")

(defconst ml/block-command-regexp
  (concat "\\\\"
          (regexp-opt (cons "color" (mapcar #'car ml/block-faces)))
          "\\>")
  "Regexp matching built-in block declaration commands.")

(defconst ml/block-commands
  (let ((command (ml/block-matcher
                  (concat "\\\\"
                          (regexp-opt (mapcar #'car ml/block-faces))
                          "\\>")
                  nil nil))
        (color (ml/block-matcher "\\\\color" nil 1)))
    `((,command . ,(lambda ()
                     (cdr (assoc (buffer-substring-no-properties
                                  (1+ (match-beginning 0)) (match-end 0))
                                 ml/block-faces))))
      (,color . ,(lambda ()
                   (cdr (assoc (match-string 2) ml/block-colors))))))
  "An alist of (MATCHER . FACE). MATCHER is a function that takes
an argument, limit of the search, and does a forward search like
`search-forward-regexp' then sets match-data as needed. FACE is
either a zero-argument function or a sexp which evaluates to a
face. (match-string 1) will be propertized with the face.")

(defun ml/find-unclosed-command-backward (beg bound regex)
  "Search backward from BEG to BOUND for the outermost unclosed REGEX match.
Return the start position of that match, or nil if every match in
[BOUND, BEG] closes before BEG."
  (let (outer)
    (save-excursion
      (goto-char beg)
      (while (ml/search-regexp-noerror regex bound t)
        (let ((cmd-beg (match-beginning 0))
              (cmd-end (match-end 0)))
          (unless (save-excursion
                    (goto-char cmd-end)
                    (ml/skip-blocks-noerror 1 t nil nil beg))
            (setq outer cmd-beg))
          (goto-char cmd-beg))))
    outer))

(defun ml/goto-enclosing-block-start (beg &optional cmd-regex)
  "Move point to the start of the block enclosing BEG, or BEG.
Stops at `magic-latex-block-lookback-limit' characters before BEG
when that option is non-nil.  When no enclosing opener is found
within the limit and CMD-REGEX is non-nil, still back up to any
unclosed top-level declaration matching CMD-REGEX within the limit."
  (goto-char beg)
  (let ((bound (when magic-latex-block-lookback-limit
                 (max (point-min) (- beg magic-latex-block-lookback-limit)))))
    (unless (ml/skip-blocks-noerror 1 nil t nil bound)
      (when cmd-regex
        (let ((decl (ml/find-unclosed-command-backward beg bound cmd-regex)))
          (when decl
            (goto-char decl))))))
  (point))

(defun ml/make-block-overlay (command-beg command-end content-beg content-end &rest props)
  "Make a pair of overlays, a content overlay and a command
overlay. The command overlay will have `partner' property, that
points the content overlay which the command is associated
with. The content overlay will have PROPS as its properties."
  (let* ((ov1 (make-overlay command-beg command-end))
         (ov2 (make-overlay content-beg content-end)))
    (overlay-put ov1 'category 'ml/ov-block)
    (overlay-put ov1 'partner ov2)
    (overlay-put ov2 'ml/block-owner ov1)
    (while props
      (overlay-put ov2 (car props) (cadr props))
      (setq props (cddr props)))
    ov2))

(defun ml/remove-block-overlays (beg end)
  "Remove all command overlays and their content overlays from
BEG END."
  (dolist (ov (overlays-in beg end))
    (when (eq (overlay-get ov 'category) 'ml/ov-block)
      (delete-overlay (overlay-get ov 'partner))
      (delete-overlay ov))))

(defun ml/refresh-enclosing-block-overlays (scan-beg end)
  "Update endpoints of existing block overlays starting before SCAN-BEG
that overlap [SCAN-BEG, END]."
  (dolist (ov (overlays-in (max (point-min) (1- scan-beg)) end))
    (let ((owner (overlay-get ov 'ml/block-owner)))
      (when (and owner
                 (overlay-buffer owner)
                 (>= (overlay-start ov) (point-min))
                 (< (overlay-start owner) scan-beg))
        (save-excursion
          (goto-char (overlay-start ov))
          (let ((new-end (if (ml/skip-blocks-noerror 1 t)
                             (point)
                           (point-max))))
            (move-overlay ov (overlay-start ov) new-end)))))))

(defun ml/jit-block-highlighter (beg end)
  (when magic-latex-enable-block-highlight
    (save-excursion
      (let ((scan-beg (ml/goto-enclosing-block-start beg ml/block-command-regexp)))
        (ml/refresh-enclosing-block-overlays scan-beg end)
        (ml/remove-block-overlays scan-beg end)
        (dolist (command ml/block-commands)
          (save-excursion
            (goto-char scan-beg)
            (let ((face-spec (cdr command)))
              (while (funcall (car command) end)
                (ml/make-block-overlay (match-beginning 0) (match-end 0)
                                       (match-beginning 1) (match-end 1)
                                       'face (if (functionp face-spec)
                                                 (funcall face-spec)
                                               (eval face-spec)))))))))))

;; + block aligner

(defconst ml/align-command-regexp
  "\\\\\\(?:centering\\>\\|raggedleft\\>\\|raggedright\\>\\|begin{\\(?:center\\|flushleft\\|flushright\\|quot\\(?:e\\|ation\\)\\|leftbar\\)}\\)"
  "Regexp matching built-in block alignment commands.")

(defconst ml/align-commands
  `((,(ml/block-matcher "\\\\\\(?:centering\\>\\|begin{center}\\)" nil nil) . center)
    (,(ml/block-matcher "\\\\\\(?:raggedleft\\>\\|begin{flushleft}\\)" nil nil) . left)
    (,(ml/block-matcher "\\\\\\(?:raggedright\\>\\|begin{flushright}\\)" nil nil) . right)
    (,(ml/block-matcher "\\\\begin{\\(?:quot\\(?:e\\|ation\\)\\|leftbar\\)}" nil nil) . quote))
  "An alist of (MATCHER . POSITION). MATCHER is a function that
takes an argument, limit of the search, and does a forward search
like `search-forward-regexp' then sets match-data as
needed. POSITION can be one of 'center 'right 'left 'quote.")

(defun ml/make-align-overlay (command-beg command-end content-beg content-end position)
  "Make a command overlay and alignment overlay(s) like
`ml/make-block-overlay'. The command overlay will have `partners'
property, which is bound to the list of all alignment
overlay(s)."
  (save-excursion
    (let ((raw-content-end content-end))
      (goto-char content-end)
      (end-of-line 0)
      (setq content-end (point))
      (when (< content-beg content-end)
        (remove-overlays content-beg content-end 'category 'ml/ov-align-alignment)
        (let ((ov (make-overlay command-beg command-end))
              (range-ov (make-overlay content-beg raw-content-end))
              ovs)
          (goto-char content-beg)
          (forward-line 1)
          (while (<= (line-end-position) content-end)
            (cond ((ml/search-regexp-noerror "{\\|\\\\begin\\_>" (min content-end (line-end-position)))
                   (let* ((block-end (save-excursion
                                       (if (ml/skip-blocks-noerror 1)
                                           (point)
                                         (point-max))))
                          (bols (list (line-beginning-position)))
                          (width (ml/column-at-eol))
                          (indentation (ml/column-at-indentation)))
                     (while (progn
                              (forward-line 1)
                              (< (point) block-end))
                       (push (point) bols)
                       (setq width       (max width (ml/column-at-eol))
                             indentation (min indentation (ml/column-at-indentation))))
                     (setq ovs (nconc (mapcar
                                       (lambda (p)
                                         (ml/make-align-overlay-1 p width indentation position))
                                       bols)
                                      ovs))))
                  (t
                   (push (ml/make-align-overlay-1
                          (point) (ml/column-at-eol) (ml/column-at-indentation) position)
                         ovs)
                   (forward-line 1))))
          (overlay-put range-ov 'ml/align-owner ov)
          (push range-ov ovs)
          (overlay-put ov 'category 'ml/ov-align)
          (overlay-put ov 'partners ovs))))))

(defun ml/make-align-overlay-1 (pos width indentation position)
  "*internal function for `ml/make-align-overlay'*"
  (let ((prop (cl-case position
                ((left) `((space :align-to left)))
                ((center) `((space :align-to (- center ,(/ width 2) ,(/ indentation 2)))))
                ((right) `((space :align-to (- right ,width))))
                ((quote) (propertize " " 'face 'ml/lbar))))
        (ov (make-overlay pos pos)))
    (overlay-put ov 'before-string (propertize " " 'display prop))
    (overlay-put ov 'category 'ml/ov-align-alignment)
    ov))

(defun ml/remove-align-overlays (beg end)
  "Remove all command overlays and their alignment overlays
between BEG and END."
  (dolist (ov (overlays-in beg end))
    (when (eq (overlay-get ov 'category) 'ml/ov-align)
      (mapc 'delete-overlay (overlay-get ov 'partners))
      (delete-overlay ov))))

(defun ml/rebuild-align-owner (owner)
  "Rebuild alignment overlays for command overlay OWNER.
Return the new content end position, or nil."
  (when (overlay-buffer owner)
    (let ((owner-beg (overlay-start owner))
          (owner-end (overlay-end owner))
          new-end)
      (mapc #'delete-overlay (overlay-get owner 'partners))
      (delete-overlay owner)
      (dolist (command ml/align-commands)
        (save-excursion
          (goto-char owner-beg)
          (when (and (funcall (car command) owner-end)
                     (= (match-beginning 0) owner-beg))
            (setq new-end (match-end 1))
            (ml/make-align-overlay (match-beginning 0) (match-end 0)
                                   (match-beginning 1) new-end
                                   (cdr command)))))
      new-end)))

(defun ml/refresh-enclosing-align-overlays (scan-beg end)
  "Refresh existing alignment overlays starting before SCAN-BEG
that overlap [SCAN-BEG, END], preserving nested alignments."
  (let (owners
        (max-span-end end))
    (dolist (ov (overlays-in (max (point-min) (1- scan-beg)) end))
      (let ((owner (overlay-get ov 'ml/align-owner)))
        (when (and owner
                   (overlay-buffer owner)
                   (>= (overlay-start owner) (point-min))
                   (< (overlay-start owner) scan-beg))
          (setq max-span-end (max max-span-end (overlay-end ov)))
          (unless (memq owner owners)
            (push owner owners)))))
    (when owners
      (setq owners (sort owners (lambda (a b) (< (overlay-start a) (overlay-start b)))))
      (let ((outermost-beg (overlay-start (car owners)))
            rebuilt-starts)
        (dolist (owner owners)
          (let ((start (overlay-start owner))
                (new-end (ml/rebuild-align-owner owner)))
            (push start rebuilt-starts)
            (when new-end
              (setq max-span-end (max max-span-end new-end)))))
        ;; Rebuilding an outer alignment wipes nested alignment overlays across
        ;; its span; rebuild nested owners outside [SCAN-BEG, END) in order.
        (let (nested)
          (dolist (ov (overlays-in outermost-beg max-span-end))
            (when (and (eq (overlay-get ov 'category) 'ml/ov-align)
                       (let ((pos (overlay-start ov)))
                         (and (not (memq pos rebuilt-starts))
                              (or (< pos scan-beg) (>= pos end)))))
              (push ov nested)))
          (setq nested (sort nested (lambda (a b) (< (overlay-start a) (overlay-start b)))))
          (dolist (owner nested)
            (ml/rebuild-align-owner owner)))))))

(defun ml/jit-block-aligner (beg end)
  (when magic-latex-enable-block-align
    (save-excursion
      (let ((scan-beg (ml/goto-enclosing-block-start beg ml/align-command-regexp)))
        (ml/refresh-enclosing-align-overlays scan-beg end)
        (ml/remove-align-overlays scan-beg end)
        (dolist (command ml/align-commands)
          (save-excursion
            (goto-char scan-beg)
            (while (funcall (car command) end)
              (ml/make-align-overlay (match-beginning 0) (match-end 0)
                                     (match-beginning 1) (match-end 1)
                                     (cdr command)))))))))

;; + pretty symbol/suscript

(defconst ml/decoration-commands
  '(("\\\\\\(\\(?:\\(?:text\\|math\\)\\(?:md\\|rm\\|sf\\|tt\\)\\)\\|verb\\)\\>"
     . (propertize "T" 'face 'ml/type))
    ("\\\\\\(?:emph\\|\\(?:text\\|math\\)\\(?:it\\|sl\\)\\)\\>"
     . (propertize "I" 'face 'italic))
    ("\\\\\\(?:b\\(?:m\\|oldsymbol\\)\\|pmb\\|text\\(?:bf\\|sc\\|up\\)\\)\\>"
     . (propertize "B" 'face 'bold))
    ("\\\\underline\\>"
     . (propertize "U" 'face 'underline))
    ("\\\\overline\\>"
     . (propertize "O" 'face 'ml/overline))
    ("\\\\mbox\\>" . "'")
    ("\\\\mathcal\\>" . "ℭ")
    ))

(defconst ml/relation-symbols
  '(
    ;; basic
    ("\\\\eq\\>" . "＝") ("\\\\doteq\\>" . "≐") ("\\\\equiv\\>" . "≡")
    ("\\\\sim\\>" . "～") ("\\\\simeq\\>" . "≃") ("\\\\cong\\>" . "≅")
    ("\\\\succ\\>" . "≻") ("\\\\prec\\>" . "≺")
    ("\\\\succeq\\>" . "≽") ("\\\\preceq\\>" . "≼")
    ("\\\\approx\\>" . "≒")
    ("\\\\le\\(?:q\\)?\\>" . "≦") ("\\\\ge\\(?:q\\)?\\>" . "≧")
    ("\\\\lesssim\\>" . "≲") ("\\\\gtrsim\\>" . "≳")
    ("\\\\ll\\>" . "≪") ("\\\\gg\\>" . "≫")
    ("\\\\to\\>" . "→") ("\\\\mapsto\\>" . "↦")
    ("\\\\colon\\>" . ":")
    ("\\\\propto\\>" . "∝")

    ;; set
    ("\\\\subseteq\\>" . "⊆") ("\\\\subset\\>" . "⊂")
    ("\\\\supseteq\\>" . "⊇") ("\\\\supset\\>" . "⊃")
    ("\\\\in\\>" . "∈") ("\\\\ni\\>" . "∋")
    ("\\\\sqsubseteq\\>" . "⊑") ("\\\\sqsupseteq\\>" . "⊒")

    ;; logic
    ("\\\\models\\>" . "⊧") ("\\\\vDash\\>" . "⊨")
    ("\\\\vdash\\>" . "⊢") ("\\\\dashv\\>" . "⊣")
    ("\\\\rightarrow\\>" . "→") ("\\\\leftarrow\\>" . "←")
    ("\\\\leftrightarrow\\>" . "↔") ("\\\\Leftarrow\\>" . "⇐")
    ("\\\\Rightarrow\\>" . "⇒") ("\\\\Leftrightarrow\\>" . "⇔")
    ("\\\\implies\\>" . "⟹")

    ;; geometry
    ("\\\\parallel\\>" . "∥") ("\\\\perp\\>" . "⊥")

    ;; ???
    ("\\\\asymp\\>" . "≍") ("\\\\smile\\>" . "⌣") ("\\\\frown\\>" . "⌢")
    ("\\\\lhd\\>" . "⊲") ("\\\\unlhd\\>" . "⊴")
    ("\\\\rhd\\>" . "⊳") ("\\\\unrhd\\>" . "⊵")
    ("\\\\\\(?:bowtie\\|Join\\)\\>" . "⋈")
    ))

;; Use composition so that it matches with \not command
(defconst ml/negrel-symbols
  '(("\\\\neq\\>" . (compose-chars ?／ ?＝))
    ("\\\\notin\\>" . (compose-chars ?／ ?∈))
    ("\\\\notni\\>" . (compose-chars ?／ ?∋))))

(defconst ml/operator-symbols
  '(
    ;; set
    ("\\\\mid\\>" . "｜") ("\\\\\\(?:set\\)?minus\\>" . "＼")
    ("\\\\\\(?:big\\)?cup\\>" . "∪") ("\\\\\\(?:big\\)?cap\\>" . "∩")
    ("\\\\\\(?:big\\)?sqcup\\>" . "⊔") ("\\\\\\(?:big\\)?sqcap\\>" . "⊓")
    ("\\\\\\(?:big\\)?uplus\\>" . "⨄") ("\\\\amalg\\>" . "⨿")

    ;; logic
    ("\\\\exists\\>" . "∃") ("\\\\forall\\>" . "∀") ("\\\\\\(?:neg\\|lnot\\)\\>" . "￢")
    ("\\\\land\\>" . "∧") ("\\\\lor\\>" . "∨")

    ;; algebra
    ("\\\\cdot\\>" . "・") ("\\\\times\\>" . "×") ("\\\\div)\\>" . "÷")
    ("\\\\\\(?:big\\)?wedge\\>" . "∧") ("\\\\\\(?:big\\)?vee\\>" . "∨")
    ("\\\\prod\\>" . "∏") ("\\\\coprod\\>" . "∐") ("\\\\sum\\>" . "∑")

    ("\\\\\\(?:big\\)?odot\\>" . "⊙") ("\\\\oslash\\>" . "⊘")
    ("\\\\\\(?:big\\)?otimes\\>" . "⊗") ("\\\\\\(?:big\\)?oplus\\>" . "⊕")
    ("\\\\ominus\\>" . "⊖") ("\\\\ast\\>" . "∗")

    ;; analysis
    ("\\\\mp\\>" . "∓") ("\\\\pm\\>" . "±")
    ("\\\\Re\\>" . "ℜ") ("\\\\Im\\>" . "ℑ") ("\\\\angle\\>" . "∠")
    ("\\\\s\\(?:urd\\|qrt\\)\\>" . "√") ("\\\\partial\\>" . "∂")
    ("\\\\int\\>" . "∫") ("\\\\iint\\>" . "∬")
    ("\\\\iiint\\>" . "∭") ("\\\\iiiint\\>" . "⨌")
    ("\\\\oint\\>" . "∮") ("\\\\oiint\\>" . "∯") ("\\\\oiiint\\>" . "∰")
    ("\\\\ointclockwise\\>" . "∲") ("\\\\ointctrclockwise\\>" . "∳")
    ("\\\\varlimsup\\>" . (propertize "lim" 'face 'ml/overline))
    ("\\\\varliminf\\>" . (propertize "lim" 'face 'underline))

    ;; ???
    ("\\\\wp\\>" . "≀")
    ("\\\\bullet\\>" . "●")
    ("\\\\circ\\>" . "ｏ") ("\\\\bigcirc\\>" . "○")
    ("\\\\diamond\\>" . "♢") ("\\\\Diamond\\>" . "◇")
    ("\\\\star\\>" . "★") ("\\\\triangle\\>" . "△")
    ("\\\\triangleleft\\>" . "◁") ("\\\\triangleright\\>" . "▷")
    ("\\\\trianglelefteq\\>" . "⊴") ("\\\\trianglerighteq\\>" . "⊵")
    ("\\\\bigtriangleup\\>" . "△") ("\\\\bigtriangledown\\>" . "▽")
    ))

(defconst ml/arrow-symbols
  '(
    ;; harpoon
    ("\\\\leftharpoonup\\>" . "↼") ("\\\\rightharpoonup\\>" . "⇀")
    ("\\\\leftharpoondown\\>" . "↽") ("\\\\rightharpoondown\\>" . "⇁")
    ("\\\\leftrightharpoons\\>" . "⇋") ("\\\\rightleftharpoons\\>" . "⇌")
    ("\\\\upharpoonleft\\>" . "↿") ("\\\\upharpoonright\\>" . "↾")
    ("\\\\downharpoonleft\\>" . "⇃") ("\\\\downharpoonright\\>" . "⇂")

    ;; long
    ("\\\\longrightarrow\\>" . "⟶") ("\\\\longleftarrow\\>" . "⟵")
    ("\\\\Longrightarrow\\>" . "⟹") ("\\\\Longleftarrow\\>" . "⟸")
    ("\\\\longmapsto\\>" . "⟼")
    ("\\\\longleftrightarrow\\>" . "⟷") ("\\\\Longleftrightarrow\\>" . "⟺")

    ;; 45deg
    ("\\\\nearrow\\>" . "↗") ("\\\\searrow\\>" . "↘")
    ("\\\\nwarrow\\>" . "↖") ("\\\\swarrow\\>" . "↙")

    ;; 90deg
    ("\\\\uparrow\\>" . "↑") ("\\\\downarrow\\>" . "↓") ("\\\\updownarrow\\>" . "↕")
    ("\\\\upuparrows\\>" . "⇈") ("\\\\downdownarrows\\>" . "⇊")
    ("\\\\Uparrow\\>" . "⇑") ("\\\\Downarrow\\>" . "⇓") ("\\\\Updownarrow\\>" . "⇕")

    ;; others
    ("\\\\hookleftarrow\\>" . "↩") ("\\\\hookrightarrow\\>" . "↪")
    ("\\\\twoheadleftarrow\\>" . "↞") ("\\\\twoheadrightarrow\\>" . "↠")
    ("\\\\looparrowleft\\>" . "↫") ("\\\\looparrowright\\>" . "↬")
    ("\\\\rightsquigarrow\\>" . "⇝") ("\\\\leftrightsquigarrow\\>" . "↭")
    ("\\\\leftleftarrows\\>" . "⇇") ("\\\\rightrightarrows\\>" . "⇉")
    ("\\\\leftrightarrows\\>" . "⇆") ("\\\\rightleftarrows\\>" . "⇄")
    ("\\\\Lleftarrow\\>" . "⇚") ("\\\\Rrightarrow\\>" . "⇛")
    ))

(defconst ml/letter-symbols
  '(
    ;; greek (upper)
    ("\\\\Alpha\\>" .  "Α") ("\\\\Beta\\>" .  "Β")
    ("\\\\Gamma\\>" . "Γ") ("\\\\Delta\\>" . "Δ")
    ("\\\\Epsilon\\>" . "Ε") ("\\\\Zeta\\>" . "Ζ")
    ("\\\\Eta\\>" . "Η") ("\\\\Theta\\>" . "Θ")
    ("\\\\Iota\\>" . "Ι") ("\\\\Kappa\\>" . "Κ")
    ("\\\\Lambda\\>" . "Λ") ("\\\\Mu\\>" . "Μ")
    ("\\\\Nu\\>" . "Ν") ("\\\\Xi\\>" . "Ξ")
    ("\\\\Omicron\\>" . "Ο") ("\\\\Pi\\>" . "Π")
    ("\\\\Rho\\>" . "Ρ") ("\\\\Sigma\\>" . "Σ")
    ("\\\\Tau\\>" . "Τ") ("\\\\Upsilon\\>" . "Υ")
    ("\\\\Phi\\>" . "Φ") ("\\\\Chi\\>" . "Χ")
    ("\\\\Psi\\>" . "Ψ") ("\\\\Omega\\>" . "Ω")

    ;; greek (lower)
    ("\\\\alpha\\>" . "α") ("\\\\beta\\>" . "β")
    ("\\\\gamma\\>" . "γ") ("\\\\delta\\>" . "δ")
    ("\\\\\\(?:var\\)?epsilon\\>" . "ε") ("\\\\zeta\\>" . "ζ")
    ("\\\\eta\\>" . "η") ("\\\\\\(?:var\\)?theta\\>" . "θ")
    ("\\\\iota\\>" . "ι") ("\\\\kappa\\>" . "κ")
    ("\\\\lambda\\>" . "λ") ("\\\\mu\\>" . "μ")
    ("\\\\nu\\>" . "ν") ("\\\\xi\\>" . "ξ")
    ("\\\\omicron\\>" . "ο") ("\\\\\\(?:var\\)?pi\\>" . "π")
    ("\\\\\\(?:var\\)?rho\\>" . "ρ") ("\\\\\\(?:var\\)?sigma\\>" . "σ")
    ("\\\\tau\\>" . "τ") ("\\\\upsilon\\>" . "υ")
    ("\\\\\\(?:var\\)?phi\\>" . "φ") ("\\\\chi\\>" . "χ")
    ("\\\\psi\\>" . "ψ") ("\\\\omega\\>" . "ω")

    ;; latin / accented
    ("\\\\ss\\>" . "ß") ("\\\\aa\\>" . "å") ("\\\\AA\\>" . "Å")
    ("\\\\ae\\>" . "æ") ("\\\\oe\\>" . "œ") ("\\\\AE\\>" . "Æ") ("\\\\OE\\>" . "Œ")
    ("\\\\o\\>" . "ø") ("\\\\O\\>" . "Ø")

    ;; others
    ("\\\\aleph\\>" . "ℵ")
    ("\\\\hbar\\>" . "ℏ") ("\\\\ell\\>" . "ℓ") ("\\\\wp\\>" . "℘")
    ("\\\\l\\>" . "ł") ("\\\\L\\>" . "Ł") ("\\\\S\\>" . "§")
    ))

(defconst ml/other-symbols
  '(
    ;; TeX commands
    ("\\\\begin\\>" . "▽") ("\\\\end\\>" . "△")
    ;; ("\\\\begin\\>" . "◸") ("\\\\end\\>" . "◺")
    ("\\\\\\(?:bib\\)?item\\>" . "＊") ("\\\\par\\>" . "¶")
    ("\\\\ref\\>" . "☞") ("\\\\\\(?:c\\|C\\)ite\\>" . "†")
    ("\\\\footnote\\(?:mark\\)?\\>" . "‡")
    ("\\\\left\\>" . "¡") ("\\\\right\\>" . "!")
    ("~\\|\\\\\\(?:[,;\s]\\|\\(?:hs\\(?:pace\\|kip\\)\\|q?quad\\)\\>\\)" . "␣")
    ("\\\\\\(?:newline\\>\\|\\\\\\)" . "⏎")
    ("\\\\multicolumn\\>" . "|↔|")
    ("\\\\TeX\\>" . (compose-chars ?T '(cr cl -20 -45) ?E '(cr cl -20 24) ?X))
    ("\\\\LaTeX\\>" . (compose-chars ?L '(cr cl -60 35) ?A '(cr cl -18 -20)
                                     ?T '(cr cl -18 -60) ?E '(cr cl -20 5) ?X))

    ;; escaped symbols
    ("\\\\\\$" . "＄") ("\\\\%" . "％") ("\\\\#" . "＃") ("\\\\_" . "＿")
    ;; alignment character (&)
    ("&" . (compose-chars ?& ?|))

    ;; parens
    ("\\\\\\(?:{\\|lbrace\\>\\)" . "⎨")
    ("\\\\\\(?:}\\|rbrace\\>\\)" . "⎬")
    ("\\\\|" . "║")
    ("\\\\lbrack\\>" . "[") ("\\\\rbrack\\>" . "]")
    ("\\\\\\(?:double\\[\\|lBrack\\>\\)"
     . (compose-chars ?\[ '(cr cl -90 0) ?\[))
    ("\\\\\\(?:double\\]\\|rBrack\\>\\)"
     . (compose-chars ?\] '(cr cl -90 0) ?\]))
    ("\\\\lceil\\>" . "⌈") ("\\\\rceil\\>" . "⌉")
    ("\\\\lgroup\\>" . "〔") ("\\\\rgroup" . "〕")
    ("\\\\langle\\>" . "〈") ("\\\\rangle\\>" . "〉")
    ("\\\\lfloor\\>" . "⌊") ("\\\\rfloor\\>" . "⌋")

    ;; math
    ("\\\\emptyset\\>" . "∅") ("\\\\bot\\>" . "⊥") ("\\\\top\\>" . "⊤")
    ("\\\\therefore\\>" . "∴") ("\\\\because\\>" . "∵")
    ("\\\\infty\\>" . "∞") ("\\\\nabla\\>" . "∇")

    ;; music (?)
    ("\\\\flat\\>" . "♭") ("\\\\natural\\>" . "♮") ("\\\\sharp\\>" . "＃")

    ;; others
    ("\\\\dots\\>" . "…") ("\\\\cdots\\>" . "⋯")
    ("\\\\vdots\\>" . "⋮") ("\\\\ddots\\>" . "⋱")
    ("\\\\\\(?:text\\)?backslash\\>" . "＼")
    ("\\\\\\(?:qed\\|Box\\)\\>" . "□") ("\\\\lightning\\>" . "Ϟ")
    ("\\\\dag\\(?:ger\\)?\\>" . "†") ("\\\\ddag\\(?:ger\\)?\\>" . "‡")
    ("\\\\copyright\\>" . "©") ("\\\\texistregistered\\?" . "®")
    ("\\\\texttrademark\\>" . "™")
    ("\\\\clubsuit\\>" . "♣") ("\\\\diamondsuit\\>" . "♦")
    ("\\\\heartsuit\\>" . "♥") ("\\\\spadesuit\\>" . "♠")
    ("\\\\pounds\\>"  . "£") ("\\\\P\\>" . "¶")
    ("\\\\lvert\\>"  . "|") ("\\\\rvert\\>" . "|")
    ("\\\\lVert\\>"  . "ǁ") ("\\\\rVert\\>" . "ǁ")
    ))

(defconst ml/accents
  `(("\\\\\\(?:mathbb\\){\\([^}]\\)}"
     ;; . (let ((ch (string-to-char (match-string 1)))) (compose-chars ch '(cc cl -85 0) ch))
     . (let ((ch (string-to-char (match-string 1)))) (compose-chars ch '(cc cl -96 0) ch))
     )
    ("\\\\\\(?:vec\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?→))
    ("\\\\\\(?:tilde\\|~\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?~))
    ("\\\\\\(?:bar\\|=\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?-))
    ("\\\\\\(?:dot\\|\\.\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?・))
    ("\\\\\\(?:hat\\|\\^\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 45) ?^))
    ("\\\\\\(?:acute\\|'\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 45) ?'))
    ("\\\\\\(?:\"\\|H\\|ddot\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 45) ?\"))
    ("\\\\\\(?:grave\\|`\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 30) ?`))
    ("\\\\\\(?:check\\|`\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?v))
    ("\\\\\\(?:breve\\|`\\){\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?⌣))
    ("\\\\r{\\([^}]\\)}"
     . (compose-chars (string-to-char (match-string 1)) '(cc Bc 0 60) ?o))
    ))

(defconst ml/not-symbol-prefix "\\\\not[ \t\n]*"
  "Regexp prefix of the negated symbols in `ml/symbols'.")

(defconst ml/symbols
  (append (mapcar (lambda (pattern)
                    (cons (concat ml/not-symbol-prefix (car pattern))
                          (compose-string (concat "／" (cdr pattern)))))
                  (append ml/relation-symbols ml/arrow-symbols))
          ml/decoration-commands
          ml/relation-symbols
          ml/negrel-symbols
          ml/operator-symbols
          ml/arrow-symbols
          ml/letter-symbols
          ml/other-symbols
          ml/accents)
  "An alist of (REGEXP . EXPR). REGEXP is a regular expression
that matches to a command that will be prettified, and EXPR is *a
sexp* which evaluates to a display string for the command. You
can assume that the expressions are evaluated immediately after
regex search, so that you can use match data in the
expressions.")

(defun ml/copy-symbols (symbols)
  "Return a copy of SYMBOLS that shares no conses or regexps with it."
  (let ((copy (copy-tree symbols)))
    ;; `copy-tree' shares strings.  Copy regexps too so destructive
    ;; string edits to `ml/symbols' are detected by `equal'.
    (dolist (symbol copy)
      (setcar symbol (copy-sequence (car symbol))))
    copy))

(defconst ml/default-symbols (ml/copy-symbols ml/symbols)
  "Copy of the built-in `ml/symbols' table.
`ml/build-default-symbol-plan' is only used for this table.")

(defvar ml/symbol-plan-cache nil
  "Cached segmented search plan for `ml/symbols'.
A plan is a list of search segments where each segments are
either (exact COMBINED-REGEX DISPLAY-TABLE) or (regexp REGEX
DISPLAY-STRING). DISPLAY-TABLE is a hash table that maps the
command matched by the first group to its symbol.")

(defvar ml/symbol-plan-source nil
  "Snapshot of `ml/symbols' used to build `ml/symbol-plan-cache'.")

(defun ml/exact-symbol-source (symbol &optional prefix)
  "Return literal command text when SYMBOL has a simple exact regexp.
When PREFIX is non-nil, the regexp must be PREFIX followed by a
simple exact regexp."
  (let ((regex (and (string-prefix-p (or prefix "") (car symbol))
                    (substring (car symbol) (length prefix)))))
    (when (and regex
               (string-prefix-p "\\\\" regex)
               (string-suffix-p "\\>" regex)
               (> (length regex) 4)
               (string-match-p "\\`[[:alpha:]@]+\\'"
                               (substring regex 2 -2)))
      (concat "\\" (substring regex 2 -2)))))

(defun ml/exact-symbol-segment (symbols &optional prefix)
  "Return a combined search-plan segment for exact SYMBOLS.
PREFIX is passed to `ml/exact-symbol-source'."
  (let ((table (make-hash-table :test #'equal))
        sources)
    (dolist (symbol symbols)
      (let ((source (ml/exact-symbol-source symbol prefix)))
        (puthash source symbol table)
        (push source sources)))
    (list 'exact
          (concat prefix (regexp-opt (nreverse sources) t) "\\>")
          table)))

(defun ml/exact-symbol-counts ()
  "Return a hash table counting the rules of each exact command."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (symbol ml/symbols)
      (let ((source (ml/exact-symbol-source symbol)))
        (when source
          (puthash source (1+ (gethash source counts 0)) counts))))
    counts))

(defun ml/build-ordered-symbol-plan ()
  "Build an order-preserving segmented search plan for `ml/symbols'."
  (let ((counts (ml/exact-symbol-counts))
        exact-run
        plan)
    (cl-labels
        ((flush-exact-run
          ()
          (when exact-run
            (push (ml/exact-symbol-segment (nreverse exact-run)) plan)
            (setq exact-run nil))))
      (dolist (symbol ml/symbols)
        (let ((source (ml/exact-symbol-source symbol)))
          (if (and source (= 1 (gethash source counts)))
              (push symbol exact-run)
            (flush-exact-run)
            (push (list 'regexp (car symbol) symbol) plan))))
      (flush-exact-run))
    (nreverse plan)))

(defun ml/expand-command-alternation (pattern start end)
  "Expand simple finite alternation PATTERN[START..END] into a list of strings.
Supports literal `[[:alpha:]@]` characters, optional `?`, and
`\\(...\\)` / `\\(?:...\\)` groups with `\\|` branches.  Return
nil if PATTERN uses unsupported regexp constructs."
  (cl-labels
      ((parse-alt (pos)
         (let (branches
               (ok t))
           (while ok
             (let ((seq (parse-seq pos)))
               (if (not seq)
                   (setq ok nil branches nil)
                 (setq branches (nconc branches (car seq))
                       pos (cdr seq))
                 (if (and (<= (+ pos 2) end)
                          (eq ?\\ (aref pattern pos))
                          (eq ?| (aref pattern (1+ pos))))
                     (setq pos (+ pos 2))
                   (setq ok nil)))))
           (when branches
             (cons branches pos))))
       (parse-seq (pos)
         (let ((acc (list ""))
               (done nil))
           (while (and (not done) (< pos end))
             (let ((ch (aref pattern pos)))
               (cond
                ;; End of group or branch separator
                ((and (eq ch ?\\)
                      (< (1+ pos) end)
                      (memq (aref pattern (1+ pos)) '(?| ?\))))
                 (setq done t))
                ;; Group \( or \(?:
                ((and (eq ch ?\\)
                      (< (1+ pos) end)
                      (eq (aref pattern (1+ pos)) ?\())
                 (let ((gstart (+ pos 2)))
                   (when (and (<= (+ gstart 2) end)
                              (eq ?? (aref pattern gstart))
                              (eq ?: (aref pattern (1+ gstart))))
                     (setq gstart (+ gstart 2)))
                   (let ((inner (parse-alt gstart)))
                     (if (and inner
                              (<= (+ (cdr inner) 2) end)
                              (eq ?\\ (aref pattern (cdr inner)))
                              (eq ?\) (aref pattern (1+ (cdr inner)))))
                         (let ((items (car inner))
                               (next (+ (cdr inner) 2)))
                           (when (and (< next end) (eq ?? (aref pattern next)))
                             (setq items (cons "" items)
                                   next (1+ next)))
                           (setq acc (cl-loop for prefix in acc
                                              nconc (mapcar (lambda (s) (concat prefix s))
                                                            items))
                                 pos next))
                       (setq acc nil done t)))))
                ;; Literal alpha/@ character
                ((or (and (>= ch ?a) (<= ch ?z))
                     (and (>= ch ?A) (<= ch ?Z))
                     (eq ch ?@))
                 (let ((items (list (char-to-string ch)))
                       (next (1+ pos)))
                   (when (and (< next end) (eq ?? (aref pattern next)))
                     (setq items (cons "" items)
                           next (1+ next)))
                   (setq acc (cl-loop for prefix in acc
                                      nconc (mapcar (lambda (s) (concat prefix s))
                                                    items))
                         pos next)))
                (t
                 (setq acc nil done t)))))
           (when acc
             (cons acc pos)))))
    (let ((res (parse-alt start)))
      (when (and res (= (cdr res) end))
        (car res)))))

(defun ml/expand-command-sources (symbol &optional prefix)
  "Return list of literal \\COMMAND strings matched by SYMBOL, or nil.
When PREFIX is non-nil, the regexp must start with PREFIX."
  (let ((regex (and (string-prefix-p (or prefix "") (car symbol))
                    (substring (car symbol) (length prefix)))))
    (when (and regex
               (string-prefix-p "\\\\" regex)
               (string-suffix-p "\\>" regex)
               (> (length regex) 4))
      (let ((names (ml/expand-command-alternation regex 2 (- (length regex) 2))))
        (when (and names (cl-every (lambda (s) (> (length s) 0)) names))
          (mapcar (lambda (name) (concat "\\" name)) names))))))

(defun ml/precompute-symbol-display (symbol)
  "Evaluate constant built-in SYMBOL display expression once."
  (let ((expr (cdr symbol)))
    (if (stringp expr) expr (eval expr))))

(defconst ml/default-extra-symbols
  `(;; Word-boundary commands extracted from mixed built-in rules
    (exact
     ("\\hspace" . "␣") ("\\hskip" . "␣") ("\\quad" . "␣") ("\\qquad" . "␣")
     ("\\newline" . "⏎")
     ("\\lbrace" . "⎨") ("\\rbrace" . "⎬")
     ("\\lBrack" . ,(compose-chars ?\[ '(cr cl -90 0) ?\[))
     ("\\rBrack" . ,(compose-chars ?\] '(cr cl -90 0) ?\])))
    ;; Non-word literal symbols extracted from built-in rules (excluding \\,
    ;; which is searched in its own segment so a rejected escaped \\ at a
    ;; partial-region boundary cannot consume the leading \ of \% or \$).
    (literal
     ("~" . "␣") ("\\," . "␣") ("\\;" . "␣") ("\\ " . "␣")
     ("\\$" . "＄") ("\\%" . "％") ("\\#" . "＃") ("\\_" . "＿")
     ("&" . ,(compose-chars ?& ?|))
     ("\\{" . "⎨") ("\\}" . "⎬") ("\\|" . "║")
     ("\\double[" . ,(compose-chars ?\[ '(cr cl -90 0) ?\[))
     ("\\double]" . ,(compose-chars ?\] '(cr cl -90 0) ?\]))))
  "Decomposed literal and word-boundary rules for the built-in symbol table.")

(defconst ml/default-covered-regexps
  '("~\\|\\\\\\(?:[,;\s]\\|\\(?:hs\\(?:pace\\|kip\\)\\|q?quad\\)\\>\\)"
    "\\\\\\(?:newline\\>\\|\\\\\\)"
    "\\\\\\$" "\\\\%" "\\\\#" "\\\\_" "&"
    "\\\\\\(?:{\\|lbrace\\>\\)"
    "\\\\\\(?:}\\|rbrace\\>\\)"
    "\\\\|"
    "\\\\\\(?:double\\[\\|lBrack\\>\\)"
    "\\\\\\(?:double\\]\\|rBrack\\>\\)")
  "Built-in non-accent regexps covered by `ml/default-extra-symbols'.")

(defun ml/default-accent-segment ()
  "Build a single combined search-plan segment for built-in `ml/accents'."
  (let ((table (make-hash-table :test #'equal))
        (specs `(("mathbb" . ,(lambda ()
                                (let ((ch (char-after (match-beginning 2))))
                                  (compose-chars ch '(cc cl -96 0) ch))))
                 ("vec"    . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?→)))
                 ("tilde"  . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?~)))
                 ("~"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?~)))
                 ("bar"    . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?-)))
                 ("="      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?-)))
                 ("dot"    . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?・)))
                 ("."      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?・)))
                 ("hat"    . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?^)))
                 ("^"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?^)))
                 ("acute"  . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?')))
                 ("'"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?')))
                 ("\""     . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?\")))
                 ("H"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?\")))
                 ("ddot"   . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 45) ?\")))
                 ("grave"  . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 30) ?`)))
                 ("`"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 30) ?`)))
                 ("check"  . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?v)))
                 ("breve"  . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?⌣)))
                 ("r"      . ,(lambda () (compose-chars (char-after (match-beginning 2)) '(cc Bc 0 60) ?o)))))
        names)
    (dolist (spec specs)
      (puthash (car spec) (cdr spec) table)
      (push (car spec) names))
    (list 'exact
          (concat "\\\\" (regexp-opt (nreverse names) t) "{\\([^}]\\)}")
          table)))

(defun ml/build-default-symbol-plan ()
  "Build a compact search plan for the built-in symbol table.
Unlike `ml/build-ordered-symbol-plan', this batches negated
commands, word-boundary commands, literal symbols, and built-in
accents into compact combined segments.  The built-in rules
render the same in this order."
  (let ((not-table (make-hash-table :test #'equal))
        (word-table (make-hash-table :test #'equal))
        (lit-table (make-hash-table :test #'equal))
        (accent-regexps (mapcar #'car ml/accents))
        not-sources word-sources lit-sources regexps)
    (dolist (symbol ml/symbols)
      (let* ((rx (car symbol))
             (not-cmds (ml/expand-command-sources symbol ml/not-symbol-prefix))
             (word-cmds (unless not-cmds (ml/expand-command-sources symbol))))
        (cond
         (not-cmds
          (let ((disp (ml/precompute-symbol-display symbol)))
            (dolist (src not-cmds)
              (unless (gethash src not-table)
                (puthash src disp not-table)
                (push src not-sources)))))
         (word-cmds
          (let ((disp (ml/precompute-symbol-display symbol)))
            (dolist (src word-cmds)
              (unless (gethash src word-table)
                (puthash src disp word-table)
                (push src word-sources)))))
         ((or (member rx ml/default-covered-regexps)
              (member rx accent-regexps))
          nil)
         (t
          (push (list 'regexp rx (ml/precompute-symbol-display symbol)) regexps)))))
    (dolist (pair (cdr (assq 'exact ml/default-extra-symbols)))
      (unless (gethash (car pair) word-table)
        (puthash (car pair) (cdr pair) word-table)
        (push (car pair) word-sources)))
    (dolist (pair (cdr (assq 'literal ml/default-extra-symbols)))
      (unless (gethash (car pair) lit-table)
        (puthash (car pair) (cdr pair) lit-table)
        (push (car pair) lit-sources)))
    `(,(list 'exact
             (concat ml/not-symbol-prefix
                     (regexp-opt (nreverse not-sources) t)
                     "\\>")
             not-table)
      ,(list 'exact
             (concat (regexp-opt (nreverse word-sources) t) "\\>")
             word-table)
      ,(list 'regexp "\\\\\\\\" "⏎")
      ,(list 'exact
             (regexp-opt (nreverse lit-sources) t)
             lit-table)
      ,(ml/default-accent-segment)
      ,@(nreverse regexps))))

(defun ml/build-symbol-plan ()
  "Build a segmented search plan for `ml/symbols'."
  (if (equal ml/symbols ml/default-symbols)
      (ml/build-default-symbol-plan)
    (ml/build-ordered-symbol-plan)))

(defun ml/symbol-plan ()
  "Return a cached search plan corresponding to `ml/symbols'."
  (unless (equal ml/symbol-plan-source ml/symbols)
    (setq ml/symbol-plan-source (ml/copy-symbols ml/symbols)
          ml/symbol-plan-cache (ml/build-symbol-plan)))
  ml/symbol-plan-cache)

(defun ml/apply-symbol (symbol)
  "Create a pretty overlay for the current SYMBOL match.
SYMBOL may be a precomputed display string, a zero-argument
function returning a display string, or a `(REGEXP . EXPR)' rule."
  (let* ((beg (match-beginning 0))
         (end (match-end 0))
         (old-overlay
          (ml/overlay-at beg 'category 'ml/ov-pretty))
         (priority-base
          (and old-overlay (or (overlay-get old-overlay 'priority) 1)))
         (old-display (and old-overlay (overlay-get old-overlay 'display))))
    (unless (stringp old-display)
      (let ((display
             (cond ((stringp symbol) symbol)
                   ((functionp symbol) (funcall symbol))
                   (t (let ((expr (cdr symbol)))
                        (if (stringp expr) expr (eval expr)))))))
        (ml/make-pretty-overlay
         beg end
         'priority (when old-overlay (1+ priority-base))
         'display (propertize display 'display old-display))))))

(defun ml/prettify-symbols (beg end)
  "Create symbol overlays between BEG and END."
  (dolist (segment (ml/symbol-plan))
    (save-excursion
      (goto-char beg)
      (let ((regex (cadr segment)))
        (while (ml/search-regexp-noerror regex end nil t)
          (ml/apply-symbol
           (if (eq 'exact (car segment))
               (gethash (match-string-no-properties 1) (nth 2 segment))
             (nth 2 segment))))))))

(defun ml/delete-overlay (ov &rest _)
  "Delete overlay OV when its covered text is modified."
  (delete-overlay ov))

(defconst ml/pretty-overlay-hooks (list #'ml/delete-overlay)
  "Modification hooks shared by overlays created with `ml/make-pretty-overlay'.")

(defun ml/make-pretty-overlay (from to &rest props)
  "Make an overlay from FROM to TO, that has PROPS as its
properties. The overlay is removed as soon as the text between
FROM and TO is modified."
  (let ((ov (make-overlay from to)))
    (overlay-put ov 'category 'ml/ov-pretty)
    (overlay-put ov 'modification-hooks ml/pretty-overlay-hooks)
    (overlay-put ov 'insert-in-front-hooks ml/pretty-overlay-hooks)
    (while props
      (overlay-put ov (car props) (cadr props))
      (setq props (cddr props)))
    ov))

(defun ml/remove-pretty-overlays (beg end)
  "Remove all overlays created with `ml/make-pretty-overlay'
between BEG and END."
  (remove-overlays beg end 'category 'ml/ov-pretty))

(defun ml/search-suscript-noerror (point-safe limit)
  "Like `ml/search-suscript', but return nil on failure instead of signaling."
  (let ((pos (point))
        found)
    (while (and (not found)
                (ml/search-regexp-noerror
                 ;; 1( _^ delims ) 2(  character   |   \  (       command-name          )  | 3( { )  )
                 "\\([_^][ \t]*\\)\\([^ \t\n\\{}]\\|\\\\\\(?:[a-zA-Z@]+\\**\\|[^ \t\n]\\)\\|\\({\\)\\)"
                 limit nil point-safe))
      (let ((delim-beg (match-beginning 1))
            (delim-end (match-end 1))
            (body-beg (match-beginning 2))
            (body-end (match-end 2))
            (brace-beg (match-beginning 3)))
        (if (not brace-beg)
            (let ((res (list delim-beg delim-end body-beg body-end)))
              (goto-char delim-end)
              (set-match-data res)
              (setq found res))
          (when (ml/skip-blocks-noerror 1 nil nil t)
            (let ((res (list delim-beg delim-end body-beg (point))))
              (goto-char delim-end)
              (set-match-data res)
              (setq found res))))))
    (if found
        found
      (goto-char pos)
      nil)))

(defun ml/search-suscript (point-safe limit)
  "Search forward something like \"^{BODY}\" or \"_{BODY}\" and
set (match-string 0) to \"_\" or \"^\", (match-string 1) to
\"{BODY}\". when POINT-SAFE is non-nil, the point must not be in
the command name."
  (or (ml/search-suscript-noerror point-safe limit)
      (signal 'search-failed (list "suscript"))))

(defun ml/jit-prettifier (beg end)
  (goto-char beg)
  (ml/remove-pretty-overlays beg end)
  ;; prettify suscripts
  (when magic-latex-enable-suscript
    (save-excursion
      (while (ml/search-suscript-noerror t end)
        (let* ((body-beg (match-beginning 1))
               (body-end (match-end 1))
               (delim-beg (match-beginning 0))
               (delim-end (match-end 0))
               ;; the point can be already prettified in a recursive
               ;; suscript like "a_{b_c}".
               (oldov (ml/overlay-at body-beg 'category 'ml/ov-pretty))
               (oldprop (and oldov (overlay-get oldov 'display)))
               (priority-base (and oldov (or (overlay-get oldov 'priority) 0)))
               (raise-base (or (cadr (assoc 'raise oldprop)) 0.0))
               (height-base (or (cadr (assoc 'height oldprop)) 1.0))
               (_ (ml/make-pretty-overlay delim-beg delim-end 'invisible t))
               ;; new overlay must have higher priority than the old
               ;; one.
               (ov (ml/make-pretty-overlay
                    body-beg body-end 'priority (when oldov (1+ priority-base)))))
          (cl-case (string-to-char (match-string 0))
            ((?_) (overlay-put
                   ov 'display
                   `((raise ,(- raise-base 0.2)) (height ,(* height-base 0.8)))))
            ((?^) (overlay-put
                   ov 'display
                   `((raise ,(+ raise-base 0.2)) (height ,(* height-base 0.8))))))))))
  ;; prettify symbols
  (when magic-latex-enable-pretty-symbols
    (ml/prettify-symbols beg end)))

;; + activate

(defun ml/post-command-function ()
  (when magic-latex-enable-minibuffer-echo
    (let ((ov (ml/overlay-at (point) 'category 'ml/ov-pretty))
          (message-log-max nil)) ; do not insert to *Messages* buffer
      (when ov
        (message "%s" (buffer-substring-no-properties
                       (overlay-start ov) (overlay-end ov)))))))

(defvar-local ml/saved-syntax-table nil
  "Buffer syntax table before `magic-latex-buffer' was enabled.")

(defvar-local ml/removed-extend-region-functions nil
  "AUCTeX `font-lock-extend-region-functions' removed while active.")

(defconst ml/redundant-extend-region-functions
  '(font-latex-extend-region-backwards-math)
  "AUCTeX extend-region hooks unused by `ml/keywords'.")

(defun ml/select-syntax-table ()
  "Return the syntax table to use for `magic-latex-buffer' in this buffer.
In AUCTeX buffers using `font-latex-syntactic-face-function', keep `$'
as a math delimiter so `LaTeX-verbatim-p' does not treat inline math as
verbatim; only treat apostrophe as punctuation for symbol boundaries."
  (if (eq font-lock-syntactic-face-function 'font-latex-syntactic-face-function)
      (let ((st (copy-syntax-table (syntax-table))))
        (modify-syntax-entry ?\' "." st)
        st)
    ml/syntax-table))

;;;###autoload
(define-minor-mode magic-latex-buffer
  "Minor mode that highlights latex document magically."
  :init-value nil
  :global nil
  :lighter " mLaTeX"
  (if magic-latex-buffer
      (progn
        (add-hook 'post-command-hook 'ml/post-command-function nil t)
        (jit-lock-mode 1)
        (setq-local font-lock-multiline t)
        (unless ml/saved-syntax-table
          (setq ml/saved-syntax-table (syntax-table)))
        (set-syntax-table (ml/select-syntax-table))
        (font-lock-add-keywords nil ml/keywords 'set)
        (when (local-variable-p 'font-lock-extend-region-functions)
          (dolist (fn ml/redundant-extend-region-functions)
            (when (memq fn font-lock-extend-region-functions)
              (remove-hook 'font-lock-extend-region-functions fn t)
              (unless (memq fn ml/removed-extend-region-functions)
                (push fn ml/removed-extend-region-functions)))))
        (jit-lock-register 'ml/jit-prettifier)
        (jit-lock-register 'ml/jit-block-highlighter)
        (jit-lock-register 'ml/jit-block-aligner)
        ;; our prettifiers assume that the region is already fontified
        ;; (to recognize verbatim environments, constants and
        ;; comments), thus we need to push `font-lock-fontify-region'
        ;; before our prettifiers.
        (jit-lock-register 'font-lock-fontify-region)
        (set (make-local-variable 'iimage-mode-image-regex-alist)
             `((,(concat "\\\\includegraphics[\s\t]*\\(?:\\[[^]]*\\]\\)?[\s\t]*"
                         "{\\(" iimage-mode-image-filename-regex "\\)}") . 1)))
        (when magic-latex-enable-inline-image (iimage-mode 1)))
    (remove-hook 'post-command-hook 'ml/post-command-function t)
    (when ml/saved-syntax-table
      (set-syntax-table ml/saved-syntax-table)
      (setq ml/saved-syntax-table nil))
    (jit-lock-unregister 'ml/jit-prettifier)
    (jit-lock-unregister 'ml/jit-block-highlighter)
    (jit-lock-unregister 'ml/jit-block-aligner)
    (jit-lock-unregister 'font-lock-fontify-region)
    (ml/remove-block-overlays (point-min) (point-max))
    (ml/remove-pretty-overlays (point-min) (point-max))
    (ml/remove-align-overlays (point-min) (point-max))
    (let ((had-local-extend (local-variable-p 'font-lock-extend-region-functions))
          (saved-extend (and (local-variable-p 'font-lock-extend-region-functions)
                             (copy-sequence font-lock-extend-region-functions))))
      (font-lock-refresh-defaults)
      (if had-local-extend
          (setq-local font-lock-extend-region-functions saved-extend)
        (kill-local-variable 'font-lock-extend-region-functions)))
    (when ml/removed-extend-region-functions
      (dolist (fn (nreverse ml/removed-extend-region-functions))
        (add-hook 'font-lock-extend-region-functions fn t t))
      (setq ml/removed-extend-region-functions nil))
    (iimage-mode -1)))

;; + provide

(provide 'magic-latex-buffer)

;;; magic-latex-buffer.el ends here
