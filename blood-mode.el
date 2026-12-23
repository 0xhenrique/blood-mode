;;; blood-mode.el --- Major mode for the Blood language  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  0xhenrique

;; Author: 0xhenrique
;; URL: https://github.com/0xhenrique/blood-mode
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; Keywords: languages, tools

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Editing support for Blood (https://blood-lang.org):
;;
;; - highlighting, Imenu and defun navigation from the official
;;   tree-sitter grammar;
;; - indentation that also works while the code does not parse yet;
;; - commands that run `blood check', `test', `lint', `build' and `run'
;;   in a compilation buffer, including the test at point and the replay
;;   of a failing property test;
;; - documentation lookup with `blood show';
;; - Eglot set up to use `blood lsp'.
;;
;; Without the grammar the mode still provides indentation, comments,
;; string highlighting and most commands.

;;; Code:

(require 'compile)
(require 'project)
(require 'treesit)
(eval-when-compile (require 'subr-x))

(defvar eglot-server-programs)

(defgroup blood nil
  "Support for the Blood language."
  :group 'languages
  :link '(url-link "https://github.com/0xhenrique/blood-mode"))

(defcustom blood-program "blood"
  "Name or absolute path of the `blood' executable."
  :type 'string
  :risky t)

(defcustom blood-indent-offset 4
  "Number of columns for each indentation step."
  :type 'natnum
  :safe #'natnump)

;; Keep this in step with the grammar the font-lock queries were tested on.
(defconst blood--grammar-source
  '(blood "https://github.com/anomalyco/tree-sitter-blood"
          :commit "53868306130cb4039580b2d12bf9d57684f93ab8")
  "Entry for `treesit-language-source-alist'.")

(add-to-list 'treesit-language-source-alist blood--grammar-source t)

;;;; Syntax

(defvar blood-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?/ ". 12" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?\" "\"" table)
    ;; Only character literals use the single quote.
    (modify-syntax-entry ?' "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?_ "_" table)
    (dolist (char '(?+ ?- ?* ?% ?& ?| ?^ ?! ?~ ?< ?> ?= ?? ?@ ?$ ?# ?. ?, ?\; ?:))
      (modify-syntax-entry char "." table))
    table)
  "Syntax table for `blood-mode'.")

(defconst blood--char-literal "'\\(?:[^'\\\n]\\|\\\\[^\n]\\)[^'\n]*'"
  "Regexp matching a character literal.")

(defun blood--skip-interpolation ()
  "Move past the rest of a `${...}', with point just after its brace.
Return nil if it is unterminated."
  (let ((depth 1))
    (while (and (> depth 0)
                (re-search-forward "//\\|[]['\"{}]" nil 'move))
      (pcase (char-before)
        (?\{ (setq depth (1+ depth)))
        (?\} (setq depth (1- depth)))
        (?\" (unless (blood--skip-string) (goto-char (point-max))))
        (?' (backward-char)
            (if (looking-at blood--char-literal)
                (goto-char (match-end 0))
              (forward-char)))
        (?/ (forward-line 1))))
    (= depth 0)))

(defun blood--skip-string ()
  "Move past the rest of a plain string, with point just after its quote.
Return nil if it is unterminated."
  (let (done)
    (while (and (not done) (not (eobp)))
      (skip-chars-forward "^\"\\\\$")
      (pcase (char-after)
        (?\" (forward-char) (setq done t))
        (?\\ (forward-char (min 2 (- (point-max) (point)))))
        (?$ (forward-char)
            (pcase (char-after)
              (?$ (forward-char))
              (?\{ (forward-char) (blood--skip-interpolation))))))
    done))

(defun blood--put-syntax (pos syntax)
  "Give the character at POS the syntax described by SYNTAX."
  (put-text-property pos (1+ pos) 'syntax-table (string-to-syntax syntax)))

(defun blood--mark-verbatim (beg end)
  "Make the text from BEG to END one string without escapes."
  (save-excursion
    (goto-char (1+ beg))
    (while (search-forward "\\" (1- end) t)
      (blood--put-syntax (1- (point)) ".")))
  (blood--put-syntax beg "|")
  (blood--put-syntax (1- end) "|"))

(defun blood--propertize-string ()
  "Give the string whose opening quote is before point its syntax.
Leave point after the string."
  (let ((beg (1- (point))))
    (cond
     ;; r"...", r#"..."#
     ((save-excursion
        (goto-char beg)
        (skip-chars-backward "#")
        (and (eq (char-before) ?r)
             (not (memq (char-syntax (or (char-before (1- (point))) ?\s))
                        '(?w ?_)))))
      (let ((hashes (make-string (save-excursion
                                   (goto-char beg)
                                   (- (skip-chars-backward "#")))
                                 ?#)))
        (when (search-forward (concat "\"" hashes) nil 'move)
          (blood--mark-verbatim beg (- (point) (length hashes))))))
     ((looking-at-p "\"\"")
      (forward-char 2)
      (when (search-forward "\"\"\"" nil 'move)
        (blood--mark-verbatim beg (point))))
     ;; b"..." and c"..." have escapes without interpolation.
     ((save-excursion
        (goto-char beg)
        (and (memq (char-before) '(?b ?c))
             (not (memq (char-syntax (or (char-before (1- (point))) ?\s))
                        '(?w ?_)))))
      (re-search-forward "\\=\\(?:[^\"\\\n]\\|\\\\[^\n]\\)*\"" nil 'move))
     ((blood--skip-string)
      ;; Quotes nested in an interpolation do not end the string.
      (let ((end (1- (point))))
        (save-excursion
          (goto-char (1+ beg))
          (while (re-search-forward "\\\\.\\|[\"']" end t)
            (unless (eq (char-after (match-beginning 0)) ?\\)
              (blood--put-syntax (1- (point)) ".")))))))))

(defun blood--syntax-propertize (start end)
  "Set syntax properties for the literals between START and END."
  (goto-char start)
  (let ((state (syntax-ppss)))
    (when (nth 8 state)
      (goto-char (nth 8 state))))
  ;; A literal can end after END.
  (while (and (< (point) end)
              (re-search-forward "//\\|['\"]" end t))
    (pcase (char-before)
      (?/ (end-of-line))
      (?' (backward-char)
          (if (looking-at blood--char-literal)
              (goto-char (match-end 0))
            (forward-char)))
      (?\" (blood--propertize-string)))))

;;;; Font lock

(defconst blood--keywords
  '("namespace" "struct" "enum" "const" "test" "prop" "trait" "impl" "type"
    "service" "shareable" "extern" "default" "layer" "bundle" "linear" "dyn"
    "requires" "ensures" "needs" "fails" "where" "let" "mut" "move" "view"
    "is" "as" "in" "from" "catch" "provide" "defer" "errdefer" "fn"
    "if" "else" "match" "loop" "while" "for" "continue" "return" "break"
    "try" "assert" "fail" "scope" "fork" "all" "race" "race_ok"
    "with_timeout")
  "Anonymous keyword nodes of the grammar.")

(defconst blood--operators
  '("+" "-" "*" "/" "%" "&" "|" "^" "!" "~" ".." "..=" "..." "->" "=>" "=="
    "!=" "<=" ">=" "<<" ">>" "&&" "||" "??" "+=" "-=" "*=" "/=" "%=" "&="
    "|=" "^=" "<<=" ">>=" "=" "<" ">" "?")
  "Anonymous operator nodes of the grammar.")

(defun blood--fontify-interpolation (node override start end &rest _)
  "Fontify the delimiters of the interpolation NODE.
For OVERRIDE, START and END, see `treesit-font-lock-rules'."
  (let ((beg (treesit-node-start node))
        (fin (treesit-node-end node)))
    (treesit-fontify-with-override
     beg (+ beg 2) 'font-lock-misc-punctuation-face override start end)
    (treesit-fontify-with-override
     (1- fin) fin 'font-lock-misc-punctuation-face override start end)))

(defun blood--fontify-function-name (node override start end &rest _)
  "Fontify NODE, a part of the name in a function definition.
In `Vec.push', only the last part names the function.
For OVERRIDE, START and END, see `treesit-font-lock-rules'."
  (treesit-fontify-with-override
   (treesit-node-start node) (treesit-node-end node)
   (if (equal (treesit-node-type (treesit-node-next-sibling node)) ".")
       'font-lock-type-face
     'font-lock-function-name-face)
   override start end))

(defun blood--font-lock-rules ()
  "Return the compiled value for `treesit-font-lock-settings'."
  (treesit-font-lock-rules
   :language 'blood
   :feature 'comment
   '((line_comment) @font-lock-comment-face
     (shebang) @font-lock-comment-face
     (doc_comment) @font-lock-doc-face)

   :language 'blood
   :feature 'definition
   '((fn_item [(identifier) (raw_identifier)] @blood--fontify-function-name)
     (struct_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (enum_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (type_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (trait_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (service_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (layer_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (bundle_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (const_item [(identifier) (raw_identifier)] @font-lock-constant-face)
     (namespace_item [(identifier) (raw_identifier)] @font-lock-constant-face)
     (variant name: [(identifier) (raw_identifier)] @font-lock-constant-face)
     (field name: [(identifier) (raw_identifier)]
            @font-lock-property-name-face)
     (parameter name: [(identifier) (raw_identifier)]
                @font-lock-variable-name-face)
     (closure_parameter name: [(identifier) (raw_identifier)]
                        @font-lock-variable-name-face)
     (block_params name: [(identifier) (raw_identifier)]
                   @font-lock-variable-name-face)
     (loop_state name: [(identifier) (raw_identifier)]
                 @font-lock-variable-name-face)
     (let_member name: [(identifier) (raw_identifier)]
                 @font-lock-variable-name-face)
     (let_statement
      pattern: (primary (path :anchor (path_segment) @font-lock-variable-name-face
                              :anchor))))

   :language 'blood
   :feature 'keyword
   `([,@blood--keywords] @font-lock-keyword-face
     (visibility) @font-lock-keyword-face
     (quote_open) @font-lock-keyword-face
     (self) @font-lock-keyword-face
     (manifest_item ["Package" "Workspace"] @font-lock-keyword-face))

   ;; Only the literal parts, so that interpolated code keeps its own faces.
   :language 'blood
   :feature 'string
   '((string "\"" @font-lock-string-face)
     (string_content) @font-lock-string-face
     (string_dollar_raw) @font-lock-string-face
     [(raw_string) (block_string) (bytes_string) (c_string) (char)]
     @font-lock-string-face)

   :language 'blood
   :feature 'escape-sequence
   :override t
   '([(escape_sequence) (string_dollar)] @font-lock-escape-face)

   :language 'blood
   :feature 'interpolation
   :override t
   '((interpolation_name) @font-lock-variable-use-face
     (interpolation_expression) @blood--fontify-interpolation)

   :language 'blood
   :feature 'type
   '([(scalar_type) (self_type)] @font-lock-type-face
     (type_path) @font-lock-type-face
     (type_parameter name: [(identifier) (raw_identifier)]
                     @font-lock-type-face))

   :language 'blood
   :feature 'attribute
   :override t
   '((attribute "@" @font-lock-preprocessor-face)
     (attribute [(identifier) (raw_identifier)] @font-lock-preprocessor-face)
     (pin) @font-lock-preprocessor-face)

   :language 'blood
   :feature 'constant
   '((boolean) @font-lock-constant-face
     (implicit_variant [(identifier) (raw_identifier)]
                       @font-lock-constant-face)
     (dollar_hole "$" @font-lock-preprocessor-face))

   :language 'blood
   :feature 'number
   '([(number) (tuple_index)] @font-lock-number-face)

   :language 'blood
   :feature 'constructor
   '((construct_expr (path (path_segment) @font-lock-type-face :anchor))
     (construct_expr (member_expr property: (identifier)
                                  @font-lock-type-face)))

   :language 'blood
   :feature 'function
   '((call_expr
      function: (primary (path (path_segment) @font-lock-function-call-face
                               :anchor)))
     (call_expr
      function: (member_expr property: (identifier)
                             @font-lock-function-call-face))
     (generic_call_expr
      function: (primary (path (path_segment) @font-lock-function-call-face
                               :anchor)))
     (generic_call_expr
      function: (member_expr property: (identifier)
                             @font-lock-function-call-face)))

   :language 'blood
   :feature 'property
   '((member_expr property: [(identifier) (raw_identifier)]
                  @font-lock-property-use-face)
     (field_initializer name: [(identifier) (raw_identifier)]
                        @font-lock-property-use-face))

   :language 'blood
   :feature 'operator
   `([,@blood--operators] @font-lock-operator-face)

   :language 'blood
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'blood
   :feature 'delimiter
   '(["," ";" ":" "::" "."] @font-lock-delimiter-face)))

(defvar blood--font-lock-features
  '((comment definition)
    (keyword string type)
    (attribute constant constructor escape-sequence interpolation number)
    (function property operator bracket delimiter))
  "Value for `treesit-font-lock-feature-list'.")

;;;; Indentation

(defconst blood--leading-continuation
  (concat "\\(?:"
          ;; A method chain; `.Variant' and `.{' start a new expression.
          "\\.[a-z_0-9]"
          "\\|&&\\|||\\|\\?\\?\\|->\\|="
          "\\|[-+*/%^<>|&!]=?[ \t]"
          "\\|\\(?:needs\\|fails\\|where\\|requires\\|ensures\\|from"
          "\\|else\\|catch\\)\\_>"
          "\\)")
  "Regexp matching the start of a line that continues the previous one.")

(defconst blood--clause
  "\\(?:->\\|\\(?:needs\\|fails\\|where\\|requires\\|ensures\\|from\\)\\_>\\)"
  "Regexp matching the start of a line that continues a signature.")

(defconst blood--operator-line
  "\\(?:&&\\|||\\|\\?\\?\\|[-+*/%^<>|&!=]=?[ \t]\\)"
  "Regexp matching the start of a line that continues an expression.")

(defconst blood--trailing-continuation
  "\\(?:[-+*/%^&|=<]\\|\\?\\?\\|[-=]>\\)"
  "Regexp matching the end of a line that the next one continues.")

(defun blood--backward-code ()
  "Move back over whitespace and comments."
  (forward-comment (- (point))))

(defun blood--logical-line-start (limit)
  "Move to the first code on the line where the code before point starts.
If that line closes a bracket or string opened above, use the line where
it opens.  Do not go before LIMIT.  Point must be outside the brackets."
  (let ((depth (car (syntax-ppss))) state)
    (while (progn
             (back-to-indentation)
             (setq state (syntax-ppss))
             ;; Stopping at LIMIT also guarantees progress.
             (and (> (point) limit)
                  (or (nth 3 state) (> (car state) depth))))
      (if (nth 3 state)
          (goto-char (nth 8 state))
        (goto-char (nth depth (nth 9 state)))
        (blood--opening-line-start limit)))
    (when (< (point) limit)
      (goto-char limit))))

(defun blood--opening-line-start (limit)
  "Move to the line that the bracket after point is indented with.
Do not go before LIMIT."
  (let ((block (looking-at-p "{[ \t]*\\(?://.*\\)?$")))
    (blood--logical-line-start limit)
    ;; The body of a function lines up with `fn', not with a clause that
    ;; has its own line.  Likewise, the body of an `if' does not line up
    ;; with the last line of a long condition.
    (while (and (> (point) limit)
                (or (looking-at-p blood--clause)
                    (and block
                         (or (looking-at-p blood--operator-line)
                             (save-excursion
                               (blood--backward-code)
                               (and (> (point) limit)
                                    (looking-back "&&\\|||"
                                                  (- (point) 2)))))))
                (progn (blood--backward-code) (> (point) limit)))
      (blood--logical-line-start limit))))

(defun blood--open-indent (open)
  "Return the indentation of the code that the bracket at OPEN belongs to."
  (if (null open)
      0
    (save-excursion
      (goto-char open)
      (blood--opening-line-start
       (if-let* ((outer (nth 1 (syntax-ppss)))) (1+ outer) (point-min)))
      (current-indentation))))

(defun blood--calculate-indent ()
  "Return the column for the current line, or nil to leave it alone."
  (save-excursion
    (back-to-indentation)
    (let* ((case-fold-search nil)
           (state (syntax-ppss))
           (open (nth 1 state)))
      (cond
       ((nth 3 state) nil)
       ((memq (char-after) '(?\) ?\] ?\}))
        (blood--open-indent open))
       (t
        (let* ((base (if open
                         (+ (blood--open-indent open) blood-indent-offset)
                       0))
               (leading (looking-at-p blood--leading-continuation))
               (limit (if open (1+ open) (point-min))))
          (blood--backward-code)
          (cond
           ;; First thing inside the bracket, or in the buffer.
           ((<= (point) limit) base)
           ;; A new element, even if it is a closure such as `|| { 1 }'.
           ((memq (char-before) '(?, ?\;)) base)
           ;; `foo { x =>' and `foo { (x) -> T =>' only name the parameters.
           ((and open (blood--closure-header-p open)) base)
           ((or leading
                (looking-back blood--trailing-continuation
                              (max limit (- (point) 2))))
            (blood--continuation-indent limit leading))
           (t base))))))))

(defun blood--closure-header-p (open)
  "Return non-nil if only closure parameters lie between OPEN and point."
  (and (eq (char-after open) ?\{)
       (looking-back "=>" (- (point) 2))
       (save-excursion
         (let ((end (- (point) 2)))
           (goto-char (1+ open))
           (skip-chars-forward " \t")
           (and (<= (point) end)
                (= (line-number-at-pos open) (line-number-at-pos end))
                (not (save-excursion
                       (re-search-forward "=>\\|[.\"']" end t))))))))

(defun blood--next-code-p (regexp)
  "Return non-nil if the code after point matches REGEXP."
  (save-excursion
    (forward-comment (point-max))
    (looking-at-p regexp)))

(defun blood--continuation-indent (limit leading)
  "Return the column for a line that continues the code before point.
LIMIT is where the enclosing bracket's contents start.  LEADING is
non-nil if the line itself starts with an operator or a clause."
  (let ((branch (blood--next-code-p "\\(?:else\\|catch\\)\\_>"))
        (alternative (blood--next-code-p "|[ \t]")))
    (blood--logical-line-start limit)
    (let ((column (current-indentation)))
      (cond
       ;; `else' lines up with an `if' that starts its line.
       ((and branch
             (looking-at-p "}\\|\\(?:if\\|else\\|try\\|catch\\)\\_>"))
        column)
       ;; So do the alternatives of a match pattern.
       ((and alternative
             (looking-at-p "\\(?:[[:alnum:]_]+\\.\\)*\\.?[A-Z]"))
        column)
       ((<= (point) limit) (+ column blood-indent-offset))
       ((if leading
            (looking-at-p blood--leading-continuation)
          (save-excursion
            (blood--backward-code)
            (and (> (point) limit)
                 (looking-back blood--trailing-continuation
                               (max limit (- (point) 2)))
                 (not (looking-back "=>" (- (point) 2))))))
        column)
       (t (+ column blood-indent-offset))))))

(defun blood-indent-line ()
  "Indent the current line of Blood code."
  (interactive)
  (let ((column (blood--calculate-indent)))
    (cond
     ((null column) 'noindent)
     ((<= (current-column) (current-indentation))
      (indent-line-to column))
     (t (save-excursion (indent-line-to column))))))

;;;; Names, Imenu and navigation

(defconst blood--defun-regexp
  (rx bos (or "fn_item" "struct_item" "enum_item" "type_item" "trait_item"
              "impl_item" "service_item" "layer_item" "bundle_item"
              "const_item" "test_item")
      eos)
  "Regexp matching the nodes that count as defuns.")

(defun blood--defun-name (node)
  "Return the name of the definition NODE, or nil."
  (pcase (treesit-node-type node)
    ("impl_item"
     (format "impl %s for %s"
             (treesit-node-text
              (treesit-node-child-by-field-name node "trait") t)
             (treesit-node-text
              (treesit-node-child-by-field-name node "type") t)))
    ("test_item" (blood--test-name node))
    (_
     ;; A dotted name such as `Vec.push' is several `name' children.
     (when-let* ((parts (seq-filter
                         (lambda (child)
                           (equal (treesit-node-field-name child) "name"))
                         (treesit-node-children node))))
       (buffer-substring-no-properties
        (treesit-node-start (car parts))
        (treesit-node-end (car (last parts))))))))

(defun blood--test-name (node)
  "Return the name of the test_item NODE without its quotes."
  (when-let* ((name (treesit-node-child-by-field-name node "name")))
    (replace-regexp-in-string
     "\\\\\\([\"\\]\\)" "\\1"
     (string-trim (treesit-node-text name t) "\"" "\""))))

(defvar blood--imenu-settings
  '(("Function" "\\`fn_item\\'" nil nil)
    ("Type" "\\`\\(?:struct\\|enum\\|type\\)_item\\'" nil nil)
    ("Trait" "\\`trait_item\\'" nil nil)
    ("Impl" "\\`impl_item\\'" nil nil)
    ("Service" "\\`\\(?:service\\|layer\\|bundle\\)_item\\'" nil nil)
    ("Constant" "\\`const_item\\'" nil nil)
    ("Test" "\\`test_item\\'" nil nil))
  "Value for `treesit-simple-imenu-settings'.")

(defun blood--node-at-point (regexp)
  "Return the innermost node around point whose type matches REGEXP."
  (when (treesit-parser-list nil 'blood)
    (save-excursion
      ;; Before the text of a line, look at the line's code.
      (when (< (current-column) (current-indentation))
        (back-to-indentation))
      (treesit-parent-until
       (treesit-node-at (point) 'blood)
       (lambda (node) (string-match-p regexp (treesit-node-type node)))
       t))))

(defun blood-namespace ()
  "Return the namespace that the current file declares, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (when (re-search-forward "^namespace[ \t]+\\([[:alnum:]_.]+\\)" nil t)
        (match-string-no-properties 1)))))

(defun blood--qualify (name)
  "Return NAME with the namespace of the current file in front."
  (if-let* ((namespace (blood-namespace)))
      (concat namespace "." name)
    name))

;;;; Projects

(defun blood--workspace-members (root)
  "Return the members that ROOT's workspace.blood lists, or t if unclear."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "workspace.blood" root))
    (while (re-search-forward "//.*" nil t)
      (replace-match ""))
    (goto-char (point-min))
    (if (not (re-search-forward "\\_<members[ \t\n]*:[ \t\n]*\\[\\([^]]*\\)\\]" nil t))
        t
      (let ((end (match-end 1)) members)
        (goto-char (match-beginning 1))
        (while (re-search-forward "\"\\([^\"\n]*\\)\"" end t)
          (push (match-string 1) members))
        (nreverse members)))))

(defun blood--workspace-covers-p (root package)
  "Return non-nil if the workspace at ROOT has the directory PACKAGE.
When that is unclear, assume so, as `blood' does."
  (let ((members (blood--workspace-members root))
        (name (directory-file-name
               (file-relative-name (file-truename package)
                                   (file-truename root)))))
    (or (eq members t)
        (seq-some
         (lambda (member)
           (let ((member (string-remove-suffix
                          "/" (string-remove-prefix "./" member))))
             (cond
              ((string-match "\\`\\(?:\\(.*\\)/\\)?\\*\\(\\*?\\)\\'" member)
               (let ((prefix (if-let* ((parent (match-string 1 member)))
                                 (concat (regexp-quote parent) "/")
                               ""))
                     (deep (not (string-empty-p (match-string 2 member))))
                     (part "[^./][^/]*"))
                 (string-match-p
                  (concat "\\`" prefix part
                          (if deep (concat "\\(?:/" part "\\)*") "")
                          "\\'")
                  name)))
              (t (equal member name)))))
         members))))

(defun blood-project-root (&optional directory)
  "Return the root of the Blood project around DIRECTORY, or nil.
DIRECTORY defaults to `default-directory'.  Like `blood' itself, use the
nearest workspace, unless it does not list the package as a member."
  (let* ((directory (or directory default-directory))
         (workspace (locate-dominating-file directory "workspace.blood"))
         (package (locate-dominating-file directory "package.blood")))
    (cond
     ((null workspace) package)
     ((or (null package)
          ;; A package above the workspace has nothing to do with it.
          (not (file-in-directory-p package workspace))
          (file-equal-p package workspace)
          (blood--workspace-covers-p workspace package))
      workspace)
     (t package))))

(cl-defmethod project-root ((project (head blood)))
  "Return the root directory of the Blood PROJECT."
  (cdr project))

(defun blood--project-find (directory)
  "Return the Blood project around DIRECTORY when Eglot asks for one.
`blood lsp' has to start inside the Blood project, which can be a
subdirectory of the repository."
  (when-let* (((bound-and-true-p eglot-lsp-context))
              (root (blood-project-root directory)))
    (cons 'blood root)))

;;;; Commands

(defvar blood-compilation-error-regexp-alist
  '(("^[ \t]*--> \\(.+?\\):\\([0-9]+\\):\\([0-9]+\\)\r?$" 1 2 3)
    (" (\\([^()\n]+\\.blood\\):\\([0-9]+\\))\r?$" 1 2))
  "Error locations in the output of `blood'.
See `compilation-error-regexp-alist'.")

(define-compilation-mode blood-compilation-mode "Blood"
  "Compilation mode for the output of `blood'."
  (setq-local compilation-error-regexp-alist
              blood-compilation-error-regexp-alist))

(defun blood--run (verb &rest arguments)
  "Run `blood' with VERB and ARGUMENTS in the project root."
  (let ((default-directory
         (or (blood-project-root)
             (user-error "No package.blood or workspace.blood found"))))
    (save-some-buffers (not compilation-ask-about-save)
                       compilation-save-buffers-predicate)
    (compilation-start
     (mapconcat #'shell-quote-argument
                (cons blood-program (cons verb arguments)) " ")
     'blood-compilation-mode
     (lambda (_mode) (format "*blood %s*" verb)))))

(defun blood--relative-file ()
  "Return the name of the current file relative to the project root."
  (file-relative-name (or buffer-file-name
                          (user-error "This buffer has no file"))
                      (or (blood-project-root) default-directory)))

(defun blood-check ()
  "Check the types and ownership of the whole project."
  (interactive)
  (blood--run "check"))

(defun blood-lint ()
  "Lint the whole project."
  (interactive)
  (blood--run "lint"))

(defun blood-build ()
  "Build the project."
  (interactive)
  (blood--run "build"))

(defun blood-run ()
  "Build and run the project."
  (interactive)
  (blood--run "run"))

(defun blood-test-project ()
  "Run all the tests of the project."
  (interactive)
  (blood--run "test"))

(defun blood-test-file ()
  "Run the tests for the current file."
  (interactive)
  (blood--run "test" (blood--relative-file)))

(defun blood-test-at-point ()
  "Run the test at point.
In any other definition, run the tests that reach it."
  (interactive)
  (let* ((node (or (blood--node-at-point blood--defun-regexp)
                   (user-error "No definition at point")))
         (name (blood--defun-name node)))
    (when (or (null name) (equal (treesit-node-type node) "impl_item"))
      (user-error "Cannot select tests for this definition"))
    (blood--run "test" (blood--qualify name))))

(defun blood--replay-tokens ()
  "Return the replay tokens in the last test output, best ones first.
A reduced failure comes before the original one."
  (when-let* ((buffer (get-buffer "*blood test*")))
    (with-current-buffer buffer
      (save-excursion
        (let (reduced original)
          (goto-char (point-min))
          (while (re-search-forward
                  "^[ \t]*\\(reduced\\|original\\): \\(.+?\\)\r?$" nil t)
            (if (equal (match-string 1) "reduced")
                (push (match-string-no-properties 2) reduced)
              (push (match-string-no-properties 2) original)))
          (append (nreverse reduced) (nreverse original)))))))

(defun blood-test-replay (token)
  "Run the failing property test case described by TOKEN again.
Interactively, offer the failures in the last test output."
  (interactive
   (let ((tokens (blood--replay-tokens)))
     (list (completing-read (format-prompt "Replay" (car tokens))
                            tokens nil nil nil nil (car tokens)))))
  (when (string-empty-p token)
    (user-error "No failure to replay"))
  (blood--run "test" "--replay" token))

(defun blood--symbol-at-point ()
  "Return the dotted name at point, or nil."
  (save-excursion
    (skip-chars-backward "[:alnum:]_.")
    (when (looking-at "[[:alpha:]_][[:alnum:]_]*\\(?:\\.[[:alnum:]_]+\\)*")
      (match-string-no-properties 0))))

(defun blood-show (symbol)
  "Show the signature and documentation of SYMBOL."
  (interactive
   (let ((default (blood--symbol-at-point)))
     (list (read-string (format-prompt "Show documentation for" default)
                        nil nil default))))
  (let ((default-directory (or (blood-project-root) default-directory))
        (program blood-program))
    (help-setup-xref (list #'blood-show symbol)
                     (called-interactively-p 'interactive))
    (with-help-window (help-buffer)
      (with-current-buffer standard-output
        (unless (eq 0 (process-file program nil t nil
                                    "--no-color" "show" "--docs" symbol))
          (insert "\n(`blood show' failed.)"))))))

;;;; Mode

(defvar-keymap blood-mode-map
  :doc "Keymap for `blood-mode'."
  "C-c C-c" #'blood-check
  "C-c C-l" #'blood-lint
  "C-c C-b" #'blood-build
  "C-c C-r" #'blood-run
  "C-c C-d" #'blood-show
  "C-c C-t t" #'blood-test-at-point
  "C-c C-t f" #'blood-test-file
  "C-c C-t p" #'blood-test-project
  "C-c C-t r" #'blood-test-replay)

(easy-menu-define blood-mode-menu blood-mode-map
  "Menu for `blood-mode'."
  '("Blood"
    ["Check" blood-check]
    ["Lint" blood-lint]
    ["Build" blood-build]
    ["Run" blood-run]
    "--"
    ["Test at Point" blood-test-at-point]
    ["Test File" blood-test-file]
    ["Test Project" blood-test-project]
    ["Replay Failure..." blood-test-replay]
    "--"
    ["Show Documentation..." blood-show]))

;;;###autoload
(define-derived-mode blood-mode prog-mode "Blood"
  "Major mode for editing Blood code.

\\{blood-mode-map}"
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "//+[ \t]*")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function #'blood--syntax-propertize)
  (setq-local electric-indent-chars
              (append '(?\) ?\] ?\}) electric-indent-chars))
  (setq-local indent-tabs-mode nil)
  (add-hook 'project-find-functions #'blood--project-find nil t)
  (when (treesit-ensure-installed 'blood)
    (setq treesit-primary-parser (treesit-parser-create 'blood))
    (setq-local treesit-font-lock-settings (blood--font-lock-rules))
    (setq-local treesit-font-lock-feature-list blood--font-lock-features)
    (setq-local treesit-defun-type-regexp blood--defun-regexp)
    (setq-local treesit-defun-name-function #'blood--defun-name)
    (setq-local treesit-simple-imenu-settings blood--imenu-settings)
    (treesit-major-mode-setup))
  (setq-local indent-line-function #'blood-indent-line))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.blood\\'" . blood-mode))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               `(blood-mode . ,(lambda (&rest _)
                                 (list blood-program "lsp")))))

(provide 'blood-mode)
;;; blood-mode.el ends here
