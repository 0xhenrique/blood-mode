;;; blood-mode-tests.el --- Tests for blood-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'imenu)
(require 'blood-mode)
(require 'eglot)

(defvar blood-tests--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(setq treesit-font-lock-level 4
      treesit-auto-install-grammar 'never)
(let ((directory (expand-file-name "../.tree-sitter" blood-tests--directory)))
  (push directory treesit-extra-load-path)
  (unless (treesit-language-available-p 'blood)
    (treesit-install-language-grammar 'blood directory)))

(defmacro blood-tests--with (text &rest body)
  "Run BODY in a `blood-mode' buffer with TEXT, with point at any `^'."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     (if (search-forward "^" nil t) (delete-char -1) (goto-char (point-min)))
     (blood-mode)
     ,@body))

;;;; Indentation

(defconst blood-tests--indented
  '((clauses . "fn a(x: u64)
    needs { std.sys.Fs }
    fails { E } {
    body()
}
")
    (parameters . "pub fn a(
    x: u64,
    mut y: Vec<Vec<u8>>,
) -> u64 needs { S } {
    x
}
")
    (chain . "fn a() {
    let x = v
        .map { y =>
            y + 1
        }
        .filter { y => y > 1 }
    next()
}
")
    (variant-is-not-a-chain . "fn a() {
    go()
    .None
}
")
    (condition . "fn a() {
    if aaa
        && bbb
        && ccc {
        body()
    } else if aaa &&
        bbb {
        body()
    }
}
")
    (else . "fn a() {
    if x { 1 }
    else { 2 }
    let y = if x { 1 }
        else { 2 }
    try { f()? }
    catch { E { .. } => 1 }
}
")
    (match . "fn a() {
    match x {
        .A | .B
        | .C => 1,
        .D { x } if x > 1 =>
            long(x),
        .E => {
            2
        },
        _ => 3,
    }
}
")
    (assignment . "fn a() {
    let x =
        value
    assert f(x)
        == 3
}
")
    (closures . "fn a() {
    call(
        1,
        || -> i64 { 1 },
        |x| -> i64 {
            x
        },
    )
    v.col(\"a\", Box { gap: 1 }) { mut v =>
        v.text(\"b\")
    }
}
")
    (literals . "const A: str = \"a { ${f(\"(\")} \\\" (\"
const B: str = r#\"a \" { \\\"#
const C: u8 = '{'
const D: u8 = '\\''
const E: str = \"\"\"
  untouched {
\"\"\"
const F: u8 = 1
"))
  "Code that is already indented as it should be.")

(ert-deftest blood-indent-keeps-good-code ()
  (dolist (case blood-tests--indented)
    (blood-tests--with (cdr case)
      (indent-region (point-min) (point-max))
      (should (equal (cons (car case) (buffer-string)) case)))))

(ert-deftest blood-indent-restores-flattened-code ()
  (dolist (case blood-tests--indented)
    ;; The text of a multi-line string must not change.
    (unless (eq (car case) 'literals)
      (blood-tests--with (replace-regexp-in-string "^ +" "" (cdr case))
        (indent-region (point-min) (point-max))
        (should (equal (cons (car case) (buffer-string)) case))))))

(ert-deftest blood-indent-terminates ()
  "Lines that close and open brackets must not loop forever."
  (dolist (text '("f(a {\n    b\n}) + g(\n    c,\n    d &&\n    e)\n"
                  "}) + g(\nc\n&& d\n"
                  "((({\n}, [\n}) + (\n&& x {\ny\n"
                  "f({\n}, {\n}, x &&\ny\n&& z)\n"))
    (blood-tests--with text
      (with-timeout (5 (ert-fail (list "Did not finish" text)))
        (indent-region (point-min) (point-max))))))

(ert-deftest blood-indent-unfinished-code ()
  (blood-tests--with "fn a() {^"
    (newline-and-indent)
    (should (= (current-column) 4))
    (insert "if x {")
    (newline-and-indent)
    (should (= (current-column) 8))
    (insert "f(")
    (newline-and-indent)
    (should (= (current-column) 12))))

(ert-deftest blood-indent-closing-brace-while-typing ()
  (blood-tests--with "fn a() {\n    b()\n    ^"
    (electric-indent-mode 1)
    (setq last-command-event ?\})
    (call-interactively #'self-insert-command)
    (should (equal (buffer-string) "fn a() {\n    b()\n}"))))

;;;; Syntax and faces

(defun blood-tests--string-p (text)
  "Return non-nil if TEXT starts inside a string."
  (goto-char (point-min))
  (search-forward text)
  (nth 3 (syntax-ppss (match-beginning 0))))

(ert-deftest blood-syntax-strings ()
  (blood-tests--with "let a = \"x ${f(\"in1\")} in2\" + out1
let b = r\"in3\\\" + out2
let c = r#\"in4 \" in5\"# + out3
let d = \"\"\"in6 \" in7
in8\"\"\" + out4
let e = '\"' + out5 // it's
let f = b\"${\" + out6
let g = \"$$${x}\" + out7
"
    (dolist (n '(1 2 3 4 5 6 7 8))
      (should (cons n (blood-tests--string-p (format "in%d" n))))
      (should (blood-tests--string-p (format "in%d" n))))
    (dolist (n '(1 2 3 4 5 6 7))
      (should-not (blood-tests--string-p (format "out%d" n))))))

(ert-deftest blood-syntax-string-past-chunk-end ()
  "Propertizing must cope with a string that ends after the chunk."
  (blood-tests--with "let a = \"one\ntwo\nthree\"\nlet b = 1\n"
    (blood--syntax-propertize (point-min) 11)
    (should-not (nth 3 (syntax-ppss (point-max))))))

(defun blood-tests--face (text)
  "Return the face at the start of TEXT."
  (goto-char (point-min))
  (search-forward text)
  (get-text-property (match-beginning 0) 'face))

(ert-deftest blood-font-lock ()
  (blood-tests--with "/// Docs
namespace demo
@derive(Copy)
pub struct Point { x: u64 }
// note
pub fn Point.make(n: u64) -> Point fails { Bad } {
    let total = n + 41
    if total > 1 { fail .Oops }
    print(\"sum ${total}\\n\")
    v.push(true)
}
"
    (font-lock-ensure)
    (pcase-dolist (`(,text . ,face)
                   '(("/// Docs" . font-lock-doc-face)
                     ("namespace" . font-lock-keyword-face)
                     ("demo" . font-lock-constant-face)
                     ("derive" . font-lock-preprocessor-face)
                     ("pub" . font-lock-keyword-face)
                     ("Point {" . font-lock-type-face)
                     ("x: " . font-lock-property-name-face)
                     ("u64" . font-lock-type-face)
                     ("// note" . font-lock-comment-face)
                     ("make" . font-lock-function-name-face)
                     ("n: " . font-lock-variable-name-face)
                     ("fails" . font-lock-keyword-face)
                     ("total =" . font-lock-variable-name-face)
                     ("41" . font-lock-number-face)
                     ("Oops" . font-lock-constant-face)
                     ("print" . font-lock-function-call-face)
                     ("sum" . font-lock-string-face)
                     ("${" . font-lock-misc-punctuation-face)
                     ("total}" . nil)
                     ("\\n" . font-lock-escape-face)
                     ("push" . font-lock-function-call-face)
                     ("true" . font-lock-constant-face)))
      (should (equal (cons text (blood-tests--face text))
                     (cons text face))))))

(ert-deftest blood-comments ()
  (blood-tests--with "    f()"
    (comment-region (point-min) (point-max))
    (should (equal (buffer-string) "    // f()"))
    (uncomment-region (point-min) (point-max))
    (should (equal (buffer-string) "    f()")))
  (blood-tests--with "/// one two^"
    (default-indent-new-line)
    (insert "three")
    (should (equal (buffer-string) "/// one two\n/// three"))))

;;;; Navigation and names

(defconst blood-tests--module "namespace demo.app

pub fn Vec.push<T>(mut v: Vec<T>) {
    go()
}

impl Show for Point {
    fn show(p: Point) -> str { \"\" }
}

test \"says \\\"hi\\\"\" {
    assert true
}
")

(ert-deftest blood-imenu ()
  (blood-tests--with blood-tests--module
    (let ((index (funcall imenu-create-index-function)))
      (should (assoc "Vec.push" (cdr (assoc "Function" index))))
      (should (assoc "impl Show for Point" (cdr (assoc "Impl" index))))
      (should (assoc "says \"hi\"" (cdr (assoc "Test" index)))))))

(ert-deftest blood-defun-navigation ()
  (blood-tests--with blood-tests--module
    (search-forward "go()")
    (beginning-of-defun)
    (should (looking-at-p "pub fn Vec.push"))
    (end-of-defun)
    (should (looking-back "}\n+" (point-min)))))

(defun blood-tests--root (members package)
  "Return which root PACKAGE has in a workspace that lists MEMBERS.
MEMBERS is the text of workspace.blood, or nil for no such file."
  (let* ((root (file-name-as-directory (make-temp-file "blood" t)))
         (directory (file-name-as-directory (expand-file-name package root)))
         (source (expand-file-name "src/" directory)))
    (unwind-protect
        (progn
          (make-directory source t)
          (write-region "" nil (expand-file-name "package.blood" directory)
                        nil 'quiet)
          (when members
            (write-region members nil (expand-file-name "workspace.blood" root)
                          nil 'quiet))
          (let ((found (file-truename (blood-project-root source))))
            (cond ((equal found (file-truename root)) 'workspace)
                  ((equal found (file-truename directory)) 'package)
                  (t found))))
      (delete-directory root t))))

(ert-deftest blood-project-root-follows-members ()
  (let ((members "/// Like `ex/**`, but not \"ex\".
Workspace {
    members: [\"std\", // \"old\"
        \"apps/*\", \"pkg/**\"]
}
"))
    (pcase-dolist (`(,package . ,expected)
                   '(("std" . workspace)
                     ("apps/a" . workspace)
                     ("apps/a/b" . package)
                     ("pkg/a" . workspace)
                     ("pkg/a/b" . workspace)
                     ("pkg/.hidden" . package)
                     ("old" . package)
                     ("stdx" . package)
                     ("examples/easyracer" . package)))
      (should (equal (cons package (blood-tests--root members package))
                     (cons package expected)))))
  (should (eq (blood-tests--root nil "a") 'package))
  (should (eq (blood-tests--root "Workspace { members: [] }" "a") 'package))
  ;; Blood reports the broken workspace, so go there.
  (should (eq (blood-tests--root "Workspace {" "a") 'workspace)))

;;;; Commands

(defmacro blood-tests--capture (&rest body)
  "Run BODY and return the arguments it would have passed to `blood'."
  `(let (arguments)
     (cl-letf (((symbol-function 'blood--run)
                (lambda (&rest args) (setq arguments args))))
       ,@body)
     arguments))

(ert-deftest blood-test-at-point-selects-definition ()
  (blood-tests--with blood-tests--module
    (search-forward "assert")
    (should (equal (blood-tests--capture (blood-test-at-point))
                   '("test" "demo.app.says \"hi\"")))
    (goto-char (point-min))
    (search-forward "go()")
    (should (equal (blood-tests--capture (blood-test-at-point))
                   '("test" "demo.app.Vec.push")))
    (goto-char (point-min))
    (should-error (blood-test-at-point) :type 'user-error)))

(ert-deftest blood-symbol-at-point ()
  (blood-tests--with "x = std.Vec.get_^view(v)."
    (should (equal (blood--symbol-at-point) "std.Vec.get_view"))))

;;;; With the real toolchain

(defmacro blood-tests--with-package (text &rest body)
  "Run BODY visiting main.blood, holding TEXT, in a new package `demo'.
The package is a subdirectory of a Git repository."
  (declare (indent 1))
  `(let* ((top (file-name-as-directory (make-temp-file "blood" t)))
          (default-directory (expand-file-name "sub/demo/" top))
          (file (expand-file-name "main.blood"))
          (compilation-ask-about-save nil)
          (buffer nil))
     (unwind-protect
         (progn
           (make-directory default-directory t)
           (make-directory (expand-file-name ".git" top))
           (write-region "Package { name: \"demo\", entry: \"demo.main\" }\n"
                         nil "package.blood" nil 'quiet)
           (write-region ,text nil file nil 'quiet)
           (setq buffer (find-file-noselect file))
           (with-current-buffer buffer ,@body))
       (when buffer
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (let (kill-buffer-query-functions) (kill-buffer buffer)))
       (delete-directory top t))))

(defun blood-tests--wait (buffer)
  "Wait for the compilation in BUFFER and return its text."
  (let ((deadline (+ (float-time) 60)) process)
    (while (and (setq process (get-buffer-process buffer))
                (< (float-time) deadline))
      (accept-process-output process 0.1))
    (with-current-buffer buffer
      (font-lock-ensure)
      (buffer-substring-no-properties (point-min) (point-max)))))

(defconst blood-tests--failing "namespace demo

pub fn count(rows: u64) -> u64 { rows / 25 }

pub fn main() {}

test \"property\" (seed: u64, mut random: std.Tape) {
    let rows = random.pick(1000)
    assert count(rows) * 25 >= rows
}

test \"plain one\" {
    assert count(50) == 3
}
")

(ert-deftest blood-integration-test-and-replay ()
  :tags '(:blood)
  (skip-unless (executable-find blood-program))
  (blood-tests--with-package blood-tests--failing
    ;; A native test, so this also covers linking.
    (search-forward "count(50)")
    (let ((output (blood-tests--wait (blood-test-at-point))))
      (should (string-search "picked=1 executed=1 passed=0 failed=1" output))
      (with-current-buffer "*blood test*"
        (goto-char (point-min))
        (compilation-next-error 1)
        (let ((loc (compilation--message->loc
                    (get-text-property (point) 'compilation-message))))
          (should (= (compilation--loc->line loc) 13)))))
    (goto-char (point-min))
    (search-forward "random.pick")
    (should (string-search "failed=1"
                           (blood-tests--wait (blood-test-at-point))))
    (let ((token (car (blood--replay-tokens))))
      (should (string-suffix-p "_1" token))
      (should (string-search "0 < 1"
                             (blood-tests--wait (blood-test-replay token)))))))

(ert-deftest blood-integration-check-error ()
  :tags '(:blood)
  (skip-unless (executable-find blood-program))
  (blood-tests--with-package "namespace demo\n\npub fn main() {\n    nope()\n}\n"
    (let ((output (blood-tests--wait (blood-check))))
      (should (string-search "unbound_name" output))
      (with-current-buffer "*blood check*"
        (goto-char (point-min))
        (compilation-next-error 1)
        (let ((loc (compilation--message->loc
                    (get-text-property (point) 'compilation-message))))
          (should (equal (list (compilation--loc->line loc)
                               (compilation--loc->col loc))
                         '(4 5))))))))

(ert-deftest blood-integration-show ()
  :tags '(:blood)
  (skip-unless (executable-find blood-program))
  (blood-tests--with-package blood-tests--failing
    (blood-show "std.Vec.get_view")
    (with-current-buffer (help-buffer)
      (should (string-search "Borrows item" (buffer-string))))))

(ert-deftest blood-integration-eglot ()
  :tags '(:blood)
  (skip-unless (executable-find blood-program))
  (blood-tests--with-package "namespace demo\n\npub fn main() {\n    nope()\n}\n"
    (let ((eglot-sync-connect 30)
          (eglot-autoshutdown nil))
      (apply #'eglot--connect (eglot--guess-contact))
      (let ((server (eglot-current-server))
            (deadline (+ (float-time) 30)))
        (unwind-protect
            (progn
              ;; The server starts in the package, not in the repository.
              ;; Compare names: the server is changing the directory, and
              ;; `file-equal-p' compares timestamps.
              (should (equal (file-truename
                              (project-root (eglot--project server)))
                             (file-truename default-directory)))
              (while (and (null (flymake-diagnostics))
                          (< (float-time) deadline))
                (flymake-start)
                (accept-process-output nil 0.2))
              (should (string-search
                       "nope" (flymake-diagnostic-text
                               (car (flymake-diagnostics))))))
          (eglot-shutdown server))))))

(provide 'blood-mode-tests)
;;; blood-mode-tests.el ends here
