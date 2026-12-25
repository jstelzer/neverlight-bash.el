;;; bash-backend-just.el --- Justfile backend for bash.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Justfile Lisp: compiles a .jel file of `recipe' forms into an
;; ordinary justfile that needs neither Emacs nor bash.el to run.
;;
;;   (recipe check ()
;;     (cargo fmt :check)
;;     (cargo test :workspace))
;;
;;   (recipe all ()
;;     :depends (check lint))
;;
;; Recipe bodies are compiled by the bash backend, so quoting and error
;; handling mean exactly what they mean in a .bel file.  Every recipe
;; runs under Bash with -euo pipefail:
;;
;; - A body of single-line statements (commands, pipelines, and/or,
;;   tests, redirections) becomes a linewise recipe, one just line per
;;   statement.  Each line is its own shell, so nothing carries over.
;; - Anything else (control flow, assignments, functions,
;;   condition-case, ...) becomes a shebang recipe: one Bash script.
;;   So does a body where a statement leaves state for later ones, such
;;   as cd, read, export or a nested assignment.
;;   :script t and :linewise t force a strategy; :linewise t accepts
;;   that a cd, say, lasts for its own line only.
;;
;; :quiet t keeps just from echoing the recipe, whichever it becomes.
;;
;; Parameters are exported (just's $ sigil), so the body reads them as
;; ordinary variables, ($ target) -> "$target", and Bash does the
;; quoting.  {{...}} interpolation is never emitted: it pastes values in
;; unquoted.  An &rest parameter makes the recipe a script with
;; [positional-arguments] and binds it as a Bash array.

;;; Code:

(require 'bash)
(require 'bash-backend-bash)

(defcustom bash-just-program "just"
  "The just executable used to run compiled justfiles."
  :type 'string
  :group 'bash)

(defconst bash-backend-just--indent "    "
  "Indentation of recipe bodies, as `just --fmt' writes it.")

(defconst bash-backend-just--shell
  "set shell := [\"bash\", \"-euo\", \"pipefail\", \"-c\"]"
  "Linewise recipe lines are Bash, not just's default sh.")

(defconst bash-backend-just--script-header
  '("#!/usr/bin/env bash" "set -euo pipefail")
  "First lines of every shebang recipe.")

(defun bash-backend-just--refuse (node why)
  "Refuse to compile NODE, explaining WHY."
  (bash-unsupported 'just node why))

;;;; Just syntax

(defun bash-backend-just--string (s)
  "Render S as a just string literal."
  (if (string-match-p "['[:cntrl:]]" s)
      (concat "\""
              (mapconcat (lambda (c)
                           (pcase c
                             (?\\ "\\\\") (?\" "\\\"") (?\n "\\n") (?\t "\\t") (?\r "\\r")
                             ((pred (lambda (c) (or (< c 32) (= c 127)))) (format "\\u{%x}" c))
                             (_ (char-to-string c))))
                         s "")
              "\"")
    (concat "'" s "'")))

(defun bash-backend-just--param (param)
  "Render recipe PARAM for the recipe's header line."
  (pcase param
    (`(required ,name ,_) (concat "$" name))
    (`(optional ,name ,default) (concat "$" name "=" (bash-backend-just--string default)))
    (`(rest ,name ,_) (concat "*" name))))

(defun bash-backend-just--dep (dep)
  "Render dependency DEP."
  (pcase-let ((`(,name ,args) dep))
    (if (null args)
        name
      (format "(%s %s)" name
              (mapconcat (lambda (a)
                           (pcase a
                             (`(:lit ,s) (bash-backend-just--string s))
                             (`(:param ,n) n)))
                         args " ")))))

(defun bash-backend-just--header (name params deps after quiet)
  "Render a recipe's NAME PARAMS: DEPS && AFTER line, @-prefixed if QUIET."
  (concat (if quiet "@" "")
          name
          (mapconcat (lambda (p) (concat " " (bash-backend-just--param p))) params "")
          ":"
          (mapconcat (lambda (d) (concat " " (bash-backend-just--dep d))) deps "")
          (if after
              (concat " &&" (mapconcat (lambda (d) (concat " " (bash-backend-just--dep d)))
                                       after ""))
            "")))

(defun bash-backend-just--body-line (line)
  "Indent LINE as part of a recipe body, escaping just's {{ interpolation."
  (if (string-empty-p line)
      line
    (concat bash-backend-just--indent (string-replace "{{" "{{{{" line))))

;;;; Bodies

(defconst bash-backend-just--line-kinds
  '(:cmd :pipe :and :or :not :test :arith-test :redirect :subshell :raw :comment)
  "Statement kinds that may stand as one line of a linewise recipe.
Assignments, functions and backgrounded jobs are left out: each line
runs in its own shell, so they would be gone by the next line.")

(defun bash-backend-just--statements (body)
  "The top-level statements of BODY."
  (cond ((bash--empty-p body) nil)
        ((eq (car body) :seq) (cdr body))
        (t (list body))))

(defconst bash-backend-just--stateful-commands
  '("." "alias" "builtin" "cd" "declare" "enable" "eval" "exec" "export"
    "getopts" "let" "mapfile" "popd" "pushd" "read" "readarray" "readonly"
    "set" "shopt" "source" "trap" "typeset" "ulimit" "umask" "unalias" "unset")
  "Builtins whose point is their effect on the rest of the script.")

(defun bash-backend-just--stateful-command-p (words)
  "Non-nil if the command WORDS affects the shell that runs it.
`exit' counts unless it is sure to fail, which stops a linewise recipe too."
  (let ((args (mapcar (lambda (w) (and (cl-every (lambda (p) (eq (car p) :lit)) (cdr w))
                                       (mapconcat #'cadr (cdr w) "")))
                      words)))
    (when (equal (car args) "command") (pop args))
    (pcase (car args)
      ("exit" (not (string-match-p "\\`[1-9][0-9]?\\'" (or (cadr args) ""))))
      ("printf" (equal (cadr args) "-v"))
      (name (member name bash-backend-just--stateful-commands)))))

(defun bash-backend-just--stateful-p (stmt)
  "Non-nil if STMT leaves state behind that a later statement could need.
Pipelines, subshells and background jobs keep theirs to themselves.  Raw
text is opaque, so it is assumed to."
  (pcase stmt
    (`(:cmd ,words ,_) (bash-backend-just--stateful-command-p words))
    (`(,(or :seq :and :or :not) . ,stmts) (cl-some #'bash-backend-just--stateful-p stmts))
    (`(:redirect ,s ,_) (bash-backend-just--stateful-p s))
    (`(:test ,items) (member '(:op "=~") items)) ; sets BASH_REMATCH
    (`(,(or :pipe :arith-test :subshell :background :comment :unwind) . ,_) nil)
    ;; Assignments, functions, raw text, and control flow holding who knows what.
    (_ t)))

(defun bash-backend-just--linewise (body &optional forced)
  "Return BODY as one line per statement, or a string saying why it cannot be.
FORCED non-nil means the recipe asked for this, so do not object to a
statement whose effects end with its line."
  (let ((out nil))
    (catch 'no
      (unless forced
        (when-let* ((s (cl-find-if #'bash-backend-just--stateful-p
                                   (butlast (bash-backend-just--statements body)))))
          (throw 'no (format "%s may carry state between lines" (car s)))))
      (dolist (s (bash-backend-just--statements body))
        (unless (memq (car s) bash-backend-just--line-kinds)
          (throw 'no (format "%s carries state between lines" (car s))))
        (let ((lines (let ((bash-backend-bash--counter 0)) (bash-backend-bash--stmt s))))
          (when (or (cdr lines) (string-search "\n" (car lines)))
            (throw 'no (format "%s spans lines" (car s))))
          ;; just reads leading @ and - as its own prefixes, and a
          ;; trailing backslash as a line continuation.
          (when (string-match-p "\\`[@-]\\|\\\\\\'" (car lines))
            (throw 'no (format "just would misread the line %S" (car lines))))
          (push (car lines) out)))
      (nreverse out))))

(defun bash-backend-just--script (body params)
  "Render BODY as a shebang script, binding any &rest parameter in PARAMS."
  (let* ((i (cl-position 'rest params :key #'car))
         (bind (and i (list :assign (nth 1 (nth i params))
                            (list :array (list (list :word (list :args-from (1+ i)))))
                            nil))))
    (append bash-backend-just--script-header
            (split-string (string-trim-right
                           (bash-backend-bash-emit (if bind (bash--seq (list bind body)) body))
                           "\n")
                          "\n"))))

(defun bash-backend-just--body (node)
  "Return (KIND . LINES) for recipe NODE's body; KIND is linewise or script."
  (pcase-let ((`(:recipe ,name ,_doc ,params ,_deps ,_after ,flags ,body) node))
    (let* ((strategy (plist-get flags :strategy))
           (rest (assq 'rest params))
           (lines (and (not rest) (not (eq strategy 'script))
                       (bash-backend-just--linewise body (eq strategy 'linewise)))))
      (cond
       ((and (listp lines) (not (eq strategy 'script)) (not rest))
        (cons 'linewise lines))
       ((eq strategy 'linewise)
        (bash-backend-just--refuse
         node (format "Recipe `%s' cannot be :linewise: %s" name
                      (if rest "an &rest parameter needs a script" lines))))
       (t (cons 'script (bash-backend-just--script body params)))))))

(defun bash-backend-just-recipe-scripts (ast)
  "Return an alist of (NAME . SCRIPT): each recipe body in AST as a Bash script.
For linting: a linewise body becomes the script its lines would run as,
and exported parameters are declared so ShellCheck knows they are set."
  (mapcar
   (lambda (node)
     (pcase-let* ((`(:recipe ,name ,_ ,params . ,_) node)
                  (`(,kind . ,lines) (bash-backend-just--body node))
                  (decls (cl-loop for (k n) in params
                                  unless (eq k 'rest)
                                  collect (format ": \"${%s=}\"  # a recipe parameter" n))))
       (cons name
             (concat (string-join
                      (if (eq kind 'script)
                          (append (seq-take lines 2) decls (nthcdr 2 lines))
                        (append bash-backend-just--script-header decls lines))
                      "\n")
                     "\n"))))
   (seq-filter (lambda (s) (eq (car s) :recipe)) (bash-backend-just--statements ast))))

;;;; The check rail

(bash-defmacro (check-justfile just) (&key (name 'check-justfile) source)
  "A recipe NAME that fails if the justfile is not what SOURCE compiles to.
SOURCE defaults to the file being compiled.  This is the one recipe
that needs Emacs and bash.el: run it in CI, not on deploy hosts.  It
uses $EMACS (default emacs) and loads bash.el from $BASH_EL, a
directory, or else from Emacs's installed packages."
  (let ((source (or source bash-current-source
                    (bash--error "(check-justfile) needs :source outside a file"))))
    `(recipe ,name ()
       ,(format "Fail if this justfile is not what %s compiles to." source)
       (if (string-empty-p ($ BASH_EL ""))
           (setq bash_el_load (list :eval "(package-initialize)"))
         (setq bash_el_load (list -L ($ BASH_EL))))
       (($ EMACS "emacs") -Q --batch (@ bash_el_load) -l bash
        -f bash-batch-compile --check ,source))))

;;;; Programs

(defun bash-backend-just--recipe (node)
  "Render recipe NODE as a list of lines."
  (pcase-let ((`(:recipe ,name ,doc ,params ,deps ,after ,flags ,_body) node))
    (let ((body (bash-backend-just--body node)))
      (append
       (when doc
         (mapcar (lambda (l) (string-trim-right (concat "# " l))) (split-string doc "\n")))
       (when (and (eq (car body) 'script) (assq 'rest params))
         '("[positional-arguments]"))
       ;; just echoes linewise recipes unless they have an @, but echoes
       ;; scripts only if they do.
       (list (bash-backend-just--header name params deps after
                                        (and (plist-get flags :quiet)
                                             (eq (car body) 'linewise))))
       (mapcar #'bash-backend-just--body-line (cdr body))))))

(defun bash-backend-just-emit (ast)
  "Render AST, a list of recipes and comments, as the body of a justfile."
  (let ((paragraphs
         (mapcar (lambda (s)
                   (pcase (car s)
                     (:recipe (bash-backend-just--recipe s))
                     (:comment (bash-backend-bash--stmt s))
                     (_ (bash-backend-just--refuse
                         s (concat "Only recipes and comments go at the top level of a"
                                   " justfile; put commands inside a recipe")))))
                 (bash-backend-just--statements ast))))
    (if paragraphs
        (concat (mapconcat (lambda (p) (string-join p "\n")) paragraphs "\n\n") "\n")
      "")))

(defun bash-backend-just-program (ast &optional source)
  "Render AST as a complete justfile generated from SOURCE."
  (let ((body (bash-backend-just-emit ast)))
    (concat (if source
                (format "# Generated by bash.el from %s. Edit that, not this.\n" source)
              "# Generated by bash.el.\n")
            "\n"
            bash-backend-just--shell "\n"
            (if (string-empty-p body) "" (concat "\n" body)))))

(defun bash-backend-just-run (program)
  "Run the default recipe of justfile PROGRAM and return its standard output.
Recipes run in `default-directory'."
  (let ((file (make-temp-file "bash-el" nil ".just" program))
        (dir default-directory))
    (unwind-protect
        (with-temp-buffer
          (let ((code (call-process bash-just-program nil (list t nil) nil
                                    "--justfile" file "--working-directory" dir)))
            (unless (eql code 0)
              (message "bash.el: just exited with status %s" code))
            (buffer-string)))
      (delete-file file))))

(defun bash-backend-just-output (file)
  "Output file for the .jel source FILE.
justfile.jel becomes justfile, and so does .justfile.jel; others get .just."
  (let ((base (file-name-sans-extension file)))
    (if (member (downcase (file-name-nondirectory base)) '("justfile" ".justfile"))
        base
      (concat base ".just"))))

(defun bash-backend-just-output-mode ()
  "Major mode for showing a compiled justfile."
  (funcall (or (seq-find #'fboundp '(just-ts-mode just-mode)) #'fundamental-mode)))

(bash-define-backend 'just
  :emit #'bash-backend-just-emit
  :program #'bash-backend-just-program
  :extension ".just"
  :output #'bash-backend-just-output
  :file-mode #o644
  :major-mode #'bash-backend-just-output-mode
  :run #'bash-backend-just-run)

(provide 'bash-backend-just)
;;; bash-backend-just.el ends here
