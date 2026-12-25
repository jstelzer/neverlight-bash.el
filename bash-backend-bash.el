;;; bash-backend-bash.el --- Bash backend for bash.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Turns the core AST into readable Bash.  Quoting is chosen per
;; context: bare words when safe, single quotes for literals, $'...'
;; for control characters, double quotes around expansions, and
;; unquoted (but escaped) text for glob patterns.

;;; Code:

(require 'bash)

(defcustom bash-backend-bash-compat-3.2 nil
  "Non-nil means emit code that also works on Bash 3.2 (stock macOS).
Bash before 4.4 treats an empty \"${array[@]}\" as unbound under
`set -u'; this emits the ${array[@]+\"${array[@]}\"} workaround."
  :type 'boolean
  :group 'bash)

(defvar bash-backend-bash--counter 0
  "Counter for generated names, reset per compilation.")

;;;; Words

(defconst bash-backend-bash--safe-re "\\`[A-Za-z0-9_./:=@%+,-]+\\'"
  "Literals matching this need no quoting.")

(defun bash-backend-bash--ansi (s)
  "Quote S as $'...', escaping control characters."
  (concat "$'"
          (mapconcat (lambda (c)
                       (pcase c
                         (?\\ "\\\\") (?' "\\'") (?\n "\\n") (?\t "\\t") (?\r "\\r")
                         ((pred (lambda (c) (or (< c 32) (= c 127)))) (format "\\x%02x" c))
                         (_ (char-to-string c))))
                     s "")
          "'"))

(defconst bash-backend-bash--reserved-words
  '("then" "else" "elif" "fi" "do" "done" "esac")
  "Reserved words that continue or close a compound command.
Quoted even where Bash would read them literally, so neither readers nor
ShellCheck mistake an argument for syntax.  They are syntax errors as
command names, so quoting never changes meaning.  Words like \"time\"
are left alone: quoting one would turn the keyword into a command.")

(defun bash-backend-bash--literal (s)
  "Quote the literal string S as a standalone word."
  (cond ((string-empty-p s) "''")
        ((member s bash-backend-bash--reserved-words) (concat "'" s "'"))
        ((string-match-p bash-backend-bash--safe-re s) s)
        ((string-match-p "[[:cntrl:]]" s) (bash-backend-bash--ansi s))
        (t (concat "'" (string-replace "'" "'\\''" s) "'"))))

(defun bash-backend-bash--escape-dq (s)
  "Escape S for use inside double quotes."
  (replace-regexp-in-string "[\\\\$`\"]" (lambda (m) (concat "\\" m)) s t t))

(defun bash-backend-bash--escape-glob (s)
  "Escape S as an unquoted glob, keeping pattern characters active."
  (replace-regexp-in-string "[^][A-Za-z0-9_./*?!^,+@%:=-]"
                            (lambda (m) (concat "\\" m)) s t t))

(defun bash-backend-bash--name-char-p (part)
  "Non-nil if PART starts with a character that could extend a variable reference.
That is a name character, or \"[\", which reads as a subscript even
though Bash itself does not take one without braces."
  (and (memq (car part) '(:lit :glob))
       (string-match-p "\\`[[A-Za-z0-9_]" (cadr part))))

(defun bash-backend-bash--plain-default-p (parts)
  "Non-nil if default PARTS can sit inside ${x:-...} without inner quotes."
  (cl-every (lambda (p)
              (pcase p
                (`(:lit ,s) (string-match-p "\\`[A-Za-z0-9_./:=@%+, -]*\\'" s))
                (`(:var ,_ ,d) (or (null d) (bash-backend-bash--plain-default-p d)))
                (`(,(or :status :nargs :length)) t)
                (`(:length ,_) t)))
            parts))

(defun bash-backend-bash--default (parts)
  "Render default PARTS for use inside ${x:-...}.
Plain text goes in as is.  Anything else gets its own double quotes,
\"${x:-\"...\"}\", which Bash 3.2 through 5.x all parse the same way;
escaping \"}\" with a backslash does not work on 3.2."
  (dolist (p parts)
    (when (and (eq (car p) :lit) (string-search "{" (cadr p)))
      (signal 'bash-compile-error
              (list (format "A literal \"{\" in a default value (%S) gets brace-expanded \
by Bash even when quoted; assign it to a variable and use that as the default"
                            (cadr p))))))
  (let ((inner (bash-backend-bash--dq-inner parts)))
    (if (bash-backend-bash--plain-default-p parts) inner (concat "\"" inner "\""))))

(defun bash-backend-bash--var-ref (name default next)
  "Render a reference to NAME with DEFAULT parts, followed by part NEXT."
  (cond (default
         (format "${%s:-%s}" name (bash-backend-bash--default default)))
        ((or (and (string-match-p "\\`[0-9]+\\'" name) (> (length name) 1))
             (and next (bash-backend-bash--name-char-p next)))
         (format "${%s}" name))
        (t (concat "$" name))))

(defun bash-backend-bash--dq-inner (parts)
  "Render PARTS as the inside of a double-quoted string."
  (let ((out nil)
        ;; An empty part would hide the one after it from the reference before.
        (parts (cl-remove-if (lambda (p) (and (memq (car p) '(:lit :glob :raw))
                                              (equal (cadr p) "")))
                             parts)))
    (while parts
      (let ((p (pop parts)))
        (push (pcase p
                (`(:lit ,s) (bash-backend-bash--escape-dq s))
                (`(:var ,name ,default) (bash-backend-bash--var-ref name default (car parts)))
                (`(:array ,name) (format "${%s[@]}" name))
                ('(:args) "$@")
                (`(:args-from ,n) (if (eql n 1) "$@" (format "${@:%d}" n)))
                ('(:status) "$?")
                ('(:nargs) "$#")
                (`(:length ,name) (format "${#%s[@]}" name))
                (`(:aref ,name ,e) (format "${%s[%s]}" name (bash-backend-bash--arith e)))
                (`(:sub ,stmt) (concat "$(" (bash-backend-bash--inline stmt) ")"))
                (`(:arith ,e) (concat "$(( " (bash-backend-bash--arith e) " ))"))
                (`(:glob ,s) (bash-backend-bash--escape-dq s))
                (`(:raw ,s) s)
                (_ (error "Unknown word part: %S" p)))
              out)))
    (apply #'concat (nreverse out))))

(defun bash-backend-bash--word (word)
  "Render WORD, a (:word . PARTS) node."
  (let ((parts (cdr word)))
    (if (and bash-backend-bash-compat-3.2 (eq (caar parts) :array))
        (let ((name (cadar parts)))
          (format "${%s[@]+\"${%s[@]}\"}" name name))
    (if (cl-every (lambda (p) (eq (car p) :lit)) parts)
        (bash-backend-bash--literal (mapconcat #'cadr parts ""))
      ;; Split into runs: quotable parts go inside "...", globs and raw text
      ;; stay outside, literals with control characters become $'...'.
      (let ((out nil) (run nil))
        (cl-flet ((flush ()
                    (when run
                      (setq run (nreverse run))
                      (push (if (cl-every (lambda (p) (eq (car p) :lit)) run)
                                ;; A run of plain text needs no double quotes.
                                (bash-backend-bash--literal (mapconcat #'cadr run ""))
                              (concat "\"" (bash-backend-bash--dq-inner run) "\""))
                            out)
                      (setq run nil))))
          (dolist (p parts)
            (pcase p
              (`(:glob ,s) (flush) (push (bash-backend-bash--escape-glob s) out))
              (`(:raw ,s) (flush) (push s out))
              ((and `(:lit ,s) (guard (string-match-p "[[:cntrl:]]" s)))
               (flush) (push (bash-backend-bash--ansi s) out))
              (_ (push p run))))
          (flush))
        (apply #'concat (nreverse out)))))))

(defun bash-backend-bash--words (words)
  "Render WORDS separated by spaces."
  (mapconcat #'bash-backend-bash--word words " "))

;;;; Tests

(defun bash-backend-bash--test-item (item)
  "Render ITEM of a [[ ]] test, quoting literals that look like operators."
  (if (eq (car item) :op)
      (cadr item)
    (let ((s (bash-backend-bash--word item)))
      (if (string-match-p "\\`\\(?:-[A-Za-z]+\\|==?\\)\\'" s)
          (concat "'" s "'")
        s))))

;;;; Arithmetic

(defun bash-backend-bash--arith (e &optional nested)
  "Render arithmetic expression E; NESTED adds parentheses around operations."
  (pcase e
    (`(:num ,n) (number-to-string n))
    (`(:avar ,name ,default)
     (cond (default (bash-backend-bash--var-ref name default nil))
           ((string-match-p "\\`[0-9]+\\'" name)
            (if (> (length name) 1) (format "${%s}" name) (concat "$" name)))
           (t name)))
    (`(:aword ,parts) (bash-backend-bash--dq-inner parts))
    (`(:aop ,op ,args)
     (let* ((sym (pcase op ('= "==") ('/= "!=") ('and "&&") ('or "||") ('not "!")
                        (_ (symbol-name op))))
            (s (if (and (memq op '(- not)) (null (cdr args)))
                   (let ((arg (bash-backend-bash--arith (car args) t)))
                     ;; Bash reads -- as a decrement.
                     (if (and (eq op '-) (string-prefix-p "-" arg))
                         (concat "-(" arg ")")
                       (concat sym arg)))
                 (mapconcat (lambda (a) (bash-backend-bash--arith a t))
                            args (concat " " sym " ")))))
       (if (and nested (cdr args)) (concat "(" s ")") s)))))

;;;; Statements
;;
;; Statements render to lists of lines; nesting indents them.

(defun bash-backend-bash--indent (lines)
  "Indent LINES by two spaces."
  (mapcar (lambda (l) (if (string-empty-p l) l (concat "  " l))) lines))

(defun bash-backend-bash--no-command-p (stmt)
  "Non-nil if STMT renders to nothing Bash counts as a command."
  (pcase (car stmt)
    (:comment t)
    (:seq (cl-every #'bash-backend-bash--no-command-p (cdr stmt)))))

(defun bash-backend-bash--commands (stmt)
  "Render STMT where Bash's grammar demands at least one command."
  (append (bash-backend-bash--stmt stmt)
          (and (bash-backend-bash--no-command-p stmt) '(":"))))

(defun bash-backend-bash--block (stmt)
  "Render STMT as an indented, never-empty block."
  (bash-backend-bash--indent (bash-backend-bash--commands stmt)))

(defun bash-backend-bash--join (sep line-lists)
  "Join LINE-LISTS, connecting the last line of each to the next with SEP."
  (let ((acc (car line-lists)))
    (dolist (ls (cdr line-lists))
      (setq acc (append (butlast acc)
                        (list (concat (car (last acc)) sep (car ls)))
                        (cdr ls))))
    acc))

(defun bash-backend-bash--group (lines)
  "Wrap LINES in a { ...; } group."
  (if (cdr lines)
      (append '("{") (bash-backend-bash--indent lines) '("}"))
    (list (concat "{ " (car lines) "; }"))))

(defvar bash-backend-bash--guarded nil
  "Non-nil while rendering code that Bash runs with errexit ignored.
That is a condition, the operand of `not', and every operand of `and' or
`or' but the last.  Everything nested in one is affected, and not even
`set -e' in a subshell turns errexit back on.")

(defun bash-backend-bash--operand (stmt group-kinds &optional guarded)
  "Render STMT as an operand of a pipeline or logical operator.
Group it if its kind is in GROUP-KINDS or it renders to several commands.
GUARDED non-nil means Bash ignores errexit in this operand."
  (let* ((bash-backend-bash--guarded (or guarded bash-backend-bash--guarded))
         (lines (bash-backend-bash--commands stmt)))
    (cond ((and (eq (car stmt) :assign) (cdr lines))
           ;; A declaration split from its assignment: either can fail.
           (bash-backend-bash--group (list (string-join lines " && "))))
          ((or (memq (car stmt) group-kinds)
               (and (memq (car stmt) '(:seq :try :comment)) (cdr lines)))
           (bash-backend-bash--group lines))
          (t lines))))

(defun bash-backend-bash--operands (sep stmts group-kinds)
  "Render STMTS joined by logical operator SEP, grouping GROUP-KINDS."
  (bash-backend-bash--join
   sep (cl-loop for (s . more) on stmts
                collect (bash-backend-bash--operand s group-kinds (and more t)))))

(defun bash-backend-bash--comment-line-p (line)
  "Non-nil if LINE is a comment, so that nothing can follow on it."
  (string-prefix-p "#" (string-trim-left line)))

(defun bash-backend-bash--clause (prefix stmt suffix)
  "Render condition STMT between PREFIX and the keyword SUFFIX."
  (let* ((lines (if (eq (car stmt) :assign)
                    (bash-backend-bash--operand stmt nil t)
                  (let ((bash-backend-bash--guarded t))
                    (bash-backend-bash--commands stmt))))
         (l (cons (concat prefix (car lines)) (cdr lines))))
    (if (bash-backend-bash--comment-line-p (car (last lines)))
        (append l (list suffix))
      (append (butlast l) (list (concat (car (last l)) "; " suffix))))))

(defun bash-backend-bash--inline (stmt)
  "Render STMT as a string for use inside $(...)."
  (let ((lines (bash-backend-bash--commands stmt)))
    (concat (string-join lines "\n")
            (if (bash-backend-bash--comment-line-p (car (last lines))) "\n" ""))))

(defun bash-backend-bash--redirs (redirs)
  "Render the redirection list REDIRS, with a leading space."
  (mapconcat (lambda (r)
               (pcase r
                 (`(:file ,op ,word) (concat " " op " " (bash-backend-bash--word word)))
                 (`(:dup ,op ,fd) (concat " " op fd))))
             redirs ""))

(defun bash-backend-bash--has-sub-p (x)
  "Non-nil if X contains a command substitution."
  (cond ((eq (car-safe x) :sub) t)
        ((consp x) (cl-some #'bash-backend-bash--has-sub-p x))))

(defun bash-backend-bash--value (value)
  "Render an assignment VALUE."
  (if (eq (car value) :array)
      (concat "(" (bash-backend-bash--words (cadr value)) ")")
    (bash-backend-bash--word value)))

(defun bash-backend-bash--assign (name value kind)
  "Render assignment of VALUE to NAME with declaration KIND."
  (let ((decl (and kind (symbol-name kind))))
    (cond ((null value) (list (concat decl " " name)))
          ((null decl) (list (concat name "=" (bash-backend-bash--value value))))
          ;; `local x=$(cmd)' hides cmd's exit status (ShellCheck SC2155),
          ;; so declare and assign separately.
          ((bash-backend-bash--has-sub-p value)
           (if (eq kind 'local)
               (list (concat "local " name)
                     (concat name "=" (bash-backend-bash--value value)))
             (list (concat name "=" (bash-backend-bash--value value))
                   (concat decl " " name))))
          (t (list (concat decl " " name "=" (bash-backend-bash--value value)))))))

(defun bash-backend-bash--if (c then else)
  "Render an if statement with condition C, THEN and ELSE."
  (let ((lines (append (bash-backend-bash--clause "if " c "then")
                       (bash-backend-bash--block then))))
    (while else
      (if (eq (car else) :if)
          (pcase-let ((`(:if ,c2 ,t2 ,e2) else))
            (setq lines (append lines
                                (bash-backend-bash--clause "elif " c2 "then")
                                (bash-backend-bash--block t2))
                  else e2))
        (setq lines (append lines '("else") (bash-backend-bash--block else))
              else nil)))
    (append lines '("fi"))))

(defun bash-backend-bash--try (body var handler localp)
  "Render a condition-case: run BODY, on failure bind VAR and run HANDLER."
  (when bash-backend-bash--guarded
    (signal 'bash-compile-error
            (list "condition-case and ignore-errors cannot be part of a condition: \
Bash ignores errexit there, so the body would run on past its first failure. \
Run it as a statement of its own and test a variable set by the handler")))
  (let* ((n (cl-incf bash-backend-bash--counter))
         (e (format "__try%d_errexit" n))
         (rc (format "__try%d_status" n)))
    (append
     (list (format "case $- in *e*) %s=1 ;; *) %s=0 ;; esac" e e)
           "set +e"
           "(")
     (bash-backend-bash--indent (cons "set -e" (bash-backend-bash--stmt body)))
     (list ")"
           (format "%s=$?" rc)
           (format "if (( %s )); then set -e; fi" e))
     (unless (and (null var) (bash--empty-p handler))
       (append
        (list (format "if (( %s != 0 )); then" rc))
        (bash-backend-bash--indent
         (append (when var
                   (list (format "%s%s=\"$%s\"" (if localp "local " "") var rc)))
                 (bash-backend-bash--stmt handler)
                 (when (and (null var) (bash--empty-p handler)) '(":"))))
        '("fi"))))))

(defun bash-backend-bash--status-p (x)
  "Non-nil if X reads $?."
  (cond ((equal x '(:status)) t)
        ((consp x) (or (bash-backend-bash--status-p (car x))
                       (bash-backend-bash--status-p (cdr x))))))

(defun bash-backend-bash--unwind (body cleanup setup)
  "Render an unwind-protect: run BODY in a subshell that always runs CLEANUP.
CLEANUP runs with errexit off, so that all of it runs, and the subshell
then exits with BODY's status.  SETUP, if non-nil, runs in the subshell
before CLEANUP is armed."
  (let ((fn (format "__cleanup%d" (cl-incf bash-backend-bash--counter))))
    (append
     '("(")
     (bash-backend-bash--indent
      (append (and setup (bash-backend-bash--stmt setup))
              (list "# shellcheck disable=SC2329 # invoked via trap"
                    (concat fn "() {"))
              (bash-backend-bash--indent
               (append '("local __status=$?" "set +e")
                       ;; Those two reset $?; put it back if CLEANUP looks.
                       (when (bash-backend-bash--status-p cleanup)
                         '("( exit \"$__status\" )"))
                       (bash-backend-bash--stmt cleanup)
                       '("exit \"$__status\"")))
              (list "}"
                    (concat "trap " fn " EXIT")
                    "trap 'exit 130' INT"
                    "trap 'exit 143' TERM")
              (bash-backend-bash--stmt body)))
     '(")"))))

(defconst bash-backend-bash--compound
  '(:if :while :until :for :dotimes :case :subshell)
  "Statement kinds that accept trailing redirections directly.")

(defun bash-backend-bash--stmt (node)
  "Render NODE as a list of lines."
  (pcase node
    (`(:seq . ,stmts) (apply #'append (mapcar #'bash-backend-bash--stmt stmts)))
    (`(:cmd ,words ,redirs)
     (list (concat (bash-backend-bash--words words) (bash-backend-bash--redirs redirs))))
    (`(:assign ,name ,value ,kind) (bash-backend-bash--assign name value kind))
    (`(:append ,name ,words)
     (list (format "%s+=(%s)" name (bash-backend-bash--words words))))
    (`(:pipe . ,stmts)
     (bash-backend-bash--join
      " | " (mapcar (lambda (s) (bash-backend-bash--operand s '(:and :or :not))) stmts)))
    (`(:and . ,stmts) (bash-backend-bash--operands " && " stmts '(:or)))
    (`(:or . ,stmts) (bash-backend-bash--operands " || " stmts '(:and)))
    (`(:not ,stmt)
     (let ((lines (bash-backend-bash--operand stmt '(:and :or :not) t)))
       (cons (concat "! " (car lines)) (cdr lines))))
    (`(:if ,c ,then ,else) (bash-backend-bash--if c then else))
    (`(:while ,c ,body)
     (append (bash-backend-bash--clause "while " c "do")
             (bash-backend-bash--block body) '("done")))
    (`(:until ,c ,body)
     (append (bash-backend-bash--clause "until " c "do")
             (bash-backend-bash--block body) '("done")))
    (`(:for ,name ,words ,body)
     (append (list (format "for %s in %s; do" name (bash-backend-bash--words words)))
             (bash-backend-bash--block body) '("done")))
    (`(:dotimes ,name ,count ,body)
     (append (list (format "for (( %s = 0; %s < %s; %s++ )); do"
                           name name (bash-backend-bash--arith count) name))
             (bash-backend-bash--block body) '("done")))
    (`(:case ,word ,clauses)
     (append (list (format "case %s in" (bash-backend-bash--word word)))
             (bash-backend-bash--indent
              (cl-loop for (patterns body) in clauses
                       append (append (list (concat (mapconcat #'bash-backend-bash--word
                                                               patterns " | ")
                                                    ")"))
                                      (bash-backend-bash--block body)
                                      '("  ;;"))))
             '("esac")))
    (`(:func ,name ,doc ,body)
     (append (when doc
               (mapcar (lambda (l) (string-trim-right (concat "# " l)))
                       (split-string doc "\n")))
             (list (concat name "() {"))
             ;; Defining a function runs nothing; its callers decide.
             (let ((bash-backend-bash--guarded nil)) (bash-backend-bash--block body))
             '("}")))
    (`(:test ,items)
     (list (concat "[[ "
                   (mapconcat #'bash-backend-bash--test-item items " ")
                   " ]]")))
    (`(:arith-test ,e) (list (concat "(( " (bash-backend-bash--arith e) " ))")))
    (`(:redirect ,stmt ,redirs)
     (let ((lines (if (memq (car stmt) bash-backend-bash--compound)
                      (bash-backend-bash--stmt stmt)
                    (bash-backend-bash--group (bash-backend-bash--commands stmt)))))
       (append (butlast lines)
               (list (concat (car (last lines)) (bash-backend-bash--redirs redirs))))))
    (`(:subshell ,body)
     (let ((lines (bash-backend-bash--commands body)))
       (if (cdr lines)
           (append '("(") (bash-backend-bash--indent lines) '(")"))
         (list (concat "( " (car lines) " )")))))
    (`(:background ,stmt)
     (let ((lines (bash-backend-bash--operand stmt '(:and :or :not))))
       (append (butlast lines) (list (concat (car (last lines)) " &")))))
    (`(:try ,body ,var ,handler ,localp) (bash-backend-bash--try body var handler localp))
    (`(:unwind ,body ,cleanup ,setup) (bash-backend-bash--unwind body cleanup setup))
    (`(:raw ,text) (split-string text "\n"))
    (`(:comment ,text)
     (mapcar (lambda (l) (string-trim-right (concat "# " l))) (split-string text "\n")))
    (`(:recipe . ,_)
     (bash-unsupported 'bash node "Recipes belong in a justfile: use a .jel file, or the just backend"))
    (_ (error "bash backend: unknown node %S" node))))

;;;; Programs

(defun bash-backend-bash--top-level (ast)
  "Render AST as top-level lines, with blank lines between paragraphs."
  (let ((stmts (if (eq (car ast) :seq) (cdr ast) (list ast)))
        (out nil) (prev nil))
    (dolist (s stmts)
      (let ((lines (bash-backend-bash--stmt s)))
        ;; Multi-line statements and comments get their own paragraph;
        ;; runs of one-liners stay together.
        (when (and out (or (cdr lines) (cdr prev) (eq (car s) :comment)))
          (push "" out))
        (setq out (append (reverse lines) out)
              prev lines)))
    (nreverse out)))

(defun bash-backend-bash-emit (ast)
  "Render AST as Bash code."
  (let ((bash-backend-bash--counter 0))
    (concat (string-join (bash-backend-bash--top-level ast) "\n") "\n")))

(defun bash-backend-bash-program (ast &optional source)
  "Render AST as a complete Bash script generated from SOURCE."
  (concat "#!/usr/bin/env bash\n"
          (if source
              (format "# Generated by bash.el from %s. Edit that, not this.\n" source)
            "# Generated by bash.el.\n")
          "\n"
          (bash-backend-bash-emit ast)))

(defun bash-backend-bash-run (program)
  "Run the Bash PROGRAM and return its standard output."
  (let ((file (make-temp-file "bash-el" nil ".sh" program)))
    (unwind-protect
        (with-temp-buffer
          (let ((code (call-process bash-bash-program nil (list t nil) nil file)))
            (unless (eql code 0)
              (message "bash.el: script exited with status %s" code))
            (buffer-string)))
      (delete-file file))))

(bash-define-backend 'bash
  :emit #'bash-backend-bash-emit
  :program #'bash-backend-bash-program
  :extension ".sh"
  :major-mode #'sh-mode
  :run #'bash-backend-bash-run)

(provide 'bash-backend-bash)
;;; bash-backend-bash.el ends here
