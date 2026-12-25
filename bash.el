;;; bash.el --- Thou shalt not write Bash. Thou shalt emit Bash  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;; Author: Jason Stelzer
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, processes, unix, lisp

;;; Commentary:

;; bash.el compiles S-expressions into Bash.  The emitted scripts are
;; plain, readable, ShellCheck-clean Bash with no runtime dependency on
;; Emacs.
;;
;;   (bash (strict)
;;         (defun greet (name &optional (greeting "Hello"))
;;           (echo (concat ($ greeting) ", " ($ name) "!")))
;;         (greet "world"))
;;
;; The pipeline is: surface forms -> macroexpansion -> a small core AST
;; -> a backend.  The default backend emits Bash.  The reference
;; backend emits Brainfuck, purely out of spite.
;;
;; See README.md for the language reference.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup bash nil
  "Compile S-expressions to Bash (and worse)."
  :group 'languages
  :prefix "bash-")

(defcustom bash-default-backend 'bash
  "Backend used when none is requested."
  :type 'symbol)

(defcustom bash-shellcheck-program "shellcheck"
  "ShellCheck executable used by `bash-shellcheck'."
  :type 'string)

(defcustom bash-bash-program "bash"
  "Bash executable used to run compiled programs."
  :type 'string)

(define-error 'bash-compile-error "bash.el compile error")

;;;; Errors

(defvar bash--form-stack nil
  "Forms being compiled, innermost first, for error messages.")

(defun bash--error (fmt &rest args)
  "Signal a `bash-compile-error' described by FMT and ARGS."
  (signal 'bash-compile-error
          (list (concat (apply #'format-message fmt args)
                        (when bash--form-stack
                          (let ((print-length 6) (print-level 3))
                            (format "\n  in: %S" (car bash--form-stack))))))))

;;;; Macros

(defvar bash--macros (make-hash-table :test #'eq)
  "Global bash.el macros, keyed by symbol.")

(defvar bash--backend-macros (make-hash-table :test #'equal)
  "Macros that exist only for one backend, keyed by (BACKEND . SYMBOL).")

(defvar bash--local-macros nil
  "Macros defined by the program currently being compiled.")

(defvar bash--parse-backend nil
  "Backend the current program is being parsed for, or nil.")

(defmacro bash-defmacro (name arglist &rest body)
  "Define NAME as a bash.el macro.
NAME may also be (NAME BACKEND), for a macro that only programs compiled
with BACKEND see.  ARGLIST is a `cl-defun' style argument list; BODY
returns the expansion, a bash.el form."
  (declare (indent defun) (doc-string 3))
  (pcase-let ((`(,name ,backend) (ensure-list name)))
    `(progn (puthash ,(if backend `'(,backend . ,name) `',name)
                     (cl-function (lambda ,arglist ,@body))
                     ,(if backend 'bash--backend-macros 'bash--macros))
            ',name)))

(defun bash--macro-function (sym)
  "Return the macro function for SYM, or nil."
  (and (symbolp sym)
       (or (and bash--local-macros (gethash sym bash--local-macros))
           (gethash (cons bash--parse-backend sym) bash--backend-macros)
           (gethash sym bash--macros))))

(defun bash--expand (form)
  "Expand the macro call FORM once."
  (condition-case err
      (apply (bash--macro-function (car form)) (cdr form))
    (wrong-number-of-arguments
     (bash--error "Wrong number of arguments to macro `%s': %S" (car form) err))))

(defun bash-macroexpand-1 (form)
  "Expand FORM once if it is a bash.el macro call."
  (if (and (consp form) (bash--macro-function (car form)))
      (bash--expand form)
    form))

;;;; Special forms

(defvar bash--specials (make-hash-table :test #'eq)
  "Statement-level special forms.")

(defvar bash--word-specials (make-hash-table :test #'eq)
  "Word-level special forms.")

(defmacro bash--defspecial (name arglist &rest body)
  "Define statement special form NAME with ARGLIST and BODY."
  (declare (indent defun))
  `(puthash ',name (cl-function (lambda ,arglist ,@body)) bash--specials))

(defmacro bash--defword (name arglist &rest body)
  "Define word special form NAME with ARGLIST and BODY.
BODY returns a list of word parts."
  (declare (indent defun))
  `(puthash ',name (cl-function (lambda ,arglist ,@body)) bash--word-specials))

(defun bash--apply-special (name fn args)
  "Call special form FN (named NAME) on ARGS with friendlier errors."
  (condition-case nil
      (apply fn args)
    (wrong-number-of-arguments
     (bash--error "Malformed (%s ...)" name))))

(defvar bash--in-function nil
  "Non-nil while compiling the body of a `defun'.")

(defvar bash--in-recipe nil
  "Non-nil while compiling the body of a `recipe'.")

;;;; Names

(defun bash--var-name (x)
  "Return the Bash variable name for X (dashes become underscores)."
  (let ((s (cond ((integerp x) (number-to-string x))
                 ((and (symbolp x) x (not (keywordp x)))
                  (string-replace "-" "_" (symbol-name x)))
                 ((stringp x) x)
                 (t (bash--error "Not a variable name: %S" x)))))
    (unless (string-match-p "\\`\\(?:[A-Za-z_][A-Za-z0-9_]*\\|[0-9]+\\)\\'" s)
      (bash--error "Not a valid Bash variable name: %S" s))
    s))

(defun bash--assignable-name (x)
  "Like `bash--var-name' for X, but reject positional parameters."
  (let ((s (bash--var-name x)))
    (when (string-match-p "\\`[0-9]" s)
      (bash--error "Cannot assign to positional parameter %s" s))
    s))

(defun bash--func-name (x)
  "Return the Bash function name for X (dashes are kept)."
  (let ((s (if (and (symbolp x) x) (symbol-name x)
             (bash--error "Not a function name: %S" x))))
    (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_.-]*\\'" s)
      (bash--error "Not a valid Bash function name: %S" s))
    s))

;;;; Words
;;
;; A word is (:word . PARTS).  Parts:
;;   (:lit STRING)        literal text
;;   (:var NAME DEFAULT)  ${NAME} or ${NAME:-DEFAULT}; DEFAULT is parts or nil
;;   (:array NAME)        "${NAME[@]}"   (whole word only)
;;   (:args)              "$@"           (whole word only)
;;   (:args-from N)       "${@:N}"       (whole word only)
;;   (:status)            $?
;;   (:nargs)             $#
;;   (:length NAME)       ${#NAME[@]}
;;   (:aref NAME EXPR)    ${NAME[EXPR]}
;;   (:sub STMT)          $(STMT)
;;   (:arith EXPR)        $(( EXPR ))
;;   (:glob STRING)       unquoted pattern
;;   (:raw STRING)        emitted verbatim

(defun bash--word (form)
  "Compile FORM in word position to a (:word . PARTS) node."
  (let ((parts (bash--parts form)))
    (when (and (cdr parts)
               (cl-some (lambda (p) (memq (car p) '(:array :args :args-from))) parts))
      (let ((bash--form-stack (cons form bash--form-stack)))
        (bash--error "(@ ...) and (args) must stand alone as a whole word")))
    (cons :word parts)))

(defun bash--parts (form)
  "Compile FORM in word position to a list of word parts."
  (let ((bash--form-stack (cons form bash--form-stack)))
    (cond
     ((stringp form) (list (list :lit form)))
     ((numberp form) (list (list :lit (number-to-string form))))
     ((null form) (bash--error "nil is not a word"))
     ((keywordp form)
      (let ((name (substring (symbol-name form) 1)))
        (list (list :lit (concat (if (= (length name) 1) "-" "--") name)))))
     ((symbolp form) (list (list :lit (symbol-name form))))
     ((and (consp form) (symbolp (car form)))
      (let ((head (car form)))
        (cond ((gethash head bash--word-specials)
               (bash--apply-special head (gethash head bash--word-specials) (cdr form)))
              ((bash--macro-function head) (bash--parts (bash--expand form)))
              (t (bash--error "`%s' is not a word form; use (sub ...) for command substitution"
                              head)))))
     (t (bash--error "Not a word: %S" form)))))

(bash--defword $ (name &optional (default nil default-p))
  (list (list :var (bash--var-name name) (and default-p (bash--parts default)))))

(bash--defword arg (n &optional (default nil default-p))
  (unless (natnump n) (bash--error "(arg N) wants a non-negative integer"))
  (list (list :var (number-to-string n) (and default-p (bash--parts default)))))

(bash--defword @ (name) (list (list :array (bash--assignable-name name))))

(bash--defword args (&optional from)
  (if from (list (list :args-from from)) (list (list :args))))

(bash--defword status () (list (list :status)))

(bash--defword nargs () (list (list :nargs)))

(bash--defword length (name) (list (list :length (bash--assignable-name name))))

(bash--defword aref (name index)
  (list (list :aref (bash--assignable-name name) (bash--arith index))))

(bash--defword sub (&rest body) (list (list :sub (bash--body body))))

(bash--defword concat (&rest words) (apply #'append (mapcar #'bash--parts words)))

(bash--defword glob (pattern)
  (unless (stringp pattern) (bash--error "(glob ...) wants a string"))
  (list (list :glob pattern)))

(bash--defword raw (text)
  (unless (stringp text) (bash--error "(raw ...) wants a string"))
  (list (list :raw text)))

(bash--defword quote (x)
  (if (atom x) (bash--parts (format "%s" x))
    (bash--error "Quoted lists are not words: %S" x)))

(bash--defword elisp (expr) (bash--parts (eval expr t)))

(bash--defword arith (expr) (list (list :arith (bash--arith expr))))

(dolist (op '(+ - * / % **))
  (puthash op (lambda (&rest args) (list (list :arith (bash--arith (cons op args)))))
           bash--word-specials))

;;;; Arithmetic
;;
;; (:num N) | (:avar NAME DEFAULT-PARTS) | (:aop OP ARGS) | (:aword PARTS)

(defconst bash--arith-ops
  '((+ . (1 . nil)) (- . (1 . nil)) (* . (1 . nil)) (/ . (2 . nil)) (% . (2 . 2))
    (** . (2 . 2)) (< . (2 . 2)) (> . (2 . 2)) (<= . (2 . 2)) (>= . (2 . 2))
    (= . (2 . 2)) (/= . (2 . 2)) (and . (1 . nil)) (or . (1 . nil)) (not . (1 . 1)))
  "Arithmetic operators and their (MIN . MAX) arity.")

(defun bash--arith (form)
  "Compile FORM as an arithmetic expression."
  (let ((bash--form-stack (cons form bash--form-stack)))
    (cond
     ((integerp form) (list :num form))
     ((and (symbolp form) form (not (keywordp form)) (not (eq form t)))
      (list :avar (bash--var-name form) nil))
     ((and (consp form) (memq (car form) '($ arg)))
      (list :avar (bash--var-name (cadr form))
            (and (cddr form) (bash--parts (nth 2 form)))))
     ((and (consp form) (eq (car form) 'arith)) (bash--arith (cadr form)))
     ((and (consp form) (memq (car form) '(length aref nargs)))
      (list :aword (bash--parts form)))
     ((and (consp form) (assq (car form) bash--arith-ops))
      (pcase-let ((`(,min . ,max) (cdr (assq (car form) bash--arith-ops)))
                  (n (length (cdr form))))
        (when (or (< n min) (and max (> n max)))
          (bash--error "Wrong number of arguments to arithmetic `%s'" (car form)))
        (list :aop (car form) (mapcar #'bash--arith (cdr form)))))
     ((and (consp form) (bash--macro-function (car form)))
      (bash--arith (bash--expand form)))
     (t (bash--error "Not an arithmetic expression: %S" form)))))

;;;; Statements
;;
;; Core AST:
;;   (:seq STMT...)                    (:cmd WORDS REDIRS)
;;   (:assign NAME VALUE KIND)         (:append NAME WORDS)
;;   (:pipe STMT...)  (:and STMT...)  (:or STMT...)  (:not STMT)
;;   (:if COND THEN ELSE)              (:while COND BODY)  (:until COND BODY)
;;   (:for NAME WORDS BODY)            (:dotimes NAME COUNT BODY)
;;   (:case WORD ((PATTERNS BODY)...)) (:func NAME DOC BODY)
;;   (:test ITEMS)                     (:arith-test EXPR)
;;   (:redirect STMT REDIRS)           (:subshell BODY)  (:background STMT)
;;   (:try BODY VAR HANDLER LOCALP)    (:unwind BODY CLEANUP SETUP)
;;   (:raw STRING)                     (:comment STRING)
;;   (:recipe NAME DOC PARAMS DEPS AFTER FLAGS BODY)   justfile only
;;
;; VALUE is a word or (:array WORDS); KIND is nil, local, export or readonly.
;; REDIRS are (:file OP WORD) or (:dup OP FD).
;; PARAMS are (required NAME nil), (optional NAME DEFAULT-STRING) or
;; (rest NAME nil).  DEPS and AFTER are (NAME ARGS), each arg (:lit
;; STRING) or (:param NAME).  FLAGS is a plist: :quiet, and :strategy
;; nil, script or linewise.

(defun bash--seq (stmts)
  "Combine STMTS into one statement, flattening nested sequences."
  (let ((flat (cl-loop for s in stmts
                       if (eq (car s) :seq) append (cdr s)
                       else collect s)))
    (if (= (length flat) 1) (car flat) (cons :seq flat))))

(defun bash--body (forms)
  "Compile the statement list FORMS."
  (bash--seq (mapcar #'bash--stmt forms)))

(defun bash--empty-p (stmt)
  "Non-nil if STMT does nothing."
  (equal stmt '(:seq)))

(defun bash--stmt (form)
  "Compile FORM in statement position."
  (let ((bash--form-stack (cons form bash--form-stack)))
    (cond
     ((null form) '(:seq))
     ((stringp form)
      (bash--error "A bare string is not a statement; did you mean (echo %S)?" form))
     ((atom form) (bash--error "Not a statement: %S" form))
     ((consp (car form)) (bash--command form))
     ((not (symbolp (car form))) (bash--error "Not a command name: %S" (car form)))
     (t (let ((head (car form)))
          (cond ((gethash head bash--specials)
                 (bash--apply-special head (gethash head bash--specials) (cdr form)))
                ((bash--macro-function head) (bash--stmt (bash--expand form)))
                (t (bash--command form))))))))

(defun bash--condition (form)
  "Compile FORM as the condition of a compound command."
  (let ((c (bash--stmt form)))
    (when (bash--empty-p c) (bash--error "Empty condition"))
    c))

;;;;; Commands and redirections

(defconst bash--redirect-ops
  '(> >> < <<< 2> 2>> &> >& 2>& <&)
  "Operators accepted in redirection specs such as (> \"file\").")

(defun bash--redirect-spec-p (x)
  "Non-nil if X is a redirection spec."
  (and (consp x) (memq (car x) bash--redirect-ops)))

(defun bash--redirect (spec)
  "Compile redirection SPEC."
  (let ((bash--form-stack (cons spec bash--form-stack)))
    (unless (= (length spec) 2) (bash--error "Malformed redirection"))
    (let ((op (symbol-name (car spec))) (target (cadr spec)))
      (if (string-suffix-p "&" op)
          (progn
            (unless (or (natnump target) (eq target '-))
              (bash--error "%s wants a file descriptor number" op))
            (list :dup op (format "%s" target)))
        (list :file op (bash--word target))))))

(defun bash--command (form)
  "Compile FORM as a simple command."
  (let (words redirs)
    (dolist (x form)
      (if (bash--redirect-spec-p x)
          (push (bash--redirect x) redirs)
        (push (bash--word x) words)))
    (unless words (bash--error "Empty command"))
    (list :cmd (nreverse words) (nreverse redirs))))

(bash--defspecial call (name &rest args)
  ;; Call NAME as a command, bypassing special forms and macros.
  (bash--command (cons (list 'quote name) args)))

(bash--defspecial redirect (form &rest specs)
  (let ((stmt (bash--stmt form))
        (redirs (mapcar (lambda (s)
                          (unless (bash--redirect-spec-p s)
                            (bash--error "Not a redirection: %S" s))
                          (bash--redirect s))
                        specs)))
    (if (eq (car stmt) :cmd)
        (list :cmd (nth 1 stmt) (append (nth 2 stmt) redirs))
      (list :redirect stmt redirs))))

;;;;; Sequencing

(bash--defspecial progn (&rest body) (bash--body body))

(bash--defspecial raw (text)
  (unless (stringp text) (bash--error "(raw ...) wants a string"))
  (list :raw text))

(bash--defspecial comment (&rest lines)
  (list :comment (mapconcat (lambda (l) (format "%s" l)) lines "\n")))

(bash--defspecial elisp (expr) (bash--stmt (eval expr t)))

(bash--defspecial defmacro (name arglist &rest body)
  (unless (symbolp name) (bash--error "Bad macro name: %S" name))
  (puthash name (eval `(cl-function (lambda ,arglist ,@body)) t) bash--local-macros)
  '(:seq))

;;;;; Variables

(defun bash--value (form)
  "Compile FORM as the right-hand side of an assignment."
  (if (eq (car-safe form) 'list)
      (list :array (mapcar #'bash--word (cdr form)))
    (bash--word form)))

(defun bash--assignments (pairs kind &optional allow-bare)
  "Compile NAME VALUE PAIRS as assignments of KIND.
With ALLOW-BARE, a trailing name without a value is declared only."
  (let (out)
    (while pairs
      (let ((name (bash--assignable-name (pop pairs))))
        (cond (pairs (push (list :assign name (bash--value (pop pairs)) kind) out))
              (allow-bare (push (list :assign name nil kind) out))
              (t (bash--error "Odd number of arguments")))))
    (bash--seq (nreverse out))))

(bash--defspecial setq (&rest pairs) (bash--assignments pairs nil))

(bash--defspecial local (&rest pairs)
  (unless bash--in-function (bash--error "`local' outside of a defun; use setq"))
  (bash--assignments pairs 'local t))

(bash--defspecial setq-local (&rest pairs)
  (bash--assignments pairs (and bash--in-function 'local)))

(bash--defspecial export (&rest pairs) (bash--assignments pairs 'export t))

(bash--defspecial defconst (name value) (bash--assignments (list name value) 'readonly))

(bash--defspecial push (word name)
  (list :append (bash--assignable-name name) (list (bash--word word))))

(defun bash--step (name delta)
  "Assignment adding arithmetic DELTA to variable NAME."
  (let ((n (bash--assignable-name name)))
    (list :assign n
          (list :word (list :arith (list :aop '+ (list (list :avar n nil) (bash--arith delta)))))
          nil)))

(bash--defspecial incf (name &optional (delta 1)) (bash--step name delta))
(bash--defspecial decf (name &optional (delta 1)) (bash--step name (list '- delta)))

;;;;; Control flow

(defun bash--if (c then else)
  "Build an :if node from compiled C, THEN and ELSE."
  (list :if c then (if (bash--empty-p else) nil else)))

(bash--defspecial if (c then &rest else)
  (bash--if (bash--condition c) (bash--stmt then) (bash--body else)))

(bash--defspecial when (c &rest body)
  (bash--if (bash--condition c) (bash--body body) nil))

(bash--defspecial unless (c &rest body)
  (bash--if (list :not (bash--condition c)) (bash--body body) nil))

(bash--defspecial cond (&rest clauses)
  (let ((result nil))
    (dolist (clause (reverse clauses))
      (unless (consp clause) (bash--error "Malformed cond clause: %S" clause))
      (let ((body (bash--body (cdr clause))))
        (setq result
              (if (memq (car clause) '(t otherwise))
                  body
                (bash--if (bash--condition (car clause)) body result)))))
    (or result '(:seq))))

(bash--defspecial while (c &rest body)
  (list :while (bash--condition c) (bash--body body)))

(bash--defspecial until (c &rest body)
  (list :until (bash--condition c) (bash--body body)))

(defun bash--loop-local (name loop)
  "Return LOOP, preceded by `local NAME' when inside a function.
Lisp loops bind their variable; Bash loops clobber a global."
  (if bash--in-function
      (list :seq (list :assign name nil 'local) loop)
    loop))

(defun bash--for (spec body)
  "Compile a for loop over SPEC = (VAR WORD...) running BODY."
  (unless (consp spec) (bash--error "Malformed loop spec: %S" spec))
  (let ((name (bash--assignable-name (car spec))))
    (bash--loop-local name (list :for name (mapcar #'bash--word (cdr spec))
                                 (bash--body body)))))

(bash--defspecial for (spec &rest body) (bash--for spec body))
(bash--defspecial dolist (spec &rest body) (bash--for spec body))

(bash--defspecial dotimes (spec &rest body)
  (unless (and (consp spec) (= (length spec) 2))
    (bash--error "dotimes wants (VAR COUNT)"))
  (let ((name (bash--assignable-name (car spec))))
    (bash--loop-local name (list :dotimes name (bash--arith (cadr spec))
                                 (bash--body body)))))

(defun bash--pattern-list (p)
  "Compile case pattern spec P to a list of words."
  (cond ((memq p '(t otherwise)) (list (list :word (list :glob "*"))))
        ((and (consp p) (symbolp (car p))
              (or (gethash (car p) bash--word-specials) (bash--macro-function (car p))))
         (list (bash--word p)))
        ((consp p) (mapcar #'bash--word p))
        (t (list (bash--word p)))))

(bash--defspecial case (word &rest clauses)
  (list :case (bash--word word)
        (mapcar (lambda (clause)
                  (unless (consp clause) (bash--error "Malformed case clause: %S" clause))
                  (list (bash--pattern-list (car clause)) (bash--body (cdr clause))))
                clauses)))

;;;;; Functions

(defun bash--params (params)
  "Compile a defun parameter list PARAMS into local assignments."
  (let ((i 1) (mode nil) (binds nil))
    (dolist (p params)
      (pcase p
        ('&optional (setq mode 'optional))
        ('&rest (setq mode 'rest))
        (_
         (pcase mode
           ('nil
            (push (list :assign (bash--assignable-name p)
                        (list :word (list :var (number-to-string i) nil))
                        'local)
                  binds))
           ('optional
            (let ((name (if (consp p) (car p) p))
                  (default (if (consp p) (bash--parts (cadr p)) (list (list :lit "")))))
              (push (list :assign (bash--assignable-name name)
                          (list :word (list :var (number-to-string i) default))
                          'local)
                    binds)))
           ('rest
            (push (list :assign (bash--assignable-name p)
                        (list :array (list (list :word (list :args-from i))))
                        'local)
                  binds)))
         (cl-incf i))))
    (nreverse binds)))

(bash--defspecial defun (name params &rest body)
  (let* ((doc (and (stringp (car body)) (pop body)))
         (fname (bash--func-name name))
         (binds (bash--params params))
         (compiled (let ((bash--in-function t)) (bash--body body))))
    (list :func fname doc (bash--seq (append binds (list compiled))))))

;;;;; Pipelines and logic

(bash--defspecial pipe (&rest stmts)
  (unless stmts (bash--error "Empty pipe"))
  (if (cdr stmts) (cons :pipe (mapcar #'bash--condition stmts)) (bash--stmt (car stmts))))

(defun bash--logic (op stmts)
  "Compile STMTS joined by logical OP, flattening nested OPs."
  (unless stmts (bash--error "Empty (%s)" (substring (symbol-name op) 1)))
  (let ((compiled (cl-loop for s in stmts
                           for c = (bash--condition s)
                           if (eq (car c) op) append (cdr c)
                           else collect c)))
    (if (cdr compiled) (cons op compiled) (car compiled))))

(bash--defspecial and (&rest stmts) (bash--logic :and stmts))
(bash--defspecial or (&rest stmts) (bash--logic :or stmts))
(bash--defspecial not (stmt) (list :not (bash--condition stmt)))

;;;;; Tests

(defconst bash--test-ops
  '(-a -b -c -d -e -f -g -h -k -p -r -s -t -u -w -x -G -L -N -O -S -z -n -v
       = == != < > =~ -eq -ne -lt -le -gt -ge -nt -ot -ef)
  "Symbols treated as operators inside (test ...).")

(bash--defspecial test (&rest items)
  (unless items (bash--error "Empty test"))
  (list :test (mapcar (lambda (x)
                        (if (memq x bash--test-ops)
                            (list :op (symbol-name x))
                          (bash--word x)))
                      items)))

(dolist (spec '((file-exists-p . "-e") (file-regular-p . "-f")
                (file-directory-p . "-d") (file-readable-p . "-r")
                (file-writable-p . "-w") (file-executable-p . "-x")
                (file-symlink-p . "-L") (string-empty-p . "-z")))
  (let ((op (cdr spec)))
    (puthash (car spec)
             (lambda (x) (list :test (list (list :op op) (bash--word x))))
             bash--specials)))

(bash--defspecial string= (a b)
  (list :test (list (bash--word a) '(:op "==") (bash--word b))))

(bash--defspecial string/= (a b)
  (list :test (list (bash--word a) '(:op "!=") (bash--word b))))

(bash--defspecial string-prefix-p (prefix string)
  (list :test (list (bash--word string) '(:op "==")
                    (cons :word (append (bash--parts prefix) (list (list :glob "*")))))))

(bash--defspecial string-suffix-p (suffix string)
  (list :test (list (bash--word string) '(:op "==")
                    (cons :word (cons (list :glob "*") (bash--parts suffix))))))

(dolist (op '(= /= < > <= >=))
  (puthash op (lambda (&rest args) (list :arith-test (bash--arith (cons op args))))
           bash--specials))

(bash--defspecial arith (expr) (list :arith-test (bash--arith expr)))

;;;;; Processes

(bash--defspecial subshell (&rest body) (list :subshell (bash--body body)))

(bash--defspecial background (&rest body) (list :background (bash--body body)))

;;;;; Error handling

(bash--defspecial condition-case (var bodyform &rest handlers)
  (unless (symbolp var) (bash--error "condition-case wants a variable name or nil"))
  (when (cdr handlers)
    (bash--error "Only one handler is supported: Bash has exactly one kind of error"))
  (let ((handler (car handlers)))
    (when (and handler (not (memq (car-safe handler) '(error t))))
      (bash--error "Handlers must be (error ...); Bash has exactly one kind of error"))
    (list :try (bash--stmt bodyform)
          (and var (bash--assignable-name var))
          (bash--body (cdr handler))
          bash--in-function)))

(bash--defspecial unwind-protect (bodyform &rest cleanup)
  (list :unwind (bash--stmt bodyform) (bash--body cleanup) nil))

(defun bash--with-temp (spec make remove body)
  "Bind the variable in SPEC to a fresh path from command MAKE around BODY.
SPEC is (VAR ARGS...); afterwards, run command REMOVE on the path.
Cleanup uses its own copy of the path, made absolute, because BODY may
assign VAR or change directory.  The copy is set inside the
`unwind-protect' subshell, so nested and recursive uses keep their own."
  (unless (consp spec) (bash--error "Malformed temporary spec: %S" spec))
  (let ((var (car spec)))
    (bash--seq
     (list (bash--body
            `(,@(when bash--in-function `((local ,var)))
              (or (setq ,var (sub (,@make ,@(cdr spec)))) (exit 1))))
           (list :unwind
                 (bash--body body)
                 (bash--stmt `(,@remove ($ __temp)))
                 (bash--body `((setq __temp ($ ,var))
                               (or (string-prefix-p "/" ($ __temp))
                                   (setq __temp (concat ($ PWD) "/" ($ __temp)))))))))))

(bash--defspecial with-tempfile (spec &rest body)
  (bash--with-temp spec '(mktemp) '(rm -f --) body))

(bash--defspecial with-tempdir (spec &rest body)
  (bash--with-temp spec '(mktemp -d) '(rm -rf --) body))

;;;;; Recipes (justfile backend)

(defun bash--recipe-name (x)
  "Return the just recipe name for X (dashes are kept)."
  (let ((s (if (and (symbolp x) x (not (keywordp x))) (symbol-name x)
             (bash--error "Not a recipe name: %S" x))))
    (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_-]*\\'" s)
      (bash--error "Not a valid recipe name: %S" s))
    s))

(defun bash--just-literal (x)
  "Return X, a compile-time literal, as a string."
  (cond ((stringp x) x)
        ((numberp x) (number-to-string x))
        ((and (symbolp x) x (not (keywordp x)) (not (eq x t))) (symbol-name x))
        (t (bash--error "Parameter defaults and dependency arguments must be literals, not %S"
                        x))))

(defun bash--recipe-params (params)
  "Compile a recipe lambda list PARAMS."
  (unless (listp params) (bash--error "Recipe parameters must be a list: %S" params))
  (let ((mode 'required) (out nil))
    (dolist (p params)
      (pcase p
        ('&optional (setq mode 'optional))
        ('&rest (setq mode 'rest))
        (_
         (when (assq 'rest out) (bash--error "Only one parameter may follow &rest"))
         (push (pcase mode
                 ('required (list 'required (bash--assignable-name p) nil))
                 ('optional (list 'optional (bash--assignable-name (if (consp p) (car p) p))
                                  (if (consp p) (bash--just-literal (cadr p)) "")))
                 ('rest (list 'rest (bash--assignable-name p) nil)))
               out))))
    (nreverse out)))

(defun bash--recipe-deps (deps params)
  "Compile the dependency list DEPS of a recipe taking PARAMS."
  (unless (listp deps) (bash--error "Dependencies must be a list: %S" deps))
  (mapcar
   (lambda (d)
     (cond
      ((symbolp d) (list (bash--recipe-name d) nil))
      ((consp d)
       (list (bash--recipe-name (car d))
             (mapcar (lambda (a)
                       (if (eq (car-safe a) '$)
                           (let* ((n (bash--var-name (cadr a)))
                                  (p (cl-find n params :key #'cadr :test #'equal)))
                             (unless p
                               (bash--error "`%s' is not a parameter of this recipe" n))
                             (when (eq (car p) 'rest)
                               (bash--error "&rest parameter `%s' cannot be passed to a dependency" n))
                             (list :param n))
                         (list :lit (bash--just-literal a))))
                     (cdr d))))
      (t (bash--error "Not a dependency: %S" d))))
   deps))

(bash--defspecial recipe (name params &rest body)
  (when (or bash--in-function bash--in-recipe)
    (bash--error "`recipe' belongs at the top level"))
  (let* ((rname (bash--recipe-name name))
         (doc (and (stringp (car body)) (pop body)))
         (cparams (bash--recipe-params params))
         (opts nil))
    (while (keywordp (car body))
      (let ((k (pop body)))
        (unless (memq k '(:depends :then :quiet :script :linewise))
          (bash--error "Unknown recipe option %s; known are :depends :then :quiet :script :linewise"
                       k))
        (unless body (bash--error "Recipe option %s wants a value" k))
        (setq opts (plist-put opts k (pop body)))))
    (when (and (plist-get opts :script) (plist-get opts :linewise))
      (bash--error "A recipe cannot be both :script and :linewise"))
    (list :recipe rname doc cparams
          (bash--recipe-deps (plist-get opts :depends) cparams)
          (bash--recipe-deps (plist-get opts :then) cparams)
          (list :quiet (and (plist-get opts :quiet) t)
                :strategy (cond ((plist-get opts :script) 'script)
                                ((plist-get opts :linewise) 'linewise)))
          (let ((bash--in-recipe t)) (bash--body body)))))

;;;; Standard macros

(bash-defmacro strict ()
  "Exit on errors, unset variables and failed pipeline stages."
  '(set -euo pipefail))

(bash-defmacro message (&rest parts)
  "Print PARTS, concatenated, to stderr."
  `(redirect (printf "%s\\n" (concat ,@parts)) (>& 2)))

(bash-defmacro error (&rest parts)
  "Print PARTS to stderr and exit with status 1."
  `(progn (message ,@parts) (exit 1)))

(bash-defmacro die (&rest parts)
  "Alias for `error'."
  `(error ,@parts))

(bash-defmacro silently (&rest body)
  "Run BODY with stdout and stderr discarded."
  `(redirect (progn ,@body) (> "/dev/null") (2>& 1)))

(bash-defmacro to-stderr (&rest body)
  "Run BODY with stdout sent to stderr."
  `(redirect (progn ,@body) (>& 2)))

(bash-defmacro command-exists-p (name)
  "Succeed if NAME is an available command."
  `(silently (command -v ,name)))

(bash-defmacro require-commands (&rest names)
  "Exit unless every command in NAMES is available."
  `(progn ,@(mapcar (lambda (n)
                      `(unless (command-exists-p ,n)
                         (error "missing required command: " ,n)))
                    names)))

(bash-defmacro ignore-errors (&rest body)
  "Run BODY, stopping at its first failure and carrying on regardless."
  `(condition-case nil (progn ,@body) (error)))

(bash-defmacro main (&rest body)
  "Define BODY as function `main' and call it with the script's arguments.
Wrapping a script in main also means Bash parses all of it before running any."
  `(progn (defun main () ,@body)
          (call main (args))))

;;;; Backends

(defvar bash--backends nil
  "Alist of (NAME . PLIST) for registered backends.")

(defvar bash--backend-features
  '((bash . bash-backend-bash) (brainfuck . bash-backend-brainfuck) (just . bash-backend-just))
  "Alist mapping backend names to the features that define them.")

(defvar bash--extension-backends '(("jel" . just))
  "Alist mapping source file extensions to the backend they imply.")

(defun bash-define-backend (name &rest props)
  "Register backend NAME.
PROPS is a plist with:
  :emit       function (AST) -> string, the compiled body
  :program    function (AST SOURCE) -> string, a complete program
  :extension  output file extension, e.g. \".sh\"
  :output     optional function (SOURCE-FILE) -> output file, instead
              of swapping in :extension
  :file-mode  optional mode for written output, default #o755
  :major-mode optional function to call in a buffer showing output
  :run        function (PROGRAM) -> output string"
  (setf (alist-get name bash--backends) props)
  name)

(defun bash-get-backend (name)
  "Return the plist for backend NAME, loading it if needed."
  (or (alist-get name bash--backends)
      (let ((feature (alist-get name bash--backend-features)))
        (when feature (require feature))
        (alist-get name bash--backends))
      (signal 'bash-compile-error (list (format "Unknown backend: %s" name)))))

(defun bash-unsupported (backend node &optional why)
  "Signal that BACKEND cannot compile NODE, optionally explaining WHY."
  (signal 'bash-compile-error
          (list (format "The %s backend does not support %s%s"
                        backend (if (consp node) (car node) node)
                        (if why (concat ". " why) "")))))

;;;; Entry points

(defun bash-parse (forms &optional backend)
  "Compile the list FORMS to a core AST, with BACKEND's own macros available."
  (let ((bash--local-macros (make-hash-table :test #'eq))
        (bash--parse-backend backend)
        (bash--in-function nil)
        (bash--in-recipe nil)
        (bash--form-stack nil))
    (bash--body forms)))

(cl-defun bash-compile (forms &key (backend bash-default-backend))
  "Compile the list FORMS with BACKEND and return the code as a string."
  (funcall (plist-get (bash-get-backend backend) :emit) (bash-parse forms backend)))

(defvar bash-current-source nil
  "Name of the source file being compiled, or nil.
Bound by `bash-compile-program', so macros can refer to it.")

(cl-defun bash-compile-program (forms &key (backend bash-default-backend) source)
  "Compile FORMS into a complete program for BACKEND.
SOURCE names the source file in the generated header."
  (let ((program-fn (plist-get (bash-get-backend backend) :program))
        (bash-current-source source))
    (funcall program-fn (bash-parse forms backend) source)))

(defmacro bash (&rest forms)
  "Compile FORMS to Bash and return the code as a string."
  `(bash-compile ',forms))

(defun bash-run (program &optional backend)
  "Run the compiled PROGRAM with BACKEND and return its output."
  (funcall (plist-get (bash-get-backend (or backend bash-default-backend)) :run) program))

;;;; Files

(defun bash--skip-blanks ()
  "Move point past whitespace and comments, as the Lisp reader would."
  (while (progn (skip-chars-forward "\0- \u00a0")
                (looking-at-p ";\\|#!"))
    (forward-line 1)))

(defun bash-read-forms (string)
  "Read all forms in STRING.
A form that is unfinished or malformed is a `bash-compile-error': reading
only what comes before it would silently drop source."
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (let (forms)
      (while (progn (bash--skip-blanks) (not (eobp)))
        (let ((line (line-number-at-pos)))
          (condition-case err
              (push (read (current-buffer)) forms)
            (end-of-file
             (bash--error "Unfinished form starting on line %d" line))
            (invalid-read-syntax
             (bash--error "Unreadable form starting on line %d: %s"
                          line (error-message-string err))))))
      (nreverse forms))))

(defun bash-file-backend (string)
  "Return the backend named by a `bash-backend:' cookie on STRING's first line."
  (when (string-match "\\`.*bash-backend: *\\([a-z0-9-]+\\)" string)
    (intern (match-string 1 string))))

(defun bash-source-backend (text &optional file)
  "Return the backend for source TEXT read from FILE.
That is the `bash-backend:' cookie, else the backend FILE's extension
implies (\".jel\" means just), else `bash-default-backend'."
  (or (bash-file-backend text)
      (and file (cdr (assoc (file-name-extension file) bash--extension-backends)))
      bash-default-backend))

(defun bash-output-file (file backend)
  "Return the file that compiling source FILE with BACKEND writes."
  (let* ((props (bash-get-backend backend))
         (fn (plist-get props :output)))
    (if fn
        (funcall fn file)
      (concat (file-name-sans-extension file) (plist-get props :extension)))))

(defun bash--compile-source (file &optional output backend)
  "Compile the bash.el source FILE without writing anything.
Return (OUTPUT BACKEND PROGRAM), where OUTPUT defaults to
`bash-output-file' and BACKEND to `bash-source-backend'."
  (let* ((text (with-temp-buffer
                 (insert-file-contents file)
                 (buffer-string)))
         (backend (or backend (bash-source-backend text file))))
    (list (or output (bash-output-file file backend))
          backend
          (bash-compile-program (bash-read-forms text)
                                :backend backend
                                :source (file-name-nondirectory file)))))

(defun bash-compile-file (file &optional output backend)
  "Compile the bash.el source FILE.
Write the result to OUTPUT, which defaults to `bash-output-file', and
return OUTPUT.  BACKEND defaults to `bash-source-backend'."
  (interactive "fCompile bash.el file: ")
  (pcase-let* ((`(,output ,backend ,program) (bash--compile-source file output backend))
               (tmp (make-temp-file (concat (expand-file-name output) ".") nil ".tmp")))
    ;; Write then rename, so a script may safely regenerate itself while running.
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region program nil tmp nil 'silent))
          (set-file-modes tmp (or (plist-get (bash-get-backend backend) :file-mode) #o755))
          (rename-file tmp output t))
      (when (file-exists-p tmp) (delete-file tmp)))
    (when (called-interactively-p 'interactive)
      (message "Wrote %s" output))
    output))

(defcustom bash-diff-program "diff"
  "Diff executable used by `bash-check-file' to show drift."
  :type 'string)

(defun bash-check-file (file &optional output backend)
  "Check that OUTPUT is exactly what the bash.el source FILE compiles to.
OUTPUT and BACKEND default as in `bash-compile-file'.  Write nothing.
Return nil if OUTPUT is current, else a report: a unified diff from
OUTPUT as it is to OUTPUT as it should be."
  (pcase-let ((`(,output ,_ ,program) (bash--compile-source file output backend)))
    (if (not (file-exists-p output))
        (format "%s does not exist\n" output)
      (let ((current (with-temp-buffer
                       (let ((coding-system-for-read 'utf-8-unix))
                         (insert-file-contents output))
                       (buffer-string))))
        (unless (equal current program)
          (let ((fresh (make-temp-file "bash-el-check" nil nil program)))
            (unwind-protect
                (with-temp-buffer
                  (call-process bash-diff-program nil t nil "-u"
                                "--label" (concat output " (committed)")
                                "--label" (format "%s (compiled from %s)"
                                                  output (file-name-nondirectory file))
                                output fresh)
                  (if (zerop (buffer-size))
                      (format "%s differs from what %s compiles to\n" output file)
                    (buffer-string)))
              (delete-file fresh))))))))

(defun bash-batch-compile ()
  "Compile the files named on the command line.
With --check, write nothing: instead fail, showing a diff, if any
output is not exactly what its source compiles to.
Usage:
  emacs --batch -l bash -f bash-batch-compile [--check] [--backend NAME] FILE...
Options apply to every file, wherever they appear."
  (let ((backend nil) (check nil) (files nil) (status 0))
    ;; Read every argument before touching any file, so that a trailing
    ;; --check cannot arrive after the output has been overwritten.
    (while command-line-args-left
      (let ((arg (pop command-line-args-left)))
        (cond
         ((equal arg "--backend")
          (setq backend (intern (or (pop command-line-args-left)
                                    (error "--backend wants a name")))))
         ((equal arg "--check") (setq check t))
         (t (push arg files)))))
    (dolist (file (nreverse files))
      (condition-case err
          (if (not check)
              (princ (format "%s -> %s\n" file (bash-compile-file file nil backend)))
            (let ((drift (bash-check-file file nil backend)))
              (if (not drift)
                  (princ (format "%s: output up to date\n" file))
                (setq status 1)
                (princ (format "%s: output is STALE; recompile it\n%s" file drift)
                       #'external-debugging-output))))
        ((bash-compile-error file-error)
         (setq status 1)
         (princ (format "%s: %s\n" file (error-message-string err))
                #'external-debugging-output))))
    (kill-emacs status)))

;;;; ShellCheck

(defun bash-shellcheck (script &rest args)
  "Run ShellCheck on SCRIPT with extra ARGS.  Return nil if clean, else its report."
  (with-temp-buffer
    (insert script)
    (let ((code (apply #'call-process-region (point-min) (point-max) bash-shellcheck-program
                       t t nil "--shell=bash" (append args '("-")))))
      (unless (eql code 0) (buffer-string)))))

;;;; Editing

(defvar-local bash-backend nil
  "Backend for the current bash.el source buffer, usually set in the -*- line.")
;;;###autoload
(put 'bash-backend 'safe-local-variable #'symbolp)

(defun bash--buffer-backend ()
  "Backend for the current buffer."
  (or bash-backend
      (save-excursion
        (goto-char (point-min))
        (bash-source-backend (buffer-substring-no-properties (point) (line-end-position))
                             buffer-file-name))))

(defun bash-compile-buffer ()
  "Compile the current buffer and show the result."
  (interactive)
  (let* ((backend (bash--buffer-backend))
         (program (bash-compile-program
                   (bash-read-forms (buffer-substring-no-properties (point-min) (point-max)))
                   :backend backend
                   :source (and buffer-file-name (file-name-nondirectory buffer-file-name)))))
    (with-current-buffer (get-buffer-create "*bash.el output*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert program)
        (funcall (or (plist-get (bash-get-backend backend) :major-mode) #'fundamental-mode))
        (view-mode 1))
      (display-buffer (current-buffer)))))

(defun bash-run-buffer ()
  "Compile and run the current buffer, showing its output."
  (interactive)
  (let* ((backend (bash--buffer-backend))
         (output (bash-run (bash-compile-program
                            (bash-read-forms (buffer-substring-no-properties (point-min) (point-max)))
                            :backend backend
                            :source (and buffer-file-name
                                         (file-name-nondirectory buffer-file-name)))
                           backend)))
    (with-current-buffer (get-buffer-create "*bash.el run*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert output)
        (view-mode 1))
      (display-buffer (current-buffer)))))

(defvar-keymap bash-source-mode-map
  :parent lisp-data-mode-map
  "C-c C-c" #'bash-compile-buffer
  "C-c C-r" #'bash-run-buffer
  "C-c C-k" #'bash-compile-file)

;;;###autoload
(define-derived-mode bash-source-mode lisp-data-mode "bash.el"
  "Major mode for bash.el source files.")

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.bel\\'" . bash-source-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.jel\\'" . bash-source-mode))

(provide 'bash)
;;; bash.el ends here
