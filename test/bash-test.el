;;; bash-test.el --- Tests for bash.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Run with ./build.sh test, or:
;;   emacs -Q --batch -L . -L test -l bash-test -f ert-run-tests-batch-and-exit
;;
;; ShellCheck tests are skipped when ShellCheck is not installed.

;;; Code:

(require 'ert)
(require 'bash)
(require 'bash-backend-bash)
(require 'bash-backend-brainfuck)
(require 'bash-backend-just)

(defconst bash-test--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "Repository root.")

(defun bash-test--c (&rest forms)
  "Compile FORMS to Bash, without the trailing newline."
  (string-trim-right (bash-compile forms) "\n"))

(defvar bash-test--shellcheck-p
  (ignore-errors (eql 0 (call-process bash-shellcheck-program nil nil nil "--version")))
  "Non-nil if ShellCheck is available.")

(defconst bash-test--shellcheck-run-args
  '("--severity=warning"
    ;; About the test program's own shape, not about what the compiler
    ;; emitted: deliberately unused variables, unchecked cd, zero-arg calls.
    "--exclude=SC2034,SC2120,SC2164")
  "ShellCheck arguments for programs the tests run.
Info-level notes are mostly about literals like '$HOME' that the
quoting tests produce on purpose.")

(defun bash-test--run (forms &rest args)
  "Compile FORMS to a program, run it with ARGS; return (STATUS . OUTPUT).
OUTPUT combines stdout and stderr.  The program must also pass ShellCheck."
  (let* ((program (bash-compile-program forms))
         (report (and bash-test--shellcheck-p
                      (apply #'bash-shellcheck program bash-test--shellcheck-run-args)))
         (file (progn (when report (ert-fail (list "ShellCheck complained" report program)))
                      (make-temp-file "bash-test" nil ".sh" program))))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process bash-bash-program nil t nil file args)))
            (cons status (buffer-string))))
      (delete-file file))))

(defun bash-test--out (forms &rest args)
  "Run FORMS with ARGS, assert success and return stdout+stderr."
  (let ((r (apply #'bash-test--run forms args)))
    (unless (eql (car r) 0)
      (ert-fail (list "script failed" r (bash-compile-program forms))))
    (cdr r)))

(defun bash-test--shellcheck-clean (program)
  "Assert that PROGRAM passes ShellCheck."
  (let ((report (bash-shellcheck program)))
    (when report (ert-fail (list "ShellCheck complained" report program)))))

(defmacro bash-test--with-dir (var &rest body)
  "Run BODY with VAR bound to a fresh temporary directory."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "bash-test" t))))
     (unwind-protect (progn ,@body) (delete-directory ,var t))))

;;;; Quoting

(ert-deftest bash-test-literal-quoting ()
  (should (equal (bash-test--c '(echo "plain-word_1.txt")) "echo plain-word_1.txt"))
  (should (equal (bash-test--c '(echo "two words")) "echo 'two words'"))
  (should (equal (bash-test--c '(echo "it's")) "echo 'it'\\''s'"))
  (should (equal (bash-test--c '(echo "")) "echo ''"))
  (should (equal (bash-test--c '(echo "$HOME")) "echo '$HOME'"))
  (should (equal (bash-test--c '(printf "%s\n")) "printf $'%s\\n'"))
  (should (equal (bash-test--c '(echo :verbose :v)) "echo --verbose -v"))
  (should (equal (bash-test--c '(echo "done" "in")) "echo 'done' in")))

(ert-deftest bash-test-expansion-quoting ()
  (should (equal (bash-test--c '(echo ($ x))) "echo \"$x\""))
  (should (equal (bash-test--c '(echo (concat ($ x) "_suffix"))) "echo \"${x}_suffix\""))
  (should (equal (bash-test--c '(echo (concat "\"$`\\" ($ x))))
                 "echo \"\\\"\\$\\`\\\\$x\""))
  (should (equal (bash-test--c '(echo (concat ($ x) "[0]"))) "echo \"${x}[0]\""))
  (should (equal (bash-test--c '(echo ($ out-dir "/tmp"))) "echo \"${out_dir:-/tmp}\""))
  (should (equal (bash-test--c '(echo (arg 10))) "echo \"${10}\""))
  (should (equal (bash-test--c '(echo (@ xs))) "echo \"${xs[@]}\""))
  (should (equal (bash-test--c '(echo (sub (date +%s)))) "echo \"$(date +%s)\""))
  (should (equal (bash-test--c '(echo (+ ($ x) 1))) "echo \"$(( x + 1 ))\"")))

(ert-deftest bash-test-reference-before-empty-part ()
  (should (equal (bash-test--c '(echo (concat ($ x) "" "bc"))) "echo \"${x}bc\""))
  (should (equal (bash-test--c '(echo (concat ($ x) "" ($ y)))) "echo \"$x$y\""))
  (should (equal (bash-test--c '(echo ($ z (concat ($ x) "" "bc")))) "echo \"${z:-${x}bc}\"")))

(ert-deftest bash-test-glob-quoting ()
  (should (equal (bash-test--c '(ls (glob "*.el"))) "ls *.el"))
  (should (equal (bash-test--c '(ls (glob "My Docs/*.txt"))) "ls My\\ Docs/*.txt"))
  (should (equal (bash-test--c '(ls (concat ($ dir) "/" (glob "*.el")))) "ls \"$dir/\"*.el")))

(defconst bash-test--nasty-strings
  '("plain" "two words" "it's" "\"double\"" "$HOME" "${x}" "`date`" "$(date)"
    "back\\slash" "trailing\\" "new\nline" "tab\there" "*" "?" "[a]" "{a,b}"
    "~" "!" "!!" "#comment" ";" "&" "|" "<>" "-n" "-e" "--" "" " " "  lead"
    "uni: héllo ✓ 日本" "\e[31mred\e[0m" "a}b" "%s%d")
  "Strings that have ruined someone's afternoon.")

(ert-deftest bash-test-quoting-round-trip ()
  "Every string survives being a literal, a variable, and a default."
  (let* ((forms (cl-loop for s in bash-test--nasty-strings
                         append `((setq v ,s)
                                  (printf "%s|%s|%s|%s\\n" ,s ($ v)
                                          (concat "<" ($ v) ,s ">")
                                          ,(if (string-search "{" s)
                                               ;; the documented workaround
                                               `($ unset ($ v))
                                             `($ unset ,s))))))
         (expected (mapconcat (lambda (s) (format "%s|%s|<%s%s>|%s\n" s s s s s))
                              bash-test--nasty-strings "")))
    (should (equal (bash-test--out forms) expected))
    (when (file-executable-p "/bin/bash")
      (let ((bash-bash-program "/bin/bash"))
        (should (equal (bash-test--out forms) expected))))
    (should-error (bash-compile '((echo ($ x "{a,b}")))) :type 'bash-compile-error)))

(ert-deftest bash-test-glob-matching ()
  (let ((dir (make-temp-file "bash-glob" t)))
    (unwind-protect
        (progn
          (dolist (f '("a b.txt" "c.txt" "d.md" "*.txt-literal"))
            (write-region "" nil (expand-file-name f dir)))
          (should (equal (bash-test--out `((cd ,dir)
                                           (for (f (glob "*.txt")) (echo ($ f)))))
                         "a b.txt\nc.txt\n"))
          (should (equal (bash-test--out `((cd ,dir) (echo "*.txt")))
                         "*.txt\n")))
      (delete-directory dir t))))

;;;; Statements

(ert-deftest bash-test-assignment ()
  (should (equal (bash-test--c '(setq x 1 y "a b")) "x=1\ny='a b'"))
  (should (equal (bash-test--c '(setq xs (list "a" ($ b)))) "xs=(a \"$b\")"))
  (should (equal (bash-test--c '(export PATH (concat ($ HOME) "/bin:" ($ PATH))))
                 "export PATH=\"$HOME/bin:$PATH\""))
  (should (equal (bash-test--c '(push "x" xs)) "xs+=(x)"))
  (should (equal (bash-test--c '(incf i)) "i=\"$(( i + 1 ))\""))
  (should (equal (bash-test--c '(defconst X 1)) "readonly X=1")))

(ert-deftest bash-test-local-hides-no-status ()
  "local x=$(cmd) would swallow cmd's status (SC2155); we split it."
  (should (equal (bash-test--c '(defun f () (local x (sub (false)))))
                 "f() {\n  local x\n  x=\"$(false)\"\n}"))
  (should (equal (bash-test--c '(export X (sub (false))))
                 "X=\"$(false)\"\nexport X"))
  (let ((r (bash-test--run '((strict)
                             (defun f () (local x (sub (false))) (echo "unreachable"))
                             (f)))))
    (should-not (eql (car r) 0))
    (should-not (string-match-p "unreachable" (cdr r)))))

(ert-deftest bash-test-control-flow ()
  (should (equal (bash-test--c '(if (true) (echo a) (echo b)))
                 "if true; then\n  echo a\nelse\n  echo b\nfi"))
  (should (equal (bash-test--c '(cond ((true) (echo a)) ((false) (echo b)) (t (echo c))))
                 "if true; then\n  echo a\nelif false; then\n  echo b\nelse\n  echo c\nfi"))
  (should (equal (bash-test--c '(when (true)))
                 "if true; then\n  :\nfi"))
  (should (equal (bash-test--c '(dotimes (i 3) (echo ($ i))))
                 "for (( i = 0; i < 3; i++ )); do\n  echo \"$i\"\ndone"))
  (should (equal (bash-test--c '(case ($ x) (("a" "b") (echo ab)) ((glob "*.c") (echo c)) (t)))
                 "case \"$x\" in\n  a | b)\n    echo ab\n    ;;\n  *.c)\n    echo c\n    ;;\n  *)\n    :\n    ;;\nesac")))

(ert-deftest bash-test-logic-grouping ()
  (should (equal (bash-test--c '(and (a) (b) (and (c) (d)))) "a && b && c && d"))
  (should (equal (bash-test--c '(or (and (a) (b)) (c))) "{ a && b; } || c"))
  (should (equal (bash-test--c '(and (a) (or (b) (c)))) "a && { b || c; }"))
  (should (equal (bash-test--c '(not (and (a) (b)))) "! { a && b; }"))
  (should (equal (bash-test--c '(pipe (a) (b :x) (c))) "a | b -x | c")))

(ert-deftest bash-test-tests ()
  (should (equal (bash-test--c '(file-directory-p ($ d))) "[[ -d \"$d\" ]]"))
  (should (equal (bash-test--c '(string= ($ a) "*")) "[[ \"$a\" == '*' ]]"))
  (should (equal (bash-test--c '(string-prefix-p "--" ($ a))) "[[ \"$a\" == --* ]]"))
  (should (equal (bash-test--c '(test ($ n) -lt 3)) "[[ \"$n\" -lt 3 ]]"))
  (should (equal (bash-test--c '(< (* 2 x) (length xs))) "(( (2 * x) < ${#xs[@]} ))"))
  ;; A literal "*" must not act as a pattern.
  (should (equal (bash-test--out '((setq a "abc")
                                   (if (string= ($ a) "*") (echo glob) (echo literal))
                                   (if (string-suffix-p "c" ($ a)) (echo suffix))))
                 "literal\nsuffix\n")))

(ert-deftest bash-test-operator-shaped-literals ()
  "In a test, a string that spells an operator is still a string."
  (dolist (s '("-n" "-f" "-eq" "=" "==" "!=" "=~" "<" "!" "(" "-a"))
    (let ((bash-test--shellcheck-p nil))  ; it objects to constant tests
      (should (equal (bash-test--out `((if (string= ,s ,s) (echo same) (echo different))
                                       (if (string-empty-p ,s) (echo empty) (echo full))))
                     "same\nfull\n")))))

(ert-deftest bash-test-redirect ()
  (should (equal (bash-test--c '(echo hi (> "out file") (2>& 1))) "echo hi > 'out file' 2>&1"))
  (should (equal (bash-test--c '(redirect (progn (a) (b)) (>> "log")))
                 "{\n  a\n  b\n} >> log"))
  (should (equal (bash-test--c '(redirect (while (true) (a)) (< "in")))
                 "while true; do\n  a\ndone < in"))
  (should (equal (bash-test--c '(silently (a))) "a > /dev/null 2>&1")))

(ert-deftest bash-test-defun ()
  (should (equal (bash-test--c '(defun f (a &optional b (c "x y") &rest more)
                                  "Doc."
                                  (echo ($ a))))
                 (string-join '("# Doc."
                                "f() {"
                                "  local a=\"$1\""
                                "  local b=\"${2:-}\""
                                "  local c=\"${3:-x y}\""
                                "  local more=(\"${@:4}\")"
                                "  echo \"$a\""
                                "}")
                              "\n")))
  (should (equal (bash-test--out '((strict)
                                   (defun f (a &optional (b "dflt") &rest more)
                                     (echo ($ a) ($ b) (length more))
                                     (for (m (@ more)) (echo "-" ($ m))))
                                   (f 1) (f 1 2) (f 1 2 "3 3" 4)))
                 "1 dflt 0\n1 2 0\n1 2 2\n- 3 3\n- 4\n")))

(ert-deftest bash-test-loop-variables-are-local ()
  (should (equal (bash-test--out '((setq i "global")
                                   (defun f () (dotimes (i 2) (true)) (for (i a b) (true)))
                                   (f) (echo ($ i))))
                 "global\n")))

(ert-deftest bash-test-double-negative ()
  "Negating a negative must not emit --, which is a decrement."
  (should (equal (bash-test--out '((setq i 10 n 4)
                                   (decf i (- n))
                                   (echo ($ i) ($ n) (- -3) (- (- (- n))) (- 5 -3))))
                 "14 4 3 -4 8\n")))

;;;; Error handling

(ert-deftest bash-test-condition-case ()
  ;; The body stops at its first failure, the handler sees the status,
  ;; and the script carries on.
  (should (equal (bash-test--out '((strict)
                                   (condition-case rc
                                       (progn (echo before) (sh -c "exit 7") (echo never))
                                     (error (echo "caught" ($ rc))))
                                   (echo after)))
                 "before\ncaught 7\nafter\n"))
  ;; errexit is restored afterwards...
  (let ((r (bash-test--run '((strict) (ignore-errors (false)) (false) (echo never)))))
    (should (eql (car r) 1))
    (should (equal (cdr r) "")))
  ;; ...and not switched on if it was off.
  (should (equal (bash-test--out '((ignore-errors (false)) (false) (echo still-here)))
                 "still-here\n"))
  ;; The body stops on failure even when errexit is off outside.
  (should (equal (bash-test--out '((ignore-errors (false) (echo never)) (echo ok)))
                 "ok\n")))

(ert-deftest bash-test-unwind-protect ()
  (let* ((dir (make-temp-file "bash-unwind" t))
         (f (expand-file-name "marker" dir)))
    (unwind-protect
        (progn
          ;; Cleanup runs on failure, and the failure propagates.
          (let ((r (bash-test--run `((strict)
                                     (unwind-protect (progn (touch ,f) (false) (echo never))
                                       (rm ,f) (echo cleaned))
                                     (echo unreachable)))))
            (should (eql (car r) 1))
            (should (equal (cdr r) "cleaned\n"))
            (should-not (file-exists-p f)))
          ;; Cleanup runs on success, too.
          (should (equal (bash-test--out '((unwind-protect (echo body) (echo cleanup))))
                         "body\ncleanup\n"))
          ;; with-tempfile removes its file.
          (should (equal (bash-test--out '((with-tempfile (tmp)
                                             (echo hi (> ($ tmp)))
                                             (cat ($ tmp)))
                                           (if (file-exists-p ($ tmp))
                                               (echo leaked)
                                             (echo removed))))
                         "hi\nremoved\n")))
      (delete-directory dir t))))

(ert-deftest bash-test-unwind-protect-status ()
  "A failing cleanup neither stops the cleanup nor replaces the body's status."
  (should (equal (bash-test--run '((strict)
                                   (unwind-protect (exit 7) (false) (echo cleaned))))
                 '(7 . "cleaned\n")))
  (should (equal (bash-test--run '((strict)
                                   (unwind-protect (true) (false) (echo cleaned))
                                   (echo after)))
                 '(0 . "cleaned\nafter\n")))
  ;; Cleanup can still see how the body ended, or decide otherwise.
  (should (equal (bash-test--run '((strict) (unwind-protect (exit 7) (echo (status)))))
                 '(7 . "7\n")))
  (should (equal (car (bash-test--run '((unwind-protect (exit 7) (exit 3)))))
                 3)))

(ert-deftest bash-test-with-temp-target ()
  "Cleanup removes exactly what was created, whatever the body does."
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "bash-temp" t))))
         (default-directory dir))
    (unwind-protect
        (cl-flet ((left (forms)
                    (should (eql 0 (car (bash-test--run (cons '(strict) forms)))))
                    (directory-files dir nil "\\`[^.]")))
          (make-directory "keep")
          ;; Reassigning the variable.
          (should (equal (left '((with-tempdir (d "./t.XXXXXX") (setq d "keep")))) '("keep")))
          (should (equal (left '((with-tempfile (f "./t.XXXXXX") (setq f "keep")))) '("keep")))
          ;; A relative path and a cd.
          (should (equal (left '((with-tempdir (d "t.XXXXXX") (cd "/")))) '("keep")))
          ;; The same name, nested.
          (should (equal (left '((with-tempdir (d "./a.XXXXXX")
                                   (with-tempdir (d "./b.XXXXXX") (true)))))
                         '("keep")))
          ;; Recursion that exits from inside.
          (should (eql 7 (car (bash-test--run
                               '((strict)
                                 (defun f (n)
                                   (with-tempdir (d "./r.XXXXXX")
                                     (when (> n 0) (f (- n 1)))
                                     (exit 7)))
                                 (f 2))))))
          (should (equal (directory-files dir nil "\\`[^.]") '("keep")))
          ;; No temporary, no body, strict or not.
          (let ((r (bash-test--run '((with-tempdir (d "./missing/t.XXXXXX") (echo ran))
                                     (echo after)))))
            (should (eql (car r) 1))
            (should-not (string-match-p "ran\\|after" (cdr r)))))
      (delete-directory dir t))))

(ert-deftest bash-test-compound-operands ()
  "An operand that takes several commands is skipped, or piped, as a whole."
  (should (equal (bash-test--out '((strict) (or (true) (ignore-errors (echo unexpected)))))
                 ""))
  (should (equal (bash-test--out '((strict)
                                   (defun f ()
                                     (or (true) (local x (sub (echo ran))))
                                     (echo ($ x "skipped")))
                                   (f)))
                 "skipped\n"))
  (should (equal (bash-test--out '((strict)
                                   (pipe (condition-case nil (progn (echo body) (false))
                                           (error (echo handler)))
                                         (sed "s/^/> /"))))
                 "> body\n> handler\n"))
  ;; A selected handler still stops its body at the first failure.
  (should (equal (bash-test--out '((strict)
                                   (or (false)
                                       (condition-case nil (progn (false) (echo never))
                                         (error (echo handler))))))
                 "handler\n"))
  ;; A split declaration does not hide the command's failure.
  (should (equal (bash-test--out '((strict)
                                   (or (export X (sub (false))) (echo failed))
                                   (if (export X (sub (false))) (echo yes) (echo no))))
                 "failed\nno\n")))

(ert-deftest bash-test-guarded-condition-case ()
  "Bash ignores errexit in conditions, so condition-case cannot work there."
  (dolist (form '((if (ignore-errors (a)) (b))
                  (unless (ignore-errors (a)) (b))
                  (while (ignore-errors (a)) (b))
                  (until (progn (ignore-errors (a)) (b)) (c))
                  (not (ignore-errors (a)))
                  (or (ignore-errors (a)) (b))
                  (and (a) (ignore-errors (b)) (c))
                  (or (when (a) (ignore-errors (b))) (c))
                  (if (string= (sub (ignore-errors (a))) "x") (b))))
    (should-error (bash-compile (list form)) :type 'bash-compile-error))
  ;; These are not guarded.
  (dolist (form '((if (a) (ignore-errors (b)) (ignore-errors (c)))
                  (while (a) (ignore-errors (b)))
                  (and (a) (ignore-errors (b)))))
    (should (bash-compile (list form)))))

(ert-deftest bash-test-comments-are-not-commands ()
  (should (equal (bash-test--out
                  '((strict)
                    (if (true) (comment "nothing to do") (echo failed))
                    (defun f () (comment "stub"))
                    (f)
                    (setq v x)
                    (case ($ v) (x (comment "nor here")))
                    (or (comment "no") (echo failed))
                    (subshell (comment "no"))
                    (silently (comment "no"))
                    (if (progn (true) (comment "trailing")) (echo yes))
                    (printf "[%s]\\n" (sub (echo a) (comment "trailing")))))
                 "yes\n[a]\n")))

;;;; Macros and compile-time evaluation

(ert-deftest bash-test-macros ()
  (should (equal (bash-test--c '(defmacro twice (&rest body) `(progn ,@body ,@body))
                               '(twice (echo hi)))
                 "echo hi\necho hi"))
  ;; Local macros do not leak between compilations.
  (should-error (bash-test--c '(twice (echo hi))) :type 'bash-compile-error)
  (should (equal (bash-test--c '(echo (elisp (upcase "loud")))) "echo LOUD"))
  (should (equal (bash-test--c '(elisp (cons 'echo (number-sequence 1 3)))) "echo 1 2 3"))
  (should (equal (bash-test--c '(main (echo hi))) "main() {\n  echo hi\n}\n\nmain \"$@\"")))

(ert-deftest bash-test-compile-errors ()
  (dolist (form '(("bare string")
                  ((echo (concat "x" (@ xs))))
                  ((local x 1))
                  ((setq my\ var 1))
                  ((setq 1 2))
                  ((echo (frobnicate)))
                  ((condition-case nil (a) (wrong-type-argument (b))))
                  ((setq x))))
    (should-error (bash-compile form) :type 'bash-compile-error)))

;;;; Brainfuck

(ert-deftest bash-test-brainfuck ()
  (let ((code (bash-compile '((setq who "world")
                              (echo (concat "Hello, " ($ who) "!"))
                              (dotimes (i 3) (echo -n "ab") (dotimes (j 2) (echo -n "c")))
                              (echo "")
                              (echo "héllo ✓"))
                            :backend 'brainfuck)))
    (should (string-match-p "\\`[][+<>.\n-]+\\'" code))
    (should (equal (bash-brainfuck-run code)
                   "Hello, world!\nabccabccabcc\nhéllo ✓\n"))))

(ert-deftest bash-test-brainfuck-default ()
  (should (equal (bash-brainfuck-run
                  (bash-compile '((setq x "" y "set")
                                  (echo ($ x "fallback") ($ y "no") ($ z "unset")))
                                :backend 'brainfuck))
                 "fallback set unset\n")))

(ert-deftest bash-test-brainfuck-refuses ()
  (dolist (form '((pipe (ls) (wc))
                  (ls)
                  (echo hi (> "file"))
                  (dotimes (i 2) (echo ($ i)))
                  (progn (setq x "a") (dotimes (i 2) (echo ($ x)) (setq x "b")))
                  (echo (sub (date)))
                  (defun f () (true))))
    (should-error (bash-compile (list form) :backend 'brainfuck)
                  :type 'bash-compile-error)))

;;;; Justfiles

(defun bash-test--j (&rest forms)
  "Compile FORMS to a justfile body, without the trailing newline."
  (string-trim-right (bash-compile forms :backend 'just) "\n"))

(defvar bash-test--just-p
  (ignore-errors (eql 0 (call-process bash-just-program nil nil nil "--version")))
  "Non-nil if just is available.")

(defun bash-test--just (forms &rest args)
  "Write FORMS as a justfile and run just with ARGS; return (STATUS . OUTPUT).
OUTPUT is stdout only: just echoes linewise recipe lines to stderr."
  (let ((file (make-temp-file "bash-test" nil ".just"
                              (bash-compile-program forms :backend 'just))))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process bash-just-program nil (list t nil) nil
                               "--justfile" file "--working-directory" temporary-file-directory
                               args)))
            (cons status (buffer-string))))
      (delete-file file))))

(defun bash-test--just-scripts-clean (forms &optional source)
  "Assert every recipe body in FORMS, read from SOURCE, passes ShellCheck."
  (let ((bash-current-source (or source "justfile.jel")))
    (dolist (s (bash-backend-just-recipe-scripts (bash-parse forms 'just)))
      (when bash-test--shellcheck-p
        (bash-test--shellcheck-clean (cdr s))))))

(ert-deftest bash-test-just-linewise ()
  (should (equal (bash-test--j '(recipe check ()
                                  "Format, lint, test."
                                  (cargo fmt :check)
                                  (cargo clippy -- -D warnings)
                                  (pipe (cargo test :workspace) (tee "out.log")))
                               '(recipe all () :depends (check check-security check-queries)))
                 "# Format, lint, test.
check:
    cargo fmt --check
    cargo clippy -- -D warnings
    cargo test --workspace | tee out.log

all: check check-security check-queries"))
  ;; The idiom that bites: a string is one word.
  (should (equal (bash-test--j '(recipe x () (cargo "fmt --check")))
                 "x:\n    cargo 'fmt --check'")))

(ert-deftest bash-test-just-header ()
  (should (equal (bash-test--j '(recipe build (target &optional (mode "debug") (tag "it's\n"))
                                  :quiet t
                                  :depends (fetch (prep ($ target) 3))
                                  :then (notify)
                                  (make ($ target))))
                 "@build $target $mode='debug' $tag=\"it's\\n\": fetch (prep target '3') && notify
    make \"$target\"")))

(ert-deftest bash-test-just-strategy ()
  ;; Control flow and state make a script.
  (should (equal (bash-test--j '(recipe r () (setq x 1) (echo ($ x))))
                 "r:
    #!/usr/bin/env bash
    set -euo pipefail
    x=1
    echo \"$x\""))
  ;; &rest makes a script with positional arguments, bound as an array.
  (should (equal (bash-test--j '(recipe r (a &rest more) (echo (@ more))))
                 "[positional-arguments]
r $a *more:
    #!/usr/bin/env bash
    set -euo pipefail
    more=(\"${@:2}\")
    echo \"${more[@]}\""))
  ;; Forcing.
  (should (string-match-p "#!/usr/bin/env bash" (bash-test--j '(recipe r () :script t (true)))))
  (should-error (bash-test--j '(recipe r () :linewise t (if (true) (false))))
                :type 'bash-compile-error)
  (should-error (bash-test--j '(recipe r (&rest xs) :linewise t (true)))
                :type 'bash-compile-error)
  ;; just would read a leading - as its ignore-errors prefix.
  (should (string-match-p "#!" (bash-test--j '(recipe r () (raw "-oops")))))
  ;; {{ is escaped everywhere in a body.
  (should (equal (bash-test--j '(recipe r () (echo "{{x}}")))
                 "r:\n    echo '{{{{x}}'")))

(ert-deftest bash-test-just-infers-script ()
  "Statements that leave state for later ones make a script."
  (cl-flet ((script-p (&rest body)
              (string-search "#!" (bash-test--j `(recipe r () ,@body)))))
    (dolist (s '((cd "subdir") (read x) (export X 1) (call command cd "subdir")
                 (and (true) (setq x 1)) (or (cd "a") (cd "b")) (redirect (cd "a") (> "log"))
                 (or (a) (exit 0)) (exit) (raw "cd subdir") (printf -v x hi)
                 (test ($ x) =~ "a")))
      (should (script-p s '(b))))
    ;; Nothing follows, nothing leaks, or failing stops the recipe anyway.
    (should-not (script-p '(cd "subdir")))
    (should-not (script-p '(a) '(cd "subdir")))
    (should-not (script-p '(and (cd "subdir") (a))))
    (should-not (script-p '(subshell (cd "subdir")) '(b)))
    (should-not (script-p '(pipe (a) (read x)) '(b)))
    (should-not (script-p '(or (a) (exit 1)) '(b)))
    (should-not (script-p '(printf "hi") '(b)))
    ;; Explicit linewise is taken at its word.
    (should-not (script-p :linewise t '(cd "subdir") '(b)))
    ;; Newlines inside a statement span lines, too.
    (should (script-p '(echo (sub (echo a) (echo b)))))
    (should (script-p '(echo ($ x "a\nb"))))
    (should-error (script-p :linewise t '(echo (sub (echo a) (echo b))))
                  :type 'bash-compile-error)))

(ert-deftest bash-test-just-inferred-script-runs ()
  (skip-unless bash-test--just-p)
  (let ((forms '((recipe dir () (cd "/") (pwd))
                 (recipe var () (and (true) (setq flag "present")) (echo ($ flag)))
                 (recipe sub () (echo (sub (echo a) (echo b))))
                 (recipe dflt () (echo ($ unset "a\nb"))))))
    (should (equal (bash-test--just forms "dir") '(0 . "/\n")))
    (should (equal (bash-test--just forms "var") '(0 . "present\n")))
    (should (equal (bash-test--just forms "sub") '(0 . "a\nb\n")))
    (should (equal (bash-test--just forms "dflt") '(0 . "a\nb\n")))))

(ert-deftest bash-test-just-quiet ()
  ":quiet silences both kinds of recipe; @ would make just echo a script."
  (should (string-prefix-p "@r:" (bash-test--j '(recipe r () :quiet t (echo hi)))))
  (should (string-prefix-p "r:" (bash-test--j '(recipe r () :quiet t :script t (echo hi)))))
  (skip-unless bash-test--just-p)
  (bash-test--with-dir dir
    (let ((src (expand-file-name "q.jel" dir)))
      (with-temp-file src
        (insert "(recipe a () :quiet t (echo hi))\n(recipe b () :quiet t :script t (echo hi))\n"))
      (let ((out (bash-compile-file src)))
        (dolist (r '("a" "b"))
          (with-temp-buffer
            (should (eql 0 (call-process bash-just-program nil t nil "--justfile" out r)))
            (should (equal "hi\n" (buffer-string)))))))))

(ert-deftest bash-test-just-errors ()
  (dolist (forms '(((echo "not in a recipe"))
                   ((recipe r () (recipe inner ())))
                   ((recipe r () :frobnicate t))
                   ((recipe r () :depends))
                   ((recipe r () :script t :linewise t))
                   ((recipe r (a) :depends ((d ($ b)))))
                   ((recipe r (&rest a) :depends ((d ($ a)))))
                   ((recipe r (&optional (a ($ x)))))
                   ((recipe "r" ()))
                   ((recipe r (&rest a b)))))
    (should-error (bash-compile forms :backend 'just) :type 'bash-compile-error))
  ;; Recipes mean nothing to the other backends.
  (should-error (bash-compile '((recipe r ())) :backend 'bash) :type 'bash-compile-error)
  (should-error (bash-compile '((recipe r ())) :backend 'brainfuck) :type 'bash-compile-error)
  (should-error (bash-compile '((defun f () (recipe r ())))) :type 'bash-compile-error))

(ert-deftest bash-test-just-macros ()
  "A top-level macro can expand into several recipes."
  (should (equal (bash-test--j '(defmacro rails (&rest names)
                                  `(progn ,@(mapcar (lambda (n) `(recipe ,n () (echo ,n))) names)))
                               '(rails a b))
                 "a:\n    echo a\n\nb:\n    echo b")))

(ert-deftest bash-test-just-files ()
  (should (eq (bash-source-backend "" "x/justfile.jel") 'just))
  (should (eq (bash-source-backend ";; -*- bash-backend: brainfuck -*-" "x.jel") 'brainfuck))
  (should (eq (bash-source-backend "" "x.bel") 'bash))
  (should (equal (bash-output-file "/a/justfile.jel" 'just) "/a/justfile"))
  (should (equal (bash-output-file "/a/.justfile.jel" 'just) "/a/.justfile"))
  (should (equal (bash-output-file "/a/ci.jel" 'just) "/a/ci.just"))
  (should (equal (bash-output-file "/a/b.bel" 'bash) "/a/b.sh"))
  (let* ((dir (make-temp-file "bash-test" t))
         (src (expand-file-name "justfile.jel" dir)))
    (unwind-protect
        (progn
          (with-temp-file src (insert "(recipe r () (echo hi))\n"))
          (should (equal (bash-compile-file src) (expand-file-name "justfile" dir)))
          (should (eql (file-modes (expand-file-name "justfile" dir)) #o644)))
      (delete-directory dir t))))

(ert-deftest bash-test-just-runs ()
  "Compiled justfiles parse and behave under the real just."
  (skip-unless bash-test--just-p)
  (let ((forms '((recipe greet (who &optional (greeting "Hello"))
                   :quiet t
                   (echo (concat ($ greeting) ", " ($ who) "!")))
                 (recipe each (first &rest more)
                   (echo ($ first))
                   (for (m (@ more)) (printf "<%s>\\n" ($ m))))
                 (recipe pf () (pipe (false) (true)) (echo unreachable))
                 (recipe trap () (condition-case rc (false) (error (echo "caught" ($ rc)))))
                 (recipe all () :depends ((greet "x y")) :then ((each "1" "a b"))
                   (echo middle)))))
    (bash-test--just-scripts-clean forms)
    (should (equal (bash-test--just forms "greet" "a 'b' $(c) {{d}}")
                   '(0 . "Hello, a 'b' $(c) {{d}}!\n")))
    (should (equal (bash-test--just forms "greet" "a" "Hi")
                   '(0 . "Hi, a!\n")))
    (should (equal (bash-test--just forms "each" "1" "two words" "*")
                   '(0 . "1\n<two words>\n<*>\n")))
    (should (equal (bash-test--just forms "each" "1")
                   '(0 . "1\n")))
    (should (equal (car (bash-test--just forms "pf")) 1))
    (should (equal (bash-test--just forms "trap") '(0 . "caught 1\n")))
    (should (equal (bash-test--just forms "all")
                   '(0 . "Hello, x y!\nmiddle\n1\n<a b>\n")))))

(ert-deftest bash-test-just-rest-boundaries ()
  "&rest keeps argument boundaries: no *$args export, which joins with spaces."
  (skip-unless bash-test--just-p)
  (let ((forms '((recipe each (&rest xs)
                   (echo (length xs))
                   (for (x (@ xs)) (printf "<%s>\\n" ($ x)))))))
    (bash-test--just-scripts-clean forms)
    (should-not (string-search "*$" (bash-compile forms :backend 'just)))
    (should (equal (bash-test--just forms "each" "red blue" "green")
                   '(0 . "2\n<red blue>\n<green>\n")))
    (should (equal (bash-test--just forms "each" "red" "blue green")
                   '(0 . "2\n<red>\n<blue green>\n")))
    (should (equal (bash-test--just forms "each") '(0 . "0\n")))
    (should (equal (bash-test--just forms "each" "") '(0 . "1\n<>\n")))))

(ert-deftest bash-test-just-examples-parse ()
  "Every committed example justfile is one just accepts."
  (skip-unless bash-test--just-p)
  (dolist (src (directory-files (expand-file-name "examples" bash-test--root) t "\\.jel\\'"))
    (should (eql 0 (call-process bash-just-program nil nil nil "--justfile"
                                 (bash-output-file src 'just) "--summary")))))

(ert-deftest bash-test-read-forms ()
  (should (equal (bash-read-forms "#!x\n(a) ; one\n\n b;two") '((a) b)))
  (should (equal (bash-read-forms "(a)\n  ;; trailing (comment") '((a))))
  (should (equal (bash-read-forms " ; only a comment\n") nil))
  ;; An unfinished form is an error, not the end of the program.
  (dolist (s '("(a)\n(b (c)\n" "(a)\n\"b" "(a)\n'" "(a)\n(b ; c)\n"))
    (let ((err (should-error (bash-read-forms s) :type 'bash-compile-error)))
      (should (string-match-p "line 2" (error-message-string err)))))
  (should-error (bash-read-forms "(a))") :type 'bash-compile-error))

(ert-deftest bash-test-compile-file-temporary ()
  "Compiling touches nothing but the output, and cleans up if it fails."
  (let ((dir (make-temp-file "bash-test" t)))
    (unwind-protect
        (let ((src (expand-file-name "test.bel" dir))
              (draft (expand-file-name "test.sh.tmp" dir)))
          (with-temp-file src (insert "(echo hi)\n"))
          (with-temp-file draft (insert "my draft\n"))
          (should (eql (file-modes (bash-compile-file src)) #o755))
          (should (equal "my draft\n" (with-temp-buffer (insert-file-contents draft)
                                                        (buffer-string))))
          ;; The rename fails: the output is a non-empty directory.
          (make-directory (expand-file-name "out/sub" dir) t)
          (should-error (bash-compile-file src (expand-file-name "out" dir)))
          (should (equal (directory-files dir nil "\\`[^.]")
                         '("out" "test.bel" "test.sh" "test.sh.tmp"))))
      (delete-directory dir t))))

;;;; Checking generated files

(defun bash-test--emacs (&rest args)
  "Run this Emacs in batch with bash.el on the load path; return (STATUS . OUTPUT)."
  (with-temp-buffer
    (cons (apply #'call-process (expand-file-name invocation-name invocation-directory)
                 nil t nil "-Q" "--batch" "-L" bash-test--root "-l" "bash" args)
          (buffer-string))))

(ert-deftest bash-test-check-file ()
  (bash-test--with-dir dir
    (let ((src (expand-file-name "justfile.jel" dir))
          (out (expand-file-name "justfile" dir)))
      (with-temp-file src (insert "(recipe r () (echo hi))\n"))
      (should (string-match-p "does not exist" (bash-check-file src)))
      (bash-compile-file src)
      (should-not (bash-check-file src))
      (with-temp-file out (insert-file-contents out) (goto-char (point-max)) (insert "# edit\n"))
      (should (string-match-p "^-# edit$" (bash-check-file src)))
      ;; --check writes nothing and reports through the exit status.
      (let ((r (bash-test--emacs "-f" "bash-batch-compile" "--check" src)))
        (should (eql (car r) 1))
        (should (string-match-p "STALE" (cdr r))))
      (should (string-match-p "# edit" (with-temp-buffer (insert-file-contents out)
                                                         (buffer-string))))
      (bash-compile-file src)
      (should (equal (car (bash-test--emacs "-f" "bash-batch-compile" "--check" src)) 0))
      ;; A broken source fails the check too.
      (with-temp-file src (insert "(recipe r () (if))\n"))
      (should (eql (car (bash-test--emacs "-f" "bash-batch-compile" "--check" src)) 1)))))

(ert-deftest bash-test-check-unfinished-source ()
  "Truncated source fails to compile, and leaves the old output alone."
  (bash-test--with-dir dir
    (let ((src (expand-file-name "justfile.jel" dir)))
      (with-temp-file src (insert "(recipe valid () (true))\n"))
      (let ((out (bash-compile-file src)))
        (write-region "(recipe incomplete () (echo hi)\n" nil src t 'silent)
        (should (eql 1 (car (bash-test--emacs "-f" "bash-batch-compile" "--check" src))))
        (delete-file out)
        (should (eql 1 (car (bash-test--emacs "-f" "bash-batch-compile" src))))
        (should-not (file-exists-p out))))))

(ert-deftest bash-test-check-flag-after-file ()
  "--check writes nothing even when it follows the file."
  (bash-test--with-dir dir
    (let ((src (expand-file-name "test.bel" dir))
          (out (expand-file-name "test.sh" dir)))
      (with-temp-file src (insert "(echo hi)\n"))
      (with-temp-file out (insert "stale\n"))
      (should (eql 1 (car (bash-test--emacs "-f" "bash-batch-compile" src "--check"))))
      (should (equal "stale\n" (with-temp-buffer (insert-file-contents out)
                                                 (buffer-string)))))))

(ert-deftest bash-test-deterministic ()
  "Compiling is byte-stable: the check rail depends on it."
  (dolist (src (cons (expand-file-name "build.bel" bash-test--root) (bash-test--examples)))
    (should (equal (nth 2 (bash--compile-source src)) (nth 2 (bash--compile-source src))))
    (should-not (string-search bash-test--root (nth 2 (bash--compile-source src))))))

(ert-deftest bash-test-check-justfile-recipe ()
  (let ((bash-current-source "x.jel"))
    (let ((s (bash-test--j '(check-justfile :name foo))))
      (should (string-prefix-p "# Fail if this justfile is not what x.jel compiles to.\nfoo:\n" s))
      (should (string-suffix-p " --check x.jel" s))))
  (should (string-match-p "--check y\\.jel$" (bash-test--j '(check-justfile :source "y.jel"))))
  (should-error (bash-test--j '(check-justfile)) :type 'bash-compile-error))

(ert-deftest bash-test-run-buffer-source ()
  "Running a buffer tells macros its file name, as compiling it does."
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "justfile.jel"))
    (insert "(recipe r () (true))\n(check-justfile)\n")
    (let (program)
      (cl-letf (((symbol-function 'bash-run) (lambda (p _backend) (setq program p) "")))
        (save-window-excursion (bash-run-buffer)))
      (should (string-search "--check justfile.jel" program)))
    (set-buffer-modified-p nil)))

(ert-deftest bash-test-backend-macro-scope ()
  "check-justfile means nothing special outside a justfile."
  (should (equal (bash-test--c '(defun check-justfile () (true)) '(check-justfile))
                 "check-justfile() {\n  true\n}\n\ncheck-justfile")))

(ert-deftest bash-test-check-justfile-runs ()
  "The generated rail passes on a fresh justfile and fails after a hand edit."
  (skip-unless bash-test--just-p)
  (bash-test--with-dir dir
    (let ((src (expand-file-name "justfile.jel" dir))
          (process-environment
           (append (list (concat "BASH_EL=" bash-test--root)
                         (concat "EMACS=" (expand-file-name invocation-name invocation-directory)))
                   process-environment)))
      (with-temp-file src (insert "(check-justfile)\n(recipe hi () (echo hi))\n"))
      (let ((out (bash-compile-file src)))
        (bash-test--just-scripts-clean (bash-read-forms
                                        (with-temp-buffer (insert-file-contents src)
                                                          (buffer-string))))
        (cl-flet ((rail () (call-process bash-just-program nil nil nil
                                         "--justfile" out "check-justfile")))
          (should (eql (rail) 0))
          (with-temp-file out (insert-file-contents out) (goto-char (point-max))
                          (insert "\n# hand edit\n"))
          (should-not (eql (rail) 0)))))))

;;;; Whole programs

(defun bash-test--examples ()
  "Example sources."
  (directory-files (expand-file-name "examples" bash-test--root) t "\\.[bj]el\\'"))

(ert-deftest bash-test-examples-are-up-to-date ()
  "The committed outputs in examples/ match what the compiler emits now."
  (dolist (src (cons (expand-file-name "build.bel" bash-test--root) (bash-test--examples)))
    (let* ((text (with-temp-buffer (insert-file-contents src) (buffer-string)))
           (backend (bash-source-backend text src))
           (out (bash-output-file src backend)))
      (should (file-exists-p out))
      (should (equal (with-temp-buffer (insert-file-contents out) (buffer-string))
                     (bash-compile-program (bash-read-forms text)
                                           :backend backend
                                           :source (file-name-nondirectory src)))))))

(ert-deftest bash-test-shellcheck ()
  "Everything we emit passes ShellCheck."
  (skip-unless bash-test--shellcheck-p)
  (dolist (src (cons (expand-file-name "build.bel" bash-test--root) (bash-test--examples)))
    (let ((text (with-temp-buffer (insert-file-contents src) (buffer-string))))
      (pcase (bash-source-backend text src)
        ('bash (bash-test--shellcheck-clean (bash-compile-program (bash-read-forms text))))
        ('just (bash-test--just-scripts-clean (bash-read-forms text)
                                              (file-name-nondirectory src))))))
  (bash-test--shellcheck-clean
   (bash-compile-program
    '((strict)
      (defun f (a &optional (b "x") &rest more)
        (local n (length more))
        (condition-case rc (pipe (cat ($ a)) (grep ($ b)))
          (error (message "status " ($ rc))))
        (with-tempfile (tmp) (echo (@ more) (> ($ tmp))))
        (dolist (m (@ more)) (echo ($ m)))
        (dotimes (i n) (echo (aref more i)))
        (case ($ b) (("x" "y") (true)) (t (false))))
      (f "file" (glob "./*.txt"))))))

(ert-deftest bash-test-bash-3.2-compat ()
  "With the compat flag, empty arrays survive set -u on stock macOS Bash."
  (skip-unless (file-executable-p "/bin/bash"))
  (skip-unless (string-match-p "version 3\\."
                               (shell-command-to-string "/bin/bash --version")))
  (let ((bash-bash-program "/bin/bash")
        (bash-backend-bash-compat-3.2 t))
    (should (equal (bash-test--out '((strict)
                                     (defun f (&rest xs) (for (x (@ xs)) (echo ($ x))) (echo done))
                                     (f)))
                   "done\n"))))

(ert-deftest bash-test-org-babel ()
  (require 'ob-bash-el)
  (should (equal (org-babel-execute:bash-el "(echo \"Hello,\" ($ name))"
                                            '((:var . (name . "Kat"))))
                 "Hello, Kat\n"))
  (should (string-prefix-p "#!/usr/bin/env bash"
                           (org-babel-execute:bash-el "(echo hi)" '((:emit . "yes")))))
  (should (equal (org-babel-execute:bash-el "(echo hi)" '((:backend . "brainfuck")))
                 "hi\n")))

(provide 'bash-test)
;;; bash-test.el ends here
