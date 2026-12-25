;;; bash-backend-brainfuck.el --- The reference backend, purely out of spite  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Compiles the subset of bash.el that a Turing tarpit can honestly
;; express:
;;
;;   (echo WORD...) and (echo -n WORD...)   output
;;   (setq VAR WORD)                         compile-time constants
;;   (dotimes (VAR N) BODY...)               a real Brainfuck loop
;;   (progn ...), (comment ...), (true), (:)
;;
;; Words may be literals, concatenations, and references to constants.
;; Everything else is refused, politely.
;;
;; Memory layout: cell 0 is scratch for multiplication, cell 1 is the
;; output cell, cells 2.. are loop counters (one per nesting level).
;; The pointer rests on cell 1 between operations, and the value of
;; cell 1 is always known at compile time: loop bodies restore it
;; before each iteration ends.

;;; Code:

(require 'bash)

(defvar bash-backend-brainfuck--out nil "Code chunks, newest first.")
(defvar bash-backend-brainfuck--cell 0 "Known value of the output cell.")
(defvar bash-backend-brainfuck--depth 0 "Current loop nesting depth.")
(defvar bash-backend-brainfuck--env nil "Alist of constant variables.")

(defun bash-backend-brainfuck--refuse (node &optional why)
  "Refuse to compile NODE, explaining WHY."
  (bash-unsupported 'brainfuck node why))

(defun bash-backend-brainfuck--emit (&rest chunks)
  "Append CHUNKS to the output."
  (dolist (c chunks) (push c bash-backend-brainfuck--out)))

(defun bash-backend-brainfuck--repeat (char n)
  "N copies of CHAR as a string."
  (make-string (max n 0) char))

(defun bash-backend-brainfuck--adjust (delta)
  "Add DELTA (mod 256) to the output cell, using the scratch cell for big jumps."
  (let* ((d (let ((m (mod delta 256))) (if (> m 128) (- m 256) m)))
         (sign (if (< d 0) ?- ?+))
         (n (abs d)))
    (if (< n 16)
        (bash-backend-brainfuck--emit (bash-backend-brainfuck--repeat sign n))
      (let* ((f (max 2 (round (sqrt n))))
             (q (/ n f))
             (r (- n (* f q))))
        (bash-backend-brainfuck--emit
         "<" (bash-backend-brainfuck--repeat ?+ f)
         "[>" (bash-backend-brainfuck--repeat sign q) "<-]>"
         (bash-backend-brainfuck--repeat sign r))))
    (setq bash-backend-brainfuck--cell (mod (+ bash-backend-brainfuck--cell delta) 256))))

(defun bash-backend-brainfuck--print (string)
  "Emit code printing STRING, encoded as UTF-8."
  (dolist (byte (string-to-list (encode-coding-string string 'utf-8 t)))
    (bash-backend-brainfuck--adjust (- byte bash-backend-brainfuck--cell))
    (bash-backend-brainfuck--emit ".")))

(defun bash-backend-brainfuck--word (word)
  "Resolve WORD to a constant string at compile time."
  (mapconcat
   (lambda (part)
     (pcase part
       (`(:lit ,s) s)
       (`(:var ,name ,default)
        (let ((binding (assoc name bash-backend-brainfuck--env)))
          (cond ((eq (cdr binding) :loop-counter)
                 (bash-backend-brainfuck--refuse
                  part (format "The loop variable `%s' is a number, and Brainfuck has no idea what a number is" name)))
                ;; Like ${x:-default}, a default also covers an empty value.
                ((and binding (not (and default (equal (cdr binding) "")))) (cdr binding))
                (default (bash-backend-brainfuck--word (cons :word default)))
                (t (bash-backend-brainfuck--refuse
                    part (format "`%s' is not a compile-time constant" name))))))
       (`(:sub . ,_)
        (bash-backend-brainfuck--refuse part "Brainfuck has no processes. Brainfuck has eight instructions"))
       (_ (bash-backend-brainfuck--refuse part))))
   (cdr word) ""))

(defun bash-backend-brainfuck--move (n)
  "Move the pointer N cells (negative is left)."
  (bash-backend-brainfuck--emit (bash-backend-brainfuck--repeat (if (< n 0) ?< ?>) (abs n))))

(defun bash-backend-brainfuck--stmt (node)
  "Compile NODE."
  (pcase node
    (`(:seq . ,stmts) (mapc #'bash-backend-brainfuck--stmt stmts))
    (`(:comment . ,_) nil)
    (`(:cmd ,words ,redirs)
     (when redirs
       (bash-backend-brainfuck--refuse node "There is one output and you are already looking at it"))
     (let* ((strings (mapcar #'bash-backend-brainfuck--word words))
            (cmd (car strings)))
       (pcase cmd
         ((or "true" ":") nil)
         ("echo"
          (let* ((args (cdr strings))
                 (newline (not (equal (car args) "-n"))))
            (unless newline (pop args))
            (bash-backend-brainfuck--print
             (concat (string-join args " ") (if newline "\n" "")))))
         (_ (bash-backend-brainfuck--refuse
             (intern cmd) "Brainfuck has eight instructions and none of them is that")))))
    ((and `(:assign . ,_) (guard (> bash-backend-brainfuck--depth 0)))
     (bash-backend-brainfuck--refuse
      node "The loop body is compiled once, so its variables cannot vary. Assign outside the loop"))
    (`(:assign ,name ,(and value `(:word . ,_)) ,_kind)
     (push (cons name (bash-backend-brainfuck--word value)) bash-backend-brainfuck--env))
    (`(:dotimes ,name (:num ,n) ,body)
     (unless (<= 0 n 255)
       (bash-backend-brainfuck--refuse node "Loop counts live in one byte"))
     (when (> n 0)
       (let ((counter (1+ bash-backend-brainfuck--depth))
             (entry bash-backend-brainfuck--cell))
         (bash-backend-brainfuck--move counter)
         (bash-backend-brainfuck--emit (bash-backend-brainfuck--repeat ?+ n) "[")
         (bash-backend-brainfuck--move (- counter))
         (let ((bash-backend-brainfuck--depth counter)
               (bash-backend-brainfuck--env
                (cons (cons name :loop-counter) bash-backend-brainfuck--env)))
           (bash-backend-brainfuck--stmt body))
         (bash-backend-brainfuck--adjust (- entry bash-backend-brainfuck--cell))
         (bash-backend-brainfuck--move counter)
         (bash-backend-brainfuck--emit "-]")
         (bash-backend-brainfuck--move (- counter)))))
    (`(:dotimes . ,_)
     (bash-backend-brainfuck--refuse node "Loop counts must be literal numbers"))
    (`(:pipe . ,_)
     (bash-backend-brainfuck--refuse node "Consider whether you really need pipes"))
    (`(:func . ,_)
     (bash-backend-brainfuck--refuse node "Functions are a crutch"))
    (`(:try . ,_)
     (bash-backend-brainfuck--refuse node "Brainfuck programs do not fail. They just do something else"))
    (`(:recipe . ,_)
     (bash-backend-brainfuck--refuse node "Brainfuck is not a task runner. It is barely a task"))
    (_ (bash-backend-brainfuck--refuse node))))

(defun bash-backend-brainfuck-emit (ast)
  "Compile AST to Brainfuck."
  (let ((bash-backend-brainfuck--out nil)
        (bash-backend-brainfuck--cell 0)
        (bash-backend-brainfuck--depth 0)
        (bash-backend-brainfuck--env nil))
    (bash-backend-brainfuck--emit ">")      ; step onto the output cell
    (bash-backend-brainfuck--stmt ast)
    (let ((code (apply #'concat (nreverse bash-backend-brainfuck--out)))
          (lines nil))
      (while (> (length code) 72)
        (push (substring code 0 72) lines)
        (setq code (substring code 72)))
      (push code lines)
      (concat (string-join (nreverse lines) "\n") "\n"))))

(defun bash-backend-brainfuck--sanitize (s)
  "Remove Brainfuck instructions from comment text S."
  (replace-regexp-in-string "[][+,.<>-]" "" s))

(defun bash-backend-brainfuck-program (ast &optional source)
  "Compile AST to a complete Brainfuck program generated from SOURCE."
  (concat "#!/usr/bin/env bf\n"
          ;; Comments must not contain any of the eight instructions, hence "dot".
          (format "Generated by bash dot el from %s\n"
                  (bash-backend-brainfuck--sanitize
                   (string-replace "." " dot " (or source "a buffer"))))
          "Edit the source and not this which should be obvious\n\n"
          (bash-backend-brainfuck-emit ast)))

(defun bash-brainfuck-run (code &optional input)
  "Interpret the Brainfuck CODE with INPUT and return its output as a string."
  (let* ((prog (vconcat (seq-filter (lambda (c) (memq c '(?+ ?- ?< ?> ?\[ ?\] ?. ?,)))
                                    (string-to-list code))))
         (n (length prog))
         (jumps (make-vector n 0))
         (stack nil)
         (tape (make-vector 30000 0))
         (ptr 0) (pc 0)
         (in (string-to-list (or input "")))
         (out nil))
    (dotimes (i n)
      (pcase (aref prog i)
        (?\[ (push i stack))
        (?\] (let ((j (or (pop stack) (error "Unmatched ] at %d" i))))
               (aset jumps i j)
               (aset jumps j i)))))
    (when stack (error "Unmatched [ at %d" (car stack)))
    (while (< pc n)
      (pcase (aref prog pc)
        (?+ (aset tape ptr (mod (1+ (aref tape ptr)) 256)))
        (?- (aset tape ptr (mod (1- (aref tape ptr)) 256)))
        (?> (setq ptr (1+ ptr)))
        (?< (setq ptr (1- ptr)))
        (?. (push (aref tape ptr) out))
        (?, (aset tape ptr (or (pop in) 0)))
        (?\[ (when (zerop (aref tape ptr)) (setq pc (aref jumps pc))))
        (?\] (unless (zerop (aref tape ptr)) (setq pc (aref jumps pc)))))
      (setq pc (1+ pc)))
    (decode-coding-string (apply #'unibyte-string (nreverse out)) 'utf-8)))

(bash-define-backend 'brainfuck
  :emit #'bash-backend-brainfuck-emit
  :program #'bash-backend-brainfuck-program
  :extension ".bf"
  :run #'bash-brainfuck-run)

(provide 'bash-backend-brainfuck)
;;; bash-backend-brainfuck.el ends here
