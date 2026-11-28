;;; ob-bash-el.el --- Org Babel support for bash.el  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Jason Stelzer
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Evaluate bash.el source blocks in Org:
;;
;;   #+begin_src bash-el :var name="world"
;;     (echo "Hello," ($ name))
;;   #+end_src
;;
;; Header arguments:
;;   :var NAME=VALUE   bound with (setq NAME VALUE) before the body
;;   :backend NAME     compile with another backend, e.g. brainfuck
;;   :emit yes         return the compiled program instead of running it
;;
;; Enable with (org-babel-do-load-languages 'org-babel-load-languages
;; '((bash-el . t))).

;;; Code:

(require 'ob)
(require 'bash)

(defvar org-babel-default-header-args:bash-el '((:results . "output"))
  "Default header arguments for bash.el blocks.")

(add-to-list 'org-src-lang-modes '("bash-el" . bash-source))

(defun org-babel-expand-body:bash-el (body params)
  "Return the compiled program for BODY under PARAMS."
  (let* ((vars (org-babel--get-vars params))
         (backend (intern (or (cdr (assq :backend params))
                              (symbol-name bash-default-backend))))
         (forms (append (mapcar (lambda (v) `(setq ,(car v) ,(format "%s" (cdr v)))) vars)
                        (bash-read-forms body))))
    (bash-compile-program forms :backend backend :source "an Org block")))

(defun org-babel-execute:bash-el (body params)
  "Compile and run the bash.el BODY with PARAMS."
  (let ((program (org-babel-expand-body:bash-el body params))
        (backend (intern (or (cdr (assq :backend params))
                             (symbol-name bash-default-backend)))))
    (if (member (cdr (assq :emit params)) '("yes" "t"))
        program
      (bash-run program backend))))

(provide 'ob-bash-el)
;;; ob-bash-el.el ends here
