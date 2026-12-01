;;;  -*- Mode: Lisp; Syntax: Common-Lisp -*- File: aima.asd

;;;; ASDF system for the AIMA code.  aima.lisp finds the other files from
;;;; its own location and loads them as source, so it is loaded (not
;;;; compiled) into CL-USER, and then every subsystem is loaded with
;;;; aima-load.  test-op runs the test examples of every subsystem.

(defsystem "aima"
  :description "Common Lisp code for Artificial Intelligence: A Modern Approach"
  :author "Donato Meoli, Peter Norvig"
  :license "MIT"
  :components ((:static-file "aima.lisp"))
  :perform (load-op (o c)
             (let ((*package* (find-package :cl-user)))
               (load (system-relative-pathname c "aima.lisp"))
               (uiop:symbol-call :cl-user '#:aima-load 'cl-user::all)))
  :perform (test-op (o c)
             (let* ((*package* (find-package :cl-user))
                    (errors (uiop:symbol-call :cl-user '#:test
                                              'cl-user::all 'cl-user::fail)))
               (format t "~&~A failed examples~%" errors)
               (unless (eql errors 0)
                 (error "~A test examples failed" errors)))))
