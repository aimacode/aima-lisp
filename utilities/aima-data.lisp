;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: utilities/aima-data.lisp

;;;; Reading the Data Sets of the aima-data Repository

;;; The data sets are files of the aima-data git submodule, at the root of
;;; the code (git submodule update --init fetches it).

(defun aima-data-file (name)
  "The pathname of the file NAME of the aima-data submodule: relative to
  the ASDF system aima when ASDF knows it, and to *aima-root* otherwise."
  (let ((relative (concatenate 'string "aima-data/" name))
        (system-relative-pathname (and (find-package "ASDF")
                                       (find-symbol "SYSTEM-RELATIVE-PATHNAME" "ASDF"))))
    (or (and system-relative-pathname
             (ignore-errors (funcall system-relative-pathname "aima" relative)))
        (merge-pathnames relative *aima-root*))))

(defun blank-string? (string)
  (every #'(lambda (c) (member c '(#\Space #\Tab #\Return))) string))

(defun split-csv-line (line)
  "The fields of a comma-separated LINE, without the surrounding blanks."
  (loop for start = 0 then (+ end 1)
        for end = (or (position #\, line :start start) (length line))
        collect (string-trim '(#\Space #\Tab #\Return) (subseq line start end))
        while (< end (length line))))

(defun read-aima-data-csv (name)
  "The rows of the CSV file NAME of aima-data, as lists of strings,
  skipping the blank lines."
  (with-open-file (stream (aima-data-file name) :direction :input)
    (loop for line = (read-line stream nil nil)
          while line
          unless (blank-string? line)
            collect (split-csv-line line))))

(defun csv-number (string)
  "The number written in STRING."
  (let ((*read-eval* nil))
    (read-from-string string)))

(defun read-aima-data-text (name)
  "The whole text of the file NAME of aima-data, as one string."
  (with-open-file (stream (aima-data-file name) :direction :input)
    (with-output-to-string (out)
      (loop for line = (read-line stream nil nil)
            while line
            do (write-line line out)))))
