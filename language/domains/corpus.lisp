;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: language/domains/corpus.lisp

;;;; Small Texts for Language Models, Information Retrieval and HITS

(defparameter *small-corpus*
  "It is easy to read words without spaces, because the reader knows the words
of the language. A language model gives a probability to each sequence of words.
A unigram model looks at one word at a time, a bigram model at two words, and a
trigram model at three words. With a model of the words of the language, it is
easy to find the most probable way to split a text without spaces into words."
  "A short text to train n-gram models on.")

(defparameter *unix-manual-pages*
  '(("rm - remove files or directories
rm removes each specified file. By default, it does not remove directories.
Use the recursive option to remove directories and their contents."
     "rm")
    ("cp - copy files and directories
Copy the source file to the destination, or copy many files into a directory.
A copy of a file does not remove the source file."
     "cp")
    ("mv - move or rename files
Rename the source file to the destination name, or move files to a directory."
     "mv")
    ("grep - print lines that match patterns
grep searches each file for lines that contain a match to the given patterns,
and can count the matching lines in each file."
     "grep")
    ("wc - print newline, word, and byte counts for each file
Print the number of lines, words and bytes of each file, and a total count."
     "wc"))
  "Five short Unix manual pages, as (text url), for the IR system.")

(defparameter *web-pages*
  (let ((inherit "Like most other male mammals, a man inherits an X from his mom and a Y from his dad.")
        (family "a mom and a dad"))
    `(("A" ,inherit ("D"))
      ("B" ,family ("A" "C" "D"))
      ("C" ,inherit ("A" "D"))
      ("D" ,family ())
      ("E" ,inherit ("A" "B" "C" "D" "F"))
      ("F" ,family ())))
  "Six linked pages, as (address content outlinks), for HITS.")
