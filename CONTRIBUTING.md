# How to contribute to aima-lisp

1. Pick an [open issue](https://github.com/aimacode/aima-lisp/issues), or a row of the [index of algorithms](README.md#index-of-algorithms) whose Code or Tests cell is missing.
2. The pseudocode of every algorithm of the book is in [aima-pseudocode](https://github.com/aimacode/aima-pseudocode); follow it, and the style of the surrounding code (`defstructure`, generic functions with `defmethod`, the `[Fig. x.y]` references in the docstrings).
3. Fork the repository, add the code and its test examples to the `test-*.lisp` file of the subsystem, run the tests with `(asdf:test-system "aima")` (after `git submodule update --init` for the data of aima-data), and open a pull request (one change per pull request).
