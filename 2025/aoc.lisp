(defun aoc-base (test-file &rest func-and-results)
  (loop for (f res) on func-and-results by #'cddr do
    (assert (= (funcall f test-file) res))
    (print (funcall f "input.txt"))))

(defun aoc (&rest func-and-results) (apply #'aoc-base (cons "test.txt" func-and-results)))
(defun aoc2 (&rest func-and-results) (apply #'aoc-base (cons "test2.txt" func-and-results)))
