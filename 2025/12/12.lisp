(load "../aoc")
(require 'cl-ppcre)
(require 'uiop)

(defun read-present-file (file)
  (let ((presents)
        (regions)
        (current))
    (mapcar (lambda (line)
              (cl-ppcre:register-groups-bind
                  ((#'parse-integer width) (#'parse-integer height) quantities)
                  ("^(\\d+)x(\\d+): (.+)$" line)
                (push (list width height
                            (mapcar #'parse-integer
                                    (cl-ppcre:split " " quantities)))
                      regions))
              (cl-ppcre:register-groups-bind
                  (present-row) ("^(...)$" line)
                (push present-row current))
              (when (= (length current) 3)
                (push current presents)
                (setf current nil)))
            (uiop:read-file-lines file))
    (values presents regions)))

(defun will-presents-fit (shapes region)
  (destructuring-bind (width height quantities) region
    (assert (= (length shapes) (length quantities)))
    (let ((presents (remove-if (lambda (x) (= (car x) 0))
                               (mapcar #'cons quantities shapes))))
      (print region)
      (print presents))
    t))

(defun num-regions-where-all-presents-fit (file)
  (multiple-value-bind (presents regions) (read-present-file file)
    (length (remove-if #'null (mapcar (lambda (r) (will-presents-fit presents r))
                                      regions)))))

(aoc (lambda (file) (num-regions-where-all-presents-fit file)) 2)
