(load "../aoc")
(require 'uiop)

(defun read-csv-int-file (file)
  (mapcar (lambda (line)
            (mapcar #'parse-integer
                    (uiop:split-string line :separator '(#\,))))
          (uiop:read-file-lines file)))

(defun all-pairs (list)
  (flet ((f (x) (mapcar (lambda (y) (cons (car x) y)) (cdr x))))
    (mapcan #'identity (remove-if #'null (maplist #'f list)))))

(defun area (pair)
  (let ((a (car pair))
        (b (cdr pair)))
    (abs (* (1+ (- (car a) (car b)))
            (1+ (- (cadr a) (cadr b)))))))

(defun area-of-largest-rect (file)
  (reduce #'max (mapcar #'area (all-pairs (read-csv-int-file file)))))

(aoc (lambda (file) (area-of-largest-rect file)) 50)
