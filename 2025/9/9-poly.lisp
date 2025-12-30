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

(defun make-polygon-from-points (points)
  (cons (car (last points)) points))

(defun make-rectangular-polygon (corner-pair)
  (destructuring-bind (a . b) corner-pair
    (destructuring-bind (xs ys)
        (mapcar (lambda (f) (mapcar f (list a b))) (list #'realpart #'imagpart))
      (let ((left (apply #'min xs))
            (right (apply #'max xs))
            (top (apply #'min ys))
            (bottom (apply #'max ys)))
        (make-polygon-from-points
         (list (complex left top) (complex right top)
               (complex right bottom) (complex left bottom)))))))

(defun line-polygon-cross-count (line polygon)
  (let ((count 0)
        (state (at-polygon (car line) polygon)))
    t))

(defun line-crosses-polygon (line polygon)
  nil)

(defun rectangle-area (polygon)
  (let ((xs (mapcar #'realpart polygon))
        (ys (mapcar #'imagpart polygon)))
    (reduce #'* (mapcar (lambda (s) (1+ (- (apply #'max s) (apply #'min s))))
                        (list xs ys)))))

(defun list-to-complex (list)
  (destructuring-bind (r i) list (complex r i)))

(defun area-of-largest-valid-rect (file)
  (let* ((red-corners (mapcar #'list-to-complex (read-csv-int-file file)))
         (main-polygon (make-polygon-from-points red-corners))
         (all-rects (mapcar #'make-rectangular-polygon (all-pairs red-corners))))
    (flet ((contains-only-red-and-green (rect)
             (and (notany (lambda (a b) (line-crosses-polygon (list a b) main-polygon)) rect (cdr rect))
                  (evenp (line-polygon-cross-count (list (complex -1 (imagpart (car rect))) (car rect))
                                                   main-polygon)))))
      (let ((valid-rects (remove-if-not #'contains-only-red-and-green all-rects)))
        (reduce #'max (mapcar #'rectangle-area valid-rects))))))

(aoc ;;(lambda (file) (area-of-largest-rect file)) 50
     (lambda (file) (area-of-largest-valid-rect file)) 24)
