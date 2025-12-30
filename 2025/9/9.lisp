(load "../aoc")
(load "board")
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
  (destructuring-bind (a . b) pair
    (flet ((x (p) (if (numberp p) (realpart p) (car p)))
           (y (p) (if (numberp p) (imagpart p) (cadr p))))
      (* (1+ (abs (- (x a) (x b))))
         (1+ (abs (- (y a) (y b))))))))

(assert (= (area (cons (list 1 11) (list 4 15))) 20))
(assert (= (area (cons #C(1 11) #C(4 15))) 20))

(defun area-of-largest-rect (file)
  (reduce #'max (mapcar #'area (all-pairs (read-csv-int-file file)))))

(defun complex-max (numbers)
  (reduce (lambda (a b)
            (complex (max (realpart a) (realpart b))
                     (max (imagpart a) (imagpart b))))
          numbers))

(defun sign (x)
  (cond ((> x 0) 1)
        ((< x 0) -1)
        (t 0)))

(defun step-towards (from to)
  (cond ((= (imagpart from) (imagpart to)) (sign (- (realpart to) (realpart from))))
        ((= (realpart from) (realpart to)) (complex 0 (sign (- (imagpart to) (imagpart from)))))
        (t (assert "Diagonal step not implemented"))))

(assert (= (step-towards 3 10) 1))
(assert (= (step-towards #C(3 5) #C(3 2)) #C(0 -1)))

(defun taxi-distance (a b)
  (step-towards a b) ;; Ensure no diagonal steps
  (abs (- a b)))

(defun expand-line-between (a b)
  (cons a (when (not (= a b)) (expand-line-between (+ a (step-towards a b)) b))))

(defun rotate-left (x)
  (append (cdr x) (list (car x))))

(defun point-strictly-inside-rect (p rect)
  (destructuring-bind (a . b) rect
    (and (< (realpart a) (realpart p) (realpart b))
         (< (imagpart a) (imagpart p) (imagpart b)))))

(defun line-passes-inside-rect (line rect)
  ;;(format t "line ~a inside rect ~a?~%" line rect)
  (let ((points (expand-line-between (car line) (cdr line))))
    (some (lambda (p) (point-strictly-inside-rect p rect)) points)))

(defun line-passes-inside-rect (line rect)
  (destructuring-bind (top-left . bottom-right) rect
    (let ((left (realpart top-left))
          (right (realpart bottom-right))
          (top (imagpart top-left))
          (bottom (imagpart bottom-right)))
      (destructuring-bind (a . b) line
        (let ((x1 (realpart a))
              (y1 (imagpart a))
              (x2 (realpart b))
              (y2 (imagpart b)))
          (let ((passes
                  (if (= y1 y2)
                      (and (< top y1 bottom)
                           (< (min x1 x2) right)
                           (< left (max x1 x2)))
                      (and (< left x1 bottom)
                           (< (min y1 y2) bottom)
                           (< top (max y1 y2))))))
            passes))))))

(defun normalize-rect (unnormal-rect)
  (destructuring-bind (a . b) unnormal-rect
    (let* ((corners (list a b)))
      (destructuring-bind (xs ys)
          (mapcar (lambda (f) (mapcar f corners)) (list #'realpart #'imagpart))
        (cons (complex (apply #'min xs) (apply #'min ys))
              (complex (apply #'max xs) (apply #'max ys)))))))

(defun area-of-largest-valid-rect (file)
  (let* ((red-corners (mapcar (lambda (xy) (complex (car xy) (cadr xy)))
                              (read-csv-int-file file)))
         (green-lines (mapcar #'cons (cons (car (last red-corners)) red-corners) red-corners))
         (all-rects (mapcar #'normalize-rect (all-pairs red-corners))))
    (flet ((contains-only-red-and-green (rect)
             (notany (lambda (line) (line-passes-inside-rect line rect)) green-lines)))
      (let ((valid-rects (remove-if-not #'contains-only-red-and-green all-rects)))
        (mapc (lambda (x)
                (format t "~a: ~a~%" (area x) x))
              valid-rects)
        (reduce #'max (mapcar #'area valid-rects))))))

(aoc (lambda (file) (area-of-largest-rect file)) 50
     (lambda (file) (area-of-largest-valid-rect file)) 24)
