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

(defun area-of-largest-valid-rect (file)
  (let* ((red-tiles (mapcar (lambda (xy) (complex (car xy) (cadr xy)))
                            (read-csv-int-file file)))
         (dim (+ #C(2 2) (complex-max red-tiles)))
         (board (make-empty-board dim :initial-element #\.))
         (fill-start (+ #C(1 1) (car red-tiles))))
    (labels ((draw-green-line (a b)
               ;;(let ((c (if (= 0 (realpart (step-towards a b))) #\| #\―)))
               (let ((c #\G))
                 (set-at c a board))
               (when (not (= a b))
                 (draw-green-line (+ a (step-towards a b)) b))))
      (mapc #'draw-green-line red-tiles (rotate-left red-tiles)))
    (mapc (lambda (pos) (set-at #\R pos board)) red-tiles)
    (flood-fill #\F fill-start board)
    (flet ((rect-contains-empty-points (pair)
             (destructuring-bind (a . b) pair
               (destructuring-bind (x1 x2) (sort (mapcar #'realpart (list a b)) #'<)
                 (destructuring-bind (y1 y2) (sort (mapcar #'imagpart (list a b)) #'<)
                   (loop for y from y1 to y2 do
                     (loop for x from x1 to x2 do
                       (when (eq (at (complex x y) board) #\.)
                         (return-from rect-contains-empty-points t)))))))))
      (print-board board)
      (format t "~%")
      (reduce #'max (mapcar #'area
                            (remove-if #'rect-contains-empty-points (all-pairs red-tiles)))))))

(aoc (lambda (file) (area-of-largest-rect file)) 50
     (lambda (file) (area-of-largest-valid-rect file)) 24)
