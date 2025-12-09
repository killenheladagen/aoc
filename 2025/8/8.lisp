(load "../aoc")
(require 'uiop)

(defun read-csv-int-file (file)
  (mapcar (lambda (line)
            (mapcar #'parse-integer
                    (uiop:split-string line :separator '(#\,))))
          (uiop:read-file-lines file)))

(defun ² (x) (* x x))

(defun distance² (a b) (reduce #'+ (mapcar #'² (mapcar #'- a b))))

(defun all-pairs (list)
  (flet ((f (x) (mapcar (lambda (y) (cons (car x) y)) (cdr x))))
    (mapcan #'identity (remove-if #'null (maplist #'f list)))))

(defun all-distances (list)
  (mapcar (lambda (x) (cons (distance² (car x) (cdr x)) x)) (all-pairs list)))

(defun car< (a b) (< (car a) (car b)))

(defun as-num (a)
  (+ (* 10000000000 (car a)) (* 100000 (cadr a)) (caddr a)))

(defun merge-circuits (item list)
  (let ((did-change))
    (flet ((extend-item-and-purge (x)
             (if (intersection item x)
                 (progn (setf did-change t)
                        (setf item (union item x))
                        nil)
                 x)))
      (let ((purged-list (mapcar #'extend-item-and-purge list)))
        (values (remove-if #'null (cons item purged-list)) did-change)))))

(defun form-circuits (n circuits closest)
  (if (= 0 n)
      circuits
      (multiple-value-bind (new-circuites did-change)
          (merge-circuits (car closest) circuits)
        (form-circuits (- n (if did-change 1 0))
                       new-circuites
                       (cdr closest)))))

(defun form-single-circuit (target-length circuits closest)
  (let ((new-circuits (merge-circuits (car closest) circuits)))
    (if (= (length (car new-circuits)) target-length)
        (car closest)
        (form-single-circuit target-length new-circuits (cdr closest)))))

(defun product-of-closest-circuits (file)
  (let* ((num-to-find (if (string= file "test.txt") 10 1000))
         (boxes (read-csv-int-file file))
         (sorted-dists (sort (all-distances boxes) #'car<))
         (sorted-boxes (mapcar (lambda (x) (list (as-num (cadr x)) (as-num (cddr x)))) sorted-dists))
         (circuits (form-circuits num-to-find (mapcar #'list (mapcar #'as-num boxes)) sorted-boxes))
         (sizes (sort (mapcar #'length circuits) #'>)))
    (reduce #'* (subseq sizes 0 3))))

(defun product-of-x-of-last-junction-box (file)
  (let* ((boxes (read-csv-int-file file))
         (sorted-dists (sort (all-distances boxes) #'car<))
         (sorted-boxes (mapcar (lambda (x) (list (as-num (cadr x)) (as-num (cddr x)))) sorted-dists))
         (last-pair (form-single-circuit (length boxes)
                                         (mapcar #'list (mapcar #'as-num boxes)) sorted-boxes)))
    (* (floor (car last-pair) 10000000000)
       (floor (cadr last-pair) 10000000000))))

(aoc (lambda (file) (product-of-closest-circuits file)) 40
     (lambda (file) (product-of-x-of-last-junction-box file)) 25272)
