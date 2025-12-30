(require 'uiop)

(defstruct sparse-board initial-element width height positions)

(defun make-empty-board (dim &key initial-element)
  (make-sparse-board :initial-element initial-element
                     :width (realpart dim)
                     :height (imagpart dim)
                     :positions (make-hash-table)))

(defun board-width (b) (sparse-board-width b))
(defun board-height (b) (sparse-board-height b))
(defun board-dimensions (b) (complex (board-width b) (board-height b)))

(defun inside-board-dim (pos dim)
  (and (>= (realpart pos) 0) (< (realpart pos) (realpart dim))
       (>= (imagpart pos) 0) (< (imagpart pos) (imagpart dim))))

(defun inside-board (pos b) (inside-board-dim pos (board-dimensions b)))

(defun at (pos b)
  (when (inside-board pos b)
    (or (gethash pos (sparse-board-positions b)) (sparse-board-initial-element b))))

(defun set-at (c pos b)
  (setf (gethash pos (sparse-board-positions b)) c))

(defun for-each-pos-on-board (f b)
  (loop for y from 0 to (1- (board-height b)) do
    (loop for x from 0 to (1- (board-width b)) do
      (let ((pos (complex x y)))
        (funcall f pos (at pos b))))))

(defun print-board (b)
  (flet ((print-char (pos c)
           (when (zerop (realpart pos)) (terpri))
           (princ (if (eq c #\.) #\· c))))
    (for-each-pos-on-board #'print-char b)))

(defun find-on-board (pred b)
  (let* ((result)
         (store-if-match (lambda (pos c) (when (funcall pred c) (push pos result)))))
    (for-each-pos-on-board store-if-match b)
    result))

(defun find-eq (c b)
  (find-on-board (lambda (x) (eq x c)) b))

(defun find-not-eq (c b)
  (find-on-board (lambda (x) (not (eq x c))) b))

(defparameter *north-east-south-west* '(#C(0 -1) 1 #C(0 1) -1))

(defun step-char (step)
  (char "^>v<" (position step *north-east-south-west*)))

(defun remove-if-not-inside-dim (dim pos-list)
  (remove-if-not (lambda (pos) (inside-board-dim pos dim)) pos-list))

(defun add-offset-inside-dim (center-pos dim pos-list)
  (remove-if-not-inside-dim dim (mapcar (lambda (d) (+ center-pos d)) pos-list)))

(defun neighbor-positions (center-pos dim)
  (add-offset-inside-dim center-pos dim *north-east-south-west*))

(defun neighbors-neighbor-positions (center-pos dim)
  (add-offset-inside-dim center-pos dim
                         '(#C(0 -2) #C(1 -1) 2 #C(1 1) #C(0 2) #C(-1 1) -2 #C(-1 -1))))

(defun empty-neighbors (pos b)
  (flet ((is-empty (pos) (case (at pos b) ((nil #\. #\E) t))))
    (remove-if-not #'is-empty (neighbor-positions pos (board-dimensions b)))))

(defun turn-right (dir)
  (nth (mod (1+ (position dir *north-east-south-west*)) 4) *north-east-south-west*))

(defun turn-left (dir)
  (nth (mod (1- (position dir *north-east-south-west*)) 4) *north-east-south-west*))

(defun flood-fill (fill-c pos b)
  (let ((replace-c (at pos b)))
    (set-at fill-c pos b)
    (mapc (lambda (pos)
            (when (eq (at pos b) replace-c)
              (flood-fill fill-c pos b)))
          (neighbor-positions pos (board-dimensions b)))))
