(load "../aoc")
(require 'cl-ppcre)
(require 'uiop)

(defstruct machine indicators buttons jolt-buttons joltage)

(defun lsb-first-to-int (s)
  (if (= (length s) 0)
      0
      (+ (if (eq (char s 0) #\.) 0 1)
         (* 2 (lsb-first-to-int (subseq s 1))))))

(assert (= (lsb-first-to-int ".#.##") 26))

(defun bit-list-to-bitmask (bit-indices)
  (reduce #'logxor (mapcar (lambda (n) (ash 1 n)) bit-indices)))

(assert (= (bit-list-to-bitmask '(0 1 3)) 11))

(defun thousand-groups-to-big-int (numbers)
  (if (null numbers)
      0
      (progn (assert (< (car numbers) 1000))
             (+ (car numbers) (* 1000 (thousand-groups-to-big-int (cdr numbers)))))))

(assert (= 123456789 (thousand-groups-to-big-int '(789 456 123))))

(defun counter-inc-to-thousand-groups-big-int (group-indices)
  (reduce #'+ (mapcar (lambda (n) (expt 10 (* 3 n))) group-indices)))

(assert (= (counter-inc-to-thousand-groups-big-int '(1 3)) 1000001000))

(defun big-int-to-thousand-groups (big-int)
  (when (> big-int 0)
    (cons (mod big-int 1000) (big-int-to-thousand-groups (floor big-int 1000)))))

(assert (equal (big-int-to-thousand-groups 123456789) '(789 456 123)))

(defun thousand-groups-floor (number divisor)
  (reduce #'min
          (apply #'mapcar (lambda (number divisor)
                            (if (= divisor 0)
                                999
                                (floor number divisor)))
                 (mapcar #'big-int-to-thousand-groups (list number divisor)))))

(assert (= (thousand-groups-floor 1008003045 1001000) 3))

(defun thousand-groups<= (a b)
  (if (and (= a 0) (= b 0))
      t
      (let ((lower-a (mod a 1000))
            (lower-b (mod b 1000)))
        (when (<= lower-a lower-b)
          (thousand-groups<= (floor a 1000) (floor b 1000))))))

(assert (thousand-groups<= 300200100 300201100))
(assert (not (thousand-groups<= 300201100 300200100)))

(defun thousand-groups< (a b)
  (if (and (= a 0) (= b 0))
      nil
      (let ((lower-a (mod a 1000))
            (lower-b (mod b 1000)))
        (when (< lower-a lower-b)
          (thousand-groups< (floor a 1000) (floor b 1000))))))

(defun read-machine-file (file)
  (mapcar (lambda (line)
            (cl-ppcre:register-groups-bind
                (i b j)
                ("\\[(.+)\\] \\((.+)\\) \\{(.+)\\}" line)
              (let ((wiring (mapcar
                             (lambda (x) (mapcar #'parse-integer (cl-ppcre:split "," x)))
                             (cl-ppcre:split "\\) \\(" b))))
                (make-machine
                 :indicators (lsb-first-to-int i)
                 :buttons (mapcar #'bit-list-to-bitmask wiring)
                 :jolt-buttons (mapcar #'counter-inc-to-thousand-groups-big-int wiring)
                 :joltage (thousand-groups-to-big-int
                           (mapcar #'parse-integer (cl-ppcre:split "," j)))))))
          (uiop:read-file-lines file)))

(defmethod print-object ((object hash-table) stream)
  (format stream "#HASH{~{~{(~a : ~a)~}~^~%      ~}}"
          (loop for key being the hash-keys of object
                  using (hash-value value)
                collect (list key value))))

(defun print-graph (graph)
  (print-object graph t))

(defun add-edge (graph from to)
  (unless (member to (gethash from graph))
    (push to (gethash from graph))
    t))

(defun add-bidirectional-edge (graph a b)
  (notevery #'null (list (add-edge graph a b)
                         (add-edge graph b a))))

(defun shortest-distances (graph start-node)
  (let ((queue (list start-node))
        (distances (list (cons start-node 0))))
    (loop while queue
          do (let* ((current (pop queue))
                    (next-distance (1+ (cdr (assoc current distances)))))
               (dolist (neighbor (gethash current graph))
                 (unless (assoc neighbor distances)
                   (push (cons neighbor next-distance) distances)
                   (setf queue (append queue (list neighbor))))))
          finally (return distances))))

(defun build-indicator-graph (m)
  (let ((graph (make-hash-table))
        (queue (list 0)))
    (loop while queue
          do (let ((current (pop queue)))
               (dolist (neighbor (mapcar (lambda (b) (logxor current b)) (machine-buttons m)))
                 (when (add-bidirectional-edge graph current neighbor)
                   (push neighbor queue)))))
    (values graph (machine-indicators m))))

(defun build-joltage-graph (m)
  (let ((graph (make-hash-table))
        (queue (list 0)))
    (loop while queue
          do (let ((current (pop queue)))
               (dolist (neighbor (mapcar (lambda (b) (+ current b)) (machine-jolt-buttons m)))
                 (when (and (thousand-groups<= neighbor (machine-joltage m))
                            (add-edge graph current neighbor))
                   (push neighbor queue)))))
    (values graph (machine-joltage m))))

(defun fewest-indicator-button-presses (m)
  (multiple-value-bind (graph end-node) (build-indicator-graph m)
    (cdr (assoc end-node (shortest-distances graph 0)))))

(defun apply-buttons (buttons m)
  (reduce #'+ (mapcar #'* buttons (machine-jolt-buttons m))))

(defun is-solution (buttons m)
  (= (apply-buttons buttons m) (machine-joltage m)))

(compile 'is-solution)

(defun find-solutions (buttons m)
  (print (reduce #'* buttons))
  (labels ((next (candidate &optional (i 0))
             (when (< i (length buttons))
               (if (< (decf (nth i candidate)) 0)
                   (progn (setf (nth i candidate) (nth i buttons))
                          (next candidate (1+ i)))
                   candidate))))
    (let ((solutions)
          (candidate (copy-list buttons)))
      (loop while candidate do
        (when (is-solution candidate m)
          (print candidate)
          (push (copy-list candidate) solutions))
        (setf candidate (next candidate)))
      (print (length solutions))
      solutions)))

(compile 'find-solutions)

(defun fewest-joltage-button-presses (m)
  (let* ((max-buttons (print
                       (mapcar (lambda (b) (thousand-groups-floor (machine-joltage m) b))
                               (machine-jolt-buttons m))))
         (solutions (find-solutions max-buttons m)))
    (reduce #'min (mapcar (lambda (s) (reduce #'+ s)) solutions))))

(defun sum-of-fewest-button-presses (fewest-func file)
  (reduce #'+ (mapcar fewest-func (read-machine-file file))))

(aoc (lambda (file) (sum-of-fewest-button-presses #'fewest-indicator-button-presses file)) 7
     (lambda (file) (sum-of-fewest-button-presses #'fewest-joltage-button-presses file)) 33)
