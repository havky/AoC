(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid" *load-truename*))

(defvar *size* 71)
(defvar *part1-count* 1024)

(defun shortest-path (walls count)
  (let ((grid (make-array (list *size* *size*) :initial-element nil)))
    (loop for (x y) in walls
          repeat count
          do (setf (aref grid x y) t))
    (setf (aref grid 0 0) 0)
    (loop until (integerp (aref grid (1- *size*) (1- *size*)))
          until (zerop (grid-stencil5
                         (lambda (self &rest neighbors)
                           (or self
                               (when (remove-if-not #'integerp neighbors)
                                 (1+ (reduce #'min
                                             (remove-if-not #'integerp neighbors))))))
                         grid)))
    (aref grid (1- *size*) (1- *size*))))

(let* ((walls (mapcar (lambda (line)
                        (mapcar #'parse-integer (split-sequence line #\,)))
                      (input))))
  (format t "~D~&" (shortest-path walls *part1-count*))
  (format t "~{~D~^,~}~&" (loop with min = *part1-count*
                                with max = (length walls)
                                until (= (1+ min) max)
                                for mid = (+ min (floor (- max min) 2))
                                for path = (shortest-path walls mid)
                                if path do (setf min mid)
                                else do (setf max mid)
                                finally (return (elt walls min)))))
