(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defvar *size* 71)
(defvar *part1-count* 1024)

(defun shortest-path (walls count)
  (let ((grid (make-array (list *size* *size*) :initial-element nil)))
    (loop for (x y) in walls
          repeat count
          do (setf (aref grid x y) t))
    (loop for frontier = '((0 0))
          then (loop with new-frontier = '()
                     for (x y) in frontier
                     do (setf (aref grid x y) t)
                     do (loop for n in (grid-neighbors-indices grid x y)
                              unless (apply #'aref grid n)
                              do (pushnew n new-frontier :test #'equal))
                     finally (return new-frontier))
          for distance from 0
          while frontier
          until (member (list (1- *size*) (1- *size*)) frontier :test #'equal)
          finally (return (when frontier distance)))))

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
