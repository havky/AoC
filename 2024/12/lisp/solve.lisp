(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:curry alexandria:rcurry alexandria:compose))

(defun same-crop-neighbors (grid x y &key diagonalsp)
  (remove-if-not (curry #'char= (first (aref grid x y)))
                 (grid-neighbors-indices grid x y :diagonalsp diagonalsp)
                 :key (compose #'first (curry #'apply #'aref grid))))

(defun garden-plot (grid start-x start-y)
  (loop with frontier = (unless (second (aref grid start-x start-y))
                          (list (list start-x start-y)))
        while frontier
        for (x y) = (pop frontier)
        for neighbors = (same-crop-neighbors grid x y)
        for v-neighbors = (remove-if-not (compose #'second (curry #'apply #'aref grid))
                                         neighbors)
        for u-neighbors = (remove-if (compose #'second (curry #'apply #'aref grid))
                                     neighbors)
        for d-neighbors = (intersection
                            (reduce (rcurry #'set-exclusive-or :test #'equal)
                                    (mapcar (curry #'apply
                                                   #'same-crop-neighbors
                                                   grid)
                                            v-neighbors)
                                    :initial-value '())
                            (remove-if-not (compose #'second (curry #'apply #'aref grid))
                                           (same-crop-neighbors grid x y :diagonalsp t))
                            :test #'equal)
        do (setf frontier (union u-neighbors frontier :test #'equal))
        do (setf (second (aref grid x y)) t)
        count t into area
        sum (- 4 (* 2 (length v-neighbors)))
        into perimeter
        sum (ecase (length v-neighbors)
              (4 -4)
              (3 (* 2 (- (length d-neighbors) 2)))
              (2 (ecase (length d-neighbors)
                   (0 -2)
                   (1 (if (some #'identity (apply #'mapcar #'= v-neighbors)) -2 0) )
                   (2 (if (some #'identity (apply #'mapcar #'= v-neighbors)) 0 2))
                   (3 2)
                   (4 4)))
              (1 (* 2 (length d-neighbors)))
              (0 4))
        into sides
        finally (return (list area perimeter sides))))

(let ((grid (make-grid (input))))
  (grid-stencil1 (rcurry #'list nil) grid)
  (format t "~{~D~^~&~}~&" (loop-grid (grid x y)
                                      for (area perimeter sides) = (garden-plot grid x y)
                                      sum (* area perimeter) into part-1
                                      sum (* area sides) into part-2
                                      finally (return (list part-1 part-2)))))
