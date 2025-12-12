(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(let* ((grid (make-grid (parse-input))))
  (grid-stencil1 (lambda (c) (ecase c (#\S 1) (#\. 0) (#\^ :splitter))) grid)
  (format t "~D~&" (loop-grid (grid x y)
                     for current = (aref grid x y)
                     for above = (ignore-errors (aref grid (1- x) y))
                     if (eql current :splitter)
                     do (progn
                          (ignore-errors (incf (aref grid x (1- y)) above))
                          (ignore-errors (incf (aref grid x (1+ y)) above)))
                     and count (ignore-errors (< 0 above))
                     else
                     do (ignore-errors (incf (aref grid x y) above))))
  (format t "~D~&" (loop with x = (1- (array-dimension grid 0))
                         for y from 0 below (array-dimension grid 1)
                         sum (aref grid x y))))
