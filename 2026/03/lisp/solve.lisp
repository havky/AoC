(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(let* ((grid (make-grid (parse-input)))
       (trees (position-grid-all #\# grid)))
  (format t "~D~&" (loop for ((ax ay) . rest) on trees
                         sum (loop for ((bx by) . rest) on rest
                                   while (= ax bx)
                                   for s = (- by ay)
                                   count (ignore-errors
                                           (and (char= #\# (aref grid (+ ax s) ay))
                                                (char= #\# (aref grid (+ bx s) by)))))))
  (format t "~D~&" (loop for ((ax ay) . rest) on trees
                         sum (loop for ((bx by) . rest) on rest
                                   for sx = (- bx ax)
                                   for sy = (- by ay)
                                   if (or (<= sy (- sx)) (> sy sx))
                                   count (ignore-errors
                                           (and (char= #\# (aref grid (+ ax (abs sy)) (- ay (* sx (signum sy)))))
                                                (char= #\# (aref grid (+ bx (abs sy)) (- by (* sx (signum sy)))))))))))
