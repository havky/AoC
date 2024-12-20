(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defun cheats (path cheat-duration)
  (loop for (a . rest) on path
        append (loop for b in rest
                     for path-distance from 1
                     for direct-distance = (reduce #'+ (mapcar #'abs (mapcar #'- b a)))
                     if (and (< direct-distance path-distance)
                             (<= direct-distance cheat-duration))
                     collect (- path-distance direct-distance))))

(let ((path (loop with grid = (make-grid (input))
                  for pos = (position-grid #\S grid)
                  then (first (remove-if (lambda (p)
                                           (or (equal p prev)
                                               (char= (apply #'aref grid p) #\#)))
                                         (apply #'grid-neighbors-indices grid pos)))
                  and prev = pos
                  while pos
                  collect pos)))
  (format t "~D~&" (length (remove-if (lambda (d) (< d 100)) (cheats path 2))))
  (format t "~D~&" (length (remove-if (lambda (d) (< d 100)) (cheats path 20)))))
