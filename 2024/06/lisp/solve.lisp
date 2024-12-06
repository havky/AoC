(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defun next (pos dir)
  (destructuring-bind (x . y) pos
    (ecase dir
      (0 (cons (1- x) y))
      (1 (cons x (1+ y)))
      (2 (cons (1+ x) y))
      (3 (cons x (1- y))))))

(defun walk (grid start)
  (loop for dir = 0 then (mod (+ dir
                                 (loop for i from 0
                                       for (nx . ny) = (next pos (mod (+ dir i) 4))
                                       while (ignore-errors (char= #\# (aref grid nx ny)))
                                       finally (return i)))
                              4)
        for pos = start then (next pos dir)
        while (array-in-bounds-p grid (car pos) (cdr pos))
        thereis (< 0
                   (logand
                     (if (integerp (aref grid (car pos) (cdr pos)))
                         (aref grid (car pos) (cdr pos))
                         0)
                     (ash 1 dir)))
        do (setf (aref grid (car pos) (cdr pos))
                 (logior (if (integerp (aref grid (car pos) (cdr pos)))
                             (aref grid (car pos) (cdr pos))
                             0)
                         (ash 1 dir)))))

(defun reset-grid (grid)
  (grid-stencil1 (lambda (i) (if (integerp i) #\.  i)) grid))

(let* ((grid (make-grid (input)))
       (start (position-grid #\^ grid)))
  (walk grid start)
  (format t "~D~&" (count-if #'integerp (flat-grid grid)))
  (reset-grid grid)
  (format t "~D~&" (loop for x from 0 below (array-dimension grid 0)
                         sum (loop for y from 0 below (array-dimension grid 1)
                                   unless (char= (aref grid x y) #\#)
                                   do (setf (aref grid x y) #\#)
                                   and count (walk grid start)
                                   and do (reset-grid grid)
                                   and do (setf (aref grid x y) #\.)))))
