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
  "Simulate the guard's walk.
   #\#         -> obstacle
   #\.         -> free
   any integer -> part of guard's path
   Returns T if the guard gets stuck in a loop, NIL otherwise"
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
  (loop with flat-grid = (flat-grid grid)
        for i from 0 below (array-total-size grid)
        if (integerp (aref flat-grid i))
        do (setf (aref flat-grid i) #\.)))

(let* ((grid (make-grid (input)))
       (start (position-grid #\^ grid)))
  (walk grid start)
  (format t "~D~&" (count-if #'integerp (flat-grid grid)))
  (format t "~D~&" (loop with flat-grid = (flat-grid grid)
                         ;; loop over indices which lie on the guard's path
                         ;; since there is no point in placing obstacles somewhere
                         ;; the guard won't reach
                         for i in (loop for i from 0 below (array-total-size grid)
                                        if (integerp (aref flat-grid i))
                                        do (setf (aref flat-grid i) #\.)
                                        and collect i)
                         do (setf (aref flat-grid i) #\#)    ; place obstacle
                         count (walk grid start)             ; test for loop
                         do (reset-grid grid)
                         do (setf (aref flat-grid i) #\.)))) ; remove obstacle
