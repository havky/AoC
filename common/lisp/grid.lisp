(defun make-grid (initial-contents)
  "Create a 2 dimensional array from sequence"
  (make-array (list (length initial-contents) (length (car initial-contents)))
              :initial-contents initial-contents))

(defmacro loop-grid (indices &body body)
  `(loop for ,(third indices) = 0 then (if (< (1+ ,(third indices))
                                              (array-dimension ,(first indices) 1))
                                           (1+ ,(third indices))
                                           0)
         for ,(second indices) = 0 then (+ ,(second indices) (if (zerop ,(third indices)) 1 0))
         until (= ,(second indices) (array-dimension ,(first indices) 0))
         ,@body))

(defun grid-neighbors-indices (grid x y &key diagonalsp)
  (loop for (dx dy) in (if diagonalsp
                         '((-1 -1) (-1 0) (-1 1) (0 -1) (0 1) (1 -1) (1 0) (1 1))
                         '((-1 0) (0 -1) (0 1) (1 0)))
        for nx = (+ x dx)
        for ny = (+ y dy)
        if (array-in-bounds-p grid nx ny)
        collect (list nx ny)))

(defun grid-neighbors (grid x y &key diagonalsp)
  (mapcar (lambda (neighbor-indices)
            (apply #'aref grid neighbor-indices))
          (grid-neighbors-indices grid x y :diagonalsp diagonalsp)))

(defun position-grid (item grid)
  "Pair of indices of item in grid."
  (loop for x from 0 below (array-dimension grid 0)
        for y = (loop for y from 0 below (array-dimension grid 1)
                      if (equal item (aref grid x y)) return y)
        if y return (list x y)))

(defun count-grid (item grid &key (test #'equal) (key #'identity))
  (loop-grid (grid x y)
    count (funcall test item (funcall key (aref grid x y)))))

(defun grid-stencil (selector kernel grid &key target-grid)
  (loop for x from 0 below (array-dimension grid 0)
        sum (loop for y from 0 below (array-dimension grid 1)
                  count (not (equal (aref grid x y)
                                    (setf (aref (if target-grid target-grid grid) x y)
                                          (apply kernel
                                                 (aref grid x y)
                                                 (funcall selector grid x y))))))))

(defun grid-stencil9 (kernel grid &key target-grid)
  (grid-stencil (lambda (grid x y)
                  (grid-neighbors grid x y :diagonalsp t))
                kernel
                grid
                :target-grid target-grid))

(defun grid-stencil5 (kernel grid &key target-grid)
  (grid-stencil (lambda (grid x y)
                  (grid-neighbors grid x y :diagonalsp nil))
                kernel
                grid
                :target-grid target-grid))

(defun grid-stencil1 (kernel grid &key target-grid)
  (grid-stencil (lambda (g x y) (declare (ignore g x y)) '())
                kernel
                grid
                :target-grid target-grid))

(defun flat-grid (grid)
  (make-array (array-total-size grid) :displaced-to grid))

(defun grid-list (grid &key line-breaks)
  (loop with flat-grid = (flat-grid grid)
        for index from 0 below (array-total-size grid)
        for line-break = nil then (and line-breaks
                                       (= 0 (mod index (array-dimension grid 1))))
        if line-break collect #\Newline
        collect (aref flat-grid index)))

(defun grid-fill (grid element positions)
  (loop for (x y) in positions
        do (setf (aref grid x y)
                 (etypecase element
                   (function (funcall element x y))
                   (t element)))))
