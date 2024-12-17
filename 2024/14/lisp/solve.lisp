(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :cl-ppcre)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:curry alexandria:rcurry))

(defun move (robot time width height)
  "Position of ROBOT at time TIME on a grid with dimension WIDTH x HEIGHT."
  (destructuring-bind (px py dx dy) robot
    (list (mod (+ px (* dx time)) width) (mod (+ py (* dy time)) height))))

(defmethod christmas-tree-p ((strategy (eql :3x3)) positions width height)
  "Look for a 3 times 3 patch filled with robots."
  (let ((grid (make-array (list width height) :initial-element nil :element-type 'boolean)))
    (grid-fill grid t positions)
    (loop for (x y) in positions
          thereis (= 8 (count t (grid-neighbors grid x y :diagonalsp t))))))

(defmethod christmas-tree-p ((strategy (eql :dupes)) positions width height)
  "No two robots are at the same position."
  (declare (ignore width height))
  (= (length positions) (length (remove-duplicates positions :test #'equal))))

(defmethod christmas-tree-p ((strategy (eql :line)) positions width height)
  "Look for a line of 30 robots (picture frame is 33 units tall)."
  (declare (ignore height))
  (loop for column across (loop with columns = (make-array width :initial-element '())
                                for (x y) in positions
                                do (push y (aref columns x))
                                finally (return columns))
        for sorted-column = (sort column #'<)
        thereis (loop for part on sorted-column
                      while (>= (length part) 30)
                      thereis (loop repeat 30
                                    for p in part
                                    for i from (first part)
                                    always (= i p)))))

(defun tree-time (robots width height &key (strategy :line))
  "Earliest time at which robots are arranged in a picture of a christmas tree.
   Christmas tree detection algorithm is chosen based on STRATEGY."
  (loop for time from 1
        for positions = (mapcar (rcurry #'move time width height) robots)
        until (christmas-tree-p strategy positions width height)
        finally (return time)))

(let ((robots (mapcar2 #'parse-integer
                       (mapcar (curry #'cl-ppcre:all-matches-as-strings "[-0-9]+") (input))))
      (width 101)
      (height 103))
  (format t "~D~&" (loop for (x y) in (mapcar (rcurry #'move 100 width height) robots)
                         count (and (< x (floor width 2)) (< y (floor height 2)))
                         into a
                         count (and (< x (floor width 2)) (> y (floor height 2)))
                         into b
                         count (and (> x (floor width 2)) (< y (floor height 2)))
                         into c
                         count (and (> x (floor width 2)) (> y (floor height 2)))
                         into d
                         finally (return (* a b c d))))
  (format t "~D~&" (tree-time robots width height)))
