(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :cl-ppcre)

(defun count-xmas (lines)
  (reduce #'+
          (mapcar (lambda (line)
                    (+ (length (cl-ppcre:all-matches-as-strings "XMAS" line))
                       (length (cl-ppcre:all-matches-as-strings "SAMX" line))))
                  lines)))

(defun transpose (lines)
  (mapcar (lambda (l) (coerce l 'string))
          (apply #'map 'list #'list lines)))

(defun diagonals (input)
  (mapcar (lambda (l) (coerce l 'string))
          (loop for line in input
                with lines = '()
                do (push (coerce line 'list) lines)
                collect (mapcar #'first lines) into diag
                do (setf lines (mapcar #'rest lines))
                finally (setf lines (remove nil lines))
                (return (append diag (loop while lines
                                           collect (mapcar #'first lines)
                                           do (setf lines
                                                    (remove nil (mapcar #'rest lines)))))))))

(let ((input (input)))
  (format t "~D~&" (+ (count-xmas input)
                      (count-xmas (transpose input))
                      (count-xmas (diagonals input))
                      (count-xmas (diagonals (mapcar #'reverse input)))))
  (format t "~D~&" (loop with grid = (make-grid input)
                         for x from 1 below (1- (array-dimension grid 0))
                         sum (loop for y from 1 below (1- (array-dimension grid 1))
                                   count (and (char= #\A (aref grid x y))
                                              (let ((a (aref grid (1- x) (1- y)))
                                                    (b (aref grid (1+ x) (1+ y))))
                                                (equal '(#\M #\S)
                                                       (sort (list a b) #'char<)))
                                              (let ((a (aref grid (1+ x) (1- y)))
                                                    (b (aref grid (1- x) (1+ y))))
                                                (equal '(#\M #\S)
                                                       (sort (list a b) #'char<))))))))
