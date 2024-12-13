(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :cl-ppcre)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:curry alexandria:rcurry alexandria:non-negative-integer-p))

(defun parse-machine (machine)
  (mapcar2 #'parse-integer
           (mapcar (curry #'cl-ppcre:all-matches-as-strings "[0-9]+") machine)))

(defun determinant (matrix)
  (destructuring-bind ((a c) (b d)) matrix
    (- (* a d) (* b c))))

(defun solve (machine &optional offset)
  "Solve (a1 a2)x = b + offset with x in N^2 where (a1 a2 b) = machine"
  (destructuring-bind (a1 a2 b) machine
    (when offset
      (setf b (mapcar (curry #'+ offset) b)))
    (let ((solution (list (/ (determinant (list b a2)) (determinant (list a1 a2)))
                          (/ (determinant (list a1 b)) (determinant (list a1 a2))))))
      (if (every #'non-negative-integer-p solution)
          (reduce #'+ (mapcar #'* solution '(3 1)))
          0))))

(let ((machines (mapcar #'parse-machine (split-sequence (input) "")))
      (offset 10000000000000))
  (format t "~D~&" (reduce #'+ (mapcar #'solve machines)))
  (format t "~D~&" (reduce #'+ (mapcar (rcurry #'solve offset) machines))))
