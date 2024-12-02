(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun safep (levels)
  (loop with deltas = (mapcar #'- (rest levels) levels)
        with sign = (signum (first deltas))
        for d in deltas
        always (<= 1 (* d sign) 3)))

(let ((input (mapcar (lambda (line) (mapcar #'parse-integer (split-space line))) (input))))
  (format t "~D~&" (count-if #'safep input))
  (format t "~D~&" (loop for levels in input
                         count (loop for (a . rest) on levels
                                     thereis (safep (append head rest))
                                     collect a into head))))
