(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun check-equation (with-concat-p target operands)
  (destructuring-bind (operand . rest) operands
    (if (endp rest)
        (= target operand)
        (or (when (zerop (mod target operand))
              (check-equation with-concat-p (/ target operand) rest))
            (when (> target operand)
              (check-equation with-concat-p (- target operand) rest))
            (when with-concat-p
              (let ((pow (expt 10 (length (format nil "~D" operand))))
                    (diff (- target operand)))
                (when (zerop (mod diff pow))
                  (check-equation with-concat-p (/ diff pow) rest))))))))

(defun check-equation1 (equation)
  (check-equation nil (first equation) (reverse (rest equation))))

(defun check-equation2 (equation)
  (check-equation t (first equation) (reverse (rest equation))))

(let ((input (mapcar (lambda (line) (mapcar #'parse-integer (split-sequence line #\SPACE #\:))) (input))))
  (format t "~D~&" (reduce #'+ (mapcar #'first (remove-if-not #'check-equation1 input))))
  (format t "~D~&" (reduce #'+ (mapcar #'first (remove-if-not #'check-equation2 input)))))
