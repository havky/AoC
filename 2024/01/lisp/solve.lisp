(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(let* ((input (parse-input :pre #'split-space))
       (first (sort (mapcar #'parse-integer (mapcar #'first input)) #'<))
       (second (sort (mapcar #'parse-integer (mapcar #'second input)) #'<)))
  (format t "~D~&" (reduce #'+ (mapcar #'abs (mapcar #'- first second))))
  (format t "~D~&" (reduce #'+ (mapcar (lambda (x) (* x (count x second))) first)))
  )
