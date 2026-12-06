(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun travel-distance (program)
  (loop for (a b) on (cons 6 program)
        while b
        if (= a b)
        sum 6
        else sum (mod (- b a) 6)))

(let* ((input (map 'list (lambda (w) (position w "_oygbvr")) (first (parse-input)))))
  (format t "~D~&" (travel-distance input))
  (format t "~D~&" (travel-distance (sort input #'>))))
