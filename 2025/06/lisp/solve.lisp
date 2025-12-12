(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(let* ((input (parse-input))
       (operators (loop for operator in (split-sequence (first (last input)) #\Space)
                        collect (ecase (char operator 0) (#\* #'*) (#\+ #'+)))))
  (format t "~D~&" (loop with input-numbers = (loop for line in (butlast input)
                                                    collect (mapcar #'parse-integer (split-sequence line #\Space)))
                         for operator in operators
                         for operands in (apply #'mapcar #'list input-numbers)
                         sum (apply operator operands)))
  (format t "~D~&" (loop with input-numbers = (loop with columns = (apply #'map 'list #'list (butlast input))
                                                    for col in columns
                                                    collect (parse-integer (coerce col 'string) :junk-allowed t))
                         for operator in operators
                         for operands in (split-sequence input-numbers nil)
                         sum (apply operator operands))))
