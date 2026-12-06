(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(let* ((input (parse-input :pre #'parse-integer))
       (counts (loop for i in (remove-duplicates input)
                     collect (cons i (count i input)))))
  (format t "~D~&" (reduce #'* (subseq (sort counts #'> :key #'cdr) 0 3) :key #'car))
  (format t "~D~&" (reduce #'* (subseq (sort counts #'< :key #'cdr) 0 3) :key #'car)))
