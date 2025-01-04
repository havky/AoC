(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(let* ((input (split-sequence (input) ""))
       (keys (mapcar (lambda (key)
                        (mapcar (curry #'count #\#)
                                (apply #'map 'list #'list (butlast key))))
                      (remove "#####" input :test #'equal :key #'first)))
       (locks (mapcar (lambda (lock)
                        (mapcar (curry #'count #\#)
                                (apply #'map 'list #'list (rest lock))))
                      (remove "....." input :test #'equal :key #'first))))
  (format t "~D~&" (loop for key in keys
                         sum (loop for lock in locks
                                   count (every (curry #'>= 5) (mapcar #'+ key lock)))))
  (format t "~D~&" nil))
