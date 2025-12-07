(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(require :asdf)
(asdf:load-system :cl-ppcre)

(let* ((input (loop for line in (cl-ppcre:split "," (first (parse-input)))
                    collect (mapcar #'parse-integer (cl-ppcre:split "-" line)))))
  (format t "~D~&" (loop for (begin end) in input
                         sum (loop for i from begin to end
                                   if (cl-ppcre:scan "^(.*)\\1$" (format nil "~D" i))
                                   sum i)))
  (format t "~D~&" (loop for (begin end) in input
                         sum (loop for i from begin to end
                                   if (cl-ppcre:scan "^(.*)\\1+$" (format nil "~D" i))
                                   sum i))))
