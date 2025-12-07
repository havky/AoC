(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :cl-ppcre)

(defun merge-ranges (ranges)
  (if (< (length ranges) 2)
      ranges
      (destructuring-bind ((begin1 end1) (begin2 end2) . rest) ranges
        (if (<= begin2 end1)
            (merge-ranges (cons (list begin1 (max end1 end2)) rest))
            (cons (list begin1 end1) (merge-ranges (cons (list begin2 end2) rest)))))))

(let* ((ranges (loop for line in (parse-input :until "")
                     collect (mapcar #'parse-integer (cl-ppcre:split "-" line))))
       (values (parse-input :pre #'parse-integer)))
  (format t "~D~&" (loop for i in values
                         count (loop for (begin end) in ranges
                                     thereis (<= begin i end))))
  (format t "~D~&" (loop for (begin end) in (merge-ranges (sort ranges #'< :key #'first))
                         sum (1+ (- end begin)))))
