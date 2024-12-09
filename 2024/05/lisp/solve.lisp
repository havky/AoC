(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:curry alexandria:rcurry alexandria:compose))

(defun page<= (order a b)
  (not (member (list b a) order :test #'equal)))

(defun orderedp (order update)
  (loop for (a b) on update
        while b
        always (page<= order a b)))

(defun middle (update)
  (elt update (floor (length update) 2)))

(let* ((input (split-sequence (input) ""))
       (order (mapcar (compose (curry #'mapcar #'parse-integer)
                                 (rcurry #'split-sequence #\|))
                      (first input)))
       (updates (mapcar (compose (curry #'mapcar #'parse-integer)
                                   (rcurry #'split-sequence #\,))
                        (second input))))
  (format t "~D~&" (reduce #'+ (mapcar #'middle (remove-if-not (curry #'orderedp order) updates))))
  (format t "~D~&" (reduce #'+ (mapcar #'middle
                                       (mapcar (rcurry #'sort (curry #'page<= order))
                                               (remove-if (curry #'orderedp order)
                                                          updates))))))
