(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(add-package-local-nickname :a :alexandria)

(defun page<= (order a b)
  (not (member (list b a) order :test #'equal)))

(defun orderedp (order update)
  (loop for (a b) on update
        while b
        always (page<= order a b)))

(defun middle (update)
  (elt update (floor (length update) 2)))

(let* ((input (split-sequence (input) ""))
       (order (mapcar (a:compose (a:curry #'mapcar #'parse-integer)
                                 (a:rcurry #'split-sequence #\|))
                      (first input)))
       (updates (mapcar (a:compose (a:curry #'mapcar #'parse-integer)
                                   (a:rcurry #'split-sequence #\,))
                        (second input))))
  (format t "~D~&" (reduce #'+ (mapcar #'middle (remove-if-not (a:curry #'orderedp order) updates))))
  (format t "~D~&" (reduce #'+ (mapcar #'middle
                                       (mapcar (a:rcurry #'sort (a:curry #'page<= order))
                                               (remove-if (a:curry #'orderedp order)
                                                          updates))))))
