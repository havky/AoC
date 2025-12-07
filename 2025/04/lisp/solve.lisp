(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(let* ((grid (make-grid (parse-input))))
  (format t "~D~&" (loop-grid (grid x y)
                     count (and (char= #\@ (aref grid x y))
                                (< (count #\@ (grid-neighbors grid x y :diagonalsp t)) 4))))
  (format t "~D~&" (loop for new = (make-array (array-dimensions grid))
                         and old = grid then new
                         for removed = (grid-stencil9 (lambda (self &rest neighbors)
                                                        (if (and (char= #\@ self)
                                                                 (< (count #\@ neighbors) 4))
                                                            #\x
                                                            self))
                                                      old
                                                      :target-grid new)
                         until (zerop removed)
                         sum removed)))
