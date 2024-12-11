(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:alist-hash-table alexandria:rcurry))

(defun evolve (stone)
  (if (zerop stone)
      '(1)
      (let* ((str (format nil "~A" stone))
             (mid (/ (length str) 2)))
        (if (evenp (length str))
            (mapcar #'parse-integer (list (subseq str 0 mid) (subseq str mid)))
            (list (* stone 2024))))))

(defun evolve-all (stones generations)
  (if (zerop generations)
      stones
      (loop with next-stones = (make-hash-table)
            for stone being the hash-keys of stones using (hash-value count)
            do (loop for s in (evolve stone)
                     do (incf (gethash s next-stones 0) count))
            finally (return (evolve-all next-stones (1- generations))))))

(let ((stones (alist-hash-table
                (mapcar (rcurry #'cons 1)
                        (mapcar #'parse-integer (split-space (first (input))))))))
  (format t "~D~&" (loop for count being the hash-values of (evolve-all stones 25)
                         sum count))
  (format t "~D~&" (loop for count being the hash-values of (evolve-all stones 75)
                         sum count)))
