(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun next-secret (secret)
  (setf secret (mod (logxor secret (* secret 64)) 16777216))
  (setf secret (mod (logxor secret (floor secret 32)) 16777216))
  (mod (logxor secret (* secret 2048)) 16777216))

(defun secrets (start steps)
  (loop repeat (1+ steps)
        for n = start then (next-secret n)
        collect n))

(let ((buyers (mapcar (lambda (line) (secrets (parse-integer line) 2000)) (input))))
  (format t "~D~&" (reduce #'+ (mapcar (lambda (secrets) (first (last secrets))) buyers)))
  (format t "~D~&" (loop with bananas = (make-hash-table :test #'equal)
                         for secrets in buyers
                         for prices = (mapcar (lambda (secret) (mod secret 10)) secrets)
                         for diffs = (mapcar #'- (rest prices) prices)
                         do (loop with seen-sequences = (make-hash-table :test #'equal)
                                  for (a b c d) on diffs
                                  for price in (nthcdr 4 prices)
                                  unless (gethash (list a b c d) seen-sequences)
                                  do (incf (gethash (list a b c d) bananas 0) price)
                                  and do (setf (gethash (list a b c d) seen-sequences) t))
                         finally (return (loop for b being the hash-value of bananas
                                               maximize b)))))
