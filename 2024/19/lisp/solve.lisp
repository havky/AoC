(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun count-designs (patterns design memory)
  (or (gethash design memory)
      (if (equal design "")
          1
          (setf (gethash design memory)
                (loop for p in patterns
                      for l = (length p)
                      if (ignore-errors (equal p (subseq design 0 l)))
                      sum (count-designs patterns (subseq design l) memory))))))

(let* ((input (split-sequence (input) ""))
       (patterns (split-sequence (caar input) #\Space #\,))
       (designs (second input))
       (memory (make-hash-table :test #'equal))
       (counts (mapcar (lambda (d) (count-designs patterns d memory)) designs)))
  (format t "~D~&" (count-if-not #'zerop counts))
  (format t "~D~&" (reduce #'+ counts)))
