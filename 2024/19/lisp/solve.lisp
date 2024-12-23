(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defmemo count-designs (patterns design)
  (if (equal design "")
      1
      (loop for p in patterns
            for l = (length p)
            if (ignore-errors (equal p (subseq design 0 l)))
            sum (count-designs patterns (subseq design l)))))

(let* ((input (split-sequence (input) ""))
       (patterns (split-sequence (caar input) #\Space #\,))
       (designs (second input))
       (counts (mapcar (lambda (d) (count-designs patterns d)) designs)))
  (format t "~D~&" (count-if-not #'zerop counts))
  (format t "~D~&" (reduce #'+ counts)))
