(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)

(defun joltage (bank batteries)
  (if (zerop batteries) '()
      (loop with max-jolt = #\0
            with max-index = 0
            for jolt in bank
            for i from 0
            while (>= (- (length bank) i) batteries)
            if (char< max-jolt jolt)
            do (setf max-index i)
            and do (setf max-jolt jolt)
            finally (return (cons max-jolt (joltage (subseq bank (1+ max-index)) (1- batteries)))))))

(let* ((input (mapcar (alexandria:rcurry #'coerce 'list) (parse-input))))
  (format t "~D~&" (loop for bank in input
                         sum (parse-integer (coerce (joltage bank 2) 'string))))
  (format t "~D~&" (loop for bank in input
                         sum (parse-integer (coerce (joltage bank 12) 'string)))))
