(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defmemo count-paths (rules start end &optional through)
  (if (eql start end)
      (if through 0 1)
      (loop for next in (rest (find start rules :key #'first))
            sum (count-paths rules next end (remove next through)))))

(let* ((rules (loop for line in (parse-input)
                    collect (loop for token in (split-sequence line #\: #\Space)
                                  collect (intern (format nil "~:@(~A~)" token) "KEYWORD")))))
  (format t "~D~&" (count-paths rules :you :out))
  (format t "~D~&" (count-paths rules :svr :out (list :fft :dac))))
