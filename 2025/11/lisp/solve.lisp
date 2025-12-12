(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defmemo count-paths (rules start end)
  (if (eql start end)
      1
      (loop for next in (rest (find start rules :key #'first))
            sum (count-paths rules next end))))

(let* ((rules (loop for line in (parse-input)
                    collect (loop for token in (split-sequence line #\: #\Space)
                                  collect (intern (format nil "~:@(~A~)" token) "KEYWORD")))))
  (format t "~D~&" (count-paths rules :you :out))
  ;; path from :dac to :fft exists iff no path from :fft to :dac exists
  (format t "~D~&" (+ (* (count-paths rules :svr :dac)
                         (count-paths rules :dac :fft)
                         (count-paths rules :fft :out))
                      (* (count-paths rules :svr :fft)
                         (count-paths rules :fft :dac)
                         (count-paths rules :dac :out)))))
