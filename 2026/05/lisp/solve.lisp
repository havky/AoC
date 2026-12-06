(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun push-button-no-limit (button display)
  (cond
    ((string-equal button "[oct]") (parse-integer (format nil "~O" display)))
    ((string-equal button "[bksp]")(floor display 10))
    ((char= #\* (char button 1))(* display (parse-integer button :start 2 :junk-allowed t)))
    ((char= #\/ (char button 1))(floor display (parse-integer button :start 2 :junk-allowed t)))
    ((char= #\- (char button 2))(parse-integer (substitute (char button 4) (char button 1) (format nil "~D" display))))
    (t (+ (* display 10) (parse-integer button :start 1 :junk-allowed t)))))

(defun push-button (button display)
  (let ((new-display (push-button-no-limit button display)))
    (if (> new-display 9999) display new-display)))

(defun count-numbers (buttons &optional (depth -1) (displays '(0)) known-displays)
  (if (and displays (not (zerop depth)))
      (let* ((next-displays (remove-duplicates
                              (loop for b in buttons
                                    append (mapcar (curry #'push-button b) displays))))
             (new-displays (set-difference next-displays (append displays known-displays))))
        (count-numbers buttons (1- depth) new-displays (append displays known-displays)))
      (append displays known-displays)))

(let* ((buttons (split-space (first (parse-input)))))
  (format t "~D~&" (reduce #'+ (count-numbers buttons 3)))
  (format t "~D~&" (reduce #'+ (count-numbers buttons))))
