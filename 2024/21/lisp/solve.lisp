(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defconstant +numpad+ (make-grid '("789" "456" "123" "_0A")))
(defconstant +dirpad+ (make-grid '("_^A" "<v>")))

(defun count-presses (buttons iterations memory &optional (pad +dirpad+))
  (or (gethash (list buttons iterations) memory)
      (setf (gethash (list buttons iterations) memory)
            (if (zerop iterations)
                (length buttons)
                (loop for button in buttons
                      and arm = (position-grid #\A pad) then (position-grid button pad)
                      for (dx dy) = (mapcar #'- (position-grid button pad) arm)
                      for moves-v = (loop repeat (abs dx) collect (if (< dx 0) #\^ #\v))
                      for moves-h = (loop repeat (abs dy) collect (if (< dy 0) #\< #\>))
                      sum (count-presses
                            (cond
                              ((char= #\_ (apply #'aref pad (mapcar #'+ arm (list dx 0))))
                               (append moves-h moves-v '(#\A)))
                              ((char= #\_ (apply #'aref pad (mapcar #'+ arm (list 0 dy))))
                               (append moves-v moves-h '(#\A)))
                              ((< dy 0) (append moves-h moves-v '(#\A)))
                              (t (append moves-v moves-h '(#\A))))
                            (1- iterations)
                            memory))))))

(defun complexity (code keypads-used-by-robots memory)
  (* (parse-integer code :junk-allowed t)
     (count-presses (coerce code 'list) keypads-used-by-robots memory +numpad+)))

(let ((codes (input))
      (memory (make-hash-table :test #'equal)))
  (format t "~D~&" (loop for code in codes sum (complexity code 3 memory)))
  (format t "~D~&" (loop for code in codes sum (complexity code 26 memory))))
