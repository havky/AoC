(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defmethod push-box ((widep (eql nil)) warehouse box direction)
  "Push BOX in DIRECTION. Returns the new location of BOX."
  (let ((target (mapcar #'+ box direction)))
    (ecase (apply #'aref warehouse target)
      (#\# box)
      (#\O (if (equal (push-box widep warehouse target direction) target)
               box
               (progn (rotatef (apply #'aref warehouse box) (apply #'aref warehouse target))
                      target)))
      (#\[ (if (equal (push-box widep warehouse target direction) target)
               box
               (progn (rotatef (apply #'aref warehouse box) (apply #'aref warehouse target))
                      target)))
      (#\] (if (equal (push-box widep warehouse target direction) target)
               box
               (progn (rotatef (apply #'aref warehouse box) (apply #'aref warehouse target))
                      target)))
      (#\. (progn
             (rotatef (apply #'aref warehouse box) (apply #'aref warehouse target))
             target)))))

(defmethod push-box ((widep (eql t)) warehouse boxes direction)
  "Push BOX in DIRECTION. Returns the new location of BOX."
  (if (zerop (first direction))
      (push-box nil warehouse (if (listp (first boxes)) (first boxes) boxes) direction)
      (loop for b in (if (listp (first boxes)) boxes (list boxes))
            for target = (mapcar #'+ b direction)
            count (char= (apply #'aref warehouse target) #\#) into walls
            if (char= (apply #'aref warehouse target) #\[)
            collect target into need-move
            and collect (mapcar #'+ target '(0 1)) into need-move
            if (char= (apply #'aref warehouse target) #\])
            collect target into need-move
            and collect (mapcar #'- target '(0 1)) into need-move
            finally (return
                      (if (and (zerop walls)
                               (or (endp need-move)
                                   (not (equal (push-box widep
                                                         warehouse
                                                         (remove-duplicates need-move
                                                                            :test #'equal)
                                                         direction)
                                               (remove-duplicates need-move
                                                                  :test #'equal)))))
                        (loop for b in (if (listp (first boxes)) boxes (list boxes))
                              for target = (mapcar #'+ b direction)
                              do (rotatef (apply #'aref warehouse b)
                                          (apply #'aref warehouse target))
                              collect target into targets
                              finally (return (if (listp (first boxes))
                                                  targets
                                                  (first targets))))
                        boxes)))))

(defun gps (warehouse)
  (loop-grid (warehouse x y)
    if (or (char= (aref warehouse x y) #\O)
           (char= (aref warehouse x y) #\[))
    sum (+ (* 100 x) y)))

(let* ((input (split-sequence (input) ""))
       (warehouse (make-grid (first input)))
       (movements (mapcanr (lambda (direction)
                             (ecase direction
                               (#\^ '(-1 0)) (#\v '(1 0)) (#\< '(0 -1)) (#\> '(0 1))))
                           (second input)))
       (robot (position-grid #\@ warehouse)))
  (setf (apply #'aref warehouse robot) #\.)
  (loop for m in movements
        for r = (push-box nil warehouse robot m) then (push-box nil warehouse r m))
  (format t "~D~&" (gps warehouse))
  (setf warehouse (make-grid (first input)))
  (loop-grid (warehouse x y)
    with scaled = (make-array (mapcar #'* (array-dimensions warehouse) '(1 2))
                              :initial-element #\.)
    if (char= (aref warehouse x y) #\#)
    do (setf (aref scaled x (* 2 y)) #\#
             (aref scaled x (1+ (* 2 y))) #\#)
    else if (char= (aref warehouse x y) #\O)
    do (setf (aref scaled x (* 2 y)) #\[
             (aref scaled x (1+ (* 2 y))) #\])
    finally (setf warehouse scaled))
  (setf robot (mapcar #'* robot '(1 2)))
  (loop for m in movements
        for r = (push-box t warehouse robot m) then (push-box t warehouse r m))
  (format t "~D~&" (gps warehouse)))
