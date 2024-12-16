(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid.lisp" *load-truename*))

(defun shortest-path (map start end)
  "Find the shortest path through 3D MAP from START to END.
   MAP has two levels.
   The first level only allows movement in y-direction.
   The second level only allows movement in x-direction.
   The distance between the two levels is 1000.
   At the end, every element in MAP along all shortest paths has the form
   (DISTANCE PREDECESSORS)."
  (loop with queue = (list (list 0 start '(0 1) nil))
        for (distance pos delta prev) = (pop queue)
        for level = (if (zerop (first delta)) 0 1)
        ;; Setup correct format at first visit
        unless (listp (apply #'aref map level pos))
        do (setf (apply #'aref map level pos) (list distance '()))
        ;; Skip if this path is worse than the current one
        unless (> distance (first (apply #'aref map level pos)))
        ;; Add to predecessors
        do (pushnew prev (second (apply #'aref map level pos)) :test #'equal)
        ;; Move ones step forward?
        and do (let* ((next-pos (mapcar #'+ pos delta))
                      (next-elem (apply #'aref map level next-pos)))
                 (when (and (or (characterp next-elem) (<= (1+ distance) (first next-elem)))
                            ;; Don't run into a wall
                            (not (equal next-elem #\#)))
                   (push-sorted (list (1+ distance) next-pos delta (cons level pos))
                                queue
                                #'<
                                :key #'first)))
        ;; Turn (move one level up or down)?
        and do (let* ((next-level (- 1 level))
                      (next-elem (apply #'aref map next-level pos))
                      (turn-left (reverse delta))
                      (turn-right (mapcar #'* '(-1 -1) turn-left)))
                 (when (or (characterp next-elem) (<= (+ 1000 distance) (first next-elem)))
                   ;; Ignore turns blocked by a wall
                   (unless (equal (apply #'aref map next-level (mapcar #'+ pos turn-left)) #\#)
                     (push-sorted (list (+ 1000 distance) pos turn-left (cons level pos))
                                  queue
                                  #'<
                                  :key #'first))
                   ;; Ignore turns blocked by a wall
                   (unless (equal (apply #'aref map next-level (mapcar #'+ pos turn-right)) #\#)
                     (push-sorted (list (+ 1000 distance) pos turn-right (cons level pos))
                                  queue
                                  #'<
                                  :key #'first))))
        until (equal pos end)
        finally (return (values distance))))

(let* ((map2d (make-grid (input)))
       (map (loop-grid (map2d x y)
              with map = (make-array (cons 2 (array-dimensions map2d)))
              do (setf (aref map 0 x y) (aref map2d x y))
              do (setf (aref map 1 x y) (aref map2d x y))
              finally (return map)))
       (start (position-grid #\S map2d))
       (end (position-grid #\E map2d)))
  (setf (apply #'aref map 0 start) #\.)
  (setf (apply #'aref map 1 start) #\.)
  (setf (apply #'aref map 0 end) #\.)
  (setf (apply #'aref map 1 end) #\.)
  (format t "~D~&" (shortest-path map start end))
  (loop for pos = (list (cons 0 end) (cons 1 end))
        then (remove-duplicates
               (remove nil (mapcan (lambda (p)
                                     (when (listp (apply #'aref map p))
                                       (second (apply #'aref map p))))
                                   pos))
               :test #'equal)
        while (first pos)
        do (loop for (nil x y) in pos
                 do (setf (aref map2d x y) #\O)))
  (format t "~D~&" (count-grid #\O map2d)))
