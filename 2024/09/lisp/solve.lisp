(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun disc (input)
  "Convert raw input into a format that's easier to work with.
   Returns list of blocks of form (label id position size)."
  (loop for digit across input
        for size = (digit-char-p digit)
        for i from 0
        collect (list (if (evenp i) :used :free) (floor i 2) pos size)
        sum size into pos))

(defun checksum (disc)
  (loop for (label id pos size) in disc
        if (eql label :used)
        sum (* id (loop for i from pos below (+ pos size) sum i))))

(defun move-blocks (disc &key defragment)
  (loop with rev = (reverse (remove :free disc :key #'first))
        for part on disc
        for (label id pos size) = (first part)
        ;; if defragment is NIL, exit early when there are no more used blocks to the right
        while (or defragment (< pos (third (first rev))))
        ;; non-empty free block -> try to move blocks from end to here
        if (and (eql label :free) (> size 0))
        do (let ((to-move (if defragment
                              ;; get rightmost used block that fits inside this free block
                              (loop for b in rev
                                    for (l i p s) = b
                                    ;; early exit to only consider blocks to the right
                                    while (> p pos)
                                    if (and (eql l :used) (<= s size))
                                    do (return b))
                              ;; ignore defragmentation and simply move rightmost used block
                              (first rev))))
             (ignore-errors ; if to-move is NIL, destructuring-bind errors and we do nothing
               (destructuring-bind (l i p s) to-move
                 (when (> size s)
                   ;; moved block does not fully fill free space -> insert another free block
                   (push (list :free id (+ pos s) (- size s)) (cdr part)))
                 ;; replace the free block with moved block
                 (replace (first part) (list :used i pos (min s size)))
                 (if defragment
                     ;; whole block moved -> label as moved
                     (rplaca to-move :moved)
                     ;; (partial) block moved -> set size left/remove from queue
                     (when (<= (decf (car (last to-move)) size) 0)
                       (pop rev))))))
        finally (return disc)))

(let* ((input (first (input))))
  (format t "~D~&" (checksum (move-blocks (disc input) :defragment nil)))
  (format t "~D~&" (checksum (move-blocks (disc input) :defragment t))))
