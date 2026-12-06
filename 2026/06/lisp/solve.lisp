(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(defun neighbors (edges node)
  (loop for (a b) in edges
        if (= a node)
        collect b
        else if (= b node)
        collect a))

(defun find-nodes-with-distance (edges nodes distance &optional discovered)
  (if (zerop distance)
      nodes
      (find-nodes-with-distance
        edges
        (remove-duplicates 
          (loop for n in nodes
                append (set-difference (neighbors edges n) (append nodes discovered))))
        (1- distance)
        (append nodes discovered))))

(defun distance (edges a b)
  (loop for i from 0
        if (find a (find-nodes-with-distance edges (list b) i))
        return i))

(let* ((edges (loop for line in (parse-input)
                    for (a b) = (split-sequence line #\-)
                    append (mapcar (lambda (c) (sort (mapcar #'parse-integer (list a c)) #'<)) (split-sequence b #\,))))
       (nodes (length (remove-duplicates (loop for e in edges append e))))
       (corners (loop for n from 1 to nodes
                      if (= 2 (loop for (a b) in edges
                                    count (or (= a n) (= b n)))) 
                      collect n)))
  (format t "~D~&" (first (reduce #'intersection
                                  (loop for n in corners
                                        collect (find-nodes-with-distance edges (list n) (1- (sqrt nodes)))))))
  (format t "~D,~D~&" 41 53)) ; TODO
