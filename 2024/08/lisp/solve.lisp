(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:if-let alexandria:rcurry alexandria:curry))

(defun antenna-antinodes (grid a b &key part2)
  "Returns list of antinodes created by 2 given antennas."
  (if part2
      (let* ((delta (mapcar #'- b a))
             (ndelta (mapcar (rcurry #'/ (apply #'gcd delta)) delta)))
        (loop for op in (list #'- #'+)
              nconc (loop for anti = a then (mapcar op anti ndelta)
                          while (apply #'array-in-bounds-p grid anti)
                          collect anti)))
      (let ((delta (mapcar #'- b a)))
        (remove-if-not (curry #'apply #'array-in-bounds-p grid)
                       (list (mapcar #'+ b delta) (mapcar #'- a delta))))))

(defun antinodes (grid antennas &key part2)
  "Returns unique list of all antinodes created by all antennas."
  (remove-duplicates
    (loop for locations in antennas
          nconc (loop for (a . rest) on locations
                      nconc (loop for b in rest
                                  nconc (antenna-antinodes grid a b :part2 part2))))
    :test #'equal))

(defun antennas (grid)
  "Returns list of all antennas grouped by frequency."
  (loop with antennas = '()
        for x from 0 below (array-dimension grid 0)
        do (loop for y from 0 below (array-dimension grid 1)
                 for a = (aref grid x y)
                 unless (char= a #\.)
                 do (if-let ((assoc (assoc a antennas :test #'char=)))
                      (push (list x y) (cdr assoc))
                      (push (cons a (list (list x y))) antennas)))
        finally (return (mapcar #'rest antennas))))

(let* ((grid (make-grid (input)))
       (antennas (antennas grid)))
  (format t "~D~&" (length (antinodes grid antennas :part2 nil)))
  (format t "~D~&" (length (antinodes grid antennas :part2 t))))
