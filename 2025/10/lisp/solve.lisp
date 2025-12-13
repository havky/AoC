(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(load (merge-pathnames "../../../common/lisp/grid" *load-truename*))

(require :asdf)
(asdf:load-system :cl-ppcre)

(defun bfs (line)
  (loop with target = (parse-integer (coerce (reverse (getf line :indicator-lights)) 'string) :radix 2)
        with buttons = (loop for button in (getf line :buttons)
                             collect (reduce #'+ (mapcar (curry #'expt 2) button)))
        for toggle-count from 0
        for visited = '() then (union visited frontier)
        for frontier = '(0) then (remove-duplicates
                                   (mapcan (lambda (f)
                                             (set-difference (mapcar (curry #'logxor f) buttons) visited))
                                           frontier))
        while frontier ; precaution to prevent infinite loop in case of incorrect input; will not trigger normally
        if (position target frontier)
        do (return toggle-count)))

(defun sle (line)
  (let* ((buttons (getf line :buttons))
         (target (make-grid (mapcar #'list (getf line :joltages))))
         (weights (make-array (list (length (getf line :joltages)) (length buttons))))
         (solution (make-array (array-dimensions target))))
    (loop for button in buttons
          for y from 0
          do (loop for x in button
                   do (setf (aref weights x y) 1)))
    ; TODO least square solution to system of linear equations |weights * solution = target|
    (reduce #'+ (flat-grid solution))))

(let* ((input (loop for line in (parse-input)
                    for lights = (loop for c across (cl-ppcre:scan-to-strings "(?<=\\[)[.#]*(?=\\])" line)
                                       collect (ecase c (#\. #\0) (#\# #\1)))
                    for buttons = (loop for b in (cl-ppcre:all-matches-as-strings "(?<=\\()[0-9,]*(?=\\))" line)
                                        collect (mapcar #'parse-integer (split-sequence b #\,)))
                    for joltages = (mapcar #'parse-integer
                                           (split-sequence (cl-ppcre:scan-to-strings "(?<=\\{)[0-9,]*(?=\\})" line) #\,))
                    collect (list :indicator-lights lights
                                  :buttons buttons
                                  :joltages joltages))))
  (format t "~D~&" (reduce #'+ (mapcar #'bfs input)))
  (format t "~D~&" (reduce #'+ (mapcar #'sle input))))
