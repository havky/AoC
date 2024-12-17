(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))

(require :asdf)
(asdf:load-system :alexandria)
(shadowing-import '(alexandria:rcurry))

(defun run (registers program)
  (loop with pc = 0
        with (a b c) = registers
        while (array-in-bounds-p program pc)
        for opcode = (elt program pc)
        for operand = (elt program (1+ pc))
        for combo = (if (<= operand 3) operand (ecase operand (4 a) (5 b) (6 c)))
        if (= opcode 5)
        collect (mod combo 8)
        else
        do (ecase opcode
             (0 (setf a (truncate a (expt 2 combo))))
             (1 (setf b (logxor b operand)))
             (2 (setf b (mod combo 8)))
             (3 (unless (zerop a) (setf pc (- operand 2))))
             (4 (setf b (logxor b c)))
             (6 (setf b (truncate a (expt 2 combo))))
             (7 (setf c (truncate a (expt 2 combo)))))
        do (incf pc 2)))

(defun self-output (registers program digit)
  (if (< digit 0)
      (first registers)
      (loop for a from (first registers) by (expt 8 digit)
            repeat 8
            for output = (run (cons a (rest registers)) program)
            if (= (elt program digit) (elt output digit))
            do (let ((result (self-output (cons a (rest registers)) program (1- digit))))
                 (when result (return result))))))

(let* ((input (input))
       (registers (mapcar (rcurry #'parse-integer :start 12) (subseq input 0 3)))
       (program (map 'vector #'parse-integer (rest (split-sequence (fifth input) #\, #\Space)))))
  (format t "~{~A~^,~}~&" (run registers program))
  (format t "~D~&" (self-output (cons (expt 8 (1- (length program))) (rest registers))
                                program
                                (1- (length program)))))
