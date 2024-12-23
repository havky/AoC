(require 'uiop)

(defun input ()
  (let ((file (or (first uiop:*command-line-arguments*) #P"/dev/stdin")))
    (unless (uiop:file-exists-p file)
      (format t "Error: File \"~A\" does not exist~%" file)
      (quit))
    (uiop:read-file-lines file)))

(defun parse-input (&key pre until)
  "Collect lines from stdin and apply optional function to every line."
  (loop for line = (read-line *standard-input* nil :eof)
        until (or (string-equal line until) (eql line :eof))
        collect (if pre (funcall pre line) line)))

(defun split-sequence (seq &rest delims)
  "Split a sequence into subsequences seperated by delimiter."
  (loop for start = 0 then (1+ end)
        for end = (position-if (lambda (item) (member item delims :test #'equal))
                               seq
                               :start start)
        for subs = (subseq seq start end)
        unless (zerop (length subs)) collect subs into split
        unless end return split))

(defun split-space (seq)
  (split-sequence seq #\ ))

(defun char- (a b)
  "Get the difference in character code points."
  (- (char-code a) (char-code b)))

(defun flatten (l)
  "Flatten a list."
  (loop for x in l
        if (listp x)
          append (flatten x)
        else
          collect x))

(defmacro curry (function &rest fixed-args)
  `(lambda (&rest args)
     ,(append `(apply ,function) fixed-args `(args))))

(defun mapcar2 (function sequences)
  "Apply FUNCTION to all elements in a list of sequences.
   Return list of modified sequences as lists."
  (mapcar (lambda (l) (map 'list function l)) sequences))

(defun mapcanr (function sequences)
  "Apply FUNCTION to all elements in a list of sequences.
   Return list of all FUNCTION return values."
  (mapcan (lambda (l) (map 'list function l)) sequences))

(defun mapcan2 (function lists)
  "Apply FUNCTION to all elements in a list of lists.
   Return NCONC of FUNCTION return values."
  (mapcan (lambda (l) (mapcan function l)) lists))

(defmacro defmemo (name (&rest lambda-list) &body body)
  "Define a function with memoization at top level."
  (let ((memo (gensym))
        (arguments (mapcar (lambda (l)
                             (if (listp l) (first l) l))
                           (set-difference lambda-list '(&optional &rest &key)))))
    `(progn
       (defvar ,memo (make-hash-table :test #'equal))
       (defun ,name ,lambda-list
         (or (gethash (list ,@arguments) ,memo)
             (setf (gethash (list ,@ arguments) ,memo)
                   (progn ,@body)))))))

(defmacro push-sorted (item place predicate &key (key #'identity))
  "Like PUSH but insert ITEM at before the first element that satisfies PREDICATE."
  (unless (eql (type-of place) 'symbol)
    (error "PLACE needs to be a variable."))
  (let ((tmp-item (gensym))
        (tmp-key (gensym))
        (tmp-pred (gensym))
        (iter (gensym)))
    `(let ((,tmp-item ,item)
           (,tmp-pred ,predicate)
           (,tmp-key ,key))
       (if (or (endp ,place)
               (funcall ,predicate
                        (funcall ,tmp-key ,tmp-item)
                        (funcall ,tmp-key (first ,place))))
           (push ,tmp-item ,place)
           (loop for ,iter on ,place
                 if (or (endp (cdr ,iter))
                        (funcall ,tmp-pred
                                 (funcall ,tmp-key ,tmp-item)
                                 (funcall ,tmp-key (first (cdr ,iter)))))
                 do (push ,tmp-item (cdr ,iter))
                 and do (return ,place))))))
