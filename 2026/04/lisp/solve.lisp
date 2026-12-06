(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(require :asdf)
(asdf:load-system :cl-ppcre)

(defun match? (barcode instructions)
  (cl-ppcre:scan (uiop:strcat "^" barcode) (format nil "~v@{~A~:*~}" (length barcode) instructions)))

(defun colors (barcode)
  (or (remove-duplicates (coerce (remove #\. barcode) 'list)) '(#\r)))

(defmemo permutations (colors length)
  (if (= 1 length)
      (mapcar #'string colors)
      (loop for c in (mapcar #'string colors)
            append (mapcar (curry #'uiop:strcat c) (permutations colors (1- length))))))

(defun bfs (barcode)
  (loop with colors = (colors barcode)
        for i from 1 to (length barcode)
        for match = (loop for p in (permutations colors i)
                           if (match? barcode p)
                           return p)
        if match return match))

(let* ((barcodes (parse-input :pre (curry #'substitute #\. #\?))))
  (format t "~D~&" (reduce #'+ (mapcar #'length (mapcar #'bfs barcodes))))
  (format t "~D~&" nil))
