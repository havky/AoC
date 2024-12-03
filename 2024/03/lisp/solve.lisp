(load (merge-pathnames "../../../common/lisp/util.lisp" *load-truename*))
(require :asdf)
(asdf:load-system :cl-ppcre)

(defun mul (memory)
  (let ((sum 0))
    (cl-ppcre:do-register-groups ((#'parse-integer a) (#'parse-integer b))
      ("mul\\(([0-9]+),([0-9]+)\\)" memory)
      (incf sum (* a b)))
    sum))

(defun remove-dont (line)
  (cl-ppcre:regex-replace-all "don't\\(\\).*?(do\\(\\)|$)" line ""))

(let ((input (format nil "~{~A~}" (input))))
  (format t "~D~&" (mul input))
  (format t "~D~&" (mul (remove-dont input))))
