(in-package :cltpt/babel)

(defvar *python-interpreter*
  "python"
  "the name of the python interpreter to use")

(defvar *python-main-func-name*
  "cltpt_babel"
  "the name of the python function to use where the main code from babel gets placed.")

(defun python-run-source (source)
  ;; -u so output reaches us as it is printed instead of when python's buffer fills.
  (babel-run-file (list *python-interpreter* "-u") source))

(defun python-wrap-source (code result-type)
  (format nil
          "def ~A():~%~A~%~%~A"
          *python-main-func-name*
          (cltpt/str-utils:ensure-min-indent code 4)
          (if (eq result-type :value)
              (format nil "print(repr(~A()), end=\"\")" *python-main-func-name*)
              (format nil "~A()" *python-main-func-name*))))

(defmethod babel-lexical-wrap ((lang (eql 'python)) code assignments)
  (reduce (lambda (assignment acc-code)
            (destructuring-bind (name . value) assignment
              (format nil "~A = ~A~%~A"
                      name
                      (babel-encode lang value)
                      acc-code)))
          assignments
          :from-end t
          :initial-value code))

(defmethod babel-eval ((lang (eql 'python)) code)
  (python-run-source (python-wrap-source code :output)))

(defmethod babel-eval* ((lang (eql 'python)) code assignments result-type &key &allow-other-keys)
  (python-run-source
   (python-wrap-source (babel-lexical-wrap lang code assignments) result-type)))