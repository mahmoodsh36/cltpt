(in-package :cltpt/babel)

(defvar *bash-interpreter*
  "bash"
  "the name of the bash interpreter to use")

(defun bash-quote (value)
  "VALUE as a single bash word. strings are single-quoted so nothing in them is expanded."
  (cond ((numberp value)
         (write-to-string value))
        ((stringp value)
         (format nil "'~A'" (cltpt/str-utils:replace-all value "'" "'\\''")))
        ;; bash arrays cannot nest, so anything else is passed as its printed text.
        (t
         (bash-quote (princ-to-string value)))))

;; overrides the generic `babel-encode' because the value rule cannot express quote escaping.
;; i should look into making the value rule able to express quote escaping if possible.
(defmethod babel-encode ((lang (eql 'bash)) value)
  (if (listp value)
      (format nil "(~{~A~^ ~})" (mapcar #'bash-quote value))
      (bash-quote value)))

(defmethod babel-lexical-wrap ((lang (eql 'bash)) code assignments)
  (format nil
          "~{~A~%~}~A"
          (loop for (name . value) in assignments
                collect (format nil "~A=~A" name (babel-encode lang value)))
          code))

(defmethod babel-eval ((lang (eql 'bash)) code)
  (babel-run-file (list *bash-interpreter*) code :type "sh"))

;; a shell block's value is its output, so RESULT-TYPE is ignored.
(defmethod babel-eval* ((lang (eql 'bash)) code assignments result-type &key &allow-other-keys)
  (babel-run-file (list *bash-interpreter*)
                  (babel-lexical-wrap lang code assignments)
                  :type "sh"))

(defvar *bash-string-rule*
  '(:pattern (cltpt/combinator:consec "'" (cltpt/combinator:all-but "'") "'")
    :get list))

(defvar *bash-list-rule*
  '(cltpt/combinator:any
    (:pattern "()" :value nil)
    (:pattern
     (cltpt/combinator:consec
      "("
      (cltpt/combinator:separated-atleast-one " " *bash-value-rule*)
      ")")
     :get list)))

(defvar *bash-value-rule*
  '(cltpt/combinator:any
    *bash-list-rule*
    *bash-string-rule*
    (cltpt/combinator:number-matcher)))

(defmethod babel-value-rule ((lang (eql 'bash)))
  '*bash-value-rule*)