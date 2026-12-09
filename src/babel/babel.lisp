(defpackage :cltpt/babel
  (:use :cl)
  (:export :babel-eval :babel-eval* :babel-encode :babel-decode :babel-value-rule
           :babel-lexical-wrap :babel-supported-p))

(in-package :cltpt/babel)

;; currently hardcoded until we take the proper 'registry' approach.
(defun babel-supported-p (lang)
  "whether LANG (a string) has a babel backend."
  (member lang '("python" "c" "bash") :test #'equal))

(defgeneric babel-eval (lang code))

(defun babel-run-file (command source &key type)
  "run COMMAND on a temp file holding SOURCE (e.g. (\"bash\") runs `bash <file>'). returns (stdout
stderr) as readers while the process may still be running."
  (uiop:with-temporary-file (:pathname p :type type :keep t)
    (let* ((temp-file (uiop:native-namestring p))
           (process (progn
                      (with-open-file (f temp-file :direction :output :if-exists :supersede)
                        (write-string source f))
                      (uiop:launch-program (append command (list temp-file))
                                           :output :stream
                                           :error-output :stream)))
           (stdout (cltpt/reader:make-reader (uiop:process-info-output process)))
           (stderr (cltpt/reader:make-reader (uiop:process-info-error-output process))))
      ;; its not ideal to run a thread just for cleanup
      (bt:make-thread
       (lambda ()
         (uiop:wait-process process)
         (uiop:delete-file-if-exists temp-file))
       :name "babel-cleanup-worker")
      (values stdout stderr))))

(defgeneric babel-eval* (lang code assignments result-type &key &allow-other-keys))

(defgeneric babel-lexical-wrap (lang code assignments)
  (:documentation "given CODE and variable ASSIGNMENTS, generate code in which ASSIGNMENTS (list
of variable and value conses) are lexically bound."))

(defgeneric babel-value-rule (lang)
  (:documentation "combinator rule describing LANG's values.
drives `babel-encode' through `cltpt/transform:generate'."))

(defgeneric babel-encode (lang value)
  (:documentation "given VALUE, convert it into a string readable by language LANG."))

;; this is mostly a placeholder. will need to replace it with proper escape handling and whatnot.
(defvar *python-string-rule*
  '(:pattern (cltpt/combinator:consec "'" (cltpt/combinator:all-but "'") "'")
    :get list))

(defvar *python-list-rule*
  '(cltpt/combinator:any
    (:pattern "[]" :value nil)
    (:pattern
     (cltpt/combinator:consec
      "["
      (cltpt/combinator:separated-atleast-one
       (cltpt/combinator:any ", " ",")
       *python-value-rule*)
      "]")
     :get list)))

(defvar *python-value-rule*
  '(cltpt/combinator:any
    *python-list-rule*
    *python-string-rule*
    (cltpt/combinator:number-matcher)))

(defmethod babel-value-rule ((lang (eql 'python)))
  '*python-value-rule*)

(defmethod babel-encode (lang value)
  (cltpt/transform:generate (babel-value-rule lang) value))

(defmethod babel-decode (lang text)
  "parse TEXT as a LANG value and recover the lisp value it represents (the inverse of
`babel-encode'). returns NIL if TEXT does not parse as a value."
  (let* ((reader (cltpt/reader:reader-from-string text))
         (rule (babel-value-rule lang))
         (match (car (cltpt/combinator:parse reader (list rule)))))
    (when match
      (values (cltpt/transform:decode reader match rule)))))