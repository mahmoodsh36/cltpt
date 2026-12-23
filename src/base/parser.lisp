(in-package :cltpt/base)

;; receives a match result, returns a text object
;; if MATCH has :rule that has :type, or if MATCH has :id, that refers to a `text-object', result will be a `text-object',
;; otherwise it will be a list that may contain many instances of `text-object'
(defun handle-match (input match existing-objects text-object-types-hash)
  "recursively processes a match from the parser, creating text-objects.

the function passes the state between recursive calls by returning two values:
1. the new text-object or list of objects created at this level of the match tree.
   this value is used by the parent call to adopt new children. it is `nil' if the
   current match is purely structural and not a text-object itself.
2. the updated list of all text-objects found in the entire process so far.
   this value is the 'state' that is passed through every recursive call to ensure
   no created objects are lost."
  (let* ((main-match-rule (cltpt/combinator:match-rule match))
         (main-match-type (or (and (cltpt/base:plistp main-match-rule)
                                   (getf main-match-rule :type))
                              (cltpt/combinator:match-id match)))
         (is-new-object t)
         ;; this list will be built backwards for efficiency.
         (reversed-child-results)
         (current-objects existing-objects))
    ;; collect child objects in reverse order
    (loop for child in (cltpt/combinator:match-children match)
          do (multiple-value-bind (obj updated-objects)
                 (handle-match input
                               child
                               current-objects
                               text-object-types-hash)
               (when obj
                 ;; push the objects returned by the child
                 (if (listp obj)
                     (loop for item in obj
                           do (push item reversed-child-results))
                     (push obj reversed-child-results)))
               (setf current-objects updated-objects)))
    ;; create the final, correctly-ordered list of children with one reversal.
    (let ((child-results (nreverse reversed-child-results)))
      (if (gethash main-match-type text-object-types-hash)
          ;; this match corresponds to a text-object we need to create.
          (let* ((match-begin (cltpt/combinator:match-begin-absolute match))
                 (match-end (cltpt/combinator:match-end-absolute match))
                 (new-text-object (make-instance main-match-type))
                 (is-lexer-macro (eq main-match-type 'text-macro)))
            (if is-lexer-macro
                (let ((match-text (subseq input match-begin match-end))
                      (macro-eval-result))
                  ;; we always read macro strings in :cl-user package
                  ;; TODO: this takes it for granted that the sequence for text-macro is 1-char. perhaps it should be arbitrary.
                  ;; skip first char (`*text-macro-char*')
                  (handler-case
                      (eval
                       (let ((*package* (find-package :cl-user)))
                         (read-from-string (subseq match-text 1))))
                    (error (c)
                      (when (getf *debug* :parse)
                        (format t
                                "error while evaluating macro ~A: ~A.~%"
                                match-text
                                c))
                      (setf macro-eval-result 'broken))
                    (:no-error (result1)
                      (when (getf *debug* :parse)
                        (format t "evaluated macro ~A: ~A~%" match-text result1))
                      (setf macro-eval-result result1)
                      (if (typep result1 'text-object)
                          (setf new-text-object result1)
                          (setf new-text-object (make-instance 'text-object)))))
                  (when (equal macro-eval-result 'broken)
                    (setf new-text-object (make-instance 'text-object)))
                  (let ((opening-macro)
                        (intermediate-objects))
                    (loop for entry in current-objects
                          do (if (and (text-object-property entry :open-macro)
                                      (text-object-ends-by entry macro-eval-result))
                                 (progn
                                   (setf opening-macro entry)
                                   (return))
                                 (push entry intermediate-objects)))
                    (if opening-macro
                        (progn
                          (setf (text-object-property opening-macro :contents-region)
                                (cltpt/buffer:make-region
                                 :begin (cltpt/buffer:region-length
                                         (text-object-text-region opening-macro))
                                 :end (- match-begin
                                         (cltpt/buffer:region-begin
                                          (text-object-text-region
                                           opening-macro)))))
                          (setf (text-object-text-region opening-macro)
                                (cltpt/buffer:make-region
                                 :begin (cltpt/buffer:region-begin
                                         (text-object-text-region opening-macro))
                                 :end match-end))
                          (setf (slot-value opening-macro 'text)
                                (cltpt/buffer:region-text (text-object-text-region opening-macro)
                                             input))
                          (setf (text-object-property opening-macro :open-macro)
                                nil)
                          (loop for item in intermediate-objects
                                do (unless (text-object-parent item)
                                     (text-object-set-parent item opening-macro)
                                     (text-object-adjust-to-parent
                                      item
                                      opening-macro)))
                          (setf (text-object-children opening-macro)
                                (nreverse (text-object-children opening-macro)))
                          (setf is-new-object nil))
                        (progn
                          (setf (text-object-property new-text-object :open-macro)
                                t)
                          (setf (text-object-property new-text-object :eval-result)
                                macro-eval-result)
                          (text-object-init new-text-object input match)))))
                (progn
                  (text-object-init new-text-object input match)
                  new-text-object))
            ;; assign the correctly-ordered children to the parent.
            (setf (text-object-children new-text-object) child-results)
            (loop for item in child-results
                  do (setf (text-object-parent item) new-text-object)
                     (text-object-adjust-to-parent item new-text-object))
            (if is-new-object
                (values new-text-object (cons new-text-object current-objects))
                (values nil current-objects)))
          ;; this is a non-text-object match. return the list of children for
          ;; the ancestor to process.
          (values child-results current-objects)))))

;; TODO: this currently doesnt work incrementally with streams. it only works with fixed strings.
;; make it work with streams like the combinator. doing this might be tricky because it would make
;; backtracking costy as we would have to modify the document as we progress.
(defmethod parse (format
                  input
                  &key
                    (text-object-types (text-format-text-object-types format))
                    doc)
  "parse a string, returning a document object tree."
  (build-doc format
             input
             (cltpt/combinator:scan-steps input (rules-from-types text-object-types))
             text-object-types
             doc))

(defun rules-from-types (text-object-types)
  (remove-if-not 'identity
                 (mapcar 'text-object-rule-from-subclass text-object-types)))

(defun build-doc (format input steps text-object-types doc)
  "build the document tree from the top-level scan STEPS of INPUT, into DOC if given."
  (let ((all-objects)
        (text-object-types-hash (make-hash-table :test 'eq
                                                 :size (length text-object-types))))
    (dolist (type1 text-object-types)
      (setf (gethash type1 text-object-types-hash) t))
    (dolist (step steps)
      (let ((m (cltpt/combinator:scan-step-match step)))
        (when m
          (multiple-value-bind (top-level-result updated-objects)
              (handle-match input m all-objects text-object-types-hash)
            (declare (ignore top-level-result))
            (setf all-objects updated-objects)))))
    ;; here we build the text object forest (collection of trees) properly.
    ;; once we are done parsing with the combinator we can safely turn it into a string,
    ;; this ofcourse doesnt work incrementally.
    (let* ((str1 (coerce input 'string))
           (top-level
             (reverse
              (remove-if
               (lambda (item) (text-object-parent item))
               all-objects)))
           (doc (or doc
                    (make-instance (text-format-document-type format)
                                   :text str1))))
      (setf (text-object-text-region doc)
            (cltpt/buffer:make-region :begin 0 :end (length str1)))
      (setf (slot-value doc 'text) str1)
      (mapc
       (lambda (entry)
         (text-object-set-parent entry doc)
         (text-object-adjust-to-parent entry doc))
       top-level)
      (setf (text-object-children doc) top-level)
      ;; we need to finalize only after the top-level doc object has been set as parent
      (finalize-doc doc)
      (setf (slot-value doc 'escapes)
            (loop for step in steps
                  append (cltpt/combinator:scan-step-escapes step)))
      (setf (document-parse-steps doc) steps)
      (setf (document-parsed-text doc) str1)
      doc)))

(defun finalize-doc (doc)
  (loop for child in (text-object-children doc)
        do (finalize-doc child))
  (text-object-finalize doc))

(defun shift-scan-step (step delta)
  "a copy of STEP with its positions moved by DELTA."
  (flet ((shift-match (m)
           (cltpt/combinator/match:match-shifted-copy m delta)))
    (let ((match (cltpt/combinator:scan-step-match step)))
      (cltpt/combinator:make-scan-step
       :start (+ (cltpt/combinator:scan-step-start step) delta)
       :lo (+ (cltpt/combinator:scan-step-lo step) delta)
       :hi (+ (cltpt/combinator:scan-step-hi step) delta)
       :match (when match
                (shift-match match))
       :escapes (mapcar #'shift-match (cltpt/combinator:scan-step-escapes step))))))

(defun rescan-steps (old-steps text rules begin end new-len)
  "return the scan steps of TEXT, where [BEGIN, END) of the text OLD-STEPS were scanned from has
been replaced by NEW-LEN chars. rescans from the first step that read the edit until the scan
reaches the start of an old step that, along with every step after it, read only text after the
edit. from there the old steps are reused, shifted.
the second and third values are the bounds of the rescanned part of TEXT."
  (let* ((old (coerce old-steps 'vector))
         (n (length old))
         (delta (- new-len (- end begin)))
         ;; the last step reads EOF, so some step always reads at or after BEGIN
         (k (position-if (lambda (step) (> (cltpt/combinator:scan-step-hi step) begin)) old))
         ;; lowest position read by step j or any after it
         (min-lo (make-array (1+ n) :initial-element most-positive-fixnum))
         ;; matchers may test (zerop pos) without reading, so a step that read position 0 may
         ;; depend on the start of the text and isn't reused after an insertion there.
         (min-reusable-lo (max end 1))
         (j k))
    (loop for idx from (1- n) downto 0
          do (setf (aref min-lo idx)
                   (min (aref min-lo (1+ idx))
                        (cltpt/combinator:scan-step-lo (aref old idx)))))
    (multiple-value-bind (new-steps synced)
        (cltpt/combinator:scan-steps
         text
         rules
         :start (cltpt/combinator:scan-step-start (aref old k))
         :stop-p (lambda (pos)
                   (loop while (and (< j n)
                                    (< (+ (cltpt/combinator:scan-step-start (aref old j)) delta)
                                       pos))
                         do (incf j))
                   (and (< j n)
                        (= (+ (cltpt/combinator:scan-step-start (aref old j)) delta) pos)
                        (>= (aref min-lo j) min-reusable-lo))))
      (values
       (append (coerce (subseq old 0 k) 'list)
               new-steps
               (when synced
                 (loop for idx from j below n
                       collect (shift-scan-step (aref old idx) delta))))
       (cltpt/combinator:scan-step-start (aref old k))
       (if synced
           (+ (cltpt/combinator:scan-step-start (aref old j)) delta)
           (length text))))))

;; the tree doesnt depend on EDIT-POS, but the returned bounds do. comparing the texts isnt always
;; enough to find the edit: when a line is pasted above an identical one, the second line looks like
;; the new one.
(defun reparse (doc format text &key edit-pos)
  "parse TEXT into a new document, reusing the parse of DOC where the text is the same.
DOC and its objects are left untouched.
EDIT-POS is where TEXT was edited, if it is the result of a single insertion or deletion.
the second and third values are the begin and end of the part of TEXT that was parsed again.
neither is in the middle of a top-level match, and the matches outside that part are the same as in
DOC."
  (let ((old-text (document-parsed-text doc))
        (old-steps (document-parse-steps doc))
        (types (text-format-text-object-types format)))
    (if (null old-steps)
        (values (parse format text) 0 (length text))
        (let* ((shorter (min (length old-text) (length text)))
               (begin (min (or (mismatch old-text text) shorter)
                           (or edit-pos shorter)))
               ;; the common suffix may not overlap the common prefix
               (suffix (min (- shorter begin)
                            (- (length text)
                               (or (mismatch text old-text :from-end t) 0)))))
          ;; include a match that ends right at the edit. typing after \end{eq} may stretch its
          ;; highlighting in an editor, so it has to be redrawn even though the match is the same.
          (when edit-pos
            (setf begin (max 0 (1- begin))))
          (multiple-value-bind (steps rescan-begin rescan-end)
              (rescan-steps old-steps
                            text
                            (rules-from-types types)
                            begin
                            (- (length old-text) suffix)
                            (- (length text) suffix begin))
            (values (build-doc format text steps types nil) rescan-begin rescan-end))))))

;; ROOT must be the document. the edit in CHANGE has already been applied to its text.
;; only the combinator work is incremental, the text-object tree is rebuilt from the matches.
(defun reparse-change-in-tree (root format buffer change result-text)
  (declare (ignore buffer))
  (let* ((region (cltpt/buffer:change-region change))
         (text (text-object-text root))
         (types (text-format-text-object-types format))
         (old-steps (document-parse-steps root))
         (steps (if old-steps
                    (rescan-steps old-steps
                                  text
                                  (rules-from-types types)
                                  (cltpt/buffer:region-begin region)
                                  (cltpt/buffer:region-end region)
                                  (length result-text))
                    (cltpt/combinator:scan-steps text (rules-from-types types)))))
    (build-doc format text steps types root)))

;; creates a callback function suitable for use with apply-scheduled-changes :on-apply.
;; the callback will reparse the affected region after each change is applied,
;; but only if the change has :reparse t in its args.
(defun make-reparse-callback (root format)
  "create an on-apply callback for apply-scheduled-changes that performs reparsing.

ROOT is the root text-object (typically a document).
FORMAT is the text-format containing the rules for reparsing.

the callback only reparses changes that have :reparse t in their args.
returns a function that can be passed as :on-apply to apply-scheduled-changes."
  (lambda (buffer change result-text)
    (if (getf (cltpt/buffer:change-args change) :reparse)
        (reparse-change-in-tree root format buffer change result-text)
        ;; the steps no longer describe the text, so the next reparse must be a full one
        (when (typep root 'document)
          (setf (document-parse-steps root) nil)))))