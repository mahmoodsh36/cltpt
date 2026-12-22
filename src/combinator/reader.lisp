(defpackage :cltpt/reader
  (:use :cl)
  (:export
   :reader-char :reader-string= :reader-string-equal :is-before-eof :is-after-eof :make-reader
   :reader-buffer :reader-stream :reader-start-position :reader :reader-input-stream :stream-index
   :is-le-eof :reader-from-string :reader-buffer-fill :reader-from-input :reader-eof-reached
   :reader-fully-consume :reader-to-string :reader-ensure-fill-upto :reader-fill-available
   :reader-fast-buffer :reader-fast-buffer-length
   :reader-position :reader-position-if :reader-position-if-not :reader-line-bounds
   :*reader-fast-buffer* :*reader-fast-buffer-length*
   :*read-lo* :*read-hi*))

(in-package :cltpt/reader)

;; this module implements a "buffered" reader for streams, it allows us to work with streams
;; as sequences and somewhat like we would work with strings.

;; thread-local fast path for pre-filled readers, to avoid CLOS dispatching which would cause performance hit
(defvar *reader-fast-buffer* nil)
(defvar *reader-fast-buffer-length* 0)

;; when *read-lo* is non-nil, every read widens [*read-lo*, *read-hi*) to cover the positions read,
;; so incremental parsing can tell which edits a match depends on. a read of the EOF position counts.
(defvar *read-lo* nil)
(defvar *read-hi* 0)
(declaim (type (or null fixnum) *read-lo*)
         (type fixnum *read-hi*))

(declaim (inline note-read))
(defun note-read (lo hi)
  (declare (type fixnum lo hi))
  (let ((cur *read-lo*))
    (when cur
      (when (< lo cur)
        (setf *read-lo* lo))
      (when (> hi *read-hi*)
        (setf *read-hi* hi)))))

;; inline some functions for performance
(declaim (inline reader-char is-before-eof is-after-eof is-le-eof))

(defconstant +default-initial-size+
  (* 1024 8)
  "the starting size of the buffer.")

(defconstant +default-growth-factor+
  2.0
  "multiplier for buffer expansion. like an array-list.")

(defclass reader (sequence)
  ((stream
    :initarg :stream
    :accessor reader-stream)
   (buffer
    :initform nil
    :accessor reader-buffer)
   (start-position
    :initform nil
    :accessor reader-start-position
    :documentation "file position where reading started (for seekable streams).")
   (eof-reached
    :initform nil
    :accessor reader-eof-reached
    :documentation "t if the underlying stream has been fully consumed.")
   (growth-factor
    :initarg :growth-factor
    :initform +default-growth-factor+
    :accessor reader-growth-factor)
   ;; fast-path cache for pre-filled readers (avoids reader-ensure-fill-upto overhead)
   (fast-buffer
    :initform nil
    :accessor reader-fast-buffer
    :documentation "cached buffer array for direct access when fully loaded.")
   (fast-buffer-length
    :initform 0
    :type fixnum
    :accessor reader-fast-buffer-length
    :documentation "cached fill-pointer for fast bounds checking.")))

(defun make-reader (stream &key
                             (initial-size +default-initial-size+)
                             (growth-factor +default-growth-factor+))
  (let ((r (make-instance 'reader
                          :stream stream
                          :growth-factor growth-factor)))
    (setf (reader-buffer r)
          (make-array initial-size
                      :element-type 'character
                      :adjustable t
                      :fill-pointer 0))
    ;; capture starting position for seekable streams
    (setf (reader-start-position r)
          (ignore-errors (file-position stream)))
    r))

(defmethod reader-buffer-fill ((reader reader))
  (let ((fill (fill-pointer (reader-buffer reader))))
    (note-read fill (1+ fill))
    fill))

(defun reader-from-string (str)
  (let* ((len (length str))
         ;; use the string directly if it's already a character-typed simple-string, otherwise
         ;; copy into one
         (simple-buf (if (eq (array-element-type str) 'character)
                         str
                         (let ((s (make-string len)))
                           (replace s str)
                           s)))
         (r (make-instance 'reader :stream nil)))
    ;; for strings, we use the simple-buf directly as both the buffer and fast-buffer to avoid
    ;; copying. the buffer slot needs a fill-pointer array for API compatibility, but we only
    ;; create it lazily if something tries to modify the reader (which doesn't happen in parsing).
    ;; for now, wrap simple-buf in an adjustable array.
    (let ((buf (make-array len :element-type 'character
                               :adjustable t
                               :fill-pointer len
                               :displaced-to simple-buf)))
      (setf (reader-buffer r) buf))
    (setf (reader-eof-reached r) t)
    (setf (reader-fast-buffer r) simple-buf)
    (setf (reader-fast-buffer-length r) len)
    r))

(defun reader-from-input (input)
  "INPUT may be a stream, a string or a reader. a reader object is returned that reads INPUT."
  (cond
    ((streamp input)
     (make-reader input))
    ((stringp input)
     (reader-from-string input))
    ((typep input 'reader)
     input)
    (t (error "invalid input type ~A" (type-of input)))))

(defun reader-mark-eof (reader)
  (let* ((buf (reader-buffer reader))
         (fill (fill-pointer buf))
         ;; simple-string copy for the fast path
         (simple-buf (make-string fill)))
    (replace simple-buf buf)
    (setf (reader-eof-reached reader) t
          (reader-fast-buffer reader) simple-buf
          (reader-fast-buffer-length reader) fill)))

(defun reader-fill-available (reader)
  "block until READER's stream has more data or ends, then read whatever is available without
blocking further, so a stream can be followed as it is written. returns NIL once EOF is reached."
  (unless (reader-eof-reached reader)
    (let* ((buf (reader-buffer reader))
           (stream (reader-stream reader))
           (char (read-char stream nil :eof)))
      ;; read-char-no-hang returns NIL when nothing is available yet.
      (loop while (characterp char)
            do (vector-push-extend char buf (max 1 (array-dimension buf 0)))
               (setf char (read-char-no-hang stream nil :eof)))
      (when (eq char :eof)
        (reader-mark-eof reader))
      (not (reader-eof-reached reader)))))

(defun reader-ensure-fill-upto (reader target-pos)
  "fill the buffer up to TARGET-POS (or EOF). blocks until TARGET-POS is available.
reads all available data, not just up to target, to minimize I/O calls.
returns T if target position is available, NIL if EOF reached before target."
  (let ((buf (reader-buffer reader)))
    ;; already have enough?
    (when (< target-pos (fill-pointer buf))
      (return-from reader-ensure-fill-upto t))
    ;; EOF already reached?
    (when (reader-eof-reached reader)
      (return-from reader-ensure-fill-upto nil))
    ;; need to read more, so just read all available data
    (let ((stream (reader-stream reader)))
      (loop
        ;; ensure we have the capacity
        (let* ((current-fill (fill-pointer buf))
               (capacity (array-dimension buf 0)))
          (when (<= capacity target-pos)
            (let ((new-len (max (1+ target-pos)
                                (ceiling (* capacity (reader-growth-factor reader))))))
              (adjust-array buf new-len :element-type 'character)
              (setf capacity new-len)))
          ;; read as much as we can
          (let ((read-end capacity))
            (setf (fill-pointer buf) capacity)
            (let ((new-fill (read-sequence buf stream :start current-fill :end read-end)))
              (setf (fill-pointer buf) new-fill)
              (cond
                ;; EOF - no more data
                ((= new-fill current-fill)
                 (reader-mark-eof reader)
                 (return-from reader-ensure-fill-upto (< target-pos new-fill)))
                ;; got some data - check if we have enough
                ((< target-pos new-fill)
                 (return-from reader-ensure-fill-upto t))
                ;; need more, continue loop
                (t nil)))))))))

(defmethod reader-fully-consume ((reader reader))
  "forces the reader to fully consume the underlying stream until EOF.
blocks until the stream is fully consumed."
  (loop until (reader-eof-reached reader)
        do (reader-ensure-fill-upto reader (fill-pointer (reader-buffer reader)))))

(defun reader-to-string (reader)
  "fully consume READER and return its contents as a string."
  (reader-fully-consume reader)
  (coerce reader 'string))

(defun reader-char (reader idx)
  "read character at a specific position. returns NIL if it is beyond EOF."
  (declare (type fixnum idx))
  (note-read idx (1+ idx))
  (let ((fb *reader-fast-buffer*))
    (if fb
        ;; fast path, no CLOS access
        (when (< idx (the fixnum *reader-fast-buffer-length*))
          (schar (the simple-string fb) idx))
        ;; slow path, may need to fill from stream
        (when (reader-ensure-fill-upto reader idx)
          (aref (reader-buffer reader) idx)))))

(defun is-before-eof (reader idx)
  "return whether IDX is strictly before EOF."
  (let ((fb *reader-fast-buffer*))
    (if fb
        (progn
          (note-read idx (1+ idx))
          (< (the fixnum idx) (the fixnum *reader-fast-buffer-length*)))
        (not (null (reader-char reader idx))))))

(defun is-le-eof (reader idx)
  "whether index is less or equal to the position of eof."
  (is-before-eof reader (1- idx)))

;; TODO: this is inconsistent with 'is-before-eof', rename it
(defun is-after-eof (reader idx)
  "return whether IDX is (not strictly) after EOF."
  (not (is-before-eof reader idx)))

(defun reader-position (reader char start end)
  "find the first occurrence of CHAR in READER in [START, END).
uses the fast-buffer path when available. non-generic alternative to `position'."
  (declare (type fixnum start end)
           (type character char))
  (let ((fb *reader-fast-buffer*))
    (if fb
        (let* ((fb-len (the fixnum *reader-fast-buffer-length*))
               (found (loop for i fixnum from start below (min end fb-len)
                            when (char= (schar (the simple-string fb) i) char)
                              return i)))
          (note-read start (cond (found (1+ found))
                                 ((<= end fb-len) end)
                                 (t (1+ fb-len))))
          found)
        (loop for i fixnum from start below end
              for c = (reader-char reader i)
              while c
              when (char= c char)
                return i))))

(defun reader-position-if (reader predicate start end)
  "find the first position in [START, END) where PREDICATE returns true.
non-generic alternative to cl:position-if."
  (declare (type fixnum start end)
           (type function predicate))
  (loop for i fixnum from start below end
        for c = (reader-char reader i)
        while c
        when (funcall predicate c)
          return i))

(defun reader-position-if-not (reader predicate start end)
  "find the first position in [START, END) where PREDICATE returns false.
non-generic alternative to cl:position-if-not."
  (declare (type fixnum start end)
           (type function predicate))
  (loop for i fixnum from start below end
        for c = (reader-char reader i)
        while c
        unless (funcall predicate c)
          return i))

(defun reader-line-bounds (reader pos)
  "return (values line-start line-end) for the line containing POS."
  (if (is-after-eof reader pos)
      (let ((len (reader-buffer-fill reader)))
        (values len len))
      (let* ((line-start (or (loop for i fixnum from (1- pos) downto 0
                                   when (char= (reader-char reader i) #\newline)
                                     return (1+ i))
                             0))
             ;; search unbounded so a found newline doesn't depend on where EOF is
             (line-end (or (reader-position
                            reader
                            #\newline
                            line-start
                            most-positive-fixnum)
                           (reader-buffer-fill reader))))
        (values line-start line-end))))

(defun reader-string= (reader string &key (start1 0) end1 (start2 0) end2)
  "behaves like string= does for strings. (inplace-comparison)"
  (declare (type fixnum start1 start2)
           (type string string))
  (let ((end1 (or end1 most-positive-fixnum))
        (end2 (or end2 (length string)))
        (fb *reader-fast-buffer*))
    (declare (type fixnum end1 end2))
    (if fb
        ;; fast path, direct buffer comparison - fb is a simple-string
        (let ((fb-len (the fixnum *reader-fast-buffer-length*)))
          (declare (type fixnum fb-len)
                   (type simple-string fb))
          (note-read start1 (min end1 (+ start1 (- end2 start2)) (1+ fb-len)))
          (loop for i1 fixnum from start1 below end1
                for i2 fixnum from start2 below end2
                do (when (>= i1 fb-len)
                     (return-from reader-string= nil))
                   (unless (char= (schar fb i1) (char string i2))
                     (return-from reader-string= nil))
                finally (return-from reader-string= t)))
        ;; slow path
        (loop for i1 fixnum from start1 below end1
              for i2 fixnum from start2 below end2
              for char1 = (reader-char reader i1)
              for char2 = (char string i2)
              do (cond
                   ((null char1)
                    (return-from reader-string= nil))
                   ((char/= char1 char2)
                    (return-from reader-string= nil)))
              finally (return-from reader-string= t)))))

(defun reader-string-equal (reader string &key (start1 0) end1 (start2 0) end2)
  "behaves like string-equal does for strings. (inplace-comparison, case-insensitive)"
  (declare (type fixnum start1 start2)
           (type string string))
  (let ((end1 (or end1 most-positive-fixnum))
        (end2 (or end2 (length string)))
        (fb *reader-fast-buffer*))
    (declare (type fixnum end1 end2))
    (if fb
        ;; fast path, direct buffer comparison - fb is a simple-string
        (let ((fb-len (the fixnum *reader-fast-buffer-length*)))
          (declare (type fixnum fb-len))
          (note-read start1 (min end1 (+ start1 (- end2 start2)) (1+ fb-len)))
          (locally (declare (type simple-string fb))
            (loop for i1 fixnum from start1 below end1
                  for i2 fixnum from start2 below end2
                  do (when (>= i1 fb-len)
                       (return-from reader-string-equal nil))
                     (unless (char-equal (schar fb i1) (char string i2))
                       (return-from reader-string-equal nil))
                  finally (return-from reader-string-equal t))))
        ;; slow path
        (loop for i1 fixnum from start1 below end1
              for i2 fixnum from start2 below end2
              for char1 = (reader-char reader i1)
              for char2 = (char string i2)
              do (cond
                   ((null char1)
                    (return-from reader-string-equal nil))
                   ((char-not-equal char1 char2)
                    (return-from reader-string-equal nil)))
              finally (return-from reader-string-equal t)))))

;; TODO: why dont we just make the 'reader' class implement the gray stream interface?
;; this is used for lisp-sexp
(defclass reader-input-stream (sb-gray:fundamental-character-input-stream)
  ((reader :initarg :reader :reader stream-reader)
   (index :initarg :index :accessor stream-index)))

(defmethod sb-gray:stream-read-char ((stream reader-input-stream))
  (let ((reader (stream-reader stream))
        (idx (stream-index stream)))
    (let ((char (reader-char reader idx)))
      (if char
          (progn
            (incf (stream-index stream))
            char)
          :eof))))

(defmethod sb-gray:stream-unread-char ((stream reader-input-stream) char)
  (decf (stream-index stream))
  nil)

(defmethod sb-sequence:length ((reader reader))
  "returns the length of the reader's content.
errors if the stream has not been fully consumed yet."
  (unless (reader-eof-reached reader)
    (error "cannot get length of reader: stream not fully consumed. use reader-char or iterate to EOF first."))
  (fill-pointer (reader-buffer reader)))

(defmethod sb-sequence:elt ((reader reader) index)
  (check-type index (integer 0 *))
  (let ((char (reader-char reader index)))
    (unless char
      (error 'type-error
             :datum index
             :expected-type `(integer 0 ,(1- (sb-sequence:length reader)))))
    char))

(defmethod (setf sb-sequence:elt) (new-value (reader reader) index)
  (error "reader is immutable/read-only sequence."))

(defmethod sb-sequence:make-sequence-iterator ((reader reader) &key from-end start end)
  (when from-end
    (error "traversing reader from end is not efficiently supported."))
  (let ((start (or start 0))
        (limit (or end nil)))
    (values start
            limit
            from-end
            ;; TODO: name these in comments perhaps
            (lambda (seq it from-end)
              (1+ it))
            (lambda (seq it limit from-end)
              (if limit
                  (>= it limit)
                  (is-after-eof seq it)))
            (lambda (seq it)
              (reader-char seq it))
            (lambda (new-value seq it)
              (error "reader is immutable."))
            (lambda (seq it)
              it)
            (lambda (seq it)
              it))))

;; there's not really a point in making this return a reader so we just return a string
(defmethod sb-sequence:make-sequence-like ((reader reader) length
                                           &key initial-element initial-contents)
  "create a string of given length, since reader is a character sequence."
  (declare (ignore reader))
  (let ((result (make-string length)))
    (cond
      (initial-contents
       (loop for i from 0 below length
             for c across initial-contents
             do (setf (char result i) c)))
      (initial-element
       (fill result initial-element)))
    result))