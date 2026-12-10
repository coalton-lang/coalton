;;;; Classes for working with source streams and locations

(defpackage #:coalton-impl/source
  (:use
   #:cl)
  (:shadow
   #:error
   #:warn)
  (:export
   #:char-position-stream
   #:docstring
   #:end-location
   #:error
   #:help
   #:location
   #:location-source
   #:location-span
   #:location<
   #:make-location
   #:make-source-error
   #:extract-source-text
   #:file-byte-offset-to-char-offset
   #:make-source-file
   #:make-source-string
   #:message
   #:note
   #:note-type
   #:notes
   #:secondary-note
   #:emit-source-diagnostic
   #:*source-diagnostic-hook*
   #:source-available-p
   #:source-error
   #:source-file-path
   #:source-name
   #:source-external-format
   #:source-stream
   #:source-style-warning
   #:source-warning
   #:style-warn
   #:stream-span-to-char-span
   #:deprecation-warn
   #:shadowing-warn
   #:span
   #:span-end
   #:span-start
   #:severity
   #:warn
   #:with-context
   #:with-source-text-cache))

(in-package #:coalton-impl/source)

(defclass char-position-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((stream :initarg :stream
           :reader inner-stream)
   (length :initarg :length
           :initform nil
           :reader inner-length)
   (unread :initform nil
           :accessor unread-characters)
   (position :initform 0
             :accessor character-position))
  (:documentation "A stream that exposes the character offset into an underlying character stream through #'stream-file-position. Closing this stream also closes the underlying stream.

When the underlying stream is a string stream, LENGTH is the length of its string, and the stream is repositioned directly rather than by reading from its start."))

(defmethod close ((stream char-position-stream) &key abort)
  (close (inner-stream stream) :abort abort)
  (call-next-method))

(defmethod trivial-gray-streams:stream-read-char ((stream char-position-stream))
  (let ((char (cond ((not (null (unread-characters stream)))
                     (pop (unread-characters stream)))
                    (t
                     (read-char (inner-stream stream) nil ':eof)))))
    (unless (eq char ':eof)
      (incf (character-position stream)))
    char))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((stream char-position-stream))
  (trivial-gray-streams:stream-read-char stream))

(defmethod trivial-gray-streams:stream-unread-char ((stream char-position-stream) char)
  (push char (unread-characters stream))
  (decf (character-position stream)))

(defmethod trivial-gray-streams:stream-file-position ((stream char-position-stream))
  (character-position stream))

(defmethod (setf trivial-gray-streams:stream-file-position)
    (position-spec (stream char-position-stream))
  "Reposition STREAM to character offset POSITION-SPEC, discarding any
pushback characters. Return the new position, or NIL when the inner stream
ends before POSITION-SPEC characters have been read, in which case
CHARACTER-POSITION is left at that end."
  (setf (unread-characters stream) nil)
  (let ((length (inner-length stream)))
    (cond
      (length
       (let ((position (min position-spec length)))
         (file-position (inner-stream stream) position)
         (setf (character-position stream) position)
         (when (<= position-spec length)
           position)))
      (t
       (file-position (inner-stream stream) 0)
       (setf (character-position stream) 0)
       (loop :repeat position-spec
             :do (when (eq ':eof (read-char stream nil ':eof))
                   (return nil))
             :finally (return (character-position stream)))))))

(defun utf-8-char-width (char)
  "Return the number of UTF-8 octets required to encode CHAR."
  (let ((code (char-code char)))
    (cond
      ((<= code #x7F) 1)
      ((<= code #x7FF) 2)
      ((<= code #xFFFF) 3)
      (t 4))))

(defun utf-8-byte-span-to-char-span (stream span)
  "Convert SPAN from byte offsets on STREAM to character offsets, counting each
character as the UTF-8 octets its code point needs.

That count is checked rather than assumed: whenever it reaches an endpoint of
SPAN, it is compared with the byte offset STREAM itself reports there, and NIL is
returned when the two disagree, so that a stream with another external format
can be measured instead."
  (let ((start (car span))
        (end (cdr span)))
    (loop :with bytes := 0
          :with characters := 0
          :with converted-start := nil
          :do (progn
                ;; STREAM is positioned at BYTES, the offset of the character
                ;; about to be read, so that is where the count is checked.
                (when (and (null converted-start) (<= start bytes))
                  (setf converted-start characters)
                  (unless (= bytes (file-position stream))
                    (return nil)))
                (when (<= end bytes)
                  (unless (= bytes (file-position stream))
                    (return nil))
                  (return (cons (or converted-start characters) characters)))
                (let ((char (read-char stream nil nil)))
                  (unless char
                    (return (when (= bytes (file-position stream))
                              (cons (or converted-start characters) characters))))
                  (incf bytes (utf-8-char-width char))
                  (incf characters))))))

(defun measured-byte-span-to-char-span (stream span)
  "Convert SPAN from byte offsets on STREAM to character offsets by reading
STREAM with its own external format and watching the offset it reports.

This holds for any external format, but FILE-POSITION is a system call on most
implementations, so it is only used for the streams whose octet widths the
characters do not describe."
  (loop :with start := (car span)
        :with end := (cdr span)
        :with characters := 0
        :with converted-start := nil
        :do (let ((position (file-position stream)))
              (when (and (null converted-start)
                         (<= start position))
                (setf converted-start characters))
              (when (<= end position)
                (return (cons (or converted-start characters)
                              characters))))
            (unless (read-char stream nil nil)
              (return (cons (or converted-start characters)
                            characters)))
            (incf characters)))

(defun single-octet-byte-span-to-char-span (stream span)
  "Convert SPAN from byte offsets on STREAM to character offsets for a stream
whose characters each occupy a single octet, where the two numbering schemes
coincide.

NIL is returned when a character occupies more than one octet, which STREAM
shows by holding more octets than it does characters."
  (let ((characters 0))
    (loop :for char := (read-char stream nil nil)
          :while char
          :do (incf characters))
    (when (= characters (file-position stream))
      (cons (min (car span) characters)
            (min (cdr span) characters)))))

(defun byte-span-to-char-span (stream span)
  "Convert SPAN from byte offsets on STREAM to character offsets.

STREAM must be positioned at the start of the bytes SPAN refers to, and is read
once: each endpoint of SPAN converts to the number of characters read before
STREAM's byte offset reaches it. An endpoint past the end of STREAM converts to
the stream's character count.

The characters are asked what the offsets mean before STREAM is measured
character by character, because FILE-POSITION is a system call on most
implementations."
  (or (utf-8-byte-span-to-char-span stream span)
      (progn
        (file-position stream 0)
        (or (single-octet-byte-span-to-char-span stream span)
            (progn
              (file-position stream 0)
              (measured-byte-span-to-char-span stream span))))))

(defun file-byte-offset-to-char-offset
    (file byte-offset &key (external-format (source-external-format)))
  "Convert BYTE-OFFSET in FILE to the corresponding character offset.

FILE-POSITION reports byte offsets on the streams COMPILE-FILE reads source
from, while the offsets stored in a location's span are character offsets.
This converts between the two by reading FILE with EXTERNAL-FORMAT; a
BYTE-OFFSET past the end of FILE converts to FILE's character count."
  (with-open-file (stream file
                          :direction ':input
                          :element-type 'character
                          :external-format external-format)
    (car (byte-span-to-char-span stream (cons byte-offset byte-offset)))))

(defun stream-span-to-char-span
    (stream source span &key (external-format (source-external-format)))
  "Return SPAN expressed in character offsets.

SPAN holds offsets reported by FILE-POSITION on STREAM. Only a
CHAR-POSITION-STREAM counts characters; other streams positioned over a
file-backed SOURCE report bytes, and spans are always character offsets, so
both endpoints of SPAN are converted using SOURCE read with EXTERNAL-FORMAT.
Within WITH-SOURCE-TEXT-CACHE, the conversion uses the byte offsets read with
the cached text; otherwise SOURCE is read again in a single pass."
  (when (or (typep stream 'char-position-stream)
            (not (typep source 'source-file)))
    (return-from stream-span-to-char-span span))
  (let ((text (cached-source-text source external-format)))
    (cond
      (text
       (let ((offsets (source-text-byte-offsets text)))
         (cons (byte-offset-to-char-offset offsets (car span))
               (byte-offset-to-char-offset offsets (cdr span)))))
      (t
       (with-open-file (file-stream (input-name source)
                                    :direction ':input
                                    :element-type 'character
                                    :external-format external-format)
         (byte-span-to-char-span file-stream span))))))

;;; Docstrings

(defgeneric docstring (object)
  (:documentation "The docstring accompanying a Coalton object's definition."))

;;; Sources

(defgeneric source-stream (source)
  (:documentation "Open and return a stream from which source text may be read. The caller is responsible for closing the stream, and the stream's initial position may be greater than zero."))

(defvar *source-external-format*
  #+sbcl '(:utf-8 :newline :lf)
  #-sbcl ':utf-8
  "The external format for source files.
On SBCL, this preserves CRLF as raw CR then LF characters.")

(defun source-external-format ()
  "Return the external format used for source files.
On SBCL, this preserves CRLF as raw CR then LF characters."
  *source-external-format*)

(defgeneric source-available-p (source)
  (:documentation "Return T if a stream containing SOURCE's source text can be opened."))

(defgeneric source-name (source)
  (:documentation "The name of an error's source, suitable for reporting in errors. If the source is a file, SOURCE-NAME will be that file's absolute path."))

(defgeneric source-file-path (source)
  (:documentation "Return SOURCE's canonical file path for diagnostics, or NIL when SOURCE is not file-backed."))

(defclass source ()
  ((name :initarg :name
         :initform nil
         :reader original-name))
  (:documentation "An abstract base class for sources that provide error context during condition printing.

In the case of source that is copied to a different location during compilation (e.g., by emacs+slime), original file name preserves the original location."))

(defmethod make-load-form ((self source) &optional env)
  (make-load-form-saving-slots self :environment env))

(defmethod source-file-path ((self source))
  (declare (ignore self))
  nil)

(defun source< (a b)
  (and (original-name a)
       (original-name b)
       (string< (original-name a)
                (original-name b))))

(defclass source-file (source)
  ((file :initarg :file
         :reader input-name)
   (offset :initarg :offset
           :initform 0
           :reader file-offset))
  (:documentation "A source that supplies error context from a FILE."))

(defmethod print-object ((self source-file) stream)
  (if *print-readably*
      (format stream "#.(make-instance 'coalton-impl/source::source-file~@[ :name ~s~] :file ~s~:[~; :offset ~s~])"
              (original-name self)
              (input-name self)
              (< 0 (file-offset self))
              (file-offset self))
      (call-next-method)))

(defun ensure-namestring (file-designator)
  (when file-designator
    (etypecase file-designator
      (string file-designator)
      (pathname (namestring file-designator)))))

(defun make-source-file (file &key name (offset 0))
  "Make a source that supplies error context from a FILE.

OFFSET indicates starting character offset within the file."
  (make-instance 'source-file
    :file (ensure-namestring file)
    :name (ensure-namestring name)
    :offset offset))

(defmethod source-available-p ((self source-file))
  (not (null (input-name self))))

(defmethod source-name ((self source-file))
  (or (original-name self)
      (input-name self)))

(defmethod source-file-path ((self source-file))
  (or (original-name self)
      (input-name self)))

;;; Source text cache

(defvar *source-text-cache* nil
  "A hash table from a source file's resolved name and external format to the
SOURCE-TEXT read from it, or to :UNREADABLE when it could not be read whole,
or NIL when no cache is active.")

(defun call-with-source-text-cache (function)
  "Call FUNCTION with a source text cache active, reusing an active one."
  (if *source-text-cache*
      (funcall function)
      (let ((*source-text-cache* (make-hash-table :test #'equal)))
        (funcall function))))

(defmacro with-source-text-cache (&body body)
  "Evaluate BODY with a source text cache active.

Within the cache's extent, each file source is read once: extracting its text,
opening its stream, and converting byte offsets on streams over it all use that
copy. A nested use reuses the active cache, and the outermost use discards it
on exit. Outside any cache, file sources are read from disk on every access."
  `(call-with-source-text-cache (lambda () ,@body)))

(defstruct (source-text (:constructor make-source-text (string byte-offsets)))
  "The characters of a source file, read once, with the byte offset at which
each starts followed by the offset at the end of the file."
  (string nil :type simple-string :read-only t)
  (byte-offsets nil :type (simple-array fixnum (*)) :read-only t))

(defun utf-8-external-format-p (external-format)
  "Return true when EXTERNAL-FORMAT decodes UTF-8 without substituting a
replacement for undecodable octets, so that every character it reads occupies
the octets its code point needs unless a newline was translated."
  (multiple-value-bind (encoding options)
      (if (consp external-format)
          (values (first external-format) (rest external-format))
          (values external-format nil))
    (and (member encoding '(:utf-8 :utf8))
         (not (member ':replacement options)))))

(defun read-text-and-byte-offsets (stream count-utf-8-p)
  "Read STREAM from its start into a SOURCE-TEXT.

When COUNT-UTF-8-P, each character's byte offset is counted as the UTF-8 octets
of the characters before it. STREAM must then decode UTF-8, which can only
depart from that count by translating a newline, so the count is checked
against the offset STREAM reports after every newline and at the end, and NIL
is returned when they disagree. Otherwise each offset is the one FILE-POSITION
reports, which holds for any external format but is a system call on most
implementations."
  (let ((characters (make-array 4096 :element-type 'character
                                     :adjustable t
                                     :fill-pointer 0))
        (offsets (make-array 4096 :element-type 'fixnum
                                  :adjustable t
                                  :fill-pointer 0))
        (bytes 0))
    (loop
      (let* ((offset (if count-utf-8-p bytes (file-position stream)))
             (char (read-char stream nil nil)))
        (vector-push-extend offset offsets)
        (unless char
          (return))
        (vector-push-extend char characters)
        (when count-utf-8-p
          (incf bytes (utf-8-char-width char))
          (when (and (char= char #\Newline)
                     (/= bytes (file-position stream)))
            (return-from read-text-and-byte-offsets nil)))))
    (when (or (not count-utf-8-p)
              (= bytes (file-position stream)))
      (make-source-text (coerce characters 'simple-string)
                        (coerce offsets '(simple-array fixnum (*)))))))

(defun read-source-text (pathname external-format)
  "Read the file PATHNAME with EXTERNAL-FORMAT into a SOURCE-TEXT, taking its
characters and their byte offsets from the same read."
  (with-open-file (stream pathname
                          :direction ':input
                          :element-type 'character
                          :external-format external-format)
    (or (and (utf-8-external-format-p external-format)
             (read-text-and-byte-offsets stream t))
        (progn
          (file-position stream 0)
          (read-text-and-byte-offsets stream nil)))))

(defun cached-source-text (source &optional (external-format (source-external-format)))
  "Return the SOURCE-TEXT of the file SOURCE read with EXTERNAL-FORMAT, reading
it on first use.

Return NIL when no source text cache is active, or when the file cannot be read
and decoded whole, so that callers read it from disk as they would without a
cache and any error is reported where it occurs."
  (when (and *source-text-cache* (input-name source))
    (let* ((pathname (merge-pathnames (input-name source)))
           (key (cons (namestring pathname) external-format))
           (text (gethash key *source-text-cache*)))
      (when (null text)
        (setf text (handler-case (read-source-text pathname external-format)
                     (cl:error ()
                       ':unreadable)))
        (setf (gethash key *source-text-cache*) text))
      (unless (eq text ':unreadable)
        text))))
(defun byte-offset-to-char-offset (offsets byte-offset)
  "Return the number of characters that start before BYTE-OFFSET, given the
table OFFSETS of a SOURCE-TEXT. A BYTE-OFFSET past the end of the
file converts to its character count."
  (declare (type (simple-array fixnum (*)) offsets))
  (let ((low 0)
        (high (1- (length offsets))))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (< (aref offsets middle) byte-offset)
                    (setf low (1+ middle))
                    (setf high middle))))
    low))

(defmethod source-stream ((self source-file))
  (let ((text (cached-source-text self)))
    (if text
        (let* ((string (source-text-string text))
               (stream (make-instance 'char-position-stream
                         :stream (make-string-input-stream string)
                         :length (length string))))
          (when (plusp (file-offset self))
            (file-position stream (file-offset self)))
          stream)
        (open-source-file-stream self))))

(defun open-source-file-stream (source)
  "Open the file of SOURCE on disk, wrapped so that FILE-POSITION counts
characters, and positioned at SOURCE's offset."
  (let* ((fd-stream (open (input-name source)
                          :direction ':input
                          :element-type 'character
                          :external-format (source-external-format)))
         (returned-p nil))
    (unwind-protect
         (let ((stream (make-instance 'char-position-stream
                         :stream fd-stream)))
           (when (plusp (file-offset source))
             (file-position stream (file-offset source)))
           (setf returned-p t)
           stream)
      (unless returned-p
        (close fd-stream :abort t)))))

(defclass source-string (source)
  ((string :initarg :string
           :reader source-string))
  (:documentation "A source that supplies error context from a STRING."))

(defmethod print-object ((self source-string) stream)
  (if *print-readably*
      (format stream "#.(make-instance 'coalton-impl/source::source-string :string ~s)"
              (source-string self))
      (call-next-method)))

(defun make-source-string (string &key name)
  "Make a source that supplies error context from a string."
  (make-instance 'source-string
    :string string
    :name (ensure-namestring name)))

(defmethod source-available-p ((self source-string))
  (not (null (source-string self))))

(defmethod source-name ((self source-string))
  (or (original-name self) "<string input>"))

(defmethod source-stream ((self source-string))
  (make-string-input-stream (source-string self)))

;;; Spans and locations

(defgeneric location (object)
  (:documentation "The source location of a Coalton object's definition."))

(deftype span ()
  "A pair of offsets that indicates a range of characters in a source file."
  '(cons fixnum fixnum))

(declaim (inline span-start span-end))

(defun span-start (span)
  "Return the zero-based offset of the first character in SPAN."
  (car span))

(defun span-end (span)
  "Return the zero-based offset immediately past the last character in SPAN."
  (cdr span))

(defun end-span (span)
  "Return an empty span immediately following SPAN."
  (cons (span-end span)
        (span-end span)))

(defun span< (a b)
  "Return T if span A starts before span B. If both spans start at the same offset, return T if A is shorter than B."
  (or (< (span-start a)
         (span-start b))
      (< (span-end a)
         (span-end b))))

(defun span-empty-p (span)
  "Return T if span is zero-length."
  (= (span-start span)
     (span-end span)))

(defstruct (location (:constructor %make-location))
  (source nil
   :read-only t)
  (span nil
   :type span :read-only t))

(defmethod location ((self location))
  self)

(defun end-location (location)
  "Return a new location that points at a zero-length span immediately past tht end of LOCATION."
  (make-location (location-source location)
                 (end-span (location-span location))))

(defun location< (a b)
  "If locations A and B appear within the same source, return T if A's span starts before B's.
If locations appear in different sources, compare the sources by name."
  (if (eq (location-source a)
          (location-source b))
      (span< (location-span a)
             (location-span b))
      (source< a b)))

(defmethod make-load-form ((self location) &optional env)
  (make-load-form-saving-slots self :environment env))

(defun make-location (source span)
  "Make a source location structure from a SOURCE and a SPAN."
  (declare (type cons span))
  (%make-location :source source
                  :span span))

(defgeneric extract-source-text (source span)
  (:documentation "Extract text from SOURCE at SPAN. Returns NIL if SOURCE is unavailable or unreadable."))

(defmethod extract-source-text ((source source-string) span)
  "Extract text from a string source."
  (when (and (source-available-p source) span)
    (handler-case
        (let* ((string (source-string source))
               (start (span-start span))
               (end (min (span-end span) (length string))))
          (when (< start end)
            (subseq string start end)))
      (cl:error () nil))))

(defmethod extract-source-text ((source source-file) span)
  "Extract text from a file source."
  (when (and (source-available-p source) span)
    (handler-case
        (let* ((start (span-start span))
               (end (span-end span))
               (length (- end start)))
          (when (plusp length)
            (let ((text (cached-source-text source)))
              (if text
                  (let* ((string (source-text-string text))
                         (size (length string)))
                    (subseq string (min start size) (min end size)))
                  (with-open-stream (stream (source-stream source))
                    ;; Source spans are tracked in character offsets when
                    ;; reading through SOURCE-STREAM.
                    (file-position stream start)
                    (let* ((buffer (make-string length))
                           (read-count (read-sequence buffer stream)))
                      (if (= read-count length)
                          buffer
                          (subseq buffer 0 read-count))))))))
      (cl:error () nil))))

(defmethod extract-source-text (source span)
  "Fallback method for unknown source types."
  (declare (ignore source span))
  nil)

;;; Notes

(defgeneric message (object)
  (:documentation "The primary message associated with an object."))

(defclass note ()
  ((location :initarg :location
             :reader location)
   (message :initarg :message
            :reader message)
   (replace :initarg :replace
            :initform #'identity
            :reader replace-function)
   (type :initarg :type
         :initform ':secondary
         :reader note-type))
  (:documentation "A message describing the contents of a source location."))

(defmethod print-object ((self note) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (self stream :type t :identity t)
        (format stream "~(~a~) note: ~a: ~a"
                (note-type self)
                (location self)
                (message self)))))

(defun ensure-location (locatable)
  (typecase locatable
    (location locatable)
    (t (location locatable))))

(defun format-source-message (format-string format-args)
  (declare (type string format-string)
           (type list format-args)
           (values string &optional))
  (let ((package *package*))
    (with-standard-io-syntax
      (let ((*package* package)
            (*print-readably* nil))
        (apply #'format nil format-string format-args)))))

(defun note (location format-string &rest format-args)
  "Return a note that describes a source LOCATION."
  (declare (type string format-string))
  (make-instance 'note
    :location (ensure-location location)
    :message (format-source-message format-string format-args)
    :type ':primary))

(defun secondary-note (location format-string &rest format-args)
  "Return a note that describes a primary source LOCATION."
  (declare (type string format-string))
  (make-instance 'note
    :location (ensure-location location)
    :message (format-source-message format-string format-args)
    :type ':secondary))

(defun help (location replace format-string &rest format-args)
  "Return a help note related to a source LOCATION.

REPLACE is a 1-argument function that accepts and returns a string to suggest an edit or fix."
  (declare (type function replace)
           (type string format-string))
  (make-instance 'note
    :location (ensure-location location)
    :message (format-source-message format-string format-args)
    :replace replace
    :type ':help))

(defvar *context* nil)

(defvar *source-diagnostic-hook* nil
  "When non-nil, called with each newly-constructed SOURCE-CONDITION for external diagnostic collection.")

(defmacro with-context ((key message) &body body)
  `(let ((*context* (cons (cons ,key ,message) *context*)))
     ,@body))

(defgeneric context (object))

(defgeneric severity (object))

;;; Printer
;;;
;;; `report-source-condition`, at the bottom, is a workhorse function that
;;; takes a source condition, resolves source-relative locations
;;; to the input source, and prints annotated source code.
;;;
;;; `printer-state` maintains state during printing: current line,
;;; note depth, etc.

(defclass printer-state ()
  ((source-stream :initarg :source-stream
                  :reader source-stream)
   (notes :initarg :notes)
   (help :initarg :help)
   (context :initarg :context)
   (line-offsets :reader line-offsets)
   (offset-positions :initform (make-hash-table))
   (line-number-width)
   (current-line)
   (last-line)

   ;; Keep track of the current depth of multiline notes in order to
   ;; pad the left with the correct number of columns.

   (note-stack :accessor note-stack
               :initform nil)
   (note-max-depth :initform 0)))

(defun first-line-number (notes offset-positions)
  (unless (null notes)
    (span-start (gethash (start-offset (car notes)) offset-positions))))

(defun last-line-number (notes offset-positions)
  (let ((last-offset (apply #'max (mapcar #'end-offset notes))))
    (span-start (gethash last-offset offset-positions))))

(defmethod initialize-instance :after ((printer-state printer-state) &rest initargs)
  (declare (ignore initargs))
  (with-slots (source-stream
               line-offsets
               offset-positions
               note-max-depth
               current-line
               last-line
               line-number-width
               notes)
      printer-state
    (let ((char-offsets (char-offsets printer-state))
          (offsets (find-line-offsets source-stream)))
      (setf line-offsets (coerce offsets 'vector))
      (loop :for (char-offset line column) :in (find-column-offsets offsets char-offsets)
            :do (setf (gethash char-offset offset-positions)
                      (cons line column)))
      (setf current-line (1- (first-line-number notes offset-positions))
            last-line (last-line-number notes offset-positions)
            line-number-width (1+ (floor (log last-line 10)))
            note-max-depth (max-depth (remove-if-not (lambda (note)
                                                       (multiline-p printer-state note))
                                                     notes))))))

(defun start-offset (note)
  (span-start (location-span (location note))))

(defun start-position (printer-state note)
  (with-slots (offset-positions) printer-state
    (gethash (start-offset note) offset-positions)))

(defun end-offset (note)
  (cdr (location-span (location note))))

(defun end-position (printer-state note)
  (with-slots (offset-positions) printer-state
    (gethash (end-offset note) offset-positions)))

(defun location-lines (printer-state note)
  "Return the start and end lines of NOTE"
  (let ((start-line (car (start-position printer-state note)))
        (end-line (car (end-position printer-state note))))
    (values start-line end-line)))

(defun multiline-p (printer-state note)
  "Return the start and end lines of NOTE"
  (< (car (start-position printer-state note))
     (car (end-position printer-state note))))

(defun location-positions (printer-state note)
  "Return the start and end positions of NOTE"
  (with-slots (offset-positions) printer-state ; FIXME purge with-slots
    (destructuring-bind (start-line . start-column)
        (gethash (start-offset note) offset-positions)
      (destructuring-bind (end-line . end-column)
          (gethash (end-offset note) offset-positions)
        (values start-line start-column end-line end-column)))))

;; Mapping between character offsets and line and column positions.
;;
;; First line (zero indexed) = offset 0, etc.

(defun find-line-offsets (stream)
  "Compute the offsets of lines in STREAM."
  (file-position stream 0)
  (loop :with index := 0
        :for char := (read-char stream nil nil)
        :unless char
          :return (cons 0 offsets)
        :when (char= char #\Newline)
          :collect (1+ index) :into offsets
        :do (incf index)))

(defun find-column-offsets (line-offsets offsets)
  "Given the offsets of newlines in a stream, compute the line and
column numbers for a sequence of absolute stream offsets."
  (loop :with line := 0
        :with position := 0
        :while offsets
        :when (or (null line-offsets)
                  (< (car offsets)
                     (car line-offsets)))
          :collect (list (car offsets) line (- (car offsets) position))
          :and :do (pop offsets)
        :else
          :do (setf position (car line-offsets)
                    line (1+ line)
                    line-offsets (cdr line-offsets))))

(defun read-source-line (stream)
  "Read one LF-terminated source line from STREAM.
When the line ended with CRLF, omit the CR from the display text. Bare
CR characters elsewhere, including at EOF, are preserved."
  (multiple-value-bind (line missing-newline-p)
      (read-line stream nil "")
    (let ((len (length line)))
      (if (and (not missing-newline-p)
               (plusp len)
               (char= (char line (1- len)) #\Return))
          (subseq line 0 (1- len))
          line))))

(defun line-contents (printer-state line-number)
  (with-slots (line-offsets source-stream) printer-state
    (let ((offset (if (= 1 line-number)
                      0
                      (aref line-offsets (1- line-number)))))
      (file-position source-stream offset)
      (read-source-line source-stream))))

(defun positioned-annotations (printer-state)
  (with-slots (notes help) printer-state
    (concatenate 'list notes help)))

(defun char-offsets (printer-state)
  (sort (remove-duplicates
         (mapcan (lambda (note)
                   (list (start-offset note) (end-offset note)))
                 (positioned-annotations printer-state)))
        #'<))

(defun start-line (printer-state location)
  (with-slots (offset-positions) printer-state
    (car (gethash (start-offset location) offset-positions))))

(defun start-column (printer-state location)
  (with-slots (offset-positions) printer-state
    (cdr (gethash (start-offset location) offset-positions))))

(defun end-line (printer-state location)
  (with-slots (offset-positions) printer-state
    (car (gethash (end-offset location) offset-positions))))

(defun end-column (printer-state location)
  (with-slots (offset-positions) printer-state
    (cdr (gethash (end-offset location) offset-positions))))

(defun location-point< (a b)
  (destructuring-bind (offset-a . type-a) a
    (destructuring-bind (offset-b . type-b) b
      (if (= offset-a offset-b)
          (and (eql type-a ':start)
               (eql type-b ':end))
          (< offset-a offset-b)))))

(defun location-points (location)
  (list (cons (start-offset location) ':start)
        (cons (end-offset location) ':end)))

(defun max-depth (notes)
  (let ((max-depth 0)
        (depth 0))
    (dolist (op (mapcar #'cdr (sort (mapcan #'location-points notes) #'location-point<)) max-depth)
      (cond ((eql op ':start)
             (incf depth)
             (when (< max-depth depth)
               (setf max-depth depth)))
            ((eql op ':end)
             (decf depth))))
    max-depth))

(defun offset-position (printer-state location)
  (let ((location (etypecase location
                    (cons (car location))
                    (integer location))))
    (gethash location (slot-value printer-state 'offset-positions) (cons 1 0))))

(defun note-help-p (note)
  (eq (note-type note) ':help))

(defun note-primary-p (note)
  (eq (note-type note) ':primary))

(defun note-highlight-char (note)
  (if (note-primary-p note)
      #\^
      #\-))

(defun write-nchar (char n stream)
  (dotimes (n n)
    (write-char char stream)))

;;; Printer

(defun %primary-note (condition)
  (first (notes condition)))

(defun print-condition-location (stream printer-state condition)
  (let* ((note (%primary-note condition))
         (source (location-source (location note))))
    (destructuring-bind (line . column)
        (offset-position printer-state (start-offset note))
      (format stream "~(~A~): ~A~%  --> ~A:~D:~D~%"
              (severity condition)
              (message condition)
              (source-name source)
              line
              column))))

(defun print-line-prefix (stream printer-state &key (line-number nil))
  (with-slots (line-number-width) printer-state
    (cond (line-number
           (format stream " ~va |" line-number-width line-number))
          (t
           (write-nchar #\Space (+ 2 line-number-width) stream)
           (write-char #\| stream)))))

(defun print-line-number (stream printer-state line-number show-line-number)
  (with-slots (line-number-width note-stack) printer-state
    (print-line-prefix stream printer-state :line-number (and show-line-number line-number))
    (format stream
            " ~{~:[ ~;|~]~}"
            (mapcar
             (lambda (note)
               (>= (end-line printer-state note)
                   line-number))
             note-stack))))

(defun print-line-contents (stream printer-state line-number)
  (print-line-number stream printer-state line-number t)
  (with-slots (note-stack note-max-depth) printer-state
    (format stream "~v@{ ~}~A~%"
            (1+ (- note-max-depth (length note-stack)))
            (line-contents printer-state line-number))))

(defun print-single-line-note (stream printer-state note)
  (multiple-value-bind (start-line start-column end-line end-column)
      (location-positions printer-state note)
    (declare (ignore end-line))
    (print-line-number stream printer-state start-line nil)
    (with-slots (note-max-depth note-stack) printer-state
      (write-nchar #\Space
                   (+ 1
                      start-column
                      (- note-max-depth (length note-stack)))
                   stream)
      (format stream "~v{~C~:*~} ~A~%"
              (max 1 (- end-column start-column))
              (list (note-highlight-char note))
              (message note)))))

(defun print-note-start (stream printer-state note)
  (destructuring-bind (start-line . start-column)
      (start-position printer-state note)
    (print-line-number stream printer-state start-line nil)
    (with-slots (note-max-depth note-stack) printer-state
      (write-char #\Space stream)
      (write-nchar #\_ (+ 1 start-column (- note-max-depth (length note-stack) 1)) stream)
      (write-char (note-highlight-char note) stream)
      (terpri stream))))

(defun print-note-end (stream printer-state note)
  (let ((start-line (start-line printer-state note))
        (end-column (end-column printer-state note)))
    (print-line-number stream printer-state start-line nil)
    (with-slots (note-max-depth note-stack) printer-state
      (write-nchar #\_ (+ 1 end-column (- note-max-depth (length note-stack) 1)) stream)
      (format stream "~C ~A~%" (note-highlight-char note) (message note)))))

(defun print-finished-notes-for-line (stream printer-state line-number)
  (with-slots (note-stack) printer-state
    ;; Check if there are any multiline notes that need to be printed
    (loop :for stack-head := note-stack :then (cdr stack-head)
          :for note := (car stack-head)
          :for end-line := (and note (end-line printer-state note))
          :when (null stack-head)
            :do (return)
          :when (= line-number end-line)
            :do (print-note-end stream printer-state note)
          :when (and (eq note (car note-stack))
                     (>= line-number end-line))
            :do (pop note-stack))))

(defun print-lines-until (stream printer-state line-number)
  (with-slots (current-line note-stack) printer-state
    (cond ((= line-number current-line)
           ;; If we are on the same line then don't reprint.
           )
          ((>= 3 (- line-number current-line))
           ;; If we are within 3 lines of the previous one then just
           ;; print those lines.
           (loop :for line :from current-line :below line-number
                 :do (print-line-contents stream printer-state (1+ line))
                 :unless (= (1+ line) line-number)
                   :do (print-finished-notes-for-line stream printer-state (1+ line))))
          (t
           ;; Otherwise split the output.
           (print-line-contents stream printer-state (1+ current-line))
           ;; Print out any intermediate multiline note endings.
           (loop :for note :in note-stack
                 :for end-line := (end-line printer-state note)
                 :when (< current-line end-line line-number)
                   :do (print-lines-until stream printer-state end-line))
           (format stream " ...~%")
           (print-line-contents stream printer-state (1- line-number))
           (print-line-contents stream printer-state line-number)))
    (setf current-line line-number)))

(defun print-note (stream printer-state note)
  (multiple-value-bind (start-line end-line)
      (location-lines printer-state note)
    (print-lines-until stream printer-state start-line)
    (cond ((/= start-line end-line)
           (print-note-start stream printer-state note)
           (push note (note-stack printer-state)))
          (t
           (print-single-line-note stream printer-state note)
           (print-finished-notes-for-line stream printer-state start-line)))))

(defun print-notes (stream printer-state)
  (with-slots (notes last-line) printer-state
    (loop :for note :in notes
          :do (print-note stream printer-state note))
    (print-lines-until stream printer-state last-line)
    (print-finished-notes-for-line stream printer-state last-line)))

(defun print-help (stream printer-state help)
  (with-slots (source-stream) printer-state
    (multiple-value-bind (start-line start-column end-line end-column)
        (location-positions printer-state help)
      (unless (= start-line end-line)
        (cl:error "multiline help messages not supported"))
      (format stream "help: ~A~%" (message help))
      (let ((line (line-contents printer-state start-line)))
        (print-line-prefix stream printer-state :line-number start-line)
        (format stream " ~A" (subseq line 0 start-column))
        (let ((replaced-text (funcall (or (replace-function help) #'identity)
                                      (subseq line start-column end-column))))
          (format stream "~A~A~%" replaced-text (subseq line end-column))
          (print-line-prefix stream printer-state)
          (format stream "~v{~C~:*~}~v{~C~:*~}~%"
                  (1+ start-column) '(#\Space)
                  (length replaced-text) '(#\-)))))))

(defun print-empty-line (stream printer-state)
  (print-line-prefix stream printer-state)
  (terpri stream))

(defun %reduce-context (context)
  (mapcar #'cdr
          (reduce (lambda (acc context)
                    (if (assoc (car context) acc)
                        acc
                        (cons context acc)))
                  context
                  :initial-value nil)))

(defun make-printer-state (source-stream condition)
  (let* ((all-notes (sort (copy-list (notes condition))
                          #'< :key #'start-offset))
         (notes (remove-if #'note-help-p all-notes))
         (help (remove-if-not #'note-help-p all-notes)))
    (make-instance 'printer-state
      :source-stream source-stream
      :notes notes
      :help help
      :context (%reduce-context (context condition)))))

(defun condition-stream (condition)
  (source-stream (location-source (location (first (notes condition))))))

(defun report-source-condition (condition stream)
  (with-open-stream (source-stream (condition-stream condition))
    (let ((state (make-printer-state source-stream condition)))
      (print-condition-location stream state condition)
      (print-empty-line stream state)
      (with-slots (help context last-line) state
        (print-notes stream state)
        (loop :for help-elem :in help
              :do (print-help stream state help-elem))
        (loop :for context-elem :in context
              :do (format stream "note: ~A~%" context-elem))))))

;; API

(define-condition source-condition ()
  ((message :initarg :message
            :reader message)
   (notes :initarg :notes
          :reader notes)
   (context :initform *context*
            :reader context))
  (:report report-source-condition))

(defun emit-source-diagnostic (condition)
  "Emit CONDITION on the external source-diagnostic hook and return it."
  (when *source-diagnostic-hook*
    (multiple-value-bind (_ hook-failure)
        (ignore-errors
          (funcall *source-diagnostic-hook* condition)
          nil)
      (declare (ignore _))
      (when hook-failure
        (cl:warn "Ignoring source diagnostic hook failure: ~A" hook-failure))))
  condition)

(define-condition source-error (source-condition cl:error)
  ()
  (:documentation "A user-facing error."))

(defmethod severity ((condition source-error))
  ':error)

(defun error (message note &rest notes)
  "Signal an error related to one or more source locations"
  (let ((condition (make-condition 'source-error
                                   :message message
                                   :notes (cons note notes))))
    (emit-source-diagnostic condition)
    (cl:error condition)))

(define-condition source-warning (source-condition warning)
  ()
  (:documentation "A user-facing warning."))

(defmethod severity ((condition source-warning))
  ':warn)

(define-condition source-style-warning (source-warning style-warning)
  ()
  (:documentation "A source-located warning about valid Coalton code that could be
improved, such as inefficient code, deprecated features, or ineffective annotations.
These warnings can be muffled separately from more serious warnings."))

(defmethod severity ((condition source-style-warning))
  ':style-warning)

(define-condition coalton:deprecation-warning (source-style-warning)
  ()
  (:documentation "A user-facing warning for deprecated Coalton language features."))

(define-condition coalton:shadowing-warning (source-style-warning)
  ()
  (:documentation "A user-facing style warning signaled when a lexical binding shadows a
global variable. These warnings can be muffled selectively with
`cl:muffle-warning' without suppressing unrelated style warnings."))

(defun warn (message note &rest notes)
  "Signal a warning related to one or more source locations."
  (let ((condition (make-condition 'source-warning
                                   :message message
                                   :notes (cons note notes))))
    (emit-source-diagnostic condition)
    (cl:warn condition)))

(defun deprecation-warn (message note &rest notes)
  "Signal a deprecation warning related to one or more source locations."
  (let ((condition (make-condition 'coalton:deprecation-warning
                                   :message message
                                   :notes (cons note notes))))
    (emit-source-diagnostic condition)
    (cl:warn condition)))

(defun shadowing-warn (message note &rest notes)
  "Signal a shadowing style warning related to one or more source locations."
  (let ((condition (make-condition 'coalton:shadowing-warning
                                   :message message
                                   :notes (cons note notes))))
    (emit-source-diagnostic condition)
    (cl:warn condition)))

(defun style-warn (message note &rest notes)
  "Signal a style warning related to one or more source locations."
  (let ((condition (make-condition 'source-style-warning
                                   :message message
                                   :notes (cons note notes))))
    (emit-source-diagnostic condition)
    (cl:warn condition)))
