;;;; lazy-field.lisp
;;;;
;;;; Runtime support for dictionary fields computed when used.
;;;;
;;;; An instance with a context builds a dictionary each time its
;;;; constructor runs. A method defined by an expression rather than as a
;;;; function is computed at most once per dictionary, when it is first
;;;; used. Deferring it lets a dictionary be built even when the
;;;; expression needs that dictionary, another dictionary of the same
;;;; instance, or a dictionary whose superclass is being built. A value
;;;; that cannot be shared by every type of the method's own variables is
;;;; computed again at each use.

(defpackage #:coalton-impl/runtime/lazy-field
  (:use
   #:cl)
  (:export
   #:make-lazy-field
   #:field-value))

(in-package #:coalton-impl/runtime/lazy-field)

(defstruct (lazy-field (:constructor %make-lazy-field (thunk state))
                       (:copier nil))
  "A dictionary field whose value is computed by calling THUNK on the dictionary.

The first element of STATE is THUNK until a thread claims the computation,
then that thread's claim until the value is stored, and then the value. A
field without STATE computes its value at each use."
  (thunk nil :type function                 :read-only t)
  (state nil :type (or null simple-vector) :read-only t))

#+sbcl
(declaim (sb-ext:freeze-type lazy-field))

(defstruct (claim (:constructor make-claim ())
                  (:copier nil))
  "A computation of a lazy field that is in progress.")

(defvar *forcing* nil
  "The lazy fields whose values the current thread is computing.")

(defun make-lazy-field (thunk &key (cache t))
  "Return a field computed by THUNK. Unless CACHE is false, its first value is reused."
  (declare (type function thunk))
  (%make-lazy-field thunk (when cache (vector thunk))))

(defmacro compare-and-swap-state (state old new)
  "Replace the first element of STATE with NEW if it is OLD. Return true on success."
  (let ((expected (gensym "EXPECTED-")))
    (declare (ignorable expected))
    #+sbcl `(let ((,expected ,old))
              (eq ,expected (sb-ext:compare-and-swap (svref ,state 0) ,expected ,new)))
    #+ccl `(ccl::conditional-store (svref ,state 0) ,old ,new)
    #+allegro `(excl:atomic-conditional-setf (svref ,state 0) ,new ,old)
    ;; Elsewhere, threads that first use a field at the same time may each
    ;; compute its value.
    #-(or sbcl ccl allegro) `(let ((,expected ,old))
                               (when (eq ,expected (svref ,state 0))
                                 (setf (svref ,state 0) ,new)
                                 t))))

(defun yield-thread ()
  #+sbcl (sb-thread:thread-yield)
  #+ccl (ccl:process-allow-schedule)
  #+allegro (mp:process-allow-schedule)
  nil)

(defun force-lazy-field (field dict)
  "Return the value of FIELD in DICT, computing it if no value is stored.

Threads that need the value while it is being computed wait for it. If the
computation exits without a value, a later use computes it again."
  (declare (type lazy-field field))
  (let ((thunk (lazy-field-thunk field))
        (state (lazy-field-state field)))
    (when (null state)
      (return-from force-lazy-field (funcall thunk dict)))
    (loop
      (let ((current (svref state 0)))
        (cond
          ((eq current thunk)
           (let ((claim (make-claim)))
             (when (compare-and-swap-state state thunk claim)
               (let ((value nil)
                     (done nil))
                 (unwind-protect
                      (let ((*forcing* (cons field *forcing*)))
                        (setf value (funcall thunk dict)
                              done t))
                   (compare-and-swap-state state claim (if done value thunk)))
                 (return value)))))
          ((claim-p current)
           (when (member field *forcing* :test #'eq)
             (error "An instance method's value depends on itself."))
           (yield-thread))
          (t
           (return current)))))))

(declaim (inline field-value))
(defun field-value (value dict)
  "Return the method value stored as VALUE in dictionary DICT."
  (if (lazy-field-p value)
      (force-lazy-field value dict)
      value))
