;;;; thread.lisp -- Miser threading bindings.
;;;;
;;;; Thin wrappers around miser-thread for use from Coalton
;;;; via the `lisp` escape hatch.

(in-package #:mine/bindings/thread)

;;; Thread creation

(defun make-thread (name function)
  "Create and start a new thread named NAME that executes FUNCTION.
FUNCTION is a thunk (zero-argument function).
Returns the thread object."
  (declare (type string name)
           (type function function))
  (miser-thread:make-thread function :name name))

;;; Mutexes

(defun make-mutex (&optional name)
  "Create a new mutex, optionally named NAME."
  (if name
      (miser-thread:make-mutex :name name)
      (miser-thread:make-mutex)))

(defmacro with-mutex ((mutex) &body body)
  "Execute BODY while holding MUTEX.
The mutex is acquired before BODY and released when BODY exits,
whether normally or via a non-local exit."
  `(miser-thread:with-mutex (,mutex)
     ,@body))

;;; Thread queries

(defun thread-alive-p (thread)
  "Return T if THREAD is still running."
  (miser-thread:thread-alive-p thread))
