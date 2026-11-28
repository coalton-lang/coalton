;;;; Per-worker counters for an opt-in measurement of the sleep protocol.

(in-package #:coalton/threads/runtime)

(defvar *measure-worker-idle* nil
  "Collect idle statistics in pools created while this is true.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *idle-counter-names*
    '(:park-calls :ready-permits :waited-parks :condition-waits :condition-returns
      :condition-ticks :unparks :permit-grants
      :register-locks :register-ticks :leave-locks :leave-ticks
      :leave-after-pop :leave-after-pop-ticks
      :wake-one-locks :wake-one-ticks :wake-one-hits
      :spin-pauses :yields :claimed-jobs
      :idle-wakes :wake-jobs :wake-job-ticks :wake-reparks :wake-exits)))

(defstruct (idle-statistics (:copier nil) (:predicate nil))
  (counters (make-array (length *idle-counter-names*)
                        :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (*)) :read-only t)
  ;; Written and read under the parker mutex. Duplicate grants do not
  ;; overwrite the timestamp of the permit the worker will consume.
  (grant-tick 0 :type integer)
  ;; Owned by the worker. NIL, or the grant consumed by a waited park
  ;; in IDLE, not the timestamp of merely finding a candidate job.
  (pending-wake nil :type (or null integer)))

(defmacro idle-counter (statistics name)
  `(aref (idle-statistics-counters ,statistics)
         ,(or (position name *idle-counter-names*)
              (error "Unknown idle counter: ~S" name))))

(defmacro finish-idle-wake (statistics outcome)
  `(when (and ,statistics (idle-statistics-pending-wake ,statistics))
     (incf (idle-counter ,statistics ,outcome))
     (setf (idle-statistics-pending-wake ,statistics) nil)))

(defun note-claimed-job (s)
  (incf (idle-counter s :claimed-jobs))
  (let ((wake (idle-statistics-pending-wake s)))
    (when wake
      (incf (idle-counter s :wake-job-ticks) (- (get-internal-real-time) wake))
      (incf (idle-counter s :wake-jobs))
      (setf (idle-statistics-pending-wake s) nil))))
