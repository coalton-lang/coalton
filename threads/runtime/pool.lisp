;;;; pool.lisp
;;;;
;;;; Worker threads, the search for work, and the sleep protocol.
;;;;
;;;; Each worker owns a deque. A worker looking for work pops its own
;;;; deque, then steals from the other workers' deques, starting at a
;;;; random victim, and finally takes work injected by threads outside
;;;; the pool.
;;;;
;;;; Sleep protocol. Every worker is ACTIVE, SEARCHING or SLEEPING. A
;;;; worker that runs out of work searches for a while (spinning, then
;;;; yielding), then sleeps on its parker. Two counters, SEARCHING and
;;;; SLEEPING, make it cheap for producers of work to decide whether
;;;; anyone needs to be woken: a producer wakes a sleeper only if
;;;; nobody is searching. A searcher that finds work wakes up to two
;;;; sleepers, as in Rayon, so that the pool ramps up quickly when work
;;;; keeps appearing. The waker counts the woken worker as SEARCHING
;;;; on its behalf, which prevents a thundering herd. Only workers at
;;;; the top level of their stack count as SEARCHING: a worker waiting
;;;; for a job may not be able to run new work (see "Domains" in
;;;; job.lisp), so it must not stop producers from waking one that can.
;;;;
;;;; A worker about to sleep registers in an idle list and as SLEEPING,
;;;; stops counting as SEARCHING, issues a full fence, and looks for
;;;; work once more before parking. There are two idle lists: workers at
;;;; the top level of their stack can run any job, while workers waiting
;;;; for a job to complete can only run some (see "Domains" in
;;;; job.lisp), so wakeups prefer the former.
;;;;
;;;; Jobs that do not go into the deque of the worker creating them go
;;;; through queues: the injector, for fork-join jobs of the root domain
;;;; submitted from outside the pool, and the top-level queue, for the
;;;; tickets of futures (see job.lisp) and for tasks spawned into a
;;;; scope of another domain. The latter are also posted to the scope's
;;;; inbox, from which the scope's owner takes them while it waits.
;;;; Enqueuing is followed by a fence,
;;;; then by a look at the counters to wake a sleeping worker that can
;;;; run the job, so a queued job is either seen by such a worker about
;;;; to sleep or wakes one up. Pushes onto a worker's own deque fence
;;;; only when the deque was empty; a wakeup that is missed in a race
;;;; there costs parallelism but not progress, because the pushing
;;;; worker runs the job itself if nobody steals it.
;;;;
;;;; The pool has a fixed number of workers. A waiting worker that may
;;;; run none of the work there is sleeps: whatever it waits for is
;;;; either running on some worker, or within reach of a worker that
;;;; may run it, as explained under "Domains" in job.lisp.

(in-package #:coalton/threads/runtime)

(defconstant +search-rounds+ 64
  "Rounds of unsuccessful searching for work before a worker sleeps.")

(defconstant +spin-rounds+ 16
  "Rounds of searching during which a worker spins instead of yielding
its processor.")

(defstruct (worker (:constructor %make-worker (pool index rng phase))
                   (:copier nil)
                   (:predicate nil))
  (pool nil :read-only t)
  (index 0 :type fixnum :read-only t)
  (deque (make-deque) :type deque :read-only t)
  (parker (make-worker-parker pool index) :type parker :read-only t)
  ;; State of a xorshift random number generator, used to pick victims.
  (rng 1 :type (unsigned-byte 32))
  ;; The condition handlers and restarts in effect at the base of the
  ;; worker thread, as captured by BACKEND:CAPTURE-HANDLERS-AND-RESTARTS.
  ;; See RUN-CLAIMED-JOB.
  (base-handlers-and-restarts nil)
  (thread nil)
  ;; Where the worker is in the worker-around hook of its pool, if the
  ;; pool has one: :STARTING until the hook calls its thunk, :RUNNING
  ;; while the thunk runs jobs, then :FINISHED once the thunk returns,
  ;; :LEFT if the thunk was unwound before the pool shut down, or
  ;; :FAILED if the hook exited without calling the thunk. Workers of
  ;; pools without a hook are always :RUNNING. Written only by the
  ;; worker's own thread. See CALL-WORKER-AROUND.
  (phase :running :type (member :starting :running :finished :left :failed))
  ;; The first serious condition signaled by the hook outside its
  ;; thunk, or a Panic describing how the hook misbehaved, or NIL.
  ;; Written only by the worker's own thread.
  (failure nil))

(defmethod print-object ((worker worker) stream)
  (print-unreadable-object (worker stream :type t :identity t)
    (format stream "~D ~(~A~)" (worker-index worker) (worker-phase worker)))
  worker)

(backend:freeze-type worker)

(defvar *worker* nil
  "The worker running on the current thread, or NIL if the current
thread is not a worker.")

(declaim (type (or null worker) *worker*))

(defvar *around-worker* nil
  "The worker whose worker-around hook is running on the current thread,
outside the thunk of the hook, or NIL. There, *WORKER* is NIL, as the
thread runs no jobs.")

(declaim (type (or null worker) *around-worker*))

;;; The pool

(defstruct (pool (:constructor %make-pool (size worker-around))
                 (:copier nil)
                 (:predicate nil))
  (size 1 :type (integer 1 #.most-positive-fixnum) :read-only t)
  ;; The function designator called around the life of each worker, or
  ;; NIL. See SET-WORKER-COUNT.
  (worker-around nil :type (or function symbol) :read-only t)
  ;; Signaled once by each worker when its worker-around hook calls its
  ;; thunk or exits without doing so. See START-POOL.
  (ready (backend:make-semaphore :name "Coalton pool readiness")
   :type backend:semaphore :read-only t)
  ;; The SIZE workers, set once when the pool starts.
  (workers #() :type simple-vector)
  ;; Fork-join jobs of the root domain submitted by threads outside the
  ;; pool, which workers outside any future may run even while waiting.
  (injector (backend:make-queue :name "Coalton task injector") :read-only t)
  ;; Jobs that only workers at the top level of their stack take from
  ;; here: futures, and tasks spawned into a scope of another domain.
  (top-level-queue (backend:make-queue :name "Coalton top-level jobs") :read-only t)
  ;; Number of workers in the SEARCHING and SLEEPING states.
  (searching 0 :type backend:atomic-word)
  (sleeping 0 :type backend:atomic-word)
  ;; The sleeping workers, protected by IDLE-LOCK: those at the top
  ;; level of their stack, which can run any job, and those waiting for
  ;; a job to complete, which can only run some jobs.
  (idle-lock (backend:make-mutex :name "Coalton pool idle list") :read-only t)
  (idle-workers '() :type list)
  (idle-waiters '() :type list)
  (idle-statistics (when *measure-worker-idle*
                     (map-into (make-array size) #'make-idle-statistics))
                   :type (or null simple-vector) :read-only t)
  (shutdown nil :type boolean)
  ;; Special bindings established in every worker thread.
  (bindings '() :type list))

(defmethod print-object ((pool pool) stream)
  (print-unreadable-object (pool stream :type t :identity t)
    (format stream "~D worker~:P~:[~; shutdown~]"
            (pool-size pool)
            (pool-shutdown pool)))
  pool)

(backend:freeze-type pool)

(defun make-worker-parker (pool index)
  (let ((shards (pool-idle-statistics pool)))
    (make-parker (and shards (svref shards index)))))

(declaim (inline worker-pool* random-index notify-work push-local))

(defun worker-pool* (worker)
  (declare (type worker worker))
  (the pool (worker-pool worker)))

(defun random-index (worker limit)
  "A pseudo-random integer in [0, LIMIT), from WORKER's generator."
  (declare (type worker worker)
           (type (integer 1 #.most-positive-fixnum) limit))
  (let ((x (worker-rng worker)))
    (declare (type (unsigned-byte 32) x))
    (setf x (logxor x (ldb (byte 32 0) (ash x 13))))
    (setf x (logxor x (ash x -17)))
    (setf x (logxor x (ldb (byte 32 0) (ash x 5))))
    (setf (worker-rng worker) x)
    (mod x limit)))

;;; Running jobs

(defmacro with-base-environment ((worker) &body body)
  "Execute BODY with the condition handlers and restarts that are in
effect at the base of WORKER's thread, and with no deadline.

A worker executes jobs from its main loop, but also while it waits for
a job of its own to complete. In the latter case, the jobs it executes
belong to other computations, and must not see the handlers, restarts
and deadline of the computation that is waiting: otherwise a handler
there could catch a condition signaled by an unrelated task, or a task
could invoke a restart of a computation it knows nothing about."
  `(backend:with-handlers-and-restarts ((worker-base-handlers-and-restarts ,worker))
     (backend:without-deadline
       ,@body)))

(defun run-claimed-job (worker job)
  "Run JOB, which the current thread has claimed, on WORKER: in the base
environment of WORKER's thread, in the domain of JOB, and with an ABORT
restart that abandons JOB alone, rather than whatever computation
WORKER was in the middle of."
  (declare (type worker worker)
           (type job job))
  (with-base-environment (worker)
    (let ((*domain* (job-domain job)))
      (restart-case (run-job job (parker-statistics (worker-parker worker)))
        (abort ()
          :report "Abandon this task."
          nil))))
  (values))

(defun execute-job (worker job)
  "Run JOB on WORKER as by RUN-CLAIMED-JOB, unless another thread has
already claimed it. If JOB is the ticket of a future, run the future
instead, unless another thread has already claimed the future."
  (declare (type worker worker)
           (type job job))
  (when (claim-job job)
    (if (ticket-p job)
        (let ((future (ticket-future job)))
          (setf (ticket-future job) nil)
          (when (and future (claim-job future))
            (setf (future-ticket future) nil)
            (run-claimed-job worker future)))
        (run-claimed-job worker job)))
  (values))

;;; Finding work

(defun steal-work (worker acceptable-p)
  "Steal a job accepted by ACCEPTABLE-P, or any job if it is NIL, from
another worker of WORKER's pool. Returns NIL if there is none."
  (declare (type worker worker)
           (type (or null function) acceptable-p))
  (let* ((workers (pool-workers (worker-pool* worker)))
         (n (length workers)))
    (when (> n 1)
      (loop
        (let ((retry nil)
              (start (random-index worker n)))
          (dotimes (k n)
            (let* ((i (+ start k))
                   (victim (svref workers (if (>= i n) (- i n) i))))
              (unless (eq victim worker)
                (let ((item (deque-steal (worker-deque victim) acceptable-p)))
                  (cond ((or (null item) (eq item :refused)))
                        ((eq item :retry) (setf retry t))
                        (t (return-from steal-work item)))))))
          (unless retry
            (return nil)))))))

(defun take-from-queue (queue)
  "Dequeue the first job of QUEUE that no thread has claimed, discarding
claimed ones, or return NIL if there is none."
  (declare (type backend:queue queue))
  (loop
    (let ((job (backend:dequeue queue)))
      (when (or (null job) (not (job-claimed-p job)))
        (return job)))))

(defun find-work (worker)
  "Find a job for WORKER to run at the top level of its stack, where it
may run any job: its own newest job, else one stolen from another
worker, else one submitted from outside the pool, else one of the jobs
that only workers at the top level may run. Returns NIL if there is
none."
  (declare (type worker worker))
  (let ((deque (worker-deque worker))
        (pool (worker-pool* worker)))
    (loop
      (let ((job (or (deque-pop deque)
                     (steal-work worker nil)
                     (take-from-queue (pool-injector pool))
                     (take-from-queue (pool-top-level-queue pool)))))
        (cond ((null job)
               (return nil))
              ((job-claimed-p job)
               ;; A stale entry for a job that some thread has claimed
               ;; elsewhere.
               nil)
              (t
               (return job)))))))

(defun acceptable-while-waiting-p (job)
  "Should a worker that is waiting for a job steal JOB? Yes if it may run
JOB, and also if JOB is a stale entry for a job that some thread has
claimed, so as to discard it."
  (declare (type job job))
  (or (job-claimed-p job)
      (runnable-while-waiting-p job)))

(defun steal-while-waiting (worker)
  "Find a job that WORKER may run while it waits, elsewhere than in its
own deque: steal one, or else, outside any future, take one submitted
from outside the pool. Returns NIL if there is none."
  (declare (type worker worker))
  (loop
    (let ((job (or (steal-work worker #'acceptable-while-waiting-p)
                   (and (null *domain*)
                        (take-from-queue (pool-injector (worker-pool* worker)))))))
      (when (or (null job) (not (job-claimed-p job)))
        (return job)))))

(defun find-claimable-in-place (worker)
  "A job anywhere in the deques of WORKER's pool that WORKER, which is
waiting, may claim in place, or NIL. See CLAIMABLE-IN-PLACE-P."
  (declare (type worker worker))
  (let* ((workers (pool-workers (worker-pool* worker)))
         (n (length workers))
         (start (random-index worker n)))
    (dotimes (k n)
      (let* ((i (+ start k))
             (job (deque-find-if #'claimable-in-place-p
                                 (worker-deque (svref workers (if (>= i n) (- i n) i))))))
        (when job
          (return job))))))

(defun find-work-while-waiting (worker inbox)
  "Find a job that WORKER may run while it waits for a job to complete,
or return NIL: from its own deque, else from INBOX, the inbox of the
scope it waits for if any, else by stealing, else anywhere in a deque.
See \"Domains\" in job.lisp."
  (declare (type worker worker)
           (type (or null backend:queue) inbox))
  (let ((deque (worker-deque worker)))
    (flet ((elsewhere ()
             (or (and inbox (take-from-queue inbox))
                 (steal-while-waiting worker)
                 (find-claimable-in-place worker))))
      (loop
        ;; Look before popping: a job that we may not run must stay in
        ;; the deque, where the workers that may run it can find it.
        (let ((job (deque-peek-bottom deque)))
          (when (null job)
            (deque-release-stolen deque)
            (return (elsewhere)))
          (unless (or (job-claimed-p job)
                      (runnable-while-waiting-p job)
                      (not (job-helpable-p job)))
            ;; A fork-join job of an enclosing domain, belonging to a
            ;; computation lower on this worker's stack.
            (return (elsewhere)))
          ;; A thief may take the job meanwhile, and another waiting
          ;; worker may claim it in place.
          (let ((popped (deque-pop deque)))
            (cond ((null popped)
                   (return (elsewhere)))
                  ((job-claimed-p popped)
                   ;; A stale entry: discard it.
                   nil)
                  ((runnable-while-waiting-p popped)
                   (return popped))
                  ((not (job-helpable-p popped))
                   ;; A future that nobody has started: leave it to the
                   ;; workers at the top level, or to whoever awaits it.
                   (enqueue-top-level (worker-pool* worker) popped))
                  (t
                   ;; Not what we looked at; cannot happen, as only
                   ;; this worker pops. Put it back.
                   (deque-push deque popped)
                   (return (elsewhere))))))))))

(defun visible-work-p (worker waiting-p inbox)
  "True if there appeared to be work that WORKER could find: any work if
WAITING-P is false, or else work that it may run while it waits,
including in INBOX if non-NIL."
  (declare (type worker worker)
           (type (or null backend:queue) inbox))
  (let ((pool (worker-pool* worker)))
    (if waiting-p
        (or (and inbox (not (backend:queue-empty-p inbox)))
            (and (null *domain*)
                 (not (backend:queue-empty-p (pool-injector pool))))
            ;; Stale entries count as work, because there may be work
            ;; beneath them once they are discarded.
            (loop :for other :across (pool-workers pool)
              :thereis (if (eq other worker)
                           (let ((job (deque-peek-bottom (worker-deque other))))
                             (and job
                                  (or (acceptable-while-waiting-p job)
                                      ;; A future to pass on; see
                                      ;; FIND-WORK-WHILE-WAITING.
                                      (not (job-helpable-p job)))))
                           (let ((job (deque-peek-top (worker-deque other))))
                             (and job
                                  (acceptable-while-waiting-p job)))))
            (find-claimable-in-place worker))
        (or (not (backend:queue-empty-p (pool-injector pool)))
            (not (backend:queue-empty-p (pool-top-level-queue pool)))
            (loop :for other :across (pool-workers pool)
                  :thereis (deque-maybe-non-empty-p (worker-deque other)))))))

;;; Waking and sleeping

(defmacro with-idle-lock ((pool statistics count ticks &optional (delay (gensym "DELAY"))) &body body)
  (let ((start (gensym "START")))
    `(let ((,start (and ,statistics (get-internal-real-time))))
       (backend:with-mutex ((pool-idle-lock ,pool))
         (let ((,delay (and ,start (- (get-internal-real-time) ,start))))
           (when ,delay
             (incf (idle-counter ,statistics ,ticks) ,delay)
             (incf (idle-counter ,statistics ,count)))
           ,@body)))))

(declaim (inline wake-one-statistics))
(defun wake-one-statistics (pool)
  ;; Only the idle-list mutex protects the WAKE-ONE counters. Stripe
  ;; outside callers over the same shards without retaining their threads.
  (let ((shards (pool-idle-statistics pool)))
    (when shards
      (let ((caller *worker*))
        (svref shards (if (and caller (eq pool (worker-pool caller)))
                          (worker-index caller)
                          (mod (sxhash (backend:current-thread)) (length shards))))))))

(defun wake-one (pool &optional top-level-only)
  "Wake one sleeping worker of POOL, preferring one at the top level of
its stack, which can run any job, and counting it as searching. If
TOP-LEVEL-ONLY, wake only such a worker. Returns true if a worker was
woken."
  (declare (type pool pool))
  ;; A worker taken out of the idle list must be unparked.
  (backend:uninterruptibly
    (let* ((s (wake-one-statistics pool))
           (worker (with-idle-lock (pool s :wake-one-locks :wake-one-ticks)
                     (let ((worker (pop (pool-idle-workers pool))))
                       (cond (worker
                              (backend:atomic-incf (pool-searching pool)))
                             ((not top-level-only)
                              (setf worker (pop (pool-idle-waiters pool)))))
                       (when worker
                         (backend:atomic-decf (pool-sleeping pool))
                         (when s (incf (idle-counter s :wake-one-hits))))
                       worker))))
      (when worker
        (unpark (worker-parker worker))
        t))))

(defun notify-work (pool)
  "Called after pushing a job onto a deque of POOL: wake a sleeping
worker if no worker at the top level is searching."
  (declare (type pool pool))
  (when (and (zerop (pool-searching pool))
             (plusp (pool-sleeping pool)))
    (wake-one pool))
  (values))

(defun wake-helpers (pool)
  "Called by a worker of POOL that found work after searching. Work tends
to come in bursts, so wake up to two sleeping workers to help, as Rayon
does: workers then come out of sleep in a tree rather than in a chain."
  (declare (type pool pool))
  (dotimes (i 2)
    (when (plusp (pool-sleeping pool))
      (wake-one pool)))
  (values))

(defun idle (worker job registered inbox)
  "Called when WORKER found no work. Search for work, and sleep if none
turns up, until either some job has been executed, JOB (if non-NIL) has
completed, or (if JOB is NIL) the pool is shutting down. If JOB is
non-NIL, WORKER is waiting for JOB, and looks only for work that it may
run while waiting, including in INBOX if non-NIL.

REGISTERED tells whether WORKER's parker is already registered as a
waiter of JOB. Returns the updated value of REGISTERED.

Interrupts can only unwind IDLE while it runs a job, pauses between two
searches, or sleeps, and deadlines only while it runs a job. Either way,
WORKER leaves the sleep protocol properly."
  (declare (type worker worker)
           (type (or null job) job)
           (type (or null backend:queue) inbox))
  (let* ((pool (worker-pool* worker))
         (parker (worker-parker worker))
         (s (parker-statistics parker))
         (waiting-p (not (null job)))
         ;; :SEARCHING while WORKER counts as searching, which only
         ;; workers at the top level do, :ASLEEP while it is in an idle
         ;; list, and NIL otherwise: what to undo on exit.
         (state nil))
    (labels ((finished-p ()
               (if job
                   (job-done-p job)
                   (pool-shutdown pool)))
             (find-some-work ()
               (if job
                   (find-work-while-waiting worker inbox)
                   (find-work worker)))
             (note-rounds (n)
               ;; Count each batch once, not on every unsuccessful probe.
               (when s
                 (incf (idle-counter s :spin-pauses) (min n +spin-rounds+))
                 (incf (idle-counter s :yields) (max 0 (- n +spin-rounds+)))))
             (leave-idle-list ()
               ;; Returns true if WORKER was still in its idle list, and
               ;; false if a waker took it out (counting it as searching,
               ;; at the top level).
               (with-idle-lock (pool s :leave-locks :leave-ticks delay)
                 (let ((list (if waiting-p
                                 (pool-idle-waiters pool)
                                 (pool-idle-workers pool))))
                   (cond ((member worker list :test #'eq)
                          (setf list (delete worker list :test #'eq))
                          (if waiting-p
                              (setf (pool-idle-waiters pool) list)
                              (setf (pool-idle-workers pool) list))
                          (backend:atomic-decf (pool-sleeping pool))
                          t)
                         (t
                          (when delay
                            (incf (idle-counter s :leave-after-pop))
                            (incf (idle-counter s :leave-after-pop-ticks) delay))
                          nil))))))
      (declare (inline finished-p find-some-work note-rounds))
      (backend:uninterruptibly
        (unwind-protect
             (progn
               (unless waiting-p
                 (backend:atomic-incf (pool-searching pool))
                 (setf state :searching))
               (loop
                 (dotimes (round +search-rounds+)
                   (when (finished-p)
                     (note-rounds round)
                     (return-from idle registered))
                   (let ((found (find-some-work)))
                     (when found
                       (note-rounds round)
                       (when (eq state :searching)
                         (backend:atomic-decf (pool-searching pool))
                         (setf state nil))
                       (wake-helpers pool)
                       (backend:with-local-interrupts
                         (execute-job worker found))
                       (return-from idle registered)))
                   (backend:with-local-interrupts
                     (if (< round +spin-rounds+)
                         (backend:spin-pause)
                         (backend:thread-yield))))
                 ;; Go to sleep.
                 (note-rounds +search-rounds+)
                 (with-idle-lock (pool s :register-locks :register-ticks)
                   (cond (waiting-p
                          (push worker (pool-idle-waiters pool)))
                         (t
                          (push worker (pool-idle-workers pool))
                          (backend:atomic-decf (pool-searching pool))))
                   (backend:atomic-incf (pool-sleeping pool))
                   (setf state :asleep))
                 (when (and job (not registered))
                   (setf registered (add-job-waiter job parker)))
                 (setf (parker-asleep parker) t)
                 ;; Producers of work make it visible, fence, then look
                 ;; at the sleep counters, and at the waiters of the job
                 ;; that the work is for; so either they see us asleep,
                 ;; or we see the work.
                 (backend:full-fence)
                 (unless (or (finished-p) (visible-work-p worker waiting-p inbox))
                   (finish-idle-wake s :wake-reparks)
                   (let ((wake (backend:with-local-interrupts (park parker))))
                     (when (and s wake)
                       (incf (idle-counter s :idle-wakes))
                       (setf (idle-statistics-pending-wake s) wake))))
                 ;; Awake: search again. Unless a waker took us out of
                 ;; the idle list, counting us as searching, do both.
                 (setf (parker-asleep parker) nil)
                 (let ((listed (leave-idle-list)))
                   (cond (waiting-p
                          (setf state nil))
                         (t
                          (when listed
                            (backend:atomic-incf (pool-searching pool)))
                          (setf state :searching))))))
          (case state
            (:searching
             (backend:atomic-decf (pool-searching pool)))
            (:asleep
             (setf (parker-asleep parker) nil)
             (unless (or (leave-idle-list) waiting-p)
               (backend:atomic-decf (pool-searching pool))))))))))

(defmacro with-wake-observation ((worker) &body body)
  ;; A candidate can lose its claim, so a wake can outlast an IDLE
  ;; invocation. Follow it through the enclosing search, but not back
  ;; into the computation that was waiting. Only a measured search
  ;; needs an extra cleanup on nonlocal exit.
  (let ((search (gensym "SEARCH"))
        (s (gensym "STATISTICS")))
    `(flet ((,search () ,@body))
       (let ((,s (parker-statistics (worker-parker ,worker))))
         (if ,s
             (unwind-protect (,search) (finish-idle-wake ,s :wake-exits))
             (,search))))))

(defun wait-for-job (worker job &optional inbox)
  "Run other work on WORKER, as permitted while waiting, until JOB has
completed. INBOX, if non-NIL, is the inbox of the scope whose latch is
JOB."
  (declare (type worker worker)
           (type job job)
           (type (or null backend:queue) inbox))
  (with-wake-observation (worker)
    (let ((registered nil))
      (loop :until (job-done-p job)
            :do (let ((found (find-work-while-waiting worker inbox)))
                  (if found
                      (execute-job worker found)
                      (setf registered (idle worker job registered inbox)))))))
  ;; Whatever JOB did must be visible to the caller.
  (backend:acquire-fence)
  (values))

;;; Submitting work

(defun push-local (worker job)
  "Push JOB onto WORKER's own deque, waking a sleeping worker if needed."
  (declare (type worker worker)
           (type job job))
  (when (deque-push (worker-deque worker) job)
    ;; The deque was empty, so idle workers may be going to sleep
    ;; without having seen any work here. Make the push visible before
    ;; reading the sleep counters.
    (backend:full-fence))
  (notify-work (worker-pool* worker)))

(defun inject (pool job)
  "Add JOB, a fork-join job of the root domain submitted from outside
POOL, to its injection queue, waking a sleeping worker if any."
  (declare (type pool pool)
           (type job job))
  (backend:enqueue job (pool-injector pool))
  (backend:full-fence)
  (when (plusp (pool-sleeping pool))
    (wake-one pool))
  (values))

(defun discard-stale-jobs (queue)
  "Discard the jobs at the head of QUEUE that some thread has claimed
elsewhere, moving the first one that nobody has claimed to the back of
QUEUE. Called before adding a job to a queue whose entries go stale when
their jobs run elsewhere, so that stale entries do not pile up while
nobody takes jobs from the queue."
  (declare (type backend:queue queue))
  (loop
    (let ((job (backend:dequeue queue)))
      (cond ((null job)
             (return))
            ((not (job-claimed-p job))
             (backend:enqueue job queue)
             (return)))))
  (values))

(defun enqueue-top-level (pool job)
  "Add JOB to POOL's queue of jobs that only workers at the top level of
their stack take, waking a sleeping such worker if there is one."
  (declare (type pool pool)
           (type job job))
  ;; Entries can go stale while waiting in the queue, when somebody runs
  ;; their job elsewhere; workers at the top level discard them, but may
  ;; be busy for a long time. Bound their number.
  (discard-stale-jobs (pool-top-level-queue pool))
  (backend:enqueue job (pool-top-level-queue pool))
  (backend:full-fence)
  (when (plusp (pool-sleeping pool))
    (wake-one pool t))
  (values))

;;; Worker threads

(defun worker-loop (worker)
  "Execute jobs until the pool of WORKER shuts down."
  (declare (type worker worker))
  (with-wake-observation (worker)
    (let ((pool (worker-pool* worker)))
      (loop
        (let ((job (find-work worker)))
          (cond (job
                 (execute-job worker job))
                ((pool-shutdown pool)
                 ;; Look once more, now that the shutdown is visible: a
                 ;; job submitted before the shutdown began must not be
                 ;; left behind.
                 (backend:full-fence)
                 (let ((job (find-work worker)))
                   (if job
                       (execute-job worker job)
                       (return))))
                (t
                 (idle worker nil nil nil)))))))
  (values))

(defun run-worker (worker)
  "Execute jobs on WORKER, in the current thread, until its pool shuts
down. Invoking the ABORT restart established here abandons whatever the
worker was doing and returns to its loop."
  (declare (type worker worker))
  (loop
    (with-simple-restart (abort "Abandon the current task and return to the Coalton worker loop.")
      (setf (worker-base-handlers-and-restarts worker)
            (backend:capture-handlers-and-restarts))
      (worker-loop worker)
      (return)))
  (values))

(defun make-panic (format-control &rest arguments)
  "A Coalton Panic whose message is FORMAT-CONTROL applied to ARGUMENTS,
which is not signaled."
  (make-condition 'coalton/classes:panic
                  :message (apply #'format nil format-control arguments)))

(defun record-worker-failure (worker condition)
  "Record CONDITION as the failure of WORKER, unless one was recorded
already."
  (declare (type worker worker))
  (unless (worker-failure worker)
    (setf (worker-failure worker) condition))
  (values))

(defun debug-worker-around-error (condition)
  "Invoke the debugger on CONDITION, offering to transfer it to the thread
starting or stopping the pool."
  (restart-case (invoke-debugger condition)
    (transfer-error ()
      :report "Transfer the condition to the thread starting or stopping the pool."
      nil)))

(defun call-worker-around (worker around)
  "Call AROUND, the worker-around hook of the pool of WORKER, with the
index of WORKER and a thunk that runs WORKER until the pool shuts down.
Record in WORKER how the hook behaved and any serious condition that it
did not handle outside its thunk, and signal the readiness semaphore of
the pool once, when the hook calls its thunk or exits without doing so.

The thunk runs WORKER with the special bindings that AROUND established,
but with the condition handlers and restarts in effect here, which are
those of a worker without a hook. Otherwise a task could unwind the
thunk by invoking a restart of AROUND, or by signaling a condition that
AROUND handles, and leave the pool without its worker."
  (declare (type worker worker)
           (type (or function symbol) around))
  (let ((pool (worker-pool* worker))
        (thread (backend:current-thread))
        (base (backend:capture-handlers-and-restarts)))
    ;; The phase changes below, and the signal of readiness, must not be
    ;; skipped by an interrupt that unwinds the thread: the thread
    ;; starting the pool would wait forever.
    (flet ((thunk ()
             (unless (eq thread (backend:current-thread))
               (panic "The thunk of a worker-around hook must be called by the worker thread that it was passed to."))
             (unless (eq :starting (worker-phase worker))
               (panic "The thunk of a worker-around hook must be called only once."))
             ;; A failure recorded by now is a serious condition that the
             ;; hook did not handle, and a cleanup of the hook calls the
             ;; thunk as it unwinds: return at once, so that the pool
             ;; does not start.
             (unless (worker-failure worker)
               (let ((finished nil))
                 (backend:uninterruptibly
                   (setf (worker-phase worker) :running)
                   (backend:signal-semaphore (pool-ready pool))
                   (unwind-protect
                        (backend:with-handlers-and-restarts (base)
                          (backend:with-local-interrupts
                            (let ((*worker* worker)
                                  (*around-worker* nil))
                              (run-worker worker))
                            (setf finished t)))
                     (cond (finished
                            (setf (worker-phase worker) :finished))
                           (t
                            (record-worker-failure
                             worker
                             (make-panic "Worker ~D stopped running tasks before its pool shut down, because the thunk of its worker-around hook was unwound."
                                         (worker-index worker)))
                            (setf (worker-phase worker) :left)))))))
             (values)))
      (backend:uninterruptibly
        (unwind-protect
             (backend:with-local-interrupts
               (block capture
                 ;; The outermost handler of the hook, which the thunk
                 ;; hides from the worker, as it does the hook's handlers.
                 (handler-bind ((serious-condition
                                  (lambda (condition)
                                    (when *debug-tasks*
                                      (debug-worker-around-error condition))
                                    (record-worker-failure worker condition)
                                    (return-from capture))))
                   (funcall around (worker-index worker) #'thunk))))
          (when (eq :starting (worker-phase worker))
            (record-worker-failure
             worker
             (make-panic "The worker-around hook of worker ~D exited without calling its thunk."
                         (worker-index worker)))
            (setf (worker-phase worker) :failed)
            (backend:signal-semaphore (pool-ready pool))))))
    (values)))

(defun worker-main (worker)
  (declare (type worker worker))
  (let ((pool (worker-pool* worker)))
    (with-bindings ((pool-bindings pool))
      (let ((around (pool-worker-around pool)))
        (cond (around
               ;; Outside its thunk, the hook may not use the pool, which
               ;; parallel operations check through *AROUND-WORKER* as if
               ;; the thread were not a worker: see %START-GLOBAL-POOL.
               (let ((*around-worker* worker))
                 (call-worker-around worker around)))
              (t
               (let ((*worker* worker))
                 (run-worker worker)))))))
  (values))

(defun worker-seed (index)
  "A non-zero xorshift seed for the worker numbered INDEX."
  (let ((seed (ldb (byte 32 0) (* 2654435761 (1+ index)))))
    (if (zerop seed) 1 seed)))

(defun start-worker-thread (worker)
  "Start the thread of WORKER, and return it."
  (declare (type worker worker))
  (backend:make-thread (lambda () (worker-main worker))
                       :name (format nil "Coalton worker ~D" (worker-index worker))))

(defun stop-pool (pool)
  "Ask the workers of POOL to exit once no work is left, and wait for
them to do so."
  (declare (type pool pool))
  (setf (pool-shutdown pool) t)
  (backend:full-fence)
  (let ((workers (pool-workers pool)))
    (loop :for worker :across workers
          :do (unpark (worker-parker worker)))
    (loop :for worker :across workers
          :for thread := (worker-thread worker)
          :when thread
            :do (backend:join-thread thread)))
  (values))

(defun start-pool (size worker-around)
  "Create a pool of SIZE workers and start their threads, which call
WORKER-AROUND around their lives unless it is NIL (see
SET-WORKER-COUNT). Wait until every worker's hook has called its thunk,
then return the pool and NIL. If a hook exits without calling its thunk,
stop the pool instead, and return NIL and the failure of the first such
worker."
  (declare (type (integer 1 #.most-positive-fixnum) size)
           (type (or function symbol) worker-around))
  (let ((pool (%make-pool size worker-around))
        (workers (make-array size))
        (phase (if worker-around :starting :running)))
    (dotimes (i size)
      (setf (svref workers i) (%make-worker pool i (worker-seed i) phase)))
    (setf (pool-workers pool) workers
          (pool-bindings pool) (capture-standard-bindings))
    (let ((started nil))
      (unwind-protect
           (progn
             (loop :for worker :across workers
                   :do (setf (worker-thread worker) (start-worker-thread worker)))
             (when worker-around
               (dotimes (i size)
                 (backend:wait-on-semaphore (pool-ready pool))))
             (setf started t))
        (unless started
          ;; An expired deadline would end the wait for the workers at once.
          (backend:without-deadline
            (stop-pool pool)))))
    (let ((failure (loop :for worker :across workers
                         :when (eq :failed (worker-phase worker))
                           :return (worker-failure worker))))
      (cond (failure
             (backend:without-deadline
               (stop-pool pool))
             (values nil failure))
            (t
             (values pool nil))))))

;;; The global pool

(backend:defglobal **pool** nil
  "The pool used by all Coalton parallel operations, started on first use.")

(backend:defglobal **pool-lock** (backend:make-mutex :name "Coalton global pool")
  "Protects changes to **POOL**, **CONFIGURED-WORKER-COUNT** and
**CONFIGURED-WORKER-AROUND**.")

(backend:defglobal **configured-worker-count** nil
  "The size of pools started from now on, or NIL for the default.")

(backend:defglobal **configured-worker-around** nil
  "The worker-around hook of pools started from now on, or NIL.")

(declaim (type (or null pool) **pool**)
         (type (or null (integer 1 #.most-positive-fixnum)) **configured-worker-count**)
         (type (or function symbol) **configured-worker-around**))

(defun check-pool-use ()
  "Panic if the current thread runs a worker-around hook outside its
thunk, where the hook must not use the pool."
  (when *around-worker*
    (panic "A worker-around hook cannot use the Coalton worker pool outside its thunk.")))

(declaim (inline ensure-pool))

(defun %start-global-pool ()
  ;; ENSURE-POOL sends hooks here whenever they use the pool outside
  ;; their thunks, even if **POOL** is set: the pool of their worker may
  ;; be stopping, or running on without their worker, or starting, in
  ;; which case the starting thread holds **POOL-LOCK** until every hook
  ;; has called its thunk.
  (check-pool-use)
  (let ((pool nil)
        (failure nil))
    (backend:with-mutex (**pool-lock**)
      (setf pool **pool**)
      (unless pool
        (setf (values pool failure)
              (start-pool (or **configured-worker-count** (default-worker-count))
                          **configured-worker-around**))
        (setf **pool** pool)))
    (when failure
      (error failure))
    pool))

(defun ensure-pool ()
  "The global pool, started if necessary."
  (or (and (not *around-worker*) **pool**)
      (%start-global-pool)))

(defun measure-worker-idle (thunk)
  "Run THUNK with the global pool and return a plist of counter deltas.
Call outside the workers, before first use of the pool or with an
already measured pool. THUNK must not replace or shut down the pool.
The pool remains measured until shut down. See threads/README.md."
  (when *worker*
    (error "Measure worker idle time from outside the pool."))
  (let* ((*measure-worker-idle* t)
         (pool (ensure-pool))
         (shards (pool-idle-statistics pool)))
    (unless shards
      (error "The pool is already running without idle counters. Shut it down before measuring."))
    (flet ((totals ()
             (let ((sum (make-array (length *idle-counter-names*) :initial-element 0)))
               (loop :for shard :across shards
                     :do (map-into sum #'+ sum (idle-statistics-counters shard)))
               sum)))
      (let ((before (totals))
            (wall (get-internal-real-time))
            (cpu (get-internal-run-time)))
        (funcall thunk)
        (let ((elapsed (- (get-internal-real-time) wall))
              (cpu-used (- (get-internal-run-time) cpu)))
          (unless (eq pool **pool**)
            (error "The worker pool changed during the measurement."))
          (list* :workers (pool-size pool) :ticks-per-second internal-time-units-per-second
                 :wall-ticks elapsed :cpu-ticks cpu-used
                 (loop :for name :in *idle-counter-names*
                       :for old :across before :for new :across (totals)
                       :append (list name (- new old)))))))))

(defun submit-from-outside (job)
  "Submit JOB to the global pool from a thread that is not a worker."
  (declare (type job job))
  (loop
    (let ((pool (ensure-pool)))
      (if (job-helpable-p job)
          (inject pool job)
          (enqueue-top-level pool job))
      ;; A pool that is shutting down may have no workers left to see
      ;; JOB. If no worker has claimed JOB, take it back and submit it to
      ;; the next pool. (A stale copy left in the old pool is harmless:
      ;; whoever claims the job first runs it.)
      (unless (and (pool-shutdown pool) (claim-job job))
        (return))
      (setf (job-claim job) 0)))
  (values))

(defun submit (job)
  "Schedule JOB, the ticket of a future (see SPAWN-FUTURE), on the global
pool. May be called from any thread."
  (declare (type job job))
  (let ((worker *worker*))
    (cond (worker
           ;; A worker that spawns futures and awaits them as they finish
           ;; may never pop its deque, which is where the slots of jobs
           ;; that thieves took are cleared otherwise.
           (deque-release-stolen (worker-deque worker))
           (push-local worker job))
          (t
           (submit-from-outside job))))
  (values))

(defun worker-count ()
  "The number of workers of the global pool, whether or not it has
been started yet. In a worker or its worker-around hook, the number of
workers of the worker's own pool, even while SET-WORKER-COUNT stops
that pool, so that CURRENT-WORKER-INDEX is always less than this number."
  (let ((worker (or *worker* *around-worker*))
        (pool **pool**))
    (cond (worker
           (pool-size (worker-pool* worker)))
          (pool
           (pool-size pool))
          (t
           (or **configured-worker-count** (default-worker-count))))))

(defun shutdown ()
  "Stop the global pool, waiting for its workers to finish all
submitted work and exit. The next parallel operation starts a new
pool. Must not be called from a worker, nor while other threads are
waiting for parallel work.

Once the pool has stopped, if the worker-around hook of some worker
signaled a serious condition that it did not handle, or its thunk was
unwound before the pool shut down, signal the failure of the first such
worker."
  (when (or *worker* *around-worker*)
    (panic "The Coalton worker pool cannot be shut down from one of its own workers."))
  (let ((pool (backend:with-mutex (**pool-lock**)
                (shiftf **pool** nil))))
    (when pool
      (stop-pool pool)
      (let ((failure (loop :for worker :across (pool-workers pool)
                           :thereis (worker-failure worker))))
        (when failure
          (error failure)))))
  (values))

(defun set-worker-count (count &key worker-around)
  "Use COUNT workers for parallel work from now on, or the default number
if COUNT is NIL. Stops the global pool if it is running, which signals
any failure of its worker-around hook, as SHUTDOWN does; the next
parallel operation starts a pool of the new size.

WORKER-AROUND, unless it is NIL, is a function designator for the
worker-around hook of the pools started from now on. Each worker calls
it once, in its own thread, with the index of the worker and a thunk,
which the hook must call exactly once, from that thread. The thunk runs
the worker's tasks until the pool shuts down, then returns. The hook can
thus bind special variables, which tasks see, or pin the thread to a
processor, before calling the thunk, and free resources afterwards. It
runs with *STANDARD-OUTPUT*, *ERROR-OUTPUT* and *TRACE-OUTPUT* bound as
for tasks, and with CURRENT-WORKER-INDEX returning its index. Tasks see
the condition handlers and restarts of a worker without a hook, rather
than those that the hook establishes, through which they could
otherwise unwind the thunk.

Outside its thunk, the hook may inspect a future but must not submit or
wait for pool work, wait for threads that use the pool, or stop or
resize it. AWAIT-FUTURE signals a Panic if the future is still pending.
The operation that starts a pool waits until every hook has called its
thunk; if one signals a serious condition that it does not handle, or
exits without calling its thunk, that operation stops the partial pool
and signals the failure.
Failures that occur later are signaled when the pool is stopped (see
SHUTDOWN). So is the unwinding of a thunk before then, by terminating
its thread or by a deliberate non-local exit to the hook, such as a
throw to a catch tag of the hook, which is not supported: the pool runs
on without the worker, so if it was the only one, later parallel
operations wait forever."
  (unless (typep count '(or null (integer 1 #.most-positive-fixnum)))
    (panic "The number of workers must be a positive integer, not ~S." count))
  (unless (typep worker-around '(or function symbol))
    (panic "A worker-around hook must be a function designator or NIL, not ~S." worker-around))
  (when (or *worker* *around-worker*)
    (panic "The Coalton worker pool cannot be resized from one of its own workers."))
  (backend:with-mutex (**pool-lock**)
    (setf **configured-worker-count** count
          **configured-worker-around** worker-around))
  (shutdown)
  (values))

(defun current-worker-index ()
  "The index of the worker running the current thread, in [0, (WORKER-COUNT)),
or NIL if the current thread is not a worker. A worker-around hook gets
the index of its worker, inside and outside its thunk."
  (let ((worker (or *worker* *around-worker*)))
    (and worker (worker-index worker))))

;;; An image cannot be saved while threads other than the main thread
;;; are running. The pool is restarted on first use after the image is
;;; loaded.

(defun shutdown-before-save ()
  (shutdown))

(backend:register-image-save-hook 'shutdown-before-save)
