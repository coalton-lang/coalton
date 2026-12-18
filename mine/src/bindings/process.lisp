;;;; process.lisp -- Miser subprocess bindings.
;;;;
;;;; Thin wrappers around miser-sys:run-program for use from Coalton
;;;; via the `lisp` escape hatch.

(in-package #:mine/bindings/process)

;;; Launcher resolution

(defun %argv0-has-directory-component-p (argv0)
  (or (position #\/ argv0)
      #+win32 (position #\\ argv0)
      #+win32 (position #\: argv0)))

(defun %resolve-reexec-program (argv0)
  "Return the executable name/path to use when re-executing mine."
  (if (%argv0-has-directory-component-p argv0)
      (handler-case
          (namestring (truename (pathname argv0)))
        (error () argv0))
      argv0))

(defun reexec-program ()
  "Return the launcher program to use when spawning another mine process.

Bare command names are left untouched so `run-program' can search PATH.
Only names that already contain a directory component are canonicalized."
  (%resolve-reexec-program
   (or (first miser-sys:*command-line*)
       (let ((exe (miser-sys:executable-pathname)))
         (and exe (namestring exe)))
       "mine")))

;;; Spawning

(defun spawn-subprocess (program args &key merge-stderr)
  "Spawn PROGRAM with ARGS as a child process.

PROGRAM is a pathname string; ARGS is a list of argument strings.
The child runs asynchronously (:wait nil).
  - stdin  is /dev/null (:input nil)
  - stdout is a readable stream (:output :stream)
  - stderr is a separate readable stream unless MERGE-STDERR is true

Returns the miser-sys:process object."
  (declare (type string program)
           (type list args))
  (miser-sys:run-program (cons program args)
                         :wait nil
                         :input nil
                         :output ':stream
                         :error (if merge-stderr ':output ':stream)
                         :search t))

;;; Queries

(defun process-alive-p (process)
  "Return T if PROCESS is still running, NIL otherwise."
  (miser-sys:process-alive-p process))

(defun process-exit-code (process)
  "Return the exit code of PROCESS, or NIL if it has not yet exited."
  (if (miser-sys:process-alive-p process)
      nil
      (miser-sys:process-exit-code process)))

;;; Control

(defun process-kill (process)
  "Terminate PROCESS and reap it once termination succeeds.
On Unix, sends SIGTERM first and escalates to SIGKILL after 1 second.
On Windows, terminates immediately."
  (when (miser-sys:process-kill process 15)
    #-win32
    (progn
      (loop :repeat 10
            :while (miser-sys:process-alive-p process)
            :do (sleep 0.1))
      (when (miser-sys:process-kill process 9)
        (miser-sys:process-wait process)))
    #+win32
    (miser-sys:process-wait process))
  (values))

(defun process-wait (process)
  "Non-blocking wait: check whether PROCESS has exited.
Returns T if the process has exited, NIL if still running."
  (not (miser-sys:process-alive-p process)))
