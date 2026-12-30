;;;; fetch-deps.lisp -- Fetch and patch pinned Common Lisp dependencies for mine.
;;;;
;;;; Run with:
;;;;   miser mine/ci/fetch-deps.lisp [DEST-DIR]
;;;;
;;;; Uses MINE_DEPS_DIR if DEST-DIR is not passed on the command line,
;;;; defaulting to mine/.deps/.  Idempotent: already-fetched dependencies
;;;; whose commit and patch match are skipped.

(defpackage #:mine/ci/fetch-deps
  (:use #:cl))

(in-package #:mine/ci/fetch-deps)

(defparameter *dependencies*
  '(("acclimation"
     "https://github.com/robert-strandh/Acclimation.git"
     "9339b92e16e6a6784488f8bac82c189ae4bab4aa")
    ("alexandria"
     "https://gitlab.common-lisp.net/alexandria/alexandria.git"
     "f283e25efbe9f4323419a138b22ad2fc027f6641")
    ("babel"
     "https://github.com/cl-babel/babel.git"
     "4eaf3f228be4f6860ccc0b0fbb4c1781a1ee6597")
    ;; cffi/cffi#447 supplies Miser's native structure-by-value backend.
    ("cffi"
     "https://github.com/stylewarning/cffi.git"
     "c6d5c5b406de4d9625ba6058e9397ce2eb8749ca")
    ("closer-mop"
     "https://codeberg.org/pcostanza/closer-mop.git"
     "497c94b0a269a94cf1251f3cd3e9b3b51859e170")
    ("computable-reals"
     "https://github.com/stylewarning/computable-reals.git"
     "607a5d5b95387c06f92a661aa5562a7be0f5cad8")
    ("concrete-syntax-tree"
     "https://github.com/s-expressionists/Concrete-Syntax-Tree.git"
     "f79dab6b6d14000259449c169b501cc6398b3f54")
    ("documentation-utils"
     "https://codeberg.org/shinmera/documentation-utils.git"
     "cd5b506c7aa555dea0cc0785f36256348c9e839d")
    ("eclector"
     "https://github.com/s-expressionists/Eclector.git"
     "1088a7998f0d205da12ff48de7238b1008a31792")
    ("float-features"
     "https://codeberg.org/shinmera/float-features.git"
     "ee189527ac587756c231ed3ddb1cb0a7238dc2eb")
    ("mgl-pax"
     "https://github.com/melisgl/mgl-pax.git"
     "e92fff5f9fdce2bcedc5303b27eddc6188616ac6")
    ("named-readtables"
     "https://github.com/melisgl/named-readtables.git"
     "d1978a418fa851471b9948eb486404c849d40b5d")
    ("trivial-features"
     "https://github.com/trivial-features/trivial-features.git"
     "828246a1c1efdcad94c1ba2f2a210bb9cb4cde3e")
    ("trivial-garbage"
     "https://github.com/trivial-garbage/trivial-garbage.git"
     "f0663f7b0c900ed78ac19f6db306e7c6cac999fd")
    ("trivial-gray-streams"
     "https://github.com/trivial-gray-streams/trivial-gray-streams.git"
     "257d73ec36958beb7d49eba5567d5409827197b7")
    ("trivial-indent"
     "https://codeberg.org/shinmera/trivial-indent.git"
     "b181b48c7e311f6c5e84421909d5abce2db5b618")))

(defun %ensure-directory-pathname (path)
  (let ((s (namestring (pathname path))))
    (cond
      ((and (plusp (length s))
            (member (char s (1- (length s))) '(#\/ #\\) :test #'char=))
       (pathname s))
      (t
       (pathname (concatenate 'string s "/"))))))

(defun %ci-directory ()
  (make-pathname :name nil :type nil :version nil
                 :defaults (or *load-truename* *default-pathname-defaults*)))

(defun %mine-directory ()
  (truename (merge-pathnames "../" (%ci-directory))))

(defun %target-root ()
  (let ((arg (first (miser-sys:program-arguments)))
        (env (miser-sys:getenv "MINE_DEPS_DIR"))
        (cwd (truename #P"./")))
    (cond
      ((and arg (plusp (length arg)))
       (%ensure-directory-pathname (merge-pathnames (%ensure-directory-pathname arg) cwd)))
      ((and env (plusp (length env)))
       (%ensure-directory-pathname (merge-pathnames (%ensure-directory-pathname env) cwd)))
      (t
       (merge-pathnames ".deps/" (%mine-directory))))))

(defun %directory-entries (dir)
  (when (probe-file dir)
    (directory (merge-pathnames (make-pathname :name ':wild :type ':wild) dir))))

(defun %directory-nonempty-p (dir)
  (not (null (%directory-entries dir))))

(defun %ensure-managed-root (root)
  (let ((marker (merge-pathnames ".mine-deps-root" root)))
    (when (and (%directory-nonempty-p root)
               (not (probe-file marker)))
      (error "Refusing to modify non-empty directory ~A (missing .mine-deps-root marker). ~
              Pass a fresh directory for MINE_DEPS_DIR/DEST-DIR."
             (miser-sys:native-namestring root :as-file t)))
    (ensure-directories-exist marker)
    (unless (probe-file marker)
      (with-open-file (out marker :direction ':output :external-format ':utf-8
                                  :if-exists ':supersede :if-does-not-exist ':create)
        (write-line "managed by mine/ci/fetch-deps.lisp" out)))))

(defun %read-file-string (path)
  (with-open-file (in path :direction ':input :external-format ':utf-8
                           :if-does-not-exist nil)
    (when in
      (with-output-to-string (out)
        (let ((buf (make-string 4096)))
          (loop :for n = (read-sequence buf in)
                :while (plusp n)
                :do (write-string buf out :end n)))))))

(defun %read-state (path)
  (with-open-file (in path :direction ':input :external-format ':utf-8
                           :if-does-not-exist nil)
    (when in
      (ignore-errors
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (read in nil nil)))))))

(defun %write-state (path state)
  (with-open-file (out path :direction ':output :external-format ':utf-8
                            :if-exists ':supersede :if-does-not-exist ':create)
    (with-standard-io-syntax
      (prin1 state out)
      (terpri out))))

(defun %run-git (directory args &key (errorp t) quiet)
  (let* ((cmd (list* "git"
                     "-c" "core.autocrlf=false"
                     "-c" "core.eol=lf"
                     "-C" (miser-sys:native-namestring directory :as-file t)
                     args))
         (proc (miser-sys:run-program cmd :wait t :search t
                                          :output (unless quiet t)
                                          :error (unless quiet t)))
         (code (miser-sys:process-exit-code proc)))
    (when (and errorp (not (eql code 0)))
      (error "Command failed (exit ~S): ~{~A~^ ~}" code cmd))
    (eql code 0)))

(defun %fetch-commit (dir url commit)
  "Fetch COMMIT from URL into DIR, retrying transient network/server errors."
  (loop :for attempt :from 1 :to 5
        :for delay := 3 :then (* delay 2)
        :do (when (or (%run-git dir (list "fetch" "--depth" "1" "--no-tags" url commit)
                                :errorp nil)
                      (%run-git dir (list "fetch" "--no-tags" url)
                                :errorp nil))
              (return t))
            (when (= attempt 5)
              (error "Failed to fetch ~A from ~A after ~D attempts" commit url attempt))
            (format *error-output* "~&;; [retrying]   ~A (attempt ~D/5 in ~Ds)~%"
                    url (1+ attempt) delay)
            (force-output *error-output*)
            (sleep delay)))

(defun %fetch-one (root patches-dir name url commit)
  (let* ((dir (merge-pathnames (concatenate 'string name "/") root))
         (patch-path (probe-file (merge-pathnames (concatenate 'string name ".patch") patches-dir)))
         (patch-text (and patch-path (%read-file-string patch-path)))
         (state-path (merge-pathnames ".miser-dep-state" dir))
         (wanted (list ':v2 commit patch-text)))
    (when (equal (%read-state state-path) wanted)
      (format t "~&;; [up to date] ~A (~A)~%" name (subseq commit 0 10))
      (return-from %fetch-one))
    (when (and (%directory-nonempty-p dir)
               (not (probe-file state-path)))
      (error "Refusing to overwrite non-empty unmanaged directory ~A (missing .miser-dep-state marker)."
             (miser-sys:native-namestring dir :as-file t)))
    (format t "~&;; [fetching]   ~A (~A)~@[ + patch~]~%"
            name (subseq commit 0 10) (and patch-path t))
    (force-output)
    (ensure-directories-exist state-path)
    (%write-state state-path ':in-progress)
    (unless (probe-file (merge-pathnames ".git/HEAD" dir))
      (%run-git dir '("init" "-q")))
    (unless (%run-git dir (list "cat-file" "-e" (concatenate 'string commit "^{commit}"))
                      :errorp nil :quiet t)
      (%fetch-commit dir url commit))
    (%run-git dir (list "checkout" "-q" "--force" commit))
    (%run-git dir '("clean" "-fdx" "-q" "-e" ".miser-dep-state"))
    (when patch-path
      (%run-git dir (list "apply" "--whitespace=nowarn"
                          (miser-sys:native-namestring patch-path))))
    (%write-state state-path wanted)))

(defun main ()
  (let* ((root (%target-root))
         (patches-dir (merge-pathnames "patches/" (%ci-directory))))
    (%ensure-managed-root root)
    (dolist (dep *dependencies*)
      (destructuring-bind (name url commit) dep
        (%fetch-one root patches-dir name url commit)))
    (format t "~&;; Dependencies ready in ~A~%" (miser-sys:native-namestring root :as-file t))))

(handler-case
    (main)
  (error (c)
    (format *error-output* "~&;; fetch-deps error: ~A~%" c)
    (miser-sys:exit :code 1)))
