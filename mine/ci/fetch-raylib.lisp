;;;; Stage the shared library beside mine, never on a user's first drawing call.

(require "asdf")

(defpackage #:mine/ci/fetch-raylib
  (:use #:cl))

(in-package #:mine/ci/fetch-raylib)

;; Platform, archive suffix, archive SHA-256, extracted library SHA-256.
(defparameter *releases*
  '((:win :x64 "win64_msvc16"
     "8467b5dd6db4d7ab942f3148a3d30d93be6ed9b2fab88069d177e59604268ebd"
     "d0d6830501bcd49a02912c15b24be105245e062ed3fad3ad8e568072027cfa3e")
    (:win :arm64 "winarm64_msvc16"
     "027454a16018793c173fe20005100487c246235e61d2a096ec2e31357bad4ac6"
     "c4d08517d9d52df898bea6e70c9188dbeb67416d5904185510575b2d51488f46")
    (:macosx :arm64 "macos"
     "100437734a44d56ed9d2a1c4b249dbfc6d6cc3477a45e306f9f56fe5f1e2b4ef"
     "61180039de7b3ca6f078b22534b0cdf8b5d4e875b719438d5458220e1b8c0d63")
    (:linux :x64 "linux_amd64"
     "586bbc32f3596d439382b1c5dbc6c1c573eb7e1d00fe92be7d4deb116883720d"
     "dd88ac83d96ab7861e5fd2b77c4877cef313b745c5028df8fdabc43e8c8c1b89")
    (:linux :arm64 "linux_arm64"
     "281f3456c9e11c090442f5c1ca923c2c272c8fe53e6693fcd22f07c52f76da5a"
     "9b665c0427125865eb4adf30b3c717be1f167bb41b517beceb72efdeb8124b6d")))

(defun verify (path hash)
  (let* ((name (uiop:native-namestring path))
         (command (cond ((uiop:os-windows-p) (list "certutil.exe" "-hashfile" name "SHA256"))
                        ((uiop:os-macosx-p) (list "shasum" "-a" "256" name))
                        (t (list "sha256sum" name))))
         (lines (uiop:run-program command :output ':lines :error-output t)))
    (unless (some (lambda (line) (string-equal hash (first (uiop:split-string line)))) lines)
      (error "Incorrect raylib SHA-256 for ~A" path))))

(let* ((os (uiop:operating-system))
       (arch (uiop:architecture))
       (release (find-if (lambda (r) (and (eq os (first r)) (eq arch (second r)))) *releases*))
       (file (ecase os
               (:win "raylib-6.2.dll")
               (:macosx "libraylib.6.2.0.dylib")
               (:linux "libraylib.so.6.2.0")))
       (dir (truename (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*))))
       (target (merge-pathnames file dir)))
  (unless release
    (error "No raylib 6.2 binary for ~A ~A." os arch))
  (destructuring-bind (suffix archive-hash library-hash) (cddr release)
    (cond
      ((probe-file target) (verify target library-hash))
      (t
       (let* ((base (concatenate 'string "raylib-6.2_" suffix))
              (url (concatenate 'string "https://github.com/raysan5/raylib/releases/download/6.2/"
                                base (if (uiop:os-windows-p) ".zip" ".tar.gz")))
              (member (concatenate 'string base "/lib/" (if (uiop:os-windows-p) "raylib.dll" file))))
         (format t "~&;; Fetching ~A~%" url)
         (uiop:with-temporary-file (:pathname archive)
           (uiop:run-program (list "curl" "-fsSL" "-o" (uiop:native-namestring archive) url)
                             :error-output t)
           (verify archive archive-hash)
           (uiop:with-temporary-file (:pathname library :directory dir)
             (uiop:run-program (list "tar" "-xOf" (uiop:native-namestring archive) member)
                               :output library :error-output t :element-type '(unsigned-byte 8))
             (verify library library-hash)
             (rename-file library target))))))))
