(in-package #:coalton-tests)

;;; Check that wrapping a character input stream with
;;; char-position-stream class allows callers to collect character
;;; offset using 'file-position'. This is for gathering source offsets
;;; that remain compatible with the offsets reported for source parsed
;;; from internal strings.

(deftest test-char-position-stream ()
  (flet ((stream-contents (stream)
           (loop :for char
                   := (read-char stream nil nil)
                 :while char
                 :collect (cons char (file-position stream)))))
    (with-open-file (stream (test-file "tests/test-files/unicode.coal")
                            :direction ':input
                            :element-type 'character
                            :external-format :utf-8)
      (let* ((char-stream (make-instance 'source:char-position-stream :stream stream))
             (chars (stream-contents char-stream)))
        (is (= 86 (length chars))
            (format nil "File expected length 86 != ~A" (length chars)))
        (is (equal 72                 ; byte offset would have been 76
                   (cdr (nth 71 chars)))
            "Second kanji is at char offset, not byte offset")))))

(deftest test-char-position-stream-close-closes-inner-stream ()
  (dolist (abort '(nil t))
    (with-open-file (inner (test-file "tests/test-files/unicode.coal")
                           :direction :input
                           :external-format :utf-8)
      (let ((stream (make-instance 'source:char-position-stream :stream inner)))
        (is (open-stream-p inner))
        (close stream :abort abort)
        (is (not (open-stream-p inner))
            "Closing the wrapper must close its underlying stream")
        (close stream :abort abort)
        (is (not (open-stream-p inner)))))))

(deftest test-source-file-with-open-stream-closes-inner-stream ()
  (dolist (unwind-p '(nil t))
    (let ((source (source:make-source-file
                   (test-file "tests/test-files/unicode.coal")
                   :offset 1))
          (inner nil))
      (unwind-protect
           (progn
             (catch 'leave-stream
               (with-open-stream (stream (source:source-stream source))
                 (setf inner (source::inner-stream stream))
                 (is (open-stream-p inner))
                 (is (= 1 (file-position stream)))
                 (when unwind-p
                   (throw 'leave-stream nil))))
             (is (not (open-stream-p inner))
                 "WITH-OPEN-STREAM must close the underlying file on normal and nonlocal exits"))
        (when inner
          (close inner))))))

(deftest test-reader-error-reports-character-offsets ()
  "A reader error in a file with multibyte characters must report character offsets.

FILE-POSITION on the stream COMPILE-FILE reads source from counts bytes, so the
offsets have to be converted before they can be used as character offsets."
  (uiop:with-temporary-file (:stream out :pathname path :type "ct"
                             :direction :output
                             :external-format :utf-8)
    (write-string (format nil ";; ~A~%(declare x Char)~%(define x #\\Delete)~%"
                          "中文中文中文中文中文中文中文中文中文中文")
                  out)
    :close-stream
    (let* ((text (with-open-file (in path :external-format :utf-8)
                   (let (chars)
                     (loop :for char := (read-char in nil nil)
                           :while char
                           :do (push char chars))
                     (coerce (nreverse chars) 'string))))
           (token "#\\Delete")
           (token-end (+ (search token text) (length token)))
           (source (source:make-source-file path))
           (span nil))
      (handler-case
          (with-open-stream (stream (source:source-stream source))
            (loop :do (multiple-value-bind (form presentp)
                          (parser:maybe-read-form stream source)
                        (declare (ignore form))
                        (unless presentp (return)))))
        (error (condition)
          (setf span (source:location-span
                      (source:location (first (source:notes condition)))))))
      (is (not (null span)) "Expected reading #\\Delete to signal a reader error")
      (when span
        (is (= token-end (cdr span))
            "Reader error end should be the character offset just past ~A, got ~S"
            token span)
        (is (char= #\( (char text (car span)))
            "Reader error span should begin at the offending form's open paren, got ~S"
            span)))))

(deftest test-source-stream-preserves-crlf-characters ()
  (flet ((stream-contents (stream)
           (loop :for char := (read-char stream nil nil)
                 :while char
                 :collect (cons char (file-position stream)))))
    (uiop:with-temporary-file (:stream out
                               :pathname path
                               :type "coal"
                               :direction :output
                               :element-type '(unsigned-byte 8))
      (write-sequence
       (make-array 4
         :element-type '(unsigned-byte 8)
         :initial-contents '(97 13 10 98))
       out)
      :close-stream
      (let* ((source (source:make-source-file path))
             (char-stream (source:source-stream source))
             (chars (stream-contents char-stream)))
        (unwind-protect
             (progn
               (is (equal (list (cons #\a 1)
                                (cons #\Return 2)
                                (cons #\Newline 3)
                                (cons #\b 4))
                          chars)
                   "Source streams should preserve CRLF as raw CR then LF")
               (is (equal '(0 3)
                          (source::find-line-offsets char-stream))
                   "Line offsets should treat only LF as a line break"))
          (close char-stream))))))

(deftest test-source-line-display-omits-only-crlf-return ()
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction :output
                             :element-type '(unsigned-byte 8))
    (write-sequence
     (make-array 6
       :element-type '(unsigned-byte 8)
       :initial-contents '(97 13 10 98 13 99))
     out)
    :close-stream
    (let* ((source (source:make-source-file path))
           (char-stream (source:source-stream source)))
      (unwind-protect
           (progn
             (is (string= "a" (source::read-source-line char-stream))
                 "Displayed CRLF lines should omit the CR terminator")
             (is (string= (concatenate 'string "b" (string #\Return) "c")
                          (source::read-source-line char-stream))
                 "Displayed lines should preserve bare CR characters"))
        (close char-stream)))))

(deftest test-location ()
  (let* ((source (source:make-source-string "1234567890"))
         (location-a (source:make-location source '(0 . 3)))
         (location-b (source:make-location source '(4 . 7))))
    (is (source:location< location-a location-b))
    (is (not (source:location< location-b location-a)))
    (is (not (source:location< location-a location-a)))))

(deftest test-byte-offset-conversion-follows-external-format ()
  "Byte offsets convert under the declared source external format.

The file holds the octets 97 233 98, which are valid latin-1 but not valid
UTF-8: converting them as UTF-8 signals a decoding error on the 233 octet."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction :output
                             :element-type '(unsigned-byte 8))
    (write-sequence
     (make-array 3
       :element-type '(unsigned-byte 8)
       :initial-contents '(97 233 98))
     out)
    :close-stream
    (let ((source::*source-external-format* :latin-1))
      (is (= 0 (source:file-byte-offset-to-char-offset path 0)))
      (is (= 3 (source:file-byte-offset-to-char-offset path 3))
          "Three octets are three latin-1 characters")
      (is (= 2 (source:file-byte-offset-to-char-offset path 2))
          "The 233 octet is one latin-1 character, not two")
      (is (= 3 (source:file-byte-offset-to-char-offset path 10))
          "A byte offset past the end of the file converts to the character count"))))

(deftest test-stream-span-to-char-span-converts-both-endpoints ()
  "Both endpoints of a span convert in one pass over a multibyte file.

The file holds a (1 byte), é (2 bytes), 中 (3 bytes), and b (1 byte), so the
byte span 1 to 6 covers é and 中, characters 1 to 3."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction :output
                             :external-format :utf-8)
    (write-string "aé中b" out)
    :close-stream
    (let ((source (source:make-source-file path)))
      (flet ((check-conversions ()
               (with-open-file (stream path
                                       :direction ':input
                                       :element-type 'character
                                       :external-format ':utf-8)
                 (is (equal '(0 . 4)
                            (source:stream-span-to-char-span stream source (cons 0 7)))
                     "Seven bytes are four characters")
                 (is (equal '(1 . 3)
                            (source:stream-span-to-char-span stream source (cons 1 6)))
                     "A span that starts and ends inside multibyte characters")
                 (is (equal (cons (source:file-byte-offset-to-char-offset path 1)
                                  (source:file-byte-offset-to-char-offset path 6))
                            (source:stream-span-to-char-span stream source (cons 1 6)))
                     "Converting a whole span agrees with converting each endpoint alone"))))
        (check-conversions)
        (source:with-source-text-cache
          (check-conversions))))))

(deftest test-cached-byte-offset-conversion-follows-external-format ()
  "Within a source text cache, byte offsets convert under the declared source
external format even when it is not UTF-8.

The file holds the octets 97 233 98: three latin-1 characters, the middle one a
single octet that UTF-8 would count as two."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction ':output
                             :element-type '(unsigned-byte 8))
    (write-sequence
     (make-array 3
       :element-type '(unsigned-byte 8)
       :initial-contents '(97 233 98))
     out)
    :close-stream
    (let ((source::*source-external-format* ':latin-1)
          (source (source:make-source-file path)))
      (source:with-source-text-cache
        (with-open-file (stream path
                                :direction ':input
                                :element-type 'character
                                :external-format ':latin-1)
          (is (equal '(0 . 3)
                     (source:stream-span-to-char-span stream source (cons 0 3)))
              "Three octets are three latin-1 characters")
          (is (equal '(3 . 3)
                     (source:stream-span-to-char-span stream source (cons 3 10)))
              "Offsets at or past the end convert to the character count"))))))

#+sbcl
(deftest test-cached-byte-offset-conversion-inside-lines ()
  "Within a source text cache, byte offsets inside a line convert exactly under
an external format whose octet counts depart from UTF-8 in ways that cancel
out by the end of the line.

The file holds a, é, b, CR LF, c in latin-1 with CRLF newlines. UTF-8 would
count é as one octet too many and the newline as one too few, so its count
agrees with the file at the newline while being wrong before it."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction ':output
                             :element-type '(unsigned-byte 8))
    (write-sequence
     (make-array 6
       :element-type '(unsigned-byte 8)
       :initial-contents '(97 233 98 13 10 99))
     out)
    :close-stream
    (let* ((format '(:latin-1 :newline :crlf))
           (source::*source-external-format* format)
           (source (source:make-source-file path)))
      (source:with-source-text-cache
        (with-open-file (stream path
                                :direction ':input
                                :element-type 'character
                                :external-format format)
          (is (equal '(3 . 4)
                     (source:stream-span-to-char-span stream source (cons 3 5)))
              "The two-octet newline is the fourth character")
          (is (equal '(4 . 5)
                     (source:stream-span-to-char-span stream source (cons 5 6)))
              "The character after the newline is the fifth"))))))

(deftest test-cached-byte-offset-conversion-of-changed-file ()
  "A source text cache converts byte offsets against the text it holds, even
after the file changes, so that converted spans agree with extracted text."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction ':output
                             :external-format ':utf-8)
    (write-string "éa" out)
    :close-stream
    (let ((source (source:make-source-file path)))
      (source:with-source-text-cache
        (is (string= "é" (source:extract-source-text source '(0 . 1))))
        (with-open-file (out path
                             :direction ':output
                             :if-exists ':supersede
                             :external-format ':utf-8)
          (write-string "abc" out))
        (with-open-file (stream path
                                :direction ':input
                                :element-type 'character
                                :external-format ':utf-8)
          (is (equal '(1 . 2)
                     (source:stream-span-to-char-span stream source (cons 2 3)))
              "Bytes 2 to 3 of the cached text hold its second character"))))))

(deftest test-source-text-cache-resolves-relative-names ()
  "A source text cache tells apart relative names that resolve to different
files."
  (let* ((root (merge-pathnames (format nil "coalton-source-cache-~36R/"
                                        (random (expt 36 8)))
                                (uiop:temporary-directory)))
         (directories (list (merge-pathnames "a/" root)
                            (merge-pathnames "b/" root))))
    (unwind-protect
         (progn
           (loop :for directory :in directories
                 :for text :in '("a" "b")
                 :do (ensure-directories-exist directory)
                     (with-open-file (out (merge-pathnames "same.coal" directory)
                                          :direction ':output
                                          :external-format ':utf-8)
                       (write-string text out)))
           (source:with-source-text-cache
             (loop :for directory :in directories
                   :for text :in '("a" "b")
                   :do (let ((*default-pathname-defaults* directory))
                         (is (string= text
                                      (source:extract-source-text
                                       (source:make-source-file "same.coal")
                                       '(0 . 1))))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore))))

(deftest test-source-text-cache-reads-undecodable-file-from-disk ()
  "A file that cannot be decoded whole is read from disk within a source text
cache, so that its decodable text is still available."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction ':output
                             :element-type '(unsigned-byte 8))
    (write-sequence
     (make-array 5
       :element-type '(unsigned-byte 8)
       :initial-contents '(97 98 99 10 233))
     out)
    :close-stream
    (let ((source::*source-external-format* ':ascii)
          (source (source:make-source-file path)))
      (source:with-source-text-cache
        (is (string= "abc" (source:extract-source-text source '(0 . 3))))))))

(deftest test-source-text-cache-reads-file-once ()
  "Within a source text cache, a file source is read once and served from that
copy until the outermost cache exits."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction ':output
                             :external-format ':utf-8)
    (write-string "abcdef" out)
    :close-stream
    (flet ((rewrite (text)
             (with-open-file (out path
                                  :direction ':output
                                  :if-exists ':supersede
                                  :external-format ':utf-8)
               (write-string text out)))
           (stream-text (source)
             (with-open-stream (stream (source:source-stream source))
               (read-line stream nil ""))))
      (let ((source (source:make-source-file path)))
        (source:with-source-text-cache
          (is (string= "bc" (source:extract-source-text source '(1 . 3))))
          (rewrite "uvwxyz")
          (is (string= "bc" (source:extract-source-text source '(1 . 3)))
              "Extraction reuses the text read on first use")
          (is (string= "cdef" (stream-text (source:make-source-file path :offset 2)))
              "Source streams read the cached text from the source's offset")
          (source:with-source-text-cache
            (is (string= "abcdef" (stream-text (source:make-source-file path)))
                "A nested cache reuses the active one")))
        (is (string= "vw" (source:extract-source-text source '(1 . 3)))
            "The cached text is discarded when the outermost cache exits")))))

(deftest test-char-position-stream-seek-past-eof-fails ()
  "A seek past the end of the file fails and leaves the true end position."
  (uiop:with-temporary-file (:stream out
                             :pathname path
                             :type "coal"
                             :direction :output
                             :external-format :utf-8)
    (write-string "abc" out)
    :close-stream
    (flet ((check-seeks ()
             (let ((source (source:make-source-file path))
                   (stream nil))
               (unwind-protect
                    (progn
                      (setf stream (source:source-stream source))
                      (is (= 3 (file-position stream 3))
                          "A seek to the end of the file succeeds and reports the position")
                      (is (null (file-position stream 10))
                          "A seek past the end of the file fails")
                      (is (= 3 (file-position stream))
                          "A failed seek leaves the true end position")
                      (is (null (read-char stream nil nil))
                          "The stream reads end of file after a failed seek")
                      (is (= 1 (file-position stream 1))
                          "An in-range seek succeeds and reports the requested position")
                      (is (char= #\b (read-char stream nil nil))
                          "Reading after an in-range seek resumes at the requested position"))
                 (when stream
                   (close stream))))))
      (check-seeks)
      (source:with-source-text-cache
        (check-seeks)))))
