(in-package #:mine/protocol/diagnostics)

(defun %safe-string (thing)
  (handler-case
      (string-trim '(#\Space #\Tab #\Newline #\Return)
                   (format nil "~A" thing))
    (error ()
      "[unprintable condition]")))

(defun %normalize-file (file)
  (typecase file
    (pathname (namestring file))
    (string (and (plusp (length file))
                 (not (char= (char file 0) #\<))
                 file))
    (t nil)))

(defun %normalize-severity (condition)
  (typecase condition
    (style-warning ':style-warning)
    (warning ':warning)
    (error ':error)
    (t ':note)))

(defun %string-prefix-equal-p (prefix text)
  (and (stringp text)
       (>= (length text) (length prefix))
       (string-equal prefix text :end2 (length prefix))))

(defun %coalton-toplevel-prefix-p (text)
  (some (lambda (prefix)
          (%string-prefix-equal-p prefix text))
        '("(coalton-toplevel "
          "(coalton-toplevel"
          "(coalton "
          "(coalton"
          "(coalton:coalton-toplevel "
          "(coalton:coalton-toplevel"
          "(coalton:coalton "
          "(coalton:coalton")))

(defun %resolve-source-file (file)
  "Resolve FILE through Miser's source-location translations and normalize it."
  (when file
    (let ((resolved (ignore-errors (miser-ext:resolve-source-pathname file))))
      (%normalize-file (or resolved file)))))

(defun %cached-file-source-text (file)
  "Return Coalton's SOURCE-TEXT for FILE, reusing *SOURCE-TEXT-CACHE* when active."
  (handler-case
      (let* ((ext (coalton-impl/source:source-external-format))
             (pathname (merge-pathnames file))
             (cache coalton-impl/source::*source-text-cache*))
        (cond
          (cache
           (let* ((key (cons (namestring pathname) ext))
                  (entry (gethash key cache)))
             (when (null entry)
               (setf entry (handler-case
                               (coalton-impl/source::read-source-text pathname ext)
                             (error () ':unreadable)))
               (setf (gethash key cache) entry))
             (unless (eq entry ':unreadable)
               entry)))
          (t
           (coalton-impl/source::read-source-text pathname ext))))
    (error ()
      nil)))

(defun %source-prefix-at (file start)
  (let ((source-text (%cached-file-source-text file)))
    (when source-text
      (let* ((text (coalton-impl/source::source-text-string source-text))
             (len (length text)))
        (when (<= 0 start len)
          (string-left-trim '(#\Space #\Tab #\Newline #\Return)
                            (subseq text start (min len (+ start 32)))))))))

(defun %low-confidence-coalton-compiler-span-p (file start severity)
  (and (member severity '(:note :style-warning :warning))
       (stringp (%normalize-file file))
       (integerp start)
       (not (minusp start))
       (%coalton-toplevel-prefix-p (%source-prefix-at file start))))

(defun %map-span (file start end file-override offset-base synthetic-prefix)
  (let* ((target-file (or (%normalize-file file-override)
                          (%normalize-file file)))
         (mapped-start (max 0 (- start synthetic-prefix)))
         (mapped-end (max 0 (- end synthetic-prefix))))
    (cond
      ((<= mapped-end 0)
       (values nil 0 0))
      (t
       (values target-file
               (+ offset-base mapped-start)
               (+ offset-base mapped-end))))))

(defun %byte-offset-to-char-offset (file byte-offset)
  "Convert BYTE-OFFSET in FILE to a character offset, falling back to BYTE-OFFSET."
  (let ((source-text (%cached-file-source-text file)))
    (if source-text
        (coalton-impl/source::byte-offset-to-char-offset
         (coalton-impl/source::source-text-byte-offsets source-text)
         byte-offset)
        byte-offset)))

(defun %form-char-span-at (file char-start)
  "Return (VALUES CHAR-START CHAR-END) for the top-level form starting at CHAR-START in FILE."
  (handler-case
      (let* ((source-text (%cached-file-source-text file))
             (text (and source-text (coalton-impl/source::source-text-string source-text)))
             (len (if text (length text) 0)))
        (cond
          ((and text (<= 0 char-start len))
           (multiple-value-bind (_form end)
               (let ((*read-suppress* t)
                     (*read-eval* nil))
                 (read-from-string text nil nil :start char-start))
             (declare (ignore _form))
             (if (and (integerp end) (> end char-start))
                 (values char-start end)
                 (values char-start char-start))))
          (t
           (values char-start char-start))))
    (error ()
      (values char-start char-start))))

(defun %compiler-condition-span (condition)
  (declare (ignore condition))
  (multiple-value-bind (file byte-pos)
      (miser-ext:compiler-source-location)
    (let ((norm-file (%resolve-source-file file)))
      (when (and norm-file (integerp byte-pos) (>= byte-pos 0))
        (let ((char-start (%byte-offset-to-char-offset norm-file byte-pos)))
          (multiple-value-bind (start end)
              (%form-char-span-at norm-file char-start)
            (values norm-file start end)))))))

(defun %reader-error-span (condition)
  (when (typep condition 'stream-error)
    (let ((stream (ignore-errors (stream-error-stream condition))))
      (when stream
        (let* ((file (%resolve-source-file (ignore-errors (pathname stream))))
               (byte-pos (ignore-errors (file-position stream))))
          (when (and file (integerp byte-pos) (>= byte-pos 0))
            (let* ((char-pos (%byte-offset-to-char-offset file byte-pos))
                   (point (max 0 (1- char-pos))))
              (values file point point))))))))

(defun %compiler-condition-diagnostics (condition request group file-override offset-base synthetic-prefix)
  (coalton-impl/source:with-source-text-cache
    (multiple-value-bind (file start end)
        (%reader-error-span condition)
      (unless start
        (multiple-value-setq (file start end)
          (%compiler-condition-span condition)))
      (multiple-value-bind (mapped-file mapped-start mapped-end)
          (if (and start end)
              (%map-span file start end file-override offset-base synthetic-prefix)
              (values (%normalize-file file-override) 0 0))
        (when (%low-confidence-coalton-compiler-span-p mapped-file
                                                       mapped-start
                                                       (%normalize-severity condition))
          (setf mapped-file nil
                mapped-start 0
                mapped-end 0))
        (list (list ':request request
                    ':file mapped-file
                    ':severity (%normalize-severity condition)
                    ':summary (%safe-string condition)
                    ':label (%safe-string condition)
                    ':label-kind ':primary
                    ':start mapped-start
                    ':end mapped-end
                    ':group group))))))

(defun %coalton-source-condition-p (condition)
  (or (typep condition 'coalton-impl/source:source-error)
      (typep condition 'coalton-impl/source:source-warning)))

(defun %coalton-diagnostic-label-kind (note)
  (ecase (coalton-impl/source:note-type note)
    (:primary ':primary)
    (:secondary ':secondary)
    (:help ':help)))

(defun %coalton-diagnostic-severity (condition)
  (ecase (coalton-impl/source:severity condition)
    (:error ':error)
    (:style-warning ':style-warning)
    (:warn ':warning)))

(defun %coalton-condition-diagnostics (condition request group file-override offset-base synthetic-prefix)
  (let ((severity (%coalton-diagnostic-severity condition))
        (summary (coalton-impl/source:message condition)))
    (loop :for note :in (coalton-impl/source:notes condition)
          :for loc := (coalton-impl/source:location note)
          :for span := (coalton-impl/source:location-span loc)
          :collect
          (multiple-value-bind (mapped-file mapped-start mapped-end)
              (%map-span (coalton-impl/source:source-file-path
                          (coalton-impl/source:location-source loc))
                         (coalton-impl/source:span-start span)
                         (coalton-impl/source:span-end span)
                         file-override
                         offset-base
                         synthetic-prefix)
            (list ':request request
                  ':file mapped-file
                  ':severity severity
                  ':summary summary
                  ':label (coalton-impl/source:message note)
                  ':label-kind (%coalton-diagnostic-label-kind note)
                  ':start mapped-start
                  ':end mapped-end
                  ':group group)))))

(defun condition-diagnostics (condition &key request group file-override (offset-base 0) (synthetic-prefix 0))
  "Return CONDITION as a list of normalized diagnostic plists."
  (cond
    ((%coalton-source-condition-p condition)
     (%coalton-condition-diagnostics condition
                                     request
                                     group
                                     file-override
                                     offset-base
                                     synthetic-prefix))
    (t
     (%compiler-condition-diagnostics condition
                                      request
                                      group
                                      file-override
                                      offset-base
                                      synthetic-prefix))))
