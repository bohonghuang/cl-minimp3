(defpackage #:cl-minimp3/test
  (:use #:cl #:alexandria #:parachute)
  (:shadowing-import-from #:alexandria #:featurep #:of-type)
  (:local-nicknames (#:m #:cl-minimp3)))

(in-package #:cl-minimp3/test)

(define-test suite)

(declaim (ftype (function () (values list &optional)) reference-definitions))
(defun reference-definitions ()
  (let ((reference (asdf:system-relative-pathname "cl-minimp3" "test/reference.c"))
        (markers (ppcre:create-scanner "(?m)^#[ \\t]+([0-9]+)[ \\t]+\"([^\"]+)\"[^\\n]*\\n"))
        (definition (ppcre:create-scanner
                     "(?m)^[A-Za-z_]\\w*(?:[ \\t]+[A-Za-z_]\\w*)*[ \\t*]+([A-Za-z_]\\w*)[ \\t]*\\([^{};]*?\\)\\s*\\{"))
        (result nil))
    (declare (type pathname reference) (type function markers definition) (type list result))
    (uiop:with-temporary-file (:pathname preprocessed :type "i")
      (cffi-toolchain:cc-compile preprocessed (list reference) '("-std=gnu99" "-E"))
      (let ((text (uiop:read-file-string preprocessed)))
        (declare (type string text))
        (loop :for markers-span :of-type list :on (ppcre:all-matches markers text) :by #'cddr
              :for start :of-type fixnum := (first markers-span)
              :for end :of-type fixnum := (second markers-span)
              :for next :of-type fixnum := (or (third markers-span) (length text)) :do
                (ppcre:register-groups-bind (line path) (markers text :start start :end end)
                  (when (and (not (char= (char path 0) #\<))
                             (member (file-namestring path) '("minimp3.h" "minimp3_ex.h") :test #'string=))
                    (loop :with file :of-type string := (file-namestring path)
                          :with base-line :of-type fixnum := (parse-integer line)
                          :for span :of-type list :on (ppcre:all-matches definition text :start end :end next) :by #'cddr
                          :for match :of-type fixnum := (first span) :do
                            (ppcre:register-groups-bind (name) (definition text :start match :end (second span))
                              (when (and (string= file "minimp3_ex.h") (string= name "mp3dec_skip_id3v1"))
                                ;; The additional scalar float-output function is compiled by reference-float.c.
                                (push '("minimp3.h" 1899 "mp3dec_f32_to_s16" "mp3dec-f32-to-s16") result))
                              (push (list file (+ base-line (count #\Newline text :start end :end match))
                                          name (string-downcase (substitute #\- #\_ name))) result))))))))
    (nreverse result)))

(define-test source-function-correspondence
  :parent suite
  (let* ((source (uiop:read-file-string (asdf:system-relative-pathname "cl-minimp3" "package.lisp")))
         (annotations (ppcre:create-scanner
                       "(?m)^;; (minimp3(?:_ex)?\\.h):([0-9]+) ([A-Za-z_]\\w*)\\n(?:;;[^\\n]*\\n|\\(declaim[^;]*?\\)\\n)*?\\(defun ([A-Za-z0-9-]+)[ \\t]"))
         (actual (loop :for bounds :of-type list :on (ppcre:all-matches annotations source) :by #'cddr
                       :collect (ppcre:register-groups-bind (file line c-name lisp-name)
                                    (annotations source :start (first bounds) :end (second bounds))
                                  (list file (parse-integer line) c-name lisp-name))))
         (expected (reference-definitions)))
    (declare (type string source) (type function annotations) (type list actual expected))
    (true expected "The reference contains active definitions")
    (is equal expected actual "Every active C function is translated in source order, with its original name and line")
    (let ((*package* (find-package :cl-minimp3)) (*read-eval* t) (declared (make-hash-table)))
      (declare (type hash-table declared))
      (with-input-from-string (stream source)
        (let ((functions
                (loop :for form :of-type t := (read stream nil stream) :until (eq form stream)
                      :when (and (consp form) (eq (first form) 'declaim)) :do
                        (loop :for decl :of-type list :in (rest form)
                              :when (and (eq (first decl) 'ftype)
                                         (destructuring-bind (&optional head type optional &rest rest) (third (second decl))
                                           (declare (ignore type))
                                           (and (eq head 'values) (eq optional '&optional) (null rest)))) :do
                                (loop :for name :of-type symbol :in (cddr decl) :do (setf (gethash name declared) t)))
                      :when (and (consp form) (eq (first form) 'defun))
                        :collect (second form))))
          (declare (type list functions))
          (is equal (sort (append (mapcar #'fourth actual)
                                  (ppcre:all-matches-as-strings "(?m)(?<=^;; Lisp helper: )[a-z0-9-]+$" source))
                          #'string<)
              (sort (mapcar (compose #'string-downcase #'symbol-name) functions) #'string<)
              "Each DEFUN has a reference or a Lisp helper annotation")
          (loop :for name :of-type symbol :in functions :do
            (true (gethash name declared) "One declared return value: ~A" name)))))))

(cffi:defcstruct frame-info
  (frame-bytes :int) (frame-offset :int) (channels :int) (hz :int) (layer :int) (bitrate-kbps :int))
(cffi:defcstruct file-info
  (buffer :pointer) (samples :size) (channels :int) (hz :int) (layer :int) (avg-bitrate-kbps :int))
(cffi:defcfun ("reference_new" c-new) :pointer)
(cffi:defcfun ("reference_free" c-free) :void (p :pointer))
(cffi:defcfun ("mp3dec_init" c-init) :void (dec :pointer))
(cffi:defcfun ("mp3dec_decode_frame" c-decode) :int
  (dec :pointer) (mp3 :pointer) (bytes :int) (out :pointer) (info :pointer))
(cffi:defcfun ("reference_float_decode_frame" c-decode-float) :int
  (dec :pointer) (mp3 :pointer) (bytes :int) (out :pointer) (info :pointer))
(cffi:defcfun ("mp3dec_f32_to_s16" c-f32-to-s16) :void (in :pointer) (out :pointer) (samples :int))
(cffi:defcfun ("mp3dec_detect_buf" c-detect) :int (data :pointer) (bytes :size))
(cffi:defcfun ("reference_detect_cb" c-detect-cb) :int (data :pointer) (bytes :size))
(cffi:defcfun ("mp3dec_load_buf" c-load) :int
  (dec :pointer) (data :pointer) (bytes :size) (info :pointer) (cb :pointer) (user :pointer))
(cffi:defcfun ("reference_load_cb" c-load-cb) :int (dec :pointer) (data :pointer) (bytes :size) (info :pointer))
(cffi:defcfun ("mp3dec_iterate_buf" c-iterate) :int (data :pointer) (bytes :size) (cb :pointer) (user :pointer))
(cffi:defcfun ("reference_iterate_cb" c-iterate-cb) :int (data :pointer) (bytes :size) (cb :pointer))
(cffi:defcfun ("reference_stream_new" c-stream-new) :pointer)
(cffi:defcfun ("reference_stream_open" c-stream-open) :int
  (dec :pointer) (data :pointer) (bytes :size) (flags :int) (callback :int))
(cffi:defcfun ("reference_stream_free" c-stream-free) :void (dec :pointer))
(cffi:defcfun ("reference_stream_samples" c-stream-samples) :uint64 (dec :pointer))
(cffi:defcfun ("reference_stream_error" c-stream-error) :int (dec :pointer))
(cffi:defcfun ("reference_stream_seek" c-stream-seek) :int (dec :pointer) (position :uint64))
(cffi:defcfun ("reference_stream_read" c-stream-read) :size (dec :pointer) (out :pointer) (samples :size))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype shorts () '(simple-array (signed-byte 16) (*)))
(deftype floats () '(simple-array single-float (*)))

(declaim (ftype (function (string) (values pathname &optional)) fixture-path))
(defun fixture-path (name)
  (asdf:system-relative-pathname "cl-minimp3" (format nil "test/minimp3/vectors/~A.bit" name)))

(declaim (ftype (function (string) (values octets &optional)) fixture))
(defun fixture (name)
  (with-open-file (stream (fixture-path name) :element-type '(unsigned-byte 8))
    (let ((out (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (declare (type octets out))
      (assert (= (length out) (read-sequence out stream)))
      out)))

(declaim (ftype (function (octets function) (values t &optional)) call-with-reference-input))
(defun call-with-reference-input (bytes callback)
  (declare (dynamic-extent callback))
  (cffi:with-foreign-object (pointer :uint8 (max 1 (length bytes)))
    (loop :for i :of-type fixnum :below (length bytes) :do
      (setf (cffi:mem-aref pointer :uint8 i) (aref bytes i)))
    (funcall callback pointer)))

(declaim (ftype (function (function function function) (values t &optional)) call-with-reference-decoder))
(defun call-with-reference-decoder (factory free callback)
  (declare (dynamic-extent callback))
  (let ((dec (funcall factory)))
    (unwind-protect (funcall callback dec) (funcall free dec))))

(declaim (ftype (function (m:mp3dec-frame-info) (values list &optional)) frame-properties))
(defun frame-properties (info)
  (list (m:mp3dec-frame-info-frame-bytes info) (m:mp3dec-frame-info-frame-offset info)
        (m:mp3dec-frame-info-channels info) (m:mp3dec-frame-info-hz info)
        (m:mp3dec-frame-info-layer info) (m:mp3dec-frame-info-bitrate-kbps info)))

(declaim (inline c-frame-properties))
(declaim (ftype (function (t) (values list &optional)) c-frame-properties))
(defun c-frame-properties (info)
  (cffi:with-foreign-slots ((frame-bytes frame-offset channels hz layer bitrate-kbps) info (:struct frame-info))
    (list frame-bytes frame-offset channels hz layer bitrate-kbps)))

(declaim (ftype (function (octets boolean boolean) (values list &optional)) frame-differences))
(defun frame-differences (data float-p header-only)
  (let* ((dec (m:make-mp3dec)) (info (m:make-mp3dec-frame-info))
         (ctype (if float-p :float :int16)) (capacity m:+minimp3-max-samples-per-frame+)
         (pcm (unless header-only (make-array capacity :element-type (if float-p 'single-float '(signed-byte 16))))))
    (declare (type m:mp3dec dec) (type m:mp3dec-frame-info info) (type keyword ctype)
             (type fixnum capacity) (type (or null shorts floats) pcm))
    (call-with-reference-input data (lambda (input)
      (call-with-reference-decoder #'c-new #'c-free (lambda (c-dec)
        (cffi:with-foreign-objects ((c-info '(:struct frame-info)) (c-pcm ctype capacity))
          (c-init c-dec)
          (loop :for p :of-type fixnum := 0 :then (+ p consumed) :while (< p (length data))
                :for left :of-type fixnum := (- (length data) p)
                :for n :of-type fixnum := (m:mp3dec-decode-frame dec data left pcm info :start p)
                :for cn :of-type fixnum := (funcall (if float-p #'c-decode-float #'c-decode) c-dec
                                                   (cffi:inc-pointer input p) left
                                                   (if header-only (cffi:null-pointer) c-pcm) c-info)
                :for consumed :of-type fixnum := (m:mp3dec-frame-info-frame-bytes info)
                :for ref :of-type list := (c-frame-properties c-info) :do
                  (unless (and (= cn n) (= consumed (first ref))
                               (or (zerop n) (equal ref (frame-properties info))))
                    (return-from frame-differences
                      (list :frame p :lisp n (frame-properties info) :c cn ref)))
                  (when (zerop consumed) (return))
                  (when pcm
                    (loop :for i :of-type fixnum :below (* n (m:mp3dec-frame-info-channels info))
                          :for sample-error :of-type real := (abs (- (aref pcm i) (cffi:mem-aref c-pcm ctype i))) :do
                            (when (> sample-error (if float-p 3f-6 1))
                              (return-from frame-differences (list :pcm p i :error sample-error)))))))))))
    nil))

(define-test frame-decode
  :parent suite
  (loop :for name :of-type string :in '("l1-fl1" "l2-fl10" "l2-nonstandard-free_format" "l3-he_free"
                                         "l3-test45" "l3-test46" "l3-sin1k0db" "M2L3_bitrate_16_all"
                                         "l3-nonstandard-big-iscf"
                                         "M2L3_compl24" "l3-nonstandard-compl-sideinfo-bigvalues"
                                         "l3-nonstandard-compl-sideinfo-blocktype" "l3-nonstandard-compl-sideinfo-size"
                                         "l3-nonstandard-id3v2-only" "l3-nonstandard-small" "l3-nonstandard-id3v1") :do
    (let ((bytes (fixture name)))
      (declare (type octets bytes))
      (is equal nil (frame-differences bytes nil nil) "~A: PCM + per-frame metadata" name)
      (is equal nil (frame-differences bytes nil t) "~A: header-only decode" name)))
  (is equal nil (frame-differences (fixture "M2L3_compl24") t nil) "Normalized float PCM"))

(define-test float-conversion
  :parent suite
  (let* ((scaled '(0f0 0.5f0 -0.5f0 -1f0 -1.5f0 1.5f0 -32767.5f0 32766.5f0 -65536f0 65536f0))
         (n (length scaled)) (input (make-array n :element-type 'single-float
                                               :initial-contents (mapcar (rcurry #'/ 32768f0) scaled)))
         (out (make-array n :element-type '(signed-byte 16))))
    (declare (type list scaled) (type fixnum n) (type floats input) (type shorts out))
    (cffi:with-foreign-objects ((in :float n) (ref :int16 n))
      (loop :for i :of-type fixnum :below n :do (setf (cffi:mem-aref in :float i) (aref input i)))
      (c-f32-to-s16 in ref n)
      (m:mp3dec-f32-to-s16 input out n)
      (is equal (coerce out 'list)
          (loop :for i :of-type fixnum :below n :collect (cffi:mem-aref ref :int16 i))))))

(declaim (ftype (function (octets) (values m:mp3dec-io &optional)) memory-io))
(defun memory-io (bytes)
  (let ((pos 0))
    (declare (type fixnum pos))
    (m:make-mp3dec-io
     :read (lambda (buf start end)
             (declare (type octets buf) (type fixnum start end))
             (let ((n (min (- end start) (- (length bytes) pos))))
               (declare (type fixnum n))
               (replace buf bytes :start1 start :start2 pos :end2 (+ pos n))
               (incf pos n)
               n))
     :seek (lambda (offset)
             (declare (type (unsigned-byte 64) offset))
             (if (> offset (length bytes)) -1 (progn (setf pos offset) 0))))))

(declaim (ftype (function (shorts t fixnum) (values (or null fixnum) &optional)) pcm-mismatch))
(defun pcm-mismatch (out ref length)
  (loop :for i :of-type fixnum :below length
        :when (> (abs (- (aref out i) (cffi:mem-aref ref :int16 i))) 1) :return i))

(define-test detect-and-load
  :parent suite
  (loop :for name :of-type string :in '("l3-nonstandard-sin1k0db_lame_vbrtag" "l2-fl10" "l3-test45"
                                        "l3-nonstandard-vbrtag-corrupted" "l3-nonstandard-vbrtag-empty"
                                        "l3-nonstandard-vbrtag-noframes" "l3-nonstandard-vbrtag-oob-read"
                                        "l3-nonstandard-id3v1-apetag" "l3-nonstandard-id3v2-only" "l3-nonstandard-small") :do
    (let ((data (fixture name)) (dec (m:make-mp3dec)) (info (m:make-mp3dec-file-info))
          (buf (make-array 131072 :element-type '(unsigned-byte 8))))
      (declare (type octets data buf) (type m:mp3dec dec) (type m:mp3dec-file-info info))
      (call-with-reference-input data (lambda (ref)
        (let ((size (length data)))
          (declare (type fixnum size))
          (is = (c-detect ref size) (m:mp3dec-detect-buf data size) "~A: detect buffer" name)
          (is = (c-detect-cb ref size) (m:mp3dec-detect-cb (memory-io data) buf (length buf)) "~A: detect callback" name)
          (is = (c-detect ref size) (m:mp3dec-detect (fixture-path name)) "~A: detect file" name)
          (loop :for mode :of-type keyword :in '(:buffer :callback :file) :do
            (call-with-reference-decoder #'c-new #'c-free (lambda (c-dec)
              (cffi:with-foreign-object (c-info '(:struct file-info))
                (is = (if (eq mode :callback) (c-load-cb c-dec ref size c-info)
                          (c-load c-dec ref size c-info (cffi:null-pointer) (cffi:null-pointer)))
                    (ecase mode
                      (:buffer (m:mp3dec-load-buf dec data size info))
                      (:callback (m:mp3dec-load-cb dec (memory-io data) buf (length buf) info))
                      (:file (m:mp3dec-load dec (fixture-path name) info))) "~A ~A: load status" name mode)
                (cffi:with-foreign-slots ((buffer samples channels hz layer avg-bitrate-kbps) c-info (:struct file-info))
                  (unwind-protect
                       (progn
                         (is equal (list samples channels hz layer avg-bitrate-kbps)
                             (list (m:mp3dec-file-info-samples info) (m:mp3dec-file-info-channels info)
                                   (m:mp3dec-file-info-hz info) (m:mp3dec-file-info-layer info)
                                   (m:mp3dec-file-info-avg-bitrate-kbps info)) "~A ~A: load metadata" name mode)
                         (when (= samples (m:mp3dec-file-info-samples info))
                           (is eql nil (pcm-mismatch (m:mp3dec-file-info-buffer info) buffer samples)
                               "~A ~A: complete decoded PCM" name mode)))
                    (c-free buffer)))))))))))))

(defvar *frames* nil)
(cffi:defcallback reference-frame :int
    ((user :pointer) (frame :pointer) (size :int) (free-format :int) (left :size) (offset :uint64) (info :pointer))
  (declare (ignore user frame))
  (push (list (the fixnum offset) size free-format (the fixnum left) (c-frame-properties info)) *frames*)
  0)

(define-test frame-iteration
  :parent suite
  (loop :for name :of-type string :in '("l3-test45" "l2-nonstandard-free_format" "l3-nonstandard-id3v2") :do
    (let ((data (fixture name)) (buf (make-array 131072 :element-type '(unsigned-byte 8))))
      (declare (type octets data buf))
      (call-with-reference-input data (lambda (ref)
        (loop :for mode :of-type keyword :in '(:buffer :callback :file) :do
          (let* ((*frames* nil) (actual nil)
                (callback (lambda (frame start size free-format left offset info)
                            (declare (ignore frame start))
                            (push (list offset size free-format left (frame-properties info)) actual)
                            0)))
            (declare (type list actual) (type function callback))
            (is = (if (eq mode :callback)
                      (c-iterate-cb ref (length data) (cffi:callback reference-frame))
                      (c-iterate ref (length data) (cffi:callback reference-frame) (cffi:null-pointer)))
                (ecase mode
                  (:buffer (m:mp3dec-iterate-buf data (length data) callback))
                  (:callback (m:mp3dec-iterate-cb (memory-io data) buf (length buf) callback))
                  (:file (m:mp3dec-iterate (fixture-path name) callback))) "~A ~A: iterate status" name mode)
            (is equal *frames* actual "~A ~A: frame locations and metadata" name mode))))))))

(define-test stream-seek-and-read
  :parent suite
  (loop :for name :of-type string :in '("l3-nonstandard-sin1k0db_lame_vbrtag" "l3-test45" "l1-fl1" "l3-he_free") :do
    (let* ((data (fixture name)) (length (length data)) (dec (m:make-mp3dec-ex))
           (out (make-array 8193 :element-type '(signed-byte 16))))
      (declare (type octets data) (type fixnum length) (type m:mp3dec-ex dec) (type shorts out))
      (call-with-reference-input data (lambda (ref)
        (cffi:with-foreign-object (c-out :int16 (length out))
          (loop :for mode :of-type keyword :in '(:buffer :callback :file) :do
            (loop :for flags :of-type fixnum :in '(0 1 3) :do
              (call-with-reference-decoder #'c-stream-new #'c-stream-free (lambda (c-dec)
                (unwind-protect
                     (progn
                       (is = (c-stream-open c-dec ref length flags (if (eq mode :callback) 1 0))
                           (ecase mode
                             (:buffer (m:mp3dec-ex-open-buf dec data length flags))
                             (:callback (m:mp3dec-ex-open-cb dec (memory-io data) flags))
                             (:file (m:mp3dec-ex-open dec (fixture-path name) flags))))
                       (is = (c-stream-samples c-dec) (m:mp3dec-ex-samples dec))
                       (loop :for position :of-type (or null (unsigned-byte 64))
                               :in (list nil 0 240 50000 (if (= flags 0) length (m:mp3dec-ex-samples dec))
                                         #xffffffffffffffff) :do
                         (when position
                           (is = (c-stream-seek c-dec position) (m:mp3dec-ex-seek dec position)
                               "~A ~A flags ~D seek ~D" name mode flags position))
                         (let ((count (c-stream-read c-dec c-out (length out)))
                               (read (m:mp3dec-ex-read dec out (length out))))
                           (declare (type fixnum count read))
                           (is = count read "~A ~A flags ~D after ~A: read count" name mode flags position)
                           (is = (c-stream-error c-dec) (m:mp3dec-ex-last-error dec))
                           (is eql nil (pcm-mismatch out c-out (min count read))
                               "~A ~A flags ~D after ~A: read PCM" name mode flags position))))
                  (m:mp3dec-ex-close dec))))))))))))

(define-test progress-closure
  :parent suite
  (let* ((name "l3-test45") (data (fixture name)) (size (length data))
         (dec (m:make-mp3dec)) (info (m:make-mp3dec-file-info))
         (buf (make-array 131072 :element-type '(unsigned-byte 8))))
    (declare (type string name) (type octets data buf) (type fixnum size)
             (type m:mp3dec dec) (type m:mp3dec-file-info info))
    (loop :for mode :of-type keyword :in '(:buffer :callback :file) :do
      (let* ((samples 0) (count 0)
             (progress (lambda (total position frame)
                         (declare (ignore total position) (type m:mp3dec-frame-info frame))
                         (incf samples (* (if (>= (m:mp3dec-frame-info-hz frame) 32000) 1152 576)
                                          (m:mp3dec-frame-info-channels frame)))
                         (if (= (incf count) 2) 17 0))))
        (declare (type fixnum samples count) (type function progress))
        (is = 17 (ecase mode
                   (:buffer (m:mp3dec-load-buf dec data size info progress))
                   (:callback (m:mp3dec-load-cb dec (memory-io data) buf (length buf) info progress))
                   (:file (m:mp3dec-load dec (fixture-path name) info progress))))
        (is = 2 count)
        (is = samples (m:mp3dec-file-info-samples info))))))
