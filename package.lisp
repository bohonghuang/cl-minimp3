;;;; ANSI Common Lisp port of minimp3 (lieff and contributors, CC0).
;;;; Source locations refer to test/minimp3. The scalar C configuration is used;
;;;; CPU detection, intrinsics and platform-specific memory mapping are not needed.

(defpackage #:cl-minimp3
  (:use #:cl #:alexandria)
  (:nicknames #:minimp3)
  (:export #:+minimp3-max-samples-per-frame+
           #:mp3dec #:make-mp3dec #:mp3dec-init #:mp3dec-decode-frame #:mp3dec-f32-to-s16
           #:mp3dec-frame-info #:make-mp3dec-frame-info
           #:mp3dec-frame-info-frame-bytes #:mp3dec-frame-info-frame-offset
           #:mp3dec-frame-info-channels #:mp3dec-frame-info-hz
           #:mp3dec-frame-info-layer #:mp3dec-frame-info-bitrate-kbps
           #:mp3dec-file-info #:make-mp3dec-file-info #:mp3dec-file-info-buffer
           #:mp3dec-file-info-samples #:mp3dec-file-info-channels #:mp3dec-file-info-hz
           #:mp3dec-file-info-layer #:mp3dec-file-info-avg-bitrate-kbps
           #:mp3dec-io #:make-mp3dec-io #:mp3dec-ex #:make-mp3dec-ex
           #:mp3dec-ex-info #:mp3dec-ex-samples #:mp3dec-ex-cur-sample #:mp3dec-ex-last-error
           #:mp3dec-ex-buffer #:mp3dec-ex-buffer-consumed
           #:+mp3d-seek-to-byte+ #:+mp3d-seek-to-sample+ #:+mp3d-do-not-scan+
           #:+mp3d-e-param+ #:+mp3d-e-memory+ #:+mp3d-e-ioerror+ #:+mp3d-e-user+ #:+mp3d-e-decode+
           #:mp3dec-detect-buf #:mp3dec-detect-cb #:mp3dec-load-buf #:mp3dec-load-cb
           #:mp3dec-iterate-buf #:mp3dec-iterate-cb #:mp3dec-ex-open-buf #:mp3dec-ex-open-cb
           #:mp3dec-ex-seek #:mp3dec-ex-read-frame #:mp3dec-ex-read #:mp3dec-ex-close
           #:mp3dec-detect #:mp3dec-load #:mp3dec-iterate #:mp3dec-ex-open))

(in-package #:cl-minimp3)

(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype i16 () '(signed-byte 16))
(deftype i32 () '(signed-byte 32))
(deftype octets () '(simple-array u8 (*)))
(deftype shorts () '(simple-array i16 (*)))
(deftype floats () '(simple-array single-float (*)))
(deftype pcm () '(or shorts floats))
(deftype size-t () 'non-negative-fixnum)

(defconstant +minimp3-max-samples-per-frame+ 2304)
(defconstant +max-free-format-frame-size+ 2304)
(defconstant +max-bitreservoir-bytes+ 511)
(defconstant +max-frame-sync-matches+ 10)
(defconstant +hdr-size+ 4)

;; Lisp helper: octet-array
(declaim (inline octet-array))
(declaim (ftype (function (size-t) (values octets &optional)) octet-array))
(defun octet-array (size)
  (make-array size :element-type 'u8 :initial-element 0))

;; Lisp helper: float-array
(declaim (inline float-array))
(declaim (ftype (function (size-t) (values floats &optional)) float-array))
(defun float-array (size)
  (make-array size :element-type 'single-float :initial-element 0f0))

;; Lisp helper: short-array
(declaim (inline short-array))
(declaim (ftype (function (size-t) (values shorts &optional)) short-array))
(defun short-array (size)
  (make-array size :element-type 'i16 :initial-element 0))

(define-constant +empty-octets+ (make-array 0 :element-type 'u8) :test #'equalp)
(define-constant +empty-shorts+ (make-array 0 :element-type 'i16) :test #'equalp)
(declaim (type octets +empty-octets+) (type shorts +empty-shorts+))

(defstruct mp3dec-frame-info
  (frame-bytes 0 :type i32)
  (free-format-bytes 0 :type i32)
  (frame-offset 0 :type i32)
  (channels 0 :type i32)
  (hz 0 :type i32)
  (layer 0 :type i32)
  (bitrate-kbps 0 :type i32))

(defstruct bs
  (buf +empty-octets+ :type octets)
  (start 0 :type size-t)
  (pos 0 :type i32)
  (limit 0 :type i32))

(defstruct l12-scale-info
  (scf (float-array 192) :type floats)
  (total-bands 0 :type u8)
  (stereo-bands 0 :type u8)
  (bitalloc (octet-array 64) :type octets)
  (scfcod (octet-array 64) :type octets))

(defstruct l12-subband-alloc
  (tab-offset 0 :type u8)
  (code-tab-width 0 :type u8)
  (band-count 0 :type u8))

(defstruct l3-gr-info
  (sfbtab +empty-octets+ :type octets)
  (part-23-length 0 :type u16)
  (big-values 0 :type u16)
  (scalefac-compress 0 :type u16)
  (global-gain 0 :type u8)
  (block-type 0 :type u8)
  (mixed-block-flag 0 :type u8)
  (n-long-sfb 0 :type u8)
  (n-short-sfb 0 :type u8)
  (table-select (octet-array 3) :type octets)
  (region-count (octet-array 3) :type octets)
  (subblock-gain (octet-array 3) :type octets)
  (preflag 0 :type u8)
  (scalefac-scale 0 :type u8)
  (count1-table 0 :type u8)
  (scfsi 0 :type u8))

(defstruct mp3dec-scratch
  (bs (make-bs) :type bs)
  (frame-bs (make-bs) :type bs)
  ;; Four guard bytes for the Huffman lookahead, even at the exact frame end.
  (maindata (octet-array (+ +max-bitreservoir-bytes+ +max-free-format-frame-size+ 4)) :type octets)
  (gr-info (vector (make-l3-gr-info) (make-l3-gr-info) (make-l3-gr-info) (make-l3-gr-info)) :type simple-vector)
  (grbuf (float-array 1152) :type floats)
  (scf (float-array 40) :type floats)
  (syn (float-array (* 33 64)) :type floats)
  (ist-pos (octet-array 78) :type octets)
  (scale-info (make-l12-scale-info) :type l12-scale-info))

(defstruct mp3dec
  (mdct-overlap (float-array 576) :type floats)
  (qmf-state (float-array 960) :type floats)
  (reserv 0 :type i32)
  (free-format-bytes 0 :type i32)
  (header (octet-array 4) :type octets)
  (reserv-buf (octet-array +max-bitreservoir-bytes+) :type octets)
  (scratch (make-mp3dec-scratch) :type mp3dec-scratch))

;; Pointer arguments become an array and an offset; C header macros stay inline.
;; Lisp helper: hdr-byte
(declaim (inline hdr-byte))
(declaim (ftype (function (octets size-t (integer 0 9)) (values u8 &optional)) hdr-byte))
(defun hdr-byte (h p n)
  (aref h (+ p n)))

;; Lisp helper: hdr-mono-p
(declaim (inline hdr-mono-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-mono-p))
(defun hdr-mono-p (h p)
  (= #xc0 (logand #xc0 (hdr-byte h p 3))))

;; Lisp helper: hdr-ms-stereo-p
(declaim (inline hdr-ms-stereo-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-ms-stereo-p))
(defun hdr-ms-stereo-p (h p)
  (= #x60 (logand #xe0 (hdr-byte h p 3))))

;; Lisp helper: hdr-free-format-p
(declaim (inline hdr-free-format-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-free-format-p))
(defun hdr-free-format-p (h p)
  (zerop (logand #xf0 (hdr-byte h p 2))))

;; Lisp helper: hdr-crc-p
(declaim (inline hdr-crc-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-crc-p))
(defun hdr-crc-p (h p)
  (not (logbitp 0 (hdr-byte h p 1))))

;; Lisp helper: hdr-mpeg1-p
(declaim (inline hdr-mpeg1-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-mpeg1-p))
(defun hdr-mpeg1-p (h p)
  (logbitp 3 (hdr-byte h p 1)))

;; Lisp helper: hdr-not-mpeg25-p
(declaim (inline hdr-not-mpeg25-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-not-mpeg25-p))
(defun hdr-not-mpeg25-p (h p)
  (logbitp 4 (hdr-byte h p 1)))

;; Lisp helper: hdr-i-stereo-p
(declaim (inline hdr-i-stereo-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-i-stereo-p))
(defun hdr-i-stereo-p (h p)
  (logbitp 4 (hdr-byte h p 3)))

;; Lisp helper: hdr-test-ms-stereo-p
(declaim (inline hdr-test-ms-stereo-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-test-ms-stereo-p))
(defun hdr-test-ms-stereo-p (h p)
  (logbitp 5 (hdr-byte h p 3)))

;; Lisp helper: hdr-stereo-mode
(declaim (inline hdr-stereo-mode))
(declaim (ftype (function (octets size-t) (values (unsigned-byte 2) &optional)) hdr-stereo-mode))
(defun hdr-stereo-mode (h p)
  (ldb (byte 2 6) (hdr-byte h p 3)))

;; Lisp helper: hdr-stereo-mode-ext
(declaim (inline hdr-stereo-mode-ext))
(declaim (ftype (function (octets size-t) (values (unsigned-byte 2) &optional)) hdr-stereo-mode-ext))
(defun hdr-stereo-mode-ext (h p)
  (ldb (byte 2 4) (hdr-byte h p 3)))

;; Lisp helper: hdr-layer
(declaim (inline hdr-layer))
(declaim (ftype (function (octets size-t) (values (unsigned-byte 2) &optional)) hdr-layer))
(defun hdr-layer (h p)
  (ldb (byte 2 1) (hdr-byte h p 1)))

;; Lisp helper: hdr-bitrate
(declaim (inline hdr-bitrate))
(declaim (ftype (function (octets size-t) (values (unsigned-byte 4) &optional)) hdr-bitrate))
(defun hdr-bitrate (h p)
  (ash (hdr-byte h p 2) -4))

;; Lisp helper: hdr-sample-rate
(declaim (inline hdr-sample-rate))
(declaim (ftype (function (octets size-t) (values (unsigned-byte 2) &optional)) hdr-sample-rate))
(defun hdr-sample-rate (h p)
  (ldb (byte 2 2) (hdr-byte h p 2)))

;; Lisp helper: hdr-my-sample-rate
(declaim (inline hdr-my-sample-rate))
(declaim (ftype (function (octets size-t) (values (integer 0 8) &optional)) hdr-my-sample-rate))
(defun hdr-my-sample-rate (h p)
  (+ (hdr-sample-rate h p) (if (hdr-mpeg1-p h p) 3 0) (if (hdr-not-mpeg25-p h p) 3 0)))

;; Lisp helper: hdr-layer1-p
(declaim (inline hdr-layer1-p))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-layer1-p))
(defun hdr-layer1-p (h p)
  (= 3 (hdr-layer h p)))

(declaim (inline bs-init get-bits hdr-valid hdr-compare hdr-bitrate-kbps
                 hdr-sample-rate-hz hdr-frame-samples hdr-frame-bytes hdr-padding))

;; minimp3.h:241 bs_init
(declaim (ftype (function (bs octets size-t (integer 0 2815)) (values null &optional)) bs-init))
(defun bs-init (bs data start bytes)
  (setf (bs-buf bs) data (bs-start bs) start (bs-pos bs) 0 (bs-limit bs) (* bytes 8))
  nil)

;; minimp3.h:248 get_bits
(declaim (ftype (function (bs (integer 0 16)) (values u16 &optional)) get-bits))
(defun get-bits (bs n)
  (let* ((pos (bs-pos bs)) (end (+ pos n)))
    (declare (type i32 pos end))
    (setf (bs-pos bs) end)
    (if (or (zerop n) (> end (bs-limit bs)))
        0
        (let* ((data (bs-buf bs)) (p (+ (bs-start bs) (ash pos -3)))
               (shift (- (+ n (logand pos 7)) 8)))
          (declare (type octets data) (type size-t p) (type (integer -7 15) shift))
          (loop :with cache :of-type u32 := 0
                :with next :of-type u8 := (logand (aref data p) (ash 255 (- (logand pos 7))))
                :while (plusp shift) :do
                  (setf cache (logior cache (ash next shift)) next (aref data (incf p)))
                  (decf shift 8)
                :finally (return (logior cache (ash next shift))))))))

;; minimp3.h:264 hdr_valid
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-valid))
(defun hdr-valid (h p)
  (and (= #xff (hdr-byte h p 0))
       (or (= #xf0 (logand #xf0 (hdr-byte h p 1)))
           (= #xe2 (logand #xfe (hdr-byte h p 1))))
       (plusp (hdr-layer h p)) (/= 15 (hdr-bitrate h p)) (/= 3 (hdr-sample-rate h p))))

;; minimp3.h:273 hdr_compare
(declaim (ftype (function (octets size-t octets size-t) (values boolean &optional)) hdr-compare))
(defun hdr-compare (h1 p1 h2 p2)
  (and (hdr-valid h2 p2)
       (zerop (logand #xfe (logxor (hdr-byte h1 p1 1) (hdr-byte h2 p2 1))))
       (zerop (logand #x0c (logxor (hdr-byte h1 p1 2) (hdr-byte h2 p2 2))))
       (eq (hdr-free-format-p h1 p1) (hdr-free-format-p h2 p2))))

(define-constant +halfrate+
  (make-array 90 :element-type 'u8 :initial-contents
              '(0 4 8 12 16 20 24 28 32 40 48 56 64 72 80
                0 4 8 12 16 20 24 28 32 40 48 56 64 72 80
                0 16 24 28 32 40 48 56 64 72 80 88 96 112 128
                0 16 20 24 28 32 40 48 56 64 80 96 112 128 160
                0 16 24 28 32 40 48 56 64 80 96 112 128 160 192
                0 16 32 48 64 80 96 112 128 144 160 176 192 208 224))
  :test #'equalp)
(declaim (type octets +halfrate+))

;; minimp3.h:281 hdr_bitrate_kbps
(declaim (ftype (function (octets size-t) (values (unsigned-byte 9) &optional)) hdr-bitrate-kbps))
(defun hdr-bitrate-kbps (h p)
  (* 2 (aref +halfrate+ (+ (if (hdr-mpeg1-p h p) 45 0) (* 15 (1- (hdr-layer h p))) (hdr-bitrate h p)))))

;; minimp3.h:290 hdr_sample_rate_hz
(declaim (ftype (function (octets size-t) (values u16 &optional)) hdr-sample-rate-hz))
(defun hdr-sample-rate-hz (h p)
  (ash (ecase (hdr-sample-rate h p) (0 44100) (1 48000) (2 32000))
       (- (+ (if (hdr-mpeg1-p h p) 0 1) (if (hdr-not-mpeg25-p h p) 0 1)))))

;; minimp3.h:303 hdr_frame_samples
(declaim (ftype (function (octets size-t) (values (member 384 576 1152) &optional)) hdr-frame-samples))
(defun hdr-frame-samples (h p)
  (cond ((hdr-layer1-p h p) 384) ((= 2 (logand 14 (hdr-byte h p 1))) 576) (t 1152)))

;; minimp3.h:316 hdr_frame_bytes
(declaim (ftype (function (octets size-t (integer 0 2304)) (values (integer 0 2304) &optional)) hdr-frame-bytes))
(defun hdr-frame-bytes (h p free-format-size)
  (let ((bitrate (hdr-bitrate-kbps h p)))
    (declare (type (unsigned-byte 9) bitrate))
    (if (zerop bitrate)
        free-format-size
        (let ((bytes (truncate (* (hdr-frame-samples h p) bitrate 125) (hdr-sample-rate-hz h p))))
          (declare (type (integer 0 2304) bytes))
          (if (hdr-layer1-p h p) (logandc2 bytes 3) bytes)))))

;; minimp3.h:326 hdr_padding
(declaim (ftype (function (octets size-t) (values (member 0 1 4) &optional)) hdr-padding))
(defun hdr-padding (h p)
  (if (logbitp 1 (hdr-byte h p 2)) (if (hdr-layer1-p h p) 4 1) 0))

;; Lisp helper: hdr-fill-info
(declaim (inline hdr-fill-info))
(declaim (ftype (function (mp3dec-frame-info octets size-t i32 i32) (values null &optional)) hdr-fill-info))
(defun hdr-fill-info (info h p size offset)
  (setf (mp3dec-frame-info-frame-bytes info) size
         (mp3dec-frame-info-frame-offset info) offset
         (mp3dec-frame-info-channels info) (if (hdr-mono-p h p) 1 2)
         (mp3dec-frame-info-hz info) (hdr-sample-rate-hz h p)
         (mp3dec-frame-info-layer info) (- 4 (hdr-layer h p))
         (mp3dec-frame-info-bitrate-kbps info) (hdr-bitrate-kbps h p))
  nil)
;; Lisp helper: allocation-table
(declaim (ftype (function (list) (values simple-vector &optional)) allocation-table))
(defun allocation-table (rows)
  (map 'simple-vector
       (lambda (row)
         (declare (type list row))
         (destructuring-bind (offset width count) row
           (declare (type u8 offset width count))
           (make-l12-subband-alloc :tab-offset offset :code-tab-width width :band-count count)))
       rows))

(defparameter +alloc-l1+ (allocation-table '((76 4 32))))
(defparameter +alloc-l2m2+ (allocation-table '((60 4 4) (44 3 7) (44 2 19))))
(defparameter +alloc-l2m1+ (allocation-table '((0 4 3) (16 4 8) (32 3 12) (40 2 7))))
(defparameter +alloc-l2m1-lowrate+ (allocation-table '((44 4 2) (44 3 10))))
(declaim (type simple-vector +alloc-l1+ +alloc-l2m2+ +alloc-l2m1+ +alloc-l2m1-lowrate+))

;; minimp3.h:332 L12_subband_alloc_table
(declaim (ftype (function (octets size-t l12-scale-info) (values simple-vector &optional)) l12-subband-alloc-table))
(defun l12-subband-alloc-table (hdr p sci)
  (let* ((mode (hdr-stereo-mode hdr p))
         (stereo-bands (case mode (3 0) (1 (+ 4 (* 4 (hdr-stereo-mode-ext hdr p)))) (t 32)))
         (nbands 0))
    (declare (type (unsigned-byte 2) mode) (type u8 stereo-bands nbands))
    (prog1
        (cond ((hdr-layer1-p hdr p) (setf nbands 32) +alloc-l1+)
              ((not (hdr-mpeg1-p hdr p)) (setf nbands 30) +alloc-l2m2+)
              (t (let ((sr (hdr-sample-rate hdr p))
                       (kbps (ash (hdr-bitrate-kbps hdr p) (if (= mode 3) 0 -1))))
                   (declare (type (unsigned-byte 2) sr) (type (unsigned-byte 9) kbps))
                   (when (zerop kbps) (setf kbps 192))
                   (if (< kbps 56)
                       (progn (setf nbands (if (= sr 2) 12 8)) +alloc-l2m1-lowrate+)
                       (progn (setf nbands (if (and (>= kbps 96) (/= sr 1)) 30 27)) +alloc-l2m1+)))))
      (setf (l12-scale-info-total-bands sci) nbands
            (l12-scale-info-stereo-bands sci) (min stereo-bands nbands)))))

(define-constant +deq-l12+
  (make-array 54 :element-type 'single-float :initial-contents
              (loop :for x :of-type u16 :in '(3 7 15 31 63 127 255 511 1023 2047 4095 8191 16383 32767 65535 3 5 9)
                    :append (list (/ 9.53674316f-7 x) (/ 7.56931807f-7 x) (/ 6.00777173f-7 x))))
  :test #'equalp)
(declaim (type floats +deq-l12+))

;; minimp3.h:377 L12_read_scalefactors
(declaim (ftype (function (bs octets octets u8 floats) (values null &optional)) l12-read-scalefactors))
(defun l12-read-scalefactors (bs bitalloc scfcod bands scf)
  (loop :for i :of-type fixnum :below bands
        :for ba :of-type u8 := (aref bitalloc i)
        :for mask :of-type fixnum := (if (zerop ba) 0 (+ 4 (logand 3 (ash 19 (- (aref scfcod i))))))
        :do (loop :with s :of-type single-float := 0f0
                  :for j :of-type fixnum :below 3
                  :when (logbitp (- 2 j) mask) :do
                    (let ((b (get-bits bs 6)))
                      (declare (type (integer 0 63) b))
                      (setf s (* (aref +deq-l12+ (+ (* 3 ba) -6 (rem b 3)))
                                 (float (ash 2097152 (- (truncate b 3))) 1f0))))
                  :do (setf (aref scf (+ (* 3 i) j)) s)))
  nil)

(define-constant +bitalloc-code-tab+
  (make-array 92 :element-type 'u8 :initial-contents
              '(0 17 3 4 5 6 7 8 9 10 11 12 13 14 15 16
                0 17 18 3 19 4 5 6 7 8 9 10 11 12 13 16
                0 17 18 3 19 4 5 16 0 17 18 16
                0 17 18 19 4 5 6 7 8 9 10 11 12 13 14 15
                0 17 18 3 19 4 5 6 7 8 9 10 11 12 13 14
                0 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
  :test #'equalp)
(declaim (type octets +bitalloc-code-tab+))

;; minimp3.h:401 L12_read_scale_info
(declaim (ftype (function (octets size-t bs l12-scale-info) (values null &optional)) l12-read-scale-info))
(defun l12-read-scale-info (hdr p bs sci)
  (let* ((alloc (l12-subband-alloc-table hdr p sci)) (total (l12-scale-info-total-bands sci))
         (stereo (l12-scale-info-stereo-bands sci)) (ba (l12-scale-info-bitalloc sci))
         (scfcod (l12-scale-info-scfcod sci)))
    (declare (type simple-vector alloc) (type u8 total stereo) (type octets ba scfcod))
    (loop :with k :of-type fixnum := 0 :with row :of-type fixnum := 0
          :with width :of-type (integer 0 16) := 0 :with offset :of-type fixnum := 0
          :for i :of-type fixnum :below total :do
            (when (= i k)
              (let ((entry (aref alloc row)))
                (declare (type l12-subband-alloc entry))
                (incf row)
                (incf k (l12-subband-alloc-band-count entry))
                (setf width (l12-subband-alloc-code-tab-width entry)
                      offset (l12-subband-alloc-tab-offset entry))))
            (let ((code (aref +bitalloc-code-tab+ (+ offset (get-bits bs width)))))
              (declare (type u8 code))
              (setf (aref ba (* 2 i)) code
                    (aref ba (1+ (* 2 i)))
                    (cond ((< i stereo) (aref +bitalloc-code-tab+ (+ offset (get-bits bs width))))
                          ((plusp stereo) code) (t 0)))))
    (loop :for i :of-type fixnum :below (* 2 total) :do
      (setf (aref scfcod i) (cond ((zerop (aref ba i)) 6) ((hdr-layer1-p hdr p) 2) (t (get-bits bs 2)))))
    (l12-read-scalefactors bs ba scfcod (* 2 total) (l12-scale-info-scf sci))
    (loop :for i :of-type fixnum :from stereo :below total :do (setf (aref ba (1+ (* 2 i))) 0)))
  nil)

;; minimp3.h:449 L12_dequantize_granule
(declaim (ftype (function (floats (integer 0 8) bs l12-scale-info (member 1 3)) (values (member 4 12) &optional)) l12-dequantize-granule))
(defun l12-dequantize-granule (grbuf start bs sci group-size)
  (let ((ba (l12-scale-info-bitalloc sci)) (nb (* 2 (l12-scale-info-total-bands sci))))
    (declare (type octets ba) (type fixnum nb))
    (loop :for j :of-type fixnum :below 4 :do
      (loop :with dst :of-type fixnum := (+ start (* group-size j))
            :for i :of-type fixnum :below nb :for bits :of-type u8 := (aref ba i) :do
              (cond ((zerop bits))
                    ((< bits 17)
                     (let ((half (1- (ash 1 (1- bits)))))
                       (declare (type fixnum half))
                       (loop :for k :of-type fixnum :below group-size :do
                         (setf (aref grbuf (+ dst k)) (float (- (get-bits bs bits) half) 1f0)))))
                    (t (let* ((base (ecase bits (17 3) (18 5) (19 9)))
                              (code (get-bits bs (- (+ base 2) (ash base -3)))))
                         (declare (type (member 3 5 9) base) (type u16 code))
                         (loop :for k :of-type fixnum :below group-size :do
                           (setf (aref grbuf (+ dst k)) (float (- (rem code base) (ash base -1)) 1f0)
                                 code (truncate code base))))))
              (incf dst (if (evenp i) 576 -558)))))
  (* group-size 4))

;; minimp3.h:484 L12_apply_scf_384
(declaim (ftype (function (l12-scale-info (integer 0 2) floats) (values null &optional)) l12-apply-scf-384))
(defun l12-apply-scf-384 (sci scale dst)
  (let ((stereo (* 18 (l12-scale-info-stereo-bands sci)))
        (total (* 18 (l12-scale-info-total-bands sci)))
        (scf (l12-scale-info-scf sci)))
    (declare (type fixnum stereo total) (type floats scf))
    (replace dst dst :start1 (+ 576 stereo) :start2 stereo :end2 total)
    (loop :for i :of-type fixnum :from 0 :below total :by 18
          :for s :of-type fixnum :from scale :by 6
          :for l :of-type single-float := (aref scf s)
          :for r :of-type single-float := (aref scf (+ s 3)) :do
            (loop :for k :of-type fixnum :from i :below (+ i 12) :do
              (setf (aref dst k) (* (aref dst k) l)
                    (aref dst (+ k 576)) (* (aref dst (+ k 576)) r)))))
  nil)

(define-constant +scf-long+
  (vector
    (make-array 23 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 8 10 12 14 16 20 24 28 32 38 46 52 60 68 58 54 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(12 12 12 12 12 12 16 20 24 28 32 40 48 56 64 76 90 2 2 2 2 2 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 8 10 12 14 16 20 24 28 32 38 46 52 60 68 58 54 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 8 10 12 14 16 18 22 26 32 38 46 54 62 70 76 36 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 8 10 12 14 16 20 24 28 32 38 46 52 60 68 58 54 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 8 8 10 12 16 20 24 28 34 42 50 54 76 158 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 6 8 10 12 16 18 22 28 34 40 46 54 54 192 0))
    (make-array 23 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 8 10 12 16 20 24 30 38 46 56 68 84 102 26 0)))
  :test #'equalp)
(declaim (type simple-vector +scf-long+))

(define-constant +scf-short+
  (vector
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 30 30 30 40 40 40
        18 18 18 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(8 8 8 8 8 8 8 8 8 12 12 12 16 16 16 20 20 20 24 24 24 28 28 28 36 36 36 2 2 2 2 2 2 2 2 2 26
        26 26 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 6 6 6 6 6 6 8 8 8 10 10 10 14 14 14 18 18 18 26 26 26 32 32 32 42 42 42 18
        18 18 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 32 32 32 44 44 44
        12 12 12 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 30 30 30 40 40 40
        18 18 18 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 4 4 4 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 22 22 22 30 30 30 56
        56 56 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 4 4 4 6 6 6 6 6 6 10 10 10 12 12 12 14 14 14 16 16 16 20 20 20 26 26 26 66
        66 66 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 4 4 4 4 4 4 6 6 6 8 8 8 12 12 12 16 16 16 20 20 20 26 26 26 34 34 34 42 42 42 12
        12 12 0)))
  :test #'equalp)
(declaim (type simple-vector +scf-short+))

(define-constant +scf-mixed+
  (vector
    (make-array 37 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 30 30 30 40 40 40 18 18
        18 0))
    (make-array 40 :element-type 'u8 :initial-contents
      '(12 12 12 4 4 4 8 8 8 12 12 12 16 16 16 20 20 20 24 24 24 28 28 28 36 36 36 2 2 2 2 2 2 2 2 2
        26 26 26 0))
    (make-array 37 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 6 6 6 6 6 6 8 8 8 10 10 10 14 14 14 18 18 18 26 26 26 32 32 32 42 42 42 18 18 18
        0))
    (make-array 37 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 32 32 32 44 44 44 12 12
        12 0))
    (make-array 37 :element-type 'u8 :initial-contents
      '(6 6 6 6 6 6 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 24 24 24 30 30 30 40 40 40 18 18
        18 0))
    (make-array 39 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 4 4 4 6 6 6 8 8 8 10 10 10 12 12 12 14 14 14 18 18 18 22 22 22 30 30 30 56
        56 56 0))
    (make-array 39 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 4 4 4 6 6 6 6 6 6 10 10 10 12 12 12 14 14 14 16 16 16 20 20 20 26 26 26 66
        66 66 0))
    (make-array 39 :element-type 'u8 :initial-contents
      '(4 4 4 4 4 4 6 6 4 4 4 6 6 6 8 8 8 12 12 12 16 16 16 20 20 20 26 26 26 34 34 34 42 42 42 12
        12 12 0)))
  :test #'equalp)
(declaim (type simple-vector +scf-mixed+))

;; minimp3.h:499 L3_read_side_info
(declaim (ftype (function (bs simple-vector octets size-t) (values (integer -1 511) &optional)) l3-read-side-info))
(defun l3-read-side-info (bs granules hdr p)
  (let* ((mono (hdr-mono-p hdr p)) (mpeg1 (hdr-mpeg1-p hdr p))
         (channels (if mono 1 2)) (gr-count (if mpeg1 (* 2 channels) channels))
         (sr (max 0 (1- (hdr-my-sample-rate hdr p))))
         (main-data-begin (if mpeg1 (get-bits bs 9) (ash (get-bits bs (+ 8 channels)) (- channels))))
         (scfsi (if mpeg1 (get-bits bs (+ 7 gr-count)) 0)) (part-23-sum 0))
    (declare (type boolean mono mpeg1) (type (integer 1 4) channels gr-count)
             (type (integer 0 7) sr) (type (integer 0 511) main-data-begin)
             (type u16 scfsi part-23-sum))
    (loop :for i :of-type fixnum :below gr-count
          :for gr :of-type (or null l3-gr-info) := (aref granules i)
          :for regions :of-type octets := (l3-gr-info-region-count gr)
          :for selectors :of-type octets := (l3-gr-info-table-select gr)
          :for gain :of-type octets := (l3-gr-info-subblock-gain gr)
          :for tables :of-type u16 := 0 :do
            (when mono (setf scfsi (ldb (byte 16 0) (ash scfsi 4))))
            (incf part-23-sum (setf (l3-gr-info-part-23-length gr) (get-bits bs 12)))
            (when (> (setf (l3-gr-info-big-values gr) (get-bits bs 9)) 288)
              (return-from l3-read-side-info -1))
            (setf (l3-gr-info-global-gain gr) (get-bits bs 8)
                  (l3-gr-info-scalefac-compress gr) (get-bits bs (if mpeg1 4 9))
                  (l3-gr-info-sfbtab gr) (aref +scf-long+ sr)
                  (l3-gr-info-n-long-sfb gr) 22 (l3-gr-info-n-short-sfb gr) 0)
            (if (plusp (get-bits bs 1))
                (progn
                  (when (zerop (setf (l3-gr-info-block-type gr) (get-bits bs 2)))
                    (return-from l3-read-side-info -1))
                  (setf (l3-gr-info-mixed-block-flag gr) (get-bits bs 1)
                        (aref regions 0) 7 (aref regions 1) 255)
                  (when (= 2 (l3-gr-info-block-type gr))
                    (setf scfsi (logand scfsi #x0f0f))
                    (if (zerop (l3-gr-info-mixed-block-flag gr))
                        (setf (aref regions 0) 8 (l3-gr-info-sfbtab gr) (aref +scf-short+ sr)
                              (l3-gr-info-n-long-sfb gr) 0 (l3-gr-info-n-short-sfb gr) 39)
                        (setf (l3-gr-info-sfbtab gr) (aref +scf-mixed+ sr)
                              (l3-gr-info-n-long-sfb gr) (if mpeg1 8 6)
                              (l3-gr-info-n-short-sfb gr) 30)))
                  (setf tables (ash (get-bits bs 10) 5))
                  (loop :for j :of-type fixnum :below 3 :do (setf (aref gain j) (get-bits bs 3))))
                (setf (l3-gr-info-block-type gr) 0 (l3-gr-info-mixed-block-flag gr) 0
                      tables (get-bits bs 15) (aref regions 0) (get-bits bs 4)
                      (aref regions 1) (get-bits bs 3) (aref regions 2) 255))
            (setf (aref selectors 0) (ash tables -10)
                  (aref selectors 1) (ldb (byte 5 5) tables) (aref selectors 2) (logand tables 31)
                  (l3-gr-info-preflag gr) (if mpeg1 (get-bits bs 1) (if (>= (l3-gr-info-scalefac-compress gr) 500) 1 0))
                  (l3-gr-info-scalefac-scale gr) (get-bits bs 1) (l3-gr-info-count1-table gr) (get-bits bs 1)
                  (l3-gr-info-scfsi gr) (ash scfsi -12) scfsi (ldb (byte 16 0) (ash scfsi 4))))
    (if (> (+ part-23-sum (bs-pos bs)) (+ (bs-limit bs) (* 8 main-data-begin))) -1 main-data-begin)))

;; minimp3.h:624 L3_read_scalefactors
(declaim (ftype (function (octets octets (member 0 39) octets octets fixnum bs (integer -16 15))
                         (values null &optional)) l3-read-scalefactors))
(defun l3-read-scalefactors (scf ist-pos ist scf-size scf-count part bs scfsi)
  (let ((offset 0))
    (declare (type (integer 0 37) offset))
    (loop :for i :of-type fixnum :below 4
          :for cnt :of-type u8 := (aref scf-count (+ part i))
          :for bits :of-type (integer 0 16) := (aref scf-size i)
          :while (plusp cnt) :do
            (cond ((logbitp 3 scfsi)
                   (replace scf ist-pos :start1 offset :start2 (+ ist offset) :end2 (+ ist offset cnt)))
                  ((zerop bits)
                   (fill scf 0 :start offset :end (+ offset cnt))
                   (fill ist-pos 0 :start (+ ist offset) :end (+ ist offset cnt)))
                  (t (let ((max-scf (if (minusp scfsi) (1- (ash 1 bits)) -1)))
                       (declare (type fixnum max-scf))
                       (loop :for k :of-type fixnum :from offset :below (+ offset cnt)
                             :for s :of-type u8 := (get-bits bs bits) :do
                               (setf (aref ist-pos (+ ist k)) (if (= s max-scf) 255 s)
                                     (aref scf k) s)))))
            (incf offset cnt)
            (setf scfsi (if (minusp scfsi) -16 (logand 15 (ash scfsi 1)))))
    (fill scf 0 :start offset :end (+ offset 3)))
  nil)

(define-constant +expfrac+
  (make-array 4 :element-type 'single-float :initial-contents
    '(9.31322575f-10 7.83145814f-10 6.58544508f-10 5.53767716f-10))
  :test #'equalp)
(declaim (type floats +expfrac+))

;; minimp3.h:657 L3_ldexp_q2
(declaim (inline l3-ldexp-q2))
(declaim (ftype (function (single-float (integer 0 1020)) (values single-float &optional)) l3-ldexp-q2))
(defun l3-ldexp-q2 (y exp-q2)
  (loop :with remaining :of-type (integer 0 1020) := exp-q2
        :for e :of-type (integer 0 120) := (min 120 remaining) :do
          (setf y (* y (scale-float (aref +expfrac+ (logand e 3)) (- 30 (ash e -2)))))
          (decf remaining e)
        :until (zerop remaining))
  y)

(define-constant +scf-partitions+
  (vector
    (make-array 28 :element-type 'u8 :initial-contents
      '(6 5 5 5 6 5 5 5 6 5 7 3 11 10 0 0 7 7 7 0 6 6 6 3 8 8 5 0))
    (make-array 28 :element-type 'u8 :initial-contents
      '(8 9 6 12 6 9 9 9 6 9 12 6 15 18 0 0 6 15 12 0 6 12 9 6 6 18 9 0))
    (make-array 28 :element-type 'u8 :initial-contents
      '(9 9 6 12 9 9 9 9 9 9 12 6 18 18 0 0 12 12 12 0 12 9 9 6 15 12 9 0)))
  :test #'equalp)
(declaim (type simple-vector +scf-partitions+))

(define-constant +scfc-decode+
  (make-array 16 :element-type 'u8 :initial-contents
    '(0 1 2 3 12 5 6 7 9 10 11 13 14 15 18 19))
  :test #'equalp)
(declaim (type octets +scfc-decode+))

(define-constant +mod+
  (make-array 24 :element-type 'u8 :initial-contents
    '(5 5 4 4 5 5 4 1 4 3 1 1 5 6 6 1 4 4 4 1 4 3 1 1))
  :test #'equalp)
(declaim (type octets +mod+))

(define-constant +preamp+
  (make-array 10 :element-type 'u8 :initial-contents
    '(1 1 1 1 2 2 3 3 3 2))
  :test #'equalp)
(declaim (type octets +preamp+))

;; minimp3.h:669 L3_decode_scalefactors
(declaim (ftype (function (octets octets bs l3-gr-info floats (integer 0 1)) (values null &optional)) l3-decode-scalefactors))
(defun l3-decode-scalefactors (hdr ist-pos bs gr scf ch)
  (let* ((short (l3-gr-info-n-short-sfb gr)) (long (l3-gr-info-n-long-sfb gr))
         (partition (aref +scf-partitions+ (+ (if (plusp short) 1 0) (if (zerop long) 1 0))))
         (scf-size (octet-array 4)) (iscf (octet-array 40))
         (shift (1+ (l3-gr-info-scalefac-scale gr))) (scfsi (l3-gr-info-scfsi gr))
         (compress (l3-gr-info-scalefac-compress gr)) (part 0))
    (declare (type u8 short long) (type octets partition scf-size iscf)
             (type (integer 1 2) shift) (type (integer -16 15) scfsi) (type u16 compress)
             (type (integer 0 24) part) (dynamic-extent scf-size iscf))
    (if (hdr-mpeg1-p hdr 0)
        (let ((code (aref +scfc-decode+ compress)))
          (declare (type u8 code))
          (setf (aref scf-size 0) (ash code -2) (aref scf-size 1) (aref scf-size 0)
                (aref scf-size 2) (logand code 3) (aref scf-size 3) (aref scf-size 2)))
        (let ((ist (if (and (= ch 1) (hdr-i-stereo-p hdr 0)) 1 0)))
          (declare (type bit ist))
          (loop :for k :of-type (integer 0 24) :from (* 12 ist) :by 4
                :for sfc :of-type (integer -512 511) := (ash compress (- ist)) :then (- sfc product)
                :for product :of-type (integer 1 512) := 1
                :while (>= sfc 0) :do
                  (loop :for i :of-type (integer -1 3) :downfrom 3 :to 0
                        :for base :of-type (integer 1 6) := (aref +mod+ (+ k i)) :do
                          (setf (aref scf-size i) (rem (truncate sfc product) base))
                          (setf product (the (integer 1 512) (* product base))))
                  (setf part (+ k 4)))
          (setf scfsi -16)))
    (l3-read-scalefactors iscf ist-pos (if (zerop ch) 0 39) scf-size partition part bs scfsi)
    (cond ((plusp short)
           (let ((sh (- 3 shift)) (gain (l3-gr-info-subblock-gain gr)))
             (declare (type (integer 1 2) sh) (type octets gain))
             (loop :for i :of-type fixnum :from long :below (+ long short) :by 3 :do
               (loop :for j :of-type fixnum :below 3 :do
                 (incf (aref iscf (+ i j)) (ash (aref gain j) sh))))))
          ((plusp (l3-gr-info-preflag gr))
           (loop :for i :of-type fixnum :below 10 :do (incf (aref iscf (+ 11 i)) (aref +preamp+ i)))))
    (let ((gain (l3-ldexp-q2 2048f0 (- 258 (l3-gr-info-global-gain gr) (if (hdr-ms-stereo-p hdr 0) -2 0)))))
      (declare (type single-float gain))
      (loop :for i :of-type fixnum :below (+ long short) :do
        (setf (aref scf i) (l3-ldexp-q2 gain (ash (aref iscf i) shift))))))
  nil)

(define-constant +pow43+
  (make-array 145 :element-type 'single-float :initial-contents
    '(0f0 -1f0 -2.519842f0 -4.326749f0 -6.349604f0 -8.549880f0 -10.902724f0 -13.390518f0
      -16.000000f0 -18.720754f0 -21.544347f0 -24.463781f0 -27.473142f0 -30.567351f0 -33.741992f0
      -36.993181f0 0f0 1f0 2.519842f0 4.326749f0 6.349604f0 8.549880f0 10.902724f0 13.390518f0
      16.000000f0 18.720754f0 21.544347f0 24.463781f0 27.473142f0 30.567351f0 33.741992f0
      36.993181f0 40.317474f0 43.711787f0 47.173345f0 50.699631f0 54.288352f0 57.937408f0
      61.644865f0 65.408941f0 69.227979f0 73.100443f0 77.024898f0 81.000000f0 85.024491f0
      89.097188f0 93.216975f0 97.382800f0 101.593667f0 105.848633f0 110.146801f0 114.487321f0
      118.869381f0 123.292209f0 127.755065f0 132.257246f0 136.798076f0 141.376907f0 145.993119f0
      150.646117f0 155.335327f0 160.060199f0 164.820202f0 169.614826f0 174.443577f0 179.305980f0
      184.201575f0 189.129918f0 194.090580f0 199.083145f0 204.107210f0 209.162385f0 214.248292f0
      219.364564f0 224.510845f0 229.686789f0 234.892058f0 240.126328f0 245.389280f0 250.680604f0
      256.000000f0 261.347174f0 266.721841f0 272.123723f0 277.552547f0 283.008049f0 288.489971f0
      293.998060f0 299.532071f0 305.091761f0 310.676898f0 316.287249f0 321.922592f0 327.582707f0
      333.267377f0 338.976394f0 344.709550f0 350.466646f0 356.247482f0 362.051866f0 367.879608f0
      373.730522f0 379.604427f0 385.501143f0 391.420496f0 397.362314f0 403.326427f0 409.312672f0
      415.320884f0 421.350905f0 427.402579f0 433.475750f0 439.570269f0 445.685987f0 451.822757f0
      457.980436f0 464.158883f0 470.357960f0 476.577530f0 482.817459f0 489.077615f0 495.357868f0
      501.658090f0 507.978156f0 514.317941f0 520.677324f0 527.056184f0 533.454404f0 539.871867f0
      546.308458f0 552.764065f0 559.238575f0 565.731879f0 572.243870f0 578.774440f0 585.323483f0
      591.890898f0 598.476581f0 605.080431f0 611.702349f0 618.342238f0 625.000000f0 631.675540f0
      638.368763f0 645.079578f0))
  :test #'equalp)
(declaim (type floats +pow43+))

;; minimp3.h:745 L3_pow_43
(declaim (inline l3-pow-43))
(declaim (ftype (function ((integer 0 8206)) (values single-float &optional)) l3-pow-43))
(defun l3-pow-43 (x)
  (if (< x 129)
      (aref +pow43+ (+ 16 x))
      (let* ((mult (if (< x 1024) 16f0 256f0))
             (scaled (if (< x 1024) (ash x 3) x))
             (sign (logand (* 2 scaled) 64))
             (frac (/ (float (- (logand scaled 63) sign) 1f0)
                      (float (+ (logandc2 scaled 63) sign) 1f0))))
        (declare (type single-float mult frac) (type (integer 0 8206) scaled) (type (member 0 64) sign))
        (* (aref +pow43+ (+ 16 (ash (+ scaled sign) -6)))
           (+ 1f0 (* frac (+ #.(/ 4f0 3f0) (* frac #.(/ 2f0 9f0))))) mult))))

(define-constant +huffman-tabs+
  (make-array 2164 :element-type 'i16 :initial-contents
    '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 785 785 785 785 784 784 784
      784 513 513 513 513 513 513 513 513 256 256 256 256 256 256 256 256 256 256 256 256 256 256
      256 256 -255 1313 1298 1282 785 785 785 785 784 784 784 784 769 769 769 769 256 256 256 256
      256 256 256 256 256 256 256 256 256 256 256 256 290 288 -255 1313 1298 1282 769 769 769 769
      529 529 529 529 529 529 529 529 528 528 528 528 528 528 528 528 512 512 512 512 512 512 512
      512 290 288 -253 -318 -351 -367 785 785 785 785 784 784 784 784 769 769 769 769 256 256 256
      256 256 256 256 256 256 256 256 256 256 256 256 256 819 818 547 547 275 275 275 275 561 560
      515 546 289 274 288 258 -254 -287 1329 1299 1314 1312 1057 1057 1042 1042 1026 1026 784 784
      784 784 529 529 529 529 529 529 529 529 769 769 769 769 768 768 768 768 563 560 306 306 291
      259 -252 -413 -477 -542 1298 -575 1041 1041 784 784 784 784 769 769 769 769 256 256 256 256
      256 256 256 256 256 256 256 256 256 256 256 256 -383 -399 1107 1092 1106 1061 849 849 789 789
      1104 1091 773 773 1076 1075 341 340 325 309 834 804 577 577 532 532 516 516 832 818 803 816
      561 561 531 531 515 546 289 289 288 258 -252 -429 -493 -559 1057 1057 1042 1042 529 529 529
      529 529 529 529 529 784 784 784 784 769 769 769 769 512 512 512 512 512 512 512 512 -382 1077
      -415 1106 1061 1104 849 849 789 789 1091 1076 1029 1075 834 834 597 581 340 340 339 324 804
      833 532 532 832 772 818 803 817 787 816 771 290 290 290 290 288 258 -253 -349 -414 -447 -463
      1329 1299 -479 1314 1312 1057 1057 1042 1042 1026 1026 785 785 785 785 784 784 784 784 769 769
      769 769 768 768 768 768 -319 851 821 -335 836 850 805 849 341 340 325 336 533 533 579 579 564
      564 773 832 578 548 563 516 321 276 306 291 304 259 -251 -572 -733 -830 -863 -879 1041 1041
      784 784 784 784 769 769 769 769 256 256 256 256 256 256 256 256 256 256 256 256 256 256 256
      256 -511 -527 -543 1396 1351 1381 1366 1395 1335 1380 -559 1334 1138 1138 1063 1063 1350 1392
      1031 1031 1062 1062 1364 1363 1120 1120 1333 1348 881 881 881 881 375 374 359 373 343 358 341
      325 791 791 1123 1122 -703 1105 1045 -719 865 865 790 790 774 774 1104 1029 338 293 323 308
      -799 -815 833 788 772 818 803 816 322 292 307 320 561 531 515 546 289 274 288 258 -251 -525
      -605 -685 -765 -831 -846 1298 1057 1057 1312 1282 785 785 785 785 784 784 784 784 769 769 769
      769 512 512 512 512 512 512 512 512 1399 1398 1383 1367 1382 1396 1351 -511 1381 1366 1139
      1139 1079 1079 1124 1124 1364 1349 1363 1333 882 882 882 882 807 807 807 807 1094 1094 1136
      1136 373 341 535 535 881 775 867 822 774 -591 324 338 -671 849 550 550 866 864 609 609 293 336
      534 534 789 835 773 -751 834 804 308 307 833 788 832 772 562 562 547 547 305 275 560 515 290
      290 -252 -397 -477 -557 -622 -653 -719 -735 -750 1329 1299 1314 1057 1057 1042 1042 1312 1282
      1024 1024 785 785 785 785 784 784 784 784 769 769 769 769 -383 1127 1141 1111 1126 1140 1095
      1110 869 869 883 883 1079 1109 882 882 375 374 807 868 838 881 791 -463 867 822 368 263 852
      837 836 -543 610 610 550 550 352 336 534 534 865 774 851 821 850 805 593 533 579 564 773 832
      578 578 548 548 577 577 307 276 306 291 516 560 259 259 -250 -2107 -2507 -2764 -2909 -2974
      -3007 -3023 1041 1041 1040 1040 769 769 769 769 256 256 256 256 256 256 256 256 256 256 256
      256 256 256 256 256 -767 -1052 -1213 -1277 -1358 -1405 -1469 -1535 -1550 -1582 -1614 -1647
      -1662 -1694 -1726 -1759 -1774 -1807 -1822 -1854 -1886 1565 -1919 -1935 -1951 -1967 1731 1730
      1580 1717 -1983 1729 1564 -1999 1548 -2015 -2031 1715 1595 -2047 1714 -2063 1610 -2079 1609
      -2095 1323 1323 1457 1457 1307 1307 1712 1547 1641 1700 1699 1594 1685 1625 1442 1442 1322
      1322 -780 -973 -910 1279 1278 1277 1262 1276 1261 1275 1215 1260 1229 -959 974 974 989 989
      -943 735 478 478 495 463 506 414 -1039 1003 958 1017 927 942 987 957 431 476 1272 1167 1228
      -1183 1256 -1199 895 895 941 941 1242 1227 1212 1135 1014 1014 490 489 503 487 910 1013 985
      925 863 894 970 955 1012 847 -1343 831 755 755 984 909 428 366 754 559 -1391 752 486 457 924
      997 698 698 983 893 740 740 908 877 739 739 667 667 953 938 497 287 271 271 683 606 590 712
      726 574 302 302 738 736 481 286 526 725 605 711 636 724 696 651 589 681 666 710 364 467 573
      695 466 466 301 465 379 379 709 604 665 679 316 316 634 633 436 436 464 269 424 394 452 332
      438 363 347 408 393 448 331 422 362 407 392 421 346 406 391 376 375 359 1441 1306 -2367 1290
      -2383 1337 -2399 -2415 1426 1321 -2431 1411 1336 -2447 -2463 -2479 1169 1169 1049 1049 1424
      1289 1412 1352 1319 -2495 1154 1154 1064 1064 1153 1153 416 390 360 404 403 389 344 374 373
      343 358 372 327 357 342 311 356 326 1395 1394 1137 1137 1047 1047 1365 1392 1287 1379 1334
      1364 1349 1378 1318 1363 792 792 792 792 1152 1152 1032 1032 1121 1121 1046 1046 1120 1120
      1030 1030 -2895 1106 1061 1104 849 849 789 789 1091 1076 1029 1090 1060 1075 833 833 309 324
      532 532 832 772 818 803 561 561 531 560 515 546 289 274 288 258 -250 -1179 -1579 -1836 -1996
      -2124 -2253 -2333 -2413 -2477 -2542 -2574 -2607 -2622 -2655 1314 1313 1298 1312 1282 785 785
      785 785 1040 1040 1025 1025 768 768 768 768 -766 -798 -830 -862 -895 -911 -927 -943 -959 -975
      -991 -1007 -1023 -1039 -1055 -1070 1724 1647 -1103 -1119 1631 1767 1662 1738 1708 1723 -1135
      1780 1615 1779 1599 1677 1646 1778 1583 -1151 1777 1567 1737 1692 1765 1722 1707 1630 1751
      1661 1764 1614 1736 1676 1763 1750 1645 1598 1721 1691 1762 1706 1582 1761 1566 -1167 1749
      1629 767 766 751 765 494 494 735 764 719 749 734 763 447 447 748 718 477 506 431 491 446 476
      461 505 415 430 475 445 504 399 460 489 414 503 383 474 429 459 502 502 746 752 488 398 501
      473 413 472 486 271 480 270 -1439 -1455 1357 -1471 -1487 -1503 1341 1325 -1519 1489 1463 1403
      1309 -1535 1372 1448 1418 1476 1356 1462 1387 -1551 1475 1340 1447 1402 1386 -1567 1068 1068
      1474 1461 455 380 468 440 395 425 410 454 364 467 466 464 453 269 409 448 268 432 1371 1473
      1432 1417 1308 1460 1355 1446 1459 1431 1083 1083 1401 1416 1458 1445 1067 1067 1370 1457 1051
      1051 1291 1430 1385 1444 1354 1415 1400 1443 1082 1082 1173 1113 1186 1066 1185 1050 -1967
      1158 1128 1172 1097 1171 1081 -1983 1157 1112 416 266 375 400 1170 1142 1127 1065 793 793 1169
      1033 1156 1096 1141 1111 1155 1080 1126 1140 898 898 808 808 897 897 792 792 1095 1152 1032
      1125 1110 1139 1079 1124 882 807 838 881 853 791 -2319 867 368 263 822 852 837 866 806 865
      -2399 851 352 262 534 534 821 836 594 594 549 549 593 593 533 533 848 773 579 579 564 578 548
      563 276 276 577 576 306 291 516 560 305 305 275 259 -251 -892 -2058 -2620 -2828 -2957 -3023
      -3039 1041 1041 1040 1040 769 769 769 769 256 256 256 256 256 256 256 256 256 256 256 256 256
      256 256 256 -511 -527 -543 -559 1530 -575 -591 1528 1527 1407 1526 1391 1023 1023 1023 1023
      1525 1375 1268 1268 1103 1103 1087 1087 1039 1039 1523 -604 815 815 815 815 510 495 509 479
      508 463 507 447 431 505 415 399 -734 -782 1262 -815 1259 1244 -831 1258 1228 -847 -863 1196
      -879 1253 987 987 748 -767 493 493 462 477 414 414 686 669 478 446 461 445 474 429 487 458 412
      471 1266 1264 1009 1009 799 799 -1019 -1276 -1452 -1581 -1677 -1757 -1821 -1886 -1933 -1997
      1257 1257 1483 1468 1512 1422 1497 1406 1467 1496 1421 1510 1134 1134 1225 1225 1466 1451 1374
      1405 1252 1252 1358 1480 1164 1164 1251 1251 1238 1238 1389 1465 -1407 1054 1101 -1423 1207
      -1439 830 830 1248 1038 1237 1117 1223 1148 1236 1208 411 426 395 410 379 269 1193 1222 1132
      1235 1221 1116 976 976 1192 1162 1177 1220 1131 1191 963 963 -1647 961 780 -1663 558 558 994
      993 437 408 393 407 829 978 813 797 947 -1743 721 721 377 392 844 950 828 890 706 706 812 859
      796 960 948 843 934 874 571 571 -1919 690 555 689 421 346 539 539 944 779 918 873 932 842 903
      888 570 570 931 917 674 674 -2575 1562 -2591 1609 -2607 1654 1322 1322 1441 1441 1696 1546
      1683 1593 1669 1624 1426 1426 1321 1321 1639 1680 1425 1425 1305 1305 1545 1668 1608 1623 1667
      1592 1638 1666 1320 1320 1652 1607 1409 1409 1304 1304 1288 1288 1664 1637 1395 1395 1335 1335
      1622 1636 1394 1394 1319 1319 1606 1621 1392 1392 1137 1137 1137 1137 345 390 360 375 404 373
      1047 -2751 -2767 -2783 1062 1121 1046 -2799 1077 -2815 1106 1061 789 789 1105 1104 263 355 310
      340 325 354 352 262 339 324 1091 1076 1029 1090 1060 1075 833 833 788 788 1088 1028 818 818
      803 803 561 561 531 531 816 771 546 546 289 274 288 258 -253 -317 -381 -446 -478 -509 1279
      1279 -811 -1179 -1451 -1756 -1900 -2028 -2189 -2253 -2333 -2414 -2445 -2511 -2526 1313 1298
      -2559 1041 1041 1040 1040 1025 1025 1024 1024 1022 1007 1021 991 1020 975 1019 959 687 687
      1018 1017 671 671 655 655 1016 1015 639 639 758 758 623 623 757 607 756 591 755 575 754 559
      543 543 1009 783 -575 -621 -685 -749 496 -590 750 749 734 748 974 989 1003 958 988 973 1002
      942 987 957 972 1001 926 986 941 971 956 1000 910 985 925 999 894 970 -1071 -1087 -1102 1390
      -1135 1436 1509 1451 1374 -1151 1405 1358 1480 1420 -1167 1507 1494 1389 1342 1465 1435 1450
      1326 1505 1310 1493 1373 1479 1404 1492 1464 1419 428 443 472 397 736 526 464 464 486 457 442
      471 484 482 1357 1449 1434 1478 1388 1491 1341 1490 1325 1489 1463 1403 1309 1477 1372 1448
      1418 1433 1476 1356 1462 1387 -1439 1475 1340 1447 1402 1474 1324 1461 1371 1473 269 448 1432
      1417 1308 1460 -1711 1459 -1727 1441 1099 1099 1446 1386 1431 1401 -1743 1289 1083 1083 1160
      1160 1458 1445 1067 1067 1370 1457 1307 1430 1129 1129 1098 1098 268 432 267 416 266 400 -1887
      1144 1187 1082 1173 1113 1186 1066 1050 1158 1128 1143 1172 1097 1171 1081 420 391 1157 1112
      1170 1142 1127 1065 1169 1049 1156 1096 1141 1111 1155 1080 1126 1154 1064 1153 1140 1095 1048
      -2159 1125 1110 1137 -2175 823 823 1139 1138 807 807 384 264 368 263 868 838 853 791 867 822
      852 837 866 806 865 790 -2319 851 821 836 352 262 850 805 849 -2399 533 533 835 820 336 261
      578 548 563 577 532 532 832 772 562 562 547 547 305 275 560 515 290 290 288 258))
  :test #'equalp)
(declaim (type shorts +huffman-tabs+))

(define-constant +tab32+
  (make-array 28 :element-type 'u8 :initial-contents
    '(130 162 193 209 44 28 76 140 9 9 9 9 9 9 9 9 190 254 222 238 126 94 157 157 109 61 173 205))
  :test #'equalp)
(declaim (type octets +tab32+))

(define-constant +tab33+
  (make-array 16 :element-type 'u8 :initial-contents
    '(252 236 220 204 188 172 156 140 124 108 92 76 60 44 28 12))
  :test #'equalp)
(declaim (type octets +tab33+))

(define-constant +tabindex+
  (make-array 32 :element-type 'i16 :initial-contents
    '(0 32 64 98 0 132 180 218 292 364 426 538 648 746 0 1126 1460 1460 1460 1460 1460 1460 1460
      1460 1842 1842 1842 1842 1842 1842 1842 1842))
  :test #'equalp)
(declaim (type shorts +tabindex+))

(define-constant +linbits+
  (make-array 32 :element-type 'u8 :initial-contents
    '(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 2 3 4 6 8 10 13 4 5 6 7 8 9 11 13))
  :test #'equalp)
(declaim (type octets +linbits+))

;; minimp3.h:766 L3_huffman
(declaim (ftype (function (floats (member 0 576) bs l3-gr-info floats i32) (values null &optional)) l3-huffman))
(defun l3-huffman (dst start bs gr-info scf layer3gr-limit)
  (when (> (bs-pos bs) (bs-limit bs))
    (setf (bs-pos bs) layer3gr-limit)
    (return-from l3-huffman nil))
  (let* ((one 0f0) (region 0) (band 0) (big (l3-gr-info-big-values gr-info))
         (sfb (l3-gr-info-sfbtab gr-info)) (data (bs-buf bs))
         (pos (bs-pos bs)) (next (ash pos -3)) (shift (- (logand pos 7) 8))
         (end (ash (bs-limit bs) -3))
         (cache (ldb (byte 32 0)
                     (ash (logior (ash (aref data next) 24) (ash (aref data (+ next 1)) 16)
                                  (ash (aref data (+ next 2)) 8) (aref data (+ next 3)))
                          (logand pos 7))))
         (out start))
    (declare (type single-float one) (type (integer 0 40) band) (type (integer 0 3) region)
             (type (signed-byte 17) big) (type octets sfb data) (type i32 pos next end)
             (type (integer -8 31) shift)
             (type u32 cache) (type (integer 0 1152) out))
    (incf next 4)
    (flet ((peek (n)
             (declare (type (integer 1 13) n))
             (ash cache (- n 32)))
           (flush (count)
             (declare (type (integer 0 16) count))
             (setf cache (ldb (byte 32 0) (ash cache count)))
             (incf shift count))
           (refill ()
             (loop :while (>= shift 0) :do
               ;; Invalid data may consume past the frame; read zero guard bits.
               (when (< next end)
                 (setf cache (logior cache (ldb (byte 32 0) (ash (aref data next) shift)))))
               (incf next) (decf shift 8))))
      (declare (inline peek flush refill))
      (loop :while (plusp big) :do
        (let* ((tab (aref (l3-gr-info-table-select gr-info) region))
               (count (aref (l3-gr-info-region-count gr-info) region))
               (base (aref +tabindex+ tab)) (linbits (aref +linbits+ tab)))
          (declare (type u8 tab count) (type i16 base) (type (integer 0 13) linbits))
          (incf region)
          (loop :repeat (1+ count)
                :for np :of-type fixnum := (ash (aref sfb band) -1) :do
                  (setf one (aref scf band)) (incf band)
                  (loop :repeat (min big np) :do
                    (let* ((w 5) (leaf (aref +huffman-tabs+ (+ base (peek w)))))
                      (declare (type (integer 0 7) w) (type i16 leaf))
                      (loop :while (minusp leaf) :do
                        (flush w)
                        (setf w (logand leaf 7) leaf (aref +huffman-tabs+ (+ base (- (peek w) (ash leaf -3))))))
                      (flush (ash leaf -8))
                      (loop :repeat 2 :do
                        (let ((lsb (logand leaf 15)))
                          (declare (type (integer 0 8206) lsb))
                          (setf (aref dst out)
                                (if (and (= lsb 15) (plusp linbits))
                                    (progn (incf lsb (peek linbits)) (flush linbits) (refill)
                                           (let ((sample (* one (l3-pow-43 lsb))))
                                             (declare (type single-float sample))
                                             (if (logbitp 31 cache) (- sample) sample)))
                                    (* (aref +pow43+ (+ 16 lsb (- (* 16 (peek 1))))) one)))
                          (unless (zerop lsb) (flush 1)))
                        (incf out) (setf leaf (ash leaf -4)))
                      (refill)))
                  (decf big np)
                :until (<= big 0))))
      (let ((table (if (zerop (l3-gr-info-count1-table gr-info)) +tab32+ +tab33+))
            (np (1+ (- big))))
        (declare (type octets table) (type fixnum np))
        ;; Each count1 code covers two pairs, with a possible scalefactor change between them.
        (loop :named count1 :while (< out (+ start 576)) :do
          (let ((leaf (aref table (peek 4))))
            (declare (type u8 leaf))
            (unless (logbitp 3 leaf)
              (let ((width (logand leaf 3)))
                (declare (type (integer 0 3) width))
                (setf leaf (aref table (+ (ash leaf -3) (ldb (byte width (- 28 width)) cache))))))
            (flush (logand leaf 7))
            (when (> (+ (* next 8) -24 shift) layer3gr-limit) (return-from count1 nil))
            (loop :for j :of-type fixnum :below 4 :do
              (when (and (evenp j) (zerop (decf np)))
                (setf np (ash (aref sfb band) -1))
                (when (zerop np) (return-from count1 nil))
                (setf one (aref scf band)) (incf band))
              (when (logbitp (- 7 j) leaf)
                (setf (aref dst out) (if (logbitp 31 cache) (- one) one))
                (flush 1))
              (incf out))
            (refill))))))
  (setf (bs-pos bs) layer3gr-limit)
  nil)

;; minimp3.h:903 L3_midside_stereo
(declaim (ftype (function (floats (integer 0 576) (integer 0 576)) (values null &optional)) l3-midside-stereo))
(defun l3-midside-stereo (left start n)
  (loop :for i :of-type fixnum :from start :below (+ start n)
        :for j :of-type fixnum := (+ i 576)
        :for a :of-type single-float := (aref left i)
        :for b :of-type single-float := (aref left j) :do
          (setf (aref left i) (+ a b) (aref left j) (- a b)))
  nil)

;; minimp3.h:935 L3_intensity_stereo_band
(declaim (ftype (function (floats (integer 0 576) u8 single-float single-float) (values null &optional)) l3-intensity-stereo-band))
(defun l3-intensity-stereo-band (left start n kl kr)
  (loop :for i :of-type fixnum :from start :below (+ start n)
        :for x :of-type single-float := (aref left i) :do
          (setf (aref left (+ i 576)) (* x kr) (aref left i) (* x kl)))
  nil)

;; minimp3.h:945 L3_stereo_top_band
(declaim (ftype (function (floats octets (integer 0 39) shorts) (values null &optional)) l3-stereo-top-band))
(defun l3-stereo-top-band (right sfb nbands max-band)
  (fill max-band -1)
  (loop :with p :of-type (integer 576 1152) := 576
        :for i :of-type fixnum :below nbands :for n :of-type u8 := (aref sfb i) :do
          (when (loop :for k :of-type fixnum :from p :below (+ p n)
                      :thereis (not (zerop (aref right k))))
            (setf (aref max-band (rem i 3)) i))
          (incf p n))
  nil)

(define-constant +pan+
  (make-array 14 :element-type 'single-float :initial-contents
    '(0f0 1f0 0.21132487f0 0.78867513f0 0.36602540f0 0.63397460f0 0.5f0 0.5f0 0.63397460f0
      0.36602540f0 0.78867513f0 0.21132487f0 1f0 0f0))
  :test #'equalp)
(declaim (type floats +pan+))

;; minimp3.h:965 L3_stereo_process
(declaim (ftype (function (floats octets octets octets shorts bit) (values null &optional)) l3-stereo-process))
(defun l3-stereo-process (left ist-pos sfb hdr max-band mpeg2-sh)
  (let* ((mpeg1 (hdr-mpeg1-p hdr 0)) (max-pos (if mpeg1 7 64))
         (ms (hdr-test-ms-stereo-p hdr 0)) (scale (if ms 1.41421356f0 1f0)))
    (declare (type boolean mpeg1 ms) (type (member 7 64) max-pos) (type single-float scale))
    (loop :with p :of-type (integer 0 576) := 0
          :for i :of-type (integer 0 40) :from 0 :for n :of-type u8 := (aref sfb i)
          :while (plusp n) :do
            (let ((ipos (aref ist-pos (+ 39 i))))
              (declare (type u8 ipos))
              (cond ((and (> i (aref max-band (rem i 3))) (< ipos max-pos))
                     (let ((kl 1f0) (kr 1f0))
                       (declare (type single-float kl kr))
                       (if mpeg1
                           (setf kl (aref +pan+ (* 2 ipos)) kr (aref +pan+ (1+ (* 2 ipos))))
                           (progn
                             (setf kr (l3-ldexp-q2 1f0 (ash (ash (1+ ipos) -1) mpeg2-sh)))
                             (when (oddp ipos) (rotatef kl kr))))
                       (l3-intensity-stereo-band left p n (* kl scale) (* kr scale))))
                    (ms (l3-midside-stereo left p n))))
            (incf p n)))
  nil)

;; minimp3.h:1000 L3_intensity_stereo
(declaim (ftype (function (floats octets l3-gr-info l3-gr-info octets) (values null &optional)) l3-intensity-stereo))
(defun l3-intensity-stereo (left ist-pos gr right hdr)
  (let* ((max-band (short-array 3)) (sfb (l3-gr-info-sfbtab gr))
         (n-sfb (+ (l3-gr-info-n-long-sfb gr) (l3-gr-info-n-short-sfb gr)))
         (max-blocks (if (plusp (l3-gr-info-n-short-sfb gr)) 3 1))
         (default-pos (if (hdr-mpeg1-p hdr 0) 3 0)))
    (declare (type shorts max-band) (type octets sfb) (type (integer 0 39) n-sfb)
             (type (member 1 3) max-blocks) (type (member 0 3) default-pos) (dynamic-extent max-band))
    (l3-stereo-top-band left sfb n-sfb max-band)
    (when (plusp (l3-gr-info-n-long-sfb gr))
      (fill max-band (max (aref max-band 0) (aref max-band 1) (aref max-band 2))))
    (loop :for i :of-type fixnum :below max-blocks
          :for top :of-type fixnum := (+ n-sfb (- max-blocks) i)
          :for prev :of-type fixnum := (- top max-blocks) :do
            (setf (aref ist-pos (+ 39 top))
                  (if (>= (aref max-band i) prev) default-pos (aref ist-pos (+ 39 prev)))))
    (l3-stereo-process left ist-pos sfb hdr max-band (logand 1 (l3-gr-info-scalefac-compress right)))))

;; minimp3.h:1020 L3_reorder
(declaim (ftype (function (floats (integer 0 1152) floats octets u8) (values null &optional)) l3-reorder))
(defun l3-reorder (grbuf start scratch sfb sfb-start)
  (let ((out 0))
    (declare (type (integer 0 576) out))
    (loop :with src :of-type (integer 0 1152) := start
          :for band :of-type (integer 0 40) :from sfb-start :by 3
          :for len :of-type u8 := (aref sfb band) :while (plusp len) :do
            (loop :repeat len :do
              (setf (aref scratch out) (aref grbuf src)
                    (aref scratch (+ out 1)) (aref grbuf (+ src len))
                    (aref scratch (+ out 2)) (aref grbuf (+ src (* 2 len))))
              (incf out 3) (incf src))
            (incf src (* 2 len)))
    (replace grbuf scratch :start1 start :end2 out))
  nil)

(define-constant +aa+
  (make-array 16 :element-type 'single-float :initial-contents
    '(0.85749293f0 0.88174200f0 0.94962865f0 0.98331459f0 0.99551782f0 0.99916056f0 0.99989920f0
      0.99999316f0 0.51449576f0 0.47173197f0 0.31337745f0 0.18191320f0 0.09457419f0 0.04096558f0
      0.01419856f0 0.00369997f0))
  :test #'equalp)
(declaim (type floats +aa+))

;; minimp3.h:1037 L3_antialias
(declaim (ftype (function (floats (member 0 576) (integer -1 31)) (values null &optional)) l3-antialias))
(defun l3-antialias (grbuf start nbands)
  (loop :repeat nbands :for p :of-type (integer 0 1152) :from (+ start 18) :by 18 :do
    (loop :for i :of-type (integer 0 8) :below 8
          :for a :of-type single-float := (aref +aa+ i)
          :for b :of-type single-float := (aref +aa+ (+ i 8))
          :for u :of-type single-float := (aref grbuf (+ p i))
          :for d :of-type single-float := (aref grbuf (- p i 1)) :do
            (setf (aref grbuf (+ p i)) (- (* u a) (* d b))
                  (aref grbuf (- p i 1)) (+ (* u b) (* d a)))))
  nil)

;; minimp3.h:1072 L3_dct3_9
(declaim (inline l3-dct3-9))
(declaim (ftype (function (floats) (values null &optional)) l3-dct3-9))
(defun l3-dct3-9 (y)
  (let* ((s0 (aref y 0)) (s2 (aref y 2)) (s4 (aref y 4)) (s6 (aref y 6)) (s8 (aref y 8))
         (t0 (+ s0 (* s6 0.5f0))) (t4 (* (+ s4 s2) 0.93969262f0)) (t2 (* (+ s8 s2) 0.76604444f0))
         (s1 (aref y 1)) (s3 (* (aref y 3) 0.86602540f0)) (s5 (aref y 5)) (s7 (aref y 7)))
    (declare (type single-float s0 s1 s2 s3 s4 s5 s6 s7 s8 t0 t2 t4))
    (decf s0 s6)
    (setf s6 (* (- s4 s8) 0.17364818f0))
    (incf s4 (- s8 s2))
    (setf s2 (- s0 (* s4 0.5f0)) (aref y 4) (+ s4 s0)
          s8 (+ (- t0 t2) s6) s0 (+ (- t0 t4) t2) s4 (- (+ t0 t4) s6)
          t0 (* (+ s5 s1) 0.98480775f0) t4 (* (- s5 s7) 0.34202014f0)
          t2 (* (+ s1 s7) 0.64278761f0) s1 (* (- s1 s5 s7) 0.86602540f0)
          s5 (- t0 s3 t2) s7 (- t4 s3 t0) s3 (- (+ t4 s3) t2)
          (aref y 0) (- s4 s7) (aref y 1) (+ s2 s1) (aref y 2) (- s0 s3)
          (aref y 3) (+ s8 s5) (aref y 5) (- s8 s5) (aref y 6) (+ s0 s3)
          (aref y 7) (- s2 s1) (aref y 8) (+ s4 s7)))
  nil)

(define-constant +twid9+
  (make-array 18 :element-type 'single-float :initial-contents
    '(0.73727734f0 0.79335334f0 0.84339145f0 0.88701083f0 0.92387953f0 0.95371695f0 0.97629601f0
      0.99144486f0 0.99904822f0 0.67559021f0 0.60876143f0 0.53729961f0 0.46174861f0 0.38268343f0
      0.30070580f0 0.21643961f0 0.13052619f0 0.04361938f0))
  :test #'equalp)
(declaim (type floats +twid9+))

;; minimp3.h:1112 L3_imdct36
(declaim (ftype (function (floats (integer 0 1152) floats (integer 0 576) floats (integer 0 32))
                         (values null &optional)) l3-imdct36))
(defun l3-imdct36 (grbuf gstart overlap ostart window nbands)
  (let ((co (float-array 9)) (si (float-array 9)))
    (declare (type floats co si) (dynamic-extent co si))
    (loop :repeat nbands
          :for g :of-type (integer 0 1152) :from gstart :by 18
          :for o :of-type (integer 0 576) :from ostart :by 9 :do
            (setf (aref co 0) (- (aref grbuf g)) (aref si 0) (aref grbuf (+ g 17)))
            (loop :for i :of-type (integer 0 4) :below 4
                  :for p :of-type fixnum := (+ g (* 4 i))
                  :for a :of-type single-float := (aref grbuf (+ p 1))
                  :for b :of-type single-float := (aref grbuf (+ p 2))
                  :for c :of-type single-float := (aref grbuf (+ p 3))
                  :for d :of-type single-float := (aref grbuf (+ p 4)) :do
                    (setf (aref si (- 8 (* 2 i))) (- a b) (aref co (+ 1 (* 2 i))) (+ a b)
                          (aref si (- 7 (* 2 i))) (- d c) (aref co (+ 2 (* 2 i))) (- (+ c d))))
            (l3-dct3-9 co) (l3-dct3-9 si)
            (loop :for i :of-type (integer 0 9) :below 9
                  :for ovl :of-type single-float := (aref overlap (+ o i))
                  :for vc :of-type single-float := (aref co i)
                  :for vs :of-type single-float := (if (oddp i) (- (aref si i)) (aref si i))
                  :for r0 :of-type single-float := (aref +twid9+ i)
                  :for r1 :of-type single-float := (aref +twid9+ (+ 9 i))
                  :for w0 :of-type single-float := (aref window i)
                  :for w1 :of-type single-float := (aref window (+ 9 i))
                  :for sum :of-type single-float := (+ (* vc r1) (* vs r0)) :do
                    (setf (aref overlap (+ o i)) (- (* vc r0) (* vs r1))
                          (aref grbuf (+ g i)) (- (* ovl w0) (* sum w1))
                          (aref grbuf (- (+ g 17) i)) (+ (* ovl w1) (* sum w0))))))
  nil)

;; minimp3.h:1169 L3_idct3
(declaim (inline l3-idct3))
(declaim (ftype (function (single-float single-float single-float floats) (values null &optional)) l3-idct3))
(defun l3-idct3 (x0 x1 x2 dst)
  (let ((m1 (* x1 0.86602540f0)) (a1 (- x0 (* x2 0.5f0))))
    (declare (type single-float m1 a1))
    (setf (aref dst 1) (+ x0 x2) (aref dst 0) (+ a1 m1) (aref dst 2) (- a1 m1)))
  nil)

(define-constant +twid3+
  (make-array 6 :element-type 'single-float :initial-contents
    '(0.79335334f0 0.92387953f0 0.99144486f0 0.60876143f0 0.38268343f0 0.13052619f0))
  :test #'equalp)
(declaim (type floats +twid3+))

;; minimp3.h:1178 L3_imdct12
(declaim (ftype (function (floats (integer 0 2) floats (integer 0 1152) floats (integer 0 576))
                         (values null &optional)) l3-imdct12))
(defun l3-imdct12 (x p dst d overlap o)
  (let ((co (float-array 3)) (si (float-array 3)))
    (declare (type floats co si) (dynamic-extent co si))
    (l3-idct3 (- (aref x p)) (+ (aref x (+ p 6)) (aref x (+ p 3))) (+ (aref x (+ p 12)) (aref x (+ p 9))) co)
    (l3-idct3 (aref x (+ p 15)) (- (aref x (+ p 12)) (aref x (+ p 9))) (- (aref x (+ p 6)) (aref x (+ p 3))) si)
    (setf (aref si 1) (- (aref si 1)))
    (loop :for i :of-type (integer 0 3) :below 3
          :for ovl :of-type single-float := (aref overlap (+ o i))
          :for r0 :of-type single-float := (aref +twid3+ i)
          :for r1 :of-type single-float := (aref +twid3+ (+ 3 i))
          :for w0 :of-type single-float := (aref +twid3+ (- 2 i))
          :for w1 :of-type single-float := (aref +twid3+ (- 5 i))
          :for sum :of-type single-float := (+ (* (aref co i) r1) (* (aref si i) r0)) :do
            (setf (aref overlap (+ o i)) (- (* (aref co i) r0) (* (aref si i) r1))
                  (aref dst (+ d i)) (- (* ovl w0) (* sum w1))
                  (aref dst (- (+ d 5) i)) (+ (* ovl w1) (* sum w0)))))
  nil)

;; minimp3.h:1198 L3_imdct_short
(declaim (ftype (function (floats (integer 0 1152) floats (integer 0 576) (integer 0 32))
                         (values null &optional)) l3-imdct-short))
(defun l3-imdct-short (grbuf gstart overlap ostart nbands)
  (let ((tmp (float-array 18)))
    (declare (type floats tmp) (dynamic-extent tmp))
    (loop :repeat nbands
          :for g :of-type (integer 0 1152) :from gstart :by 18
          :for o :of-type (integer 0 576) :from ostart :by 9 :do
            (replace tmp grbuf :start2 g :end2 (+ g 18))
            (replace grbuf overlap :start1 g :start2 o :end2 (+ o 6))
            (l3-imdct12 tmp 0 grbuf (+ g 6) overlap (+ o 6))
            (l3-imdct12 tmp 1 grbuf (+ g 12) overlap (+ o 6))
            (l3-imdct12 tmp 2 overlap o overlap (+ o 6))))
  nil)

;; minimp3.h:1211 L3_change_sign
(declaim (ftype (function (floats (member 0 576)) (values null &optional)) l3-change-sign))
(defun l3-change-sign (grbuf start)
  (loop :for band :of-type (integer 1 33) :from 1 :below 32 :by 2
        :for p :of-type (integer 18 1134) := (+ start (* 18 band)) :do
          (loop :for k :of-type (integer 1 19) :from 1 :below 18 :by 2
                :for i :of-type (integer 19 1151) := (+ p k) :do
                  (setf (aref grbuf i) (- (aref grbuf i)))))
  nil)

(define-constant +mdct-window+
  (vector
    (make-array 18 :element-type 'single-float :initial-contents
      '(0.99904822f0 0.99144486f0 0.97629601f0 0.95371695f0 0.92387953f0 0.88701083f0 0.84339145f0
        0.79335334f0 0.73727734f0 0.04361938f0 0.13052619f0 0.21643961f0 0.30070580f0 0.38268343f0
        0.46174861f0 0.53729961f0 0.60876143f0 0.67559021f0))
    (make-array 18 :element-type 'single-float :initial-contents
      '(1f0 1f0 1f0 1f0 1f0 1f0 0.99144486f0 0.92387953f0 0.79335334f0 0f0 0f0 0f0 0f0 0f0 0f0
        0.13052619f0 0.38268343f0 0.60876143f0)))
  :test #'equalp)
(declaim (type simple-vector +mdct-window+))

;; minimp3.h:1219 L3_imdct_gr
(declaim (ftype (function (floats (member 0 576) floats (member 0 288) u8 (member 0 2 4))
                         (values null &optional)) l3-imdct-gr))
(defun l3-imdct-gr (grbuf g overlap o block-type n-long-bands)
  (let ((gstart (+ g (* 18 n-long-bands))) (ostart (+ o (* 9 n-long-bands)))
        (bands (- 32 n-long-bands)))
    (declare (type (integer 0 1152) gstart) (type (integer 0 576) ostart) (type (integer 0 32) bands))
    (when (plusp n-long-bands)
      (l3-imdct36 grbuf g overlap o (aref +mdct-window+ 0) n-long-bands))
    (if (= block-type 2)
        (l3-imdct-short grbuf gstart overlap ostart bands)
        (l3-imdct36 grbuf gstart overlap ostart (aref +mdct-window+ (if (= block-type 3) 1 0)) bands))))

;; minimp3.h:1237 L3_save_reservoir
(declaim (ftype (function (mp3dec mp3dec-scratch) (values null &optional)) l3-save-reservoir))
(defun l3-save-reservoir (h s)
  (let* ((bs (mp3dec-scratch-bs s)) (end (ash (bs-limit bs) -3))
         (pos (max (ash (+ (bs-pos bs) 7) -3) (- end +max-bitreservoir-bytes+)))
         (remains (- end pos)))
    (declare (type bs bs) (type i32 end pos remains))
    (when (plusp remains) (replace (mp3dec-reserv-buf h) (mp3dec-scratch-maindata s) :start2 pos :end2 end))
    (setf (mp3dec-reserv h) remains))
  nil)

;; minimp3.h:1253 L3_restore_reservoir
(declaim (ftype (function (mp3dec bs mp3dec-scratch (integer 0 511)) (values boolean &optional)) l3-restore-reservoir))
(defun l3-restore-reservoir (h bs s main-data-begin)
  (let* ((frame-bytes (ash (- (bs-limit bs) (bs-pos bs)) -3))
         (reserv (mp3dec-reserv h)) (have (min reserv main-data-begin))
         (data (mp3dec-scratch-maindata s)) (p (+ (bs-start bs) (ash (bs-pos bs) -3)))
         (end (+ have frame-bytes)))
    (declare (type (integer 0 2304) frame-bytes) (type (integer 0 511) reserv have)
             (type octets data) (type size-t p) (type (integer 0 2815) end))
    (replace data (mp3dec-reserv-buf h) :start2 (- reserv have) :end2 reserv)
    (replace data (bs-buf bs) :start1 have :start2 p :end2 (+ p frame-bytes))
    (fill data 0 :start end :end (+ end 4))
    (bs-init (mp3dec-scratch-bs s) data 0 end)
    (>= reserv main-data-begin)))

;; minimp3.h:1263 L3_decode
(declaim (ftype (function (mp3dec mp3dec-scratch (integer 0 2) (member 1 2)) (values null &optional)) l3-decode))
(defun l3-decode (h s first nch)
  (let ((bs (mp3dec-scratch-bs s)) (grbuf (mp3dec-scratch-grbuf s))
        (granules (mp3dec-scratch-gr-info s)) (ist (mp3dec-scratch-ist-pos s))
        (hdr (mp3dec-header h)) (scf (mp3dec-scratch-scf s)))
    (declare (type bs bs) (type floats grbuf scf) (type simple-vector granules) (type octets ist hdr))
    (loop :for ch :of-type (integer 0 2) :below nch
          :for gr :of-type (or null l3-gr-info) := (aref granules (+ first ch))
          :for limit :of-type i32 := (+ (bs-pos bs) (l3-gr-info-part-23-length gr)) :do
            (l3-decode-scalefactors hdr ist bs gr scf ch)
            (l3-huffman grbuf (if (zerop ch) 0 576) bs gr scf limit))
    (cond ((hdr-i-stereo-p hdr 0)
           (l3-intensity-stereo grbuf ist (aref granules first) (aref granules (1+ first)) hdr))
          ((hdr-ms-stereo-p hdr 0) (l3-midside-stereo grbuf 0 576)))
    (loop :for ch :of-type (integer 0 2) :below nch
          :for gr :of-type (or null l3-gr-info) := (aref granules (+ first ch))
          :for offset :of-type (member 0 576) := (if (zerop ch) 0 576)
          :for mixed :of-type (member 0 2 4) := (if (zerop (l3-gr-info-mixed-block-flag gr)) 0
                                                    (if (= 2 (hdr-my-sample-rate hdr 0)) 4 2))
          :for short-p :of-type boolean := (plusp (l3-gr-info-n-short-sfb gr)) :do
            (when short-p
              (l3-reorder grbuf (+ offset (* mixed 18)) (mp3dec-scratch-syn s)
                          (l3-gr-info-sfbtab gr) (l3-gr-info-n-long-sfb gr)))
            (l3-antialias grbuf offset (if short-p (1- mixed) 31))
            (l3-imdct-gr grbuf offset (mp3dec-mdct-overlap h) (if (zerop ch) 0 288) (l3-gr-info-block-type gr) mixed)
            (l3-change-sign grbuf offset)))
  nil)

(define-constant +sec+
  (make-array 24 :element-type 'single-float :initial-contents
    '(10.19000816f0 0.50060302f0 0.50241929f0 3.40760851f0 0.50547093f0 0.52249861f0 2.05778098f0
      0.51544732f0 0.56694406f0 1.48416460f0 0.53104258f0 0.64682180f0 1.16943991f0 0.55310392f0
      0.78815460f0 0.97256821f0 0.58293498f0 1.06067765f0 0.83934963f0 0.62250412f0 1.72244716f0
      0.74453628f0 0.67480832f0 5.10114861f0))
  :test #'equalp)
(declaim (type floats +sec+))

;; minimp3.h:1299 mp3d_DCT_II
(declaim (ftype (function (floats (member 0 576) (member 12 18)) (values null &optional)) mp3d-dct-ii))
(defun mp3d-dct-ii (grbuf start n)
  (let ((work (float-array 32)))
    (declare (type floats work) (dynamic-extent work))
    (loop :for y :of-type (integer 0 594) :from start :below (+ start n) :do
      (loop :for i :of-type (integer 0 8) :below 8
            :for p :of-type (integer 0 24) :from 0 :by 3
            :for x0 :of-type single-float := (aref grbuf (+ y (* i 18)))
            :for x1 :of-type single-float := (aref grbuf (+ y (* (- 15 i) 18)))
            :for x2 :of-type single-float := (aref grbuf (+ y (* (+ 16 i) 18)))
            :for x3 :of-type single-float := (aref grbuf (+ y (* (- 31 i) 18)))
            :for t0 :of-type single-float := (+ x0 x3)
            :for t1 :of-type single-float := (+ x1 x2)
            :for t2 :of-type single-float := (* (- x1 x2) (aref +sec+ p))
            :for t3 :of-type single-float := (* (- x0 x3) (aref +sec+ (+ p 1)))
            :for scale :of-type single-float := (aref +sec+ (+ p 2)) :do
              (setf (aref work i) (+ t0 t1) (aref work (+ i 8)) (* (- t0 t1) scale)
                    (aref work (+ i 16)) (+ t3 t2) (aref work (+ i 24)) (* (- t3 t2) scale)))
      (loop :for p :of-type (integer 0 32) :from 0 :below 32 :by 8 :do
        (let* ((x0 (aref work p)) (x1 (aref work (+ p 1))) (x2 (aref work (+ p 2))) (x3 (aref work (+ p 3)))
               (x4 (aref work (+ p 4))) (x5 (aref work (+ p 5))) (x6 (aref work (+ p 6))) (x7 (aref work (+ p 7)))
               (xt (- x0 x7)))
          (declare (type single-float x0 x1 x2 x3 x4 x5 x6 x7 xt))
          (incf x0 x7)
          (setf x7 (- x1 x6) x1 (+ x1 x6) x6 (- x2 x5) x2 (+ x2 x5)
                x5 (- x3 x4) x3 (+ x3 x4) x4 (- x0 x3) x0 (+ x0 x3)
                x3 (- x1 x2) x1 (+ x1 x2) (aref work p) (+ x0 x1) (aref work (+ p 4)) (* (- x0 x1) 0.70710677f0)
                x5 (+ x5 x6) x6 (* (+ x6 x7) 0.70710677f0) x7 (+ x7 xt) x3 (* (+ x3 x4) 0.70710677f0))
          (decf x5 (* x7 0.198912367f0))
          (incf x7 (* x5 0.382683432f0))
          (decf x5 (* x7 0.198912367f0))
          (setf x0 (- xt x6) xt (+ xt x6)
                (aref work (+ p 1)) (* (+ xt x7) 0.50979561f0)
                (aref work (+ p 2)) (* (+ x4 x3) 0.54119611f0)
                (aref work (+ p 3)) (* (- x0 x5) 0.60134488f0)
                (aref work (+ p 5)) (* (+ x0 x5) 0.89997619f0)
                (aref work (+ p 6)) (* (- x4 x3) 1.30656302f0)
                (aref work (+ p 7)) (* (- xt x7) 2.56291556f0))))
      (loop :for i :of-type (integer 0 7) :below 7
            :for p :of-type (integer 0 1152) :from y :by 72 :do
              (setf (aref grbuf p) (aref work i)
                    (aref grbuf (+ p 18)) (+ (aref work (+ 16 i)) (aref work (+ 24 i)) (aref work (+ 25 i)))
                    (aref grbuf (+ p 36)) (+ (aref work (+ 8 i)) (aref work (+ 9 i)))
                    (aref grbuf (+ p 54)) (+ (aref work (+ 17 i)) (aref work (+ 24 i)) (aref work (+ 25 i)))))
      (let ((p (+ y 504)))
        (declare (type (integer 504 1098) p))
        (setf (aref grbuf p) (aref work 7)
              (aref grbuf (+ p 18)) (+ (aref work 23) (aref work 31))
              (aref grbuf (+ p 36)) (aref work 15)
              (aref grbuf (+ p 54)) (aref work 31)))))
  nil)

;; minimp3.h:1455 mp3d_scale_pcm
(declaim (inline mp3d-scale-pcm))
(declaim (ftype (function (single-float) (values i16 &optional)) mp3d-scale-pcm))
(defun mp3d-scale-pcm (sample)
  (cond ((>= sample 32766.5f0) 32767)
        ((<= sample -32767.5f0) -32768)
        (t (let ((s (truncate (+ sample 0.5f0))))
             (declare (type (integer -32767 32767) s))
             (if (minusp s) (1- s) s)))))

;; minimp3.h:1471 mp3d_scale_pcm, MINIMP3_FLOAT_OUTPUT branch.
;; Lisp helper: store-pcm
;; minimp3.h:1471 mp3d_scale_pcm (float-output branch; stores either PCM format)
(declaim (inline store-pcm))
(declaim (ftype (function (pcm size-t single-float) (values null &optional)) store-pcm))
(defun store-pcm (pcm index sample)
  (etypecase pcm
     (shorts (setf (aref pcm index) (mp3d-scale-pcm sample)))
     (floats (setf (aref pcm index) (* sample #.(/ 1f0 32768f0)))))
  nil)

;; minimp3.h:1477 mp3d_synth_pair
(declaim (ftype (function (pcm size-t (member 1 2) floats (integer 0 2112)) (values null &optional)) mp3d-synth-pair))
(defun mp3d-synth-pair (pcm dst nch lins z)
  (flet ((sample (n &optional (offset 0))
           (declare (type (integer 0 14) n) (type (member 0 2) offset))
           (aref lins (+ z (* n 64) offset))))
    (declare (inline sample))
    (let ((a (+ (* (- (sample 14) (sample 0)) 29f0)
                (* (+ (sample 1) (sample 13)) 213f0)
                (* (- (sample 12) (sample 2)) 459f0)
                (* (+ (sample 3) (sample 11)) 2037f0)
                (* (- (sample 10) (sample 4)) 5153f0)
                (* (+ (sample 5) (sample 9)) 6574f0)
                (* (- (sample 8) (sample 6)) 37489f0)
                (* (sample 7) 75038f0)))
          (b (+ (* (sample 14 2) 104f0) (* (sample 12 2) 1567f0)
                (* (sample 10 2) 9727f0) (* (sample 8 2) 64019f0)
                (* (sample 6 2) -9975f0) (* (sample 4 2) -45f0)
                (* (sample 2 2) 146f0) (* (sample 0 2) -5f0))))
      (declare (type single-float a b))
      (store-pcm pcm dst a)
      (store-pcm pcm (+ dst (* 16 nch)) b)))
  nil)

(define-constant +win+
  (make-array 240 :element-type 'single-float :initial-contents
    '(-1f0 26f0 -31f0 208f0 218f0 401f0 -519f0 2063f0 2000f0 4788f0 -5517f0 7134f0 5959f0 35640f0
      -39336f0 74992f0 -1f0 24f0 -35f0 202f0 222f0 347f0 -581f0 2080f0 1952f0 4425f0 -5879f0 7640f0
      5288f0 33791f0 -41176f0 74856f0 -1f0 21f0 -38f0 196f0 225f0 294f0 -645f0 2087f0 1893f0 4063f0
      -6237f0 8092f0 4561f0 31947f0 -43006f0 74630f0 -1f0 19f0 -41f0 190f0 227f0 244f0 -711f0 2085f0
      1822f0 3705f0 -6589f0 8492f0 3776f0 30112f0 -44821f0 74313f0 -1f0 17f0 -45f0 183f0 228f0 197f0
      -779f0 2075f0 1739f0 3351f0 -6935f0 8840f0 2935f0 28289f0 -46617f0 73908f0 -1f0 16f0 -49f0
      176f0 228f0 153f0 -848f0 2057f0 1644f0 3004f0 -7271f0 9139f0 2037f0 26482f0 -48390f0 73415f0
      -2f0 14f0 -53f0 169f0 227f0 111f0 -919f0 2032f0 1535f0 2663f0 -7597f0 9389f0 1082f0 24694f0
      -50137f0 72835f0 -2f0 13f0 -58f0 161f0 224f0 72f0 -991f0 2001f0 1414f0 2330f0 -7910f0 9592f0
      70f0 22929f0 -51853f0 72169f0 -2f0 11f0 -63f0 154f0 221f0 36f0 -1064f0 1962f0 1280f0 2006f0
      -8209f0 9750f0 -998f0 21189f0 -53534f0 71420f0 -2f0 10f0 -68f0 147f0 215f0 2f0 -1137f0 1919f0
      1131f0 1692f0 -8491f0 9863f0 -2122f0 19478f0 -55178f0 70590f0 -3f0 9f0 -73f0 139f0 208f0 -29f0
      -1210f0 1870f0 970f0 1388f0 -8755f0 9935f0 -3300f0 17799f0 -56778f0 69679f0 -3f0 8f0 -79f0
      132f0 200f0 -57f0 -1283f0 1817f0 794f0 1095f0 -8998f0 9966f0 -4533f0 16155f0 -58333f0 68692f0
      -4f0 7f0 -85f0 125f0 189f0 -83f0 -1356f0 1759f0 605f0 814f0 -9219f0 9959f0 -5818f0 14548f0
      -59838f0 67629f0 -4f0 7f0 -91f0 117f0 177f0 -106f0 -1428f0 1698f0 402f0 545f0 -9416f0 9916f0
      -7154f0 12980f0 -61289f0 66494f0 -5f0 6f0 -97f0 111f0 163f0 -127f0 -1498f0 1634f0 185f0 288f0
      -9585f0 9838f0 -8540f0 11455f0 -62684f0 65290f0))
  :test #'equalp)
(declaim (type floats +win+))

;; minimp3.h:1502 mp3d_synth
(declaim (ftype (function (floats (integer 0 16) pcm size-t (member 1 2) floats (integer 0 1024))
                         (values null &optional)) mp3d-synth))
(defun mp3d-synth (grbuf x pcm dst nch lins base)
  (let ((r (+ x (* 576 (1- nch)))) (z (+ base 960)))
    (declare (type (integer 0 592) r) (type (integer 960 1984) z))
    (setf (aref lins (+ z 60)) (aref grbuf (+ x 288)) (aref lins (+ z 61)) (aref grbuf (+ r 288))
          (aref lins (+ z 62)) (aref grbuf x) (aref lins (+ z 63)) (aref grbuf r)
          (aref lins (+ z 124)) (aref grbuf (+ x 289)) (aref lins (+ z 125)) (aref grbuf (+ r 289))
          (aref lins (+ z 126)) (aref grbuf (1+ x)) (aref lins (+ z 127)) (aref grbuf (1+ r)))
    (when (= nch 2)
      (mp3d-synth-pair pcm (1+ dst) 2 lins (+ base 61))
      (mp3d-synth-pair pcm (+ dst 65) 2 lins (+ base 125)))
    (mp3d-synth-pair pcm dst nch lins (+ base 60))
    (mp3d-synth-pair pcm (+ dst (* 32 nch)) nch lins (+ base 124))
    (loop :for i :of-type (integer -1 14) :downfrom 14 :to 0
          :for w :of-type (integer 0 240) :from 0 :by 16
          :for p :of-type (integer 960 2040) := (+ z (* 4 i))
          :for hi :of-type (integer 0 558) := (* 18 (- 31 i))
          :for lo :of-type (integer 0 270) := (* 18 (+ 1 i)) :do
            (setf (aref lins p) (aref grbuf (+ x hi)) (aref lins (+ p 1)) (aref grbuf (+ r hi))
                  (aref lins (+ p 2)) (aref grbuf (+ x hi 1)) (aref lins (+ p 3)) (aref grbuf (+ r hi 1))
                  (aref lins (+ p 64)) (aref grbuf (+ x lo 1)) (aref lins (+ p 65)) (aref grbuf (+ r lo 1))
                  (aref lins (- p 62)) (aref grbuf (+ x lo)) (aref lins (- p 61)) (aref grbuf (+ r lo)))
            (loop :for time :of-type (integer 0 2) :below 2 :do
              (loop :for ch :of-type (integer 0 2) :below nch
                    :for j :of-type (integer 0 3) := (+ (* 2 time) ch)
                    :for v :of-type (integer 960 2043) := (+ p j)
                    :do (let ((a 0f0) (b 0f0))
                          (declare (type single-float a b))
                          (loop :for k :of-type (integer 0 8) :below 8
                                :for wk :of-type (integer 0 239) := (+ w (* 2 k))
                                :for w0 :of-type single-float := (aref +win+ wk)
                                :for w1 :of-type single-float := (aref +win+ (1+ wk))
                                :for vz :of-type single-float := (aref lins (- v (* k 64)))
                                :for vy :of-type single-float := (aref lins (- v (* (- 15 k) 64)))
                                :for az :of-type single-float := (* vz w0)
                                :for ay :of-type single-float := (* vy w1) :do
                                  (incf b (+ (* vz w1) (* vy w0)))
                                  (incf a (if (oddp k) (- ay az) (- az ay))))
                          (let ((out (+ dst (* nch (* 32 time)) ch)))
                            (declare (type size-t out))
                            (store-pcm pcm (+ out (* (- 15 i) nch)) a)
                            (store-pcm pcm (+ out (* (+ 17 i) nch)) b)))))))
  nil)

;; minimp3.h:1655 mp3d_synth_granule
(declaim (ftype (function (floats floats (member 12 18) (member 1 2) pcm size-t floats)
                         (values null &optional)) mp3d-synth-granule))
(defun mp3d-synth-granule (qmf-state grbuf nbands nch pcm start lins)
  (mp3d-dct-ii grbuf 0 nbands)
  (when (= nch 2) (mp3d-dct-ii grbuf 576 nbands))
  (replace lins qmf-state)
  (let ((end (* 64 nbands)))
    (declare (type (member 768 1152) end))
    (fill lins 0f0 :start 960 :end (+ 960 end))
    (loop :for i :of-type (integer 0 18) :from 0 :below nbands :by 2 :do
      (mp3d-synth grbuf i pcm (+ start (* 32 nch i)) nch lins (* i 64)))
    (if (= nch 1)
        (loop :for i :of-type (integer 0 960) :from 0 :below 960 :by 2 :do
          (setf (aref qmf-state i) (aref lins (+ end i))))
        (replace qmf-state lins :start2 end :end2 (+ end 960))))
  nil)

;; minimp3.h:1684 hdr_is_null
(declaim (inline hdr-is-null hdr-is-id3v1 hdr-is-null-or-tag))
(declaim (ftype (function (octets size-t) (values boolean &optional)) hdr-is-null))
(defun hdr-is-null (hdr p)
  (zerop (logior (hdr-byte hdr p 0) (hdr-byte hdr p 1) (hdr-byte hdr p 2) (hdr-byte hdr p 3))))

;; minimp3.h:1689 hdr_is_id3v1
(declaim (ftype (function (octets size-t i32) (values boolean &optional)) hdr-is-id3v1))
(defun hdr-is-id3v1 (hdr p bytes-left)
  (and (= bytes-left 128) (= 84 (hdr-byte hdr p 0)) (= 65 (hdr-byte hdr p 1)) (= 71 (hdr-byte hdr p 2))))

;; minimp3.h:1696 hdr_is_null_or_tag
(declaim (ftype (function (octets size-t i32) (values boolean &optional)) hdr-is-null-or-tag))
(defun hdr-is-null-or-tag (hdr p bytes-left)
  (or (hdr-is-null hdr p) (hdr-is-id3v1 hdr p bytes-left)))

;; minimp3.h:1713 mp3d_match_frame
(declaim (ftype (function (octets size-t (integer 0 #x7fffffff) (integer 0 2304)) (values boolean &optional)) mp3d-match-frame))
(defun mp3d-match-frame (hdr p mp3-bytes frame-bytes)
  (loop :with i :of-type (integer 0 #x7fffffff) := 0
        :for nmatch :of-type (integer 0 10) :below +max-frame-sync-matches+
        :for current :of-type size-t := (+ p i) :do
          (incf i (+ (hdr-frame-bytes hdr current frame-bytes) (hdr-padding hdr current)))
          (when (or (> (+ i +hdr-size+) mp3-bytes) (hdr-is-null-or-tag hdr (+ p i) (- mp3-bytes i)))
            (return (plusp nmatch)))
          (unless (hdr-compare hdr p hdr (+ p i)) (return nil))
        :finally (return t)))

;; minimp3.h:1747 mp3d_find_frame
;; The two C out-parameters share the reusable metadata record.
(declaim (ftype (function (octets size-t (integer 0 #x7fffffff) mp3dec-frame-info)
                         (values (integer 0 #x7fffffff) &optional)) mp3d-find-frame))
(defun mp3d-find-frame (mp3 start mp3-bytes info)
  (setf (mp3dec-frame-info-free-format-bytes info) 0)
  (loop :for i :of-type (integer 0 #x7fffffff) :below (max 0 (- mp3-bytes +hdr-size+))
        :for p :of-type size-t :from start :when (hdr-valid mp3 p) :do
          (let* ((frame-bytes (hdr-frame-bytes mp3 p 0))
                 (padding (hdr-padding mp3 p)) (frame-and-padding (+ frame-bytes padding)))
            (declare (type (integer 0 2304) frame-bytes) (type (integer 0 2308) frame-and-padding)
                     (type (member 0 1 4) padding))
            (when (zerop frame-bytes)
              (loop :for k :of-type (integer 4 2304) :from +hdr-size+ :below +max-free-format-frame-size+
                    :while (< (+ i (* 2 k)) (- mp3-bytes +hdr-size+))
                    :for next :of-type size-t := (+ p k) :when (hdr-compare mp3 p mp3 next) :do
                      (let* ((fb (- k padding)) (nextfb (+ fb (hdr-padding mp3 next))))
                        (declare (type (integer 0 2304) fb) (type (integer 0 2308) nextfb))
                        (when (and (<= (+ i k nextfb +hdr-size+) mp3-bytes)
                                   (hdr-compare mp3 p mp3 (+ next nextfb)))
                          (setf frame-and-padding k frame-bytes fb (mp3dec-frame-info-free-format-bytes info) fb)
                          (when (plusp frame-bytes) (return))))))
            (when (or (and (plusp frame-bytes) (<= (+ i frame-and-padding) mp3-bytes)
                           (mp3d-match-frame mp3 p (- mp3-bytes i) frame-bytes))
                      (and (zerop i) (= frame-and-padding mp3-bytes)))
              (setf (mp3dec-frame-info-frame-bytes info) frame-and-padding)
              (return-from mp3d-find-frame i))
            (setf (mp3dec-frame-info-free-format-bytes info) 0)))
  (setf (mp3dec-frame-info-frame-bytes info) 0)
  mp3-bytes)

;; minimp3.h:1786 mp3dec_init
(declaim (ftype (function (mp3dec) (values null &optional)) mp3dec-init))
(defun mp3dec-init (dec)
  (setf (aref (mp3dec-header dec) 0) 0)
  nil)

;; minimp3.h:1802 mp3dec_decode_frame
(declaim (ftype (function (mp3dec octets (integer 0 #x7fffffff) (or null pcm) mp3dec-frame-info
                          &key (:start size-t) (:pcm-start size-t))
                         (values (member 0 384 576 1152) &optional)) mp3dec-decode-frame))
(defun mp3dec-decode-frame (dec mp3 mp3-bytes pcm info &key (start 0) (pcm-start 0))
  "Decode one frame to interleaved PCM (shorts or normalized single floats).
Return samples per channel. NIL PCM inspects the header without decoding."
  (assert (<= mp3-bytes (- (length mp3) start)))
  (let ((i 0) (frame-size 0) (header (mp3dec-header dec)))
    (declare (type (integer 0 #x7fffffff) i) (type (integer 0 2308) frame-size) (type octets header))
    (when (and (> mp3-bytes 4) (= (aref header 0) #xff) (hdr-compare header 0 mp3 start))
      (setf frame-size (+ (hdr-frame-bytes mp3 start (mp3dec-free-format-bytes dec)) (hdr-padding mp3 start)))
      (unless (or (= frame-size mp3-bytes)
                  (and (<= (+ frame-size +hdr-size+) mp3-bytes) (hdr-compare mp3 start mp3 (+ start frame-size))))
        (setf frame-size 0)))
    (when (zerop frame-size)
      (fill (mp3dec-mdct-overlap dec) 0f0) (fill (mp3dec-qmf-state dec) 0f0)
      (fill header 0)
      (setf (mp3dec-reserv dec) 0
            i (mp3d-find-frame mp3 start mp3-bytes info) frame-size (mp3dec-frame-info-frame-bytes info)
            (mp3dec-free-format-bytes dec) (mp3dec-frame-info-free-format-bytes info))
      (when (or (zerop frame-size) (> (+ i frame-size) mp3-bytes))
        (setf (mp3dec-frame-info-frame-bytes info) i)
        (return-from mp3dec-decode-frame 0)))
    (let* ((p (+ start i)) (samples (hdr-frame-samples mp3 p)))
      (declare (type size-t p) (type (member 384 576 1152) samples))
      (replace header mp3 :start2 p :end2 (+ p +hdr-size+))
      (hdr-fill-info info mp3 p (+ i frame-size) i)
      (unless pcm (return-from mp3dec-decode-frame samples))
      (let* ((s (mp3dec-scratch dec)) (bs (make-bs))
             (grbuf (mp3dec-scratch-grbuf s)) (syn (mp3dec-scratch-syn s))
             (qmf (mp3dec-qmf-state dec)) (nch (mp3dec-frame-info-channels info)))
        (declare (type mp3dec-scratch s) (type bs bs) (type floats grbuf syn qmf)
                 (type (member 1 2) nch) (dynamic-extent bs))
        (assert (<= (* samples nch) (- (length pcm) pcm-start)))
        (bs-init bs mp3 (+ p +hdr-size+) (- frame-size +hdr-size+))
        (when (hdr-crc-p mp3 p) (get-bits bs 16))
        (if (= 3 (mp3dec-frame-info-layer info))
            (let ((main-data-begin (l3-read-side-info bs (mp3dec-scratch-gr-info s) mp3 p)))
              (declare (type (integer -1 511) main-data-begin))
              (when (or (minusp main-data-begin) (> (bs-pos bs) (bs-limit bs)))
                (mp3dec-init dec) (return-from mp3dec-decode-frame 0))
              (let ((success (l3-restore-reservoir dec bs s main-data-begin)))
                (declare (type boolean success))
                (when success
                  (fill (mp3dec-scratch-ist-pos s) 0)
                  (loop :for g :of-type (integer 0 2) :below (if (hdr-mpeg1-p mp3 p) 2 1)
                        :for out :of-type size-t :from pcm-start :by (* 576 nch) :do
                          (fill grbuf 0f0)
                          (l3-decode dec s (* g nch) nch)
                          (mp3d-synth-granule qmf grbuf 18 nch pcm out syn)))
                (l3-save-reservoir dec s)
                (if success samples 0)))
            (let ((sci (mp3dec-scratch-scale-info s))
                  (group (logior (mp3dec-frame-info-layer info) 1)))
              (declare (type l12-scale-info sci) (type (member 1 3) group))
              (l12-read-scale-info mp3 p bs sci)
              (fill grbuf 0f0)
              (loop :with offset :of-type (integer 0 12) := 0
                    :with out :of-type size-t := pcm-start
                    :for g :of-type (integer 0 3) :below 3 :do
                      (when (= 12 (incf offset (l12-dequantize-granule grbuf offset bs sci group)))
                        (setf offset 0)
                        (l12-apply-scf-384 sci g grbuf)
                        (mp3d-synth-granule qmf grbuf 12 nch pcm out syn)
                        (fill grbuf 0f0)
                        (incf out (* 384 nch)))
                      (when (> (bs-pos bs) (bs-limit bs))
                        (mp3dec-init dec) (return-from mp3dec-decode-frame 0)))
              samples))))))

;; minimp3.h:1899 mp3dec_f32_to_s16
(declaim (ftype (function (floats shorts (integer 0 #x7fffffff)) (values null &optional)) mp3dec-f32-to-s16))
(defun mp3dec-f32-to-s16 (in out num-samples)
  (loop :for i :of-type (integer 0 #x7fffffff) :below num-samples :do
    (setf (aref out i) (mp3d-scale-pcm (* (aref in i) 32768f0))))
  nil)

;;;; Extended API (minimp3_ex.h).

(defconstant +mp3d-seek-to-byte+ 0)
(defconstant +mp3d-seek-to-sample+ 1)
(defconstant +mp3d-do-not-scan+ 2)
(defconstant +mp3d-e-param+ -1)
(defconstant +mp3d-e-memory+ -2)
(defconstant +mp3d-e-ioerror+ -3)
(defconstant +mp3d-e-user+ -4)
(defconstant +mp3d-e-decode+ -5)
(defconstant +minimp3-buf-size+ 16384)
(defconstant +minimp3-io-size+ 131072)
(defconstant +int-max+ #x7fffffff)

(defstruct mp3dec-file-info
  (buffer +empty-shorts+ :type shorts)
  (samples 0 :type size-t)
  (channels 0 :type i32)
  (hz 0 :type i32)
  (layer 0 :type i32)
  (avg-bitrate-kbps 0 :type i32))

(defstruct mp3dec-map-info
  (buffer +empty-octets+ :type octets)
  (size 0 :type size-t))

(defstruct mp3dec-frame
  (sample 0 :type u64)
  (offset 0 :type u64))

(defstruct mp3dec-index
  (frames #() :type simple-vector)
  (num-frames 0 :type size-t))

(defstruct mp3dec-io
  ;; READ fills [start,end) and returns the count. SEEK returns 0 on success.
  (read (error "A READ callback is required.") :type function)
  (seek (error "A SEEK callback is required.") :type function))

(defstruct mp3dec-ex
  (mp3d (make-mp3dec) :type mp3dec)
  (file (make-mp3dec-map-info) :type mp3dec-map-info)
  (io nil :type (or null mp3dec-io))
  (index (make-mp3dec-index) :type mp3dec-index)
  (offset 0 :type u64)
  (samples 0 :type u64)
  (detected-samples 0 :type u64)
  (cur-sample 0 :type u64)
  (start-offset 0 :type u64)
  (end-offset 0 :type u64)
  (info (make-mp3dec-frame-info) :type mp3dec-frame-info)
  (frame-info (make-mp3dec-frame-info) :type mp3dec-frame-info)
  (buffer (short-array +minimp3-max-samples-per-frame+) :type shorts)
  (input-consumed 0 :type size-t)
  (input-filled 0 :type size-t)
  (flags 0 :type i32)
  (vbr-tag-found nil :type boolean)
  (indexes-built nil :type boolean)
  (free-format-bytes 0 :type i32)
  (buffer-samples 0 :type i32)
  (buffer-consumed 0 :type i32)
  (to-skip 0 :type i32)
  (start-delay 0 :type i32)
  (last-error 0 :type i32))

(defstruct vbr-tag
  (frames 0 :type u32)
  (delay 0 :type i32)
  (padding 0 :type i32))

;; Lisp helper: io-seek-ok-p
(declaim (ftype (function (mp3dec-io u64) (values boolean &optional)) io-seek-ok-p)
         (inline io-seek-ok-p))
(defun io-seek-ok-p (io position)
  (zerop (the i32 (funcall (mp3dec-io-seek io) position))))

;; Lisp helper: octets-match-p
(declaim (ftype (function (octets size-t simple-string) (values boolean &optional)) octets-match-p))
(defun octets-match-p (buf start text)
  (loop :for i :of-type size-t :below (length text)
        :always (= (aref buf (+ start i)) (char-code (schar text i)))))

;; Lisp helper: big-endian-u32
(declaim (inline big-endian-u32))
(declaim (ftype (function (octets size-t) (values u32 &optional)) big-endian-u32))
(defun big-endian-u32 (buf start)
  (logior (ash (hdr-byte buf start 0) 24) (ash (hdr-byte buf start 1) 16)
          (ash (hdr-byte buf start 2) 8) (hdr-byte buf start 3)))

;; Lisp helper: input-valid-p
(declaim (inline input-valid-p))
(declaim (ftype (function ((or null octets) size-t) (values boolean &optional)) input-valid-p))
(defun input-valid-p (buf size)
  (and buf (<= size (length buf))))

;; Lisp helper: clear-frame-info
(declaim (inline clear-frame-info))
(declaim (ftype (function (mp3dec-frame-info) (values null &optional)) clear-frame-info))
(defun clear-frame-info (info)
  (setf (mp3dec-frame-info-frame-bytes info) 0 (mp3dec-frame-info-frame-offset info) 0
         (mp3dec-frame-info-free-format-bytes info) 0
         (mp3dec-frame-info-channels info) 0 (mp3dec-frame-info-hz info) 0
         (mp3dec-frame-info-layer info) 0 (mp3dec-frame-info-bitrate-kbps info) 0)
  nil)

;; C updates a pointer and a size. Use an absolute start and end instead.
;; minimp3_ex.h:151 mp3dec_skip_id3v1
(declaim (ftype (function (octets size-t size-t) (values size-t &optional)) mp3dec-skip-id3v1))
(defun mp3dec-skip-id3v1 (buf start end)
  (when (and (>= (- end start) 128) (octets-match-p buf (- end 128) "TAG"))
    (decf end 128)
    (when (and (>= (- end start) 227) (octets-match-p buf (- end 227) "TAG+"))
      (decf end 227)))
  (when (and (> (- end start) 32) (octets-match-p buf (- end 32) "APETAGEX"))
    (decf end 32)
    (let* ((p (+ end 12))
           (size (logior (hdr-byte buf p 0) (ash (hdr-byte buf p 1) 8)
                         (ash (hdr-byte buf p 2) 16) (ash (hdr-byte buf p 3) 24))))
      (declare (type size-t p) (type u32 size))
      (when (>= (- end start) size) (decf end size))))
  end)

;; minimp3_ex.h:177 mp3dec_skip_id3v2
(declaim (ftype (function (octets size-t size-t) (values (unsigned-byte 29) &optional)) mp3dec-skip-id3v2))
(defun mp3dec-skip-id3v2 (buf start end)
  (if (and (>= (- end start) 10) (octets-match-p buf start "ID3")
           (zerop (logand 15 (hdr-byte buf start 5)))
           (not (logbitp 7 (logior (hdr-byte buf start 6) (hdr-byte buf start 7)
                                  (hdr-byte buf start 8) (hdr-byte buf start 9)))))
      (+ (if (logbitp 4 (hdr-byte buf start 5)) 20 10)
         (logior (ash (hdr-byte buf start 6) 21) (ash (hdr-byte buf start 7) 14)
                 (ash (hdr-byte buf start 8) 7) (hdr-byte buf start 9)))
      0))

;; minimp3_ex.h:192 mp3dec_skip_id3
(declaim (ftype (function (octets size-t size-t) (values cons &optional)) mp3dec-skip-id3))
(defun mp3dec-skip-id3 (buf start end)
  (let ((first (+ start (min (- end start) (mp3dec-skip-id3v2 buf start end)))))
    (declare (type size-t first))
    (cons first (mp3dec-skip-id3v1 buf first end))))

;; minimp3_ex.h:209 mp3dec_check_vbrtag
(declaim (ftype (function (octets size-t (integer 0 2308) mp3dec-scratch vbr-tag)
                         (values (integer -1 1) &optional)) mp3dec-check-vbrtag))
(defun mp3dec-check-vbrtag (frame start frame-size scratch vbr)
  (when (< frame-size 12) (return-from mp3dec-check-vbrtag 0))
  (let ((bs (mp3dec-scratch-frame-bs scratch)))
    (declare (type bs bs))
    (bs-init bs frame (+ start 4) (- frame-size 4))
    (when (hdr-crc-p frame start) (get-bits bs 16))
    (when (minusp (l3-read-side-info bs (mp3dec-scratch-gr-info scratch) frame start))
      (return-from mp3dec-check-vbrtag 0))
    (let* ((p (+ start 4 (ash (bs-pos bs) -3))) (end (+ start frame-size)))
      (declare (type size-t p end))
      (unless (and (<= (+ p 8) end)
                   (or (octets-match-p frame p "Xing") (octets-match-p frame p "Info")))
        (return-from mp3dec-check-vbrtag 0))
      (let ((flags (hdr-byte frame p 7)))
        (declare (type u8 flags))
        (unless (logbitp 0 flags) (return-from mp3dec-check-vbrtag -1))
        (incf p 8)
        (when (> (+ p 4) end) (return-from mp3dec-check-vbrtag 0))
        (setf (vbr-tag-frames vbr) (big-endian-u32 frame p))
        (incf p (+ 4 (if (logbitp 1 flags) 4 0) (if (logbitp 2 flags) 100 0) (if (logbitp 3 flags) 4 0)))
        (when (>= p end) (return-from mp3dec-check-vbrtag 0))
        (setf (vbr-tag-delay vbr) 0 (vbr-tag-padding vbr) 0)
        (unless (zerop (aref frame p))
          (when (<= (- end p) 35) (return-from mp3dec-check-vbrtag 0))
          (incf p 21)
          (setf (vbr-tag-delay vbr) (+ 529 (logior (ash (hdr-byte frame p 0) 4) (ash (hdr-byte frame p 1) -4)))
                (vbr-tag-padding vbr) (- (logior (ash (logand (hdr-byte frame p 1) 15) 8) (hdr-byte frame p 2)) 529)))
        1))))

;; Lisp helper: trim-vbr-samples
(declaim (ftype (function (u64 i32 i32) (values u64 &optional)) trim-vbr-samples)
         (inline trim-vbr-samples))
(defun trim-vbr-samples (samples delay padding)
  (when (>= samples delay)
    (setf samples (the u64 (- samples delay))))
  (when (<= 1 padding samples)
    (setf samples (the u64 (- samples padding))))
  samples)

(declaim (ftype (function ((or null mp3dec-io) (or null octets) size-t) (values i32 &optional)) mp3dec-detect-cb))
(declaim (ftype (function ((or null mp3dec) (or null mp3dec-io) (or null octets) size-t (or null mp3dec-file-info)
                          &optional (or null function)) (values i32 &optional)) mp3dec-load-cb))

;; minimp3_ex.h:285 mp3dec_detect_buf
(declaim (ftype (function ((or null octets) size-t) (values i32 &optional)) mp3dec-detect-buf))
(defun mp3dec-detect-buf (buf buf-size)
  (mp3dec-detect-cb nil buf buf-size))

;; minimp3_ex.h:290 mp3dec_detect_cb
(declaim (ftype (function ((or null mp3dec-io) (or null octets) size-t) (values i32 &optional)) mp3dec-detect-cb))
(defun mp3dec-detect-cb (io buf buf-size)
  (unless (and (input-valid-p buf buf-size) (or (null io) (>= buf-size +minimp3-buf-size+)))
    (return-from mp3dec-detect-cb +mp3d-e-param+))
  (let ((filled buf-size))
    (declare (type size-t filled))
    (when io
      (unless (io-seek-ok-p io 0) (return-from mp3dec-detect-cb +mp3d-e-ioerror+))
      (setf filled (funcall (mp3dec-io-read io) buf 0 10))
      (when (> filled 10) (return-from mp3dec-detect-cb +mp3d-e-ioerror+)))
    (when (< filled 10) (return-from mp3dec-detect-cb +mp3d-e-user+))
    (when (plusp (mp3dec-skip-id3v2 buf 0 filled)) (return-from mp3dec-detect-cb 0))
    (when io
      (incf filled (the size-t (funcall (mp3dec-io-read io) buf 10 buf-size)))
      (when (> filled buf-size) (return-from mp3dec-detect-cb +mp3d-e-ioerror+)))
    (when (or (not io) (< filled +minimp3-buf-size+)) (setf filled (mp3dec-skip-id3v1 buf 0 filled)))
    (let ((info (make-mp3dec-frame-info)))
      (declare (type mp3dec-frame-info info) (dynamic-extent info))
      (mp3d-find-frame buf 0 (if io (min +int-max+ filled) (min +minimp3-buf-size+ filled)) info)
      (if (plusp (mp3dec-frame-info-frame-bytes info)) 0 +mp3d-e-user+))))

;; minimp3_ex.h:329 mp3dec_load_buf
(declaim (ftype (function ((or null mp3dec) (or null octets) size-t (or null mp3dec-file-info)
                          &optional (or null function)) (values i32 &optional)) mp3dec-load-buf))
(defun mp3dec-load-buf (dec buf buf-size info &optional progress-cb)
  (mp3dec-load-cb dec nil buf buf-size info progress-cb))

(defstruct callback-input
  (filled 0 :type size-t)
  (consumed 0 :type size-t)
  (skipped 0 :type size-t)
  (eof nil :type boolean))

;; Lisp helper: start-callback-input
(declaim (ftype (function (mp3dec-io octets size-t callback-input) (values i32 &optional)) start-callback-input))
(defun start-callback-input (io buf size input)
  (let ((filled (funcall (mp3dec-io-read io) buf 0 10)))
    (declare (type size-t filled))
    (cond ((> filled 10) (return-from start-callback-input +mp3d-e-ioerror+))
          ((< filled 10) (return-from start-callback-input 0)))
    (let ((skipped (mp3dec-skip-id3v2 buf 0 filled)))
      (declare (type size-t skipped))
      (when (plusp skipped)
        (unless (io-seek-ok-p io skipped)
          (return-from start-callback-input +mp3d-e-ioerror+))
        (setf (callback-input-skipped input) skipped filled 0))
      (incf filled (the size-t (funcall (mp3dec-io-read io) buf filled size)))
      (when (> filled size) (return-from start-callback-input +mp3d-e-ioerror+))
      (setf (callback-input-filled input)
            (if (< filled +minimp3-buf-size+) (mp3dec-skip-id3v1 buf 0 filled) filled))))
  0)

;; Lisp helper: refill-callback-input
(declaim (ftype (function (mp3dec-io octets size-t callback-input) (values boolean &optional)) refill-callback-input))
(defun refill-callback-input (io buf size input)
  (let ((filled (callback-input-filled input)) (consumed (callback-input-consumed input)))
    (declare (type size-t filled consumed))
    (when (and (not (callback-input-eof input)) (< (- filled consumed) +minimp3-buf-size+))
      (replace buf buf :start2 consumed :end2 filled)
      (decf filled consumed)
      (setf (callback-input-consumed input) 0)
      (let* ((n (funcall (mp3dec-io-read io) buf filled size)) (ok (<= n (- size filled))))
        (declare (type size-t n) (type boolean ok))
        (when ok (incf filled n))
        (when (< filled size)
          (setf (callback-input-eof input) t filled (mp3dec-skip-id3v1 buf 0 filled)))
        (setf (callback-input-filled input) filled)
        (return-from refill-callback-input ok))))
  t)

;; minimp3_ex.h:334 mp3dec_load_cb
(declaim (ftype (function ((or null mp3dec) (or null mp3dec-io) (or null octets) size-t (or null mp3dec-file-info)
                          &optional (or null function)) (values i32 &optional)) mp3dec-load-cb))
(defun mp3dec-load-cb (dec io buf buf-size info &optional progress-cb)
  (unless (and dec info (input-valid-p buf buf-size) (or (null io) (>= buf-size +minimp3-buf-size+)))
    (return-from mp3dec-load-cb +mp3d-e-param+))
  (setf (mp3dec-file-info-buffer info) +empty-shorts+ (mp3dec-file-info-samples info) 0
        (mp3dec-file-info-channels info) 0 (mp3dec-file-info-hz info) 0
        (mp3dec-file-info-layer info) 0 (mp3dec-file-info-avg-bitrate-kbps info) 0)
  (let ((pos 0) (end buf-size) (input (make-callback-input))
        (frame-info (make-mp3dec-frame-info)) (vbr (make-vbr-tag))
        (to-skip 0) (detected-samples 0) (ret 0) (used 0) (avg 0) (frames 0))
    (declare (type size-t pos end used frames) (type u64 detected-samples avg)
             (type callback-input input) (dynamic-extent input)
             (type mp3dec-frame-info frame-info) (type vbr-tag vbr) (type i32 to-skip ret)
             (dynamic-extent vbr))
    (if io
        (progn
          (unless (io-seek-ok-p io 0) (return-from mp3dec-load-cb +mp3d-e-ioerror+))
          (setf ret (start-callback-input io buf buf-size input))
          (unless (zerop ret) (return-from mp3dec-load-cb ret))
          (setf end (callback-input-filled input))
          (when (zerop end) (return-from mp3dec-load-cb 0)))
        (let ((bounds (mp3dec-skip-id3 buf 0 buf-size)))
          (declare (type cons bounds))
          (setf pos (car bounds) end (cdr bounds))))
    (mp3dec-init dec)
    (when io
      (unless (refill-callback-input io buf buf-size input)
        (return-from mp3dec-load-cb +mp3d-e-ioerror+))
      (setf end (callback-input-filled input)))
    (incf pos (mp3d-find-frame buf pos (min +int-max+ (- end pos)) frame-info))
    (let ((frame-size (mp3dec-frame-info-frame-bytes frame-info)))
      (declare (type (integer 0 2308) frame-size))
      (when (zerop frame-size) (return-from mp3dec-load-cb 0))
      (hdr-fill-info frame-info buf pos frame-size 0)
      (when (= 3 (mp3dec-frame-info-layer frame-info))
        (let ((tag (mp3dec-check-vbrtag buf pos frame-size (mp3dec-scratch dec) vbr))
              (channels (mp3dec-frame-info-channels frame-info)))
          (declare (type (integer -1 1) tag) (type (member 1 2) channels))
          (when (plusp tag)
            (setf to-skip (* channels (vbr-tag-delay vbr))
                  detected-samples (* (hdr-frame-samples buf pos) channels (vbr-tag-frames vbr)))
            (setf detected-samples (trim-vbr-samples detected-samples to-skip (* channels (vbr-tag-padding vbr))))
            (when (zerop detected-samples) (return-from mp3dec-load-cb 0)))
          (unless (zerop tag) (incf pos frame-size))))
      (setf (mp3dec-file-info-channels info) (mp3dec-frame-info-channels frame-info)
            (mp3dec-file-info-hz info) (mp3dec-frame-info-hz frame-info)
            (mp3dec-file-info-layer info) (mp3dec-frame-info-layer frame-info))
      (let* ((estimate (if (plusp detected-samples)
                           (min 1048576 detected-samples)
                           (* (min 455 (truncate (- end pos) frame-size)) +minimp3-max-samples-per-frame+)))
             (out (short-array (+ +minimp3-max-samples-per-frame+ estimate))))
        (declare (type (integer 0 1048576) estimate) (type shorts out))
        (loop
          (when (< (- (length out) used) +minimp3-max-samples-per-frame+)
            (let ((capacity (min (1- array-total-size-limit) (* 2 (length out)))))
              (declare (type size-t capacity))
              (when (< (- capacity used) +minimp3-max-samples-per-frame+)
                (setf ret +mp3d-e-memory+) (return))
              (setf out (replace (short-array capacity) out :end2 used))))
          (when io
            (setf (callback-input-consumed input) pos)
            (unless (refill-callback-input io buf buf-size input)
              (setf ret +mp3d-e-ioerror+) (return))
            (setf end (callback-input-filled input) pos (callback-input-consumed input)))
          (let* ((n (mp3dec-decode-frame dec buf (min +int-max+ (- end pos)) out frame-info :start pos :pcm-start used))
                 (bytes (mp3dec-frame-info-frame-bytes frame-info)))
            (declare (type (member 0 384 576 1152) n) (type i32 bytes))
            (incf pos bytes)
            (when (plusp n)
              (unless (and (= (mp3dec-file-info-hz info) (mp3dec-frame-info-hz frame-info))
                           (= (mp3dec-file-info-layer info) (mp3dec-frame-info-layer frame-info))
                           (= (mp3dec-file-info-channels info) (mp3dec-frame-info-channels frame-info)))
                (setf ret +mp3d-e-decode+) (return))
              (let* ((count (* n (mp3dec-frame-info-channels frame-info))) (skip (min count to-skip)))
                (declare (type (integer 0 2304) count skip))
                (when (plusp skip)
                  (replace out out :start1 used :start2 (+ used skip) :end2 (+ used count))
                  (decf to-skip skip))
                (incf used (- count skip)))
              (incf avg (mp3dec-frame-info-bitrate-kbps frame-info)) (incf frames)
              (when progress-cb
                (setf ret (funcall progress-cb buf-size (if io 0 pos) frame-info))
                (unless (zerop ret) (return))))
            (when (zerop bytes) (return))))
        (when (plusp detected-samples) (setf used (min used detected-samples)))
        (setf (mp3dec-file-info-samples info) used
              (mp3dec-file-info-buffer info) (if (= used (length out)) out (subseq out 0 used))
              (mp3dec-file-info-avg-bitrate-kbps info) (if (zerop frames) 0 (truncate avg frames)))))
    ret))

;; minimp3_ex.h:557 mp3dec_iterate_buf
(declaim (ftype (function ((or null octets) size-t (or null function) &optional size-t)
                         (values i32 &optional)) mp3dec-iterate-buf))
(defun mp3dec-iterate-buf (buf buf-size callback &optional (start 0))
  "Call CALLBACK with the byte vector, frame start, frame size, free-format
size, remaining input length, relative stream offset and reusable frame info."
  (unless (and callback buf (<= (+ start buf-size) (length buf)))
    (return-from mp3dec-iterate-buf +mp3d-e-param+))
  (let* ((bounds (mp3dec-skip-id3 buf start (+ start buf-size)))
         (pos (car bounds)) (end (cdr bounds)) (info (make-mp3dec-frame-info)))
    (declare (type cons bounds) (type size-t pos end) (type mp3dec-frame-info info))
    (loop
      (incf pos (mp3d-find-frame buf pos (min +int-max+ (- end pos)) info))
      (let ((size (mp3dec-frame-info-frame-bytes info)))
        (declare (type (integer 0 2308) size))
        (when (zerop size) (return))
        (hdr-fill-info info buf pos size 0)
        (let ((ret (funcall callback buf pos size (mp3dec-frame-info-free-format-bytes info)
                            (- end pos) (- pos start) info)))
          (declare (type i32 ret))
          (unless (zerop ret) (return-from mp3dec-iterate-buf ret)))
        (incf pos size))))
  0)

;; minimp3_ex.h:597 mp3dec_iterate_cb
(declaim (ftype (function ((or null mp3dec-io) (or null octets) size-t (or null function))
                         (values i32 &optional)) mp3dec-iterate-cb))
(defun mp3dec-iterate-cb (io buf buf-size callback)
  (unless (and io callback (input-valid-p buf buf-size) (>= buf-size +minimp3-buf-size+))
    (return-from mp3dec-iterate-cb +mp3d-e-param+))
  (let ((input (make-callback-input)) (info (make-mp3dec-frame-info)))
    (declare (type callback-input input) (type mp3dec-frame-info info) (dynamic-extent input))
    (let ((status (start-callback-input io buf buf-size input)))
      (declare (type i32 status))
      (unless (zerop status) (return-from mp3dec-iterate-cb status)))
    (loop :with offset :of-type u64 := (callback-input-skipped input)
          :for filled :of-type size-t := (callback-input-filled input)
          :for consumed :of-type size-t := (callback-input-consumed input) :do
            (let* ((i (mp3d-find-frame buf consumed (min +int-max+ (- filled consumed)) info))
                   (size (mp3dec-frame-info-frame-bytes info)) (p (+ consumed i)))
              (declare (type (integer 0 #x7fffffff) i) (type (integer 0 2308) size) (type size-t p))
              (when (zerop size) (return))
              (setf offset (the u64 (+ offset i)))
              (hdr-fill-info info buf p size 0)
              (let ((ret (funcall callback buf p size (mp3dec-frame-info-free-format-bytes info)
                                  (- filled p) offset info)))
                (declare (type i32 ret))
                (unless (zerop ret) (return-from mp3dec-iterate-cb ret)))
              (setf offset (the u64 (+ offset size)) (callback-input-consumed input) (+ p size))
              (unless (refill-callback-input io buf buf-size input)
                (return-from mp3dec-iterate-cb +mp3d-e-ioerror+)))))
  0)

;; minimp3_ex.h:677 mp3dec_load_index
(declaim (ftype (function (mp3dec-ex octets size-t (integer 0 2308) (integer 0 2304) size-t u64 mp3dec-frame-info)
                         (values i32 &optional)) mp3dec-load-index))
(defun mp3dec-load-index (dec frame start frame-size free-format-bytes buf-size offset info)
  (let ((index (mp3dec-ex-index dec)) (mp3d (mp3dec-ex-mp3d dec)))
    (declare (type mp3dec-index index) (type mp3dec mp3d))
    (when (and (zerop (mp3dec-index-num-frames index)) (zerop (mp3dec-ex-start-offset dec)))
      (setf (mp3dec-ex-info dec) (copy-mp3dec-frame-info info)
            (mp3dec-ex-start-offset dec) offset (mp3dec-ex-offset dec) offset
            (mp3dec-ex-end-offset dec) (+ offset buf-size) (mp3dec-ex-free-format-bytes dec) free-format-bytes)
      (when (= 3 (mp3dec-frame-info-layer info))
        (let* ((vbr (make-vbr-tag))
               (ret (mp3dec-check-vbrtag frame start frame-size (mp3dec-scratch mp3d) vbr)))
          (declare (type vbr-tag vbr) (type (integer -1 1) ret) (dynamic-extent vbr))
          (unless (zerop ret)
            (setf (mp3dec-ex-start-offset dec) (+ offset frame-size) (mp3dec-ex-offset dec) (+ offset frame-size))
            (when (plusp ret)
              (let* ((nch (mp3dec-frame-info-channels info)) (delay (* nch (vbr-tag-delay vbr)))
                     (samples (* (hdr-frame-samples frame start) nch (vbr-tag-frames vbr))))
                (declare (type (member 1 2) nch) (type i32 delay) (type u64 samples))
                (setf samples (trim-vbr-samples samples delay (* nch (vbr-tag-padding vbr))))
                (setf (mp3dec-ex-to-skip dec) delay (mp3dec-ex-start-delay dec) delay
                      (mp3dec-ex-samples dec) samples (mp3dec-ex-detected-samples dec) samples
                      (mp3dec-ex-vbr-tag-found dec) t)
                (return-from mp3dec-load-index +mp3d-e-user+)))
            (return-from mp3dec-load-index 0)))))
    (when (logtest +mp3d-do-not-scan+ (mp3dec-ex-flags dec)) (return-from mp3dec-load-index +mp3d-e-user+))
    (let* ((count (mp3dec-index-num-frames index)) (frames (mp3dec-index-frames index))
           (capacity (length frames)))
      (declare (type size-t count capacity) (type simple-vector frames))
      (when (= count capacity)
        (when (>= count (1- array-total-size-limit)) (return-from mp3dec-load-index +mp3d-e-memory+))
        (setf frames (replace (make-array (min (1- array-total-size-limit) (max 4096 (* 2 capacity)))) frames)
              (mp3dec-index-frames index) frames))
      (setf (aref frames count) (make-mp3dec-frame :offset offset :sample (mp3dec-ex-samples dec)))
      (incf (mp3dec-index-num-frames index))
      (incf (mp3dec-ex-samples dec)
            (* (mp3dec-frame-info-channels info)
               (if (and (zerop (mp3dec-ex-buffer-samples dec)) (< count 255))
                   (setf (mp3dec-ex-buffer-samples dec)
                         (mp3dec-decode-frame mp3d frame (min buf-size +int-max+) (mp3dec-ex-buffer dec) info :start start))
                   (hdr-frame-samples frame start))))))
  0)

;; Lisp helper: index-callback
(declaim (ftype (function (mp3dec-ex) (values function &optional)) index-callback))
(defun index-callback (dec)
  (lambda (frame start size free-format left offset info)
    (mp3dec-load-index dec frame start size free-format left offset info)))
(declaim (ftype (function ((or null mp3dec-ex)) (values null &optional)) mp3dec-ex-close))

;; minimp3_ex.h:737 mp3dec_ex_open_buf
(declaim (ftype (function ((or null mp3dec-ex) (or null octets) size-t i32) (values i32 &optional)) mp3dec-ex-open-buf))
(defun mp3dec-ex-open-buf (dec buf buf-size flags)
  (unless (and dec (input-valid-p buf buf-size) (zerop (logandc2 flags 3)))
    (return-from mp3dec-ex-open-buf +mp3d-e-param+))
  (mp3dec-ex-close dec)
  (let ((file (mp3dec-ex-file dec)))
    (declare (type mp3dec-map-info file))
    (setf (mp3dec-map-info-buffer file) buf (mp3dec-map-info-size file) buf-size (mp3dec-ex-flags dec) flags))
  (let ((ret (mp3dec-iterate-buf buf buf-size (index-callback dec))))
    (declare (type i32 ret))
    (unless (or (zerop ret) (= ret +mp3d-e-user+)) (return-from mp3dec-ex-open-buf ret)))
  (mp3dec-init (mp3dec-ex-mp3d dec))
  (setf (mp3dec-ex-buffer-samples dec) 0
        (mp3dec-ex-indexes-built dec) (not (or (mp3dec-ex-vbr-tag-found dec) (logtest flags +mp3d-do-not-scan+)))
        (mp3dec-ex-flags dec) (logandc2 flags +mp3d-do-not-scan+))
  0)

;; minimp3_ex.h:758 mp3dec_idx_binary_search
(declaim (inline mp3dec-idx-binary-search))
(declaim (ftype (function (mp3dec-index u64) (values size-t &optional)) mp3dec-idx-binary-search))
(defun mp3dec-idx-binary-search (idx position)
  (let ((frames (mp3dec-index-frames idx)))
    (declare (type simple-vector frames))
    (loop :with start :of-type size-t := 0
          :with end :of-type size-t := (mp3dec-index-num-frames idx)
          :with index :of-type size-t := 0 :while (< start end)
          :for mid :of-type size-t := (ash (+ start end) -1)
          :for sample :of-type u64 := (mp3dec-frame-sample (aref frames mid)) :do
            (cond ((= sample position) (return mid)) ((> sample position) (setf end mid))
                  (t (setf index mid start (1+ mid))))
          :finally (return index))))

;; minimp3_ex.h:781 mp3dec_ex_seek
(declaim (ftype (function ((or null mp3dec-ex) u64) (values i32 &optional)) mp3dec-ex-seek))
(defun mp3dec-ex-seek (dec position)
  (unless dec (return-from mp3dec-ex-seek +mp3d-e-param+))
  (let* ((io (mp3dec-ex-io dec)) (file (mp3dec-ex-file dec)) (idx (mp3dec-ex-index dec))
         (buf (mp3dec-map-info-buffer file)) (size (mp3dec-map-info-size file)) (begin (mp3dec-ex-start-offset dec)))
    (declare (type (or null mp3dec-io) io) (type mp3dec-map-info file) (type mp3dec-index idx)
             (type octets buf) (type size-t size) (type u64 begin))
    (if (not (logtest +mp3d-seek-to-sample+ (mp3dec-ex-flags dec)))
        (setf (mp3dec-ex-offset dec) (if io position (min position size)) (mp3dec-ex-cur-sample dec) 0)
        (block sample-seek
          (let ((delay (mp3dec-ex-start-delay dec)) (samples (mp3dec-ex-samples dec)))
            (declare (type (integer 0 9248) delay) (type u64 samples))
            (when (and (zerop delay) (zerop position))
              (setf (mp3dec-ex-offset dec) begin (mp3dec-ex-to-skip dec) 0 (mp3dec-ex-cur-sample dec) 0)
              (return-from sample-seek nil))
            (when (plusp samples) (setf position (min position samples)))
            (setf (mp3dec-ex-cur-sample dec) position
                  position (the u64 (+ (min position (the u64 (- #xffffffffffffffff delay)))
                                       delay))))
          (unless (mp3dec-ex-indexes-built dec)
            (setf (mp3dec-ex-indexes-built dec) t (mp3dec-ex-samples dec) 0 (mp3dec-ex-buffer-samples dec) 0)
            (let ((ret (if io
                           (progn
                             (unless (io-seek-ok-p io (mp3dec-ex-start-offset dec))
                               (return-from mp3dec-ex-seek +mp3d-e-ioerror+))
                             (mp3dec-iterate-cb io buf size (index-callback dec)))
                           (let ((start (the size-t begin)))
                             (declare (type size-t start))
                             (mp3dec-iterate-buf buf (- size start) (index-callback dec) start)))))
              (declare (type i32 ret))
              (unless (or (zerop ret) (= ret +mp3d-e-user+)) (return-from mp3dec-ex-seek ret)))
            (loop :for i :of-type size-t :below (mp3dec-index-num-frames idx)
                  :for entry :of-type (or null mp3dec-frame) := (aref (mp3dec-index-frames idx) i) :do
                    (setf (mp3dec-frame-offset entry) (the u64 (+ (mp3dec-frame-offset entry) begin))))
            (setf (mp3dec-ex-samples dec) (mp3dec-ex-detected-samples dec)))
          (when (zerop (mp3dec-index-num-frames idx))
            (setf (mp3dec-ex-offset dec) begin (mp3dec-ex-to-skip dec) 0)
            (return-from sample-seek nil))
          (let* ((frames (mp3dec-index-frames idx))
                 (i (max 0 (- (mp3dec-idx-binary-search idx position) 2)))
                 (info (mp3dec-ex-info dec)))
            (declare (type simple-vector frames) (type size-t i) (type mp3dec-frame-info info))
            (flet ((header-position (index)
                     (declare (type size-t index))
                     (let ((offset (mp3dec-frame-offset (aref frames index))))
                       (declare (type u64 offset))
                       (cond (io (unless (and (io-seek-ok-p io offset)
                                              (= 4 (the size-t (funcall (mp3dec-io-read io) buf 0 4))))
                                   (return-from mp3dec-ex-seek +mp3d-e-ioerror+))
                                 0)
                             (t (the size-t offset))))))
              (when (= 3 (mp3dec-frame-info-layer info))
                (let* ((scratch (mp3dec-scratch (mp3dec-ex-mp3d dec))) (bs (mp3dec-scratch-frame-bs scratch)))
                  (declare (type mp3dec-scratch scratch) (type bs bs))
                  (loop :with to-fill :of-type (integer 0 511) := +max-bitreservoir-bytes+
                        :while (and (plusp i) (plusp to-fill)) :do
                          (let* ((p (header-position (1- i)))
                                 (n (+ (hdr-frame-bytes buf p (mp3dec-ex-free-format-bytes dec)) (hdr-padding buf p))))
                            (declare (type size-t p) (type (integer 0 2308) n))
                            (unless (>= n 4) (return))
                            (when (and io (/= (- n 4) (the size-t (funcall (mp3dec-io-read io) buf 4 n))))
                              (return-from mp3dec-ex-seek +mp3d-e-ioerror+))
                            (bs-init bs buf (+ p 4) (- n 4))
                            (when (hdr-crc-p buf p) (get-bits bs 16))
                            (decf i)
                            (when (minusp (l3-read-side-info bs (mp3dec-scratch-gr-info scratch) buf p)) (return))
                            (setf to-fill (max 0 (- to-fill (ash (- (bs-limit bs) (bs-pos bs)) -3))))))))
              (let* ((entry (aref frames i)) (sample (mp3dec-frame-sample entry)))
                (declare (type mp3dec-frame entry) (type u64 sample))
                (setf (mp3dec-ex-offset dec) (mp3dec-frame-offset entry)
                      (mp3dec-ex-to-skip dec) (if (> position sample) (min +int-max+ (the u64 (- position sample))) 0)))
              (loop :while (and (< (1+ i) (mp3dec-index-num-frames idx))
                                (zerop (mp3dec-frame-sample (aref frames i)))
                                (zerop (mp3dec-frame-sample (aref frames (1+ i))))) :do
                (let* ((p (header-position i)) (samples (* (hdr-frame-samples buf p) (mp3dec-frame-info-channels info))))
                  (declare (type size-t p) (type (integer 0 2304) samples))
                  (setf (mp3dec-ex-to-skip dec) (min +int-max+ (+ (mp3dec-ex-to-skip dec) samples))))
                (incf i))))))
    (when (and io (not (io-seek-ok-p io (mp3dec-ex-offset dec))))
      (return-from mp3dec-ex-seek +mp3d-e-ioerror+))
    (setf (mp3dec-ex-buffer-samples dec) 0 (mp3dec-ex-buffer-consumed dec) 0
          (mp3dec-ex-input-consumed dec) 0 (mp3dec-ex-input-filled dec) 0 (mp3dec-ex-last-error dec) 0)
    (mp3dec-init (mp3dec-ex-mp3d dec)))
  0)

;; minimp3_ex.h:937 mp3dec_ex_read_frame
(declaim (ftype (function ((or null mp3dec-ex) (or null mp3dec-frame-info) size-t) (values (integer 0 2304) &optional))
                mp3dec-ex-read-frame))
(defun mp3dec-ex-read-frame (dec frame-info max-samples)
  "Return the interleaved sample count. The samples end at BUFFER-CONSUMED
in the reusable MP3DEC-EX-BUFFER, and are valid until the next decode."
  (unless (and dec frame-info)
    (when dec (setf (mp3dec-ex-last-error dec) +mp3d-e-param+))
    (return-from mp3dec-ex-read-frame 0))
  (let* ((detected (mp3dec-ex-detected-samples dec)) (current (mp3dec-ex-cur-sample dec))
         (file (mp3dec-ex-file dec)) (buf (mp3dec-map-info-buffer file)) (size (mp3dec-map-info-size file))
         (end (if (plusp (mp3dec-ex-end-offset dec)) (mp3dec-ex-end-offset dec) size))
         (io (mp3dec-ex-io dec)) (info (mp3dec-ex-info dec))
         (input (make-callback-input :consumed (mp3dec-ex-input-consumed dec)
                                     :filled (mp3dec-ex-input-filled dec))))
    (declare (type u64 detected current end) (type mp3dec-map-info file) (type octets buf)
             (type size-t size) (type (or null mp3dec-io) io)
             (type mp3dec-frame-info info) (type callback-input input) (dynamic-extent input))
    (when (or (and (plusp detected) (>= current detected)) (not (zerop (mp3dec-ex-last-error dec))))
      (return-from mp3dec-ex-read-frame 0))
    (loop :while (= (mp3dec-ex-buffer-consumed dec) (mp3dec-ex-buffer-samples dec)) :do
      (when io
        (unless (refill-callback-input io buf size input)
          (setf (mp3dec-ex-last-error dec) +mp3d-e-ioerror+))
        (setf (mp3dec-ex-input-filled dec) (callback-input-filled input)
              (mp3dec-ex-input-consumed dec) (callback-input-consumed input)))
      (let ((offset (if io (callback-input-consumed input) (mp3dec-ex-offset dec)))
            (limit (if io (callback-input-filled input) end)))
        (declare (type u64 offset limit))
        (when (>= offset limit) (return-from mp3dec-ex-read-frame 0))
        (let* ((p (the size-t offset)) (bytes (min +int-max+ (the u64 (- limit offset))))
               (n (mp3dec-decode-frame (mp3dec-ex-mp3d dec) buf bytes (mp3dec-ex-buffer dec) frame-info :start p))
               (consumed (mp3dec-frame-info-frame-bytes frame-info))
               (channels (mp3dec-frame-info-channels frame-info)) (skip (mp3dec-ex-to-skip dec)))
          (declare (type size-t p) (type (integer 1 #x7fffffff) bytes)
                   (type (member 0 384 576 1152) n) (type i32 consumed channels skip))
          (when io
            (incf (callback-input-consumed input) consumed)
            (setf (mp3dec-ex-input-consumed dec) (callback-input-consumed input)))
          (setf (mp3dec-ex-buffer-samples dec) (* n channels) (mp3dec-ex-buffer-consumed dec) 0)
          (unless (and (= (mp3dec-frame-info-hz info) (mp3dec-frame-info-hz frame-info))
                       (= (mp3dec-frame-info-layer info) (mp3dec-frame-info-layer frame-info)))
            (setf (mp3dec-ex-last-error dec) +mp3d-e-decode+)
            (return-from mp3dec-ex-read-frame 0))
          (cond ((plusp n)
                 (setf (mp3dec-ex-buffer-consumed dec) (min (* n channels) skip))
                 (decf (mp3dec-ex-to-skip dec) (mp3dec-ex-buffer-consumed dec))
                 (when (and (< (mp3dec-ex-buffer-consumed dec) (mp3dec-ex-buffer-samples dec))
                            (/= channels (mp3dec-frame-info-channels info)))
                   (setf (mp3dec-ex-last-error dec) +mp3d-e-decode+)
                   (return-from mp3dec-ex-read-frame 0)))
                ((and (plusp skip) (>= bytes 4))
                 (decf (mp3dec-ex-to-skip dec) (min skip (* channels (hdr-frame-samples buf p))))))
          (setf (mp3dec-ex-offset dec) (the u64 (+ (mp3dec-ex-offset dec) consumed)))
          (when (zerop consumed) (return-from mp3dec-ex-read-frame 0)))))
    (let* ((available (- (mp3dec-ex-buffer-samples dec) (mp3dec-ex-buffer-consumed dec)))
           (n (min available max-samples (if (plusp detected) (the u64 (- detected current)) available))))
      (declare (type (integer 0 2304) available n))
      (setf (mp3dec-ex-cur-sample dec) (the u64 (+ current n)))
      (incf (mp3dec-ex-buffer-consumed dec) n)
      n)))

;; minimp3_ex.h:1037 mp3dec_ex_read
(declaim (ftype (function ((or null mp3dec-ex) (or null shorts) size-t &key (:start size-t))
                         (values size-t &optional)) mp3dec-ex-read))
(defun mp3dec-ex-read (dec buf samples &key (start 0))
  (unless (and dec buf (<= (+ start samples) (length buf)))
    (when dec (setf (mp3dec-ex-last-error dec) +mp3d-e-param+))
    (return-from mp3dec-ex-read 0))
  (let ((out start) (info (mp3dec-ex-frame-info dec)))
    (declare (type size-t out) (type mp3dec-frame-info info))
    (clear-frame-info info)
    (loop :with remaining :of-type size-t := samples :while (plusp remaining)
          :for n :of-type (integer 0 2304) := (mp3dec-ex-read-frame dec info remaining)
          :while (plusp n) :do
            (let ((end (mp3dec-ex-buffer-consumed dec)))
              (declare (type i32 end))
              (replace buf (mp3dec-ex-buffer dec) :start1 out :start2 (- end n) :end2 end))
            (incf out n) (decf remaining n))
    (- out start)))

;; minimp3_ex.h:1064 mp3dec_ex_open_cb
(declaim (ftype (function ((or null mp3dec-ex) (or null mp3dec-io) i32) (values i32 &optional)) mp3dec-ex-open-cb))
(defun mp3dec-ex-open-cb (dec io flags)
  (unless (and dec io (zerop (logandc2 flags 3))) (return-from mp3dec-ex-open-cb +mp3d-e-param+))
  (mp3dec-ex-close dec)
  (let ((file (mp3dec-ex-file dec)) (buf (octet-array +minimp3-io-size+)))
    (declare (type mp3dec-map-info file) (type octets buf))
    (setf (mp3dec-map-info-buffer file) buf (mp3dec-map-info-size file) +minimp3-io-size+
          (mp3dec-ex-flags dec) flags (mp3dec-ex-io dec) io)
    (unless (io-seek-ok-p io 0) (return-from mp3dec-ex-open-cb +mp3d-e-ioerror+))
    (let ((ret (mp3dec-iterate-cb io buf +minimp3-io-size+ (index-callback dec))))
      (declare (type i32 ret))
      (unless (or (zerop ret) (= ret +mp3d-e-user+)) (return-from mp3dec-ex-open-cb ret))))
  (unless (io-seek-ok-p io (mp3dec-ex-start-offset dec))
    (return-from mp3dec-ex-open-cb +mp3d-e-ioerror+))
  (mp3dec-init (mp3dec-ex-mp3d dec))
  (setf (mp3dec-ex-buffer-samples dec) 0
        (mp3dec-ex-indexes-built dec) (not (or (mp3dec-ex-vbr-tag-found dec) (logtest flags +mp3d-do-not-scan+)))
        (mp3dec-ex-flags dec) (logandc2 flags +mp3d-do-not-scan+))
  0)

;; minimp3_ex.h:1116 mp3dec_close_file
(declaim (ftype (function (mp3dec-map-info) (values null &optional)) mp3dec-close-file))
(defun mp3dec-close-file (map-info)
  (setf (mp3dec-map-info-buffer map-info) +empty-octets+ (mp3dec-map-info-size map-info) 0)
  nil)

;; minimp3_ex.h:1124 mp3dec_open_file
(declaim (ftype (function ((or null pathname string) mp3dec-map-info) (values i32 &optional)) mp3dec-open-file))
(defun mp3dec-open-file (file-name map-info)
  (unless file-name (return-from mp3dec-open-file +mp3d-e-param+))
  (mp3dec-close-file map-info)
  (handler-case
      (with-open-file (stream file-name :element-type 'u8)
        (let ((size (file-length stream)))
          (declare (type size-t size))
          (when (zerop size) (return-from mp3dec-open-file +mp3d-e-ioerror+))
          (let ((buf (octet-array size)))
            (declare (type octets buf))
            (unless (= (read-sequence buf stream) size) (return-from mp3dec-open-file +mp3d-e-ioerror+))
            (setf (mp3dec-map-info-buffer map-info) buf (mp3dec-map-info-size map-info) size))))
    (file-error () (return-from mp3dec-open-file +mp3d-e-ioerror+)))
  0)

;; minimp3_ex.h:1399 mp3dec_detect_mapinfo
(declaim (ftype (function (mp3dec-map-info) (values i32 &optional)) mp3dec-detect-mapinfo))
(defun mp3dec-detect-mapinfo (map-info)
  (unwind-protect (mp3dec-detect-buf (mp3dec-map-info-buffer map-info) (mp3dec-map-info-size map-info))
    (mp3dec-close-file map-info)))

;; minimp3_ex.h:1406 mp3dec_load_mapinfo
(declaim (ftype (function ((or null mp3dec) mp3dec-map-info (or null mp3dec-file-info) (or null function))
                         (values i32 &optional)) mp3dec-load-mapinfo))
(defun mp3dec-load-mapinfo (dec map-info info progress-cb)
  (unwind-protect (mp3dec-load-buf dec (mp3dec-map-info-buffer map-info) (mp3dec-map-info-size map-info) info progress-cb)
    (mp3dec-close-file map-info)))

;; minimp3_ex.h:1413 mp3dec_iterate_mapinfo
(declaim (ftype (function (mp3dec-map-info (or null function)) (values i32 &optional)) mp3dec-iterate-mapinfo))
(defun mp3dec-iterate-mapinfo (map-info callback)
  (unwind-protect (mp3dec-iterate-buf (mp3dec-map-info-buffer map-info) (mp3dec-map-info-size map-info) callback)
    (mp3dec-close-file map-info)))

;; minimp3_ex.h:1420 mp3dec_ex_open_mapinfo
(declaim (ftype (function (mp3dec-ex i32) (values i32 &optional)) mp3dec-ex-open-mapinfo))
(defun mp3dec-ex-open-mapinfo (dec flags)
  (let* ((file (mp3dec-ex-file dec))
         (ret (mp3dec-ex-open-buf dec (mp3dec-map-info-buffer file) (mp3dec-map-info-size file) flags)))
    (declare (type mp3dec-map-info file) (type i32 ret))
    (unless (zerop ret) (mp3dec-ex-close dec))
    ret))

;; minimp3_ex.h:1429 mp3dec_detect
(declaim (ftype (function ((or null pathname string)) (values i32 &optional)) mp3dec-detect))
(defun mp3dec-detect (file-name)
  (let* ((file (make-mp3dec-map-info)) (ret (mp3dec-open-file file-name file)))
    (declare (type mp3dec-map-info file) (type i32 ret) (dynamic-extent file))
    (if (zerop ret) (mp3dec-detect-mapinfo file) ret)))

;; minimp3_ex.h:1438 mp3dec_load
(declaim (ftype (function ((or null mp3dec) (or null pathname string) (or null mp3dec-file-info) &optional (or null function))
                         (values i32 &optional)) mp3dec-load))
(defun mp3dec-load (dec file-name info &optional progress-cb)
  (let* ((file (make-mp3dec-map-info)) (ret (mp3dec-open-file file-name file)))
    (declare (type mp3dec-map-info file) (type i32 ret) (dynamic-extent file))
    (if (zerop ret) (mp3dec-load-mapinfo dec file info progress-cb) ret)))

;; minimp3_ex.h:1447 mp3dec_iterate
(declaim (ftype (function ((or null pathname string) (or null function)) (values i32 &optional)) mp3dec-iterate))
(defun mp3dec-iterate (file-name callback)
  (let* ((file (make-mp3dec-map-info)) (ret (mp3dec-open-file file-name file)))
    (declare (type mp3dec-map-info file) (type i32 ret) (dynamic-extent file))
    (if (zerop ret) (mp3dec-iterate-mapinfo file callback) ret)))

;; minimp3_ex.h:1456 mp3dec_ex_open
(declaim (ftype (function ((or null mp3dec-ex) (or null pathname string) i32) (values i32 &optional)) mp3dec-ex-open))
(defun mp3dec-ex-open (dec file-name flags)
  (unless dec (return-from mp3dec-ex-open +mp3d-e-param+))
  (let ((ret (mp3dec-open-file file-name (mp3dec-ex-file dec))))
    (declare (type i32 ret))
    (if (zerop ret) (mp3dec-ex-open-mapinfo dec flags) ret)))

;; minimp3_ex.h:1466 mp3dec_ex_close
(declaim (ftype (function ((or null mp3dec-ex)) (values null &optional)) mp3dec-ex-close))
(defun mp3dec-ex-close (dec)
  (when dec
    (mp3dec-close-file (mp3dec-ex-file dec))
    (mp3dec-init (mp3dec-ex-mp3d dec))
    (setf (bs-buf (mp3dec-scratch-frame-bs (mp3dec-scratch (mp3dec-ex-mp3d dec)))) +empty-octets+)
    (clear-frame-info (mp3dec-ex-info dec))
    (clear-frame-info (mp3dec-ex-frame-info dec))
    (setf (mp3dec-index-frames (mp3dec-ex-index dec)) #() (mp3dec-index-num-frames (mp3dec-ex-index dec)) 0
          (mp3dec-ex-io dec) nil (mp3dec-ex-offset dec) 0 (mp3dec-ex-samples dec) 0
          (mp3dec-ex-detected-samples dec) 0 (mp3dec-ex-cur-sample dec) 0
          (mp3dec-ex-start-offset dec) 0 (mp3dec-ex-end-offset dec) 0
          (mp3dec-ex-input-consumed dec) 0 (mp3dec-ex-input-filled dec) 0
          (mp3dec-ex-flags dec) 0 (mp3dec-ex-vbr-tag-found dec) nil
          (mp3dec-ex-indexes-built dec) nil (mp3dec-ex-free-format-bytes dec) 0
          (mp3dec-ex-buffer-samples dec) 0 (mp3dec-ex-buffer-consumed dec) 0
          (mp3dec-ex-to-skip dec) 0 (mp3dec-ex-start-delay dec) 0 (mp3dec-ex-last-error dec) 0))
  nil)
