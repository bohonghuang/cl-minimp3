(in-package #:asdf-user)

(defclass minimp3-reference-library (asdf:source-file) ())

(defmethod asdf:source-file-type ((c minimp3-reference-library) (parent asdf:module))
  "c")

(defmethod asdf:output-files ((op asdf:compile-op) (c minimp3-reference-library))
  (let ((source (asdf:component-pathname c)))
    (list (make-pathname :type #+darwin "dylib" #+windows "dll" #-(or darwin windows) "so" :defaults source)
          (make-pathname :type "o" :defaults source))))

(defmethod asdf:input-files ((op asdf:compile-op) (c minimp3-reference-library))
  (let ((source (asdf:component-pathname c)))
    (list source (merge-pathnames "minimp3/minimp3.h" source)
          (merge-pathnames "minimp3/minimp3_ex.h" source))))

(defmethod asdf:perform ((op asdf:compile-op) (c minimp3-reference-library))
  (destructuring-bind (library object) (asdf:output-files op c)
    (ensure-directories-exist library)
    (uiop:symbol-call :cffi-toolchain :cc-compile object (list (asdf:component-pathname c))
                      '("-std=gnu99" "-O3" "-ffp-contract=off"))
    (uiop:symbol-call :cffi-toolchain :link-shared-library library (list object "-lm"))))

(defmethod asdf:perform ((op asdf:load-op) (c minimp3-reference-library))
  (uiop:symbol-call :cffi :load-foreign-library
                    (first (asdf:output-files (asdf:make-operation 'asdf:compile-op) c))))

(asdf:defsystem "cl-minimp3"
  :description "ANSI Common Lisp port of the minimp3 MPEG audio decoder"
  :depends-on ("alexandria")
  :components ((:file "package"))
  :in-order-to ((asdf:test-op (asdf:test-op "cl-minimp3/test"))))

(asdf:defsystem "cl-minimp3/test"
  :depends-on ("cl-minimp3" "alexandria" "cffi" "cffi-toolchain" "cl-ppcre" "parachute")
  :pathname "test/"
  :components ((minimp3-reference-library "reference")
               (minimp3-reference-library "reference-float")
               (:file "tests" :depends-on ("reference" "reference-float")))
  :perform (asdf:test-op (op c)
             (unless (eq :passed (uiop:symbol-call :parachute :status
                                                  (uiop:symbol-call :parachute :test
                                                    (find-symbol "SUITE" :cl-minimp3/test))))
               (error "cl-minimp3 differential tests failed"))))
