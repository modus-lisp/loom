;;;; inspect/cli-test.lisp — the loom command's argument handling, in the image.
;;;;
;;;; Calls LOOM.CLI:MAIN the way bin/loom does, minus the process: no page is opened and
;;;; no port is bound, because every case here returns before serving.

(defpackage #:loom.cli-test (:use #:cl) (:export #:run))
(in-package #:loom.cli-test)

(defun call (&rest args)
  "MAIN on ARGS => (values exit-code stdout stderr)."
  (let* ((err (make-string-output-stream))
         (code nil)
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* err)) (setf code (loom.cli:main args))))))
    (values code out (get-output-stream-string err))))

(defun run ()
  (let ((fails 0))
    (flet ((check (name ok) (format t "  ~:[FAIL~;ok  ~]  ~a~%" ok name) (unless ok (incf fails))))
      (format t "~&=== loom command ===~%")
      (dolist (flag '("--help" "-h"))
        (multiple-value-bind (code out) (call flag)
          (check (format nil "~a: usage on stdout, exit 0" flag)
                 (and (eql code 0) (search "usage: loom" out)))))
      (multiple-value-bind (code out err) (call "--frobnicate")
        (check "an unknown option: usage on stderr, exit 2"
               (and (eql code 2) (string= out "") (search "usage: loom" err))))
      (multiple-value-bind (code) (call "https://example.com" "not-a-port")
        (check "a port that is not a number: exit 2" (eql code 2)))
      (multiple-value-bind (code) (call "a" "5900" "c")
        (check "three arguments: exit 2" (eql code 2))))
    (when (plusp fails) (error "loom command: ~d failures" fails))
    t))
