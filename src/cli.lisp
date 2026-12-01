;;;; src/cli.lisp — the `loom' command: browse a page over VNC.
;;;;
;;;; Opens a URL, a local file, or the bundled home page and serves it over VNC through
;;;; glass (LOOM.GLASS:RUN-GLASS) until interrupted.
;;;;
;;;; MAIN takes the argument list and RETURNS an exit code; it never quits.  bin/loom
;;;; quits with what it returns, and the tests call it in the image -- which is also how a
;;;; Lisp machine with no shell runs it: (loom.cli:main '("--help")).

(defpackage #:loom.cli
  (:use #:cl)
  (:export #:main #:usage))

(in-package #:loom.cli)

(defun usage (stream)
  (format stream "usage: loom [URL-OR-FILE [PORT]]

Browse the web with weft: open URL-OR-FILE (default: the bundled home page) and serve
it over VNC on PORT (default 5900) until interrupted.  Point a VNC viewer at
localhost:PORT.  No SDL and no X.

options:
  -h, --help   this text

environment:
  LISP         the Lisp bin/loom runs on (default: sbcl)
"))

(defun parse-port (s)
  (let ((n (ignore-errors (parse-integer s))))
    (and n (< 0 n 65536) n)))

(defun main (args)
  (flet ((bad (fmt &rest fargs)
           (format *error-output* "loom: ~?~%~%" fmt fargs)
           (usage *error-output*)
           (return-from main 2)))
    (when (intersection args '("-h" "--help") :test #'string=)
      (usage *standard-output*)
      (return-from main 0))
    (let ((opt (find-if (lambda (a) (and (> (length a) 1) (char= (char a 0) #\-))) args)))
      (when opt (bad "unknown option ~a" opt)))
    (when (> (length args) 2)
      (bad "expected at most a page and a port, got ~{~s~^ ~}" args))
    (let ((start (first args))
          (port (if (second args) (parse-port (second args)) 5900)))
      (unless port (bad "~s is not a port number" (second args)))
      (handler-case
          (progn (loom.glass:run-glass :start start :port port) 0)
        #+sbcl (sb-sys:interactive-interrupt () 0)   ; Ctrl-C: done
        (error (e)
          (format *error-output* "loom: ~a~%" e)
          1)))))
