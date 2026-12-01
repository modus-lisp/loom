;;;; inspect/glass-demo.lisp — close the loop: loom driving weft over VNC via the
;;;; glass backend, no SDL, no X.  Serves the bundled home page, screenshots it,
;;;; clicks the "about" link (a real RFB pointer event -> DOM click -> navigate),
;;;; and screenshots the page it lands on.
;;;;   $LISP --control-stack-size 256 --dynamic-space-size 4096 --non-interactive --load inspect/glass-demo.lisp

(require :asdf)
(load "~/quicklisp/setup.lisp")
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)))
    (mapc #'require '(:glass :zpng :chipz))
    (asdf:load-system :loom/glass)))

(defpackage #:lgdemo (:use #:cl)) (in-package #:lgdemo)
(defun r8 (s) (read-byte s)) (defun r16 (s) (logior (ash (r8 s) 8) (r8 s)))
(defun r32 (s) (logior (ash (r16 s) 16) (r16 s)))
(defun rn (s n) (let ((b (make-array n :element-type '(unsigned-byte 8)))) (read-sequence b s) b))
(defun w8 (s v) (write-byte (logand v #xff) s))
(defun w16 (s v) (w8 s (ash v -8)) (w8 s v)) (defun w32 (s v) (w16 s (ash v -16)) (w16 s v))
(defun connect (port)
  (loop repeat 500 do (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case (progn (sb-bsd-sockets:socket-connect sock (sb-bsd-sockets:make-inet-address "127.0.0.1") port)
                    (return-from connect (sb-bsd-sockets:socket-make-stream sock :input t :output t :element-type '(unsigned-byte 8) :buffering :full)))
      (error () (ignore-errors (sb-bsd-sockets:socket-close sock)) (sleep 0.05))))))
(defun handshake (s)
  (rn s 12) (write-sequence (map 'vector #'char-code "RFB 003.008") s) (w8 s 10) (force-output s)
  (let ((n (r8 s))) (rn s n)) (w8 s 1) (force-output s) (r32 s) (w8 s 1) (force-output s)
  (let ((w (r16 s)) (h (r16 s))) (rn s 16) (let ((nl (r32 s))) (rn s nl))
    (w8 s 2) (w8 s 0) (w16 s 2) (w32 s 16) (w32 s 0) (force-output s) (values w h)))
(defun read-frame (s w h dstate)
  (let ((cli (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)))
    (w8 s 3) (w8 s 0) (w16 s 0) (w16 s 0) (w16 s w) (w16 s h) (force-output s) (r8 s) (r8 s)
    (dotimes (i (r16 s))
      (let ((rx (r16 s)) (ry (r16 s)) (rw (r16 s)) (rh (r16 s)) (enc (r32 s)))
        (cond
          ((= enc 16)
           (let* ((len (r32 s)) (chunk (rn s len)) (dec (chipz:decompress nil dstate chunk)) (pos 0))
             (loop for ty from 0 below rh by 64 for th = (min 64 (- rh ty)) do
               (loop for tx from 0 below rw by 64 for tw = (min 64 (- rw tx)) do
                 (let ((sub (aref dec pos))) (incf pos)
                   (flet ((cp () (prog1 (logior (ash (aref dec (+ pos 2)) 16) (ash (aref dec (+ pos 1)) 8) (aref dec pos)) (incf pos 3)))
                          (put (lx ly c) (let ((px (+ (* (+ ry ty ly) w) (+ rx tx lx)))) (when (< px (length cli)) (setf (aref cli px) c)))))
                     (cond
                       ((= sub 0) (dotimes (ly th) (dotimes (lx tw) (put lx ly (cp)))))
                       ((= sub 1) (let ((c (cp))) (dotimes (ly th) (dotimes (lx tw) (put lx ly c)))))
                       ((<= 2 sub 16)
                        (let ((pal (make-array sub)) (bpp (cond ((<= sub 2) 1) ((<= sub 4) 2) (t 4))))
                          (dotimes (k sub) (setf (aref pal k) (cp)))
                          (dotimes (ly th) (let ((acc 0) (nb 0))
                            (dotimes (lx tw) (when (< nb bpp) (setf acc (logior (ash acc 8) (aref dec pos)) nb (+ nb 8)) (incf pos))
                              (decf nb bpp) (put lx ly (aref pal (logand (ash acc (- nb)) (1- (ash 1 bpp))))) (setf acc (logand acc (1- (ash 1 nb)))))))))
                       (t (error "subenc ~a" sub)))))))))
          ((= enc 0) (dotimes (yy rh) (dotimes (xx rw) (let ((b (rn s 4))) (setf (aref cli (+ (* (+ ry yy) w) (+ rx xx))) (logior (ash (aref b 2) 16) (ash (aref b 1) 8) (aref b 0)))))))
          (t (error "enc ~x" enc)))))
    cli))
(defun save-png (cli w h path)
  (let* ((png (make-instance 'zpng:png :width w :height h :color-type :truecolor)) (d (zpng:data-array png)))
    (dotimes (y h) (dotimes (x w) (let ((p (aref cli (+ (* y w) x))))
      (setf (aref d y x 0) (ldb (byte 8 16) p) (aref d y x 1) (ldb (byte 8 8) p) (aref d y x 2) (ldb (byte 8 0) p)))))
    (zpng:write-png png path) path))
(defun ptr (s mask x y) (w8 s 5) (w8 s mask) (w16 s x) (w16 s y) (force-output s) (sleep 0.08))

;; Scan the viewport for a point that hit-tests to a link (link-at non-nil).
(defun find-link (pg)
  (let ((w (loom:page-width pg)) (vh (loom:page-viewport-height pg)))
    (loop for y from 2 below vh by 2 do
      (loop for x from 2 below w by 2 do
        (when (loom:link-at pg x y) (return-from find-link (values x y)))))
    nil))

(let* ((port 5971)
       (home (namestring (merge-pathnames "assets/home.html"
               (asdf:system-source-directory :loom))))
       (app (loom.glass:run-glass :start home :port port :width 900 :height 640 :background t)))
  (sleep 1.5)
  (let ((pg (loom.glass:glass-app-page app)))
    (format t "~&home title: ~s~%" (loom:page-title pg))
    (multiple-value-bind (lx ly) (find-link pg)
      (format t "about link at ~a,~a  href=~a~%" lx ly (and lx (loom:link-at pg lx ly)))
      (let ((s (connect port)))
        (multiple-value-bind (w h) (handshake s)
          (format t "vnc desktop: ~dx~d~%" w h)
          (let ((dstate (chipz:make-dstate 'chipz:zlib)))
            (save-png (read-frame s w h dstate) w h "/tmp/loom-home.png")
            (format t "home captured~%")
            ;; real RFB click on the link: move, press (button 1 = mask bit0), release
            (ptr s 0 lx ly) (ptr s 1 lx ly) (ptr s 0 lx ly)
            (sleep 1.5)                                 ; navigation + re-render
            (format t "now showing: ~s~%" (loom:page-title (loom.glass:glass-app-page app)))
            (save-png (read-frame s w h dstate) w h "/tmp/loom-about.png")
            (format t "about captured~%"))
          (ignore-errors (close s)))))))
(finish-output) (sb-ext:exit)
