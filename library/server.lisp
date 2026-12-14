;;;; library/server.lisp — Backwards-compatible shim to :rhema socket server
;;;; Preserves :rhema-server package (start, stop, *socket-path*) for scripts/init.lisp.template
;;;; and scripts/sbcl-repl.sh. Falls back cleanly if loaded standalone without ASDF registry.

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-bsd-sockets)
  (unless (find-package :rhema)
    (let ((load-file (or *load-truename* *compile-file-truename*)))
      (when (and load-file (find-package :asdf))
        (let* ((dir (make-pathname :directory (pathname-directory load-file)
                                   :defaults load-file))
               (repo-root (merge-pathnames "../" dir))
               (asd (merge-pathnames "rhema.asd" repo-root)))
          (when (probe-file asd)
            (ignore-errors (funcall (find-symbol "LOAD-ASD" :asdf) asd))))))
    (when (and (find-package :asdf)
               (ignore-errors (funcall (find-symbol "FIND-SYSTEM" :asdf) :rhema nil)))
      (ignore-errors (funcall (find-symbol "LOAD-SYSTEM" :asdf) :rhema :verbose nil)))))

(defpackage :rhema-server
  (:use :cl)
  (:export #:start #:stop #:*socket-path*))

(in-package :rhema-server)

(defvar *socket-path* "/tmp/rhema.sock")
(defvar *server-thread* nil)
(defvar *server-socket* nil)
(defvar *eval-lock* #+sbcl (sb-thread:make-mutex :name "rhema-eval") #-sbcl nil)

(defun %rhema-loaded-p ()
  (find-package :rhema))

(defun %standalone-safe-eval (expr-string)
  #+sbcl
  (sb-thread:with-mutex (*eval-lock*)
    (handler-case
        (let* ((form (read-from-string expr-string))
               (result (handler-bind ((warning #'muffle-warning))
                         (eval form))))
          (format nil "~A" result))
      (end-of-file () "ERROR: incomplete expression")
      (error (c) (format nil "ERROR: ~A" c)))))

(defun %standalone-complete-p (string)
  (handler-case
      (progn (read-from-string string) t)
    (end-of-file () nil)
    (error () t)))

(defun %standalone-handle-client (socket)
  (let ((stream (sb-bsd-sockets:socket-make-stream socket
                                                   :input t
                                                   :output t
                                                   :buffering :line
                                                   :element-type 'character))
        (buffer ""))
    (handler-case
        (loop
          (let ((line (read-line stream nil nil)))
            (unless line
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) buffer)))
                (unless (string= trimmed "")
                  (let ((result (%standalone-safe-eval trimmed)))
                    (format stream "~%===RHEMA-BEGIN===~%~A~%===RHEMA-END===~%" result)
                    (force-output stream))))
              (return))
            (setf buffer
                  (if (string= buffer "")
                      line
                      (concatenate 'string buffer (string #\Newline) line)))
            (loop
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) buffer)))
                (when (string= trimmed "")
                  (setf buffer "")
                  (return))
                (if (%standalone-complete-p trimmed)
                    (handler-case
                        (multiple-value-bind (form pos) (read-from-string trimmed)
                          (declare (ignore form))
                          (let* ((expr (subseq trimmed 0 pos))
                                 (rest (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                    (subseq trimmed pos)))
                                 (result (%standalone-safe-eval expr)))
                            (format stream "~%===RHEMA-BEGIN===~%~A~%===RHEMA-END===~%" result)
                            (force-output stream)
                            (setf buffer rest)))
                      (error (c)
                        (format stream "~%===RHEMA-BEGIN===~%ERROR: ~A~%===RHEMA-END===~%" c)
                        (force-output stream)
                        (setf buffer "")
                        (return)))
                    (return))))))
      (error () nil))
    (handler-case (close stream) (error () nil))
    (handler-case (sb-bsd-sockets:socket-close socket) (error () nil))))

(defun start (&optional (path *socket-path*))
  "Start the Unix socket REPL server in a background thread."
  (setf *socket-path* path)
  (when (%rhema-loaded-p)
    (let ((running-fn (find-symbol "SERVER-RUNNING-P" :rhema))
          (default-sym (find-symbol "*DEFAULT-SERVER*" :rhema))
          (start-fn (find-symbol "START-SERVER" :rhema)))
      (when (and default-sym (symbol-value default-sym)
                 (funcall running-fn (symbol-value default-sym)))
        (format t "Rhema server already running on ~A~%" path)
        (return-from start nil))
      (funcall start-fn :socket-path path :tcp-port nil)
      (return-from start path)))
  ;; Standalone fallback when loaded outside ASDF
  (when (and *server-thread* (sb-thread:thread-alive-p *server-thread*))
    (format t "Rhema server already running on ~A~%" path)
    (return-from start nil))
  (when (probe-file path)
    (delete-file path))
  (setf *server-socket* (make-instance 'sb-bsd-sockets:local-socket :type :stream))
  (sb-bsd-sockets:socket-bind *server-socket* path)
  (sb-bsd-sockets:socket-listen *server-socket* 8)
  (ignore-errors (sb-ext:run-program "/bin/chmod" (list "600" path)))
  (setf *server-thread*
        (sb-thread:make-thread
         (lambda ()
           (loop
             (handler-case
                 (let ((client (sb-bsd-sockets:socket-accept *server-socket*)))
                   (sb-thread:make-thread
                    (lambda () (%standalone-handle-client client))
                    :name "rhema-client"))
               (error () (return)))))
         :name "rhema-server"))
  (format t "Rhema socket server started: ~A~%" path)
  path)

(defun stop ()
  "Stop the socket server."
  (when (%rhema-loaded-p)
    (let ((default-sym (find-symbol "*DEFAULT-SERVER*" :rhema))
          (stop-fn (find-symbol "STOP-SERVER" :rhema)))
      (when (and default-sym (symbol-value default-sym))
        (funcall stop-fn :server (symbol-value default-sym))
        (return-from stop t))))
  (when *server-thread*
    (handler-case (sb-thread:terminate-thread *server-thread*) (error () nil))
    (setf *server-thread* nil))
  (when *server-socket*
    (handler-case (sb-bsd-sockets:socket-close *server-socket*) (error () nil))
    (setf *server-socket* nil))
  (when (probe-file *socket-path*)
    (delete-file *socket-path*))
  (format t "Rhema socket server stopped.~%"))
