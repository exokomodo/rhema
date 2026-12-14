;;;; src/server.lisp — Unix domain & loopback TCP framing server preserving ===RHEMA-BEGIN/END===

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-bsd-sockets))

(in-package :rhema)

(defvar *default-socket-path* "/tmp/rhema.sock"
  "Default Unix domain socket path for the Rhema REPL server.")

(defvar *default-server* nil
  "Default active RHEMA-SERVER instance, if started.")

(defvar *server-eval-lock*
  #+sbcl (sb-thread:make-mutex :name "rhema-eval")
  #-sbcl nil)

(defstruct (rhema-server (:constructor %make-rhema-server))
  "Handle for a running Rhema Unix-domain and/or loopback TCP socket server."
  (socket-path nil)
  (tcp-host "127.0.0.1")
  (tcp-port nil)
  (unix-socket nil)
  (tcp-socket nil)
  (threads '())
  (running-p nil)
  (eval-lock #+sbcl (sb-thread:make-mutex :name "rhema-server-eval") #-sbcl nil)
  (store nil))

(defun server-socket-path (server)
  "Return the Unix socket path of SERVER, or NIL."
  (rhema-server-socket-path server))

(defun server-tcp-port (server)
  "Return the bound loopback TCP port of SERVER, or NIL."
  (rhema-server-tcp-port server))

(defun server-running-p (server)
  "Return T if SERVER is currently running."
  (and server (rhema-server-running-p server)))

(defun safe-eval (expr-string &key (lock *server-eval-lock*) store)
  "Evaluate Common Lisp expression EXPR-STRING safely, returning a result string.
Never signals; returns \"ERROR: ...\" on reader or evaluation errors."
  (flet ((do-eval ()
           (handler-case
               (let* ((*default-store* (or store *default-store*))
                      (form (read-from-string expr-string))
                      (result (handler-bind ((warning #'muffle-warning))
                                (eval form))))
                 (format nil "~A" result))
             (end-of-file ()
               "ERROR: incomplete expression")
             (error (c)
               (format nil "ERROR: ~A" c)))))
    #+sbcl
    (if lock
        (sb-thread:with-mutex (lock) (do-eval))
        (do-eval))
    #-sbcl
    (do-eval)))

(defun expression-complete-p (string)
  "Return T if STRING contains a complete readable s-expression."
  (handler-case
      (progn (read-from-string string) t)
    (end-of-file () nil)
    (error () t)))

(defun handle-client (socket &key (lock *server-eval-lock*) store)
  "Read lines from client SOCKET, accumulate complete s-expressions, evaluate,
and write ===RHEMA-BEGIN=== / ===RHEMA-END=== delimited results back."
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
                  (let ((result (safe-eval trimmed :lock lock :store store)))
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
                (if (expression-complete-p trimmed)
                    (handler-case
                        (multiple-value-bind (form pos)
                            (read-from-string trimmed)
                          (declare (ignore form))
                          (let* ((expr (subseq trimmed 0 pos))
                                 (rest (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                    (subseq trimmed pos)))
                                 (result (safe-eval expr :lock lock :store store)))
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

(defun %spawn-accept-loop (server listen-sock name)
  "Spawn a background thread accepting connections on LISTEN-SOCK."
  #+sbcl
  (sb-thread:make-thread
   (lambda ()
     (loop while (rhema-server-running-p server) do
       (handler-case
           (let ((client (sb-bsd-sockets:socket-accept listen-sock)))
             (when (rhema-server-running-p server)
               (sb-thread:make-thread
                (lambda ()
                  (handle-client client
                                 :lock (rhema-server-eval-lock server)
                                 :store (rhema-server-store server)))
                :name "rhema-client")))
         (error () (return)))))
   :name name))

(defun start-server (&key (socket-path *default-socket-path*)
                          (tcp-port nil)
                          (tcp-host "127.0.0.1")
                          (store *default-store*)
                          (quiet nil))
  "Start a Rhema socket server listening on Unix SOCKET-PATH and/or loopback TCP-PORT.
Pass TCP-PORT 0 to bind an ephemeral loopback port (inspect via SERVER-TCP-PORT).
Pass SOCKET-PATH NIL to disable the Unix domain socket.
Returns the RHEMA-SERVER instance."
  (when (and (null socket-path) (null tcp-port))
    (error 'rhema-error :message "start-server requires at least :socket-path or :tcp-port"))
  (let ((server (%make-rhema-server :socket-path socket-path
                                    :tcp-host tcp-host
                                    :tcp-port tcp-port
                                    :running-p t
                                    :store store)))
    (handler-case
        (progn
          (when socket-path
            (when (probe-file socket-path)
              (delete-file socket-path))
            (let ((usock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
              (sb-bsd-sockets:socket-bind usock socket-path)
              (sb-bsd-sockets:socket-listen usock 8)
              (ignore-errors (sb-ext:run-program "/bin/chmod" (list "600" (namestring socket-path))))
              (setf (rhema-server-unix-socket server) usock)
              (push (%spawn-accept-loop server usock "rhema-unix-accept")
                    (rhema-server-threads server))))
          (when tcp-port
            (let ((tsock (make-instance 'sb-bsd-sockets:inet-socket
                                        :type :stream
                                        :protocol :tcp))
                  (addr (sb-bsd-sockets:make-inet-address tcp-host)))
              (setf (sb-bsd-sockets:sockopt-reuse-address tsock) t)
              (sb-bsd-sockets:socket-bind tsock addr tcp-port)
              (sb-bsd-sockets:socket-listen tsock 8)
              (multiple-value-bind (_bound-addr bound-port)
                  (sb-bsd-sockets:socket-name tsock)
                (declare (ignore _bound-addr))
                (setf (rhema-server-tcp-port server) bound-port))
              (setf (rhema-server-tcp-socket server) tsock)
              (push (%spawn-accept-loop server tsock "rhema-tcp-accept")
                    (rhema-server-threads server))))
          (unless *default-server*
            (setf *default-server* server))
          (unless quiet
            (when socket-path
              (format t "Rhema Unix socket server started: ~A~%" socket-path))
            (when tcp-port
              (format t "Rhema TCP server started: ~A:~D~%"
                      tcp-host (rhema-server-tcp-port server))))
          server)
      (error (c)
        (ignore-errors (stop-server :server server :quiet t))
        (error c)))))

(defun stop-server (&key (server *default-server*) (quiet nil))
  "Stop SERVER (default *DEFAULT-SERVER*), closing sockets and cleaning up socket file."
  (unless server
    (return-from stop-server nil))
  (setf (rhema-server-running-p server) nil)
  (when (rhema-server-unix-socket server)
    (ignore-errors (sb-bsd-sockets:socket-close (rhema-server-unix-socket server)))
    (setf (rhema-server-unix-socket server) nil))
  (when (rhema-server-tcp-socket server)
    (ignore-errors (sb-bsd-sockets:socket-close (rhema-server-tcp-socket server)))
    (setf (rhema-server-tcp-socket server) nil))
  #+sbcl
  (dolist (th (rhema-server-threads server))
    (when (and th (sb-thread:thread-alive-p th))
      (ignore-errors (sb-thread:terminate-thread th))))
  (setf (rhema-server-threads server) nil)
  (let ((path (rhema-server-socket-path server)))
    (when (and path (probe-file path))
      (ignore-errors (delete-file path))))
  (when (eq server *default-server*)
    (setf *default-server* nil))
  (unless quiet
    (format t "Rhema socket server stopped.~%"))
  t)

(defun %read-delimited-response (stream)
  "Read ===RHEMA-BEGIN=== ... ===RHEMA-END=== blocks from STREAM."
  (let ((lines '())
        (capturing nil)
        (captured '()))
    (loop for line = (read-line stream nil nil)
          while line do
          (let ((trimmed (string-trim '(#\Space #\Return) line)))
            (cond
              ((string= trimmed "===RHEMA-BEGIN===")
               (setf capturing t))
              ((string= trimmed "===RHEMA-END===")
               (setf capturing nil)
               (push (format nil "~{~A~^~%~}" (nreverse captured)) lines)
               (setf captured '()))
              (capturing
               (push line captured)))))
    (if lines
        (values (format nil "~{~A~^~%~}" (nreverse lines)) nil)
        (values "ERROR: No delimited response from Rhema" t))))

(defun %send-and-read-socket (sock expression)
  "Write EXPRESSION to connected socket SOCK, shutdown write half, read delimited reply."
  (unwind-protect
       (let ((stream (sb-bsd-sockets:socket-make-stream sock
                                                        :input t
                                                        :output t
                                                        :buffering :line
                                                        :element-type 'character)))
         (unwind-protect
              (progn
                (write-string expression stream)
                (terpri stream)
                (force-output stream)
                (sb-bsd-sockets:socket-shutdown sock :direction :output)
                (%read-delimited-response stream))
           (ignore-errors (close stream))))
    (ignore-errors (sb-bsd-sockets:socket-close sock))))

(defun eval-via-unix-socket (socket-path expression)
  "Evaluate EXPRESSION on a Rhema Unix domain socket server at SOCKET-PATH.
Returns (values result-string error-p)."
  (handler-case
      (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (sb-bsd-sockets:socket-connect sock socket-path)
        (%send-and-read-socket sock expression))
    (error (c)
      (values (format nil "ERROR: ~A" c) t))))

(defun eval-via-tcp (host port expression)
  "Evaluate EXPRESSION on a Rhema TCP loopback server at HOST:PORT.
Returns (values result-string error-p)."
  (handler-case
      (let ((sock (make-instance 'sb-bsd-sockets:inet-socket
                                 :type :stream
                                 :protocol :tcp))
            (addr (sb-bsd-sockets:make-inet-address host)))
        (sb-bsd-sockets:socket-connect sock addr port)
        (%send-and-read-socket sock expression))
    (error (c)
      (values (format nil "ERROR: ~A" c) t))))
