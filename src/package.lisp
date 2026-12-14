;;;; src/package.lisp — Core package definition and conditions for Rhema

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-bsd-sockets))

(defpackage :rhema
  (:use :cl)
  (:export
   ;; Conditions
   #:rhema-error
   #:datalog-error
   #:unsafe-rule-error
   #:unstratifiable-program-error
   #:transaction-error
   #:json-parse-error

   ;; Store & Datalog
   #:store
   #:make-store
   #:*default-store*
   #:reset-default-store
   #:assert-fact
   #:retract-fact
   #:fact-present-p
   #:all-facts
   #:edb-facts
   #:idb-facts
   #:fact-count
   #:clear-facts
   #:clear-store
   #:rule
   #:rule-id
   #:rule-name
   #:rule-head
   #:rule-body
   #:add-rule
   #:remove-rule
   #:all-rules
   #:clear-rules
   #:stratifiable-p
   #:compute-strata
   #:evaluate
   #:query
   #:query-all
   #:explain
   #:format-explanation
   #:normalize-predicate
   #:predicate-name
   #:variable-p

   ;; Rollback & transactions
   #:transaction
   #:transaction-id
   #:transaction-name
   #:transaction-status
   #:begin-transaction
   #:commit-transaction
   #:rollback-transaction
   #:abort-transaction
   #:with-transaction
   #:active-transaction
   #:transaction-depth
   #:make-snapshot
   #:restore-snapshot
   #:store-journal
   #:clear-journal

   ;; Socket REPL server
   #:*default-socket-path*
   #:*default-server*
   #:rhema-server
   #:server-socket-path
   #:server-tcp-port
   #:server-running-p
   #:safe-eval
   #:expression-complete-p
   #:handle-client
   #:start-server
   #:stop-server
   #:eval-via-unix-socket
   #:eval-via-tcp

   ;; JSON & MCP stdio server
   #:*obsidian-exporter*
   #:*obsidian-importer*
   #:*dron-saver*
   #:*dron-loader*
   #:json-parse
   #:json-encode
   #:json-obj
   #:json-get
   #:mcp-server
   #:make-mcp-server
   #:mcp-server-store
   #:mcp-handle-message
   #:mcp-handle-line
   #:run-mcp-stdio))

(in-package :rhema)

(define-condition rhema-error (error)
  ((message :initarg :message :reader rhema-error-message :initform ""))
  (:report (lambda (c stream)
             (write-string (rhema-error-message c) stream)))
  (:documentation "Base condition for all Rhema errors."))

(define-condition datalog-error (rhema-error) ()
  (:documentation "Condition signalled for invalid Datalog rules or programs."))

(define-condition unsafe-rule-error (datalog-error)
  ((rule :initarg :rule :reader unsafe-rule-error-rule :initform nil)
   (variables :initarg :variables :reader unsafe-rule-error-variables :initform nil))
  (:documentation "Condition signalled when a rule has ungrounded head or negated variables."))

(define-condition unstratifiable-program-error (datalog-error)
  ((cycle :initarg :cycle :reader unstratifiable-program-error-cycle :initform nil))
  (:documentation "Condition signalled when Datalog rules contain a negative recursion cycle."))

(define-condition transaction-error (rhema-error) ()
  (:documentation "Condition signalled for invalid transaction operations."))

(define-condition json-parse-error (rhema-error)
  ((position :initarg :position :reader json-parse-error-position :initform nil))
  (:documentation "Condition signalled on malformed JSON input."))
