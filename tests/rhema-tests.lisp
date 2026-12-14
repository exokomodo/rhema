;;;; tests/rhema-tests.lisp — Comprehensive unit & integration test suite for Rhema

(defpackage :rhema.tests
  (:nicknames :rhema/tests)
  (:use :cl)
  (:export #:run-tests))

(in-package :rhema.tests)

(defvar *test-passed* 0)
(defvar *test-failed* 0)
(defvar *test-failures* '())

(defmacro deftest (name &body body)
  `(defun ,name ()
     (handler-case
         (progn
           ,@body
           (incf *test-passed*)
           (format t "  [PASS] ~A~%" ',name)
           t)
       (error (c)
         (incf *test-failed*)
         (let ((msg (format nil "~A: ~A" ',name c)))
           (push msg *test-failures*)
           (format t "  [FAIL] ~A~%" msg))
         nil))))

(defun assert-true (cond &optional (msg "Assertion failed"))
  (unless cond
    (error "~A" msg)))

(defun assert-equal (expected actual &optional (msg "Values not EQUAL"))
  (unless (equal expected actual)
    (error "~A: expected ~S, got ~S" msg expected actual)))

(defmacro assert-signals (condition-type &body body)
  (let ((signalled (gensym "SIGNALLED")))
    `(let ((,signalled nil))
       (handler-case
           (progn ,@body)
         (,condition-type ()
           (setf ,signalled t)))
       (unless ,signalled
         (error "Expected condition ~S to be signalled" ',condition-type)))))

(defun %make-temp-dir (prefix)
  (let* ((base (uiop:temporary-directory))
         (name (format nil "~A-~D-~D/"
                       prefix
                       (get-universal-time)
                       (random 1000000)))
         (dir (merge-pathnames name base)))
    (uiop:ensure-all-directories-exist (list dir))
    dir))

(defun %delete-dir-tree (dir)
  (when (probe-file dir)
    (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                :validate t
                                :if-does-not-exist :ignore)))

;;; ============================================================
;;; 1. Stratified Datalog Tests
;;; ============================================================

(deftest test-datalog-assert-retract-and-normalization
  (let ((s (rhema:make-store)))
    (multiple-value-bind (tup added) (rhema:assert-fact s :edge "a" "b")
      (assert-equal '(:EDGE "a" "b") tup)
      (assert-true added))
    ;; Idempotent re-assert
    (multiple-value-bind (_tup added2) (rhema:assert-fact s 'edge "a" "b")
      (declare (ignore _tup))
      (assert-true (not added2)))
    (assert-true (rhema:fact-present-p s "edge" "a" "b"))
    (assert-equal 1 (rhema:fact-count s))
    ;; Retract
    (multiple-value-bind (_tup removed) (rhema:retract-fact s "EDGE" "a" "b")
      (declare (ignore _tup))
      (assert-true removed))
    (assert-true (not (rhema:fact-present-p s :edge "a" "b")))
    (assert-equal 0 (rhema:fact-count s))))

(deftest test-datalog-recursion-and-cycle-termination
  (let ((s (rhema:make-store)))
    (rhema:assert-fact s :edge "a" "b")
    (rhema:assert-fact s :edge "b" "c")
    (rhema:assert-fact s :edge "c" "d")
    ;; Cycle d -> a must terminate cleanly in semi-naive fixpoint
    (rhema:assert-fact s :edge "d" "a")
    (rhema:add-rule s '(path ?x ?y) '((edge ?x ?y)) :name "path-base")
    (rhema:add-rule s '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)) :name "path-rec")
    (multiple-value-bind (tuples bindings)
        (rhema:query s '(path "a" ?target))
      (assert-equal 4 (length tuples))
      (assert-equal '("a" "b" "c" "d")
                    (sort (mapcar (lambda (b) (cdr (assoc :?TARGET b))) bindings)
                          #'string<)))
    ;; Retraction invalidates derived facts
    (rhema:retract-fact s :edge "b" "c")
    (multiple-value-bind (tuples2 _b)
        (rhema:query s '(path "a" ?target))
      (declare (ignore _b))
      (assert-equal '((:PATH "a" "b")) tuples2))))

(deftest test-datalog-stratified-negation-and-builtins
  (let ((s (rhema:make-store)))
    (dolist (n '("a" "b" "c" "lonely"))
      (rhema:assert-fact s :node n))
    (rhema:assert-fact s :edge "a" "b")
    (rhema:assert-fact s :edge "b" "c")
    (rhema:assert-fact s :parent "p1" "x")
    (rhema:assert-fact s :parent "p1" "y")
    (rhema:add-rule s '(path ?x ?y) '((edge ?x ?y)))
    (rhema:add-rule s '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)))
    ;; Stratum 1: ground negation
    (rhema:add-rule s '(unreachable ?x ?y)
                    '((node ?x) (node ?y) (/= ?x ?y) (not (path ?x ?y))))
    ;; Stratum 1: existential wildcard negation
    (rhema:add-rule s '(isolated ?x)
                    '((node ?x) (not (edge ?x ?_)) (not (edge ?_ ?x))))
    ;; Stratum 2: depends on stratum 1
    (rhema:add-rule s '(non-isolated ?x)
                    '((node ?x) (not (isolated ?x))))
    ;; Built-in comparison
    (rhema:add-rule s '(sibling ?x ?y)
                    '((parent ?p ?x) (parent ?p ?y) (/= ?x ?y)))
    (assert-true (rhema:stratifiable-p s))
    (assert-equal '((:ISOLATED "lonely")) (rhema:query s '(isolated ?x)))
    (assert-equal '((:NON-ISOLATED "a") (:NON-ISOLATED "b") (:NON-ISOLATED "c"))
                  (rhema:query s '(non-isolated ?x)))
    (assert-true (rhema:fact-present-p s :unreachable "a" "lonely"))
    (assert-true (not (rhema:fact-present-p s :unreachable "a" "c")))
    (assert-equal '((:SIBLING "x" "y") (:SIBLING "y" "x"))
                  (rhema:query s '(sibling ?a ?b)))
    ;; Conjunctive query
    (assert-equal '(("a" "b") ("b" "c"))
                  (rhema:query-all s '((edge ?x ?y) (not (isolated ?y)))
                                   :select '(?x ?y)))))

(deftest test-datalog-safety-and-stratification-errors
  (let ((s (rhema:make-store)))
    (assert-signals rhema:unsafe-rule-error
      (rhema:add-rule s '(bad ?x) '((edge ?y ?z))))
    (assert-signals rhema:unsafe-rule-error
      (rhema:add-rule s '(bad ?x) '((node ?y) (not (edge ?x ?y)))))
    ;; Negative cycle is unstratifiable
    (rhema:assert-fact s :base "1")
    (rhema:add-rule s '(p ?x) '((base ?x) (not (q ?x))))
    (rhema:add-rule s '(q ?x) '((base ?x) (not (p ?x))))
    (assert-true (not (rhema:stratifiable-p s)))
    (assert-signals rhema:unstratifiable-program-error
      (rhema:evaluate s))))

(deftest test-datalog-explain-provenance
  (let ((s (rhema:make-store)))
    (rhema:assert-fact s :edge "a" "b")
    (rhema:assert-fact s :edge "b" "c")
    (rhema:add-rule s '(path ?x ?y) '((edge ?x ?y)) :name :base-path)
    (rhema:add-rule s '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)) :name :step-path)
    (let ((edb-exp (rhema:explain s :edge "a" "b"))
          (idb-exp (rhema:explain s :path "a" "c"))
          (missing (rhema:explain s :path "c" "a")))
      (assert-equal :edb (getf edb-exp :source))
      (assert-equal :idb (getf idb-exp :source))
      (assert-equal :step-path (getf idb-exp :rule))
      (assert-equal 2 (length (getf idb-exp :premises)))
      (assert-true (null missing))
      (assert-true (search "step-path" (rhema:format-explanation idb-exp) :test #'char-equal)))))

;;; ============================================================
;;; 2. Rollback & Transactions Tests
;;; ============================================================

(deftest test-rollback-transactions-and-nesting
  (let ((s (rhema:make-store)))
    (rhema:assert-fact s :edge "a" "b")
    (rhema:add-rule s '(path ?x ?y) '((edge ?x ?y)))
    ;; Rolled-back transaction restores exact EDB & removes temp rules
    (rhema:begin-transaction s :name "tx1")
    (rhema:assert-fact s :edge "b" "c")
    (rhema:retract-fact s :edge "a" "b")
    (rhema:add-rule s '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)))
    (assert-true (rhema:fact-present-p s :edge "b" "c"))
    (assert-true (not (rhema:fact-present-p s :edge "a" "b")))
    (rhema:rollback-transaction s)
    (assert-true (rhema:fact-present-p s :edge "a" "b"))
    (assert-true (not (rhema:fact-present-p s :edge "b" "c")))
    (assert-equal 1 (length (rhema:all-rules s)))
    ;; Nested transactions: inner commit folds into outer; outer rollback reverts both
    (rhema:with-transaction (s :name "outer")
      (rhema:assert-fact s :edge "b" "c")
      (rhema:with-transaction (s :name "inner-ok")
        (rhema:assert-fact s :edge "c" "d"))
      (assert-true (rhema:fact-present-p s :edge "c" "d"))
      ;; Inner abort only reverts inner-abort
      (ignore-errors
        (rhema:with-transaction (s :name "inner-fail")
          (rhema:assert-fact s :edge "d" "e")
          (error "boom")))
      (assert-true (not (rhema:fact-present-p s :edge "d" "e")))
      (assert-true (rhema:fact-present-p s :edge "c" "d"))
      (rhema:rollback-transaction s))
    (assert-true (not (rhema:fact-present-p s :edge "b" "c")))
    (assert-true (not (rhema:fact-present-p s :edge "c" "d")))))

(deftest test-with-transaction-commit-snapshot-and-journal
  (let ((s (rhema:make-store)))
    (rhema:assert-fact s :node "n1")
    (let ((snap (rhema:make-snapshot s)))
      (rhema:with-transaction (s :name "commit-me")
        (rhema:assert-fact s :node "n2")
        (rhema:assert-fact s :node "n3"))
      (assert-equal 3 (rhema:fact-count s))
      (let ((journal (rhema:store-journal s)))
        (assert-equal 3 (length journal))
        (assert-equal "commit-me" (getf (second journal) :tx)))
      ;; Aborted transaction must not pollute journal
      (ignore-errors
        (rhema:with-transaction (s :name "abort-me")
          (rhema:assert-fact s :node "n4")
          (error "fail")))
      (assert-equal 3 (rhema:fact-count s))
      (assert-equal 3 (length (rhema:store-journal s)))
      ;; Snapshot restore
      (rhema:restore-snapshot s snap)
      (assert-equal '((:NODE "n1")) (rhema:edb-facts s)))))

;;; ============================================================
;;; 3. Socket Server Loopback & Backwards-Compat Shim Tests
;;; ============================================================

(deftest test-socket-server-tcp-and-unix-loopback
  (let* ((s (rhema:make-store))
         (sock-path (format nil "/tmp/rhema-t-~D-~D.sock"
                            (mod (get-universal-time) 100000) (random 100000)))
         (srv (rhema:start-server :socket-path sock-path :tcp-port 0 :store s :quiet t)))
    (unwind-protect
         (let ((port (rhema:server-tcp-port srv)))
           (assert-true (and (integerp port) (plusp port)) "Expected ephemeral TCP port")
           (assert-true (rhema:server-running-p srv))
           ;; TCP loopback single + multiline + store mutation + error handling
           (multiple-value-bind (res err) (rhema:eval-via-tcp "127.0.0.1" port "(+ 20 22)")
             (assert-true (not err))
             (assert-equal "42" res))
           (multiple-value-bind (res err)
               (rhema:eval-via-tcp "127.0.0.1" port
                                   "(progn
                                      (rhema:assert-fact rhema:*default-store* :edge \"x\" \"y\")
                                      (rhema:fact-count rhema:*default-store*))")
             (assert-true (not err))
             (assert-equal "1" res))
           (multiple-value-bind (res err) (rhema:eval-via-tcp "127.0.0.1" port "(/ 1 0)")
             (assert-true (not err))
             (assert-true (search "ERROR:" res)))
           ;; Unix domain socket loopback against shared store state
           (multiple-value-bind (res err)
               (rhema:eval-via-unix-socket sock-path
                                           "(rhema:fact-present-p rhema:*default-store* :edge \"x\" \"y\")")
             (assert-true (not err))
             (assert-true (string-equal "T" res))))
      (rhema:stop-server :server srv :quiet t)
      (when (probe-file sock-path)
        (delete-file sock-path)))))

(deftest test-legacy-library-server-shim
  (let* ((asd-path (asdf:system-source-file (asdf:find-system :rhema)))
         (shim-path (merge-pathnames "library/server.lisp"
                                     (make-pathname :directory (pathname-directory asd-path)))))
    (assert-true (probe-file shim-path) "library/server.lisp must exist")
    (load shim-path)
    (let ((pkg (find-package :rhema-server)))
      (assert-true pkg "Package :rhema-server must exist")
      (assert-true (fboundp (find-symbol "START" pkg)))
      (assert-true (fboundp (find-symbol "STOP" pkg)))
      (assert-true (boundp (find-symbol "*SOCKET-PATH*" pkg))))))

;;; ============================================================
;;; 4. Obsidian Vault Exporter Tests
;;; ============================================================

(deftest test-obsidian-vault-export
  (let ((s (rhema:make-store))
        (out-dir (%make-temp-dir "rhema-obsidian-test")))
    (unwind-protect
         (progn
           (rhema:assert-fact s :person "Alice")
           (rhema:assert-fact s :person "Bob")
           (rhema:assert-fact s :tag "Alice" "researcher")
           (rhema:assert-fact s :prop "Alice" "role" "architect")
           (rhema:assert-fact s :knows "Alice" "Bob")
           (rhema:assert-fact s :knows "Bob" "Carol")
           (rhema:add-rule s '(connected ?x ?y) '((knows ?x ?y)))
           (rhema:add-rule s '(connected ?x ?z) '((connected ?x ?y) (knows ?y ?z)))
           (let* ((summary (rhema.obsidian:export-obsidian-vault s out-dir :vault-name "Test Graph"))
                  (alice-file (merge-pathnames "Alice.md" out-dir))
                  (bob-file (merge-pathnames "Bob.md" out-dir))
                  (carol-file (merge-pathnames "Carol.md" out-dir))
                  (index-file (merge-pathnames "_index.md" out-dir)))
             (assert-equal 3 (getf summary :entity-count))
             (assert-true (probe-file alice-file))
             (assert-true (probe-file bob-file))
             (assert-true (probe-file carol-file))
             (assert-true (probe-file index-file))
             (let ((alice-md (uiop:read-file-string alice-file))
                   (index-md (uiop:read-file-string index-file)))
               (assert-true (search "---" alice-md))
               (assert-true (search "role: \"architect\"" alice-md))
               (assert-true (search "rhema/person" alice-md))
               (assert-true (search "researcher" alice-md))
               (assert-true (search "[[Bob]]" alice-md))
               (assert-true (search "[[Carol]] *(inferred)*" alice-md))
               (assert-true (search "# Test Graph — Index" index-md))
               (assert-true (search "[[Alice]]" index-md))
               (assert-true (search "**connected**" index-md)))))
      (%delete-dir-tree out-dir))))

;;; ============================================================
;;; 5. Clython Bridge Tests
;;; ============================================================

(deftest test-clython-bridge-safe-and-functional
  (let ((s (rhema:make-store)))
    ;; Registration hook never hard-crashes even when Clython isn't present
    (rhema.clython:register-rhema-module :store s)
    (let ((status (rhema.clython:bridge-status)))
      (assert-true (listp status))
      (assert-true (member :clython-loaded-p status)))
    (multiple-value-bind (ok diag) (rhema.clython:ensure-clython :store s :quiet t)
      (assert-true (stringp diag))
      (if ok
          ;; Live Clython integration when :clython + :cl-ppcre are available
          (multiple-value-bind (_v env)
              (rhema.clython:eval-python
               "import rhema
rhema.assert_fact('edge', 'py1', 'py2')
rhema.assert_fact('edge', 'py2', 'py3')
rhema.add_rule(['path', '?x', '?y'], ['edge', '?x', '?y'])
rhema.add_rule(['path', '?x', '?z'], ['path', '?x', '?y'], ['edge', '?y', '?z'])"
               :store s)
            (declare (ignore _v))
            (let ((qres (rhema.clython:eval-python
                         "rhema.query('path', 'py1', '?dest')"
                         :store s :env env :expression-p t)))
              (assert-equal '(("path" "py1" "py2") ("path" "py1" "py3")) qres))
            ;; Python transaction rollback
            (rhema.clython:eval-python
             "rhema.begin_transaction('pytx')
rhema.assert_fact('edge', 'py3', 'py4')
rhema.rollback()"
             :store s :env env)
            (assert-true (not (rhema:fact-present-p s :edge "py3" "py4"))))
          ;; Clean error when unavailable
          (assert-signals rhema.clython:clython-unavailable-error
            (rhema.clython:eval-python "1 + 1" :store s :expression-p t))))))

;;; ============================================================
;;; 6. Zero-Dep JSON & End-to-End MCP Server Tests
;;; ============================================================

(deftest test-json-parser-and-emitter
  (let* ((input "{\"name\":\"rhema\",\"count\":42,\"ratio\":1.5,\"ok\":true,\"no\":false,\"empty\":[],\"nil\":null,\"nested\":[[\"edge\",\"a\",\"b\"]],\"u\":\"\\u0041\\n\"}")
         (parsed (rhema:json-parse input)))
    (assert-equal "rhema" (rhema:json-get parsed "name"))
    (assert-equal 42 (rhema:json-get parsed "count"))
    (assert-equal 1.5d0 (rhema:json-get parsed "ratio"))
    (assert-equal t (rhema:json-get parsed "ok"))
    (assert-equal :false (rhema:json-get parsed "no"))
    (assert-equal nil (rhema:json-get parsed "empty"))
    (assert-equal :null (rhema:json-get parsed "nil"))
    (assert-equal '(("edge" "a" "b")) (rhema:json-get parsed "nested"))
    (assert-equal (format nil "A~%") (rhema:json-get parsed "u"))
    ;; Round-trip re-parse
    (let ((reparsed (rhema:json-parse (rhema:json-encode parsed))))
      (assert-equal '(("edge" "a" "b")) (rhema:json-get reparsed "nested"))
      (assert-equal :false (rhema:json-get reparsed "no"))
      (assert-equal :null (rhema:json-get reparsed "nil"))))
  (assert-signals rhema:json-parse-error
    (rhema:json-parse "{bad json}")))

(deftest test-mcp-stdio-end-to-end
  (let* ((out-dir (%make-temp-dir "rhema-mcp-obsidian"))
         (out-dir-str (namestring out-dir)))
    (unwind-protect
         (let* ((requests
                  (list
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 1 "method" "initialize"
                                    "params" (rhema:json-obj "protocolVersion" "2024-11-05")))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "method" "notifications/initialized"))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 2 "method" "tools/list"))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 3 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_assert"
                                                             "arguments" (rhema:json-obj "predicate" "edge"
                                                                                         "args" '("a" "b")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 4 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_assert"
                                                             "arguments" (rhema:json-obj "predicate" "edge"
                                                                                         "args" '("b" "c")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 5 "method" "tools/call"
                                    "params" (rhema:json-obj
                                              "name" "rhema_add_rule"
                                              "arguments" (rhema:json-obj
                                                           "name" "reach"
                                                           "head" (rhema:json-obj "predicate" "reach"
                                                                                  "args" '("?x" "?y"))
                                                           "body" (list (rhema:json-obj "predicate" "edge"
                                                                                        "args" '("?x" "?y")))))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 6 "method" "tools/call"
                                    "params" (rhema:json-obj
                                              "name" "rhema_add_rule"
                                              "arguments" (rhema:json-obj
                                                           "name" "reach-step"
                                                           "head" (rhema:json-obj "predicate" "reach"
                                                                                  "args" '("?x" "?z"))
                                                           "body" (list (rhema:json-obj "predicate" "reach"
                                                                                        "args" '("?x" "?y"))
                                                                        (rhema:json-obj "predicate" "edge"
                                                                                        "args" '("?y" "?z")))))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 7 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_query"
                                                             "arguments" (rhema:json-obj "predicate" "reach"
                                                                                         "args" '("a" "?to")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 8 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_explain"
                                                             "arguments" (rhema:json-obj "predicate" "reach"
                                                                                         "args" '("a" "c")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 9 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_transaction"
                                                             "arguments" (rhema:json-obj "action" "begin"
                                                                                         "name" "mcp-tx"))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 10 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_assert"
                                                             "arguments" (rhema:json-obj "predicate" "edge"
                                                                                         "args" '("c" "temp")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 11 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_transaction"
                                                             "arguments" (rhema:json-obj "action" "rollback"))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 12 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_query"
                                                             "arguments" (rhema:json-obj "predicate" "reach"
                                                                                         "args" '("a" "?to")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 13 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_export_obsidian"
                                                             "arguments" (rhema:json-obj "output_dir" out-dir-str))))))
                (input-str (format nil "~{~A~%~}" requests))
                (output-str
                  (with-input-from-string (in input-str)
                    (with-output-to-string (out)
                      (rhema:run-mcp-stdio :input in
                                           :output out
                                           :error-output (make-broadcast-stream)
                                           :store (rhema:make-store)))))
                (lines (remove-if (lambda (l) (string= l ""))
                                  (uiop:split-string output-str :separator '(#\Newline))))
                (responses (mapcar #'rhema:json-parse lines)))
           ;; 14 input lines minus 1 notification = 13 responses
           (assert-equal 13 (length responses))
           ;; id 1: initialize
           (assert-equal "2024-11-05"
                         (rhema:json-get (rhema:json-get (nth 0 responses) "result") "protocolVersion"))
           ;; id 2: tools/list (notifications/initialized produced no response!)
           (assert-equal 2 (rhema:json-get (nth 1 responses) "id"))
           (assert-equal 7 (length (rhema:json-get (rhema:json-get (nth 1 responses) "result") "tools")))
           ;; id 7: reach("a", ?to) -> ("a","b"), ("a","c")
           (let* ((q7-text (rhema:json-get
                            (first (rhema:json-get (rhema:json-get (nth 6 responses) "result") "content"))
                            "text"))
                  (q7-data (rhema:json-parse q7-text)))
             (assert-equal 2 (rhema:json-get q7-data "count")))
           ;; id 8: explain reach("a", "c")
           (let* ((e8-text (rhema:json-get
                            (first (rhema:json-get (rhema:json-get (nth 7 responses) "result") "content"))
                            "text"))
                  (e8-data (rhema:json-parse e8-text)))
             (assert-equal t (rhema:json-get e8-data "present")))
           ;; id 12: after rollback, reach("a", ?to) still count = 2 (not 3)
           (let* ((q12-text (rhema:json-get
                             (first (rhema:json-get (rhema:json-get (nth 11 responses) "result") "content"))
                             "text"))
                  (q12-data (rhema:json-parse q12-text)))
             (assert-equal 2 (rhema:json-get q12-data "count")))
           ;; id 13: obsidian export wrote _index.md & entity files
           (assert-true (probe-file (merge-pathnames "_index.md" out-dir)))
           (assert-true (probe-file (merge-pathnames "a.md" out-dir))))
      (%delete-dir-tree out-dir))))

;;; ============================================================
;;; Runner
;;; ============================================================

(defun run-tests (&key (error-on-fail t))
  "Run all Rhema unit and integration tests."
  (setf *test-passed* 0
        *test-failed* 0
        *test-failures* '())
  (format t "~%=== Running Rhema Test Suite ===~%")
  (test-datalog-assert-retract-and-normalization)
  (test-datalog-recursion-and-cycle-termination)
  (test-datalog-stratified-negation-and-builtins)
  (test-datalog-safety-and-stratification-errors)
  (test-datalog-explain-provenance)
  (test-rollback-transactions-and-nesting)
  (test-with-transaction-commit-snapshot-and-journal)
  (test-socket-server-tcp-and-unix-loopback)
  (test-legacy-library-server-shim)
  (test-obsidian-vault-export)
  (test-clython-bridge-safe-and-functional)
  (test-json-parser-and-emitter)
  (test-mcp-stdio-end-to-end)
  (format t "~%=== Summary: ~D passed, ~D failed ===~%"
          *test-passed* *test-failed*)
  (when (and error-on-fail (plusp *test-failed*))
    (error "Rhema test suite failed (~D failures):~%~{  - ~A~%~}"
           *test-failed* (nreverse *test-failures*)))
  (zerop *test-failed*))
