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

(deftest test-obsidian-vault-import-and-reachability
  (let ((vault-dir (%make-temp-dir "rhema-obsidian-import"))
        (roundtrip-dir (%make-temp-dir "rhema-obsidian-rt")))
    (unwind-protect
         (progn
           ;; Create hidden dir & _index.md (both must be skipped), plus nested notes
           (let ((hidden-dir (merge-pathnames ".obsidian/" vault-dir))
                 (trash-dir (merge-pathnames ".trash/" vault-dir))
                 (sub-dir (merge-pathnames "projects/" vault-dir)))
             (uiop:ensure-all-directories-exist (list hidden-dir trash-dir sub-dir))
             (with-open-file (s (merge-pathnames "app.md" hidden-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string "# Hidden" s))
             (with-open-file (s (merge-pathnames "old.md" trash-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string "# Trash" s))
             (with-open-file (s (merge-pathnames "_index.md" vault-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string "---\ntitle: \"MOC\"\n---\n- [[Alpha]]\n" s))
             (with-open-file (s (merge-pathnames "Alpha.md" vault-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (format s "---~%title: \"Alpha Note\"~%tags:~%  - \"research\"~%  - lisp~%priority: 10~%weight: 1.5~%active: true~%---~%~%# Alpha~%~%See [[Beta|Beta Alias]] and [[Gamma#Section|G]].~%```~%[[IgnoredInFence]]~%```~%Also inline #graph-theory note.~%"))
             (with-open-file (s (merge-pathnames "Beta.md" sub-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (format s "---~%title: \"Beta Note\"~%tags: [engineering, \"graph-db\"]~%status: \"active\"~%archived: false~%---~%~%Links to [[projects/Gamma]] and [[Delta]].~%"))
             (with-open-file (s (merge-pathnames "Gamma.md" sub-dir)
                                :direction :output :if-exists :supersede :external-format :utf-8)
               (format s "# Gamma Heading~%~%No outgoing links.~%")))
           (multiple-value-bind (imp summary)
               (rhema.obsidian:import-vault vault-dir)
             (assert-equal 3 (getf summary :note-count))
             (assert-true (rhema:fact-present-p imp :note "Alpha" "Alpha Note"))
             (assert-true (rhema:fact-present-p imp :note "projects/Beta" "Beta Note"))
             (assert-true (rhema:fact-present-p imp :note "projects/Gamma" "Gamma Heading"))
             (assert-true (not (rhema:fact-present-p imp :note "_index" "MOC")))
             (assert-true (rhema:fact-present-p imp :note-tag "Alpha" "research"))
             (assert-true (rhema:fact-present-p imp :note-tag "Alpha" "lisp"))
             (assert-true (rhema:fact-present-p imp :note-tag "Alpha" "graph-theory"))
             (assert-true (rhema:fact-present-p imp :note-tag "projects/Beta" "engineering"))
             (assert-true (rhema:fact-present-p imp :note-tag "projects/Beta" "graph-db"))
             (assert-true (rhema:fact-present-p imp :note-prop "Alpha" "priority" 10))
             (assert-true (rhema:fact-present-p imp :note-prop "Alpha" "weight" 1.5d0))
             (assert-true (rhema:fact-present-p imp :note-prop "Alpha" "active" t))
             (assert-true (rhema:fact-present-p imp :note-prop "projects/Beta" "status" "active"))
             (assert-true (rhema:fact-present-p imp :note-prop "projects/Beta" "archived" :false))
             (assert-true (rhema:fact-present-p imp :links-to "Alpha" "projects/Beta"))
             (assert-true (rhema:fact-present-p imp :links-to "Alpha" "projects/Gamma"))
             (assert-true (rhema:fact-present-p imp :links-to "projects/Beta" "projects/Gamma"))
             (assert-true (rhema:fact-present-p imp :links-to "projects/Beta" "Delta"))
             (assert-true (not (rhema:fact-present-p imp :links-to "Alpha" "IgnoredInFence"))))

           ;; End-to-end export-obsidian-vault -> import-obsidian-vault -> Datalog reachability
           (let ((src-store (rhema:make-store))
                 (dst-store (rhema:make-store)))
             (rhema:assert-fact src-store :person "Alice")
             (rhema:assert-fact src-store :person "Bob")
             (rhema:assert-fact src-store :person "Carol")
             (rhema:assert-fact src-store :knows "Alice" "Bob")
             (rhema:assert-fact src-store :knows "Bob" "Carol")
             (rhema:add-rule src-store '(connected ?x ?y) '((knows ?x ?y)))
             (rhema:add-rule src-store '(connected ?x ?z) '((connected ?x ?y) (knows ?y ?z)))
             (rhema.obsidian:export-obsidian-vault src-store roundtrip-dir :vault-name "Roundtrip")
             (rhema.obsidian:import-obsidian-vault roundtrip-dir dst-store)
             (rhema:add-rule dst-store '(reach ?x ?y) '((links-to ?x ?y)))
             (rhema:add-rule dst-store '(reach ?x ?z) '((reach ?x ?y) (links-to ?y ?z)))
             (multiple-value-bind (tuples _b)
                 (rhema:query dst-store '(reach "Alice" ?dest))
               (declare (ignore _b))
               (assert-equal '((:REACH "Alice" "Bob") (:REACH "Alice" "Carol")) tuples))
             ;; Directed edges must NOT reverse through ## Incoming sections
             (assert-true (null (rhema:query dst-store '(reach "Carol" ?dest))))))
      (%delete-dir-tree vault-dir)
      (%delete-dir-tree roundtrip-dir))))

;;; ============================================================
;;; 4b. DRON Parser, Formatter & Store Persistence Tests
;;; ============================================================

(deftest test-dron-parser-and-formatter-roundtrip
  (let* ((sample "; header comment
(nil #t #f () 0 42 -7 0xff -0x10 9223372036854775807 -9223372036854775808 1.0 -0.5 1e-3 \"hello\\n\\r\\t\\0\\\"\\\\\\x7f\" #x\"deadbeef\" #x\"\" foo -> + - t :kw :false @hero/1 ^Entity {:id @hero :hp 100 :a \"first\" :a \"second\"} #Vec2 (1.0 2.0))")
         (parsed (rhema.dron:dron-parse sample)))
    (assert-true (listp parsed))
    (assert-equal 27 (length parsed))
    (assert-true (rhema.dron:dron-nil-p (nth 0 parsed)))
    (assert-equal t (nth 1 parsed))
    (assert-true (rhema.dron:dron-false-p (nth 2 parsed)))
    (assert-equal nil (nth 3 parsed))
    (assert-equal 0 (nth 4 parsed))
    (assert-equal 42 (nth 5 parsed))
    (assert-equal -7 (nth 6 parsed))
    (assert-equal 255 (nth 7 parsed))
    (assert-equal -16 (nth 8 parsed))
    (assert-equal 9223372036854775807 (nth 9 parsed))
    (assert-equal -9223372036854775808 (nth 10 parsed))
    (assert-equal 1.0d0 (nth 11 parsed))
    (assert-equal -0.5d0 (nth 12 parsed))
    (assert-equal 0.001d0 (nth 13 parsed))
    (assert-equal (format nil "hello~%~C~C~C\"\\~C"
                          #\Return #\Tab (code-char 0) (code-char #x7f))
                  (nth 14 parsed))
    (assert-true (rhema.dron:dron-bytes-p (nth 15 parsed)))
    (assert-equal '(222 173 190 239) (coerce (nth 15 parsed) 'list))
    (assert-equal 0 (length (nth 16 parsed)))
    (assert-true (rhema.dron:dron-symbol-p (nth 17 parsed)))
    (assert-equal "foo" (rhema.dron:dron-symbol-name (nth 17 parsed)))
    (assert-equal "->" (rhema.dron:dron-symbol-name (nth 18 parsed)))
    (assert-equal "t" (rhema.dron:dron-symbol-name (nth 21 parsed)))
    (assert-true (rhema.dron:dron-keyword-p (nth 22 parsed)))
    (assert-equal "kw" (rhema.dron:dron-keyword-name (nth 22 parsed)))
    (assert-equal "false" (rhema.dron:dron-keyword-name (nth 23 parsed)))
    (assert-true (rhema.dron:dron-ref-p (nth 24 parsed)))
    (assert-equal "hero/1" (rhema.dron:dron-ref-name (nth 24 parsed)))
    (let ((ent (nth 25 parsed))
          (vec (nth 26 parsed)))
      ;; Wait: 28 items: 0..27 -> index 25 is ^Entity, index 26 is #Vec2
      (assert-true (rhema.dron:dron-tagged-p ent))
      (assert-equal "Entity" (rhema.dron:dron-tagged-tag ent))
      (let ((m (rhema.dron:dron-tagged-value ent)))
        (assert-true (rhema.dron:dron-map-p m))
        (assert-equal 3 (length (rhema.dron:dron-map-entries m)))
        (assert-equal "second" (rhema.dron:dron-map-get m :a)))
      (assert-true (rhema.dron:dron-tagged-p vec))
      (assert-equal "Vec2" (rhema.dron:dron-tagged-tag vec))
      (assert-equal '(1.0d0 2.0d0) (rhema.dron:dron-tagged-value vec)))
    ;; Compact and pretty formatter round-trip
    (dolist (pretty-flag '(nil t))
      (let* ((formatted (rhema.dron:dron-format parsed :pretty pretty-flag))
             (reparsed (rhema.dron:dron-parse formatted)))
        (assert-true (rhema.dron:dron-equal parsed reparsed)
                     (format nil "Round-trip failed (pretty=~S)" pretty-flag))))
    ;; CL interop helpers
    (let ((cl-val (rhema.dron:dron->cl (rhema.dron:dron-parse "{:a 1 :b (#t #f \"hi\")}"))))
      (assert-equal 1 (gethash :a cl-val))
      (assert-equal '(t nil "hi") (gethash :b cl-val)))
    ;; Negative zero preservation, map order preservation, plain CL formatting
    (let ((neg-zero (rhema.dron:dron-parse "-0.0")))
      (assert-true (minusp (float-sign neg-zero)))
      (assert-equal "-0.0" (rhema.dron:dron-format neg-zero)))
    (assert-equal "(:a 1 :b \"x\")" (rhema.dron:dron-format '(:a 1 :b "x")))
    (assert-equal "{:z 1 :a 2}"
                  (rhema.dron:dron-format (rhema.dron:dron-parse "{:z 1 :a 2}"))))

  ;; Depth limit check (> 128)
  (let ((deep (with-output-to-string (out)
                (dotimes (i 140) (declare (ignorable i)) (write-char #\( out))
                (write-char #\1 out)
                (dotimes (i 140) (declare (ignorable i)) (write-char #\) out)))))
    (assert-signals rhema.dron:dron-parse-error
      (rhema.dron:dron-parse deep)))

  ;; Syntax & overflow error cases
  (dolist (bad '("" "   ; only comment\n" "\"unterminated" "\"bad\\q\"" "\"bad\\x1\""
                 "#z" "#t1" "#x\"abc\"" "#x\"zz\"" "#x\"aa" "(" "(1 2" "{" "{:a}"
                 ")" "}" ":" "@" "^" "^Tag" "123abc" "12." "1e" "0x"
                 "9223372036854775808" "-9223372036854775809" "1e500" "1 2"))
    (assert-signals rhema.dron:dron-parse-error
      (rhema.dron:dron-parse bad))))

(deftest test-dron-store-save-and-load
  (let* ((s1 (rhema:make-store))
         (tmp-dir (%make-temp-dir "rhema-dron-store"))
         (dron-path (merge-pathnames "knowledge.dron" tmp-dir)))
    (unwind-protect
         (progn
           (rhema:assert-fact s1 :node "a")
           (rhema:assert-fact s1 :node "b")
           (rhema:assert-fact s1 :node "c")
           (rhema:assert-fact s1 :node "lonely")
           (rhema:assert-fact s1 :edge "a" "b")
           (rhema:assert-fact s1 :edge "b" "c")
           (rhema:assert-fact s1 :meta "a" 42 1.5d0 t nil :false)
           (rhema:add-rule s1 '(path ?x ?y) '((edge ?x ?y)) :name :base-path)
           (rhema:add-rule s1 '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)) :name :step-path)
           (rhema:add-rule s1 '(isolated ?x)
                           '((node ?x) (not (edge ?x ?_)) (not (edge ?_ ?x)))
                           :name "isolated-rule")
           ;; In-memory string round-trip
           (let* ((dron-text (rhema.dron:store->dron s1))
                  (s2 (rhema.dron:dron->store dron-text)))
             (assert-equal (rhema:edb-facts s1) (rhema:edb-facts s2))
             (assert-equal (length (rhema:all-rules s1)) (length (rhema:all-rules s2)))
             (assert-equal (rhema:query s1 '(path "a" ?to))
                           (rhema:query s2 '(path "a" ?to)))
             (assert-equal (rhema:query s1 '(isolated ?x))
                           (rhema:query s2 '(isolated ?x))))
           ;; File save-store-dron / load-store-dron round-trip
           (rhema.dron:save-store-dron s1 dron-path)
           (assert-true (probe-file dron-path))
           (let ((s3 (rhema:make-store)))
             (rhema:assert-fact s3 :stale "should-be-cleared")
             (rhema.dron:load-store-dron dron-path s3)
             (assert-true (not (rhema:fact-present-p s3 :stale "should-be-cleared")))
             (assert-equal (rhema:edb-facts s1) (rhema:edb-facts s3))
             (assert-equal '((:PATH "a" "b") (:PATH "a" "c"))
                           (rhema:query s3 '(path "a" ?to)))
             (let ((exp (rhema:explain s3 :path "a" "c")))
               (assert-equal :idb (getf exp :source))
               (assert-equal :step-path (getf exp :rule)))
             ;; Merge load preserves existing facts and avoids duplicating rules
             (rhema:assert-fact s3 :extra "kept")
             (rhema.dron:load-store-dron dron-path s3 :merge t)
             (assert-true (rhema:fact-present-p s3 :extra "kept"))
             (assert-equal 3 (length (rhema:all-rules s3)))))
      (%delete-dir-tree tmp-dir))))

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
         (out-dir-str (namestring out-dir))
         (dron-dir (%make-temp-dir "rhema-mcp-dron"))
         (dron-path-str (namestring (merge-pathnames "snapshot.dron" dron-dir))))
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
                                                             "arguments" (rhema:json-obj "output_dir" out-dir-str))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 14 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_save_dron"
                                                             "arguments" (rhema:json-obj "path" dron-path-str))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 15 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_assert"
                                                             "arguments" (rhema:json-obj "predicate" "edge"
                                                                                         "args" '("c" "d")))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 16 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_load_dron"
                                                             "arguments" (rhema:json-obj "path" dron-path-str))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 17 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_import_obsidian"
                                                             "arguments" (rhema:json-obj "vault_dir" out-dir-str))))
                   (rhema:json-encode
                    (rhema:json-obj "jsonrpc" "2.0" "id" 18 "method" "tools/call"
                                    "params" (rhema:json-obj "name" "rhema_query"
                                                             "arguments" (rhema:json-obj "predicate" "links-to"
                                                                                         "args" '("a" "?to")))))))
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
           (flet ((resp-data (idx)
                    (rhema:json-parse
                     (rhema:json-get
                      (first (rhema:json-get (rhema:json-get (nth idx responses) "result") "content"))
                      "text"))))
             ;; 19 input lines minus 1 notification = 18 responses
             (assert-equal 18 (length responses))
             ;; id 1: initialize
             (assert-equal "2024-11-05"
                           (rhema:json-get (rhema:json-get (nth 0 responses) "result") "protocolVersion"))
             ;; id 2: tools/list (10 tools including DRON & Obsidian import)
             (assert-equal 2 (rhema:json-get (nth 1 responses) "id"))
             (assert-equal 10 (length (rhema:json-get (rhema:json-get (nth 1 responses) "result") "tools")))
             ;; id 7: reach("a", ?to) -> ("a","b"), ("a","c")
             (assert-equal 2 (rhema:json-get (resp-data 6) "count"))
             ;; id 8: explain reach("a", "c")
             (assert-equal t (rhema:json-get (resp-data 7) "present"))
             ;; id 12: after rollback, reach("a", ?to) still count = 2 (not 3)
             (assert-equal 2 (rhema:json-get (resp-data 11) "count"))
             ;; id 13: obsidian export wrote _index.md & entity files
             (assert-true (probe-file (merge-pathnames "_index.md" out-dir)))
             (assert-true (probe-file (merge-pathnames "a.md" out-dir)))
             ;; id 14: rhema_save_dron wrote .dron file with 2 facts & 2 rules
             (assert-true (probe-file dron-path-str))
             (assert-equal 2 (rhema:json-get (resp-data 13) "fact_count"))
             (assert-equal 2 (rhema:json-get (resp-data 13) "rule_count"))
             ;; id 16: rhema_load_dron restored snapshot (clearing c->d)
             (assert-equal 2 (rhema:json-get (resp-data 15) "fact_count"))
             (assert-equal 2 (rhema:json-get (resp-data 15) "rule_count"))
             ;; id 17: rhema_import_obsidian imported notes & links
             (assert-equal 3 (rhema:json-get (resp-data 16) "note_count"))
             ;; id 18: links-to("a", ?to) includes "b"
             (assert-equal 1 (rhema:json-get (resp-data 17) "count"))))
      (%delete-dir-tree out-dir)
      (%delete-dir-tree dron-dir))))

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
  (test-obsidian-vault-import-and-reachability)
  (test-dron-parser-and-formatter-roundtrip)
  (test-dron-store-save-and-load)
  (test-clython-bridge-safe-and-functional)
  (test-json-parser-and-emitter)
  (test-mcp-stdio-end-to-end)
  (format t "~%=== Summary: ~D passed, ~D failed ===~%"
          *test-passed* *test-failed*)
  (when (and error-on-fail (plusp *test-failed*))
    (error "Rhema test suite failed (~D failures):~%~{  - ~A~%~}"
           *test-failed* (nreverse *test-failures*)))
  (zerop *test-failed*))
