;;;; src/datalog.lisp — Stratified Datalog store, semi-naive evaluator, and provenance

(in-package :rhema)

;;; ============================================================
;;; Internal hooks & synchronization
;;; ============================================================

(defvar *tx-mutation-hook* nil
  "Optional callback (lambda (store op payload)) invoked on store mutations.")

(defstruct (store (:constructor %make-store))
  "In-memory stratified Datalog knowledge base with provenance and transaction state."
  (edb (make-hash-table :test #'eq))
  (idb (make-hash-table :test #'eq))
  (provenance (make-hash-table :test #'equal))
  (rules '())
  (rule-counter 0)
  (dirty-p t)
  (lock #+sbcl (sb-thread:make-mutex :name "rhema-store") #-sbcl nil)
  (tx-stack '())
  (tx-counter 0)
  (journal-log '())
  (journal-seq 0))

(defun make-store ()
  "Create a new empty Rhema Datalog store."
  (%make-store))

(defvar *default-store* (make-store)
  "Default global Rhema store for REPL and convenience use.")

(defun reset-default-store ()
  "Reset *DEFAULT-STORE* to a fresh empty store."
  (setf *default-store* (make-store)))

(defmacro with-store-lock ((store) &body body)
  "Execute BODY while holding STORE's re-entrant mutex."
  #+sbcl
  (let ((s (gensym "STORE"))
        (m (gensym "MUTEX")))
    `(let* ((,s ,store)
            (,m (store-lock ,s)))
       (if (eq (sb-thread:mutex-owner ,m) sb-thread:*current-thread*)
           (progn ,@body)
           (sb-thread:with-mutex (,m) ,@body))))
  #-sbcl
  `(progn (declare (ignore ,store)) ,@body))

;;; ============================================================
;;; Predicates, terms, and variables
;;; ============================================================

(defun normalize-predicate (pred)
  "Normalize PRED (symbol or non-empty string) to an uppercase keyword."
  (cond
    ((keywordp pred) pred)
    ((symbolp pred) (intern (string-upcase (symbol-name pred)) :keyword))
    ((and (stringp pred) (plusp (length pred)))
     (intern (string-upcase pred) :keyword))
    (t (error 'datalog-error
              :message (format nil "Invalid Datalog predicate: ~S" pred)))))

(defun predicate-name (pred)
  "Return the canonical lowercase string name of PRED."
  (string-downcase (symbol-name (normalize-predicate pred))))

(defun variable-p (term)
  "Return T if TERM is a logic variable symbol (name begins with '?')."
  (and (symbolp term)
       (let ((name (symbol-name term)))
         (and (plusp (length name))
              (char= (char name 0) #\?)))))

(defun %wildcard-name-p (name)
  "Return T if variable NAME denotes an anonymous wildcard ('?' or '?_')."
  (or (string= name "?")
      (string= name "?_")))

(defstruct (var-ref (:constructor make-var-ref (key anon-p)))
  "Internal canonical representation of a logic variable."
  (key nil)
  (anon-p nil))

(defun %compile-term (term anon-counter-fn)
  "Convert TERM to a VAR-REF if it is a logic variable, otherwise keep as constant."
  (if (variable-p term)
      (let ((name (string-upcase (symbol-name term))))
        (if (%wildcard-name-p name)
            (make-var-ref (cons :anon (funcall anon-counter-fn)) t)
            (make-var-ref name nil)))
      term))

(defun %builtin-predicate-p (pred-kw)
  "Return T if PRED-KW is a supported built-in comparison predicate."
  (member pred-kw '(:= :/= :!= :< :<= :> :>=) :test #'eq))

(defstruct (literal (:constructor %make-literal))
  "Compiled positive, negated, or built-in literal inside a Datalog rule or query."
  (predicate nil)
  (terms '())
  (negated-p nil)
  (builtin-p nil))

(defun %parse-atom (form anon-counter-fn)
  "Parse an atom form (PRED . TERMS) into (values pred-kw compiled-terms)."
  (unless (and (consp form) (not (null (cdr form))) (listp (cdr form)))
    ;; Allow 0-arity atoms like (ready)
    (unless (and (consp form) (listp (cdr form)))
      (error 'datalog-error
             :message (format nil "Malformed Datalog atom: ~S" form))))
  (let ((pred (normalize-predicate (first form)))
        (terms (mapcar (lambda (term) (%compile-term term anon-counter-fn))
                       (rest form))))
    (values pred terms)))

(defun %parse-literal (form anon-counter-fn)
  "Parse a body literal: (pred ...), (not (pred ...)), or (not pred ...)."
  (unless (consp form)
    (error 'datalog-error :message (format nil "Malformed body literal: ~S" form)))
  (let ((head (first form)))
    (if (and (symbolp head) (string-equal (symbol-name head) "NOT"))
        (let ((inner (cond
                       ((and (= (length form) 2) (consp (second form)))
                        (second form))
                       ((> (length form) 1)
                        (rest form))
                       (t (error 'datalog-error
                                 :message (format nil "Malformed negated literal: ~S" form))))))
          (multiple-value-bind (pred terms) (%parse-atom inner anon-counter-fn)
            (when (%builtin-predicate-p pred)
              (error 'datalog-error
                     :message (format nil "Cannot negate built-in comparison ~S" inner)))
            (%make-literal :predicate pred :terms terms :negated-p t :builtin-p nil)))
        (multiple-value-bind (pred terms) (%parse-atom form anon-counter-fn)
          (%make-literal :predicate pred
                         :terms terms
                         :negated-p nil
                         :builtin-p (%builtin-predicate-p pred))))))

(defstruct (rule (:constructor %make-rule))
  "A compiled stratified Datalog rule."
  (id nil)
  (name nil)
  (head-form nil)
  (body-forms nil)
  (head-lit nil)
  (pos-literals '())
  (check-literals '()))

(defun rule-head (rule)
  "Return the original head form of RULE."
  (rule-head-form rule))

(defun rule-body (rule)
  "Return the original body forms of RULE."
  (rule-body-forms rule))

(defun %collect-named-vars (terms)
  "Collect distinct non-anonymous variable keys from TERMS."
  (let ((vars '()))
    (dolist (term terms (nreverse vars))
      (when (and (var-ref-p term) (not (var-ref-anon-p term)))
        (pushnew (var-ref-key term) vars :test #'equal)))))

(defun %compile-rule (id head-form body-forms name)
  "Compile and range-safety-validate a Datalog rule."
  (let ((anon-seq 0))
    (flet ((next-anon () (incf anon-seq)))
      (multiple-value-bind (head-pred head-terms) (%parse-atom head-form #'next-anon)
        (when (%builtin-predicate-p head-pred)
          (error 'datalog-error
                 :message (format nil "Built-in predicate ~A cannot appear in rule head" head-pred)))
        (let* ((head-lit (%make-literal :predicate head-pred :terms head-terms))
               (compiled-body (mapcar (lambda (lit) (%parse-literal lit #'next-anon))
                                      body-forms))
               (pos-lits (remove-if (lambda (l)
                                      (or (literal-negated-p l) (literal-builtin-p l)))
                                    compiled-body))
               (check-lits (remove-if-not (lambda (l)
                                            (or (literal-negated-p l) (literal-builtin-p l)))
                                          compiled-body))
               (pos-vars '())
               (restricted-vars (%collect-named-vars head-terms)))
          (dolist (lit pos-lits)
            (dolist (v (%collect-named-vars (literal-terms lit)))
              (pushnew v pos-vars :test #'equal)))
          (dolist (lit check-lits)
            (dolist (v (%collect-named-vars (literal-terms lit)))
              (pushnew v restricted-vars :test #'equal)))
          (let ((unsafe (set-difference restricted-vars pos-vars :test #'equal)))
            (when unsafe
              (error 'unsafe-rule-error
                     :rule (cons head-form body-forms)
                     :variables unsafe
                     :message (format nil "Unsafe rule ~S: unbound variable(s) ~{~A~^, ~}"
                                      (cons head-form body-forms) unsafe))))
          (%make-rule :id id
                      :name name
                      :head-form head-form
                      :body-forms body-forms
                      :head-lit head-lit
                      :pos-literals pos-lits
                      :check-literals check-lits))))))

;;; ============================================================
;;; Raw store mutations (used by public API & rollback undo)
;;; ============================================================

(defun %unpack-pred-args (pred args)
  "Accept either (pred arg1 ...) via tuple or separate pred + args."
  (if (and (consp pred) (null args))
      (values (normalize-predicate (first pred)) (rest pred))
      (values (normalize-predicate pred) args)))

(defun %ensure-rel-table (db pred-kw)
  "Get or create the hash-table storing argument tuples for PRED-KW in DB."
  (or (gethash pred-kw db)
      (setf (gethash pred-kw db) (make-hash-table :test #'equal))))

(defun %raw-assert-fact (store pred-kw args)
  "Assert ground tuple (PRED-KW . ARGS) directly into EDB without tx hooks.
Returns (values tuple added-p)."
  (let* ((args-copy (copy-list args))
         (rel (%ensure-rel-table (store-edb store) pred-kw))
         (tuple (cons pred-kw args-copy)))
    (if (gethash args-copy rel)
        (values tuple nil)
        (progn
          (setf (gethash args-copy rel) t)
          (setf (store-dirty-p store) t)
          (values tuple t)))))

(defun %raw-retract-fact (store pred-kw args)
  "Retract ground tuple (PRED-KW . ARGS) directly from EDB without tx hooks.
Returns (values tuple removed-p)."
  (let* ((args-copy (copy-list args))
         (rel (gethash pred-kw (store-edb store)))
         (tuple (cons pred-kw args-copy)))
    (if (and rel (gethash args-copy rel))
        (progn
          (remhash args-copy rel)
          (when (zerop (hash-table-count rel))
            (remhash pred-kw (store-edb store)))
          (setf (store-dirty-p store) t)
          (values tuple t))
        (values tuple nil))))

(defun %raw-add-rule (store compiled-rule)
  "Append COMPILED-RULE directly to STORE without tx hooks."
  (setf (store-rules store) (append (store-rules store) (list compiled-rule)))
  (setf (store-dirty-p store) t)
  compiled-rule)

(defun %raw-remove-rule (store rule-or-id)
  "Remove a rule matching RULE-OR-ID directly from STORE without tx hooks.
Returns the removed rule or NIL."
  (let* ((target-id (if (rule-p rule-or-id) (rule-id rule-or-id) rule-or-id))
         (removed nil))
    (setf (store-rules store)
          (loop for r in (store-rules store)
                if (or (eql (rule-id r) target-id)
                       (and (rule-name r) (equal (rule-name r) rule-or-id)))
                  do (setf removed r)
                else
                  collect r))
    (when removed
      (setf (store-dirty-p store) t))
    removed))

(defun %notify-mutation (store op payload)
  "Invoke *TX-MUTATION-HOOK* if configured."
  (when *tx-mutation-hook*
    (funcall *tx-mutation-hook* store op payload)))

;;; ============================================================
;;; Public fact and rule API
;;; ============================================================

(defun assert-fact (store pred &rest args)
  "Assert a ground fact into STORE's EDB.
Supports both (assert-fact store :edge \"a\" \"b\") and (assert-fact store '(:edge \"a\" \"b\")).
Returns (values tuple added-p)."
  (multiple-value-bind (pred-kw tuple-args) (%unpack-pred-args pred args)
    (with-store-lock (store)
      (multiple-value-bind (tuple added-p) (%raw-assert-fact store pred-kw tuple-args)
        (when added-p
          (%notify-mutation store :assert tuple))
        (values tuple added-p)))))

(defun retract-fact (store pred &rest args)
  "Retract a ground fact from STORE's EDB.
Returns (values tuple removed-p)."
  (multiple-value-bind (pred-kw tuple-args) (%unpack-pred-args pred args)
    (with-store-lock (store)
      (multiple-value-bind (tuple removed-p) (%raw-retract-fact store pred-kw tuple-args)
        (when removed-p
          (%notify-mutation store :retract tuple))
        (values tuple removed-p)))))

(defun add-rule (store head body &key name)
  "Add a Datalog rule HEAD :- BODY to STORE.
BODY is a list of positive literals (PRED ...) or negated literals (NOT (PRED ...)).
Signals UNSAFE-RULE-ERROR if any head or negated variable is unbound.
Returns the compiled RULE."
  (with-store-lock (store)
    (let* ((id (incf (store-rule-counter store)))
           (compiled (%compile-rule id head body name)))
      (%raw-add-rule store compiled)
      (%notify-mutation store :add-rule compiled)
      compiled)))

(defun remove-rule (store rule-or-id)
  "Remove a rule by RULE struct, numeric id, or rule name from STORE.
Returns the removed RULE or NIL."
  (with-store-lock (store)
    (let ((removed (%raw-remove-rule store rule-or-id)))
      (when removed
        (%notify-mutation store :remove-rule removed))
      removed)))

(defun all-rules (store)
  "Return a fresh list of all rules registered in STORE."
  (with-store-lock (store)
    (copy-list (store-rules store))))

(defun %edb-tuple-list (store)
  "Return all EDB tuples in STORE as a list (caller must hold lock)."
  (let ((tuples '()))
    (maphash (lambda (pred rel)
               (maphash (lambda (args _)
                          (declare (ignore _))
                          (push (cons pred args) tuples))
                        rel))
             (store-edb store))
    (nreverse tuples)))

(defun clear-facts (store)
  "Remove all EDB facts from STORE (retaining rules)."
  (with-store-lock (store)
    (let ((existing (%edb-tuple-list store)))
      (clrhash (store-edb store))
      (clrhash (store-idb store))
      (clrhash (store-provenance store))
      (setf (store-dirty-p store) t)
      (dolist (tuple existing)
        (%notify-mutation store :retract tuple))
      (length existing))))

(defun clear-rules (store)
  "Remove all rules from STORE (retaining EDB facts)."
  (with-store-lock (store)
    (let ((existing (copy-list (store-rules store))))
      (setf (store-rules store) nil)
      (clrhash (store-idb store))
      (clrhash (store-provenance store))
      (setf (store-dirty-p store) t)
      (dolist (r existing)
        (%notify-mutation store :remove-rule r))
      (length existing))))

(defun clear-store (store)
  "Remove all facts and rules from STORE."
  (with-store-lock (store)
    (clear-facts store)
    (clear-rules store)
    t))

;;; ============================================================
;;; Stratification
;;; ============================================================

(defun %collect-predicates (rules)
  "Collect all predicate keywords appearing in RULES."
  (let ((preds '()))
    (dolist (r rules preds)
      (pushnew (literal-predicate (rule-head-lit r)) preds :test #'eq)
      (dolist (lit (rule-pos-literals r))
        (pushnew (literal-predicate lit) preds :test #'eq))
      (dolist (lit (rule-check-literals r))
        (unless (literal-builtin-p lit)
          (pushnew (literal-predicate lit) preds :test #'eq))))))

(defun compute-strata (store)
  "Compute a stratification mapping (hash-table pred-kw -> stratum integer) for STORE.
Signals UNSTRATIFIABLE-PROGRAM-ERROR if a negative recursion cycle exists."
  (with-store-lock (store)
    (let* ((rules (store-rules store))
           (preds (%collect-predicates rules))
           (n (max 1 (length preds)))
           (strata (make-hash-table :test #'eq)))
      (dolist (p preds)
        (setf (gethash p strata) 0))
      (loop repeat n
            for changed = nil
            do (dolist (r rules)
                 (let ((head-p (literal-predicate (rule-head-lit r))))
                   (dolist (lit (rule-pos-literals r))
                     (let* ((body-p (literal-predicate lit))
                            (needed (gethash body-p strata 0)))
                       (when (< (gethash head-p strata 0) needed)
                         (setf (gethash head-p strata) needed
                               changed t))))
                   (dolist (lit (rule-check-literals r))
                     (when (literal-negated-p lit)
                       (let* ((body-p (literal-predicate lit))
                              (needed (1+ (gethash body-p strata 0))))
                         (when (< (gethash head-p strata 0) needed)
                           (setf (gethash head-p strata) needed
                                 changed t)))))))
            until (not changed)
            finally (when changed
                      (error 'unstratifiable-program-error
                             :message "Datalog program is not stratifiable due to a negative recursion cycle")))
      strata)))

(defun stratifiable-p (store)
  "Return T if STORE's rules form a stratifiable Datalog program, NIL otherwise."
  (handler-case
      (progn (compute-strata store) t)
    (unstratifiable-program-error () nil)))

;;; ============================================================
;;; Semi-naive fixpoint evaluation
;;; ============================================================

(defun %match-terms (pattern-terms tuple-args env)
  "Match PATTERN-TERMS against TUPLE-ARGS extending ENV.
Returns (values new-env t) on match, or (values nil nil) on mismatch."
  (when (/= (length pattern-terms) (length tuple-args))
    (return-from %match-terms (values nil nil)))
  (let ((cur env))
    (loop for pterm in pattern-terms
          for arg in tuple-args
          do (if (var-ref-p pterm)
                 (let* ((key (var-ref-key pterm))
                        (bound (assoc key cur :test #'equal)))
                   (if bound
                       (unless (equal (cdr bound) arg)
                         (return-from %match-terms (values nil nil)))
                       (push (cons key arg) cur)))
                 (unless (equal pterm arg)
                   (return-from %match-terms (values nil nil)))))
    (values cur t)))

(defun %resolve-term (term env)
  "Resolve TERM in ENV. Returns (values val bound-p)."
  (if (var-ref-p term)
      (let ((found (assoc (var-ref-key term) env :test #'equal)))
        (if found
            (values (cdr found) t)
            (values term nil)))
      (values term t)))

(defun %compare-values (pred lhs rhs)
  "Evaluate a built-in comparison predicate on two ground values."
  (ecase pred
    (:= (equal lhs rhs))
    ((:/= :!=) (not (equal lhs rhs)))
    (:< (cond ((and (numberp lhs) (numberp rhs)) (< lhs rhs))
              ((and (stringp lhs) (stringp rhs)) (string< lhs rhs))
              (t nil)))
    (:<= (cond ((and (numberp lhs) (numberp rhs)) (<= lhs rhs))
               ((and (stringp lhs) (stringp rhs)) (string<= lhs rhs))
               (t nil)))
    (:> (cond ((and (numberp lhs) (numberp rhs)) (> lhs rhs))
              ((and (stringp lhs) (stringp rhs)) (string> lhs rhs))
              (t nil)))
    (:>= (cond ((and (numberp lhs) (numberp rhs)) (>= lhs rhs))
               ((and (stringp lhs) (stringp rhs)) (string>= lhs rhs))
               (t nil)))))

(defun %check-literal-p (lit env total-db)
  "Evaluate a negated or built-in literal under ENV against TOTAL-DB."
  (cond
    ((literal-builtin-p lit)
     (let ((terms (literal-terms lit)))
       (unless (= (length terms) 2)
         (error 'datalog-error
                :message (format nil "Comparison ~A expects 2 arguments" (literal-predicate lit))))
       (multiple-value-bind (lhs l-ok) (%resolve-term (first terms) env)
         (multiple-value-bind (rhs r-ok) (%resolve-term (second terms) env)
           (and l-ok r-ok (%compare-values (literal-predicate lit) lhs rhs))))))
    ((literal-negated-p lit)
     (let* ((pred (literal-predicate lit))
            (rel (gethash pred total-db)))
       (if (null rel)
           t
           (let ((terms (literal-terms lit))
                 (has-anon nil))
             (dolist (term terms)
               (when (and (var-ref-p term) (var-ref-anon-p term))
                 (setf has-anon t)))
             (if (not has-anon)
                 ;; All variables bound by positive literals -> O(1) lookup
                 (let ((ground-args
                         (mapcar (lambda (term)
                                   (multiple-value-bind (v ok) (%resolve-term term env)
                                     (unless ok
                                       (return-from %check-literal-p nil))
                                     v))
                                 terms)))
                   (not (gethash ground-args rel)))
                 ;; Anonymous existential wildcard -> check if ANY tuple matches
                 (progn
                   (maphash (lambda (args _)
                              (declare (ignore _))
                              (multiple-value-bind (_new-env matched)
                                  (%match-terms terms args env)
                                (declare (ignore _new-env))
                                (when matched
                                  (return-from %check-literal-p nil))))
                            rel)
                   t))))))
    (t t)))

(defun %all-checks-pass-p (check-lits env total-db)
  "Return T iff every literal in CHECK-LITS succeeds under ENV."
  (every (lambda (lit) (%check-literal-p lit env total-db)) check-lits))

(defun %match-pos-literals (pos-lits idx-in-delta delta-db total-db env matched-premises callback)
  "Backtracking join across POS-LITS. When IDX-IN-DELTA is non-nil, literal at that
index reads from DELTA-DB; all others read from TOTAL-DB."
  (labels ((step-join (pos cur-env premises)
             (if (= pos (length pos-lits))
                 (funcall callback cur-env (nreverse premises))
                 (let* ((lit (nth pos pos-lits))
                        (pred (literal-predicate lit))
                        (db (if (eql pos idx-in-delta) delta-db total-db))
                        (rel (gethash pred db)))
                   (when rel
                     (maphash (lambda (args _)
                                (declare (ignore _))
                                (multiple-value-bind (next-env ok)
                                    (%match-terms (literal-terms lit) args cur-env)
                                  (when ok
                                    (step-join (1+ pos)
                                               next-env
                                               (cons (cons pred args) premises)))))
                              rel))))))
    (step-join 0 env matched-premises)))

(defun %instantiate-head (head-lit env)
  "Instantiate HEAD-LIT under ENV, returning (values pred-kw args-list)."
  (let ((pred (literal-predicate head-lit))
        (args (mapcar (lambda (term)
                        (multiple-value-bind (val ok) (%resolve-term term env)
                          (unless ok
                            (error 'datalog-error
                                   :message (format nil "Unbound variable ~S in head" term)))
                          val))
                      (literal-terms head-lit))))
    (values pred args)))

(defun %copy-edb-into-total (store)
  "Build a fresh TOTAL map initialized with EDB facts for evaluation."
  (let ((total (make-hash-table :test #'eq)))
    (maphash (lambda (pred rel)
               (let ((copy (make-hash-table :test #'equal)))
                 (maphash (lambda (args _)
                            (declare (ignore _))
                            (setf (gethash args copy) t))
                          rel)
                 (setf (gethash pred total) copy)))
             (store-edb store))
    total))

(defun %evaluate-stratum (stratum-rules stratum-preds total-db idb-db provenance)
  "Run semi-naive fixpoint evaluation for a single stratum."
  (let ((delta-db (make-hash-table :test #'eq))
        (first-iter t))
    ;; Seed delta for predicates in this stratum with their EDB tuples
    (dolist (p stratum-preds)
      (let ((existing (gethash p total-db)))
        (when existing
          (let ((dcopy (make-hash-table :test #'equal)))
            (maphash (lambda (args _)
                       (declare (ignore _))
                       (setf (gethash args dcopy) t))
                     existing)
            (setf (gethash p delta-db) dcopy)))))
    (loop
      (let ((next-delta (make-hash-table :test #'eq))
            (added-any nil))
        (flet ((emit-tuple (rule head-pred head-args premises)
                 (let ((total-rel (%ensure-rel-table total-db head-pred))
                       (next-rel (%ensure-rel-table next-delta head-pred)))
                   (unless (or (gethash head-args total-rel)
                               (gethash head-args next-rel))
                     (setf (gethash head-args next-rel) t
                           added-any t)
                     (let ((tuple (cons head-pred head-args)))
                       (setf (gethash tuple provenance)
                             (list :rule rule :premises premises)))))))
          (dolist (r stratum-rules)
            (let* ((pos-lits (rule-pos-literals r))
                   (check-lits (rule-check-literals r))
                   (rec-indices
                     (loop for lit in pos-lits
                           for i from 0
                           when (member (literal-predicate lit) stratum-preds :test #'eq)
                             collect i)))
              (cond
                ;; Non-recursive rule in this stratum: evaluate once on iteration 0
                ((null rec-indices)
                 (when first-iter
                   (%match-pos-literals
                    pos-lits nil delta-db total-db nil nil
                    (lambda (env premises)
                      (when (%all-checks-pass-p check-lits env total-db)
                        (multiple-value-bind (hp hargs) (%instantiate-head (rule-head-lit r) env)
                          (emit-tuple r hp hargs premises)))))))
                ;; Recursive rule in this stratum: semi-naive over each delta position
                (t
                 (dolist (idx rec-indices)
                   (let* ((p (literal-predicate (nth idx pos-lits)))
                          (drel (gethash p delta-db)))
                     (when (and drel (plusp (hash-table-count drel)))
                       (%match-pos-literals
                        pos-lits idx delta-db total-db nil nil
                        (lambda (env premises)
                          (when (%all-checks-pass-p check-lits env total-db)
                            (multiple-value-bind (hp hargs) (%instantiate-head (rule-head-lit r) env)
                              (emit-tuple r hp hargs premises)))))))))))))
        (unless added-any
          (return))
        ;; Merge next-delta into total-db and idb-db, then advance delta-db
        (maphash (lambda (pred rel)
                   (let ((trel (%ensure-rel-table total-db pred))
                         (irel (%ensure-rel-table idb-db pred)))
                     (maphash (lambda (args _)
                                (declare (ignore _))
                                (setf (gethash args trel) t
                                      (gethash args irel) t))
                              rel)))
                 next-delta)
        (setf delta-db next-delta
              first-iter nil)))))

(defun %evaluate-locked (store)
  "Evaluate all strata in STORE (caller must hold lock)."
  (let* ((strata (compute-strata store))
         (total-db (%copy-edb-into-total store))
         (idb-db (make-hash-table :test #'eq))
         (provenance (make-hash-table :test #'equal))
         (max-stratum 0)
         (preds-by-stratum (make-hash-table :test #'eql))
         (rules-by-stratum (make-hash-table :test #'eql)))
    (maphash (lambda (pred s)
               (setf max-stratum (max max-stratum s))
               (push pred (gethash s preds-by-stratum)))
             strata)
    (dolist (r (store-rules store))
      (let ((s (gethash (literal-predicate (rule-head-lit r)) strata 0)))
        (push r (gethash s rules-by-stratum))))
    (loop for s from 0 to max-stratum
          for s-rules = (nreverse (gethash s rules-by-stratum))
          for s-preds = (gethash s preds-by-stratum)
          when s-rules
            do (%evaluate-stratum s-rules s-preds total-db idb-db provenance))
    (setf (store-idb store) idb-db
          (store-provenance store) provenance
          (store-dirty-p store) nil)
    store))

(defun evaluate (store &key force)
  "Ensure derived IDB facts in STORE are up-to-date.
Runs stratification and semi-naive fixpoint evaluation when dirty or FORCE is true."
  (with-store-lock (store)
    (when (or force (store-dirty-p store))
      (%evaluate-locked store))
    store))

;;; ============================================================
;;; Querying, listing, and provenance explanation
;;; ============================================================

(defun %all-tuples-for-pred (store pred-kw)
  "Return merged list of arg-lists for PRED-KW across EDB and IDB (lock held)."
  (let ((seen (make-hash-table :test #'equal))
        (out '()))
    (dolist (db (list (store-edb store) (store-idb store)))
      (let ((rel (gethash pred-kw db)))
        (when rel
          (maphash (lambda (args _)
                     (declare (ignore _))
                     (unless (gethash args seen)
                       (setf (gethash args seen) t)
                       (push args out)))
                   rel))))
    (nreverse out)))

(defun %sort-tuples (tuples)
  "Sort tuples deterministically by printed representation."
  (let ((*print-case* :upcase))
    (sort (copy-list tuples) #'string<
          :key (lambda (tuple) (prin1-to-string tuple)))))

(defun fact-present-p (store pred &rest args)
  "Return T if the ground tuple is present in STORE (EDB or evaluated IDB)."
  (multiple-value-bind (pred-kw tuple-args) (%unpack-pred-args pred args)
    (with-store-lock (store)
      (when (store-dirty-p store)
        (%evaluate-locked store))
      (let ((edb-rel (gethash pred-kw (store-edb store)))
            (idb-rel (gethash pred-kw (store-idb store))))
        (or (and edb-rel (gethash tuple-args edb-rel) t)
            (and idb-rel (gethash tuple-args idb-rel) t))))))

(defun edb-facts (store &optional predicate)
  "Return all EDB ground tuples in STORE (optionally filtered by PREDICATE)."
  (with-store-lock (store)
    (let ((pred-filter (when predicate (normalize-predicate predicate)))
          (out '()))
      (maphash (lambda (pred rel)
                 (when (or (null pred-filter) (eq pred pred-filter))
                   (maphash (lambda (args _)
                              (declare (ignore _))
                              (push (cons pred args) out))
                            rel)))
               (store-edb store))
      (%sort-tuples out))))

(defun idb-facts (store &optional predicate)
  "Return all derived IDB ground tuples in STORE after evaluation."
  (with-store-lock (store)
    (when (store-dirty-p store)
      (%evaluate-locked store))
    (let ((pred-filter (when predicate (normalize-predicate predicate)))
          (out '()))
      (maphash (lambda (pred rel)
                 (when (or (null pred-filter) (eq pred pred-filter))
                   (maphash (lambda (args _)
                              (declare (ignore _))
                              (push (cons pred args) out))
                            rel)))
               (store-idb store))
      (%sort-tuples out))))

(defun all-facts (store &key predicate (include-inferred t))
  "Return all facts in STORE as ground tuples, sorted deterministically."
  (with-store-lock (store)
    (when (and include-inferred (store-dirty-p store))
      (%evaluate-locked store))
    (let ((pred-filter (when predicate (normalize-predicate predicate)))
          (seen (make-hash-table :test #'equal))
          (out '()))
      (flet ((collect-db (db)
               (maphash (lambda (pred rel)
                          (when (or (null pred-filter) (eq pred pred-filter))
                            (maphash (lambda (args _)
                                       (declare (ignore _))
                                       (let ((tuple (cons pred args)))
                                         (unless (gethash tuple seen)
                                           (setf (gethash tuple seen) t)
                                           (push tuple out))))
                                     rel)))
                        db)))
        (collect-db (store-edb store))
        (when include-inferred
          (collect-db (store-idb store))))
      (%sort-tuples out))))

(defun fact-count (store &key (include-inferred t))
  "Return the number of distinct facts in STORE."
  (length (all-facts store :include-inferred include-inferred)))

(defun %binding-alist-for-display (env terms)
  "Build a clean alist of named variables from ENV in order of appearance in TERMS."
  (let ((out '())
        (seen '()))
    (dolist (term terms (nreverse out))
      (when (and (var-ref-p term) (not (var-ref-anon-p term)))
        (let ((key (var-ref-key term)))
          (unless (member key seen :test #'equal)
            (push key seen)
            (let ((cell (assoc key env :test #'equal)))
              (when cell
                (push (cons (intern key :keyword) (cdr cell)) out)))))))))

(defun query (store pattern &key (evaluate t))
  "Query STORE with a single atom PATTERN (e.g. '(path \"a\" ?x)).
If PATTERN is a predicate symbol/string with no args (e.g. :edge), returns all tuples for that predicate.
Returns (values matching-tuples binding-alists)."
  (with-store-lock (store)
    (when (and evaluate (store-dirty-p store))
      (%evaluate-locked store))
    (if (not (consp pattern))
        (let* ((pred (normalize-predicate pattern))
               (tuples (mapcar (lambda (args) (cons pred args))
                               (%all-tuples-for-pred store pred))))
          (values (%sort-tuples tuples) nil))
        (let ((anon-seq 0))
          (multiple-value-bind (pred terms)
              (%parse-atom pattern (lambda () (incf anon-seq)))
            (let ((candidates (%all-tuples-for-pred store pred))
                  (results '()))
              (dolist (args candidates)
                (multiple-value-bind (env ok) (%match-terms terms args nil)
                  (when ok
                    (push (cons (cons pred args)
                                (%binding-alist-for-display env terms))
                          results))))
              (let ((*print-case* :upcase))
                (setf results (sort results #'string<
                                    :key (lambda (pair) (prin1-to-string (car pair))))))
              (values (mapcar #'car results)
                      (mapcar #'cdr results))))))))

(defun %merged-total-db (store)
  "Build combined EDB + IDB lookup table (lock held)."
  (let ((total (%copy-edb-into-total store)))
    (maphash (lambda (pred rel)
               (let ((trel (%ensure-rel-table total pred)))
                 (maphash (lambda (args _)
                            (declare (ignore _))
                            (setf (gethash args trel) t))
                          rel)))
             (store-idb store))
    total))

(defun query-all (store body-literals &key select (evaluate t))
  "Execute a conjunctive query over BODY-LITERALS (supporting positive, negated, and built-in literals).
Returns a list of binding alists, or projected tuples if SELECT variable list is provided."
  (with-store-lock (store)
    (when (and evaluate (store-dirty-p store))
      (%evaluate-locked store))
    (let* ((anon-seq 0)
           (compiled (mapcar (lambda (lit)
                               (%parse-literal lit (lambda () (incf anon-seq))))
                             body-literals))
           (pos-lits (remove-if (lambda (l)
                                  (or (literal-negated-p l) (literal-builtin-p l)))
                                compiled))
           (check-lits (remove-if-not (lambda (l)
                                        (or (literal-negated-p l) (literal-builtin-p l)))
                                      compiled))
           (total-db (%merged-total-db store))
           (empty-delta (make-hash-table :test #'eq))
           (all-terms (loop for lit in pos-lits append (literal-terms lit)))
           (bindings '()))
      (%match-pos-literals
       pos-lits nil empty-delta total-db nil nil
       (lambda (env _premises)
         (declare (ignore _premises))
         (when (%all-checks-pass-p check-lits env total-db)
           (if select
               (push (mapcar (lambda (var)
                               (let ((key (string-upcase (symbol-name var))))
                                 (cdr (assoc key env :test #'equal))))
                             select)
                     bindings)
               (push (%binding-alist-for-display env all-terms) bindings)))))
      (let ((*print-case* :upcase))
        (sort (nreverse bindings) #'string< :key #'prin1-to-string)))))

(defun explain (store pred &rest args)
  "Return a provenance tree explaining why tuple (PRED . ARGS) holds in STORE, or NIL."
  (multiple-value-bind (pred-kw tuple-args) (%unpack-pred-args pred args)
    (with-store-lock (store)
      (when (store-dirty-p store)
        (%evaluate-locked store))
      (labels ((explain-rec (tuple visited)
                 (let* ((p (first tuple))
                        (a (rest tuple))
                        (edb-rel (gethash p (store-edb store)))
                        (in-edb (and edb-rel (gethash a edb-rel) t))
                        (idb-rel (gethash p (store-idb store)))
                        (in-idb (and idb-rel (gethash a idb-rel) t)))
                   (cond
                     ((not (or in-edb in-idb)) nil)
                     (in-edb
                      (list :fact tuple :source :edb))
                     ((member tuple visited :test #'equal)
                      (list :fact tuple :source :idb :cycle t))
                     (t
                      (let ((prov (gethash tuple (store-provenance store))))
                        (if prov
                            (let ((r (getf prov :rule))
                                  (premises (getf prov :premises)))
                              (list :fact tuple
                                    :source :idb
                                    :rule (or (rule-name r)
                                              (cons (rule-head-form r) (rule-body-forms r)))
                                    :premises (mapcar (lambda (prem)
                                                        (explain-rec prem (cons tuple visited)))
                                                      premises)))
                            (list :fact tuple :source :idb))))))))
        (explain-rec (cons pred-kw tuple-args) nil)))))

(defun format-explanation (explanation &optional (indent 0))
  "Format an EXPLAIN provenance tree as a human-readable string."
  (if (null explanation)
      "Fact is not present in store."
      (with-output-to-string (out)
        (labels ((emit (node depth)
                   (dotimes (i (* depth 2)) (write-char #\Space out))
                   (let ((fact (getf node :fact))
                         (src (getf node :source)))
                     (if (eq src :edb)
                         (format out "~S [asserted]~%" fact)
                         (progn
                           (format out "~S [derived by ~S]~%" fact (getf node :rule))
                           (dolist (prem (getf node :premises))
                             (emit prem (1+ depth))))))))
          (emit explanation indent)))))
