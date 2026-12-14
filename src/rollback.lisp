;;;; src/rollback.lisp — Transactional checkpointing, undo log, snapshots, and change journal

(in-package :rhema)

;;; ============================================================
;;; Transaction & Snapshot representations
;;; ============================================================

(defstruct (transaction (:constructor %make-transaction))
  "An active, committed, or aborted transaction frame over a Rhema store."
  (id 0)
  (name nil)
  (status :active)
  (undo-ops '())
  (pending-journal '()))

(defstruct (snapshot (:constructor %make-snapshot))
  "Point-in-time deep copy of a Rhema store's EDB facts and rules."
  (edb nil)
  (rules nil)
  (rule-counter 0))

;;; ============================================================
;;; Undo logging & change journal hook
;;; ============================================================

(defun %record-tx-mutation (store op payload)
  "Hook invoked by datalog.lisp whenever EDB or rules change."
  (let ((top-tx (first (store-tx-stack store))))
    (cond
      ((and top-tx (eq (transaction-status top-tx) :active))
       (ecase op
         (:assert
          (push (list :retract payload) (transaction-undo-ops top-tx))
          (push (list :op :assert :tuple payload :tx (or (transaction-name top-tx)
                                                        (transaction-id top-tx)))
                (transaction-pending-journal top-tx)))
         (:retract
          (push (list :assert payload) (transaction-undo-ops top-tx))
          (push (list :op :retract :tuple payload :tx (or (transaction-name top-tx)
                                                         (transaction-id top-tx)))
                (transaction-pending-journal top-tx)))
         (:add-rule
          (push (list :remove-rule payload) (transaction-undo-ops top-tx))
          (push (list :op :add-rule :rule (or (rule-name payload) (rule-head-form payload))
                      :tx (or (transaction-name top-tx) (transaction-id top-tx)))
                (transaction-pending-journal top-tx)))
         (:remove-rule
          (push (list :add-rule payload) (transaction-undo-ops top-tx))
          (push (list :op :remove-rule :rule (or (rule-name payload) (rule-head-form payload))
                      :tx (or (transaction-name top-tx) (transaction-id top-tx)))
                (transaction-pending-journal top-tx)))))
      (t
       ;; Outside an explicit transaction, record directly in committed journal
       (let ((seq (incf (store-journal-seq store))))
         (push (ecase op
                 (:assert (list :seq seq :op :assert :tuple payload))
                 (:retract (list :seq seq :op :retract :tuple payload))
                 (:add-rule (list :seq seq :op :add-rule
                                  :rule (or (rule-name payload) (rule-head-form payload))))
                 (:remove-rule (list :seq seq :op :remove-rule
                                     :rule (or (rule-name payload) (rule-head-form payload)))))
               (store-journal-log store)))))))

(setf *tx-mutation-hook* #'%record-tx-mutation)

(defun %apply-undo-op (store undo-op)
  "Apply a single inverse operation directly to STORE without triggering hooks."
  (ecase (first undo-op)
    (:retract
     (let ((tuple (second undo-op)))
       (%raw-retract-fact store (first tuple) (rest tuple))))
    (:assert
     (let ((tuple (second undo-op)))
       (%raw-assert-fact store (first tuple) (rest tuple))))
    (:remove-rule
     (%raw-remove-rule store (second undo-op)))
    (:add-rule
     (%raw-add-rule store (second undo-op)))))

;;; ============================================================
;;; Public Transaction API
;;; ============================================================

(defun active-transaction (store)
  "Return the innermost active TRANSACTION on STORE, or NIL."
  (with-store-lock (store)
    (first (store-tx-stack store))))

(defun transaction-depth (store)
  "Return the current transaction nesting depth on STORE."
  (with-store-lock (store)
    (length (store-tx-stack store))))

(defun begin-transaction (store &key name)
  "Begin a new (possibly nested) transaction on STORE. Returns the TRANSACTION."
  (with-store-lock (store)
    (let* ((id (incf (store-tx-counter store)))
           (tx (%make-transaction :id id :name name :status :active)))
      (push tx (store-tx-stack store))
      tx)))

(defun %append-committed-journal (store entries-rev)
  "Append chronologically ordered journal entries to STORE's committed journal."
  (dolist (entry (reverse entries-rev))
    (let ((seq (incf (store-journal-seq store))))
      (push (append (list :seq seq) entry) (store-journal-log store)))))

(defun commit-transaction (store &optional tx)
  "Commit TX (default: innermost active transaction on STORE).
Nested commits fold into the enclosing transaction; outermost commits flush to journal."
  (with-store-lock (store)
    (let ((target (or tx (first (store-tx-stack store)))))
      (unless target
        (error 'transaction-error :message "No active transaction to commit"))
      (unless (eq target (first (store-tx-stack store)))
        (error 'transaction-error
               :message (format nil "Cannot commit transaction ~S out of nesting order"
                                (or (transaction-name target) (transaction-id target)))))
      (unless (eq (transaction-status target) :active)
        (error 'transaction-error :message "Transaction is not active"))
      (pop (store-tx-stack store))
      (setf (transaction-status target) :committed)
      (let ((parent (first (store-tx-stack store))))
        (if parent
            ;; Fold undo ops and journal entries into enclosing transaction.
            ;; Undo ops are stored newest-first, so prepending target's ops onto parent's
            ;; maintains newest-first rollback order.
            (progn
              (setf (transaction-undo-ops parent)
                    (append (transaction-undo-ops target)
                            (transaction-undo-ops parent)))
              (setf (transaction-pending-journal parent)
                    (append (transaction-pending-journal target)
                            (transaction-pending-journal parent))))
            (%append-committed-journal store (transaction-pending-journal target))))
      target)))

(defun rollback-transaction (store &optional tx)
  "Roll back TX (default: innermost active transaction on STORE) and any inner nested transactions.
Restores all EDB facts and rules modified during the rolled-back scope."
  (with-store-lock (store)
    (let ((target (or tx (first (store-tx-stack store)))))
      (unless target
        (error 'transaction-error :message "No active transaction to roll back"))
      (unless (member target (store-tx-stack store) :test #'eq)
        (error 'transaction-error
               :message (format nil "Transaction ~S is not active on store"
                                (or (transaction-name target) (transaction-id target)))))
      (loop
        (let ((top (pop (store-tx-stack store))))
          (dolist (op (transaction-undo-ops top))
            (%apply-undo-op store op))
          (setf (transaction-undo-ops top) nil
                (transaction-pending-journal top) nil
                (transaction-status top) :aborted)
          (when (eq top target)
            (return))))
      (clrhash (store-idb store))
      (clrhash (store-provenance store))
      (setf (store-dirty-p store) t)
      target)))

(defun abort-transaction (store &optional tx)
  "Alias for ROLLBACK-TRANSACTION."
  (rollback-transaction store tx))

(defmacro with-transaction ((store &key name) &body body)
  "Execute BODY inside a transaction on STORE.
Commits on normal completion; rolls back automatically on error or non-local exit."
  (let ((s-var (gensym "STORE"))
        (tx-var (gensym "TX"))
        (ok-var (gensym "COMPLETED")))
    `(let* ((,s-var ,store)
            (,tx-var (begin-transaction ,s-var :name ,name))
            (,ok-var nil))
       (unwind-protect
            (multiple-value-prog1
                (progn ,@body)
              (setf ,ok-var t))
         (when (eq (transaction-status ,tx-var) :active)
           (if ,ok-var
               (commit-transaction ,s-var ,tx-var)
               (rollback-transaction ,s-var ,tx-var)))))))

;;; ============================================================
;;; Snapshot & Journal API
;;; ============================================================

(defun make-snapshot (store)
  "Create a deep snapshot of STORE's EDB facts and rules."
  (with-store-lock (store)
    (let ((edb-copy (make-hash-table :test #'eq)))
      (maphash (lambda (pred rel)
                 (let ((rel-copy (make-hash-table :test #'equal)))
                   (maphash (lambda (args _)
                              (declare (ignore _))
                              (setf (gethash (copy-list args) rel-copy) t))
                            rel)
                   (setf (gethash pred edb-copy) rel-copy)))
               (store-edb store))
      (%make-snapshot :edb edb-copy
                      :rules (copy-list (store-rules store))
                      :rule-counter (store-rule-counter store)))))

(defun restore-snapshot (store snapshot)
  "Restore STORE's EDB facts and rules from SNAPSHOT."
  (with-store-lock (store)
    (when (store-tx-stack store)
      (error 'transaction-error
             :message "Cannot restore snapshot while transactions are active"))
    (let ((edb-copy (make-hash-table :test #'eq)))
      (maphash (lambda (pred rel)
                 (let ((rel-copy (make-hash-table :test #'equal)))
                   (maphash (lambda (args _)
                              (declare (ignore _))
                              (setf (gethash (copy-list args) rel-copy) t))
                            rel)
                   (setf (gethash pred edb-copy) rel-copy)))
               (snapshot-edb snapshot))
      (setf (store-edb store) edb-copy
            (store-rules store) (copy-list (snapshot-rules snapshot))
            (store-rule-counter store) (snapshot-rule-counter snapshot)
            (store-dirty-p store) t)
      (clrhash (store-idb store))
      (clrhash (store-provenance store))
      (let ((seq (incf (store-journal-seq store))))
        (push (list :seq seq :op :restore-snapshot) (store-journal-log store)))
      store)))

(defun store-journal (store)
  "Return STORE's committed change journal in chronological order."
  (with-store-lock (store)
    (reverse (store-journal-log store))))

(defun clear-journal (store)
  "Clear STORE's committed change journal."
  (with-store-lock (store)
    (setf (store-journal-log store) nil)
    t))
