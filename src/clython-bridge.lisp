;;;; src/clython-bridge.lisp — Dynamic bridge between Rhema and exokomodo/clython

(defpackage :rhema.clython
  (:nicknames :rhema/clython)
  (:use :cl)
  (:export
   #:clython-unavailable-error
   #:clython-unavailable-error-reason
   #:clython-available-p
   #:ensure-clython
   #:bridge-status
   #:register-rhema-module
   #:make-rhema-python-env
   #:eval-python
   #:cl->py-deep
   #:py->cl-deep))

(in-package :rhema.clython)

(define-condition clython-unavailable-error (rhema:rhema-error)
  ((reason :initarg :reason :reader clython-unavailable-error-reason :initform ""))
  (:report (lambda (c stream)
             (format stream "Clython is unavailable: ~A"
                     (clython-unavailable-error-reason c))))
  (:documentation "Signalled when Clython integration is invoked without a loadable :clython system."))

(defvar *bridge-store* nil
  "Rhema store bound into Clython's 'rhema' module when registered.")

(defvar *rhema-module-registered-p* nil
  "T once the 'rhema' Python module hook has been installed into Clython.")

(defvar *last-diagnostic* nil
  "Last diagnostic string explaining Clython availability or load status.")

(defun %clython-loaded-p ()
  (and (find-package :clython)
       (find-package :clython.runtime)
       (find-package :clython.scope)
       (find-package :clython.imports)
       t))

(defun %rt-sym (name)
  (or (find-symbol name :clython.runtime)
      (error 'clython-unavailable-error
             :reason (format nil "Missing symbol ~A in :clython.runtime" name))))

(defun %rt-call (name &rest args)
  (apply (symbol-function (%rt-sym name)) args))

(defun cl->py-deep (value &key boolean-mode)
  "Recursively coerce a CL VALUE into a Clython py-object.
When BOOLEAN-MODE is true, NIL becomes +py-false+ rather than an empty list."
  (unless (%clython-loaded-p)
    (error 'clython-unavailable-error :reason "Clython runtime is not loaded"))
  (cond
    ((eq value :none) (symbol-value (%rt-sym "+PY-NONE+")))
    ((eq value :null) (symbol-value (%rt-sym "+PY-NONE+")))
    ((eq value :false) (symbol-value (%rt-sym "+PY-FALSE+")))
    ((eq value t) (symbol-value (%rt-sym "+PY-TRUE+")))
    ((null value)
     (if boolean-mode
         (symbol-value (%rt-sym "+PY-FALSE+"))
         (%rt-call "MAKE-PY-LIST" nil)))
    ((integerp value) (%rt-call "MAKE-PY-INT" value))
    ((realp value) (%rt-call "MAKE-PY-FLOAT" (coerce value 'double-float)))
    ((stringp value) (%rt-call "MAKE-PY-STR" value))
    ((symbolp value) (%rt-call "MAKE-PY-STR" (string-downcase (symbol-name value))))
    ((hash-table-p value)
     (let ((ht (make-hash-table :test #'equal)))
       (maphash (lambda (k v)
                  (let ((key (if (symbolp k) (string-downcase (symbol-name k)) k)))
                    (setf (gethash key ht) (cl->py-deep v))))
                value)
       (%rt-call "MAKE-PY-DICT" ht)))
    ((vectorp value)
     (%rt-call "MAKE-PY-LIST"
               (loop for item across value collect (cl->py-deep item))))
    ((listp value)
     (%rt-call "MAKE-PY-LIST" (mapcar #'cl->py-deep value)))
    ((%rt-call "PY-OBJECT-P" value) value)
    (t (%rt-call "MAKE-PY-STR" (princ-to-string value)))))

(defun py->cl-deep (obj)
  "Recursively coerce a Clython py-object OBJ into natural CL data."
  (unless (%clython-loaded-p)
    (error 'clython-unavailable-error :reason "Clython runtime is not loaded"))
  (let ((py-list-cls (find-class (%rt-sym "PY-LIST")))
        (py-tuple-cls (find-class (%rt-sym "PY-TUPLE")))
        (py-dict-cls (find-class (%rt-sym "PY-DICT"))))
    (cond
      ((typep obj py-list-cls)
       (mapcar #'py->cl-deep
               (coerce (funcall (%rt-sym "PY-LIST-VALUE") obj) 'list)))
      ((typep obj py-tuple-cls)
       (mapcar #'py->cl-deep
               (coerce (funcall (%rt-sym "PY-TUPLE-VALUE") obj) 'list)))
      ((typep obj py-dict-cls)
       (let ((out (make-hash-table :test #'equal)))
         (maphash (lambda (k v)
                    (setf (gethash (py->cl-deep k) out) (py->cl-deep v)))
                  (funcall (%rt-sym "PY-DICT-VALUE") obj))
         out))
      (t (%rt-call "PY->CL" obj)))))

(defun %py-arg->term (arg &key allow-vars)
  "Coerce a Python argument into a Datalog constant or logic variable symbol."
  (let ((cl-val (py->cl-deep arg)))
    (if (and allow-vars (stringp cl-val) (plusp (length cl-val)) (char= (char cl-val 0) #\?))
        (intern (string-upcase cl-val) :rhema)
        cl-val)))

(defun %py-parse-rule-atom (seq)
  (let ((items (py->cl-deep seq)))
    (unless (and (listp items) (plusp (length items)))
      (error 'rhema:datalog-error :message "Python rule atom must be a non-empty list/tuple [pred, ...]"))
    (cons (rhema:normalize-predicate (first items))
          (mapcar (lambda (term)
                    (if (and (stringp term) (plusp (length term)) (char= (char term 0) #\?))
                        (intern (string-upcase term) :rhema)
                        term))
                  (rest items)))))

(defun %py-parse-rule-literal (lit)
  (let ((items (py->cl-deep lit)))
    (cond
      ((and (listp items) (= (length items) 2)
            (stringp (first items))
            (string-equal (first items) "not")
            (listp (second items)))
       (list 'not (%py-parse-rule-atom (second items))))
      (t
       (%py-parse-rule-atom lit)))))

(defun %build-rhema-py-module (store)
  "Construct the Python 'rhema' module backed by Rhema STORE."
  (let* ((mod (%rt-call "MAKE-PY-MODULE" "rhema"))
         (dict (%rt-call "PY-MODULE-DICT" mod)))
    (flet ((defpy (name fn)
             (setf (gethash name dict)
                   (%rt-call "MAKE-PY-FUNCTION" :name name :cl-fn fn))))
      (setf (gethash "__name__" dict) (%rt-call "MAKE-PY-STR" "rhema"))
      (defpy "assert_fact"
             (lambda (pred &rest args)
               (multiple-value-bind (_tuple added-p)
                   (apply #'rhema:assert-fact store
                          (py->cl-deep pred)
                          (mapcar #'%py-arg->term args))
                 (declare (ignore _tuple))
                 (cl->py-deep added-p :boolean-mode t))))
      (defpy "retract_fact"
             (lambda (pred &rest args)
               (multiple-value-bind (_tuple removed-p)
                   (apply #'rhema:retract-fact store
                          (py->cl-deep pred)
                          (mapcar #'%py-arg->term args))
                 (declare (ignore _tuple))
                 (cl->py-deep removed-p :boolean-mode t))))
      (defpy "add_rule"
             (lambda (head &rest body)
               (let ((head-form (%py-parse-rule-atom head))
                     (body-forms (mapcar #'%py-parse-rule-literal body)))
                 (let ((rule (rhema:add-rule store head-form body-forms)))
                   (cl->py-deep (rhema:rule-id rule))))))
      (defpy "query"
             (lambda (pred &rest args)
               (let* ((p (rhema:normalize-predicate (py->cl-deep pred)))
                      (pattern (if args
                                   (cons p (mapcar (lambda (a) (%py-arg->term a :allow-vars t)) args))
                                   p))
                      (tuples (rhema:query store pattern)))
                 (cl->py-deep (mapcar (lambda (tuple)
                                        (cons (rhema:predicate-name (first tuple)) (rest tuple)))
                                      tuples)))))
      (defpy "facts"
             (lambda (&optional pred)
               (let* ((p (when (and pred (not (eq (py->cl-deep pred) nil)))
                           (py->cl-deep pred)))
                      (tuples (rhema:all-facts store :predicate p)))
                 (cl->py-deep (mapcar (lambda (tuple)
                                        (cons (rhema:predicate-name (first tuple)) (rest tuple)))
                                      tuples)))))
      (defpy "fact_count"
             (lambda ()
               (cl->py-deep (rhema:fact-count store))))
      (defpy "begin_transaction"
             (lambda (&optional name)
               (let ((tx (rhema:begin-transaction
                          store
                          :name (when name (py->cl-deep name)))))
                 (cl->py-deep (rhema:transaction-id tx)))))
      (defpy "commit"
             (lambda ()
               (rhema:commit-transaction store)
               (cl->py-deep t :boolean-mode t)))
      (defpy "rollback"
             (lambda ()
               (rhema:rollback-transaction store)
               (cl->py-deep t :boolean-mode t)))
      (defpy "journal"
             (lambda ()
               (cl->py-deep (mapcar (lambda (entry) (prin1-to-string entry))
                                    (rhema:store-journal store))))))
    mod))

(defun register-rhema-module (&key (store rhema:*default-store*))
  "Register the Python 'rhema' module into Clython's built-in module registry.
If Clython is not yet loaded, records the pending store hook and returns NIL."
  (setf *bridge-store* (or store rhema:*default-store*))
  (unless (%clython-loaded-p)
    (setf *rhema-module-registered-p* nil)
    (return-from register-rhema-module nil))
  (let ((builtin-sym (find-symbol "*BUILTIN-MODULES*" :clython.imports))
        (registry-sym (find-symbol "*MODULE-REGISTRY*" :clython.imports)))
    (when (and builtin-sym registry-sym)
      (let ((target-store *bridge-store*))
        (setf (gethash "rhema" (symbol-value builtin-sym))
              (lambda () (%build-rhema-py-module target-store)))
        (remhash "rhema" (symbol-value registry-sym))
        (setf *rhema-module-registered-p* t))))
  *rhema-module-registered-p*)

(defun ensure-clython (&key (register-module t) (store rhema:*default-store*) (quiet t))
  "Attempt to locate and load ASDF system :clython dynamically.
Never hard-crashes when :clython or :cl-ppcre is unavailable; returns
(values available-p diagnostic)."
  (when (%clython-loaded-p)
    (when register-module
      (register-rhema-module :store (or store *bridge-store* rhema:*default-store*)))
    (setf *last-diagnostic* "Clython is loaded and ready.")
    (return-from ensure-clython (values t *last-diagnostic*)))
  (let ((sys (asdf:find-system :clython nil)))
    (unless sys
      (setf *last-diagnostic*
            "ASDF system :clython not found on CL_SOURCE_REGISTRY.")
      (return-from ensure-clython (values nil *last-diagnostic*)))
    ;; Check missing transitive dependencies proactively (e.g. :cl-ppcre on bare SBCL)
    (dolist (dep (asdf:system-depends-on sys))
      (when (and (or (symbolp dep) (stringp dep))
                 (null (asdf:find-system dep nil)))
        (setf *last-diagnostic*
              (format nil "Clython dependency ~A is not installed in ASDF." dep))
        (return-from ensure-clython (values nil *last-diagnostic*))))
    (handler-case
        (let ((*standard-output* (if quiet (make-broadcast-stream) *standard-output*))
              (*trace-output* (if quiet (make-broadcast-stream) *trace-output*))
              (*compile-verbose* (not quiet))
              (*load-verbose* (not quiet)))
          (handler-bind ((warning #'muffle-warning))
            (asdf:load-system :clython :verbose (not quiet)))
          (when register-module
            (register-rhema-module :store (or store *bridge-store* rhema:*default-store*)))
          (setf *last-diagnostic* "Clython loaded dynamically via ASDF.")
          (values t *last-diagnostic*))
      (error (c)
        (setf *last-diagnostic* (format nil "Failed to load :clython: ~A" c))
        (values nil *last-diagnostic*)))))

(defun clython-available-p ()
  "Return (values available-p diagnostic) indicating whether Clython is usable."
  (ensure-clython :register-module nil :quiet t))

(defun bridge-status ()
  "Return a diagnostic plist describing the Rhema <-> Clython bridge state."
  (let ((sys (asdf:find-system :clython nil))
        (ppcre (asdf:find-system :cl-ppcre nil)))
    (list :clython-loaded-p (%clython-loaded-p)
          :asdf-system-found-p (not (null sys))
          :cl-ppcre-found-p (not (null ppcre))
          :rhema-module-registered-p *rhema-module-registered-p*
          :last-diagnostic *last-diagnostic*)))

(defun make-rhema-python-env (&key (store rhema:*default-store*))
  "Create a Clython global environment with the 'rhema' module registered for STORE."
  (multiple-value-bind (ok reason)
      (ensure-clython :register-module t :store store :quiet t)
    (unless ok
      (error 'clython-unavailable-error :reason reason))
    (register-rhema-module :store store)
    (uiop:symbol-call :clython.scope :make-global-env)))

(defun eval-python (source &key (store rhema:*default-store*) env expression-p)
  "Evaluate Python SOURCE via Clython with Rhema module bound to STORE.
Returns (values cl-result env). Signals CLYTHON-UNAVAILABLE-ERROR if Clython cannot load."
  (let ((target-env (or env (make-rhema-python-env :store store))))
    (register-rhema-module :store store)
    (if expression-p
        (multiple-value-bind (res ok)
            (uiop:symbol-call :clython :py-eval-expr source target-env)
          (unless ok
            (error 'rhema:rhema-error
                   :message (format nil "Invalid Python expression: ~A" source)))
          (values (py->cl-deep res) target-env))
        (multiple-value-bind (res ok)
            (uiop:symbol-call :clython :py-eval-expr source target-env)
          (if ok
              (values (py->cl-deep res) target-env)
              (progn
                (uiop:symbol-call :clython :py-eval source target-env)
                (values nil target-env)))))))
