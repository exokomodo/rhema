;;;; src/mcp.lisp — Zero-dependency JSON parser/emitter and stdio JSON-RPC 2.0 MCP server

(in-package :rhema)

;;; ============================================================
;;; Optional subsystem hooks (set by :rhema/obsidian and :rhema/dron)
;;; ============================================================

(defvar *obsidian-exporter* nil
  "Hook function (lambda (store output-dir &key include-inferred vault-name)) registered by :rhema/obsidian.")

(defvar *obsidian-importer* nil
  "Hook function (lambda (vault-dir &optional store)) registered by :rhema/obsidian.")

(defvar *dron-saver* nil
  "Hook function (lambda (store path &key pretty)) registered by :rhema/dron.")

(defvar *dron-loader* nil
  "Hook function (lambda (path &optional store &key merge)) registered by :rhema/dron.")

;;; ============================================================
;;; Zero-dependency RFC 8259 JSON parser & emitter
;;; ============================================================

(defun json-obj (&rest pairs)
  "Construct a JSON object hash-table from alternating key/value arguments."
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash (string k) ht) v))
    ht))

(defun json-get (obj key &optional default)
  "Lookup KEY in JSON hash-table OBJ, returning DEFAULT if missing or OBJ is NIL."
  (if (hash-table-p obj)
      (multiple-value-bind (val found) (gethash key obj)
        (if found val default))
      default))

(defun %json-whitespace-p (ch)
  (or (char= ch #\Space)
      (char= ch #\Tab)
      (char= ch #\Newline)
      (char= ch #\Return)))

(defun json-parse (str)
  "Parse JSON string STR into Lisp values:
objects -> equal hash-tables, arrays -> lists (nil for []),
true -> T, false -> :FALSE, null -> :NULL, numbers -> integer/double-float."
  (unless (stringp str)
    (error 'json-parse-error :message "JSON input must be a string"))
  (let ((len (length str))
        (pos 0))
    (labels
        ((peek () (when (< pos len) (char str pos)))
         (advance () (prog1 (char str pos) (incf pos)))
         (skip-ws ()
           (loop while (and (< pos len) (%json-whitespace-p (char str pos)))
                 do (incf pos)))
         (fail (msg)
           (error 'json-parse-error :position pos
                                    :message (format nil "JSON parse error at ~D: ~A" pos msg)))
         (expect-char (ch)
           (skip-ws)
           (unless (and (< pos len) (char= (char str pos) ch))
             (fail (format nil "expected '~C'" ch)))
           (incf pos))
         (read-hex4 ()
           (when (> (+ pos 4) len)
             (fail "truncated \\uXXXX escape"))
           (let ((hex (subseq str pos (+ pos 4))))
             (handler-case
                 (prog1 (parse-integer hex :radix 16)
                   (incf pos 4))
               (error () (fail (format nil "invalid hex escape ~S" hex))))))
         (parse-string ()
           (expect-char #\")
           (with-output-to-string (out)
             (loop
               (when (>= pos len)
                 (fail "unterminated string"))
               (let ((ch (advance)))
                 (cond
                   ((char= ch #\") (return))
                   ((char= ch #\\)
                    (when (>= pos len)
                      (fail "unterminated escape"))
                    (let ((esc (advance)))
                      (case esc
                        (#\" (write-char #\" out))
                        (#\\ (write-char #\\ out))
                        (#\/ (write-char #\/ out))
                        (#\b (write-char #\Backspace out))
                        (#\f (write-char #\Page out))
                        (#\n (write-char #\Newline out))
                        (#\r (write-char #\Return out))
                        (#\t (write-char #\Tab out))
                        (#\u
                         (let ((code (read-hex4)))
                           (if (<= #xD800 code #xDBFF)
                               ;; UTF-16 high surrogate: expect \uDC00..\uDFFF
                               (if (and (<= (+ pos 2) len)
                                        (char= (char str pos) #\\)
                                        (char= (char str (1+ pos)) #\u))
                                   (progn
                                     (incf pos 2)
                                     (let ((low (read-hex4)))
                                       (unless (<= #xDC00 low #xDFFF)
                                         (fail "invalid UTF-16 low surrogate"))
                                       (let ((cp (+ #x10000
                                                    (ash (- code #xD800) 10)
                                                    (- low #xDC00))))
                                         (write-char (code-char cp) out))))
                                   (fail "unpaired UTF-16 high surrogate"))
                               (write-char (code-char code) out))))
                        (t (fail (format nil "invalid escape \\~C" esc))))))
                   ((< (char-code ch) #x20)
                    (fail "unescaped control character in string"))
                   (t (write-char ch out)))))))
         (parse-number ()
           (let ((start pos)
                 (is-float nil))
             (when (and (< pos len) (char= (char str pos) #\-))
               (incf pos))
             (when (>= pos len)
               (fail "invalid number"))
             (if (char= (char str pos) #\0)
                 (progn
                   (incf pos)
                   (when (and (< pos len) (digit-char-p (char str pos)))
                     (fail "leading zero in number")))
                 (progn
                   (unless (and (< pos len) (digit-char-p (char str pos)))
                     (fail "expected digit in number"))
                   (loop while (and (< pos len) (digit-char-p (char str pos)))
                         do (incf pos))))
             (when (and (< pos len) (char= (char str pos) #\.))
               (setf is-float t)
               (incf pos)
               (unless (and (< pos len) (digit-char-p (char str pos)))
                 (fail "expected digit after decimal point"))
               (loop while (and (< pos len) (digit-char-p (char str pos)))
                     do (incf pos)))
             (when (and (< pos len) (member (char str pos) '(#\e #\E)))
               (setf is-float t)
               (incf pos)
               (when (and (< pos len) (member (char str pos) '(#\+ #\-)))
                 (incf pos))
               (unless (and (< pos len) (digit-char-p (char str pos)))
                 (fail "expected exponent digits"))
               (loop while (and (< pos len) (digit-char-p (char str pos)))
                     do (incf pos)))
             (let ((slice (subseq str start pos)))
               (if is-float
                   (let ((*read-default-float-format* 'double-float))
                     (coerce (read-from-string slice) 'double-float))
                   (parse-integer slice)))))
         (parse-literal (word value)
           (let ((wlen (length word)))
             (if (and (<= (+ pos wlen) len)
                      (string= str word :start1 pos :end1 (+ pos wlen)))
                 (progn (incf pos wlen) value)
                 (fail (format nil "expected ~A" word)))))
         (parse-array ()
           (expect-char #\[)
           (skip-ws)
           (when (and (< pos len) (char= (char str pos) #\]))
             (incf pos)
             (return-from parse-array nil))
           (let ((items '()))
             (loop
               (push (parse-value) items)
               (skip-ws)
               (let ((ch (peek)))
                 (cond
                   ((eql ch #\,) (incf pos))
                   ((eql ch #\]) (incf pos) (return (nreverse items)))
                   (t (fail "expected ',' or ']' in array")))))))
         (parse-object ()
           (expect-char #\{)
           (skip-ws)
           (let ((ht (make-hash-table :test #'equal)))
             (when (and (< pos len) (char= (char str pos) #\}))
               (incf pos)
               (return-from parse-object ht))
             (loop
               (skip-ws)
               (unless (eql (peek) #\")
                 (fail "expected string object key"))
               (let ((key (parse-string)))
                 (expect-char #\:)
                 (setf (gethash key ht) (parse-value))
                 (skip-ws)
                 (let ((ch (peek)))
                   (cond
                     ((eql ch #\,) (incf pos))
                     ((eql ch #\}) (incf pos) (return ht))
                     (t (fail "expected ',' or '}' in object"))))))))
         (parse-value ()
           (skip-ws)
           (let ((ch (peek)))
             (unless ch (fail "unexpected end of JSON"))
             (cond
               ((char= ch #\{) (parse-object))
               ((char= ch #\[) (parse-array))
               ((char= ch #\") (parse-string))
               ((char= ch #\t) (parse-literal "true" t))
               ((char= ch #\f) (parse-literal "false" :false))
               ((char= ch #\n) (parse-literal "null" :null))
               ((or (char= ch #\-) (digit-char-p ch)) (parse-number))
               (t (fail (format nil "unexpected character '~C'" ch)))))))
      (let ((val (parse-value)))
        (skip-ws)
        (when (< pos len)
          (fail "trailing characters after JSON value"))
        val))))

(defun %write-json-string (s out)
  "Write escaped JSON string S to stream OUT."
  (write-char #\" out)
  (loop for ch across s
        for code = (char-code ch)
        do (case ch
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Backspace (write-string "\\b" out))
             (#\Page (write-string "\\f" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (t (if (< code #x20)
                    (format out "\\u~4,'0X" code)
                    (write-char ch out)))))
  (write-char #\" out))

(defun json-encode (value)
  "Encode Lisp VALUE to a JSON string.
Hash-tables -> objects, lists/vectors -> arrays (nil -> []),
T -> true, :FALSE -> false, :NULL -> null."
  (with-output-to-string (out)
    (labels
        ((emit (val)
           (cond
             ((eq val t) (write-string "true" out))
             ((eq val :false) (write-string "false" out))
             ((eq val :null) (write-string "null" out))
             ((null val) (write-string "[]" out))
             ((stringp val) (%write-json-string val out))
             ((integerp val) (format out "~D" val))
             ((realp val)
              (let* ((d (coerce val 'double-float))
                     (s (let ((*read-default-float-format* 'double-float))
                          (format nil "~G" d))))
                ;; Normalize Lisp D/d exponent marker if present
                (write-string (substitute #\e #\d (substitute #\e #\D s)) out)))
             ((symbolp val)
              (%write-json-string (string-downcase (symbol-name val)) out))
             ((hash-table-p val)
              (let ((keys '()))
                (maphash (lambda (k v)
                           (declare (ignore v))
                           (push k keys))
                         val)
                (setf keys (sort keys #'string< :key #'princ-to-string))
                (write-char #\{ out)
                (loop for k in keys
                      for i from 0
                      do (when (plusp i) (write-char #\, out))
                         (%write-json-string (princ-to-string k) out)
                         (write-char #\: out)
                         (emit (gethash k val)))
                (write-char #\} out)))
             ((vectorp val)
              (write-char #\[ out)
              (loop for item across val
                    for i from 0
                    do (when (plusp i) (write-char #\, out))
                       (emit item))
              (write-char #\] out))
             ((listp val)
              (write-char #\[ out)
              (loop for item in val
                    for i from 0
                    do (when (plusp i) (write-char #\, out))
                       (emit item))
              (write-char #\] out))
             (t (%write-json-string (princ-to-string val) out)))))
      (emit value))))

;;; ============================================================
;;; MCP Server (JSON-RPC 2.0 over stdio)
;;; ============================================================

(defstruct (mcp-server (:constructor %make-mcp-server))
  "Stateful MCP server wrapping a Rhema store."
  (store (make-store))
  (name "rhema-mcp")
  (version "0.2.0")
  (initialized-p nil))

(defun make-mcp-server (&key store (name "rhema-mcp") (version "0.2.0"))
  "Create an MCP-SERVER operating over STORE (or a new store)."
  (%make-mcp-server :store (or store (make-store))
                    :name name
                    :version version))

(defun %jsonrpc-ok (id result)
  (json-obj "jsonrpc" "2.0" "id" id "result" result))

(defun %jsonrpc-err (id code message)
  (json-obj "jsonrpc" "2.0"
            "id" id
            "error" (json-obj "code" code "message" message)))

(defun %tool-text-result (payload &key is-error)
  "Build MCP tool response content block."
  (let ((text (if (stringp payload) payload (json-encode payload)))
        (res (make-hash-table :test #'equal)))
    (setf (gethash "content" res)
          (list (json-obj "type" "text" "text" text)))
    (when is-error
      (setf (gethash "isError" res) t))
    res))

(defun %coerce-json-term (val &key allow-vars)
  "Convert a JSON term value into a Datalog constant or logic variable symbol."
  (cond
    ((and allow-vars (stringp val) (plusp (length val)) (char= (char val 0) #\?))
     (intern (string-upcase val) :rhema))
    ((eq val :false) :false)
    ((eq val :null) :null)
    (t val)))

(defun %tuple-to-json (tuple)
  "Convert a Datalog tuple (:PRED arg1 ...) to a JSON-serializable list [\"pred\", arg1, ...]."
  (cons (predicate-name (first tuple)) (rest tuple)))

(defun %parse-json-atom (obj)
  "Parse JSON object {\"predicate\": ..., \"args\": [...]} into a Datalog atom form."
  (let ((pred (json-get obj "predicate"))
        (args (json-get obj "args")))
    (unless (and (stringp pred) (plusp (length pred)))
      (error 'datalog-error :message "Rule atom requires non-empty 'predicate' string"))
    (cons (normalize-predicate pred)
          (mapcar (lambda (a) (%coerce-json-term a :allow-vars t))
                  (if (eq args :null) nil args)))))

(defun %parse-json-literal (obj)
  "Parse JSON literal object into positive or (not ...) Datalog form."
  (let ((neg-inner (json-get obj "not")))
    (cond
      ((hash-table-p neg-inner)
       (list 'not (%parse-json-atom neg-inner)))
      ((eq (json-get obj "negated") t)
       (list 'not (%parse-json-atom obj)))
      (t
       (%parse-json-atom obj)))))

(defun %mcp-tools-schema ()
  "Return the MCP tools/list tool definitions."
  (list
   (json-obj
    "name" "rhema_assert"
    "description" "Assert a ground fact tuple into the Rhema Datalog store."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "predicate" (json-obj "type" "string" "description" "Predicate name")
                                 "args" (json-obj "type" "array" "description" "Ground tuple arguments"))
                   "required" '("predicate" "args")))
   (json-obj
    "name" "rhema_retract"
    "description" "Retract a ground fact tuple from the Rhema Datalog store."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "predicate" (json-obj "type" "string" "description" "Predicate name")
                                 "args" (json-obj "type" "array" "description" "Ground tuple arguments"))
                   "required" '("predicate" "args")))
   (json-obj
    "name" "rhema_add_rule"
    "description" "Add a stratified Datalog rule with positive and optional negated body literals."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "name" (json-obj "type" "string" "description" "Optional rule name")
                                 "head" (json-obj "type" "object" "description" "Head atom {predicate, args}")
                                 "body" (json-obj "type" "array" "description" "Body literals [{predicate, args} or {not: {predicate, args}}]"))
                   "required" '("head" "body")))
   (json-obj
    "name" "rhema_query"
    "description" "Evaluate Datalog rules and query matching tuples (use '?var' strings for logic variables)."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "predicate" (json-obj "type" "string" "description" "Predicate to query")
                                 "args" (json-obj "type" "array" "description" "Optional pattern terms with '?x' variables"))
                   "required" '("predicate")))
   (json-obj
    "name" "rhema_explain"
    "description" "Explain why a ground tuple holds in the Rhema store (EDB vs rule derivation tree)."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "predicate" (json-obj "type" "string" "description" "Predicate name")
                                 "args" (json-obj "type" "array" "description" "Ground tuple arguments"))
                   "required" '("predicate" "args")))
   (json-obj
    "name" "rhema_transaction"
    "description" "Manage rollback transactions on the Rhema store (begin, commit, rollback, status, journal)."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "action" (json-obj "type" "string"
                                                    "enum" '("begin" "commit" "rollback" "status" "journal")
                                                    "description" "Transaction action")
                                 "name" (json-obj "type" "string" "description" "Optional transaction name for begin"))
                   "required" '("action")))
   (json-obj
    "name" "rhema_export_obsidian"
    "description" "Export facts and inferred relationships from the Rhema store into an Obsidian Markdown vault."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "output_dir" (json-obj "type" "string" "description" "Target directory path for Obsidian vault")
                                 "include_inferred" (json-obj "type" "boolean" "description" "Include derived IDB facts (default true)")
                                 "vault_name" (json-obj "type" "string" "description" "Optional vault title for _index.md"))
                   "required" '("output_dir")))
   (json-obj
    "name" "rhema_import_obsidian"
    "description" "Import Markdown notes, YAML frontmatter tags/properties, and [[wikilinks]] from an Obsidian vault into the Rhema store."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "vault_dir" (json-obj "type" "string" "description" "Source directory path of the Obsidian vault"))
                   "required" '("vault_dir")))
   (json-obj
    "name" "rhema_save_dron"
    "description" "Serialize the Rhema store's EDB facts and rules to an S-expression .dron file."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "path" (json-obj "type" "string" "description" "Destination .dron file path")
                                 "pretty" (json-obj "type" "boolean" "description" "Pretty-print DRON output (default true)"))
                   "required" '("path")))
   (json-obj
    "name" "rhema_load_dron"
    "description" "Load EDB facts and rules from a .dron file into the Rhema store."
    "inputSchema" (json-obj
                   "type" "object"
                   "properties" (json-obj
                                 "path" (json-obj "type" "string" "description" "Source .dron file path")
                                 "merge" (json-obj "type" "boolean" "description" "Merge into existing store instead of replacing contents (default false)"))
                   "required" '("path")))))

(defun %load-optional-system (system-name)
  "Attempt silent ASDF load of SYSTEM-NAME without polluting MCP stdout."
  (ignore-errors
    (let ((*standard-output* *error-output*)
          (*trace-output* *error-output*)
          (*compile-verbose* nil)
          (*load-verbose* nil))
      (asdf:load-system system-name :verbose nil))))

(defun %ensure-hook (hook-val system-name label)
  (or hook-val
      (progn
        (%load-optional-system system-name)
        (symbol-value (ecase system-name
                        (:rhema/obsidian
                         (if (string= label "exporter")
                             '*obsidian-exporter*
                             '*obsidian-importer*))
                        (:rhema/dron
                         (if (string= label "saver")
                             '*dron-saver*
                             '*dron-loader*)))))
      (error 'rhema-error
             :message (format nil "~A is not loaded (~A unavailable)" label system-name))))

(defun %call-obsidian-exporter (store output-dir include-inferred vault-name)
  "Invoke registered *OBSIDIAN-EXPORTER* (attempting dynamic load of :rhema/obsidian if needed)."
  (let ((fn (%ensure-hook *obsidian-exporter* :rhema/obsidian "exporter")))
    (funcall fn store output-dir
             :include-inferred include-inferred
             :vault-name (or vault-name "Rhema Vault"))))

(defun %call-obsidian-importer (store vault-dir)
  "Invoke registered *OBSIDIAN-IMPORTER* (attempting dynamic load of :rhema/obsidian if needed)."
  (let ((fn (%ensure-hook *obsidian-importer* :rhema/obsidian "importer")))
    (funcall fn vault-dir store)))

(defun %call-dron-saver (store path pretty)
  "Invoke registered *DRON-SAVER* (attempting dynamic load of :rhema/dron if needed)."
  (let ((fn (%ensure-hook *dron-saver* :rhema/dron "saver")))
    (funcall fn store path :pretty pretty)))

(defun %call-dron-loader (store path merge)
  "Invoke registered *DRON-LOADER* (attempting dynamic load of :rhema/dron if needed)."
  (let ((fn (%ensure-hook *dron-loader* :rhema/dron "loader")))
    (funcall fn path store :merge merge)))

(defun %dispatch-tool-call (server id tool-name arguments)
  "Execute MCP tool TOOL-NAME with ARGUMENTS hash-table and return JSON-RPC response."
  (let ((store (mcp-server-store server))
        (args (if (hash-table-p arguments) arguments (make-hash-table :test #'equal))))
    (cond
      ((string= tool-name "rhema_assert")
       (let ((pred (json-get args "predicate"))
             (targs (json-get args "args")))
         (unless (and (stringp pred) (listp targs))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required arguments: predicate (string) and args (array)")))
         (multiple-value-bind (tuple added-p)
             (apply #'assert-fact store pred (mapcar #'%coerce-json-term targs))
           (%jsonrpc-ok id
                        (%tool-text-result
                         (json-obj "added" (if added-p t :false)
                                   "tuple" (%tuple-to-json tuple)
                                   "fact_count" (fact-count store :include-inferred nil)))))))

      ((string= tool-name "rhema_retract")
       (let ((pred (json-get args "predicate"))
             (targs (json-get args "args")))
         (unless (and (stringp pred) (listp targs))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required arguments: predicate (string) and args (array)")))
         (multiple-value-bind (tuple removed-p)
             (apply #'retract-fact store pred (mapcar #'%coerce-json-term targs))
           (%jsonrpc-ok id
                        (%tool-text-result
                         (json-obj "removed" (if removed-p t :false)
                                   "tuple" (%tuple-to-json tuple)
                                   "fact_count" (fact-count store :include-inferred nil)))))))

      ((string= tool-name "rhema_add_rule")
       (let ((head-obj (json-get args "head"))
             (body-list (json-get args "body"))
             (rule-name (json-get args "name")))
         (unless (and (hash-table-p head-obj) (listp body-list))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required arguments: head (object) and body (array)")))
         (handler-case
             (let* ((head-form (%parse-json-atom head-obj))
                    (body-forms (mapcar #'%parse-json-literal body-list))
                    (rule (add-rule store head-form body-forms
                                    :name (if (and (stringp rule-name) (plusp (length rule-name)))
                                              rule-name
                                              nil))))
               (%jsonrpc-ok id
                            (%tool-text-result
                             (json-obj "rule_id" (rule-id rule)
                                       "name" (or (rule-name rule) :null)
                                       "rule_count" (length (all-rules store))))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_query")
       (let ((pred (json-get args "predicate"))
             (pattern-args (json-get args "args" :missing)))
         (unless (stringp pred)
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: predicate (string)")))
         (handler-case
             (let ((pattern (if (or (eq pattern-args :missing) (eq pattern-args :null))
                                (normalize-predicate pred)
                                (cons (normalize-predicate pred)
                                      (mapcar (lambda (a) (%coerce-json-term a :allow-vars t))
                                              pattern-args)))))
               (multiple-value-bind (tuples bindings) (query store pattern)
                 (let ((json-bindings
                         (mapcar (lambda (alist)
                                   (let ((ht (make-hash-table :test #'equal)))
                                     (dolist (pair alist ht)
                                       (setf (gethash (string-downcase (symbol-name (car pair))) ht)
                                             (cdr pair)))))
                                 bindings)))
                   (%jsonrpc-ok id
                                (%tool-text-result
                                 (json-obj "count" (length tuples)
                                           "tuples" (mapcar #'%tuple-to-json tuples)
                                           "bindings" json-bindings))))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_explain")
       (let ((pred (json-get args "predicate"))
             (targs (json-get args "args")))
         (unless (and (stringp pred) (listp targs))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required arguments: predicate (string) and args (array)")))
         (let ((tree (apply #'explain store pred (mapcar #'%coerce-json-term targs))))
           (%jsonrpc-ok id
                        (%tool-text-result
                         (json-obj "present" (if tree t :false)
                                   "explanation" (format-explanation tree)))))))

      ((string= tool-name "rhema_transaction")
       (let ((action (json-get args "action"))
             (name (json-get args "name")))
         (unless (stringp action)
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: action (string)")))
         (handler-case
             (cond
               ((string= action "begin")
                (let ((tx (begin-transaction store :name (unless (or (null name) (eq name :null)) name))))
                  (%jsonrpc-ok id
                               (%tool-text-result
                                (json-obj "status" "active"
                                          "transaction_id" (transaction-id tx)
                                          "name" (or (transaction-name tx) :null)
                                          "depth" (transaction-depth store))))))
               ((string= action "commit")
                (let ((tx (commit-transaction store)))
                  (%jsonrpc-ok id
                               (%tool-text-result
                                (json-obj "status" "committed"
                                          "transaction_id" (transaction-id tx)
                                          "depth" (transaction-depth store))))))
               ((string= action "rollback")
                (let ((tx (rollback-transaction store)))
                  (%jsonrpc-ok id
                               (%tool-text-result
                                (json-obj "status" "aborted"
                                          "transaction_id" (transaction-id tx)
                                          "depth" (transaction-depth store)
                                          "fact_count" (fact-count store :include-inferred nil))))))
               ((string= action "status")
                (let ((tx (active-transaction store)))
                  (%jsonrpc-ok id
                               (%tool-text-result
                                (json-obj "depth" (transaction-depth store)
                                          "active_id" (if tx (transaction-id tx) :null)
                                          "active_name" (if (and tx (transaction-name tx))
                                                            (transaction-name tx)
                                                            :null)
                                          "journal_count" (length (store-journal store)))))))
               ((string= action "journal")
                (let ((entries (mapcar (lambda (entry)
                                         (let ((ht (make-hash-table :test #'equal)))
                                           (loop for (k v) on entry by #'cddr
                                                 do (setf (gethash (string-downcase (symbol-name k)) ht)
                                                          (if (and (eq k :tuple) (consp v))
                                                              (%tuple-to-json v)
                                                              v)))
                                           ht))
                                       (store-journal store))))
                  (%jsonrpc-ok id
                               (%tool-text-result
                                (json-obj "count" (length entries)
                                          "entries" entries)))))
               (t
                (%jsonrpc-err id -32602 (format nil "Unknown transaction action: ~A" action))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_export_obsidian")
       (let ((output-dir (json-get args "output_dir"))
             (inc (json-get args "include_inferred" t))
             (vault-name (json-get args "vault_name")))
         (unless (and (stringp output-dir) (plusp (length output-dir)))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: output_dir (string)")))
         (handler-case
             (let* ((include-inferred (if (eq inc :false) nil t))
                    (summary (%call-obsidian-exporter
                              store output-dir include-inferred
                              (unless (eq vault-name :null) vault-name)))
                    (files (mapcar #'namestring (getf summary :files))))
               (%jsonrpc-ok id
                            (%tool-text-result
                             (json-obj "output_dir" (namestring (getf summary :output-dir))
                                       "entity_count" (getf summary :entity-count)
                                       "fact_count" (getf summary :fact-count)
                                       "file_count" (length files)
                                       "files" files))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_import_obsidian")
       (let ((vault-dir (json-get args "vault_dir")))
         (unless (and (stringp vault-dir) (plusp (length vault-dir)))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: vault_dir (string)")))
         (handler-case
             (multiple-value-bind (_imported-store summary)
                 (%call-obsidian-importer store vault-dir)
               (declare (ignore _imported-store))
               (let ((files (mapcar #'namestring (getf summary :files))))
                 (%jsonrpc-ok id
                              (%tool-text-result
                               (json-obj "vault_dir" (namestring (getf summary :vault-dir))
                                         "note_count" (getf summary :note-count)
                                         "tag_count" (getf summary :tag-count)
                                         "link_count" (getf summary :link-count)
                                         "prop_count" (getf summary :prop-count)
                                         "fact_count" (getf summary :fact-count)
                                         "file_count" (length files)
                                         "files" files)))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_save_dron")
       (let ((path (json-get args "path"))
             (pretty-arg (json-get args "pretty" t)))
         (unless (and (stringp path) (plusp (length path)))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: path (string)")))
         (handler-case
             (let ((pretty (if (eq pretty-arg :false) nil t)))
               (multiple-value-bind (saved-path summary)
                   (%call-dron-saver store path pretty)
                 (%jsonrpc-ok id
                              (%tool-text-result
                               (json-obj "path" (namestring saved-path)
                                         "fact_count" (getf summary :fact-count)
                                         "rule_count" (getf summary :rule-count)
                                         "bytes" (getf summary :bytes))))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      ((string= tool-name "rhema_load_dron")
       (let ((path (json-get args "path"))
             (merge-arg (json-get args "merge" :false)))
         (unless (and (stringp path) (plusp (length path)))
           (return-from %dispatch-tool-call
             (%jsonrpc-err id -32602 "Missing required argument: path (string)")))
         (handler-case
             (let ((merge (eq merge-arg t)))
               (multiple-value-bind (_loaded-store summary)
                   (%call-dron-loader store path merge)
                 (declare (ignore _loaded-store))
                 (%jsonrpc-ok id
                              (%tool-text-result
                               (json-obj "path" (namestring (getf summary :path))
                                         "merged" (if merge t :false)
                                         "facts_loaded" (getf summary :facts-loaded)
                                         "rules_loaded" (getf summary :rules-loaded)
                                         "fact_count" (getf summary :fact-count)
                                         "rule_count" (getf summary :rule-count))))))
           (error (c)
             (%jsonrpc-ok id (%tool-text-result (json-obj "error" (format nil "~A" c))
                                                :is-error t))))))

      (t
       (%jsonrpc-err id -32602 (format nil "Unknown tool: ~A" tool-name))))))

(defun mcp-handle-message (server msg)
  "Dispatch a parsed JSON-RPC message MSG on SERVER.
Returns a response hash-table for requests, or NIL for notifications."
  (unless (hash-table-p msg)
    (return-from mcp-handle-message
      (%jsonrpc-err :null -32600 "Invalid Request: expected JSON object")))
  (multiple-value-bind (id has-id) (gethash "id" msg)
    (let ((method (json-get msg "method"))
          (params (json-get msg "params")))
      (cond
        ;; Notifications (no id field) never produce a response
        ((not has-id)
         (when (string= method "notifications/initialized")
           (setf (mcp-server-initialized-p server) t))
         nil)
        ((not (stringp method))
         (%jsonrpc-err id -32600 "Invalid Request: missing method"))
        ((string= method "initialize")
         (%jsonrpc-ok id
                      (json-obj "protocolVersion" "2024-11-05"
                                "capabilities" (json-obj "tools" (json-obj "listChanged" :false))
                                "serverInfo" (json-obj "name" (mcp-server-name server)
                                                       "version" (mcp-server-version server)))))
        ((string= method "ping")
         (%jsonrpc-ok id (json-obj)))
        ((string= method "tools/list")
         (%jsonrpc-ok id (json-obj "tools" (%mcp-tools-schema))))
        ((string= method "tools/call")
         (let ((tool-name (json-get params "name"))
               (arguments (json-get params "arguments")))
           (if (stringp tool-name)
               (%dispatch-tool-call server id tool-name arguments)
               (%jsonrpc-err id -32602 "Missing required parameter: name"))))
        (t
         (%jsonrpc-err id -32601 (format nil "Method not found: ~A" method)))))))

(defun mcp-handle-line (server line)
  "Process a single newline-delimited JSON-RPC string LINE on SERVER.
Returns a JSON response string or NIL (for blank lines or notifications)."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
    (when (string= trimmed "")
      (return-from mcp-handle-line nil))
    (handler-case
        (let* ((msg (json-parse trimmed))
               (resp (mcp-handle-message server msg)))
          (when resp
            (json-encode resp)))
      (json-parse-error (c)
        (json-encode (%jsonrpc-err :null -32700 (format nil "~A" c))))
      (error (c)
        (json-encode (%jsonrpc-err :null -32603 (format nil "Internal error: ~A" c)))))))

(defun run-mcp-stdio (&key (input *standard-input*)
                           (output *standard-output*)
                           (error-output *error-output*)
                           store)
  "Run the Rhema MCP JSON-RPC 2.0 stdio transport loop until EOF."
  (let ((server (make-mcp-server :store (or store *default-store*)))
        (*standard-output* error-output)
        (*trace-output* error-output))
    (loop for line = (read-line input nil nil)
          while line do
          (let ((response (mcp-handle-line server line)))
            (when response
              (write-string response output)
              (terpri output)
              (force-output output))))))
