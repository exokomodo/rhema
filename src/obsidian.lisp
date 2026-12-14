;;;; src/obsidian.lisp — Obsidian Markdown vault exporter for Rhema Datalog stores

(defpackage :rhema.obsidian
  (:nicknames :rhema/obsidian)
  (:use :cl)
  (:export
   #:slugify-note-name
   #:render-entity-note
   #:render-index-note
   #:export-obsidian-vault
   #:export-vault))

(in-package :rhema.obsidian)

(defstruct (entity-record (:constructor %make-entity-record))
  "Aggregated facts and graph edges for a single Obsidian entity note."
  (id nil)
  (name "")
  (slug "")
  (types '())
  (tags (list "rhema"))
  (properties '())
  (outgoing '())
  (incoming '())
  (relations '()))

(defun slugify-note-name (name)
  "Convert NAME into a safe Obsidian Markdown filename stem (without .md)."
  (let* ((raw (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (if (stringp name) name (princ-to-string name))))
         (bad-chars "<>:\"/\\|?*")
         (replaced
           (with-output-to-string (out)
             (let ((prev-space nil))
               (loop for ch across raw
                     for code = (char-code ch)
                     do (cond
                          ((or (< code #x20) (find ch bad-chars))
                           (write-char #\_ out)
                           (setf prev-space nil))
                          ((or (char= ch #\Space) (char= ch #\Tab)
                               (char= ch #\Newline) (char= ch #\Return))
                           (unless prev-space
                             (write-char #\Space out)
                             (setf prev-space t)))
                          (t
                           (write-char ch out)
                           (setf prev-space nil))))))))
    (if (string= replaced "")
        "unnamed"
        replaced)))

(defun %entity-display-name (val)
  "Convert a CL entity value to a clean display string."
  (cond
    ((stringp val) val)
    ((symbolp val) (string-downcase (symbol-name val)))
    (t (princ-to-string val))))

(defun %entity-like-p (val)
  "Return T if VAL represents a linkable entity rather than a scalar number/boolean."
  (and (not (numberp val))
       (not (eq val t))
       (not (eq val :false))
       (not (eq val :null))
       (not (null val))
       (or (stringp val) (symbolp val))))

(defun %yaml-escape-string (s)
  "Format string S safely as a double-quoted YAML scalar."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for ch across s do
      (case ch
        (#\" (write-string "\\\"" out))
        (#\\ (write-string "\\\\" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (t (write-char ch out))))
    (write-char #\" out)))

(defun %yaml-scalar (val)
  "Format a CL scalar value for YAML frontmatter."
  (cond
    ((eq val t) "true")
    ((eq val :false) "false")
    ((eq val :null) "null")
    ((integerp val) (format nil "~D" val))
    ((realp val) (format nil "~F" (coerce val 'double-float)))
    ((stringp val) (%yaml-escape-string val))
    ((symbolp val) (%yaml-escape-string (string-downcase (symbol-name val))))
    (t (%yaml-escape-string (princ-to-string val)))))

(defun %ensure-entity (entities val)
  "Lookup or create ENTITY-RECORD for VAL in ENTITIES hash-table."
  (let ((name (%entity-display-name val)))
    (or (gethash name entities)
        (setf (gethash name entities)
              (%make-entity-record :id val
                                   :name name
                                   :slug (slugify-note-name name))))))

(defun %add-tag (rec tag)
  (let ((clean (substitute #\- #\Space (string-downcase tag))))
    (pushnew clean (entity-record-tags rec) :test #'string=)))

(defun %add-type (rec type-name)
  (let ((clean (string-downcase type-name)))
    (pushnew clean (entity-record-types rec) :test #'string=)
    (%add-tag rec (format nil "rhema/~A" clean))))

(defun %build-vault-model (store include-inferred)
  "Extract entities, edges, predicates, and inferred status from STORE."
  (when include-inferred
    (rhema:evaluate store))
  (let ((edb-set (make-hash-table :test #'equal))
        (entities (make-hash-table :test #'equal))
        (predicates (make-hash-table :test #'equal))
        (all-tuples (rhema:all-facts store :include-inferred include-inferred)))
    (dolist (tuple (rhema:edb-facts store))
      (setf (gethash tuple edb-set) t))
    (dolist (tuple all-tuples)
      (let* ((pred (rhema:predicate-name (first tuple)))
             (args (rest tuple))
             (arity (length args))
             (inferred-p (not (gethash tuple edb-set))))
        (incf (gethash pred predicates 0))
        (cond
          ;; Unary fact: (type_or_label entity)
          ((= arity 1)
           (let ((ent (%ensure-entity entities (first args))))
             (%add-type ent pred)
             (push (list pred (list (first args)) inferred-p)
                   (entity-record-relations ent))))
          ;; Binary fact: type/tag metadata or directed edge
          ((= arity 2)
           (let ((src (first args))
                 (dst (second args)))
             (cond
               ((member pred '("type" "isa" "kind") :test #'string=)
                (let ((ent (%ensure-entity entities src)))
                  (%add-type ent (%entity-display-name dst))))
               ((member pred '("tag" "tags") :test #'string=)
                (let ((ent (%ensure-entity entities src)))
                  (%add-tag ent (%entity-display-name dst))))
               (t
                (let ((src-ent (%ensure-entity entities src)))
                  (if (%entity-like-p dst)
                      (let ((dst-ent (%ensure-entity entities dst)))
                        (push (list pred (entity-record-name dst-ent)
                                    (entity-record-slug dst-ent) inferred-p)
                              (entity-record-outgoing src-ent))
                        (push (list pred (entity-record-name src-ent)
                                    (entity-record-slug src-ent) inferred-p)
                              (entity-record-incoming dst-ent)))
                      (push (list pred (list dst) inferred-p)
                            (entity-record-relations src-ent))))))))
          ;; 3-ary property fact: (prop entity key val)
          ((and (= arity 3)
                (member pred '("prop" "property" "attr") :test #'string=))
           (let ((ent (%ensure-entity entities (first args)))
                 (key (%entity-display-name (second args)))
                 (val (third args)))
             (push (cons key val) (entity-record-properties ent))))
          ;; General n-ary fact
          ((plusp arity)
           (let ((ent (%ensure-entity entities (first args))))
             (dolist (arg (rest args))
               (when (%entity-like-p arg)
                 (%ensure-entity entities arg)))
             (push (list pred (rest args) inferred-p)
                   (entity-record-relations ent)))))))
    (values entities predicates all-tuples)))

(defun %group-edges-by-predicate (edges)
  "Group edge entries (pred target-name target-slug inferred-p) by predicate, sorted."
  (let ((table (make-hash-table :test #'equal))
        (preds '()))
    (dolist (e edges)
      (let ((p (first e)))
        (unless (gethash p table)
          (push p preds))
        (push e (gethash p table))))
    (setf preds (sort preds #'string<))
    (mapcar (lambda (p)
              (cons p (sort (copy-list (gethash p table)) #'string< :key #'second)))
            preds)))

(defun %render-wikilink (slug display-name)
  (if (string= slug display-name)
      (format nil "[[~A]]" slug)
      (format nil "[[~A|~A]]" slug display-name)))

(defun render-entity-note (record)
  "Render Markdown content (with YAML frontmatter, tags, and [[wikilinks]]) for RECORD."
  (with-output-to-string (out)
    (let* ((types (sort (copy-list (entity-record-types record)) #'string<))
           (tags (sort (copy-list (entity-record-tags record)) #'string<))
           (props (sort (copy-list (entity-record-properties record)) #'string< :key #'car))
           (outgoing (%group-edges-by-predicate (entity-record-outgoing record)))
           (incoming (%group-edges-by-predicate (entity-record-incoming record)))
           (relations (sort (copy-list (entity-record-relations record)) #'string<
                            :key (lambda (r) (format nil "~A:~S" (first r) (second r))))))
      ;; YAML frontmatter
      (format out "---~%")
      (format out "title: ~A~%" (%yaml-scalar (entity-record-name record)))
      (format out "type: ~A~%" (%yaml-scalar (or (first types) "entity")))
      (when (> (length types) 1)
        (format out "types:~%")
        (dolist (ty types)
          (format out "  - ~A~%" (%yaml-scalar ty))))
      (format out "tags:~%")
      (dolist (tg tags)
        (format out "  - ~A~%" (%yaml-scalar tg)))
      (dolist (prop props)
        (format out "~A: ~A~%" (car prop) (%yaml-scalar (cdr prop))))
      (format out "---~%~%")
      ;; Heading
      (format out "# ~A~%~%" (entity-record-name record))
      ;; Outgoing predicate sections
      (when outgoing
        (format out "## Outgoing~%~%")
        (dolist (group outgoing)
          (format out "### ~A~%~%" (car group))
          (dolist (edge (cdr group))
            (destructuring-bind (_pred target-name target-slug inferred-p) edge
              (declare (ignore _pred))
              (format out "- ~A~A~%"
                      (%render-wikilink target-slug target-name)
                      (if inferred-p " *(inferred)*" ""))))
          (terpri out)))
      ;; Incoming predicate sections
      (when incoming
        (format out "## Incoming~%~%")
        (dolist (group incoming)
          (format out "### ~A~%~%" (car group))
          (dolist (edge (cdr group))
            (destructuring-bind (_pred source-name source-slug inferred-p) edge
              (declare (ignore _pred))
              (format out "- ~A~A~%"
                      (%render-wikilink source-slug source-name)
                      (if inferred-p " *(inferred)*" ""))))
          (terpri out)))
      ;; Other unary / n-ary relations
      (when relations
        (format out "## Relations~%~%")
        (dolist (rel relations)
          (destructuring-bind (pred rargs inferred-p) rel
            (format out "- **~A**: ~{~A~^, ~}~A~%"
                    pred
                    (mapcar (lambda (arg)
                              (if (%entity-like-p arg)
                                  (let ((d (%entity-display-name arg)))
                                    (%render-wikilink (slugify-note-name d) d))
                                  (%entity-display-name arg)))
                            rargs)
                    (if inferred-p " *(inferred)*" ""))))
        (terpri out)))))

(defun render-index-note (entities predicates fact-count &key (vault-name "Rhema Vault"))
  "Render the Obsidian _index.md Map of Content (MOC) note."
  (let ((entity-list '())
        (pred-list '()))
    (maphash (lambda (_k v) (declare (ignore _k)) (push v entity-list)) entities)
    (setf entity-list (sort entity-list #'string< :key #'entity-record-name))
    (maphash (lambda (k v) (push (cons k v) pred-list)) predicates)
    (setf pred-list (sort pred-list #'string< :key #'car))
    (with-output-to-string (out)
      (format out "---~%")
      (format out "title: ~A~%" (%yaml-scalar vault-name))
      (format out "type: \"moc\"~%")
      (format out "tags:~%  - \"rhema\"~%  - \"rhema/moc\"~%")
      (format out "entities: ~D~%" (length entity-list))
      (format out "facts: ~D~%" fact-count)
      (format out "---~%~%")
      (format out "# ~A — Index~%~%" vault-name)
      (format out "- **Entities:** ~D~%" (length entity-list))
      (format out "- **Facts:** ~D~%" fact-count)
      (format out "- **Predicates:** ~D~%~%" (length pred-list))
      (format out "## Entities~%~%")
      (if entity-list
          (dolist (ent entity-list)
            (let ((types (entity-record-types ent)))
              (format out "- ~A~@[ (`~{~A~^, ~}`)~]~%"
                      (%render-wikilink (entity-record-slug ent) (entity-record-name ent))
                      types)))
          (format out "_No entities recorded._~%"))
      (terpri out)
      (format out "## Predicates~%~%")
      (if pred-list
          (dolist (p pred-list)
            (format out "- **~A** (~D)~%" (car p) (cdr p)))
          (format out "_No predicates recorded._~%"))
      (terpri out))))

(defun export-obsidian-vault (store output-dir &key (include-inferred t) (vault-name "Rhema Vault"))
  "Export STORE's facts, inferred relationships, and entities into an Obsidian Markdown
vault under OUTPUT-DIR. Generates one .md note per entity plus _index.md (MOC).
Returns a summary plist (:output-dir ... :files ... :entity-count ... :fact-count ...)."
  (let ((dir-path (uiop:ensure-directory-pathname (pathname output-dir))))
    (uiop:ensure-all-directories-exist (list dir-path))
    (multiple-value-bind (entities predicates all-tuples)
        (%build-vault-model store include-inferred)
      (let ((written '())
            (entity-list '()))
        (maphash (lambda (_k v) (declare (ignore _k)) (push v entity-list)) entities)
        (setf entity-list (sort entity-list #'string< :key #'entity-record-slug))
        (dolist (ent entity-list)
          (let ((note-path (merge-pathnames (format nil "~A.md" (entity-record-slug ent))
                                            dir-path)))
            (with-open-file (s note-path :direction :output
                                         :if-exists :supersede
                                         :external-format :utf-8)
              (write-string (render-entity-note ent) s))
            (push note-path written)))
        (let ((index-path (merge-pathnames "_index.md" dir-path)))
          (with-open-file (s index-path :direction :output
                                        :if-exists :supersede
                                        :external-format :utf-8)
            (write-string (render-index-note entities predicates (length all-tuples)
                                             :vault-name vault-name)
                          s))
          (push index-path written))
        (list :output-dir dir-path
              :files (nreverse written)
              :entity-count (length entity-list)
              :fact-count (length all-tuples))))))

(defun export-vault (store output-dir &rest args)
  "Alias for EXPORT-OBSIDIAN-VAULT."
  (apply #'export-obsidian-vault store output-dir args))

;; Register with :rhema MCP server hook
(setf rhema:*obsidian-exporter* #'export-obsidian-vault)
