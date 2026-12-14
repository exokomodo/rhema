;;;; src/obsidian.lisp — Obsidian Markdown vault exporter for Rhema Datalog stores

(defpackage :rhema.obsidian
  (:nicknames :rhema/obsidian)
  (:use :cl)
  (:export
   #:slugify-note-name
   #:render-entity-note
   #:render-index-note
   #:export-obsidian-vault
   #:export-vault
   #:import-obsidian-vault
   #:import-vault))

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

;;; ============================================================
;;; Obsidian Markdown Vault Importer
;;; ============================================================

(defun %strip-cr-and-bom (text)
  "Remove UTF-8 BOM if present and normalize CRLF line endings to LF."
  (let ((clean (if (and (plusp (length text))
                        (char= (char text 0) (code-char #xFEFF)))
                   (subseq text 1)
                   text)))
    (remove #\Return clean)))

(defun %split-lines (text)
  "Split LF-normalized TEXT into a list of line strings."
  (uiop:split-string text :separator '(#\Newline)))

(defun %hidden-name-p (name)
  (and (stringp name)
       (plusp (length name))
       (char= (char name 0) #\.)))

(defun %collect-vault-markdown-files (vault-root)
  "Recursively collect non-hidden .md files under VAULT-ROOT, skipping _index.md."
  (let ((found '()))
    (labels ((walk (dir)
               (dolist (f (uiop:directory-files dir))
                 (let ((fname (file-namestring f))
                       (ext (pathname-type f)))
                   (when (and (not (%hidden-name-p fname))
                              (not (string-equal fname "_index.md"))
                              (stringp ext)
                              (string-equal ext "md"))
                     (push f found))))
               (dolist (sub (uiop:subdirectories dir))
                 (let ((dname (car (last (pathname-directory sub)))))
                   (unless (%hidden-name-p dname)
                     (walk sub))))))
      (walk vault-root))
    (sort found #'string< :key #'namestring)))

(defun %strip-md-extension (s)
  (let ((len (length s)))
    (if (and (>= len 3) (string-equal s ".md" :start1 (- len 3)))
        (subseq s 0 (- len 3))
        s)))

(defun %normalize-slug-segments (rel-stem)
  "Normalize each '/' path segment of REL-STEM with SLUGIFY-NOTE-NAME."
  (let ((parts (uiop:split-string rel-stem :separator '(#\/))))
    (format nil "~{~A~^/~}"
            (mapcar #'slugify-note-name parts))))

(defun %file-rel-stem (file vault-root)
  "Return relative path stem (without .md) of FILE under VAULT-ROOT."
  (let* ((rel (enough-namestring file vault-root))
         (no-ext (%strip-md-extension rel)))
    (%normalize-slug-segments (substitute #\/ #\\ no-ext))))

(defun %trim-ws (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun %strip-yaml-comment (line)
  "Strip an unquoted trailing '# ...' YAML comment from LINE (outside [...])."
  (let ((in-single nil)
        (in-double nil)
        (escaped nil)
        (bracket-depth 0)
        (len (length line)))
    (loop for i from 0 below len
          for ch = (char line i)
          do (cond
               (escaped
                (setf escaped nil))
               ((and in-double (char= ch #\\))
                (setf escaped t))
               ((and (not in-single) (char= ch #\"))
                (setf in-double (not in-double)))
               ((and (not in-double) (char= ch #\'))
                (setf in-single (not in-single)))
               ((and (not in-single) (not in-double) (char= ch #\[))
                (incf bracket-depth))
               ((and (not in-single) (not in-double) (char= ch #\]) (plusp bracket-depth))
                (decf bracket-depth))
               ((and (not in-single) (not in-double) (zerop bracket-depth)
                     (char= ch #\#)
                     (or (zerop i)
                         (member (char line (1- i)) '(#\Space #\Tab))))
                (return-from %strip-yaml-comment (%trim-ws (subseq line 0 i))))))
    (%trim-ws line)))

(defun %unescape-double-quoted (inner)
  (with-output-to-string (out)
    (let ((len (length inner))
          (i 0))
      (loop while (< i len) do
        (let ((ch (char inner i)))
          (if (and (char= ch #\\) (< (1+ i) len))
              (let ((esc (char inner (1+ i))))
                (incf i 2)
                (case esc
                  (#\" (write-char #\" out))
                  (#\\ (write-char #\\ out))
                  (#\n (write-char #\Newline out))
                  (#\r (write-char #\Return out))
                  (#\t (write-char #\Tab out))
                  (#\0 (write-char (code-char 0) out))
                  (t (write-char esc out))))
              (progn
                (write-char ch out)
                (incf i))))))))

(defun %unescape-single-quoted (inner)
  (with-output-to-string (out)
    (let ((len (length inner))
          (i 0))
      (loop while (< i len) do
        (let ((ch (char inner i)))
          (if (and (char= ch #\') (< (1+ i) len) (char= (char inner (1+ i)) #\'))
              (progn
                (write-char #\' out)
                (incf i 2))
              (progn
                (write-char ch out)
                (incf i))))))))

(defun %yaml-int-string-p (s)
  (let ((len (length s)))
    (and (plusp len)
         (let ((start (if (member (char s 0) '(#\+ #\-)) 1 0)))
           (and (< start len)
                (loop for i from start below len
                      always (digit-char-p (char s i))))))))

(defun %yaml-float-string-p (s)
  (let ((len (length s))
        (i 0)
        (seen-dot nil)
        (seen-exp nil))
    (when (zerop len) (return-from %yaml-float-string-p nil))
    (when (member (char s 0) '(#\+ #\-))
      (incf i))
    (let ((int-start i))
      (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
      (when (= i int-start) (return-from %yaml-float-string-p nil)))
    (when (and (< i len) (char= (char s i) #\.))
      (setf seen-dot t)
      (incf i)
      (let ((frac-start i))
        (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
        (when (= i frac-start) (return-from %yaml-float-string-p nil))))
    (when (and (< i len) (member (char s i) '(#\e #\E)))
      (setf seen-exp t)
      (incf i)
      (when (and (< i len) (member (char s i) '(#\+ #\-)))
        (incf i))
      (let ((exp-start i))
        (loop while (and (< i len) (digit-char-p (char s i))) do (incf i))
        (when (= i exp-start) (return-from %yaml-float-string-p nil))))
    (and (= i len) (or seen-dot seen-exp))))

(defun %parse-yaml-scalar (raw)
  "Parse a YAML scalar string into a normalized CL scalar (string, integer, float, T, :FALSE, NIL)."
  (let* ((s (%trim-ws raw))
         (len (length s)))
    (cond
      ((zerop len) nil)
      ((and (>= len 2) (char= (char s 0) #\") (char= (char s (1- len)) #\"))
       (%unescape-double-quoted (subseq s 1 (1- len))))
      ((and (>= len 2) (char= (char s 0) #\') (char= (char s (1- len)) #\'))
       (%unescape-single-quoted (subseq s 1 (1- len))))
      ((member s '("true" "True" "TRUE") :test #'string=) t)
      ((member s '("false" "False" "FALSE") :test #'string=) :false)
      ((member s '("null" "Null" "NULL" "~") :test #'string=) nil)
      ((%yaml-int-string-p s) (parse-integer s))
      ((%yaml-float-string-p s)
       (handler-case
           (let ((*read-default-float-format* 'double-float))
             (coerce (read-from-string s) 'double-float))
         (error () s)))
      (t s))))

(defun %parse-yaml-flow-array (raw)
  "Parse a YAML flow sequence like '[a, \"b\", c]' into a list of scalar values."
  (let* ((s (%trim-ws raw))
         (len (length s)))
    (when (and (>= len 2) (char= (char s 0) #\[) (char= (char s (1- len)) #\]))
      (let ((inner (%trim-ws (subseq s 1 (1- len)))))
        (when (string= inner "")
          (return-from %parse-yaml-flow-array nil))
        (let ((items '())
              (start 0)
              (in-single nil)
              (in-double nil)
              (escaped nil)
              (ilen (length inner)))
          (loop for i from 0 below ilen
                for ch = (char inner i)
                do (cond
                     (escaped (setf escaped nil))
                     ((and in-double (char= ch #\\)) (setf escaped t))
                     ((and (not in-single) (char= ch #\")) (setf in-double (not in-double)))
                     ((and (not in-double) (char= ch #\')) (setf in-single (not in-single)))
                     ((and (not in-single) (not in-double) (char= ch #\,))
                      (let ((elem (%parse-yaml-scalar (subseq inner start i))))
                        (when elem (push elem items)))
                      (setf start (1+ i)))))
          (let ((tail (%parse-yaml-scalar (subseq inner start))))
            (when tail (push tail items)))
          (nreverse items))))))

(defun %split-yaml-key-value (line)
  "Split top-level YAML LINE into (values key raw-value) or NIL if not a key-value line."
  (let ((in-single nil)
        (in-double nil)
        (escaped nil)
        (len (length line)))
    (loop for i from 0 below len
          for ch = (char line i)
          do (cond
               (escaped (setf escaped nil))
               ((and in-double (char= ch #\\)) (setf escaped t))
               ((and (not in-single) (char= ch #\")) (setf in-double (not in-double)))
               ((and (not in-double) (char= ch #\')) (setf in-single (not in-single)))
               ((and (not in-single) (not in-double)
                     (char= ch #\:)
                     (or (= (1+ i) len)
                         (member (char line (1+ i)) '(#\Space #\Tab))))
                (let* ((raw-key (%trim-ws (subseq line 0 i)))
                       (key (string-downcase
                             (if (and (>= (length raw-key) 2)
                                      (or (and (char= (char raw-key 0) #\")
                                               (char= (char raw-key (1- (length raw-key))) #\"))
                                          (and (char= (char raw-key 0) #\')
                                               (char= (char raw-key (1- (length raw-key))) #\'))))
                                 (subseq raw-key 1 (1- (length raw-key)))
                                 raw-key)))
                       (val (%strip-yaml-comment (subseq line (1+ i)))))
                  (return-from %split-yaml-key-value (values key val))))))
    nil))

(defun %split-frontmatter-and-body (lines)
  "Split LINES into (values fm-lines body-lines)."
  (if (and lines (string= (%trim-ws (first lines)) "---"))
      (loop for rest on (rest lines)
            for ln = (first rest)
            for trimmed = (%trim-ws ln)
            if (or (string= trimmed "---") (string= trimmed "..."))
              return (values collected (rest rest))
            else
              collect ln into collected
            finally (return (values nil lines)))
      (values nil lines)))

(defun %normalize-tag-value (tag)
  (let* ((raw (%trim-ws (if (stringp tag) tag (princ-to-string tag))))
         (no-hash (if (and (plusp (length raw)) (char= (char raw 0) #\#))
                      (subseq raw 1)
                      raw)))
    (substitute #\- #\Space (string-downcase no-hash))))

(defun %extract-tags-from-value (raw-val)
  "Parse frontmatter tags from either flow array, comma/space string, or scalar."
  (let ((flow (%parse-yaml-flow-array raw-val)))
    (cond
      (flow
       (remove "" (mapcar #'%normalize-tag-value flow) :test #'string=))
      ((and (>= (length raw-val) 2) (char= (char raw-val 0) #\[))
       nil)
      (t
       (let ((scalar (%parse-yaml-scalar raw-val)))
         (when (stringp scalar)
           (let ((parts (if (find #\, scalar)
                            (uiop:split-string scalar :separator '(#\,))
                            (uiop:split-string scalar :separator '(#\Space #\Tab)))))
             (remove "" (mapcar #'%normalize-tag-value parts) :test #'string=))))))))

(defun %parse-yaml-frontmatter (fm-lines)
  "Parse FM-LINES into (values title tags-list props-alist)."
  (let ((title nil)
        (tags '())
        (props '())
        (len (length fm-lines))
        (idx 0))
    (flet ((add-tag (tg)
             (let ((clean (%normalize-tag-value tg)))
               (when (plusp (length clean))
                 (pushnew clean tags :test #'string=)))))
      (loop while (< idx len) do
        (let* ((line (nth idx fm-lines))
               (trimmed (%strip-yaml-comment line)))
          (cond
            ((or (string= trimmed "")
                 (char= (char trimmed 0) #\#)
                 (member (char line 0) '(#\Space #\Tab)))
             (incf idx))
            (t
             (multiple-value-bind (key raw-val) (%split-yaml-key-value line)
               (incf idx)
               (when (and key (plusp (length key)))
                 (cond
                   ;; Empty value may be followed by block YAML list `- item`
                   ((string= raw-val "")
                    (let ((items '()))
                      (loop while (< idx len)
                            for next-line = (nth idx fm-lines)
                            for next-trim = (%strip-yaml-comment next-line)
                            while (or (string= next-trim "")
                                      (char= (char next-trim 0) #\#)
                                      (and (>= (length next-trim) 2)
                                           (char= (char next-trim 0) #\-)
                                           (member (char next-trim 1) '(#\Space #\Tab)))
                                      (string= next-trim "-")
                                      (and (plusp (length next-line))
                                           (member (char next-line 0) '(#\Space #\Tab))))
                            do (when (and (>= (length next-trim) 2)
                                          (char= (char next-trim 0) #\-)
                                          (member (char next-trim 1) '(#\Space #\Tab)))
                                 (let ((item (%parse-yaml-scalar (subseq next-trim 2))))
                                   (when item (push item items))))
                               (incf idx))
                      (setf items (nreverse items))
                      (when items
                        (if (member key '("tags" "tag") :test #'string=)
                            (dolist (it items) (add-tag it))
                            (dolist (it items)
                              (when (or (stringp it) (numberp it) (eq it t) (eq it :false))
                                (push (cons key it) props)))))))
                   ;; Flow array value `[a, b]`
                   ((and (>= (length raw-val) 2)
                         (char= (char raw-val 0) #\[)
                         (char= (char raw-val (1- (length raw-val))) #\]))
                    (let ((items (%parse-yaml-flow-array raw-val)))
                      (if (member key '("tags" "tag") :test #'string=)
                          (dolist (it items) (add-tag it))
                          (dolist (it items)
                            (when (or (stringp it) (numberp it) (eq it t) (eq it :false))
                              (push (cons key it) props))))))
                   ;; Tags string scalar
                   ((member key '("tags" "tag") :test #'string=)
                    (dolist (tg (%extract-tags-from-value raw-val))
                      (add-tag tg)))
                   ;; Title scalar
                   ((string= key "title")
                    (let ((val (%parse-yaml-scalar raw-val)))
                      (when val
                        (setf title (if (stringp val) val (princ-to-string val))))))
                   ;; Generic scalar property
                   (t
                    (let ((val (%parse-yaml-scalar raw-val)))
                      (when (or (stringp val) (numberp val) (eq val t) (eq val :false))
                        (push (cons key val) props)))))))))))
      (values title (nreverse tags) (nreverse props)))))

(defun %extract-heading-title (body-lines)
  "Return the text of the first ATX `# Heading' in BODY-LINES, or NIL."
  (let ((in-fence nil))
    (dolist (line body-lines nil)
      (let ((trimmed (%trim-ws line)))
        (cond
          ((or (uiop:string-prefix-p "```" trimmed)
               (uiop:string-prefix-p "~~~" trimmed))
           (setf in-fence (not in-fence)))
          ((and (not in-fence)
                (uiop:string-prefix-p "# " trimmed))
           (let ((text (%trim-ws (subseq trimmed 2))))
             (when (plusp (length text))
               (return text)))))))))

(defun %extract-wikilinks-from-line (line)
  "Extract raw wikilink target strings from LINE (skipping inline code spans and ![[embeds]])."
  (let ((targets '())
        (len (length line))
        (i 0)
        (in-code nil))
    (loop while (< i len) do
      (let ((ch (char line i)))
        (cond
          ((char= ch #\`)
           (setf in-code (not in-code))
           (incf i))
          ((and (not in-code)
                (char= ch #\[)
                (< (1+ i) len)
                (char= (char line (1+ i)) #\[)
                (or (zerop i) (not (char= (char line (1- i)) #\!))))
           (let ((close (search "]]" line :start2 (+ i 2))))
             (if close
                 (let* ((inner (subseq line (+ i 2) close))
                        (pipe (position #\| inner))
                        (before-alias (if pipe (subseq inner 0 pipe) inner))
                        (hash (position #\# before-alias))
                        (raw-target (%trim-ws (if hash
                                                  (subseq before-alias 0 hash)
                                                  before-alias)))
                        (clean (%strip-md-extension raw-target)))
                   (when (plusp (length clean))
                     (push clean targets))
                   (setf i (+ close 2)))
                 (incf i))))
          (t
           (incf i)))))
    (nreverse targets)))

(defun %inline-tag-char-p (ch)
  (or (alphanumericp ch)
      (member ch '(#\_ #\- #\/))))

(defun %extract-inline-tags-from-line (line)
  "Extract inline Obsidian `#tag' tokens from LINE (outside inline code)."
  (let ((tags '())
        (len (length line))
        (i 0)
        (in-code nil))
    (loop while (< i len) do
      (let ((ch (char line i)))
        (cond
          ((char= ch #\`)
           (setf in-code (not in-code))
           (incf i))
          ((and (not in-code)
                (char= ch #\#)
                (or (zerop i)
                    (member (char line (1- i)) '(#\Space #\Tab #\()))
                (< (1+ i) len)
                (alpha-char-p (char line (1+ i))))
           (let ((j (1+ i)))
             (loop while (and (< j len) (%inline-tag-char-p (char line j)))
                   do (incf j))
             (push (%normalize-tag-value (subseq line (1+ i) j)) tags)
             (setf i j)))
          (t
           (incf i)))))
    (nreverse tags)))

(defun %rhema-exported-note-p (tags)
  "Return T if TAGS indicate a note produced by EXPORT-OBSIDIAN-VAULT."
  (some (lambda (tg)
          (or (string= tg "rhema")
              (uiop:string-prefix-p "rhema/" tg)))
        tags))

(defun %parse-note-body (body-lines rhema-note-p)
  "Extract wikilink raw targets and inline tags from BODY-LINES."
  (let ((links '())
        (inline-tags '())
        (in-fence nil)
        (in-incoming nil))
    (dolist (line body-lines)
      (let ((trimmed (%trim-ws line)))
        (cond
          ((or (uiop:string-prefix-p "```" trimmed)
               (uiop:string-prefix-p "~~~" trimmed))
           (setf in-fence (not in-fence)))
          ((not in-fence)
           (when rhema-note-p
             (cond
               ((string-equal trimmed "## Incoming")
                (setf in-incoming t))
               ((or (uiop:string-prefix-p "# " trimmed)
                    (uiop:string-prefix-p "## " trimmed))
                (setf in-incoming nil))))
           (unless (or in-incoming
                       (and rhema-note-p
                            (>= (length trimmed) 12)
                            (string= trimmed "*(inferred)*"
                                     :start1 (- (length trimmed) 12))))
             (dolist (lnk (%extract-wikilinks-from-line line))
               (pushnew lnk links :test #'string=))
             (dolist (tg (%extract-inline-tags-from-line line))
               (pushnew tg inline-tags :test #'string=)))))))
    (values (nreverse links) (nreverse inline-tags))))

(defun %register-vault-lookup (lookup key slug)
  (unless (gethash key lookup)
    (setf (gethash key lookup) slug)))

(defun %resolve-wikilink-target (raw-target lookup)
  "Resolve RAW-TARGET against vault LOOKUP table, or normalize cleanly."
  (let* ((norm (%normalize-slug-segments (substitute #\/ #\\ raw-target)))
         (low (string-downcase norm))
         (kebab (substitute #\- #\Space low)))
    (or (gethash norm lookup)
        (gethash low lookup)
        (gethash kebab lookup)
        norm)))

(defun import-obsidian-vault (vault-dir &optional store)
  "Recursively import an Obsidian Markdown vault under VAULT-DIR into STORE (or a new store).
Skips hidden directories (such as .obsidian) and generated _index.md MOCs.
Asserts normalized facts:
  (:note slug title)
  (:note-tag slug tag)
  (:links-to src target)
  (:note-prop slug key val)
Returns (values store summary-plist)."
  (let* ((dir-path (uiop:ensure-directory-pathname (pathname vault-dir))))
    (unless (uiop:directory-exists-p dir-path)
      (error 'rhema:rhema-error
             :message (format nil "Obsidian vault directory does not exist: ~A" vault-dir)))
    (let* ((vault-root (uiop:ensure-directory-pathname (or (ignore-errors (truename dir-path))
                                                         dir-path)))
           (files (%collect-vault-markdown-files vault-root))
           (target-store (or store (rhema:make-store)))
           (lookup (make-hash-table :test #'equal))
           (parsed-notes '())
           (note-count 0)
           (tag-count 0)
           (link-count 0)
           (prop-count 0))
      ;; Pass 1: compute canonical slugs and build lookup index for wikilink resolution
      (dolist (file files)
        (let* ((slug (%file-rel-stem file vault-root))
               (file-stem (slugify-note-name (pathname-name file))))
          (%register-vault-lookup lookup slug slug)
          (%register-vault-lookup lookup (string-downcase slug) slug)
          (%register-vault-lookup lookup (substitute #\- #\Space (string-downcase slug)) slug)
          (%register-vault-lookup lookup file-stem slug)
          (%register-vault-lookup lookup (string-downcase file-stem) slug)
          (%register-vault-lookup lookup (substitute #\- #\Space (string-downcase file-stem)) slug)
          (push (list file slug file-stem) parsed-notes)))
      (setf parsed-notes (nreverse parsed-notes))
      ;; Pass 2: parse frontmatter + body and assert normalized facts
      (dolist (entry parsed-notes)
        (destructuring-bind (file slug file-stem) entry
          (let* ((raw-text (%strip-cr-and-bom (uiop:read-file-string file :external-format :utf-8)))
                 (lines (%split-lines raw-text)))
            (multiple-value-bind (fm-lines body-lines) (%split-frontmatter-and-body lines)
              (multiple-value-bind (fm-title fm-tags props) (%parse-yaml-frontmatter fm-lines)
                (let* ((rhema-note-p (%rhema-exported-note-p fm-tags))
                       (title (or fm-title (%extract-heading-title body-lines) file-stem)))
                  (multiple-value-bind (raw-links inline-tags)
                      (%parse-note-body body-lines rhema-note-p)
                    (rhema:assert-fact target-store :note slug title)
                    (incf note-count)
                    (let ((all-tags fm-tags))
                      (dolist (it inline-tags)
                        (pushnew it all-tags :test #'string=))
                      (dolist (tg all-tags)
                        (multiple-value-bind (_tup added-p)
                            (rhema:assert-fact target-store :note-tag slug tg)
                          (declare (ignore _tup))
                          (when added-p (incf tag-count)))))
                    (dolist (prop props)
                      (multiple-value-bind (_tup added-p)
                          (rhema:assert-fact target-store :note-prop slug (car prop) (cdr prop))
                        (declare (ignore _tup))
                        (when added-p (incf prop-count))))
                    (dolist (raw-tgt raw-links)
                      (let ((resolved (%resolve-wikilink-target raw-tgt lookup)))
                        (unless (string= slug resolved)
                          (multiple-value-bind (_tup added-p)
                              (rhema:assert-fact target-store :links-to slug resolved)
                            (declare (ignore _tup))
                            (when added-p (incf link-count)))))))))))))
      (values target-store
              (list :vault-dir vault-root
                    :files files
                    :note-count note-count
                    :tag-count tag-count
                    :link-count link-count
                    :prop-count prop-count
                    :fact-count (rhema:fact-count target-store :include-inferred nil))))))

(defun import-vault (vault-dir &optional store)
  "Alias for IMPORT-OBSIDIAN-VAULT."
  (import-obsidian-vault vault-dir store))

;; Register with :rhema MCP server hooks
(setf rhema:*obsidian-exporter* #'export-obsidian-vault)
(setf rhema:*obsidian-importer* #'import-obsidian-vault)
