;;;; src/dron.lisp — S-expression DRON parser, formatter, and Rhema store serialization

(defpackage :rhema.dron
  (:nicknames :rhema/dron)
  (:use :cl)
  (:export
   ;; Conditions & settings
   #:dron-parse-error
   #:dron-parse-error-offset
   #:dron-parse-error-line
   #:dron-parse-error-column
   #:*max-dron-depth*
   #:*enforce-int64*

   ;; DRON AST types, constructors, predicates, accessors
   #:+dron-nil+
   #:+dron-false+
   #:dron-nil
   #:dron-nil-p
   #:dron-false
   #:dron-false-p
   #:dron-bool-p
   #:dron-bool-value
   #:make-dron-bool
   #:dron-symbol
   #:make-dron-symbol
   #:dron-symbol-p
   #:dron-symbol-name
   #:dron-keyword
   #:make-dron-keyword
   #:dron-keyword-p
   #:dron-keyword-name
   #:dron-ref
   #:make-dron-ref
   #:dron-ref-p
   #:dron-ref-name
   #:dron-tagged
   #:make-dron-tagged
   #:dron-tagged-p
   #:dron-tagged-tag
   #:dron-tagged-value
   #:dron-map
   #:make-dron-map
   #:dron-map-p
   #:dron-map-entries
   #:dron-map-alist
   #:dron-map-get
   #:dron-map-set
   #:dron-bytes-p
   #:dron-equal

   ;; Text parser & formatter
   #:dron-parse
   #:parse-dron
   #:dron-format
   #:format-dron
   #:dron-encode
   #:dron->cl
   #:cl->dron

   ;; Store serialization
   #:store->dron
   #:dron->store
   #:save-store-dron
   #:load-store-dron))

(in-package :rhema.dron)

;;; ============================================================
;;; Conditions & Configuration
;;; ============================================================

(define-condition dron-parse-error (rhema:rhema-error)
  ((offset :initarg :offset :reader dron-parse-error-offset :initform 0)
   (line   :initarg :line   :reader dron-parse-error-line   :initform 1)
   (column :initarg :column :reader dron-parse-error-column :initform 1))
  (:documentation "Condition signalled on malformed DRON text input."))

(defvar *max-dron-depth* 128
  "Maximum nesting depth permitted by DRON-PARSE and DRON-FORMAT.")

(defvar *enforce-int64* t
  "When true, DRON-PARSE rejects integers outside signed 64-bit range.")

(defconstant +int64-min+ -9223372036854775808)
(defconstant +int64-max+  9223372036854775807)

;;; ============================================================
;;; DRON Value Representation
;;; ============================================================

(defstruct (dron-nil (:constructor %make-dron-nil ()))
  "Singleton representation of DRON `nil'.")

(defstruct (dron-false (:constructor %make-dron-false ()))
  "Singleton representation of DRON `#f' (distinct from `nil' and `()').")

(defvar +dron-nil+ (%make-dron-nil)
  "Canonical DRON nil value.")

(defvar +dron-false+ (%make-dron-false)
  "Canonical DRON false boolean value.")

(defun dron-bool-p (value)
  "Return T if VALUE represents a DRON boolean (`#t' or `#f')."
  (or (eq value t) (dron-false-p value)))

(defun dron-bool-value (value)
  "Return CL T for `#t', NIL for `#f'."
  (eq value t))

(defun make-dron-bool (flag)
  "Construct a DRON boolean from generalized boolean FLAG."
  (if flag t +dron-false+))

(defstruct (dron-symbol (:constructor make-dron-symbol (name)))
  "Case-sensitive DRON bare symbol."
  (name "" :type string))

(defstruct (dron-keyword (:constructor make-dron-keyword (name)))
  "Case-sensitive DRON keyword (`:name')."
  (name "" :type string))

(defstruct (dron-ref (:constructor make-dron-ref (name)))
  "Case-sensitive DRON reference identifier (`@name')."
  (name "" :type string))

(defstruct (dron-tagged (:constructor make-dron-tagged (tag value)))
  "Tagged DRON value (`^tag value' / `#tag value')."
  (tag "" :type string)
  (value nil))

(defstruct (dron-map (:constructor %make-dron-map (entries)))
  "Ordered DRON key-value map (`{k1 v1 ...}')."
  (entries '() :type list))

(defun dron-bytes-p (value)
  "Return T if VALUE is a byte vector representing DRON `#x\"...\"' bytes."
  (typep value '(vector (unsigned-byte 8))))

(defun %make-byte-vector (bytes-list)
  "Build a simple (unsigned-byte 8) vector from a list of byte integers."
  (let* ((len (length bytes-list))
         (vec (make-array len :element-type '(unsigned-byte 8))))
    (loop for b in bytes-list
          for i from 0
          do (setf (aref vec i) b))
    vec))

(defun %dron-float-equal (a b)
  "Compare two DRON floats (treating two NaNs as equal if encountered)."
  #+sbcl
  (if (and (sb-ext:float-nan-p a) (sb-ext:float-nan-p b))
      t
      (= a b))
  #-sbcl
  (= a b))

(defun dron-equal (a b)
  "Deep structural equality for DRON values (order-insensitive on maps)."
  (cond
    ((eq a b) t)
    ((and (dron-nil-p a) (dron-nil-p b)) t)
    ((and (dron-false-p a) (dron-false-p b)) t)
    ((and (integerp a) (integerp b)) (= a b))
    ((and (floatp a) (floatp b)) (%dron-float-equal a b))
    ((and (stringp a) (stringp b)) (string= a b))
    ((and (dron-bytes-p a) (dron-bytes-p b))
     (and (= (length a) (length b))
          (every #'= a b)))
    ((and (dron-symbol-p a) (dron-symbol-p b))
     (string= (dron-symbol-name a) (dron-symbol-name b)))
    ((and (dron-keyword-p a) (dron-keyword-p b))
     (string= (dron-keyword-name a) (dron-keyword-name b)))
    ((and (dron-ref-p a) (dron-ref-p b))
     (string= (dron-ref-name a) (dron-ref-name b)))
    ((and (dron-tagged-p a) (dron-tagged-p b))
     (and (string= (dron-tagged-tag a) (dron-tagged-tag b))
          (dron-equal (dron-tagged-value a) (dron-tagged-value b))))
    ((and (listp a) (listp b))
     (and (= (length a) (length b))
          (every #'dron-equal a b)))
    ((and (dron-map-p a) (dron-map-p b))
     (let ((ea (dron-map-entries a))
           (eb (dron-map-entries b)))
       (and (= (length ea) (length eb))
            (every (lambda (pair)
                     (multiple-value-bind (bval found)
                         (dron-map-get b (car pair))
                       (and found (dron-equal (cdr pair) bval))))
                   ea))))
    (t nil)))

(defun dron-map-alist (map)
  "Return a fresh alist copy of MAP's ordered (key . value) pairs."
  (copy-alist (dron-map-entries map)))

(defun %map-key-matches-p (entry-key target-key)
  "Match map entry key against TARGET-KEY (supporting string/CL-keyword convenience)."
  (or (dron-equal entry-key target-key)
      (and (keywordp target-key)
           (dron-keyword-p entry-key)
           (string-equal (symbol-name target-key) (dron-keyword-name entry-key)))))

(defun dron-map-get (map key &optional default)
  "Lookup KEY in DRON-MAP. Returns (values value found-p)."
  (unless (dron-map-p map)
    (return-from dron-map-get (values default nil)))
  (dolist (pair (dron-map-entries map) (values default nil))
    (when (%map-key-matches-p (car pair) key)
      (return-from dron-map-get (values (cdr pair) t)))))

(defun dron-map-set (map key value)
  "Set KEY to VALUE in DRON-MAP, replacing an existing entry in-place or appending."
  (let ((cell (find-if (lambda (pair) (dron-equal (car pair) key))
                       (dron-map-entries map))))
    (if cell
        (setf (cdr cell) value)
        (setf (dron-map-entries map)
              (append (dron-map-entries map) (list (cons key value))))))
  map)

(defun make-dron-map (&rest key-value-pairs)
  "Construct a DRON-MAP from alternating key/value arguments or a single alist."
  (let ((m (%make-dron-map nil)))
    (cond
      ((and (= (length key-value-pairs) 1)
            (listp (first key-value-pairs)))
       (dolist (pair (first key-value-pairs) m)
         (dron-map-set m (car pair) (cdr pair))))
      ((evenp (length key-value-pairs))
       (loop for (k v) on key-value-pairs by #'cddr
             do (dron-map-set m k v))
       m)
      (t
       (error 'rhema:rhema-error
              :message "make-dron-map requires an even number of key/value arguments")))))

;;; ============================================================
;;; S-Expression DRON Text Parser
;;; ============================================================

(defstruct (%parser (:constructor %make-parser (src)))
  (src "" :type string)
  (len 0 :type fixnum)
  (pos 0 :type fixnum)
  (line 1 :type fixnum)
  (column 1 :type fixnum))

(defun %delim-char-p (ch)
  (let ((code (char-code ch)))
    (or (<= code #x20)
        (char= ch #\()
        (char= ch #\))
        (char= ch #\{)
        (char= ch #\})
        (char= ch #\")
        (char= ch #\;))))

(defun %ident-start-p (ch)
  (let ((code (char-code ch)))
    (and (not (%delim-char-p ch))
         (/= code #x7F)
         (not (char= ch #\:))
         (not (char= ch #\@))
         (not (char= ch #\^))
         (not (char= ch #\#)))))

(defun %ident-cont-p (ch)
  (and (not (%delim-char-p ch))
       (/= (char-code ch) #x7F)))

(defun %hex-digit-val (ch)
  (let ((code (char-code ch)))
    (cond
      ((<= (char-code #\0) code (char-code #\9)) (- code (char-code #\0)))
      ((<= (char-code #\a) code (char-code #\f)) (+ 10 (- code (char-code #\a))))
      ((<= (char-code #\A) code (char-code #\F)) (+ 10 (- code (char-code #\A))))
      (t nil))))

(defun %ascii-digit-p (ch)
  (<= (char-code #\0) (char-code ch) (char-code #\9)))

(defun %p-peek (p &optional (offset 0))
  (let ((idx (+ (%parser-pos p) offset)))
    (when (< idx (%parser-len p))
      (char (%parser-src p) idx))))

(defun %p-advance (p)
  (let ((pos (%parser-pos p)))
    (when (< pos (%parser-len p))
      (let ((ch (char (%parser-src p) pos)))
        (if (char= ch #\Newline)
            (progn
              (incf (%parser-line p))
              (setf (%parser-column p) 1))
            (incf (%parser-column p)))
        (incf (%parser-pos p))
        ch))))

(defun %p-fail (p msg &optional off ln col)
  (let ((o (or off (%parser-pos p)))
        (l (or ln (%parser-line p)))
        (c (or col (%parser-column p))))
    (error 'dron-parse-error
           :offset o
           :line l
           :column c
           :message (format nil "DRON parse error at ~D:~D: ~A" l c msg))))

(defun %p-skip-ws (p)
  (loop while (< (%parser-pos p) (%parser-len p)) do
    (let ((ch (%p-peek p)))
      (cond
        ((or (char= ch #\Space) (char= ch #\Tab)
             (char= ch #\Return) (char= ch #\Newline))
         (%p-advance p))
        ((char= ch #\;)
         (loop while (and (< (%parser-pos p) (%parser-len p))
                          (not (char= (%p-peek p) #\Newline)))
               do (%p-advance p)))
        (t (return))))))

(defun %p-read-ident (p)
  (let ((start (%parser-pos p)))
    (loop while (and (< (%parser-pos p) (%parser-len p))
                     (%ident-cont-p (%p-peek p)))
          do (%p-advance p))
    (subseq (%parser-src p) start (%parser-pos p))))

(defun %p-parse-string (p)
  (let ((start-off (%parser-pos p))
        (start-ln (%parser-line p))
        (start-col (%parser-column p)))
    (%p-advance p) ; opening '"'
    (let ((chars
            (with-output-to-string (out)
              (loop
                (when (>= (%parser-pos p) (%parser-len p))
                  (%p-fail p "unterminated string literal" start-off start-ln start-col))
                (let ((ch (%p-peek p)))
                  (cond
                    ((char= ch #\")
                     (%p-advance p)
                     (return))
                    ((< (char-code ch) #x20)
                     (%p-fail p "unescaped control character in string"))
                    ((char= ch #\\)
                     (let ((esc-off (%parser-pos p))
                           (esc-ln (%parser-line p))
                           (esc-col (%parser-column p)))
                       (%p-advance p)
                       (when (>= (%parser-pos p) (%parser-len p))
                         (%p-fail p "unterminated escape in string" esc-off esc-ln esc-col))
                       (let ((esc (%p-advance p)))
                         (case esc
                           (#\" (write-char #\" out))
                           (#\\ (write-char #\\ out))
                           (#\n (write-char #\Newline out))
                           (#\r (write-char #\Return out))
                           (#\t (write-char #\Tab out))
                           (#\0 (write-char (code-char 0) out))
                           (#\x
                            (let ((c1 (%p-peek p 0))
                                  (c2 (%p-peek p 1)))
                              (unless (and c1 c2)
                                (%p-fail p "incomplete \\xHH escape in string" esc-off esc-ln esc-col))
                              (let ((hi (%hex-digit-val c1))
                                    (lo (%hex-digit-val c2)))
                                (unless (and hi lo)
                                  (%p-fail p "invalid \\xHH escape in string" esc-off esc-ln esc-col))
                                (%p-advance p)
                                (%p-advance p)
                                (write-char (code-char (logior (ash hi 4) lo)) out))))
                           (t
                            (%p-fail p (format nil "unknown escape sequence '\\~C'" esc)
                                     esc-off esc-ln esc-col))))))
                    (t
                     (write-char (%p-advance p) out))))))))
      chars)))

(defun %p-parse-bytes (p)
  (let ((start-off (%parser-pos p))
        (start-ln (%parser-line p))
        (start-col (%parser-column p))
        (bytes '()))
    ;; Consume '#x"'
    (%p-advance p)
    (%p-advance p)
    (%p-advance p)
    (loop
      (when (>= (%parser-pos p) (%parser-len p))
        (%p-fail p "unterminated #x\"...\" literal" start-off start-ln start-col))
      (let ((c1 (%p-peek p)))
        (when (char= c1 #\")
          (%p-advance p)
          (return (%make-byte-vector (nreverse bytes))))
        (let ((hi (%hex-digit-val c1)))
          (unless hi
            (%p-fail p "invalid hex digit in #x\"...\" literal"))
          (%p-advance p)
          (when (or (>= (%parser-pos p) (%parser-len p))
                    (char= (%p-peek p) #\"))
            (%p-fail p "odd number of hex digits in #x\"...\" literal"))
          (let* ((c2 (%p-peek p))
                 (lo (%hex-digit-val c2)))
            (unless lo
              (%p-fail p "invalid hex digit in #x\"...\" literal"))
            (%p-advance p)
            (push (logior (ash hi 4) lo) bytes)))))))

(defun %number-start-p (p)
  (let ((ch (%p-peek p 0)))
    (and ch
         (or (%ascii-digit-p ch)
             (and (or (char= ch #\-) (char= ch #\+))
                  (let ((next (%p-peek p 1)))
                    (and next (%ascii-digit-p next))))))))

(defun %check-int64-range (p val off ln col)
  (when (and *enforce-int64*
             (not (<= +int64-min+ val +int64-max+)))
    (%p-fail p "integer literal out of signed 64-bit range" off ln col))
  val)

(defun %parse-number-token (p tok off ln col)
  (let ((len (length tok))
        (i 0)
        (neg nil))
    (cond
      ((char= (char tok i) #\-)
       (setf neg t)
       (incf i))
      ((char= (char tok i) #\+)
       (incf i)))
    ;; Hex integer: 0x... / 0X...
    (when (and (< (1+ i) len)
               (char= (char tok i) #\0)
               (member (char tok (1+ i)) '(#\x #\X)))
      (incf i 2)
      (when (>= i len)
        (%p-fail p "invalid hex integer literal" off ln col))
      (let ((mag 0))
        (loop for k from i below len
              for d = (%hex-digit-val (char tok k))
              do (unless d
                   (%p-fail p "invalid hex integer literal" off ln col))
                 (setf mag (+ (* mag 16) d)))
        (return-from %parse-number-token
          (%check-int64-range p (if neg (- mag) mag) off ln col))))
    ;; Decimal integer or float
    (let ((has-dot nil)
          (has-exp nil)
          (j i))
      (loop while (and (< j len) (%ascii-digit-p (char tok j))) do (incf j))
      (when (= j i)
        (%p-fail p "invalid numeric literal" off ln col))
      (when (and (< j len) (char= (char tok j) #\.))
        (setf has-dot t)
        (incf j)
        (let ((frac-start j))
          (loop while (and (< j len) (%ascii-digit-p (char tok j))) do (incf j))
          (when (= j frac-start)
            (%p-fail p "expected digits after decimal point" off ln col))))
      (when (and (< j len) (member (char tok j) '(#\e #\E)))
        (setf has-exp t)
        (incf j)
        (when (and (< j len) (member (char tok j) '(#\+ #\-)))
          (incf j))
        (let ((exp-start j))
          (loop while (and (< j len) (%ascii-digit-p (char tok j))) do (incf j))
          (when (= j exp-start)
            (%p-fail p "expected digits in exponent" off ln col))))
      (when (/= j len)
        (%p-fail p "invalid numeric literal" off ln col))
      (if (and (not has-dot) (not has-exp))
          (let ((mag (parse-integer tok :start i :end len)))
            (%check-int64-range p (if neg (- mag) mag) off ln col))
          (handler-case
              (let* ((*read-default-float-format* 'double-float)
                     (val (coerce (read-from-string tok) 'double-float)))
                #+sbcl
                (when (or (sb-ext:float-nan-p val) (sb-ext:float-infinity-p val))
                  (%p-fail p "floating literal out of range" off ln col))
                val)
            (error ()
              (%p-fail p "floating literal out of range" off ln col)))))))

(defun %p-parse-value (p depth)
  (%p-skip-ws p)
  (when (>= (%parser-pos p) (%parser-len p))
    (%p-fail p "unexpected end of input"))
  (when (> depth *max-dron-depth*)
    (%p-fail p "maximum nesting depth exceeded"))
  (let ((start-off (%parser-pos p))
        (start-ln (%parser-line p))
        (start-col (%parser-column p))
        (ch (%p-peek p)))
    (cond
      ((char= ch #\")
       (%p-parse-string p))

      ((char= ch #\#)
       (let ((c1 (%p-peek p 1))
             (c2 (%p-peek p 2)))
         (cond
           ((and (eql c1 #\x) (eql c2 #\"))
            (%p-parse-bytes p))
           ((and (member c1 '(#\t #\f))
                 (or (null c2) (%delim-char-p c2)))
            (%p-advance p)
            (%p-advance p)
            (if (char= c1 #\t) t +dron-false+))
           ((and c1 (%ident-start-p c1)
                 (not (and (member c1 '(#\t #\f)) c2 (%ascii-digit-p c2))))
            ;; Support `#tag value` tagged syntax in addition to Summa `^tag value`
            (%p-advance p)
            (let ((tag (%p-read-ident p)))
              (make-dron-tagged tag (%p-parse-value p (1+ depth)))))
           (t
            (%p-fail p "invalid '#' dispatch token" start-off start-ln start-col)))))

      ((char= ch #\()
       (%p-advance p)
       (let ((items '()))
         (loop
           (%p-skip-ws p)
           (when (>= (%parser-pos p) (%parser-len p))
             (%p-fail p "unterminated list '('" start-off start-ln start-col))
           (when (char= (%p-peek p) #\))
             (%p-advance p)
             (return (nreverse items)))
           (push (%p-parse-value p (1+ depth)) items))))

      ((char= ch #\{)
       (%p-advance p)
       (let ((map (%make-dron-map nil)))
         (loop
           (%p-skip-ws p)
           (when (>= (%parser-pos p) (%parser-len p))
             (%p-fail p "unterminated map '{'" start-off start-ln start-col))
           (when (char= (%p-peek p) #\})
             (%p-advance p)
             (return map))
           (let ((k (%p-parse-value p (1+ depth))))
             (%p-skip-ws p)
             (when (>= (%parser-pos p) (%parser-len p))
               (%p-fail p "unterminated map '{'" start-off start-ln start-col))
             (when (char= (%p-peek p) #\})
               (%p-fail p "odd number of forms in map"))
             (let ((v (%p-parse-value p (1+ depth))))
               (dron-map-set map k v))))))

      ((or (char= ch #\)) (char= ch #\}))
       (%p-fail p (format nil "unexpected closing delimiter '~C'" ch)
                start-off start-ln start-col))

      ((member ch '(#\: #\@ #\^))
       (%p-advance p)
       (let ((next (%p-peek p)))
         (unless (and next (%ident-start-p next))
           (%p-fail p (format nil "expected identifier after '~C'" ch)
                    start-off start-ln start-col)))
       (let ((name (%p-read-ident p)))
         (ecase ch
           (#\: (make-dron-keyword name))
           (#\@ (make-dron-ref name))
           (#\^ (make-dron-tagged name (%p-parse-value p (1+ depth)))))))

      ((%number-start-p p)
       (let ((tok-start (%parser-pos p)))
         (loop while (and (< (%parser-pos p) (%parser-len p))
                          (not (%delim-char-p (%p-peek p))))
               do (%p-advance p))
         (%parse-number-token p (subseq (%parser-src p) tok-start (%parser-pos p))
                              start-off start-ln start-col)))

      ((%ident-start-p ch)
       (let ((tok (%p-read-ident p)))
         (if (string= tok "nil")
             +dron-nil+
             (make-dron-symbol tok))))

      (t
       (%p-fail p (format nil "unexpected character '~C'" ch)
                start-off start-ln start-col)))))

(defun dron-parse (text)
  "Parse S-expression DRON TEXT string into a DRON value."
  (unless (stringp text)
    (error 'dron-parse-error :message "DRON input must be a string"))
  (let ((p (%make-parser text)))
    (setf (%parser-len p) (length text))
    (let ((val (%p-parse-value p 0)))
      (%p-skip-ws p)
      (when (< (%parser-pos p) (%parser-len p))
        (%p-fail p "unexpected trailing input after root value"))
      val)))

(defun parse-dron (text)
  "Alias for DRON-PARSE."
  (dron-parse text))

;;; ============================================================
;;; S-Expression DRON Text Formatter
;;; ============================================================

(defun %dron-scalar-p (v)
  (and (not (dron-tagged-p v))
       (not (dron-map-p v))
       (not (hash-table-p v))
       (not (consp v))))

(defun %list-inline-friendly-p (lst)
  (and (<= (length lst) 4)
       (every #'%dron-scalar-p lst)))

(defun %write-dron-string (s out)
  (write-char #\" out)
  (loop for ch across s
        for code = (char-code ch)
        do (case ch
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (t (cond
                  ((zerop code) (write-string "\\0" out))
                  ((or (< code #x20) (= code #x7F))
                   (format out "\\x~(~2,'0X~)" code))
                  (t (write-char ch out))))))
  (write-char #\" out))

(defun %write-dron-float (val out)
  (let ((d (coerce val 'double-float)))
    #+sbcl
    (when (or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
      (error 'rhema:rhema-error :message "Non-finite float cannot be formatted as DRON"))
    (let* ((*read-default-float-format* 'double-float)
           (raw (prin1-to-string d))
           (norm (substitute #\e #\d (substitute #\e #\D (substitute #\e #\E raw)))))
      (write-string norm out)
      (unless (or (find #\. norm) (find #\e norm))
        (write-string ".0" out)))))

(defun %write-indent (out level)
  (loop repeat level do (write-string "  " out)))

(defun %format-dron-node (v out pretty indent depth)
  (when (> depth *max-dron-depth*)
    (error 'rhema:rhema-error :message "Maximum DRON nesting depth exceeded during formatting"))
  (cond
    ((dron-nil-p v) (write-string "nil" out))
    ((eq v t) (write-string "#t" out))
    ((dron-false-p v) (write-string "#f" out))
    ((integerp v) (format out "~D" v))
    ((realp v) (%write-dron-float v out))
    ((stringp v) (%write-dron-string v out))
    ((dron-bytes-p v)
     (write-string "#x\"" out)
     (loop for b across v do (format out "~(~2,'0X~)" b))
     (write-char #\" out))
    ((dron-symbol-p v) (write-string (dron-symbol-name v) out))
    ((dron-keyword-p v)
     (write-char #\: out)
     (write-string (dron-keyword-name v) out))
    ((dron-ref-p v)
     (write-char #\@ out)
     (write-string (dron-ref-name v) out))
    ((dron-tagged-p v)
     (write-char #\^ out)
     (write-string (dron-tagged-tag v) out)
     (write-char #\Space out)
     (%format-dron-node (dron-tagged-value v) out pretty indent (1+ depth)))
    ((keywordp v)
     (write-char #\: out)
     (write-string (string-downcase (symbol-name v)) out))
    ((symbolp v)
     (if (null v)
         (write-string "()" out)
         (write-string (string-downcase (symbol-name v)) out)))
    ((listp v)
     (write-char #\( out)
     (let ((multiline (and pretty (consp v) (not (%list-inline-friendly-p v)))))
       (loop for item in v
             for i from 0
             do (cond
                  (multiline
                   (write-char #\Newline out)
                   (%write-indent out (1+ indent)))
                  ((plusp i)
                   (write-char #\Space out)))
                (%format-dron-node item out pretty (1+ indent) (1+ depth)))
       (when multiline
         (write-char #\Newline out)
         (%write-indent out indent)))
     (write-char #\) out))
    ((dron-map-p v)
     (let* ((entries (dron-map-entries v))
            (multiline (and pretty (> (length entries) 1))))
       (write-char #\{ out)
       (loop for pair in entries
             for i from 0
             do (cond
                  (multiline
                   (write-char #\Newline out)
                   (%write-indent out (1+ indent)))
                  ((plusp i)
                   (write-char #\Space out)))
                (%format-dron-node (car pair) out pretty (1+ indent) (1+ depth))
                (write-char #\Space out)
                (%format-dron-node (cdr pair) out pretty (1+ indent) (1+ depth)))
       (when multiline
         (write-char #\Newline out)
         (%write-indent out indent))
       (write-char #\} out)))
    ((hash-table-p v)
     (let ((entries '()))
       (maphash (lambda (k val) (push (cons k val) entries)) v)
       (setf entries (sort entries #'string<
                           :key (lambda (p) (dron-format (car p) :pretty nil))))
       (%format-dron-node (%make-dron-map entries) out pretty indent depth)))
    (t
     (%write-dron-string (princ-to-string v) out))))

(defun dron-format (value &key (pretty nil))
  "Format VALUE (DRON AST or compatible CL object) into S-expression DRON text."
  (with-output-to-string (out)
    (%format-dron-node value out pretty 0 0)))

(defun format-dron (value &key (pretty nil))
  "Alias for DRON-FORMAT."
  (dron-format value :pretty pretty))

(defun dron-encode (value &key (pretty nil))
  "Alias for DRON-FORMAT."
  (dron-format value :pretty pretty))

;;; ============================================================
;;; Common Lisp Interop Conversions
;;; ============================================================

(defun dron->cl (value &key (false-value nil) (nil-value nil) (symbol-package :rhema))
  "Convert a DRON AST VALUE recursively into standard Common Lisp data."
  (cond
    ((dron-nil-p value) nil-value)
    ((dron-false-p value) false-value)
    ((eq value t) t)
    ((dron-symbol-p value)
     (intern (string-upcase (dron-symbol-name value)) symbol-package))
    ((dron-keyword-p value)
     (intern (string-upcase (dron-keyword-name value)) :keyword))
    ((dron-ref-p value)
     (list :ref (dron-ref-name value)))
    ((dron-tagged-p value)
     (list (intern (string-upcase (dron-tagged-tag value)) :keyword)
           (dron->cl (dron-tagged-value value)
                     :false-value false-value
                     :nil-value nil-value
                     :symbol-package symbol-package)))
    ((listp value)
     (mapcar (lambda (x)
               (dron->cl x
                         :false-value false-value
                         :nil-value nil-value
                         :symbol-package symbol-package))
             value))
    ((dron-map-p value)
     (let ((ht (make-hash-table :test #'equal)))
       (dolist (pair (dron-map-entries value) ht)
         (setf (gethash (dron->cl (car pair)
                                  :false-value false-value
                                  :nil-value nil-value
                                  :symbol-package symbol-package)
                        ht)
               (dron->cl (cdr pair)
                         :false-value false-value
                         :nil-value nil-value
                         :symbol-package symbol-package)))))
    (t value)))

(defun cl->dron (value)
  "Convert a Common Lisp VALUE recursively into a canonical DRON AST value."
  (cond
    ((or (dron-nil-p value) (dron-false-p value)
         (dron-symbol-p value) (dron-keyword-p value)
         (dron-ref-p value))
     value)
    ((dron-tagged-p value)
     (make-dron-tagged (dron-tagged-tag value) (cl->dron (dron-tagged-value value))))
    ((dron-map-p value)
     (%make-dron-map (mapcar (lambda (p) (cons (cl->dron (car p)) (cl->dron (cdr p))))
                             (dron-map-entries value))))
    ((null value) +dron-nil+)
    ((eq value t) t)
    ((integerp value) value)
    ((realp value) (coerce value 'double-float))
    ((stringp value) value)
    ((dron-bytes-p value) value)
    ((keywordp value)
     (let ((name (symbol-name value)))
       (if (some #'lower-case-p name)
           (make-dron-keyword name)
           (make-dron-keyword (string-downcase name)))))
    ((symbolp value)
     (make-dron-symbol (string-downcase (symbol-name value))))
    ((consp value)
     (if (null (cdr (last value)))
         (mapcar #'cl->dron value)
         (make-dron-tagged "cl/cons" (list (cl->dron (car value)) (cl->dron (cdr value))))))
    ((hash-table-p value)
     (let ((entries '()))
       (maphash (lambda (k v) (push (cons (cl->dron k) (cl->dron v)) entries)) value)
       (setf entries (sort entries #'string<
                           :key (lambda (p) (dron-format (car p) :pretty nil))))
       (%make-dron-map entries)))
    ((vectorp value)
     (loop for item across value collect (cl->dron item)))
    (t
     (princ-to-string value))))

;;; ============================================================
;;; Rhema Store Serialization (.dron)
;;; ============================================================

(defun %cl-term->store-dron (term &key (preserve-package nil))
  "Serialize a Lisp Datalog term (fact arg or rule form) losslessly into DRON AST."
  (cond
    ((null term) +dron-nil+)
    ((eq term t) t)
    ((integerp term) term)
    ((realp term) (coerce term 'double-float))
    ((stringp term) term)
    ((dron-bytes-p term) term)
    ((keywordp term)
     (let ((name (symbol-name term)))
       (if (some #'lower-case-p name)
           (make-dron-tagged "cl/kw" name)
           (make-dron-keyword (string-downcase name)))))
    ((symbolp term)
     (let* ((pkg (symbol-package term))
            (pkg-name (if pkg (package-name pkg) nil))
            (name (symbol-name term))
            (has-lower (some #'lower-case-p name)))
       (cond
         ((and (not preserve-package)
               (not has-lower)
               (not (string-equal name "nil"))
               (not (string-equal name "t")))
          (make-dron-symbol (string-downcase name)))
         ((and (member pkg-name '("COMMON-LISP" "RHEMA") :test #'string=)
               (not has-lower)
               (not (string-equal name "nil"))
               (not (string-equal name "t")))
          (make-dron-symbol (string-downcase name)))
         (t
          (make-dron-tagged "cl/sym"
                            (list (or pkg-name "") name))))))
    ((consp term)
     (if (null (cdr (last term)))
         (mapcar (lambda (x) (%cl-term->store-dron x :preserve-package preserve-package))
                 term)
         (make-dron-tagged "cl/cons"
                           (list (%cl-term->store-dron (car term) :preserve-package preserve-package)
                                 (%cl-term->store-dron (cdr term) :preserve-package preserve-package)))))
    ((hash-table-p term)
     (let ((entries '()))
       (maphash (lambda (k v)
                  (push (cons (%cl-term->store-dron k :preserve-package preserve-package)
                              (%cl-term->store-dron v :preserve-package preserve-package))
                        entries))
                term)
       (setf entries (sort entries #'string<
                           :key (lambda (p) (dron-format (car p) :pretty nil))))
       (%make-dron-map entries)))
    ((vectorp term)
     (make-dron-tagged "cl/vec"
                       (loop for x across term
                             collect (%cl-term->store-dron x :preserve-package preserve-package))))
    (t
     (princ-to-string term))))

(defun %store-dron->cl-term (node &key (symbol-package :rhema))
  "Deserialize a DRON AST value back into a Lisp Datalog term."
  (cond
    ((dron-nil-p node) nil)
    ((eq node t) t)
    ((dron-false-p node) :false)
    ((or (integerp node) (floatp node) (stringp node) (dron-bytes-p node))
     node)
    ((dron-keyword-p node)
     (intern (string-upcase (dron-keyword-name node)) :keyword))
    ((dron-symbol-p node)
     (intern (string-upcase (dron-symbol-name node)) symbol-package))
    ((dron-ref-p node)
     (dron-ref-name node))
    ((dron-tagged-p node)
     (let ((tag (dron-tagged-tag node))
           (inner (dron-tagged-value node)))
       (cond
         ((string= tag "cl/kw")
          (intern inner :keyword))
         ((string= tag "cl/sym")
          (let* ((pkg-name (first inner))
                 (sym-name (second inner))
                 (pkg (if (and (stringp pkg-name) (plusp (length pkg-name)))
                          (or (find-package pkg-name) (find-package symbol-package))
                          (find-package symbol-package))))
            (intern sym-name pkg)))
         ((string= tag "cl/cons")
          (cons (%store-dron->cl-term (first inner) :symbol-package symbol-package)
                (%store-dron->cl-term (second inner) :symbol-package symbol-package)))
         ((string= tag "cl/vec")
          (coerce (mapcar (lambda (x) (%store-dron->cl-term x :symbol-package symbol-package))
                          inner)
                  'vector))
         (t
          (list (intern (string-upcase tag) :keyword)
                (%store-dron->cl-term inner :symbol-package symbol-package))))))
    ((listp node)
     (mapcar (lambda (x) (%store-dron->cl-term x :symbol-package symbol-package)) node))
    ((dron-map-p node)
     (let ((ht (make-hash-table :test #'equal)))
       (dolist (pair (dron-map-entries node) ht)
         (setf (gethash (%store-dron->cl-term (car pair) :symbol-package symbol-package) ht)
               (%store-dron->cl-term (cdr pair) :symbol-package symbol-package)))))
    (t node)))

(defun store->dron (store &key (pretty t))
  "Serialize STORE's ground EDB facts and rules into S-expression DRON text."
  (let* ((facts (rhema:edb-facts store))
         (rules (sort (copy-list (rhema:all-rules store)) #'< :key #'rhema:rule-id))
         (fact-nodes (mapcar (lambda (tuple)
                               (cons (make-dron-keyword (rhema:predicate-name (first tuple)))
                                     (mapcar (lambda (arg)
                                               (%cl-term->store-dron arg :preserve-package t))
                                             (rest tuple))))
                             facts))
         (rule-nodes (mapcar (lambda (r)
                               (make-dron-tagged
                                "rhema/rule"
                                (make-dron-map
                                 (make-dron-keyword "id") (rhema:rule-id r)
                                 (make-dron-keyword "name")
                                 (if (rhema:rule-name r)
                                     (%cl-term->store-dron (rhema:rule-name r) :preserve-package t)
                                     +dron-nil+)
                                 (make-dron-keyword "head")
                                 (%cl-term->store-dron (rhema:rule-head r) :preserve-package nil)
                                 (make-dron-keyword "body")
                                 (%cl-term->store-dron (rhema:rule-body r) :preserve-package nil))))
                             rules))
         (doc (make-dron-tagged
               "rhema/store"
               (make-dron-map
                (make-dron-keyword "version") 1
                (make-dron-keyword "facts") fact-nodes
                (make-dron-keyword "rules") rule-nodes))))
    (dron-format doc :pretty pretty)))

(defun %unwrap-store-node (node)
  "Extract the root map from a parsed DRON store document."
  (let ((inner (if (dron-tagged-p node)
                   (progn
                     (unless (string= (dron-tagged-tag node) "rhema/store")
                       (error 'dron-parse-error
                              :message (format nil "Expected ^rhema/store tag, got ^~A"
                                               (dron-tagged-tag node))))
                     (dron-tagged-value node))
                   node)))
    (unless (dron-map-p inner)
      (error 'dron-parse-error :message "DRON store document root must be a map"))
    inner))

(defun %rule-signature (head body name)
  "Canonical rule comparison signature for deduplication during :MERGE loading."
  (list (if name (princ-to-string name) nil)
        (mapcar (lambda (x) (if (symbolp x) (string-upcase (symbol-name x)) x)) head)
        (format nil "~S" body)))

(defun %parse-load-args (args)
  "Parse optional STORE and keyword :MERGE from ARGS without mixing &optional and &key."
  (let ((store nil)
        (rest args))
    (when (and rest (not (keywordp (first rest))))
      (setf store (pop rest)))
    (destructuring-bind (&key (merge nil)) rest
      (values store merge))))

(defun dron->store (dron-or-string &rest args)
  "Deserialize DRON-OR-STRING (DRON text or parsed AST) into optional STORE (or a new store).
Accepts (dron->store text [store] [:merge bool]).
When :MERGE is nil (default) and STORE is provided, clears STORE before loading.
Returns (values store summary-plist)."
  (multiple-value-bind (store merge) (%parse-load-args args)
    (let* ((ast (if (stringp dron-or-string)
                    (dron-parse dron-or-string)
                    dron-or-string))
           (root (%unwrap-store-node ast))
           (facts-node (dron-map-get root :facts nil))
           (rules-node (dron-map-get root :rules nil))
           (target (or store (rhema:make-store)))
           (facts-loaded 0)
           (rules-loaded 0))
      (unless (listp facts-node)
        (error 'dron-parse-error :message "DRON store :facts field must be a list"))
      (unless (listp rules-node)
        (error 'dron-parse-error :message "DRON store :rules field must be a list"))
      (when (and store (not merge))
        (rhema:clear-store target))
      (let ((existing-sigs (when merge
                             (let ((ht (make-hash-table :test #'equal)))
                               (dolist (r (rhema:all-rules target) ht)
                                 (setf (gethash (%rule-signature (rhema:rule-head r)
                                                                 (rhema:rule-body r)
                                                                 (rhema:rule-name r))
                                                ht)
                                       t))))))
        (dolist (fn facts-node)
          (unless (and (listp fn) (consp fn))
            (error 'dron-parse-error :message "Each entry in DRON :facts must be a non-empty tuple list"))
          (let ((tuple (%store-dron->cl-term fn)))
            (multiple-value-bind (_tup added-p)
                (apply #'rhema:assert-fact target (first tuple) (rest tuple))
              (declare (ignore _tup))
              (when added-p (incf facts-loaded)))))
        (dolist (rn rules-node)
          (let ((rmap (if (dron-tagged-p rn) (dron-tagged-value rn) rn)))
            (unless (dron-map-p rmap)
              (error 'dron-parse-error :message "Each entry in DRON :rules must be a map"))
            (let* ((name-node (dron-map-get rmap :name +dron-nil+))
                   (head-node (dron-map-get rmap :head nil))
                   (body-node (dron-map-get rmap :body nil))
                   (rname (%store-dron->cl-term name-node))
                   (rhead (%store-dron->cl-term head-node))
                   (rbody (%store-dron->cl-term body-node))
                   (sig (when existing-sigs (%rule-signature rhead rbody rname))))
              (unless (and existing-sigs (gethash sig existing-sigs))
                (rhema:add-rule target rhead rbody :name rname)
                (when existing-sigs
                  (setf (gethash sig existing-sigs) t))
                (incf rules-loaded))))))
      (values target
              (list :facts-loaded facts-loaded
                    :rules-loaded rules-loaded
                    :fact-count (rhema:fact-count target :include-inferred nil)
                    :rule-count (length (rhema:all-rules target)))))))

(defun save-store-dron (store path &key (pretty t))
  "Write STORE's EDB facts and rules to PATH in S-expression DRON format.
Returns (values pathname summary-plist)."
  (let* ((target-path (pathname path))
         (text (store->dron store :pretty pretty)))
    (ensure-directories-exist target-path)
    (with-open-file (out target-path :direction :output
                                     :if-exists :supersede
                                     :external-format :utf-8)
      (write-string text out)
      (terpri out))
    (values target-path
            (list :path target-path
                  :fact-count (rhema:fact-count store :include-inferred nil)
                  :rule-count (length (rhema:all-rules store))
                  :bytes (1+ (length text))))))

(defun load-store-dron (path &rest args)
  "Read a .dron file at PATH and deserialize it into optional STORE (or a new store).
Accepts (load-store-dron path [store] [:merge bool]).
Returns (values store summary-plist)."
  (multiple-value-bind (store merge) (%parse-load-args args)
    (let ((target-path (pathname path)))
      (unless (probe-file target-path)
        (error 'rhema:rhema-error
               :message (format nil "DRON file not found: ~A" path)))
      (let ((text (uiop:read-file-string target-path :external-format :utf-8)))
        (multiple-value-bind (loaded-store summary)
            (dron->store text store :merge merge)
          (values loaded-store (append (list :path target-path) summary)))))))

;; Register hooks with :rhema MCP server
(setf rhema:*dron-saver* #'save-store-dron)
(setf rhema:*dron-loader* #'load-store-dron)
