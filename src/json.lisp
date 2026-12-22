;;;; src/json.lisp
;;;;
;;;; JSON read & write for data frames.
;;;;
;;;; Pure Common Lisp via cl-json — no C code — so it works on every
;;;; implementation (unlike the fare-csv-backed CSV/TSV in src/io.lisp,
;;;; which is broken on ECL).
;;;;
;;;; Layout: row-oriented — a JSON array of objects, one object per row,
;;;; column names as keys (R/jsonlite-style). There is no header concept:
;;;; the column names are the object keys. NA cells are written as null and
;;;; read back as *na*. Column types are inferred from the non-NA values
;;;; (or overridden with :types), matching the CSV/TSV behavior.

(in-package #:cl-dataframe)

;;; --------------------------------------------------------------------------
;;; Writing

(defun write-json (df stream)
  "Write DF to STREAM as JSON (row-oriented: a JSON array of objects, one
per row, column names as keys). NA cells are written as null; strings as
strings; characters as strings; numbers as numbers; t as true. A non-NA
NIL (legal only in an :object column) is written as null — JSON has no
distinct nil, and null is the NA marker, so this is lossy for :object
columns (documented)."
  (let* ((cols (df-columns df))
         (names (df-names df))
         (rows (df-row-count df))
         (row-alists
          (mapcar (lambda (i)
                    (mapcar (lambda (col name)
                              (cons name (%json-value col i)))
                            cols names))
                  (iota rows))))
    (write-string (json:encode-json-to-string row-alists) stream))
  nil)

(defun %json-value (col i)
  "Return the JSON-encodable value for the I-th cell of COL. NA -> NIL
(which encodes as JSON null)."
  (if (col-null-p col i)
      nil
      (let ((v (col-ref col i)))
        (cond
          ((null v) nil)
          ((stringp v) v)
          ((characterp v) (string v))
          ((numberp v) v)
          ((eq v t) t)
          (t (error "JSON value ~A (~A) is not encodable" v (type-of v)))))))

;;; --------------------------------------------------------------------------
;;; Reading

(defun %json-read-file-text (path)
  "Read the whole file at PATH and return it as a string."
  (with-open-file (s path :direction :input)
    (let ((out (make-string-output-stream)))
      (do ((c (read-char s nil nil) (read-char s nil nil)))
          ((not c))
        (write-char c out))
      (get-output-stream-string out))))

(defun read-json (path &key (types nil types-p))
  "Read a JSON file at PATH into a DATA-FRAME. The file must be a JSON
array of objects, one object per row, with column names as keys. Cell
values are parsed as numbers, booleans (true/false) or strings; null is
read back as *na*. Each column's type is inferred from its non-NA values
via infer-type; TYPES is an optional hash table mapping column names to a
type-spec keyword (e.g. :fixnum :double-float :string); a column present
in TYPES uses the given type, a column absent is inferred. An empty file
or a file with no columns is an error; a row whose keys differ from the
first row's keys is an error."
  (let* ((text (%json-read-file-text path))
         (rows
          ;; Bind the decoder's float format so decimal literals decode as
          ;; double-floats (matching the CSV/TSV path), not single-floats.
          (let ((*read-default-float-format* 'double-float)
                (json:*boolean-handler* (lambda (token)
                                          (cond ((string= token "true") t)
                                                ((string= token "false") nil)
                                                ((string= token "null") *na*))))
                (json:*json-identifier-name-to-lisp* (lambda (s) s))
                (json:*identifier-name-to-key* (lambda (s) s)))
            (json:decode-json-from-string text))))
    (unless (and (listp rows) (every #'listp rows))
      (error "JSON file must be an array of objects: ~A" path))
    (when (null rows)
      (error "JSON file is empty: ~A" path))
    (let* ((col-names (mapcar #'car (first rows)))
           (ncols (length col-names)))
      (when (zerop ncols)
        (error "JSON file has no columns: ~A" path))
      (dolist (row rows)
        (unless (equal (mapcar #'car row) col-names)
          (error "JSON row has keys ~S; expected ~S"
                 (mapcar #'car row) col-names)))
      (let ((cols
             (mapcar (lambda (i)
                       (let* ((name (nth i col-names))
                              (vals (mapcar (lambda (row)
                                              (cdr (assoc name row :test #'equal)))
                                            rows))
                              (non-na (remove-if #'(lambda (x) (eql x *na*)) vals))
                              (spec (if (and types-p (gethash name types))
                                        (gethash name types)
                                        (infer-type non-na))))
                         (make-column name vals :type spec)))
                     (iota ncols))))
        (make-data-frame cols col-names)))))
