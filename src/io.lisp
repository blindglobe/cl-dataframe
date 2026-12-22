;;;; src/io.lisp
;;;;
;;;; CSV/TSV read & write for data frames.
;;;;
;;;; Low-level CSV parsing/writing is delegated to the fare-csv package
;;;; (RFC 4180). This module provides the glue: header handling, NA round-trip
;;;; (via the NA-aware cell renderer from print.lisp), and column typing
;;;; (infer-type / :types override).
;;;;
;;;; Placement: core package (verbs-adjacent), per the Epic G recommendation.

(in-package #:cl-dataframe)

;;; --------------------------------------------------------------------------
;;; Writing (via fare-csv)

(defun write-csv (df stream &key (header t) (delimiter #\,))
  "Write DF to STREAM as CSV. Column names are written as a header line by
default (disable with :header NIL). NA cells are written as \"NA\" via the
NA-aware cell renderer (print.lisp), so the writer never duplicates the NA
logic. The delimiter defaults to #\\, (CSV); pass #\\Tab for TSV."
  (fare-csv:with-rfc4180-csv-syntax ()
    (setf fare-csv:*separator* delimiter)
    (let* ((cols (df-columns df))
           (rows (df-row-count df))
           (lines (when header
                    (list (mapcar #'col-name cols)))))
      (dotimes (i rows)
        (push (mapcar (lambda (col) (format-cell col i)) cols) lines))
      (fare-csv:write-csv-lines (nreverse lines) stream)))
  nil)

(defun write-tsv (df stream &key (header t))
  "Write DF to STREAM as TSV (tab-delimited). Same rules as WRITE-CSV."
  (write-csv df stream :header header :delimiter #\Tab))

;;; --------------------------------------------------------------------------
;;; Reading (via fare-csv)

(defun read-csv (path &key (types nil types-p) (header t) (delimiter #\,))
  "Read a CSV file at PATH into a DATA-FRAME. The first row is the column
header by default (disable with :header NIL; columns are then named COL1,
COL2, ...). Cell values are parsed as numbers, booleans (\"T\"/\"NIL\") or
strings; each column's type is inferred from its non-NA values via
infer-type. TYPES is an optional hash table mapping column names to a
type-spec keyword (e.g. :fixnum :double-float :string); a column present in
TYPES uses the given type, a column absent is inferred. \"NA\" is read back as
*na*. An empty file is an error."
  (fare-csv:with-rfc4180-csv-syntax ()
    (setf fare-csv:*separator* delimiter)
    (let* ((rows (fare-csv:read-csv-file path))
           (header-row (if header (car rows) nil))
           (data-rows (if header (cdr rows) rows))
           (col-names (if header
                          (if (null header-row)
                              (error "CSV file has a header but no column names: ~A" path)
                              header-row)
                          (mapcar #'(lambda (i) (format nil "COL~A" (1+ i)))
                                  (iota (length (car data-rows))))))
           (ncols (length col-names)))
      (when (null data-rows)
        (error "CSV file is empty: ~A" path))
      (dolist (row data-rows)
        (unless (= (length row) ncols)
          (error "CSV row has ~A fields; expected ~A" (length row) ncols)))
      (let ((cols
             (mapcar #'(lambda (i)
                         (let* ((name (nth i col-names))
                                (vals (mapcar #'(lambda (row) (nth i row)) data-rows))
                                (raw (mapcar #'%parse-cell vals))
                                (non-na (remove-if #'(lambda (x) (eql x *na*)) raw))
                                (spec (if (and types-p (gethash name types))
                                          (gethash name types)
                                          (infer-type non-na))))
                           (make-column name raw :type spec)))
                       (iota ncols))))
        (make-data-frame cols col-names)))))

(defun read-tsv (path &key (types nil types-p) (header t))
  "Read a TSV file at PATH into a DATA-FRAME. Same rules as READ-CSV; the
delimiter is #\\Tab."
  (if types-p
      (read-csv path :types types :header header :delimiter #\Tab)
      (read-csv path :header header :delimiter #\Tab)))

;;; --------------------------------------------------------------------------
;;; Glue: cell parsing (kept)

(defun %parse-number (s)
  "Return the number denoted by string S, or NIL when S is not a number."
  (or (handler-case (parse-integer s :junk-allowed nil)
        (error () nil))
      (let ((v (handler-case (read-from-string s)
                  (error () nil))))
        (and (floatp v) v))))

(defun %parse-cell (s)
  "Parse a CSV cell string into a CL value. \"NA\" is *na*; \"T\" and \"NIL\"
are booleans (the print.lisp renderer writes t as \"T\" and nil as \"NIL\");
numeric strings are parsed as numbers; anything else is a string. NOTE: a
string column containing the literal values \"T\" or \"NIL\" is read back as a
boolean column — read such columns with :types to force :string."
  (cond
    ((string= s "NA") *na*)
    ((string= s "T") t)
    ((string= s "NIL") nil)
    (t (or (%parse-number s) s))))

;;; --------------------------------------------------------------------------
;;; Internal implementation (commented out — superseded by fare-csv)
;;;
;;; The hand-rolled RFC 4180 parser/writer below is broken (search with a
;;; character item, format with an ignored delimiter) and kept for reference
;;; only. Do not use it.

;;; (defun %csv-needs-quote (s delimiter quote escape)
;;;   "Return true when S must be quoted for CSV output."
;;;   (or (search delimiter s)
;;;       (search quote s)
;;;       (search #\\Newline s)
;;;       (search #\\Return s)
;;;       (and escape (search escape s))))

;;; (defun %csv-escape-field (s delimiter quote escape)
;;;   "Return S, quoted and escaped as needed for CSV output."
;;;   (if (not (%csv-needs-quote s delimiter quote escape))
;;;       s
;;;       (let ((out (make-string-output-stream)))
;;;         (write-char quote out)
;;;         (dotimes (i (length s))
;;;           (let ((c (char s i)))
;;;             (cond
;;;               ((char= c quote)
;;;                (if escape
;;;                    (progn (write-char escape out) (write-char quote out))
;;;                    (progn (write-char quote out) (write-char quote out))))
;;;               ((and escape (char= c escape))
;;;                (write-char escape out) (write-char escape out))
;;;               (t (write-char c out)))))
;;;         (write-char quote out)
;;;         (get-output-stream-string out))))

;;; (defun %read-file-text (path)
;;;   "Read the whole file at PATH and return it as a string."
;;;   (with-open-file (s path :direction :input)
;;;     (read-sequence 'character s)))

;;; (defun parse-csv (text delimiter quote escape)
;;;   "Parse CSV TEXT into a list of rows, each a list of strings."
;;;   ... )
