;;;; cl-dataframe.asd
;;;;
;;;; A columnar, typed-vector data frame for Common Lisp, inspired by R data
;;;; frames: a data frame is an ordered list of equal-length typed columns
;;;; (vectors), each addressed by a name.

(defsystem "cl-dataframe"
  :version "0.3.1"
  :description
  "Columnar, typed-vector data frames for Common Lisp, in the spirit of R
data frames: an ordered list of equal-length typed columns, each with a
name, plus a small set of verb-style operations (select, filter, mutate,
group-by/aggregate, ...). Pure Common Lisp — no external dependencies."
  :author "cl-dataframe contributors"
  :license "MIT"
  :depends-on ("cl-json")
  :serial t
  :components
  ((:module "src"
    :components
    ((:file "package")
     (:file "types")
     (:file "column")
     (:file "dataframe")
     (:file "verbs")
     (:file "print")
     (:file "json")))))

(defsystem "cl-dataframe/csv"
  :version "0.3.1"
  :description
  "Optional CSV/TSV read & write for cl-dataframe (RFC 4180 via fare-csv).
This system requires fare-csv, which does not compile on ECL (see
ROADMAP.md, Epic G). JSON read & write (cl-dataframe, src/json.lisp) is
pure Common Lisp and works everywhere."
  :author "cl-dataframe contributors"
  :license "MIT"
  :depends-on ("cl-dataframe" "fare-csv")
  :serial t
  :components
  ((:module "src"
    :components
    ((:file "io")))))

(defsystem "cl-dataframe/tests"
  :description "Test suite for cl-dataframe."
  :author "cl-dataframe contributors"
  :license "MIT"
  :depends-on ("cl-dataframe" "fiveam")
  :serial t
  :components
  ((:module "tests"
    :components
    ((:file "package")
     (:file "dataframe-tests"))))
  :perform (test-op (o s)
    (uiop:symbol-call :cl-dataframe/tests :run-all)))
