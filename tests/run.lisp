;;;; tests/run.lisp - run the test suite; exit status 0 when all pass.
;;;;
;;;; Run it the way this project uses it:
;;;;   sbcl --non-interactive --load tests/run.lisp     (SBCL + ~/quicklisp)

(unless (find-package :ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;; Any error ends the run with a failure status instead of waiting in the
;; debugger (SBCL's --non-interactive does not stop in the debugger on error).
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format *error-output* "~&Error: ~a~%" condition)
        (uiop:quit 2)))

;; Find cl-dataframe.asd in this checkout, whatever the current directory.
(push (uiop:pathname-parent-directory-pathname
       (uiop:pathname-directory-pathname *load-truename*))
      asdf:*central-registry*)

(ql:quickload :cl-dataframe/tests :silent t)

;; The optional CSV/TSV system needs fare-csv, which does not compile on ECL
;; (see ROADMAP.md, Epic G). Loading it is best-effort: on ECL the CSV/TSV
;; tests will fail at runtime, which is expected for now.
(handler-case
    (asdf:load-system :cl-dataframe/csv)
  (error (e)
    (format *error-output*
            "~&NOTE: fare-csv / cl-dataframe/csv unavailable (expected on ECL): ~A~%"
            e)))

(uiop:quit
 (if (uiop:symbol-call :cl-dataframe/tests :run-all)
     0
     1))
