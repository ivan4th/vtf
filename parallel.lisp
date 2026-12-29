(in-package :vtf)

;;; PARALLEL RUNS

;; A parallel run walks the tree of packages, fixtures and test cases twice,
;; the way a plain run does. The first walk only lists the test cases, then the
;; workers run them, and the second walk makes the same results and totals out
;; of what the workers have got.

(defvar *around-threaded-test* 'funcall
  "Function that a worker thread calls for each test case, with a function
  that runs it. It can bind the variables that the tests change.")

(defvar *inherited-variables*
  '(*inherited-variables* *around-threaded-test*
    *test-items* *test-verbose* *redirect-test-output* *verbose-test-logging*
    *min-diff-length* *on-failure* *debugger-lock*
    *abt-read-function* *abt-write-function* *abt-del-function* *abt-dir-function*
    *package* *readtable* *read-default-float-format*
    *print-case* *print-circle* *print-length* *print-level* *print-pretty*
    *print-right-margin*)
  "Variables that have the values of the thread that calls RUN-TESTS in the
  worker threads, too")

(defvar *not-in-threads* '())

(defun not-in-threads (&rest names)
  "Say that worker threads cannot run these tests, because they change what all
  threads share, e.g. define classes. NAMES are symbols that name test cases or
  fixtures, and strings that name packages. The calling thread runs these tests
  after the others."
  (dolist (name names)
    (pushnew name *not-in-threads* :test #'equal)))

(defvar *test-times* (make-hash-table)
  "Seconds that a test case took the last time, by its name. The longest ones
  are started first, so that the end of the run does not wait for them.")

(defstruct (unit (:constructor make-unit (test-case fixture-class)))
  "A test case to be run by a worker, and what came out of it"
  test-case fixture-class (results '()) (output "") (seconds 0)
  (abt-diff-items '()) (abt-missing '()) (done-p nil))

(defun unit-name (unit)
  (name (unit-test-case unit)))

(defun list-units (item)
  (let* ((units '())
         (*test-verbose* nil)
         (*test-case-function*
          #'(lambda (test-case)
              (push (make-unit test-case
                               (if *fixture*
                                   (class-of *fixture*)
                                   (fixture-name test-case)))
                    units)
              '())))
    (run-test-item item)
    (nreverse units)))

(defun collect-unit-results (item units)
  (let ((*test-case-function*
          #'(lambda (test-case)
              ;; by name: the user can compile a test again during the run
              (when-let ((unit (find (name test-case) units :key #'unit-name)))
                (removef units unit)
                (unit-results unit)))))
    (prog1 (run-test-item item)
      (when units
        (warn "not in the results, as they were defined again in another place ~
               during the run: ~{~s~^, ~}"
              (mapcar #'unit-name units))))))

(defun describe-condition (condition)
  (handler-case (format nil "~s: ~a" (type-of condition) condition)
    (error ()
      (format nil "~s, which cannot be printed" (type-of condition)))))

(defun fail-unit (unit cause)
  "The test case did not get to its end because of CAUSE, a string"
  (let ((result (make-instance 'single-check-failure
                               :name (unit-name unit) :cause cause)))
    (appendf (unit-results unit) (list result))
    (setf (unit-output unit)
          (concatenate 'string (unit-output unit)
                       (with-output-to-string (out)
                         (display-result result out))))))

(defun run-unit (unit &optional (around 'funcall))
  "Run the test case, keep its results and all it prints in UNIT"
  (let ((start (get-internal-real-time))
        (out (make-string-output-stream))
        (*test-case-function* 'execute-test-case)
        (*fixture* nil)
        (*last-fixture* nil)
        (*keep-fixture* nil)
        (*abt-diff-items* '())
        (*abt-missing* '())
        (problem nil))
    (handler-case
        (let* ((*failure-debug-io* *debug-io*)
               (*debug-io* (make-two-way-stream *debug-io* out))
               (*standard-output* out)
               (*error-output* out))
          (funcall around
                   #'(lambda ()
                       (setf (unit-results unit)
                             (execute-test-case (unit-test-case unit)
                                                (unit-fixture-class unit))))))
      (serious-condition (condition)
        (setf problem condition)))
    (setf (unit-output unit) (get-output-stream-string out)
          (unit-abt-diff-items unit) *abt-diff-items*
          (unit-abt-missing unit) *abt-missing*
          (unit-seconds unit) (/ (- (get-internal-real-time) start)
                                 (float internal-time-units-per-second)))
    (when problem
      (fail-unit unit (describe-condition problem)))
    (setf (unit-done-p unit) t)))

(defun report-unit (unit)
  "Called in the calling thread as soon as a test case is done"
  (write-string (unit-output unit) *debug-io*)
  (force-output *debug-io*)
  (setf (gethash (unit-name unit) *test-times*) (unit-seconds unit)))

(defun run-units-here (units)
  (dolist (unit units)
    (run-unit unit)
    (report-unit unit)))

(defmacro with-own-terminal-session (&body body)
  "In SBCL a thread waits before it reads from the terminal, until it is the
  foreground thread of its session. A worker cannot become that one in the
  session of the calling thread, which waits for the workers."
  #+(and sbcl sb-thread) `(sb-thread:with-new-session () ,@body)
  #-(and sbcl sb-thread) `(progn ,@body))

(defun run-units-in-threads (units workers)
  (unless bt:*supports-threads-p*
    (error "this Lisp has no threads, use :MODE :PROCESSES"))
  (let* ((lock (bt:make-lock "vtf units"))
         (changed (bt:make-condition-variable))
         (finished '())
         (n-alive workers)
         (variables (remove-if-not #'boundp *inherited-variables*))
         (inherited (mapcar #'symbol-value variables))
         (random-state *random-state*)
         (debug-io *debug-io*)
         (around *around-threaded-test*))
    (labels ((next-unit ()
               (bt:with-lock-held (lock)
                 (pop units)))
             (note-finished (unit)
               (bt:with-lock-held (lock)
                 (push unit finished)
                 (bt:condition-notify changed)))
             (work ()
               (unwind-protect
                    (with-own-terminal-session
                      (progv variables inherited
                        (let ((*random-state* (make-random-state random-state))
                              (*debug-io* debug-io))
                          (loop for unit = (next-unit)
                                while unit
                                do (unwind-protect
                                        (run-unit unit around)
                                     (note-finished unit))))))
                 (bt:with-lock-held (lock)
                   (decf n-alive)
                   (bt:condition-notify changed))))
             (wait-for-finished ()
               "The units finished since the last call, NIL at the end"
               (bt:with-lock-held (lock)
                 (loop until (or finished (zerop n-alive))
                       do (bt:condition-wait changed lock))
                 (nreverse (shiftf finished '())))))
      (let ((threads (loop for i from 1 to workers
                           collect (bt:make-thread
                                    #'work :name (format nil "vtf worker ~d" i)))))
        (unwind-protect
             (loop for done = (wait-for-finished)
                   while done
                   do (mapc #'report-unit done))
          ;; after a non-local exit the workers start no other test case, and
          ;; nobody waits for those that run
          (bt:with-lock-held (lock)
            (setf units '())))
        (dolist (thread threads)
          ;; an error if the thread was aborted, e.g. in the debugger
          (ignore-errors (bt:join-thread thread)))))))

(defun units-not-in-threads (units)
  (let ((names-by-class (make-hash-table)))
    (flet ((names-of-fixture (class)
             (ensure-gethash class names-by-class
                             (when class
                               (fixture-names (make-instance class))))))
      (remove-if-not
       #'(lambda (unit)
           (let ((name (unit-name unit)))
             (intersection (list* name
                                  (when (symbol-package name)
                                    (package-name (symbol-package name)))
                                  (names-of-fixture (unit-fixture-class unit)))
                           *not-in-threads*
                           :test #'equal)))
       units))))

(defun longest-first (units)
  (stable-sort (copy-list units) #'>
               :key #'(lambda (unit)
                        (gethash (unit-name unit) *test-times* 0))))

(defun run-units (units workers mode)
  (let ((ordered (longest-first units)))
    (ecase mode
      (:threads
       (let ((not-in-threads (units-not-in-threads units)))
         (run-units-in-threads (remove-if #'(lambda (unit) (member unit not-in-threads)) ordered) workers)
         (run-units-here not-in-threads)))
      (:processes
       (when (eq :debug *on-failure*)
         (error ":ON-FAILURE :DEBUG needs :MODE :THREADS or a run without workers"))
       (unless (fboundp 'run-units-in-processes)
         (error ":MODE :PROCESSES is not supported in this Lisp, use :THREADS"))
       (funcall 'run-units-in-processes ordered workers)))))

(defun run-test-item-in-parallel (item workers mode)
  (check-type workers (integer 1))
  (let ((units (list-units item)))
    (when units
      (run-units units workers mode))
    (dolist (unit units)
      ;; its worker has died or was stopped, or none was left to run it
      (unless (unit-done-p unit)
        (fail-unit unit "the test case has not been run to its end")
        (report-unit unit))
      (dolist (item (reverse (unit-abt-diff-items unit)))
        (deletef *abt-diff-items* (second item) :test #'equal :key #'second)
        (push item *abt-diff-items*))
      (nunionf *abt-missing* (unit-abt-missing unit) :test #'equal))
    (collect-unit-results item units)))
