;; a package of its own, so that VTF-TEST::TEST-PACKAGE does not count these
(defpackage :vtf-parallel-test
  (:use :cl :alexandria :vtf)
  (:import-from :vtf-test
                #:with-alt-tests #:deftest/self #:deftest/alt #:verify-results
                #:with-fake-abt-data #:*mangle-data* #:*fake-abt-data*
                #:simple-pass #:simple-fail #:multi-fail #:another-test
                #:base-fixture #:multi-diff-fixture #:xml-diff-fixture))

(in-package :vtf-parallel-test)

;;; PARALLEL RUNS

(defun modes ()
  "The modes that can run here: a process with other threads cannot fork"
  (append (when bt:*supports-threads-p* '(:threads))
          #+sbcl
          (cond ((rest (bt:all-threads))
                 (format *trace-output* "~&;; ~s is not tested with :PROCESSES, ~
                                         this process has other threads~%"
                         vtf::*current-test-case*)
                 '())
                (t '(:processes)))))

(defmacro do-modes ((mode) &body body)
  `(dolist (,mode (modes))
     (with-test-description ("[~s]" ,mode)
       ,@body)))

(defvar *test-variable* :global)

(defmacro with-inherited ((&rest variables) &body body)
  `(let ((vtf:*inherited-variables* (append ',variables vtf:*inherited-variables*)))
     ,@body))

(defun result-names (results)
  "Names of all checks in the tree of RESULTS, with whether each has passed"
  (loop for result in results
        append (if (typep result 'vtf::aggregate-result)
                   (list (list (vtf::name result)
                               (result-names (vtf::children result))))
                   (list (list (vtf::name result)
                               (typep result 'vtf::single-check-success))))))

(deftest/self test-parallel-run-makes-the-same-results
  (with-inherited (*mangle-data* *fake-abt-data*)
    (with-fake-abt-data
      (let ((plain (result-names (run-tests 'vtf-test))))
        (is-true (< 10 (length (second (first plain)))))
        (do-modes (mode)
          (dolist (workers '(1 4))
            (is (equal plain (result-names (run-tests 'vtf-test :workers workers
                                                                :mode mode))))))))))

(deftest/self test-parallel-run-of-one-test
  (do-modes (mode)
    (verify-results (run-tests 'simple-pass :workers 2 :mode mode) 1 '())
    (verify-results (run-tests 'simple-fail :workers 2 :mode mode) 0 '(simple-fail))
    (verify-results (run-tests 'multi-fail :workers 2 :mode mode)
                    1 '() 0 '(another-test) 0 '("test 3") 0 '(multi-fail))))

(deftest/self test-parallel-run-without-tests
  (do-modes (mode)
    (let ((vtf::*test-items* '()))
      (verify-results (run-tests t :workers 2 :mode mode) 0 '()))))

(deftest/self test-parallel-report
  (do-modes (mode)
    (let* ((text (with-output-to-string (out)
                   (let ((*debug-io* (make-two-way-stream *debug-io* out))
                         (*test-verbose* t)
                         (*package* (find-package :cl-user)))
                     (run-tests 'base-fixture :workers 2 :mode mode)))))
      (dolist (expected '("*** PASS: VTF-TEST::TEST-FOR-BASE-FIXTURE/PASS"
                          "*** FAIL: VTF-TEST::TEST-FOR-BASE-FIXTURE/FAIL"
                          "Test failure signalled:"
                          "2 tests, 1 passed, 1 failed"))
        (is-true (search expected text) "no ~s in ~s" expected text)))))

(deftest/self test-parallel-abt-accept
  (with-inherited (*mangle-data* *fake-abt-data*)
    (do-modes (mode)
      (dolist (fixture '(multi-diff-fixture xml-diff-fixture))
        (with-fake-abt-data
          (is-true (vtf::failed-names (first (run-tests fixture :workers 2 :mode mode))))
          (abt-accept)
          (is (null (vtf::failed-names (first (run-tests fixture)))))
          (let ((accepted (copy-hash-table *fake-abt-data*)))
            ;; the same files as after a plain run
            (clrhash *fake-abt-data*)
            (run-tests fixture)
            (abt-accept)
            (is (equalp *fake-abt-data* accepted)))
          (setf *mangle-data* t)
          (is-true (vtf::failed-names (first (run-tests fixture :workers 2 :mode mode))))
          (abt-accept)
          (is (null (vtf::failed-names (first (run-tests fixture :workers 2 :mode mode))))))))))

(with-alt-tests
  (define-fixture counting-fixture ()
    ((n-tests :accessor n-tests :initform 0))))

(deftest/alt counting-1 () (counting-fixture)
  (is (= 1 (incf (n-tests *fixture*)))))

(deftest/alt counting-2 () (counting-fixture)
  (is (= 1 (incf (n-tests *fixture*)))))

(deftest/self test-fixture-object-for-each-test
  (verify-results (run-tests 'counting-fixture) 1 '(counting-2))
  (do-modes (mode)
    (verify-results (run-tests 'counting-fixture :workers 2 :mode mode) 2 '())))

(defvar *meeting* nil)

(with-alt-tests
  (define-fixture meeting-fixture () ()))

(defun meet (mine other)
  "Tell the other test that this one runs, and wait until it does, too"
  (is-true *meeting*)
  (bt:signal-semaphore (funcall mine *meeting*))
  (is-true (bt:wait-on-semaphore (funcall other *meeting*) :timeout 30)))

(deftest/alt meeting-1 () (meeting-fixture) (meet #'car #'cdr))
(deftest/alt meeting-2 () (meeting-fixture) (meet #'cdr #'car))

(deftest/self test-threads-run-side-by-side
  (when bt:*supports-threads-p*
    (let ((*meeting* (cons (bt:make-semaphore) (bt:make-semaphore))))
      (with-inherited (*meeting*)
        (verify-results (run-tests 'meeting-fixture :workers 2 :mode :threads) 2 '())))))

(defvar *caller* nil)

(with-alt-tests
  (define-fixture thread-fixture () ()))

(deftest/alt in-a-thread () (thread-fixture)
  (is (eq :around *test-variable*))
  (is (eq (find-package :vtf-parallel-test) *package*))
  (is (eql 77 *print-right-margin*))
  (is (not (eq *caller* (bt:current-thread)))))

(deftest/alt in-the-caller () (thread-fixture)
  (is (eq :caller *test-variable*))
  (is (eq *caller* (bt:current-thread))))

(deftest/self test-around-and-not-in-threads
  (when bt:*supports-threads-p*
    (let ((*test-variable* :caller)
          (*caller* (bt:current-thread))
          (*package* (find-package :vtf-parallel-test))
          (*print-right-margin* 77)
          (vtf:*around-threaded-test* #'(lambda (function)
                                          (let ((*test-variable* :around))
                                            (funcall function))))
          (vtf::*not-in-threads* '()))
      (vtf:not-in-threads 'in-the-caller)
      (with-inherited (*caller*)
        (verify-results (run-tests 'thread-fixture :workers 2 :mode :threads) 2 '())
        ;; a fixture or a package stands for all its tests
        (dolist (name '(thread-fixture "VTF-PARALLEL-TEST"))
          (let ((vtf::*not-in-threads* (list name)))
            (verify-results (run-tests 'thread-fixture :workers 2 :mode :threads)
                            1 '(in-a-thread))))))))

(deftest/alt fail-with-state () ()
  (let ((*test-variable* :inside))
    (fail "stop here")))

(deftest/self test-on-failure-debug
  (flet ((states (&rest args)
           (let* ((states '())
                  (hook #'(lambda (condition hook)
                            (declare (ignore hook))
                            (write-string "in the debugger" *debug-io*)
                            (push (list *test-variable* (type-of condition)) states)
                            (invoke-restart 'continue)))
                  (*debugger-hook* hook)
                  (vtf::*failure-debug-io* nil) ; set by the run of this test
                  #+sbcl (sb-ext:*invoke-debugger-hook* nil))
             (with-inherited (*debugger-hook* #+sbcl sb-ext:*invoke-debugger-hook*)
               (let* ((out (make-string-output-stream))
                      (results (let ((*debug-io* (make-two-way-stream *debug-io* out)))
                                 (apply #'run-tests args))))
                 ;; the user sees the debugger, not the log of the test case
                 (is (eq (not (null states))
                         (starts-with-subseq "in the debugger"
                                             (get-output-stream-string out))))
                 (values results states))))))
    (dolist (options (list* '() (when bt:*supports-threads-p*
                                  '((:workers 2 :mode :threads)))))
      (multiple-value-bind (results states)
          (apply #'states 'fail-with-state :on-failure :debug options)
        (verify-results results 0 '(fail-with-state))
        (is (equal '((:inside test-failure)) states)))
      ;; a difference is not an error, but it stops the test, too, and once
      (with-inherited (*mangle-data* *fake-abt-data*)
        (with-fake-abt-data
          (is (equal '((:global check-failed))
                     (nth-value 1 (apply #'states 'multi-diff-fixture
                                         :on-failure :debug options))))))
      (is (null (nth-value 1 (apply #'states 'fail-with-state options)))))
    (signals error
      (run-tests 'fail-with-state :workers 1 :mode :processes :on-failure :debug))))

;; from the debugger the user can run tests again, or abort the thread

(deftest/self test-run-from-the-debugger
  (let* ((failed '())
         (*debugger-hook*
           #'(lambda (condition hook)
               (declare (ignore condition hook))
               (let ((vtf::*on-failure* nil))
                 (push (vtf::failed-names (first (run-tests 'simple-fail))) failed)
                 (when bt:*supports-threads-p*
                   (push (vtf::failed-names
                          (first (run-tests 'simple-fail :workers 1 :mode :threads)))
                         failed)))
               ;; the failure of a run within the debugger stops, too
               (let ((*debugger-hook* #'(lambda (condition hook)
                                          (declare (ignore condition hook))
                                          (push :nested failed)
                                          (invoke-restart 'continue))))
                 (run-tests 'simple-fail :on-failure :debug)
                 (when bt:*supports-threads-p*
                   (run-tests 'simple-fail :on-failure :debug
                                           :workers 1 :mode :threads)))
               (invoke-restart 'continue)))
         (expected (append (when bt:*supports-threads-p* '(:nested))
                           '(:nested)
                           (when bt:*supports-threads-p* '((simple-fail)))
                           '((simple-fail))))
         #+sbcl (sb-ext:*invoke-debugger-hook* nil))
    (with-inherited (*debugger-hook* #+sbcl sb-ext:*invoke-debugger-hook*)
      (dolist (options (list* '() (when bt:*supports-threads-p*
                                    '((:workers 2 :mode :threads)))))
        (setf failed '())
        (verify-results (apply #'run-tests 'fail-with-state :on-failure :debug options)
                        0 '(fail-with-state))
        (is (equal expected failed))))))

(with-alt-tests
  (define-fixture aborting-fixture () ()))

(deftest/alt an-aborting-test () (aborting-fixture) (abort))
(deftest/alt another-living-test () (aborting-fixture) nil)

(deftest/self test-aborted-thread
  (when bt:*supports-threads-p*
    (let ((results (run-tests 'aborting-fixture :workers 2 :mode :threads)))
      (verify-results results 1 '(an-aborting-test))
      (is (search "has not been run to its end"
                  (vtf::cause (first (vtf::children (first results)))))))))

(with-alt-tests
  (define-fixture redefined-fixture () ()))

;; what the user does in the REPL during a run

(defun define-again (name fixture-name)
  "Like a DEFTEST with the same body"
  (setf (get name 'vtf::test-case)
        (make-instance 'vtf::test-case
                       :name name
                       :fixture-name fixture-name
                       :item-package nil
                       :test-function (vtf::test-function (get name 'vtf::test-case)))))

(deftest/alt redefined-1 () (redefined-fixture)
  (define-again 'redefined-1 'redefined-fixture)
  (deftest redefined-0 () (redefined-fixture) nil))
(deftest/alt redefined-2 () (redefined-fixture) (fail "expected"))

(deftest/self test-redefinition-during-the-run
  (when bt:*supports-threads-p*
    (verify-results (run-tests 'redefined-fixture :workers 1 :mode :threads)
                    1 '(redefined-2))))

(with-alt-tests
  (define-fixture moved-fixture () ()))

(deftest/alt moved-test () (moved-fixture)
  (define-again 'moved-test nil)
  (fail "expected"))

(deftest/self test-moved-during-the-run
  (when bt:*supports-threads-p*
    (let ((original (get 'moved-test 'vtf::test-case))
          (warnings '()))
      (unwind-protect
           (handler-bind ((warning #'(lambda (condition)
                                       (push (princ-to-string condition) warnings)
                                       (muffle-warning condition))))
             (run-tests 'moved-fixture :workers 1 :mode :threads))
        (setf (get 'moved-test 'vtf::test-case) original))
      (is-true (search "MOVED-TEST" (first (last warnings)))))))

;; what goes wrong outside of the code of the test case

(with-alt-tests
  (define-fixture checking-fixture ()
    ((slot :initform (check-passed 'check-in-an-initform)))))

(deftest/alt with-checking-fixture () (checking-fixture) nil)

(deftest/self test-check-while-the-fixture-is-made
  (verify-results (run-tests 'with-checking-fixture) 1 '() 1 '())
  (do-modes (mode)
    (verify-results (run-tests 'with-checking-fixture :workers 1 :mode mode)
                    1 '() 1 '())))

(define-condition unprintable-error (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition stream))
             (error "no way to print it"))))

(with-alt-tests
  (define-fixture broken-fixture () ()))

(defmethod vtf::run-fixture-test-case ((fixture broken-fixture) test-case
                                       teardown-p debug-p)
  (error 'unprintable-error))

(deftest/alt with-broken-fixture () (broken-fixture) nil)

(deftest/self test-error-outside-of-the-test-case
  (do-modes (mode)
    (verify-results (run-tests 'with-broken-fixture :workers 1 :mode mode)
                    0 '(with-broken-fixture))))

(deftest/alt just-an-error () () (error "expected"))

(deftest/self test-on-failure-debug-with-a-kept-fixture
  ;; the debugger that opens anyway, not the one of :ON-FAILURE before it
  (let* ((outer (find-restart 'continue))
         (*debugger-hook* #'(lambda (condition hook)
                              (declare (ignore condition hook))
                              (throw 'restart (find-restart 'continue))))
         #+sbcl (sb-ext:*invoke-debugger-hook* nil)
         (vtf::*keep-fixture* t))
    (is (eq outer (catch 'restart
                    (handler-bind ((error #'invoke-debugger))
                      (run-tests 'just-an-error :on-failure :debug)))))))

(defvar *order* nil)

(with-alt-tests
  (define-fixture ordered-fixture () ()))

(deftest/alt ordered-1 () (ordered-fixture) (push 1 (car *order*)))
(deftest/alt ordered-2 () (ordered-fixture) (push 2 (car *order*)))
(deftest/alt ordered-3 () (ordered-fixture) (push 3 (car *order*)))

(deftest/self test-longest-first
  (when bt:*supports-threads-p*
    (let ((*order* (list '()))
          (vtf:*test-times* (make-hash-table)))
      (setf (gethash 'ordered-2 vtf:*test-times*) 3
            (gethash 'ordered-3 vtf:*test-times*) 5)
      (with-inherited (*order*)
        (run-tests 'ordered-fixture :workers 1 :mode :threads))
      (is (equal '(3 2 1) (reverse (car *order*)))))))

(with-alt-tests
  (define-fixture talking-fixture () ()))

(macrolet ((define-talking-tests (&rest letters)
             `(progn
                ,@(loop for letter in letters
                        collect `(deftest/alt ,(symbolicate 'talking- letter)
                                     () (talking-fixture)
                                   (loop repeat 2000
                                         do (write-line ,(make-string 50 :initial-element
                                                                      (char (string letter) 0))))
                                   (fail "that is all"))))))
  (define-talking-tests a b c d))

(deftest/self test-output-of-several-workers
  (do-modes (mode)
    (let ((text (with-output-to-string (out)
                  (let ((*debug-io* (make-two-way-stream *debug-io* out)))
                    (run-tests 'talking-fixture :workers 4 :mode mode)))))
      ;; whole, and not mixed
      (dolist (letter '(#\A #\B #\C #\D))
        (is-true (search (with-output-to-string (out)
                           (loop repeat 2000
                                 do (write-line (make-string 50 :initial-element letter)
                                                out)))
                         text)
                 "the output of ~a" letter)))))

(defvar *slow-test* nil)

(with-alt-tests
  (define-fixture slow-fixture () ()))

(deftest/alt a-quick-test () (slow-fixture)
  (write-line "quick")
  (fail "so that its output is shown"))

(deftest/alt a-slow-test () (slow-fixture)
  (bt:wait-on-semaphore (cdr *slow-test*) :timeout 30))

(deftest/alt a-test-after-it () (slow-fixture)
  (setf (car *slow-test*) :started))

(deftest/self test-throw-out-of-threads
  (when bt:*supports-threads-p*
    (let* ((*slow-test* (cons nil (bt:make-semaphore)))
           (threads-before (bt:all-threads))
           (closed (make-string-output-stream))
           (debug-io (make-two-way-stream *debug-io* closed)))
      (close closed)
      (with-inherited (*slow-test*)
        ;; the report of the quick test signals an error during the slow one
        (signals error
          (let ((*debug-io* debug-io))
            (run-tests 'slow-fixture :workers 1 :mode :threads))))
      (bt:signal-semaphore (cdr *slow-test*))
      (dolist (thread (set-difference (bt:all-threads) threads-before))
        (ignore-errors (bt:join-thread thread)))
      (is (null (car *slow-test*))))))

#+sbcl
(progn
  (with-alt-tests
    (define-fixture dying-fixture () ()))

  (defvar *die-p* nil)

  (deftest/alt a-dying-test () (dying-fixture)
    (when *die-p*
      (sb-ext:exit :code 3 :abort t)))

  (deftest/alt a-killed-test () (dying-fixture)
    (when *die-p*
      (sb-posix:kill (sb-posix:getpid) sb-posix:sigkill)))

  (deftest/alt a-living-test () (dying-fixture)
    nil)

  (deftest/self test-death-of-a-worker-process
    (when (member :processes (modes))
      (let* ((*die-p* t)
             (results (run-tests 'dying-fixture :workers 3 :mode :processes))
             (causes (loop for result in (vtf::children (first results))
                           when (typep result 'vtf::single-check-failure)
                             collect (vtf::cause result))))
        (verify-results results 1 '(a-dying-test a-killed-test))
        (is (equal '("its worker process ended with code 3"
                     "its worker process was killed by signal 9")
                   causes))
        ;; nobody is left to run the other tests
        (is (= 3 (length (vtf::failed-names
                          (first (let ((vtf:*test-times* (make-hash-table)))
                                   (setf (gethash 'a-dying-test vtf:*test-times*) 1)
                                   (run-tests 'dying-fixture :workers 1
                                                             :mode :processes))))))))))

  (with-alt-tests
    (define-fixture awkward-fixture () ()))

  (deftest/alt awkward-character () (awkward-fixture)
    (write-line (string (code-char #xd800)))
    (fail "with ~a" (code-char #xd800)))

  (deftest/alt awkward-condition () (awkward-fixture)
    (error 'unprintable-error))

  (deftest/alt awkward-package () (awkward-fixture)
    (check-passed (intern "THERE" (or (find-package :vtf-made-by-a-test)
                                      (make-package :vtf-made-by-a-test :use '())))))

  (deftest/alt awkward-message () (awkward-fixture)
    ;; the calling process cannot read this symbol
    (push (intern "THERE" (or (find-package :vtf-made-by-a-test)
                              (make-package :vtf-made-by-a-test :use '())))
          vtf::*abt-missing*))

  (deftest/alt awkward-program () (awkward-fixture)
    ;; it must not keep the pipes of the run open
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "system" (function sb-alien:int sb-alien:c-string))
     "sleep 20 &"))

  (deftest/alt awkward-throw () (awkward-fixture)
    (throw 'nobody-catches-it nil))

  (deftest/self test-awkward-things-in-processes
    (when (member :processes (modes))
      (let* ((start (get-internal-real-time))
             (results (run-tests 'awkward-fixture :workers 1 :mode :processes)))
        (verify-results results
                        3 '(awkward-character awkward-condition awkward-message
                            awkward-throw))
        (is (equal "VTF-PARALLEL-TEST::UNPRINTABLE-ERROR, which cannot be printed"
                   (vtf::cause (find 'awkward-condition (vtf::children (first results))
                                     :key #'vtf::name))))
        (is (> 15 (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second))))))

  (deftest/alt an-exiting-test () ()
    (sb-ext:exit :code 3))

  (deftest/self test-exit-in-a-process
    (when (member :processes (modes))
      (let ((results (run-tests 'an-exiting-test :workers 1 :mode :processes)))
        (verify-results results 0 '(an-exiting-test))
        (is (equal "its worker process ended with code 1"
                   (vtf::cause (first results)))))))

  ;; an ABT-STORE that writes files by itself, and a run that it cannot harm

  (with-alt-tests
    (define-fixture file-fixture (vtf::abt-lisp-output-mixin) ()))

  (defvar *golden-directory* nil)

  (defmethod abt-load ((fixture file-fixture) path)
    (declare (ignore path))
    '((:old)))

  (defmethod abt-store ((fixture file-fixture) data path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (prin1 data out)))

  (deftest/alt store-in-a-file () (file-fixture)
    (push (list (merge-pathnames "golden.rec" *golden-directory*) "golden" '((:new))
                *fixture*)
          vtf::*abt-diff-items*)
    (fail "differs"))

  (deftest/alt sleep-long () (file-fixture)
    (sleep 30))

  (defun child-processes-p ()
    (handler-case (progn (sb-posix:waitpid -1 sb-posix:wnohang) t)
      (sb-posix:syscall-error () nil)))

  (deftest/self test-golden-files-are-safe-in-processes
    (when (member :processes (modes))
      (let* ((*golden-directory* (merge-pathnames
                                  (format nil "vtf-test-~d/" (sb-posix:getpid))
                                  (uiop:temporary-directory)))
             (golden (merge-pathnames "golden.rec" *golden-directory*))
             (warnings '()))
        (ensure-directories-exist golden)
        (unwind-protect
             (progn
               (write-string-into-file "old" golden)
               (handler-bind ((warning #'(lambda (condition)
                                           (push (princ-to-string condition) warnings)
                                           (muffle-warning condition))))
                 (verify-results (run-tests 'store-in-a-file :workers 1 :mode :processes)
                                 0 '(store-in-a-file)))
               (is (equal "old" (read-file-into-string golden)))
               (is (= 1 (length warnings)))
               (is-true (search "ABT-ACCEPT will not know" (first warnings)))
               (is (null vtf::*abt-diff-items*))
               ;; a throw out of the run stops the workers
               (let ((start (get-internal-real-time)))
                 (is (eq :out (catch 'out
                                (handler-bind ((warning #'(lambda (condition)
                                                            (declare (ignore condition))
                                                            (throw 'out :out))))
                                  (run-tests 'file-fixture :workers 2 :mode :processes)))))
                 (is (> 20 (/ (- (get-internal-real-time) start)
                              internal-time-units-per-second)))
                 (is-false (child-processes-p))))
          (delete-file golden)
          (sb-posix:rmdir *golden-directory*))))))
