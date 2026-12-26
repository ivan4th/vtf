(in-package :vtf)

;;; CONVENIENCE

(defun locate-tests (name)
  (cond ((eq t name) :all)
        ((get name 'test-case))
        ((get name 'fixture))
        ((find-package name))
        (t
         (error "cannot locate any tests for the specified name: ~s" name))))

(defun run-tests (&optional (name t)
                  &key workers
                       (mode (if bt:*supports-threads-p* :threads :processes))
                       ((:on-failure *on-failure*) *on-failure*))
  "Run the tests that NAME stands for: a test case, a fixture, a package, or T
  for all of them.

  With WORKERS, a number, that many workers run the test cases side by side,
  each with a fixture object of its own. MODE says what the workers are:

  :THREADS    Works in a REPL. What the tests change must be local to a
              thread, see *AROUND-THREADED-TEST*, *INHERITED-VARIABLES* and
              NOT-IN-THREADS.
  :PROCESSES  Forked copies of this process (SBCL only): the tests cannot
              disturb each other. The process must have no other threads, so
              this one is for scripts, and for Lisps without threads.

  ON-FAILURE :DEBUG stops at the first failure of a test in the debugger,
  where the state of the test is still there. Not for :PROCESSES.

  With WORKERS, *KEEP-FIXTURE* has no effect and *LAST-FIXTURE* is not set.
  After an interrupt that leaves the run, threads finish the test cases that
  they have started, and one that is in the debugger stays there."
  (abt-reset)
  (let ((item (locate-tests name)))
    (if workers
        (run-test-item-in-parallel item workers mode)
        (run-test-item item))))
