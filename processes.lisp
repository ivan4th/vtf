(in-package :vtf)

;;; WORKER PROCESSES

;; The parent writes numbers of units to one pipe, from which all workers read,
;; and the workers write messages to another one. A message is a printed list
;; and goes in frames: the number of the worker, whether this is the last frame
;; of the message, the length, the bytes. Writes of up to PIPE_BUF bytes are not
;; mixed with those of other processes.

(defconstant +frame-size+ 512
  "The least PIPE_BUF that POSIX allows")
(defconstant +frame-header-size+ 5)
(defconstant +unit-number-size+ 4)
(defconstant +fd-cloexec+ 1
  "FD_CLOEXEC, which SB-POSIX does not have")

(defun write-octets (fd octets)
  (sb-sys:with-pinned-objects (octets)
    (sb-posix:write fd (sb-sys:vector-sap octets) (length octets))))

(defun put-number (number size octets start)
  (dotimes (i size)
    (setf (aref octets (+ start i)) (ldb (byte 8 (* 8 i)) number))))

(defun get-number (size octets start)
  (loop for i below size
        sum (ash (aref octets (+ start i)) (* 8 i))))

(defun make-octets (size)
  (make-array size :element-type '(unsigned-byte 8)))

(defun write-unit-number (fd number)
  (let ((octets (make-octets +unit-number-size+)))
    (put-number number +unit-number-size+ octets 0)
    (write-octets fd octets)))

(defun read-unit-number (fd)
  "Return NIL at the end of the run"
  (let ((octets (make-octets +unit-number-size+)))
    (when (= +unit-number-size+
             (sb-sys:with-pinned-objects (octets)
               (sb-posix:read fd (sb-sys:vector-sap octets) +unit-number-size+)))
      (get-number +unit-number-size+ octets 0))))

(defun send-message (fd worker message)
  (let ((octets (babel:string-to-octets
                 (with-standard-io-syntax
                   (let ((*print-readably* nil))
                     (prin1-to-string message)))
                 :errorp nil))
        (max-size (- +frame-size+ +frame-header-size+)))
    (loop for start from 0 below (length octets) by max-size
          for end = (min (length octets) (+ start max-size))
          for frame = (make-octets (+ +frame-header-size+ (- end start)))
          do (put-number worker 2 frame 0)
             (put-number (if (= end (length octets)) 1 0) 1 frame 2)
             (put-number (- end start) 2 frame 3)
             (replace frame octets :start1 +frame-header-size+ :start2 start :end2 end)
             (write-octets fd frame))))

(defun read-message (stream partial)
  "Return the next message and the number of its worker, NIL when no worker is
  left. PARTIAL is a table of frames of unfinished messages. If the message
  cannot be read, it is (:UNREADABLE condition)."
  (let ((header (make-octets +frame-header-size+)))
    (loop while (= +frame-header-size+ (read-sequence header stream))
          do (let ((worker (get-number 2 header 0))
                   (frame (make-octets (get-number 2 header 3))))
               (read-sequence frame stream)
               (push frame (gethash worker partial))
               (when (= 1 (aref header 2))
                 (let ((frames (reverse (shiftf (gethash worker partial) '()))))
                   (return
                     (values (handler-case
                                 (with-standard-io-syntax
                                   (read-from-string
                                    (babel:octets-to-string
                                     (apply #'concatenate '(vector (unsigned-byte 8))
                                            frames)
                                     :errorp nil)))
                               (error (condition)
                                 (list :unreadable condition)))
                             worker))))))))

;; A fixture stays in its process. The data for ABT-ACCEPT travels as the text
;; that ABT-STORE gives to *ABT-WRITE-FUNCTION*.

(defun scratch-path (path)
  "Where an ABT-STORE that writes a file by itself does no harm"
  (merge-pathnames (make-pathname :directory '(:relative "vtf-no-such-directory")
                                  :name (pathname-name path)
                                  :type (pathname-type path))
                   (uiop:temporary-directory)))

(defun dump-abt-diff-item (item)
  "The last element is a string if ABT-ACCEPT cannot have the item"
  (destructuring-bind (path name actual fixture) item
    (let* ((text nil)
           (*abt-write-function* #'(lambda (data path)
                                     (declare (ignore path))
                                     (setf text data)))
           (problem (handler-case
                        (progn
                          (abt-store fixture actual (scratch-path path))
                          (unless text
                            "its ABT-STORE does not call VTF::*ABT-WRITE-FUNCTION*"))
                      (error (condition)
                        (describe-condition condition)))))
      (list path name text (class-name (class-of fixture)) problem))))

(defun restore-abt-diff-item (item)
  "Return a list of the restored item, or NIL if ABT-ACCEPT cannot have it"
  (destructuring-bind (path name text class-name problem) item
    (handler-case
        (let ((fixture (if problem
                           (error "~a" problem)
                           (make-instance class-name)))
              (*abt-read-function* (constantly text)))
          (list (list path name (abt-load fixture path) fixture)))
      (error (condition)
        (warn "ABT-ACCEPT will not know ~s after this run: ~a" name condition)
        '()))))

;; the calling process may not have the package of a symbol

(defun dump-name (name)
  (typecase name
    ((or string number) name)
    (symbol (list (when (symbol-package name)
                    (package-name (symbol-package name)))
                  (symbol-name name)))
    (t (princ-to-string name))))

(defun restore-name (dumped)
  (if (consp dumped)
      (destructuring-bind (package-name symbol-name) dumped
        (cond ((null package-name) (make-symbol symbol-name))
              ((find-package package-name) (intern symbol-name package-name))
              (t (format nil "~a::~a" package-name symbol-name))))
      dumped))

(defun dump-result (result)
  (etypecase result
    (single-check-success (list (dump-name (name result))))
    (single-check-failure
     (let ((cause (cause result)))
       (list (dump-name (name result)) (kind result)
             (if (typep cause 'condition)
                 (describe-condition cause)
                 cause))))))

(defun restore-result (dumped)
  (destructuring-bind (name &optional kind cause) dumped
    (if kind
        (make-instance 'single-check-failure :name (restore-name name)
                                             :kind kind :cause cause)
        (make-instance 'single-check-success :name (restore-name name)))))

(defun dump-unit (unit)
  (handler-case (dump-unit-1 unit)
    (error (condition)
      (setf (unit-abt-diff-items unit) '()
            (unit-abt-missing unit) '()
            (unit-results unit) '())
      (fail-unit unit (describe-condition condition))
      (dump-unit-1 unit))))

(defun dump-unit-1 (unit)
  (list (unit-seconds unit)
        (unit-output unit)
        (mapcar #'dump-result (unit-results unit))
        (mapcar #'dump-abt-diff-item (unit-abt-diff-items unit))
        (unit-abt-missing unit)))

(defun restore-unit (unit dumped)
  (destructuring-bind (seconds output results abt-diff-items abt-missing) dumped
    (setf (unit-seconds unit) seconds
          (unit-output unit) output
          (unit-results unit) (mapcar #'restore-result results)
          (unit-abt-diff-items unit) (mapcan #'restore-abt-diff-item abt-diff-items)
          (unit-abt-missing unit) abt-missing)))

(defun work-in-process (worker units unit-fd message-fd)
  "The life of a worker process. Does not return."
  (let ((code 1))
    (unwind-protect
         (progn
           (sb-ext:disable-debugger)
           (loop for number = (read-unit-number unit-fd)
                 while number
                 do (let ((unit (aref units number)))
                      (send-message message-fd worker (list :start number))
                      (run-unit unit)
                      (send-message message-fd worker
                                    (list* :done number (dump-unit unit)))))
           (finish-output *standard-output*)
           (finish-output *error-output*)
           (setf code 0))
      ;; no exit hooks, no unwinding: they belong to the parent
      (sb-ext:exit :code code :abort t))))

(defun fork-worker (worker units unit-in unit-out message-in message-out)
  (let ((pid (handler-case (sb-posix:fork)
               (sb-posix:syscall-error (condition)
                 (error condition))
               (error (condition)
                 (error "~a~%A run with :MODE :PROCESSES needs a process without ~
                         other threads. In a REPL use :MODE :THREADS." condition)))))
    (when (zerop pid)
      (sb-posix:close unit-out)
      (sb-posix:close message-in)
      (work-in-process worker units unit-in message-out))
    pid))

(defun describe-end-of-process (pid)
  (let ((status (nth-value 1 (sb-posix:waitpid pid 0))))
    (if (sb-posix:wifsignaled status)
        (format nil "its worker process was killed by signal ~d" (sb-posix:wtermsig status))
        (format nil "its worker process ended with code ~d" (sb-posix:wexitstatus status)))))

(defun run-units-in-processes (units workers)
  (let* ((units (coerce units 'vector))
         (next-number 0)
         (current (make-hash-table)) ; worker -> the unit it runs
         (pids '()))
    (multiple-value-bind (unit-in unit-out) (sb-posix:pipe)
      (multiple-value-bind (message-in message-out) (sb-posix:pipe)
        ;; a program that a test starts must not keep them open
        (dolist (fd (list unit-in unit-out message-in message-out))
          (sb-posix:fcntl fd sb-posix:f-setfd +fd-cloexec+))
        (flet ((hand-out ()
                 ;; as many numbers wait in the pipe as there are free workers
                 (when (< next-number (length units))
                   (write-unit-number unit-out next-number)
                   (when (= (incf next-number) (length units))
                     (sb-posix:close unit-out)
                     (setf unit-out nil))))
               (finish (worker unit)
                 (remhash worker current)
                 (setf (unit-done-p unit) t)
                 (report-unit unit)))
          (finish-output *standard-output*)
          (finish-output *error-output*)
          (finish-output *debug-io*)
          (unwind-protect
               (progn
                 (dotimes (worker workers)
                   (push (cons worker (fork-worker worker units unit-in unit-out
                                                   message-in message-out))
                         pids))
                 (sb-posix:close message-out)
                 (setf message-out nil)
                 (dotimes (i workers)
                   (hand-out))
                 (with-open-stream (stream (sb-sys:make-fd-stream
                                            message-in :input t :buffering :full
                                            :element-type '(unsigned-byte 8)))
                   (setf message-in nil)
                   (loop with partial = (make-hash-table)
                         do (multiple-value-bind (message worker)
                                (read-message stream partial)
                              (unless message
                                (return))
                              (destructuring-bind (kind number-or-condition &rest dumped)
                                  message
                                (ecase kind
                                  (:start
                                   (setf (gethash worker current)
                                         (aref units number-or-condition)))
                                  (:done
                                   (let ((unit (aref units number-or-condition)))
                                     (restore-unit unit dumped)
                                     (finish worker unit)
                                     (hand-out)))
                                  (:unreadable
                                   (let ((unit (gethash worker current)))
                                     (fail-unit unit (describe-condition number-or-condition))
                                     (finish worker unit)
                                     (hand-out))))))))
                 (loop for (worker . pid) in (shiftf pids '())
                       for end = (describe-end-of-process pid)
                       for unit = (gethash worker current)
                       when unit
                         do (fail-unit unit end)
                            (finish worker unit)))
            (loop for (nil . pid) in pids
                  do (sb-posix:kill pid sb-posix:sigkill)
                     (sb-posix:waitpid pid 0))
            (dolist (fd (list unit-in unit-out message-in message-out))
              (when fd
                (sb-posix:close fd)))))))))
