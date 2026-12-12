(defpackage #:ls-flock/tests
  (:documentation "Regression tests for ls-flock.")
  (:use #:cl)
  (:import-from #:ls-flock
                #:call-with-file-lock
                #:file-lock-busy
                #:lease-acquire
                #:lease-held-p
                #:lease-pathname
                #:lease-release
                #:reset-after-fork
                #:with-file-lock)
  (:export #:run-tests))

(in-package #:ls-flock/tests)

(defvar *assertions* 0
  "The number of assertions the current test run has checked.")

(defun check (value control &rest arguments)
  "Count one assertion and fail with CONTROL unless VALUE is true."
  (incf *assertions*)
  (unless value
    (error (apply #'format nil control arguments))))

(defmacro signals (condition-type &body body)
  "Return true when BODY signals CONDITION-TYPE."
  `(handler-case
       (progn ,@body nil)
     (,condition-type () t)))

(defun tests--scoped-locks (root)
  "Exercise scoped advisory locks beneath ROOT."
  (let ((pathname (merge-pathnames "scoped.lock" root)))
    (check (eql (with-file-lock (pathname) 42) 42)
           "a scoped lock did not return its body value")
    (check (probe-file pathname)
           "the lock file was not left behind for later holders")
    #-win32
    (check (= (logand (sb-posix:stat-mode
                       (sb-posix:stat (namestring pathname)))
                      #o777)
              #o600)
           "the lock file was not created private")
    (check (eql (call-with-file-lock pathname (lambda () 7)) 7)
           "a reused lock file did not serve a second holder")
    (check (signals simple-error
             (with-file-lock (pathname)
               (error "deliberate body failure")))
           "a body condition did not propagate unchanged")
    (check (eql (with-file-lock (pathname) 3) 3)
           "a signaling body did not release the lock"))
  (let ((pathname (merge-pathnames "missing/deeply/scoped.lock" root)))
    (check (eql (with-file-lock (pathname) 1) 1)
           "missing lock directories were not created"))
  nil)

(defun tests--thread-exclusion (root)
  "Prove two threads of one process exclude each other."
  (let ((pathname     (merge-pathnames "threads.lock" root))
        (inside-p     nil)
        (overlapped-p nil)
        (visits       0))
    (flet ((visit ()
             (with-file-lock (pathname)
               (when inside-p
                 (setf overlapped-p t))
               (setf inside-p t)
               (sleep 0.05)
               (incf visits)
               (setf inside-p nil))))
      (let ((threads (loop repeat 4
                           collect (bordeaux-threads:make-thread #'visit))))
        (mapc #'bordeaux-threads:join-thread threads)))
    (check (and (= visits 4) (not overlapped-p))
           "scoped locks did not serialize threads of one process"))
  nil)

(defun tests--leases (root)
  "Exercise process-lifetime exclusive leases beneath ROOT."
  (let* ((pathname (merge-pathnames "lease.lock" root))
         (lease    (lease-acquire pathname)))
    (check (lease-held-p lease)
           "a fresh lease does not report itself held")
    (check (equal (namestring (lease-pathname lease)) (namestring pathname))
           "a lease does not name its lock file")
    (check (signals file-lock-busy (lease-acquire pathname))
           "a second in-process acquisition was not refused")
    (lease-release lease)
    (check (not (lease-held-p lease))
           "a released lease still reports itself held")
    (lease-release lease)
    (let ((replacement (lease-acquire pathname)))
      (check (lease-held-p replacement)
             "a released lock file could not be reacquired")
      (lease-release replacement)))
  nil)

#+(and sbcl (not win32))
(defun tests--fork-reset (root)
  "An actual fork discards child state without dropping the parent's kernel lock."
  (let* ((pathname (merge-pathnames "fork-reset.lock" root))
         (lease    (lease-acquire pathname))
         (pid      (bordeaux-threads:with-lock-held
                       ((ls-flock::flock-state-mutex ls-flock::*flock-state*))
                     (let ((child (sb-posix:fork)))
                       (when (zerop child)
                         ;; Reset before even unwinding the inherited mutex scope.
                         (sb-posix:exit
                          (handler-case
                              (progn
                                (reset-after-fork)
                                (if (and (not (lease-held-p lease))
                                         (ls-flock:file-lock-busy-p pathname))
                                    0 1))
                            (error () 2))))
                       child))))
    (unwind-protect
         (multiple-value-bind (reaped status)
             (sb-ext:with-timeout 5 (sb-posix:waitpid pid 0))
           (check (and (= reaped pid) (zerop status)) "the fork child did not observe its parent lock")
           (setf pid nil)
           (check (lease-held-p lease) "fork reset abandoned the parent's lease"))
      (when pid
        (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
        (ignore-errors (sb-posix:waitpid pid 0)))
      (lease-release lease))))

#+(and sbcl (not win32))
(defun tests--restart-reset (root)
  "An image init hook must forget a stale descriptor number without closing it."
  (let ((ls-flock::*flock-state* nil))
    (let* ((pathname   (merge-pathnames "restart-reset.lock" root))
           (lease      (lease-acquire pathname))
           (descriptor (ls-flock::lease--descriptor lease)))
      (unwind-protect
           (progn
             (check (member 'ls-flock:reset-after-restart sb-ext:*init-hooks*)
                    "saved-image init hook was not installed")
             (ls-flock:reset-after-restart)
             (check (not (lease-held-p lease)) "restart left a saved lease live")
             (lease-release lease)
             (check (sb-posix:fstat descriptor) "restart closed a potentially reused descriptor"))
        (ls-flock::flock--close descriptor)))))

(defun tests--guarded-leases (root)
  "Check persistent probes, guarded unlink, stale releases, and fallback."
  (let ((pathname (merge-pathnames "guarded.lock" root))
        (guard    (merge-pathnames "guard.lock" root)))
    (check (not (ls-flock:file-lock-busy-p pathname)) "missing probe reported busy")
    (check (not (probe-file pathname)) "missing probe created a file")
    (let ((lease (lease-acquire pathname :guard-pathname guard)))
      (check (ls-flock:file-lock-busy-p pathname :guard-pathname guard) "guarded lease not busy")
      (lease-release lease)
      (check (not (probe-file pathname)) "guarded release did not remove the file")
      (let ((successor (lease-acquire pathname :guard-pathname guard)))
        (lease-release lease)
        (check (and (probe-file pathname) (lease-held-p successor)) "stale release touched successor")
        (call-with-file-lock guard (lambda () (lease-release successor)))
        (check (and (not (lease-held-p successor)) (probe-file pathname))
               "failed guard acquisition did not release without unlinking")))
    (check (not (ls-flock:file-lock-busy-p pathname :guard-pathname guard)) "stale file reported busy")
    (check (and (not (probe-file pathname)) (probe-file guard)) "guarded free probe did not clean up")))

#+(and sbcl (not win32))
(defun tests--aliases (root)
  "Resolve hard and symbolic aliases without closing a descriptor on the held inode."
  (let ((path (merge-pathnames "held.lock" root))
        (hard (merge-pathnames "hard.lock" root))
        (soft (merge-pathnames "soft.lock" root)))
    (call-with-file-lock
     path
     (lambda ()
       (sb-posix:link (namestring path) (namestring hard))
       (sb-posix:symlink (namestring path) (namestring soft))
       (dolist (alias (list hard soft))
         (multiple-value-bind (busy-p pid) (ls-flock:file-lock-busy-p alias)
           (check (and busy-p (= pid (sb-posix:getpid))) "alias did not report its local owner")))
       (let ((pid (sb-posix:fork)))
         (when (zerop pid)
           (sb-posix:exit (if (ls-flock:file-lock-busy-p hard) 0 3)))
         (multiple-value-bind (reaped status)
             (sb-ext:with-timeout 5 (sb-posix:waitpid pid 0))
           (check (and (= reaped pid) (zerop status)) "alias probe dropped the kernel lock")))))
    (check (equal '(one two)
                  (multiple-value-list
                   (ls-flock:call-with-file-locks (list path hard soft path)
                                                  (lambda () (values 'one 'two)))))
           "ordered aliases did not preserve body values")))

#+win32
(sb-alien:define-alien-routine ("CreateHardLinkW" tests--create-hard-link)
    sb-alien:int
  (alias (sb-alien:c-string :external-format :ucs-2le))
  (target (sb-alien:c-string :external-format :ucs-2le))
  (security (* t)))

#+win32
(sb-alien:define-alien-routine ("SetFileAttributesW" tests--set-file-attributes)
    sb-alien:int
  (pathname (sb-alien:c-string :external-format :ucs-2le))
  (attributes (sb-alien:unsigned 32)))

#+win32
(defun tests--windows-aliases (root)
  "Exercise real NTFS hard links and duplicate identities in an ordered group."
  (let ((path (merge-pathnames "windows-held.lock" root))
        (hard (merge-pathnames "windows-hard.lock" root)))
    (with-file-lock (path)
      (check (plusp (tests--create-hard-link (uiop:native-namestring hard)
                                             (uiop:native-namestring path) nil))
             "could not create the native hardlink fixture")
      (multiple-value-bind (busy-p pid) (ls-flock:file-lock-busy-p hard)
        (check (and busy-p (eql pid (ls-flock::flock--process-id)))
               "hardlink alias did not identify its local holder")))
    (check (equal '(one two)
                  (multiple-value-list
                   (ls-flock:call-with-file-locks
                    (list path hard path)
                    (lambda ()
                      (dolist (alias (list path hard))
                        (multiple-value-bind (busy-p pid) (ls-flock:file-lock-busy-p alias)
                          (check (and busy-p (eql pid (ls-flock::flock--process-id)))
                                 "ordered alias group did not hold its common file")))
                      (values 'one 'two)))))
           "ordered hardlink aliases did not preserve body values")
    (check (not (ls-flock:file-lock-busy-p hard)) "ordered alias group did not release")))

#+win32
(defun tests--windows-access-errors (root)
  "Distinguish real write-access denial from lock contention."
  (let ((path (merge-pathnames "read-only.lock" root)))
    (with-open-file (stream path :direction :output) (write-line "fixture" stream))
    (unwind-protect
         (progn
           (check (plusp (tests--set-file-attributes (uiop:native-namestring path) 1))
                  "could not mark the access-error fixture read-only")
           (dolist (operation (list #'lease-acquire #'ls-flock:file-lock-busy-p))
             (let ((condition (handler-case (progn (funcall operation path) nil)
                                (ls-flock:file-lock-error (condition) condition))))
               (check (and condition (not (typep condition 'file-lock-busy)))
                      "access denial was not a typed non-busy lock error")
               (check (equal path (ls-flock:file-lock-error-pathname condition))
                      "access error did not identify the failed pathname"))))
      (check (plusp (tests--set-file-attributes (uiop:native-namestring path) #x80))
             "could not restore access-error fixture attributes"))))

#+sbcl
(defun tests--child-command (root)
  "Start the owning source with its canonical dependency setup, without registry overrides."
  (let* ((source (asdf:system-source-directory "ls-flock"))
         (setup  (or (probe-file (merge-pathnames ".qlot/setup.lisp" source))
                     (probe-file (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
                     (error "The subprocess fixture needs the project's dependency setup."))))
    (list (uiop:native-namestring sb-ext:*runtime-pathname*)
          "--noinform" "--no-userinit" "--no-sysinit" "--non-interactive"
          "--load" (uiop:native-namestring setup)
          "--eval" (format nil "(asdf:load-asd ~S)" (merge-pathnames "ls-flock.asd" source))
          "--eval" "(ql:quickload :ls-flock :silent t)"
          "--eval" (format nil "(assert (equal ~S (asdf:system-source-directory :ls-flock)))" source)
          "--eval" (with-standard-io-syntax
                     (write-to-string
                      `(progn
                         (ls-flock:lease-acquire ,(merge-pathnames "foreign-holder.lock" root)
                                                :guard-pathname ,(merge-pathnames "foreign-guard.lock" root))
                         (with-open-file (stream ,(merge-pathnames "foreign-holder.ready" root)
                                                 :direction :output)
                           (princ :ready stream))
                         (sleep 30)))))))

#+sbcl
(defun tests--cross-process (root)
  "Exercise native foreign contention, unknown Windows PID, crash release, and reuse."
  (let* ((pathname (merge-pathnames "foreign-holder.lock" root))
         (guard    (merge-pathnames "foreign-guard.lock" root))
         (ready    (merge-pathnames "foreign-holder.ready" root))
         (log      (merge-pathnames "foreign-holder.log" root))
         (process  (uiop:launch-program (tests--child-command root)
                                       :output log :error-output :output)))
    (unwind-protect
         (progn
           (sb-ext:with-timeout 20
             (loop until (probe-file ready) do
               (unless (uiop:process-alive-p process)
                 (error "Lock holder exited before readiness: ~A" (uiop:read-file-string log)))
               (sleep 0.05)))
           (multiple-value-bind (busy-p pid) (ls-flock:file-lock-busy-p pathname :guard-pathname guard)
             (check busy-p "foreign lock was not busy")
             #+win32 (check (null pid) "Windows reported an unobserved foreign PID")
             #-win32 (when pid
                       (check (= pid (uiop:process-info-pid process)) "wrong foreign owner PID")))
           (let ((condition (handler-case (lease-acquire pathname :guard-pathname guard)
                              (file-lock-busy (condition) condition))))
             (check (typep condition 'file-lock-busy) "foreign acquisition was not typed busy")
             #+win32
             (check (null (ls-flock:file-lock-busy-owner-pid condition))
                    "Windows fabricated a PID in its busy condition")))
      (when (uiop:process-alive-p process)
        (uiop:terminate-process process :urgent t))
      (sb-ext:with-timeout 5 (uiop:wait-process process)))
    (check (probe-file pathname) "crash fixture did not leave its lock file")
    (lease-release (lease-acquire pathname :guard-pathname guard))
    (check (not (probe-file pathname)) "could not reuse and clean up crashed holder's file")))

#+(and sbcl (not win32))
(defun tests--mixed-process (root)
  "Prove leases exclude other processes, not only other threads."
  (let* ((pathname (merge-pathnames "processes.lock" root))
         (program
           (format nil
                   "(let ((descriptor (sb-posix:open ~S ~
                                       (logior sb-posix:o-creat ~
                                               sb-posix:o-rdwr) ~
                                       #o600))) ~
                      (handler-case ~
                          (progn ~
                            (sb-posix:lockf descriptor sb-posix:f-tlock 0) ~
                            (sb-posix:exit 0)) ~
                        (error () (sb-posix:exit 7))))"
                   (namestring pathname)))
         (lease    (lease-acquire pathname)))
    (flet ((probe-exit-code ()
             (nth-value 2
                        (uiop:run-program
                         (list "sbcl" "--noinform" "--non-interactive"
                               "--no-sysinit" "--no-userinit"
                               "--eval" "(require :sb-posix)"
                               "--eval" program)
                         :ignore-error-status t))))
      (unwind-protect
           (progn
             (check (signals file-lock-busy (with-file-lock (pathname) nil))
                    "a scoped lock entered recursively under a lease")
             (check (= (probe-exit-code) 7) "a rejected scope dropped the lease")
             (let ((waiter (bordeaux-threads:make-thread
                            (lambda () (with-file-lock (pathname) :entered)))))
               (unwind-protect
                    (check (sb-ext:wait-for
                            (bordeaux-threads:with-lock-held
                                ((ls-flock::flock-state-mutex (ls-flock::lease--state lease)))
                              (ls-flock::lease--queue lease))
                            :timeout 5)
                           "a second thread did not wait for lease release")
                 (lease-release lease))
               (check (eq :entered (sb-thread:join-thread waiter :timeout 5 :default nil))
                      "the scoped waiter did not resume")))
        (lease-release lease))
      (with-file-lock (pathname)
        (check (signals file-lock-busy (lease-acquire pathname))
               "a lease entered under a scope")
        (check (bordeaux-threads:join-thread
                (bordeaux-threads:make-thread
                 (lambda () (signals file-lock-busy (lease-acquire pathname)))))
               "a second thread acquired a lease under a scope")
        (check (= (probe-exit-code) 7) "a rejected lease dropped the scope"))
      (setf lease (lease-acquire pathname))
      (unwind-protect
           (check (= (probe-exit-code) 7)
                  "another process acquired a held lease's lock")
        (lease-release lease))
      (check (= (probe-exit-code) 0)
             "another process could not lock a released lease file")))
  nil)

(defun tests--registry-churn (root)
  "Check that finished and failed acquisitions leave no registry entries."
  (let ((held (ls-flock::flock-state-held (ls-flock::flock--current-state))))
    (let ((before (hash-table-count held)))
      (dotimes (index 500)
        (with-file-lock ((merge-pathnames (format nil "item-~D.lock" index) root)) nil))
      (check (signals ls-flock:file-lock-error (with-file-lock (root) nil))
             "opening a directory did not fail")
      (check (signals ls-flock:file-lock-error (lease-acquire root))
             "leasing a directory did not fail")
      (check (= before (hash-table-count held))
             "completed or failed acquisitions retained reservations"))
    nil))

(defun run-tests ()
  "Run every ls-flock regression test."
  (setf *assertions* 0)
  (let ((root
          (uiop:ensure-directory-pathname
           (merge-pathnames
            (format nil "ls-flock-tests-~D-~D/"
                    (get-universal-time)
                    (random most-positive-fixnum))
            (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (dolist (test (list (list "SCOPED" #'tests--scoped-locks)
                               (list "THREADS" #'tests--thread-exclusion)
                               (list "LEASES" #'tests--leases)
                               (list "GUARDED-CLEANUP" #'tests--guarded-leases)
                               (list "REGISTRY-CHURN" #'tests--registry-churn)
                               #+(and sbcl (not win32))
                               (list "MIXED-PROCESS" #'tests--mixed-process)
                               #+(and sbcl (not win32))
                               (list "FORK-RESET" #'tests--fork-reset)
                               #+(and sbcl (not win32))
                               (list "RESTART-RESET" #'tests--restart-reset)
                               #+(and sbcl (not win32))
                               (list "POSIX-ALIASES" #'tests--aliases)
                               #+win32
                               (list "NTFS-HARDLINK-GROUP" #'tests--windows-aliases)
                               #+win32
                               (list "TYPED-ACCESS-ERRORS" #'tests--windows-access-errors)
                               #+sbcl
                               (list "FOREIGN-BUSY-CRASH-REUSE" #'tests--cross-process)))
             (funcall (second test) root)
             (format t "~&PASS ~A~%" (first test)))
           #+win32
           (format t "~&SKIP POSIX-FORK-RESTART: unavailable native POSIX descriptor fixtures.~%"))
      (uiop:delete-directory-tree root
                                  :validate          t
                                  :if-does-not-exist :ignore)))
  (format t "~&~:D ls-flock tests passed.~%" *assertions*)
  nil)
