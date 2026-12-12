(in-package #:ls-flock)

;;;; -- Conditions --

(define-condition file-lock-error (error)
  ((message
    :initarg       :message
    :reader        file-lock-error-message
    :type          string
    :documentation "The human-readable description of the failure.")
   (pathname
    :initarg       :pathname
    :reader        file-lock-error-pathname
    :type          pathname
    :documentation "The lock file involved in the failure."))
  (:report
   (lambda (condition stream)
     (format stream "~A (~A)"
             (file-lock-error-message condition)
             (file-lock-error-pathname condition))))
  (:documentation "An advisory file lock could not be opened or acquired."))

(define-condition file-lock-busy (file-lock-error)
  ()
  (:documentation "Another holder owns the advisory lock right now."))

(defun flock--busy (pathname)
  "Signal FILE-LOCK-BUSY for PATHNAME."
  (error 'file-lock-busy
         :message  "The advisory lock is held elsewhere."
         :pathname pathname))

(defun flock--fail (pathname message &rest arguments)
  "Signal FILE-LOCK-ERROR for PATHNAME described by MESSAGE."
  (error 'file-lock-error
         :message  (apply #'format nil message arguments)
         :pathname pathname))


;;;; -- In-Process Serialization --

;;; POSIX record locks are process-wide. Even closing a second descriptor
;;; can drop a live lock. Reserve the name before opening it and through
;;; close, regardless of which public API acquired it.

(defvar *flock-table-lock*
  (bordeaux-threads:make-lock "ls-flock tables")
  "Serialize local reservations and lease release.")

(defstruct reservation
  "A single acquisition, with a wait queue allocated only on contention."
  (owner (bordeaux-threads:current-thread))
  (queue nil)
  (lease nil))

(defvar *flock-reservations* (make-hash-table :test #'equal)
  "Map namestrings to current acquisitions, including those waiting on the OS.")

(defun flock--reserve (key wait-p)
  "Reserve KEY or return NIL on contention if waiting is disabled or recursive."
  (bordeaux-threads:with-lock-held (*flock-table-lock*)
    (loop for current = (gethash key *flock-reservations*)
          while current
          do (when (or (not wait-p)
                       (eq (reservation-owner current) (bordeaux-threads:current-thread)))
               (return-from flock--reserve nil))
             (unless (reservation-queue current)
               (setf (reservation-queue current) (sb-thread:make-waitqueue)))
             (sb-sys:with-interrupts
               (sb-thread:condition-wait (reservation-queue current) *flock-table-lock*)))
    (setf (gethash key *flock-reservations*) (make-reservation))))

(defun flock--forget (key)
  "Remove KEY under the table lock and wake waiters to recheck the table."
  (let ((queue (reservation-queue (gethash key *flock-reservations*))))
    (remhash key *flock-reservations*)
    (when queue
      (sb-thread:condition-broadcast queue))))


;;;; -- Scoped Locks --

(defun call-with-file-lock (pathname function &key (mode #o600))
  "Call FUNCTION while exclusively holding PATHNAME's advisory lock.

Waits for other processes and serializes this process's own threads
through a per-name reservation. Recursive acquisition signals FILE-LOCK-BUSY.
The empty lock file is created with MODE
when missing and intentionally left behind on release, so later holders
can reuse it. Acquisition failures signal FILE-LOCK-ERROR; conditions
from FUNCTION propagate unchanged."
  ;; Install unwind cleanup before allowing interruption of a holder.
  (sb-sys:without-interrupts
    (let ((key (namestring pathname)))
      (unless (sb-sys:allow-with-interrupts (flock--reserve key t))
        (flock--busy pathname))
      (unwind-protect
           (let ((descriptor (flock--open pathname mode)))
             (unwind-protect
                  (sb-sys:with-local-interrupts
                    (flock--lock descriptor pathname)
                    (funcall function))
               (flock--unlock descriptor)
               (flock--close descriptor)))
        (bordeaux-threads:with-lock-held (*flock-table-lock*)
          (flock--forget key))))))

(defmacro with-file-lock ((pathname &key (mode #o600)) &body body)
  "Evaluate BODY while exclusively holding PATHNAME's advisory lock."
  `(call-with-file-lock ,pathname (lambda () ,@body) :mode ,mode))


;;;; -- Exclusive Leases --

(defclass lease ()
  ((pathname
    :initarg       :pathname
    :reader        lease-pathname
    :type          pathname
    :documentation "The persistent file carrying the process-shared lock.")
   (descriptor
    :initarg       :descriptor
    :accessor      lease--descriptor
    :type          (or null integer)
    :documentation "The open descriptor holding the lock, or NIL after release."))
  (:documentation "A process-lifetime exclusive lease on one lock file."))

(defun lease-held-p (lease)
  "Return true when LEASE still owns an open lock descriptor."
  (not (null (lease--descriptor lease))))

(defun lease-acquire (pathname &key (mode #o600))
  "Acquire a process-lifetime exclusive lease on PATHNAME without waiting.

Signals FILE-LOCK-BUSY when this process has reserved PATHNAME for a
lease or scope, or another process owns the lock. The empty lock file may
remain after release or a crash; a later acquisition reuses it as soon
as the former owner has released it or exited."
  (sb-sys:without-interrupts
    (let* ((key         (namestring pathname))
           (reservation (flock--reserve key nil))
           (descriptor  nil))
      (unless reservation
        (flock--busy pathname))
      (unwind-protect
           (progn
             (setf descriptor (flock--open pathname mode))
             (flock--try-lock descriptor pathname)
             (setf (reservation-lease reservation)
                   (make-instance 'lease :pathname pathname :descriptor descriptor)))
        (unless (reservation-lease reservation)
          (when descriptor
            (flock--close descriptor))
          (bordeaux-threads:with-lock-held (*flock-table-lock*)
            (flock--forget key)))))))

(defun reset-after-fork ()
  "Drop lock state a fork child inherited from its parent.

POSIX record locks are not inherited across fork: the child owns none
of its parent's locks, while the copied tables claim otherwise. This
closes the child's copies of held lease descriptors, marks those
leases released, and clears local reservations. Call it in a fork
child before using ls-flock, never in a process whose own leases are
still live."
  (bordeaux-threads:with-lock-held (*flock-table-lock*)
    (loop for reservation being the hash-values of *flock-reservations*
          for lease = (reservation-lease reservation)
          when lease
            do (flock--close (lease--descriptor lease))
               (setf (lease--descriptor lease) nil))
    (clrhash *flock-reservations*))
  nil)

(defun lease-release (lease)
  "Release LEASE idempotently.

Closing the descriptor is the final authority even when an explicit
unlock reports an operating-system failure."
  (sb-sys:without-interrupts
    (bordeaux-threads:with-lock-held (*flock-table-lock*)
      (let ((descriptor (lease--descriptor lease))
            (key        (namestring (lease-pathname lease))))
        (when descriptor
          (setf (lease--descriptor lease) nil)
          (flock--unlock descriptor)
          (flock--close descriptor)
          (flock--forget key)))))
  nil)
