;;; -*- Mode: Lisp ; Base: 10 ; Syntax: ANSI-Common-Lisp -*-
;;;;; Utilities dealing with atomicity wrt concurrency in various lisps

#+xcvb (module (:depends-on ("package")))

(in-package #:fare-utils)

(defun make-tmpname-for (filename)
  (make-pathname
   :type (conc-string (pathname-type filename)
                      "_temp"
                      #+(and sbcl unix) (sb-unix:unix-getpid)
                      "_"
                      (random most-positive-fixnum))
   :defaults filename))

(defun call-with-atomic-file-creation (fun filename &optional tmpname)
  "Write through FUN, then close the temporary file before publishing it.
An unsuccessful write leaves the destination untouched."
  (let* ((target (merge-pathnames filename))
         (temp (and tmpname (merge-pathnames tmpname))))
    (when (equal temp target) (error "Temporary file is the destination: ~S" target))
    (let ((stream (if temp
                      (open temp :direction :io :if-exists :error :if-does-not-exist :create)
                      (loop do (setf temp (make-tmpname-for target))
                            thereis (open temp :direction :io :if-exists nil
                                              :if-does-not-exist :create)))))
      (unwind-protect
           (multiple-value-prog1 (funcall fun stream)
             (close stream)
             ;; RENAME-FILE otherwise inherits a missing type from TEMP.
             (rename-file-overwriting-target
              temp (if (pathname-type target) target
                       (make-pathname :type :unspecific :defaults target)))
             (setf temp nil))
        (when temp
          (unwind-protect
               (when (open-stream-p stream) (close stream :abort t))
            (delete-file-if-exists temp)))))))

(defmacro with-atomic-file-creation ((s filename &optional tmpname) &body body)
  "create some file contents and atomically commit them to file when they are
complete"
  `(call-with-atomic-file-creation #'(lambda (,s) ,@body) ,filename ,tmpname))

#| There is still a small race condition, since there is a small moment just
after the file is opened that we don't have protection against async signals;
but at worst it will leak a dangling temporary file, which we cannot avoid
anyway: we may get killed at any time by a more powerful signal or a segfault,
and no unwind-protect can help us at this point; the absence of ultimate
protection against internal or external errors is precisely the reason why
we're doing non-atomic file operations to a temporary file to be blessed
atomically, anyway.

Under Linux, rename-file is atomic, except if you're using an old
non-journalled filesystem and the kernel crashes just in the middle
of the rename, in which case who knows what is left after the fsck.
|#


#| ;;; broken...
(defmacro with-interrupts-disabled (&body body)
  #+sbcl (sb-sys:without-interrupts ,@body)
  #-(or sbcl)
  (progn ,@body))

(defmacro atomic-setq (var val)
  `(with-interrupts-disabled ()
     (setq ,var ,val)))

(defmacro unwind-protect-against-interrupts (body protection)
  #-(or)
  `(unwind-protect ,body ,protection))

(defun normalize-let-binding (x)
  (cond
    ((and (consp x) (consp (cdr x)) (null (cddr x)))
     x)
    ((symbolp x) (list x nil))
    (error "malformed let binding ~A" x)))

(defmacro protected-let* (bindings body protection)
  (let ((bindings (mapcar 'normalize-let-binding bindings)))
    `(let ,(mapcar 'car bindings)
      (unwind-protect
       (progn (atomic-setq ,@(reduce 'append bindings)) ,body)
       ,protection))))
|#
