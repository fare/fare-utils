;;; -*- Mode: Lisp ; Base: 10 ; Syntax: ANSI-Common-Lisp -*-

#+xcvb (module (:depends-on ("package" "base/macros")))

(in-package :fare-utils)

;;; File replacement functions
(defun clobber-file-with-vector (file vector &key (external-format :default))
  (with-open-file (s file
                     :direction :output
                     :if-exists :rename-and-delete
                     :if-does-not-exist :create
                     :element-type (array-element-type vector)
                     :external-format external-format)
    (write-sequence vector s)))

(defparameter $buffer-size 8192)

#-gcl ;;---*** Test this code, fix it, then find out if GCL still borks when compiling it
(defmacro with-buffered-file-contents ((vector file
                                        &key
                                        (buffer-size '$buffer-size)
                                        (element-type ''(unsigned-byte 8))
                                        (external-format :default))
                                       &body body)
  "Call BODY on successive nonempty chunks from FILE. The final chunk may
be shorter than BUFFER-SIZE. Copy a chunk to retain it beyond the iteration.
A missing file yields no chunks."
  (let ((stream (gensym)) (buffer (gensym)) (count (gensym)) (size (gensym)))
    (evaluating-once (element-type external-format)
      `(let ((,size ,buffer-size))
         (check-type ,size (integer 1 *))
         (with-open-file (,stream ,file :direction :input :if-does-not-exist nil
                                        :element-type ,element-type :external-format ,external-format)
           (when ,stream
             (loop :with ,buffer = (make-array ,size :element-type ,element-type)
                   :for ,count = (read-sequence ,buffer ,stream)
                   :while (plusp ,count)
                   :do (let ((,vector (if (= ,count ,size) ,buffer (subseq ,buffer 0 ,count))))
                         ,@body))))))))

(defun get-file-contents (file &key
                                   (element-type '(unsigned-byte 8))
                                   (external-format :default))
  (with-open-file (s file
                     :direction :input
                     :if-does-not-exist nil
                     :element-type element-type
                     :external-format external-format)
    (when s
      (let* ((size (and (file-position s :end) (file-position s)))
             (vector (if size
                         (make-array (list size) :element-type element-type)
                         (error "could not determine file size"))))
        (file-position s :start)
        (let ((end (read-sequence vector s)))
          (if (= end size) vector (subseq vector 0 end)))))))

(defun file-contents-equal-vector-p (file vector &key (external-format :default))
  ;; a buffering version will be needed for large files
  (let ((contents (get-file-contents file
                                     :element-type (array-element-type vector)
                                     :external-format external-format)))
    (and contents
         (typecase vector
           (string
            (equal vector contents))
           ((vector (unsigned-byte 8) *)
            (equalp vector contents))
           (t
            (error "can't compare file contents to that"))))))

(defun clobber-file-if-different (file vector &key (external-format :default))
  (unless (file-contents-equal-vector-p file vector :external-format external-format)
    (clobber-file-with-vector file vector :external-format external-format)
    t))
