#+xcvb (module (:depends-on ("package")))
(in-package :fare-utils-test)

(defsuite* (test-files :in test-suite))

(deftest test-pathname-prefix ()
  (is (equal "src" (top-level-name #p"src/base/file.lisp")))
  (is (portable-namestring-prefix<= "/" "/src"))
  (is (portable-namestring-prefix<= "src/" "src/base"))
  (is (portable-namestring-prefix<= "src" "src/base"))
  (is (not (portable-namestring-prefix<= "src" "src2/base"))))

#-gcl
(deftest test-file-chunks ()
  (with-temporary-file (:pathname path)
    (clobber-file-with-vector path "abcde")
    (let ((chunks nil))
      (with-buffered-file-contents (chunk path :buffer-size 2 :element-type 'character)
        (push (copy-seq chunk) chunks))
      (is (equal (nreverse chunks) '("ab" "cd" "e"))))
    (delete-file path)
    (with-buffered-file-contents (chunk path)
      (error "Unexpected chunk ~S for missing file" chunk))))

(deftest test-character-file-length ()
  (with-temporary-file (:pathname path)
    (let ((text (string (code-char #xe9))))
      (clobber-file-with-vector path text :external-format *utf-8-external-format*)
      (is (equal text (get-file-contents path :element-type 'character :external-format *utf-8-external-format*))))))

(deftest test-atomic-file-creation ()
  (with-temporary-file (:pathname path)
    (is (equal '(1 2) (multiple-value-list
                       (fare-utils::with-atomic-file-creation (s path)
                         (write-string "before" s)
                         (values 1 2)))))
    (with-temporary-file (:pathname temp)
      (signals file-error
        (fare-utils::with-atomic-file-creation (s path temp) (write-string "collision" s)))
      (delete-file temp)
      (is (eq :abort (catch 'abort
                       (fare-utils::with-atomic-file-creation (s path temp)
                         (write-string "partial" s)
                         (throw 'abort :abort)))))
      (is (null (probe-file temp))))
    (is (equal "before" (get-file-contents path :element-type 'character)))))

(deftest test-extensionless-atomic-file ()
  (with-temporary-file (:pathname path :type nil)
    (fare-utils::with-atomic-file-creation (s path) (write-string "new" s))
    (is (equal "new" (get-file-contents path :element-type 'character)))))
