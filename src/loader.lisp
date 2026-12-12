(in-package #:template-protocol)

;;; Loaders (0.3.0; brief: "API sketch", "Includes and inheritance").
;;;
;;; A loader maps template names (strings) to sources. The environment's
;;; :loader is asked by GET-TEMPLATE and at render time by (:include …)
;;; (ir.lisp header, 0.3.0 ADDITIONS), so an :untrusted template reaches
;;; only what its loader offers.
;;;
;;; (template-loader-source loader name) → (values source syntax) or NIL
;;;   SOURCE a string (or IR); SYNTAX a syntax keyword for it, or NIL (the
;;;   environment's). NIL: the loader has no NAME. Methods:
;;;     NIL           no templates
;;;     a FUNCTION    called with NAME, returns the same values
;;;     STRING-LOADER, DIRECTORY-LOADER (below)
;;;   Any other class may take part with its own method.
;;;
;;; (make-string-loader alist)   ALIST ((name . source)…), names strings
;;;   (a hash table name → source is taken too). The syntax is the one
;;;   registered for the name's file extension ("x.mustache"), else NIL.
;;; (make-directory-loader paths &key extensions external-format)
;;;   PATHS a directory or a list of them, searched in order. NAME is a
;;;   relative path with "/" separators: empty, "." and ".." components and
;;;   the characters \ : * ? [ ] are refused (not found), so a name never
;;;   leaves the directories. Tried as given, then with each of EXTENSIONS
;;;   ("mustache" → NAME.mustache). The syntax: the one registered for the
;;;   file's extension (FIND-SYNTAX-BY-EXTENSION), else NIL. Files are read
;;;   with EXTERNAL-FORMAT (default :utf-8) at each call.
;;; (make-system-loader system directory &key extensions external-format)
;;;   A directory loader on DIRECTORY relative to the ASDF SYSTEM's source
;;;   directory, resolved when it is made.

(defgeneric template-loader-source (loader name)
  (:documentation "(values SOURCE SYNTAX) of the template NAME (a string) in
LOADER, or NIL when LOADER has none (file header).")
  (:method ((loader null) name)
    (declare (ignore name))
    nil)
  (:method ((loader function) name)
    (funcall loader name)))

(defclass template-loader () ()
  (:documentation "Base class of the core's loaders."))

(defun %name-extension (name)
  "The file extension of the last component of NAME, or NIL."
  (let* ((file (subseq name (1+ (or (position #\/ name :from-end t) -1))))
         (dot (position #\. file :from-end t)))
    (and dot (plusp dot) (< (1+ dot) (length file)) (subseq file (1+ dot)))))

(defun %name-syntax (name)
  (let ((extension (%name-extension name)))
    (and extension (find-syntax-by-extension extension))))

;;; ---- strings ----

(defclass string-loader (template-loader)
  ((templates :initarg :templates :reader string-loader-templates
              :documentation "An alist (name . source)."))
  (:documentation "Templates from an alist of names and sources."))

(defun make-string-loader (alist)
  "A STRING-LOADER over ALIST ((name . source)…) or a hash table name →
source (copied)."
  (let ((entries (if (hash-table-p alist)
                     (loop for k being the hash-keys of alist using (hash-value v)
                           collect (cons k v))
                     (copy-alist alist))))
    (dolist (entry entries)
      (unless (and (consp entry) (stringp (car entry)))
        (error 'type-error :datum entry :expected-type '(cons string t))))
    (make-instance 'string-loader :templates entries)))

(defmethod template-loader-source ((loader string-loader) name)
  (let ((entry (and (stringp name)
                    (assoc name (string-loader-templates loader) :test #'string=))))
    (when entry
      (values (cdr entry) (%name-syntax name)))))

;;; ---- directories ----

(defclass directory-loader (template-loader)
  ((directories :initarg :directories :reader directory-loader-directories)
   (extensions :initarg :extensions :initform '() :reader directory-loader-extensions)
   (external-format :initarg :external-format :initform :utf-8
                    :reader directory-loader-external-format))
  (:documentation "Templates from files under one or more directories."))

(defun %directory-pathname (x)
  "X (a pathname designator) as a directory pathname."
  (let ((p (pathname x)))
    (if (or (pathname-name p) (pathname-type p))
        (make-pathname :directory (append (or (pathname-directory p) (list :relative))
                                          (list (file-namestring p)))
                       :name nil :type nil :version nil :defaults p)
        p)))

(defun make-directory-loader (paths &key extensions (external-format :utf-8))
  "A DIRECTORY-LOADER over PATHS (a directory or a list of them; file header)."
  (make-instance 'directory-loader
                 :directories (mapcar #'%directory-pathname
                                      (if (listp paths) paths (list paths)))
                 :extensions (mapcar #'string extensions)
                 :external-format external-format))

(defun make-system-loader (system directory &key extensions (external-format :utf-8))
  "A DIRECTORY-LOADER on DIRECTORY under the ASDF SYSTEM's source directory."
  (make-directory-loader (asdf:system-relative-pathname system (%directory-pathname directory))
                         :extensions extensions :external-format external-format))

(defun %relative-template-pathname (name)
  "NAME (\"a/b.ext\") as a relative pathname, or NIL when it could leave the
directory or is not a plain name (file header)."
  (let ((parts (loop with start = 0
                     for slash = (position #\/ name :start start)
                     collect (subseq name start slash)
                     while slash
                     do (setf start (1+ slash)))))
    (when (and (stringp name) (plusp (length name))
               (notany (lambda (part)
                         (or (member part '("" "." "..") :test #'string=)
                             (find-if (lambda (c) (find c "\\:*?[]")) part)
                             (find (code-char 0) part)))
                       parts))
      (let* ((file (car (last parts)))
             (dot (position #\. file :from-end t))
             (typed (and dot (plusp dot) (< (1+ dot) (length file)))))
        (make-pathname :directory (cons :relative (butlast parts))
                       :name (if typed (subseq file 0 dot) file)
                       :type (and typed (subseq file (1+ dot))))))))

(defun %read-file (pathname external-format)
  (with-open-file (in pathname :external-format external-format)
    (let* ((text (make-string (file-length in)))
           (end (read-sequence text in)))
      (subseq text 0 end))))

(defmethod template-loader-source ((loader directory-loader) name)
  (when (stringp name)
    (let ((candidates (remove nil
                              (mapcar #'%relative-template-pathname
                                      (cons name
                                            (mapcar (lambda (ext) (format nil "~A.~A" name ext))
                                                    (directory-loader-extensions loader)))))))
      (dolist (directory (directory-loader-directories loader))
        (dolist (relative candidates)
          (let ((file (probe-file (merge-pathnames relative directory))))
            (when (and file (pathname-name file))
              (return-from template-loader-source
                (values (%read-file file (directory-loader-external-format loader))
                        (let ((type (pathname-type file)))
                          (and (stringp type) (find-syntax-by-extension type)))))))))))
  nil)
