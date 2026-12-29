;;;; swank-egcl.lisp --- Swank backend for the EGCL Common Lisp system.
;;;;
;;;; Single-threaded (communication style NIL): EGCL has threads, but the
;;;; nil style needs nothing from them and is what this backend is tested at.
;;;;
;;;; This code has been placed in the Public Domain.  All warranties
;;;; are disclaimed.

(defpackage swank/egcl
  (:use cl swank/backend))

(in-package swank/egcl)

;;;; Swank-mop

(eval-when (:compile-toplevel :load-toplevel :execute)
  (import-swank-mop-symbols
   :egcl-mop
   '(:slot-definition-documentation
     :class-name :method-qualifiers
     :standard-generic-function :standard-method :standard-class))
  (import-to-swank-mop
   '(cl:class-name cl:method-qualifiers
     cl:standard-generic-function cl:standard-method cl:standard-class))
  (defun swank-mop:slot-definition-documentation (slot)
    (declare (ignore slot))
    nil))

;;;; Communication style

(defimplementation preferred-communication-style ()
  nil)

;;;; TCP sockets
;;;
;;; Over EGCL's own socket primitives. A "socket" here is whatever
;;; %SOCKET-LISTEN answered; the backend only ever hands it back.

(defimplementation create-socket (host port &key backlog)
  (declare (ignore host))
  (egcl::%socket-listen "127.0.0.1" port (or backlog 5)))

(defimplementation local-port (socket)
  (egcl::%socket-local-port socket))

(defimplementation close-socket (socket)
  (egcl::%socket-close socket))

(defimplementation accept-connection (socket &key external-format buffering timeout)
  (declare (ignore external-format buffering timeout))
  (egcl::%socket-accept socket))

(defimplementation socket-fd (socket)
  (if (integerp socket) socket (egcl::%socket-fd socket)))

(defimplementation wait-for-input (streams &optional timeout)
  ;; STREAMS mixes socket streams with the inferior Lisp's stdin, which is
  ;; an ordinary stream. Poll both the sockets and LISTEN on other streams.
  (let ((deadline (and (numberp timeout)
                       (not (eq timeout t))
                       (+ (float-time) timeout))))
    (flet ((ready-p (stream)
             (if (typep stream 'egcl-sockets:socket-stream)
                 (egcl::%socket-wait-for-input stream 0)
                 (listen stream))))
      (loop
        (let ((ready (remove-if-not #'ready-p streams)))
          (when ready (return ready)))
        (cond ((eq timeout t) (return nil))
              ((and deadline (>= (float-time) deadline))
               (return nil)))
        (let ((sockets (remove-if-not
                        (lambda (stream)
                          (typep stream 'egcl-sockets:socket-stream))
                        streams)))
          (if sockets
              (let ((wait (if deadline
                              (min 50 (max 1 (round
                                              (* 1000 (- deadline
                                                         (float-time))))))
                            50)))
                (egcl::%socket-wait-for-any sockets wait))
            (sleep (if deadline
                       (min 0.05 (max 0 (- deadline (float-time))))
                     0.05))))))))

;;;; Streams

(defimplementation make-fd-stream (fd external-format)
  (declare (ignore fd external-format))
  ;; The nil communication style never needs one, and answering a stream that
  ;; is not connected to FD would be worse than saying so.
  (error "MAKE-FD-STREAM is not implemented on EGCL"))

;;;; Process

(defimplementation getpid ()
  (egcl-posix:getpid))

(defimplementation quit-lisp ()
  (egcl::%exit 0))

(defimplementation lisp-implementation-type-name ()
  "egcl")

;;;; Compilation
;;;
;;; The file path uses EGCL's compiler and preserves its result values.
;;; Source-position mapping and conversion to Swank compiler notes are not
;;; implemented yet; compiler conditions retain their ordinary Lisp handling.

(defimplementation call-with-compilation-hooks (function)
  (funcall function))

(defimplementation swank-compile-string (string &key buffer position filename line column policy)
  (declare (ignore buffer position filename line column policy))
  (with-input-from-string (stream string)
    (loop for form = (read stream nil :eof)
          until (eq form :eof)
          do (eval form)))
  (values t nil nil))

(defimplementation swank-compile-file (input-file output-file load-p external-format
                                       &key policy)
  (declare (ignore policy))
  (multiple-value-bind (artifact warnings-p failure-p)
      (compile-file input-file :output-file output-file :external-format external-format)
    (when (and load-p artifact (not failure-p))
      (load artifact))
    (values artifact warnings-p failure-p)))

;;;; Debugging

(defun make-invoke-debugger-hook (hook)
  (when hook
    (lambda (condition old-hook)
      (funcall hook condition old-hook))))

(defimplementation install-debugger-globally (function)
  (setq egcl-ext:*invoke-debugger-hook*
        (make-invoke-debugger-hook function)))

(defimplementation call-with-debugger-hook (hook fun)
  (let ((egcl-ext:*invoke-debugger-hook* (make-invoke-debugger-hook hook)))
    (funcall fun)))

(defimplementation call-with-debugging-environment (debugger-loop-fn)
  (egcl-ext:call-with-debugging-environment debugger-loop-fn))

(defimplementation compute-backtrace (start end)
  (egcl-ext:compute-backtrace start end))

(defimplementation print-frame (frame stream)
  (egcl-ext:print-frame frame stream))

(defun frame-by-number (index)
  (nth index (egcl-ext:compute-backtrace 0 nil)))

(defimplementation frame-source-location (frame-number)
  (let ((frame (frame-by-number frame-number)))
    (or (and frame
             (multiple-value-bind (form file line column same)
                 (egcl-ext:frame-operation-source frame)
               (declare (ignore form))
               (when (and same file line)
                 (make-location `(:file ,file)
                                `(:line ,line ,(or column 0))))))
        (let ((function (and frame (egcl-ext:frame-function frame))))
          (and function
               (multiple-value-bind (file pos)
                   (egcl-ext:definition-source function)
                 (when file
                   (make-location `(:file ,file)
                                  `(:position ,(1+ (or pos 0))))))))
        (make-error-location "No source location for frame ~D"
                             frame-number))))

(defimplementation frame-locals (frame-number)
  (declare (ignore frame-number))
  '())

(defimplementation frame-var-value (frame-number var-id)
  (declare (ignore frame-number var-id))
  nil)

(defimplementation frame-call (frame-number)
  (let ((frame (frame-by-number frame-number)))
    (if frame
        (with-output-to-string (stream)
          (egcl-ext:print-frame frame stream))
        "")))

;;;; Introspection

(defimplementation arglist (name)
  (multiple-value-bind (lambda-list available)
      (handler-case (egcl-ext:function-lambda-list name)
        (error () (values nil nil)))
    (if available lambda-list :not-available)))

(defimplementation describe-symbol-for-emacs (symbol)
  (let ((result '()))
    (flet ((doc (kind)
             (handler-case
                 (or (documentation symbol kind) :not-documented)
               (error () :not-documented)))
           (add (key value)
             (when value (setf result (list* key value result)))))
      (add :variable (when (boundp symbol) (doc 'variable)))
      (when (fboundp symbol)
        (add (cond ((special-operator-p symbol) :special-operator)
                   ((macro-function symbol) :macro)
                   ((typep (fdefinition symbol) 'generic-function)
                    :generic-function)
                   (t :function))
             (doc 'function)))
      (when (and (symbolp symbol) (fboundp `(setf ,symbol)))
        (add :setf (doc 'function)))
      (when (find-class symbol nil)
        (add :class (doc 'type)))
      result)))

(defimplementation describe-definition (name type)
  (or (handler-case
          (case type
            (:variable (documentation name 'variable))
            (:function (documentation name 'function))
            (:class (documentation (find-class name) 'class))
            (t nil))
        (error () nil))
      :not-documented))

(defun definition-dspec (kind name)
  (case kind
    (:function `(defun ,name))
    (:generic-function `(defgeneric ,name))
    (:macro `(defmacro ,name))
    (:compiler-macro `(define-compiler-macro ,name))
    (:variable `(defvar ,name))
    (:constant `(defconstant ,name))
    (:symbol-macro `(define-symbol-macro ,name))
    (:class `(defclass ,name))
    (:structure `(defstruct ,name))
    (:condition `(define-condition ,name))
    (:type `(deftype ,name))
    (:setf-expander `(define-setf-expander ,name))
    (:method-combination `(define-method-combination ,name))
    (:package `(defpackage ,name))
    (t (list kind name))))

(defimplementation find-definitions (name)
  (let ((kinds '(:function :generic-function :macro :compiler-macro
                 :variable :constant :class :condition :structure :type
                 :setf-expander :method-combination :package)))
    (loop for kind in kinds
          for (file pos) = (multiple-value-list
                            (ignore-errors
                             (egcl-ext:definition-source name kind)))
          when file
            collect `(,(definition-dspec kind name)
                      ,(make-location `(:file ,file)
                                      `(:position ,(1+ (or pos 0))))))))

;;;; Gray streams

(defimplementation gray-package-name ()
  "EGCL-GRAY-STREAMS")
