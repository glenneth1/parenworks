;;;; store.lisp - Kairos databases, each usable from any request thread.

(in-package #:paren.site)

(defun open-database (path schema)
  "Open PATH, a file or :MEMORY, and return a function that calls its argument
with that database current. Calls are serialised. With NIL it closes."
  (let ((lock (bt:make-lock "Kairos database")) peer transactor rules)
    (flet ((run (operation)
             (bt:with-lock-held (lock)
               (let ((kairos/api:*peer* peer)
                     (kairos/api:*transactor* transactor)
                     (kairos/api:*rule-db* rules))
                 (unwind-protect (funcall operation)
                   (setf peer kairos/api:*peer*
                         transactor kairos/api:*transactor*
                         rules kairos/api:*rule-db*))))))
      (run (lambda () (kairos:connect path :schema schema :cache-capacity 256)))
      (lambda (operation) (run (or operation #'kairos:disconnect))))))

(defmacro with-database ((database) &body body)
  `(funcall ,database (lambda () ,@body)))

(defun facts (entity &rest pairs)
  "Datoms for ENTITY from attribute and value PAIRS. Empty values are left out."
  (loop for (attribute value) on pairs by #'cddr
        unless (or (null value) (equal value ""))
          collect (kairos:make-datom entity attribute value)))

(defun value (row variable)
  (cdr (assoc variable row)))
