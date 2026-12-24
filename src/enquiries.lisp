;;;; enquiries.lisp - Contact form: check, store in Kairos, then email.
;;;;
;;;; An enquiry is on disk before anyone sees the thank-you page. Email follows
;;;; from a background thread and is retried, so a mail fault loses nothing.

(in-package #:paren.site)

(defparameter *enquiry-types*
  '("Bespoke software development" "Maintenance and compliance systems" "Technical consultancy"
    "Software development contract" "Commercial partnership" "Open-source support" "General enquiry"))
(defparameter *timescales* '("As soon as possible" "Within three months" "Within a year" "Not decided yet"))
(defparameter *budgets* '("Under £5,000" "£5,000 to £20,000" "£20,000 to £50,000" "Over £50,000" "Not decided yet"))
(defparameter *retention-days* 365 "The privacy policy states this period.")

(defvar *enquiries* nil "Database of enquiries.")
(defvar *data-directory* nil)
(defvar *mail-to* "hello@paren.works")

(defun enquiry-schema ()
  (kairos:defschema
    (:enquiry/reference :db.type/string :db.card/one :unique :identity)
    (:enquiry/received :db.type/integer :db.card/one)
    (:enquiry/name :db.type/string :db.card/one)
    (:enquiry/organisation :db.type/string :db.card/one)
    (:enquiry/email :db.type/string :db.card/one)
    (:enquiry/type :db.type/string :db.card/one)
    (:enquiry/message :db.type/string :db.card/one)
    (:enquiry/timescale :db.type/string :db.card/one)
    (:enquiry/budget :db.type/string :db.card/one)
    (:enquiry/emailed :db.type/boolean :db.card/one)))

(defun enquiry-file (&optional (name "enquiries"))
  (merge-pathnames (format nil "~A.log" name) *data-directory*))

(defun open-enquiries ()
  (setf *enquiries* (open-database (namestring (enquiry-file)) (enquiry-schema))))

;;; ------------------------------------------------------------ form token

(defvar *secret* nil "Key for form tokens. New at each start.")

(defun token-signature (issued)
  (let ((mac (ironclad:make-mac :hmac *secret* :sha256)))
    (ironclad:update-mac mac (babel:string-to-octets issued))
    (ironclad:byte-array-to-hex-string (ironclad:produce-mac mac))))

(defun form-token ()
  "Says when the form was opened. It needs no session, so the page needs no cookie."
  (let ((issued (princ-to-string (get-universal-time))))
    (format nil "~A.~A" issued (token-signature issued))))

(defun token-age (token)
  "Seconds since TOKEN was issued, or NIL when it is not ours."
  (let ((dot (position #\. token)))
    (when (and dot (<= 1 dot 12) (every #'digit-char-p (subseq token 0 dot))
               (ironclad:constant-time-equal (babel:string-to-octets (subseq token (1+ dot)))
                                             (babel:string-to-octets (token-signature (subseq token 0 dot)))))
      (- (get-universal-time) (parse-integer token :end dot)))))

;;; ------------------------------------------------------------ checking

(defun clean (value)
  "VALUE trimmed, without control characters other than line breaks."
  (string-trim '(#\Space #\Tab #\Newline)
               (remove-if (lambda (c) (and (< (char-code c) 32) (not (char= c #\Newline)))) (or value ""))))

(defun one-line (value) (substitute #\Space #\Newline (clean value)))

(defun read-enquiry (params)
  "The enquiry in PARAMS as an alist of field and value."
  (loop for field in '("name" "organisation" "email" "type" "message" "timescale" "budget")
        for raw = (cdr (assoc field params :test #'string=))
        collect (cons field (if (string= field "message") (clean raw) (one-line raw)))))

(defun check-enquiry (enquiry)
  "Problems in ENQUIRY as an alist of field and message."
  (fluxion.validation:errors-alist
   (fluxion.validation:validate
    enquiry
    (list (list "name" (fluxion.validation:required "Enter your name.")
                (fluxion.validation:max-length 120 "Use 120 characters or fewer."))
          (list "organisation" (fluxion.validation:max-length 160 "Use 160 characters or fewer."))
          (list "email" (fluxion.validation:required "Enter your email address.")
                (fluxion.validation:matches-pattern "^[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]{1,64}@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)+$"
                                                    "Enter an address like name@example.com.")
                (fluxion.validation:max-length 254 "Use 254 characters or fewer."))
          (list "type" (fluxion.validation:one-of *enquiry-types* "Choose the closest match."))
          (list "message" (fluxion.validation:required "Tell us a little about the project.")
                (fluxion.validation:min-length 20 "Add a little more detail: at least 20 characters.")
                (fluxion.validation:max-length 5000 "Use 5,000 characters or fewer."))
          (list "timescale" (fluxion.validation:one-of (cons "" *timescales*) "Choose one of the options."))
          (list "budget" (fluxion.validation:one-of (cons "" *budgets*) "Choose one of the options."))))))

;;; ------------------------------------------------------------ storing

(defun new-reference ()
  (let ((alphabet "23456789ABCDEFGHJKMNPQRSTUVWXYZ"))
    (format nil "E-~{~A~}" (loop repeat 8 collect (char alphabet (ironclad:strong-random (length alphabet)))))))

(defun enquiry-datoms (entity reference received enquiry &optional emailed)
  (flet ((field (name) (cdr (assoc name enquiry :test #'string=))))
    (facts entity :enquiry/reference reference :enquiry/received received
                  :enquiry/name (field "name") :enquiry/organisation (field "organisation")
                  :enquiry/email (field "email") :enquiry/type (field "type") :enquiry/message (field "message")
                  :enquiry/timescale (field "timescale") :enquiry/budget (field "budget")
                  :enquiry/emailed emailed)))

(defun store-enquiry (enquiry)
  "Write ENQUIRY to disk and return its reference."
  (let ((reference (new-reference)))
    (with-database (*enquiries*)
      (kairos:transact (enquiry-datoms "new" reference (get-universal-time) enquiry)))
    reference))

(defun all-enquiries ()
  "Every stored enquiry as (ENTITY . plist)."
  (with-database (*enquiries*)
    (loop for row in (kairos:q :select (?e) :where ((?e :enquiry/reference ?reference)))
          for entity = (value row '?e)
          collect (cons entity (kairos:entity entity)))))

;;; ------------------------------------------------------------ email

(defun enquiry-text (e)
  (format nil "~A~2%Name: ~A~%Organisation: ~A~%Email: ~A~%Timescale: ~A~%Budget: ~A~%Reference: ~A~2%~A~%"
          (getf e :enquiry/type) (getf e :enquiry/name) (or (getf e :enquiry/organisation) "-") (getf e :enquiry/email)
          (or (getf e :enquiry/timescale) "-") (or (getf e :enquiry/budget) "-") (getf e :enquiry/reference)
          (getf e :enquiry/message)))

(defun configure-mail ()
  "Use SMTP when PAREN_SMTP_FILE names a file holding the user and password on two
lines. Otherwise messages are only counted in the log, never printed."
  (let ((file (uiop:getenv "PAREN_SMTP_FILE")))
    (setf fluxion.mail:*from* *mail-to*
          fluxion.mail:*backend*
          (if (and file (probe-file file))
              (destructuring-bind (user password &rest rest) (uiop:read-file-lines file)
                (declare (ignore rest))
                (fluxion.mail:make-smtp-mail-backend
                 :host (or (uiop:getenv "PAREN_SMTP_HOST") "mail.privateemail.com") :port 587 :ssl :starttls
                 :username (string-trim " " user) :password (string-trim " " password)))
              (fluxion.mail:make-null-mail-backend)))))

(defun deliver-pending ()
  "Email the enquiries that have not been sent yet."
  (loop for (entity . e) in (all-enquiries)
        unless (getf e :enquiry/emailed)
          do (handler-case
                 (progn
                   (fluxion.mail:send *mail-to* (format nil "Website enquiry ~A" (getf e :enquiry/reference)) (enquiry-text e)
                                      :headers (list (list "Reply-To" (getf e :enquiry/email))))
                   (with-database (*enquiries*)
                     (kairos:transact (facts entity :enquiry/emailed t))))
               (error (c) (format t "~&Email for ~A failed, will retry: ~A~%" (getf e :enquiry/reference) (type-of c))))))

;;; ------------------------------------------------------------ erasure

(defun rebuild-without (unwanted)
  "Kairos keeps history, so erasing means writing a new database without the
enquiries for which UNWANTED is true, and deleting the old file."
  (let* ((kept (remove-if unwanted (mapcar #'cdr (all-enquiries))))
         (fresh (enquiry-file "enquiries-new")))
    (uiop:delete-file-if-exists fresh)
    (let ((new (open-database (namestring fresh) (enquiry-schema))))
      (loop for e in kept
            for entity from 1
            do (with-database (new)
                 (kairos:transact (loop for (attribute value) on e by #'cddr
                                        when (eq (symbol-package attribute) (find-package :keyword))
                                          append (and (uiop:string-prefix-p "ENQUIRY/" (symbol-name attribute))
                                                      (facts entity attribute value))))))
      (funcall new nil))
    (funcall *enquiries* nil)
    (rename-file fresh (enquiry-file))
    (open-enquiries)
    (length kept)))

(defun erase-old-and-requested ()
  "Erase enquiries past the retention period, and any whose reference or email
address is a line in forget.txt beside the database."
  (let* ((list (merge-pathnames "forget.txt" *data-directory*))
         (named (when (probe-file list) (mapcar (lambda (l) (string-trim " " l)) (uiop:read-file-lines list))))
         (oldest (- (get-universal-time) (* *retention-days* 86400)))
         (unwanted (lambda (e) (or (< (getf e :enquiry/received) oldest)
                                   (member (getf e :enquiry/reference) named :test #'string-equal)
                                   (member (getf e :enquiry/email) named :test #'string-equal)))))
    (when (some unwanted (mapcar #'cdr (all-enquiries)))
      (format t "~&Enquiries erased. ~D kept.~%" (rebuild-without unwanted)))
    (when named (delete-file list))))

(defvar *maintenance* (bt:make-lock "Enquiry maintenance"))

(defun maintain-enquiries ()
  (bt:with-lock-held (*maintenance*)
    (handler-case (progn (erase-old-and-requested) (deliver-pending))
      (error (c) (format t "~&Enquiry maintenance failed: ~A~%" c)))))
