(in-package #:parenworks)

;;; Email sending via SMTP

(defvar *smtp-host* "mail.privateemail.com"
  "SMTP server hostname.")

(defvar *smtp-port* 587
  "SMTP server port (STARTTLS).")

(defvar *smtp-user* nil
  "SMTP username, loaded from secrets file.")

(defvar *smtp-password* nil
  "SMTP password, loaded from secrets file.")

(defvar *contact-email* "hello@paren.works"
  "Email address to receive contact form submissions.")

(defvar *from-email* "hello@paren.works"
  "Email address to send from.")

(defun load-smtp-credentials ()
  "Load SMTP credentials from the secrets file."
  (let ((creds-file "/opt/parenworks/secrets/smtp-credentials"))
    (when (probe-file creds-file)
      (with-open-file (stream creds-file :direction :input)
        (setf *smtp-user* (string-trim '(#\Space #\Newline #\Return) 
                                       (read-line stream nil "")))
        (setf *smtp-password* (string-trim '(#\Space #\Newline #\Return) 
                                           (read-line stream nil ""))))
      (format t "~&Loaded SMTP credentials~%"))))

(defun send-email (to subject body &key (from *from-email*))
  "Send an email via SMTP."
  (unless (and *smtp-user* *smtp-password*)
    (error "SMTP credentials not configured"))
  (handler-case
      (progn
        (cl-smtp:send-email *smtp-host* from to subject body
                            :port *smtp-port*
                            :ssl :starttls
                            :authentication `(,*smtp-user* ,*smtp-password*))
        (format t "~&Email sent successfully to ~A~%" to)
        t)
    (error (e)
      (format t "~&Email send failed: ~A~%" e)
      nil)))

(defun send-contact-form-email (name email message)
  "Send a contact form submission email."
  (let ((subject (format nil "Paren.Works Contact: ~A" name))
        (body (format nil "New contact form submission:~%~%Name: ~A~%Email: ~A~%~%Message:~%~A"
                      name email message)))
    (send-email *contact-email* subject body)))

;; Load credentials when this file is loaded
(load-smtp-credentials)
