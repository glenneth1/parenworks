;;;; server.lisp - Load, build and run the Paren.Works site. Start it with ./serve

(require :asdf)
(dolist (name '("Fluxion" "kairos"))
  (push (truename (format nil "deps/~A/" name)) asdf:*central-registry*)
  (unless (equal (truename (format nil "deps/~A/" name)) (truename (asdf:system-source-directory (string-downcase name))))
    (error "Another copy of ~A is being loaded. Run ./deps.sh and start with ./serve" name)))
(dolist (system '("kairos" "fluxion/hunchentoot" "fluxion/client" "fluxion/mail" "fluxion/rate" "cl-smtp"))
  (if (find-package :quicklisp)
      (uiop:symbol-call :quicklisp :quickload system :silent t)
      (asdf:load-system system)))

(defpackage #:paren.site
  (:use #:cl)
  (:local-nicknames (#:fx #:fluxion) (#:bt #:bordeaux-threads)))
(in-package #:paren.site)

(dolist (file '("store" "projects" "enquiries" "layout" "board" "pages" "routes"))
  (multiple-value-bind (fasl warnings failure)
      (compile-file (format nil "src/~A.lisp" file) :output-file (merge-pathnames (format nil "paren-site-~D-~A.fasl" (sb-posix:getpid) file) (uiop:temporary-directory)))
    (when (or warnings failure) (error "~A.lisp did not compile cleanly." file))
    (load fasl)
    (delete-file fasl)))

(setf *runtime* (fluxion.client:client-js-string)
      *version* (write-to-string (get-universal-time) :base 36 :radix nil))

(defvar *stopping* nil)

;; Write every closing tag. Leaving out </p> would pull a following link into the paragraph.
(setf spinneret:*html-style* :tree)

(defun main ()
  (setf *print-pretty* nil
        *default-pathname-defaults* (uiop:getcwd)
        *secret* (ironclad:random-data 32)
        *data-directory* (uiop:ensure-directory-pathname (or (uiop:getenv "PAREN_SITE_DATA") (merge-pathnames "data/"))))
  (let* ((port (parse-integer (or (uiop:getenv "PORT") "5312")))
         (app (fx:make-fluxion-app :port port :server :hunchentoot :static-dir (truename "static/")
                                   :session-cookie-name "paren-demo" :session-ttl 1800 :reactive-scope :session
                                   :parameter-keys :string :request-log nil :max-streams 48 :listen-backlog 128
                                   :max-thread-count 96 :max-accept-count 128)))
    (ensure-directories-exist *data-directory*)
    (load-projects)
    (open-enquiries)
    (configure-mail)
    (render-pages)
    (find-static-files)
    (fluxion.rate:define-limit :enquiry :window 3600 :max-requests (parse-integer (or (uiop:getenv "PAREN_ENQUIRY_LIMIT") "5")) :key-fn #'client-address)
    (fx:add-middleware app (lambda (handler) (site-routes handler (demo-handler app handler 256))))
    (fx:register-component-factory app "board" (lambda () (make-instance 'board)) :recover t)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn
           (fx:start app #'demo :address "127.0.0.1" :debug nil)
           (format t "~&Paren.Works site http://127.0.0.1:~D/~%" port)
           (finish-output)
           ;; Every minute: send unsent email, erase old and requested enquiries.
           (loop for tick from 0 until *stopping*
                 do (when (zerop (mod tick 300)) (maintain-enquiries) (finish-output))
                    (sleep .2)))
      (fx:stop app)
      (funcall *enquiries* nil))))

(let ((output (uiop:getenv "PAREN_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                                       :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
