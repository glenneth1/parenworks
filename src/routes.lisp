;;;; routes.lisp - Which address answers with what.
;;;;
;;;; Only /demo and its stream and action reach Fluxion's sessions. Everything
;;;; else is answered here, so ordinary pages set no cookie.

(in-package #:paren.site)

(defparameter *redirects*
  '(("/services" . "/solutions") ("/portfolio" . "/work") ("/portfolio/clabber" . "/work/clabber")
    ("/portfolio/workbench" . "/work") ("/index.html" . "/") ("/favicon.ico" . "/static/brand/icon-512.png"))
  "Addresses of the previous site.")

(defvar *rendered* (make-hash-table :test 'equal) "Finished pages by path.")

(defparameter *security-headers*
  '(:x-content-type-options "nosniff" :x-frame-options "DENY" :referrer-policy "strict-origin-when-cross-origin"
    :permissions-policy "camera=(), geolocation=(), microphone=()"
    :content-security-policy "default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self'; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"))

(defun respond (status type body &rest headers)
  (list status (append (list :content-type type) headers *security-headers*) (list body)))

(defun respond-html (status body &rest headers)
  (apply #'respond status "text/html; charset=utf-8" body headers))

(defun redirect-to (path &optional (status 301))
  (respond status "text/plain" "" :location path))

(defun render-pages ()
  (let ((*print-pretty* nil))
    (clrhash *rendered*)
    (loop for (path title description body) in *pages*
          do (setf (gethash path *rendered*) (document path title description (funcall body))))))

(defun sitemap ()
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?><urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">~{<url><loc>~A~A</loc></url>~}</urlset>"
          (loop for path in (append (mapcar #'first *pages*) '("/contact")) append (list *origin* path))))

(defun not-found ()
  (respond-html 404 (document "/404" "Page not found | Paren.Works" "There is no page at this address."
                              (intro "404" "There is no page <em>at this address.</em>" "It may have moved when the site was rebuilt."
                                     (html (:div :class "actions" (:a :class "btn primary" :href "/" "Home page") (:a :class "btn" :href "/contact" "Contact"))))
                              :index nil)))

;;; ------------------------------------------------------------ contact

(defun client-address (env)
  "The visitor's address. Caddy sets X-Forwarded-For, and only Caddy can reach us."
  (let ((forwarded (gethash "x-forwarded-for" (getf env :headers))))
    (if forwarded (string-trim " " (car (last (uiop:split-string forwarded :separator ",")))) (getf env :remote-addr))))

(defun contact-page (&key (status 200) values errors problem)
  (respond-html status (document "/contact" "Contact | Paren.Works" "Tell Paren.Works about your project, your requirements or an open-source question."
                                 (contact-html values errors problem))
                :cache-control "no-store"))

(defun sent-page (reference)
  (respond-html 200 (document "/contact/sent" "Enquiry received | Paren.Works" "Thank you for your enquiry." (sent-html reference) :index nil)
                :cache-control "no-store"))

(defun receive-enquiry (env)
  (let* ((params (ignore-errors (fluxion.server:parse-form-body env)))
         (enquiry (read-enquiry params))
         (age (token-age (or (cdr (assoc "token" params :test #'string=)) "")))
         (errors (check-enquiry enquiry)))
    (cond
      ;; A program filled in the hidden field. Look as if it worked.
      ((string/= "" (clean (cdr (assoc "website" params :test #'string=)))) (sent-page (new-reference)))
      (errors (contact-page :status 422 :values enquiry :errors errors))
      ((or (null age) (> age 43200))
       (contact-page :status 422 :values enquiry :problem "The page was open for a long time. Everything you wrote is still here, so please send it again."))
      ((< age 3) (contact-page :status 422 :values enquiry :problem "That was very quick, so we are checking you are a person. Please send it again."))
      ((not (fluxion.rate:check-limit :enquiry env))
       (contact-page :status 429 :values enquiry :problem (format nil "We have had several enquiries from your connection. Please email ~A instead." *email*)))
      (t (let ((reference (store-enquiry enquiry)))
           (bt:make-thread #'maintain-enquiries :name "Send enquiry")
           (redirect-to (format nil "/contact/sent?ref=~A" reference) 303))))))

;;; ------------------------------------------------------------ demonstration

(defun demo-page (body &optional token)
  (respond-html 200
                (document "/demo" "Live demonstration | Paren.Works" "Try a small operations board built with Fluxion and Kairos."
                          (html
                            (:raw (intro "live demonstration" "Run the day. <em>Then look back at it.</em>"
                                         "Move the work along, then choose any earlier point to see the board exactly as it stood. The organisation is invented, and only you can see your changes."))
                            (:div :class "wrap" (:raw body)
                              (:noscript (:p :class "caption" "The controls need JavaScript."))
                              (:p :class "caption" "The board is a " (:a :href "https://fluxion.paren.works/" "Fluxion") " component with its own "
                                  (:a :href "https://kairos.paren.works/" "Kairos") " database. Both are deleted after 30 minutes without use."))
                            (:raw (call-to-action "Would this help your team?" "We can build one around your own sites, people and rules.")))
                          :head (when token (fluxion.render:csrf-meta-tag token))
                          :scripts (when token (fluxion.render:fluxion-script-tag :path (format nil "/static/fluxion.js?views=1&v=~A" *version*))))
                :cache-control "no-store"))

(defun demo (app session env)
  "Fluxion's page handler. Reached only through DEMO-HANDLER."
  (declare (ignore app env))
  (demo-page (fx:render (fx:session-component session "board")) (fx:session-csrf-token session)))

(defun demo-handler (app handler limit)
  "Let in at most LIMIT visitors at a time. Others see the board without controls."
  (let ((lock (bt:make-lock "Demonstration admission")))
    (lambda (env)
      (let ((session (fluxion.server::get-or-create-session app env :existing-only t))
            (path (getf env :path-info)))
        (cond ((equal path "/demo")
               (bt:with-lock-held (lock)
                 (if (or (and (null session) (>= (bt:with-lock-held ((fx:app-session-lock app)) (fluxion.server:app-session-count app)) limit))
                         (zerop (cdr (assoc :sse_available (fluxion.server:app-capacity app)))))
                     (demo-page (sample-board))
                     (funcall handler env))))
              (session (funcall handler env))
              ((equal path "/sse") (list 200 '(:content-type "text/event-stream" :cache-control "no-store")
                                         (list (format nil "event: fluxion-expired~%data: {}~2%"))))
              (t (respond 403 "text/plain" "Session expired")))))))

;;; ------------------------------------------------------------ dispatch

(defvar *runtime* nil "Fluxion's browser script.")

(defvar *static-files* nil "Addresses under /static/ that exist. Nothing else is served.")

(defun find-static-files ()
  "List the files now. Fluxion's own handler would follow .. out of the directory."
  (let ((root (truename "static/")))
    (setf *static-files*
          (loop for file in (directory (merge-pathnames "**/*.*" root) :resolve-symlinks nil)
                when (pathname-name file)
                  collect (concatenate 'string "/static/" (enough-namestring file root))))))

(defun static-response (handler env)
  (let ((response (when (member (getf env :path-info) *static-files* :test #'string=) (funcall handler env))))
    (if (and response (listp response) (eql 200 (first response)))
        (list (first response)
              (append (second response) '(:cache-control "public, max-age=31536000, immutable" :x-content-type-options "nosniff"))
              (third response))
        (not-found))))

(defun route (handler demo env)
  (let* ((path (getf env :path-info)) (method (getf env :request-method))
         (trimmed (if (and (> (length path) 1) (char= #\/ (char path (1- (length path))))) (string-right-trim "/" path) path))
         (moved (cdr (assoc trimmed *redirects* :test #'string=))))
    (cond
      ((and (eq method :post) (string= path "/contact")) (receive-enquiry env))
      ((and (eq method :post) (string= path "/action/board/step")) (funcall demo env))
      ((not (eq method :get)) (respond 405 "text/plain" "Method not allowed" :allow "GET, HEAD"))
      ((string= path "/static/fluxion.js")
       (respond 200 "application/javascript; charset=utf-8" *runtime* :cache-control "public, max-age=31536000, immutable"))
      ((uiop:string-prefix-p "/static/" path) (static-response handler env))
      ((string= path "/health") (funcall handler env))
      ((or (string= path "/demo") (string= path "/sse")) (funcall demo env))
      (moved (redirect-to moved))
      ((string/= path trimmed) (redirect-to (if (string= trimmed "") "/" trimmed)))
      ((gethash path *rendered*) (respond-html 200 (gethash path *rendered*) :cache-control "public, max-age=300"))
      ((string= path "/contact") (contact-page))
      ((string= path "/contact/sent")
       (let ((reference (cdr (assoc "ref" (quri:url-decode-params (or (getf env :query-string) "") :lenient t) :test #'string=))))
         (if (and reference (cl-ppcre:scan "^E-[2-9A-Z]{8}$" reference)) (sent-page reference) (redirect-to "/contact" 303))))
      ((string= path "/sitemap.xml") (respond 200 "application/xml; charset=utf-8" (sitemap)))
      ((string= path "/robots.txt") (respond 200 "text/plain; charset=utf-8" (format nil "User-agent: *~%Disallow: /demo~%Sitemap: ~A/sitemap.xml~%" *origin*)))
      (t (not-found)))))

(defun site-routes (handler demo)
  (lambda (env)
    (if (eq :head (getf env :request-method))
        (let ((response (if (member (getf env :path-info) '("/sse" "/demo") :test #'string=)
                            (respond-html 200 "")
                            (route handler demo (list* :request-method :get env)))))
          (if (listp response) (list (first response) (second response) '("")) response))
        (route handler demo env))))
