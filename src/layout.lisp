;;;; layout.lisp - Page shell, icons and the pieces pages share.

(in-package #:paren.site)

(defparameter *origin* "https://paren.works")
(defparameter *email* "hello@paren.works")
(defparameter *webchat* "https://web.libera.chat/#paren.works")
(defparameter *available* t
  "Show the availability line on the Consultancy page. Set to NIL when fully booked.")
(defvar *version* "0" "Changes with each build, so browsers fetch new styles.")

(defparameter *icons*
  '(("arrow" . "<path d='M4 12h16m-7-7 7 7-7 7'/>")
    ("external" . "<path d='M6 18 18 6M8 6h10v10'/>")
    ("menu" . "<path d='M4 7h16M4 12h16M4 17h16'/>")
    ("theme" . "<circle cx='12' cy='12' r='8'/><path d='M12 4a8 8 0 0 1 0 16z' fill='currentColor'/>")
    ("board" . "<rect x='4' y='4' width='16' height='16' rx='2'/><path d='M4 9h16M9 9v11'/>")
    ("gather" . "<path d='M12 3v6m0 0L9 6m3 3 3-3M3 12h6m0 0-3-3m3 3-3 3M21 12h-6m0 0 3-3m-3 3 3 3'/><path d='M12 21v-6'/><circle cx='12' cy='12' r='1.5'/>")
    ("repeat" . "<path d='M5 11a7 7 0 0 1 12-4l2 2m0-5v5h-5M19 13a7 7 0 0 1-12 4l-2-2m0 5v-5h5'/>")
    ("eye" . "<path d='M2.5 12S6 5.5 12 5.5 21.5 12 21.5 12 18 18.5 12 18.5 2.5 12 2.5 12z'/><circle cx='12' cy='12' r='2.7'/>")
    ("check" . "<path d='M12 3 5 6v5.5c0 4.3 3 7.700 7 9.500 4-1.800 7-5.200 7-9.500V6z'/><path d='m9 12 2.200 2.200L15.500 10'/>")
    ("people" . "<circle cx='9' cy='8.500' r='3'/><path d='M3.500 19c.4-3.400 2.500-5 5.500-5s5.100 1.600 5.500 5M15.500 6a3 3 0 0 1 0 5.500M17 14.200c2 .5 3.200 2 3.500 4.800'/>")
    ("report" . "<path d='M6 3h8l4 4v14H6zM14 3v4h4'/><path d='M9 17v-3m3 3v-6m3 6v-4'/>")
    ("mail" . "<rect x='3.500' y='5.500' width='17' height='13' rx='2'/><path d='m4 7 8 6 8-6'/>")))

(defun icon (name)
  (format nil "<svg class='icon' viewBox='0 0 24 24' aria-hidden='true'>~A</svg>" (cdr (assoc name *icons* :test #'string=))))

(defparameter *navigation*
  '(("Solutions" . "/solutions") ("Consultancy" . "/consultancy") ("Open Source" . "/open-source")
    ("Projects" . "/projects") ("Our Work" . "/work") ("About" . "/about")))

(defun asset (path) (format nil "/static/~A?v=~A" path *version*))

(defun wordmark ()
  (spinneret:with-html-string
    (:a :class "brand" :href "/" :aria-label "Paren.Works, home"
      (:img :src (asset "brand/wordmark-dark.svg") :alt "" :width "437" :height "120"))))

(defun navigation-links (current)
  (spinneret:with-html-string
    (loop for (label . href) in *navigation*
          do (:a :href href :aria-current (when (uiop:string-prefix-p href current) "page") label))))

(defun page-header (current)
  (spinneret:with-html-string
    (:header :class "top"
      (:nav :class "wrap" :aria-label "Main"
        (:raw (wordmark))
        (:div :class "links" (:raw (navigation-links current)))
        (:button :type "button" :class "theme" :data-theme-toggle t :aria-label "Switch between light and dark" :hidden t (:raw (icon "theme")))
        (:a :class "btn small contact" :href "/contact" "Contact")
        (:details :class "menu"
          (:summary (:raw (icon "menu")) (:span :class "sr" "Menu"))
          (:div (:raw (navigation-links current)) (:a :href "/contact" "Contact")))))))

(defun page-footer ()
  (spinneret:with-html-string
    (:footer :class "foot"
      (:div :class "wrap foot-grid"
        (:div (:raw (wordmark))
              (:p "Software engineering for real-world operations.")
              (:a :href (format nil "mailto:~A" *email*) *email*))
        (:nav :aria-labelledby "f1" (:h2 :id "f1" "Services")
              (:a :href "/solutions" "Solutions") (:a :href "/consultancy" "Consultancy") (:a :href "/contact" "Discuss a project"))
        (:nav :aria-labelledby "f2" (:h2 :id "f2" "Company")
              (:a :href "/work" "Our work") (:a :href "/about" "About") (:a :href "/privacy" "Privacy") (:a :href "/terms" "Terms of use"))
        (:nav :aria-labelledby "f3" (:h2 :id "f3" "Community")
              (:a :href "/#community" "Join the conversation")
              (:a :href *webchat* "#paren.works on Libera.Chat")
              (:a :href "/projects" "Projects") (:a :href "/open-source" "Open source") (:a :href "https://github.com/parenworks" "GitHub")
              (:a :href "https://fluxion.paren.works/" "Fluxion") (:a :href "https://kairos.paren.works/" "Kairos")
              (:a :href "https://bouncer.paren.works/" "CLoak")))
      (:div :class "wrap legal"
        (:p "PAREN.WORKS LTD, trading as ParenWorks Systems. Registered in England and Wales, company number 17251713. "
            "Registered office: 2nd Floor College House, 17 King Edwards Road, Ruislip, London, HA4 7AE.")
        (:p "Built with " (:a :href "https://fluxion.paren.works/" "Fluxion") " and " (:a :href "https://kairos.paren.works/" "Kairos") ", in Common Lisp.")))))

(defun organisation-data ()
  (cl-json:encode-json-to-string
   '(("@context" . "https://schema.org") ("@type" . "Organization") ("name" . "ParenWorks Systems")
     ("legalName" . "PAREN.WORKS LTD") ("url" . "https://paren.works/") ("email" . "hello@paren.works")
     ("logo" . "https://paren.works/static/brand/icon-512.png")
     ("founder" . (("@type" . "Person") ("name" . "Glenn Thompson")))
     ("sameAs" . #("https://github.com/parenworks")))))

(defun document (path title description body &key head scripts (index t))
  "A complete HTML page."
  (let ((url (concatenate 'string *origin* path)))
    (spinneret:with-html-string
      (:doctype)
      (:html :lang "en-GB" :dir "ltr"
        (:head
          (:meta :charset "utf-8")
          (:meta :name "viewport" :content "width=device-width, initial-scale=1")
          (:title title)
          (:meta :name "description" :content description)
          (if index (:link :rel "canonical" :href url) (:meta :name "robots" :content "noindex"))
          (:meta :property "og:type" :content "website")
          (:meta :property "og:site_name" :content "Paren.Works")
          (:meta :property "og:title" :content title)
          (:meta :property "og:description" :content description)
          (:meta :property "og:url" :content url)
          (:meta :property "og:image" :content (concatenate 'string *origin* "/static/brand/social.png"))
          (:meta :name "twitter:card" :content "summary_large_image")
          (:meta :name "theme-color" :content "#101923")
          (:link :rel "icon" :href (asset "brand/icon.svg") :type "image/svg+xml")
          (:link :rel "apple-touch-icon" :href (asset "brand/apple-touch-icon.png"))
          (:link :rel "preload" :href "/static/fonts/manrope.woff2" :as "font" :type "font/woff2" :crossorigin t)
          (:script :src (asset "site.js"))
          (:link :rel "stylesheet" :href (asset "site.css"))
          (when head (:raw head))
          (when (string= path "/")
            (:raw (format nil "<script type='application/ld+json'>~A</script>" (organisation-data)))))
        (:body
          (:a :class "skip" :href "#main" "Skip to content")
          (:raw (page-header path))
          (:main :id "main" (:raw body))
          (:raw (page-footer))
          (when scripts (:raw scripts)))))))

;;; ------------------------------------------------------------ shared pieces

(defun label-html (text)
  "The small line above a heading, in parentheses."
  (spinneret:with-html-string (:p :class "label" (:b "(") text (:b ")"))))

(defun intro (label heading lead &optional more)
  "Page opening. HEADING and MORE are HTML."
  (spinneret:with-html-string
    (:section :class "intro"
      (:div :class "wrap" (:raw (label-html label)) (:h1 (:raw heading)) (:p :class "lead" lead) (when more (:raw more))))))

(defun call-to-action (&optional (heading "What could your organisation do more efficiently?")
                         (text "You may have a clear requirement, a problem that needs solving, or a project that needs more technical help. The first step is a conversation."))
  (spinneret:with-html-string
    (:section :class "wrap cta"
      (:div (:h2 heading) (:p text))
      (:div :class "actions"
        (:a :class "btn primary" :href "/contact" "Discuss your project" (:raw (icon "arrow")))
        (:a :class "btn" :href (format nil "mailto:~A" *email*) (:raw (icon "mail")) *email*)))))

(defun bullets (items) (spinneret:with-html-string (:ul :class "ticks" (dolist (i items) (:li i)))))

(defun project-picture (project)
  (asset (format nil "images/~A" (getf project :image))))

(defun project-image (project &key (eager nil))
  (spinneret:with-html-string
    (:img :src (project-picture project) :alt (getf project :alt)
          :width "1440" :height "900" :loading (if eager "eager" "lazy"))))

(defun tags (project)
  (spinneret:with-html-string
    (:p :class "tags" (:span :class "status" (getf project :status)) (:span (getf project :licence)))))

(defun showcase (project &key directory)
  "A project with its picture. It leads to the write-up here, and to the project's own website."
  (let ((page (getf project :page)) (site (getf project :site)))
    (spinneret:with-html-string
      (:article :class (format nil "show ~A" (getf project :accent))
        (:a :class "shot" :href page :tabindex "-1" :aria-hidden "true" (:raw (project-image project)))
        (:div (:p :class "kind" (getf project :category))
              (:h3 (:a :href page (getf project :name)))
              (:p (or (unless directory (getf project :commercial)) (getf project :summary)))
              (:raw (tags project))
              (:p :class "ways"
                (:a :class "more" :href page (format nil "About ~A" (getf project :name)) (:raw (icon "arrow")))
                (when site (:a :class "more" :href site :aria-label (format nil "Visit the ~A website" (getf project :name))
                               "Visit site" (:raw (icon "external"))))))))))

(defun feature (project &aux (page (or (getf project :page) (getf project :site))))
  "A project given the full width. Without a page here, it leads to the project's own website."
  (spinneret:with-html-string
    (:article :class (format nil "feature ~A" (getf project :accent))
      (:div (:p :class "kind" (getf project :category))
            (:h3 (:a :href page (getf project :name)))
            (:p :class "lead" (getf project :summary))
            (:p (getf project :commercial))
            (:raw (tags project))
            (:a :class "btn" :href page (format nil "~:[Visit~;About~] ~A" (getf project :page) (getf project :name))
                (:raw (icon (if (getf project :page) "arrow" "external")))))
      (:a :class "shot" :href page :tabindex "-1" :aria-hidden "true" (:raw (project-image project))))))
