;;;; pages.lisp - Every page that is the same for every visitor.

(in-package #:paren.site)

(defvar *pages* '() "Page definitions as (PATH TITLE DESCRIPTION FUNCTION), in sitemap order.")

(defmacro defpage (path (title description) &body body)
  "Define the page at PATH. BODY returns the HTML inside <main>."
  `(setf *pages* (append (remove ,path *pages* :key #'first :test #'string=)
                         (list (list ,path ,title ,description (lambda () ,@body))))))

(defmacro html (&body body) `(spinneret:with-html-string ,@body))

;;; ------------------------------------------------------------ home

(defparameter *capabilities*
  '(("gather" "Centralise information" "Bring records, documents and activities into one accessible system.")
    ("repeat" "Automate repetitive work" "Cut manual data entry, administration and duplicated effort.")
    ("eye" "Improve visibility" "See outstanding work, deadlines and performance across the organisation.")
    ("check" "Manage compliance" "Keep structured inspection records, corrective actions and supporting evidence.")
    ("people" "Coordinate teams" "Assign responsibilities, schedule work and follow progress.")
    ("report" "Simplify reporting" "Produce consistent management and customer reports from the data you already hold.")))

(defparameter *process*
  '(("Understand" "We look at your current processes, the problems in them and what you want to achieve.")
    ("Define" "We agree requirements, deliverables, scope and commercial terms in writing.")
    ("Develop" "We build in short stages, with regular demonstrations and room for your feedback.")
    ("Deploy" "We deliver the application, its documentation and the training we agreed.")
    ("Support" "We provide maintenance, technical support and further development as you need it.")))

(defpage "/" ("Paren.Works | Software engineering for real-world operations"
              "Bespoke business applications, operational management systems and technical consultancy from ParenWorks Systems.")
  (html
    (:section :class "hero"
      (:div :class "wrap"
        (:div :class "hero-text"
          (:raw (label-html "independent software engineering"))
          (:h1 "Software engineering for " (:em (:span :class "together" "real-world") " operations."))
          (:p :class "lead" "Business applications, operational systems and technical consultancy for organisations that need better ways to manage their work, information and people.")
          (:div :class "actions"
            (:a :class "btn primary" :href "/contact" "Discuss your project" (:raw (icon "arrow")))
            (:a :class "btn" :href "/solutions" "Explore our solutions")))
        (:img :class "hero-art" :src (asset "brand/site.svg") :alt "" :width "860" :height "700")))
    (:section :class "wrap" :aria-label "Demonstration" 
      (:raw (sample-board))
      (:p :class "caption" "A working example of the kind of system we build, with an invented organisation. "
          "It runs on " (:a :href "https://fluxion.paren.works/" "Fluxion") " and " (:a :href "https://kairos.paren.works/" "Kairos") "."))
    (:section :class "wrap section"
      (:div :class "heading"
        (:h2 "When spreadsheets and email are " (:em "no longer enough."))
        (:p "Many organisations run critical work on disconnected spreadsheets, email chains and manual reports. As they grow, accurate records and consistent oversight get harder to keep. We bring those processes together in software built for the purpose."))
      (:ul :class "grid three plain"
        (loop for (icon title text) in *capabilities*
              do (:li (:raw (icon icon)) (:h3 title) (:p text)))))
    (:section :class "wrap section"
      (:h2 "What we do")
      (:div :class "offers"
        (:article :class "offer"
          (:p :class "kind" "Business solutions")
          (:h3 "Software built around your operations.")
          (:p "Applications for maintenance, inspection programmes, administration and day-to-day workflows.")
          (:raw (bullets '("Maintenance and asset management" "Inspection and compliance systems" "Workflow automation" "Internal applications, reporting and dashboards")))
          (:a :class "more" :href "/solutions" "Explore solutions" (:raw (icon "arrow"))))
        (:article :class "offer"
          (:p :class "kind" "Technology consultancy")
          (:h3 "Technical expertise when you need it.")
          (:p "Independent development, technical project management and systems integration, for a defined project or an ongoing engagement.")
          (:raw (bullets '("Software engineering" "Technical project management" "Systems integration" "Application modernisation" "Common Lisp development")))
          (:a :class "more" :href "/consultancy" "Explore consultancy" (:raw (icon "arrow"))))
        (:article :class "offer quiet"
          (:p :class "kind" "Open source")
          (:h3 "Engineering in the open.")
          (:p "Frameworks, developer tools and infrastructure that we maintain and share.")
          (:raw (bullets '("Fluxion" "Kairos" "Sextant" "Developer tools")))
          (:a :class "more" :href "/open-source" "Explore open source" (:raw (icon "arrow"))))))
    (:section :class "band"
      (:div :class "wrap split"
        (:div
          (:raw (label-html "experience"))
          (:h2 "Software informed by " (:em "practical experience."))
          (:p "ParenWorks brings together software engineering, international programme management, electrical engineering, quality assurance and regulatory compliance.")
          (:p "That background shapes how we build: from what a person in the field needs to record, to what senior management needs to see.")
          (:a :class "more" :href "/about" "About the company" (:raw (icon "arrow"))))
        (:ul :class "sectors"
          (dolist (sector '("Engineering and construction" "Facilities management" "Inspection and compliance" "Professional services" "International operations" "Small and medium-sized businesses"))
            (:li sector)))))
    (:section :class "wrap section"
      (:div :class "heading"
        (:h2 "Selected work")
        (:p "From inspection records to live communications, these are systems we build and use."))
      (:raw (feature (project "findfixprove")))
      (:div :class "shows three" (dolist (p (projects-on "home")) (:raw (showcase p))))
      (:div :class "ways"
        (:a :class "more" :href "/projects" "Explore our projects" (:raw (icon "arrow")))
        (:a :class "more" :href "/work" "See all our work" (:raw (icon "arrow")))))
    (:section :class "wrap section"
      (:h2 "From first discussion to " (:em "ongoing support."))
      (:ol :class "process"
        (loop for (title text) in *process* do (:li (:h3 title) (:p text)))))
    (:section :class "wrap section split"
      (:div
        (:raw (label-html "technology"))
        (:h2 "Built on independent engineering."))
      (:div
        (:p "We use established technologies and open-source software to build reliable, maintainable applications. Common Lisp is central to our practice, supported by PostgreSQL, Linux and modern web standards. We also develop our own frameworks and tools, and share them.")
        (:div :class "actions"
          (:a :class "btn" :href "/about#technology" "Our engineering approach")
          (:a :class "btn" :href "https://github.com/parenworks" "View GitHub" (:raw (icon "external"))))))
    (:section :class "band" :id "community" :aria-labelledby "community-title"
      (:div :class "wrap split"
        (:div
          (:raw (label-html "community"))
          (:h2 :id "community-title" "Join the " (:em "conversation."))
          (:p (:strong "#paren.works") " on Libera.Chat"))
        (:div
          (:p "We build our software in the open. Come and talk to us about Common Lisp, Emacs, our projects, or something you're building yourself.")
          (:p "Choose a nickname and join in your browser. No Discord account. No proprietary platform. No installation required.")
          (:div :class "actions"
            (:a :class "btn primary" :href *webchat* "Join the conversation" (:raw (icon "arrow"))))
          (:p :class "hint" "Already using IRC? Connect to irc.libera.chat on port 6697 with TLS and enter " (:code "/join #paren.works") "."))))
    (:raw (call-to-action))))

;;; ------------------------------------------------------------ solutions

(defparameter *solutions*
  '((:id "maintenance" :title "Maintenance and asset management"
     :problem "Work orders sit in inboxes, asset details live in several spreadsheets, and nobody can say what is overdue."
     :answer "A maintenance system (CMMS) shaped around your assets, sites and teams, with one list of work and one history for each asset."
     :benefit "Less time chasing updates, and a record you can show to a customer or an insurer."
     :can ("Asset and equipment registers" "Planned maintenance schedules" "Work order management" "Maintenance histories" "Technician assignment" "Stock and materials" "Management dashboards" "Customer reports"))
    (:id "inspection" :title "Inspection and compliance"
     :problem "Findings are written up in reports, then lost. Proving that each one was fixed means searching through email."
     :answer "An inspection system that follows every finding through corrective action, checking and closure, with the evidence attached."
     :benefit "You can show what was found, what was done and who confirmed it."
     :can ("Inspection schedules" "Configurable assessment forms" "Finding and defect management" "Risk classification" "Photographic evidence" "Corrective action tracking" "Verification and closure" "Audit histories and reports")
     :note ("FindFixProve, our own product for electrical inspection teams, is in development." "/work/findfixprove"))
    (:id "automation" :title "Business process automation"
     :problem "The same information is typed more than once, and approvals wait for someone to forward an email."
     :answer "Requests, approvals and documents handled by software, connected to the systems you already use."
     :benefit "Fewer mistakes, shorter waits and time back for the work that needs people."
     :can ("Digital requests and approvals" "Automatic notifications" "Document generation" "Spreadsheet replacement" "Data import and export" "Management reports"))
    (:id "applications" :title "Bespoke business applications"
     :problem "Off-the-shelf software makes you change how you work, or charges for features you will never use."
     :answer "An application with the screens, rules and language of your own business, and nothing else."
     :benefit "People learn it quickly, because it matches the job they already do."
     :can ("Customer management" "Project tracking" "Internal administration" "Customer and supplier portals" "Resource scheduling" "Operational dashboards"))
    (:id "support" :title "Hosting and application support"
     :problem "The person who built the system has moved on, updates are overdue and nobody has tested the backups."
     :answer "We run and look after applications for you, on our infrastructure or yours, under an agreement that says what is covered."
     :benefit "One accountable contact, and a system that keeps up with your business."
     :can ("Application deployment" "Managed hosting" "Database maintenance" "Software updates" "Backup and recovery" "Technical support agreements" "Continued development")))
  "What we offer. These are systems we can build, not finished products.")

(defpage "/solutions" ("Business software solutions | Paren.Works"
                       "Maintenance and asset management, inspection and compliance, automation, bespoke applications, hosting and support.")
  (html
    (:raw (intro "solutions" "Software designed around <em>the way you work.</em>"
                 "Every organisation has its own processes, responsibilities and reporting requirements. We build applications to fit them."
                 (html (:nav :class "jump" :aria-label "On this page"
                             (dolist (s *solutions*) (:a :href (format nil "#~A" (getf s :id)) (getf s :title)))))))
    (dolist (s *solutions*)
      (:section :class "wrap solution" :id (getf s :id)
        (:div
          (:h2 (getf s :title))
          (:dl :class "case"
            (:dt "The problem") (:dd (getf s :problem))
            (:dt "What we build") (:dd (getf s :answer))
            (:dt "What you gain") (:dd (getf s :benefit)))
          (when (getf s :note)
            (:p (first (getf s :note)) " " (:a :href (second (getf s :note)) "Take a look") ".")))
        (:div :class "panel" (:h3 "It can include") (:raw (bullets (getf s :can))))))
    (:section :class "wrap section"
      (:h2 "Ways to work with us")
      (:ul :class "grid three plain"
        (:li (:h3 "Fixed scope") (:p "A defined application, with deliverables and price agreed before work starts."))
        (:li (:h3 "In stages") (:p "Start with the most pressing part, use it, then decide what comes next."))
        (:li (:h3 "Monthly support") (:p "Maintenance, support and further development for a system you rely on."))))
    (:raw (call-to-action))))

;;; ------------------------------------------------------------ consultancy

(defparameter *services*
  '(("software" "Software engineering" "Back-end development, web applications, databases and internal business systems.")
    ("management" "Technical project management" "Requirements, scoping, delivery planning, stakeholder coordination and acceptance testing.")
    ("integration" "Systems integration" "Connecting applications, databases, APIs and the platforms you already run.")
    ("operations" "Operational systems consultancy" "Reviewing existing processes and finding practical improvements.")
    ("lisp" "Common Lisp consultancy" "Application development, architecture, care of existing codebases and specialist tooling.")
    ("infrastructure" "Application infrastructure" "Deployment, hosting and maintenance on Linux.")))

(defpage "/consultancy" ("Technical consultancy and software development | Paren.Works"
                         "Independent software engineering, technical project management, systems integration and Common Lisp consultancy.")
  (html
    (:raw (intro "consultancy" "Independent technical consultancy and <em>software development.</em>"
                 "Hands-on help for organisations that need more development capacity, experienced project leadership or specialist support with business systems."
                 (html (when *available*
                         (:p :class "available" (:i) "Available for selected consultancy and software development engagements.")))))
    (:section :class "wrap section first"
      (:h2 "What we can take on")
      (:ul :class "grid three plain"
        (loop for (id title text) in *services* do (:li :id id (:h3 title) (:p text)))))
    (:section :class "band"
      (:div :class "wrap split"
        (:div (:raw (label-html "engagements"))
              (:h2 "Engage us in the way that suits " (:em "your project."))
              (:p "We work remotely with clients in the United Kingdom, the Middle East and elsewhere, directly or alongside your own team."))
        (:raw (bullets '("Fixed-scope development projects" "Short consultancy assignments" "Part-time technical engagements" "Longer development contracts" "Monthly support and maintenance" "Subcontracting and technology partnerships")))))
    (:section :class "wrap section split"
      (:div (:h2 "What you can expect"))
      (:div (:dl :class "case"
              (:dt "One person who knows the detail") (:dd "You deal with the engineer doing the work.")
              (:dt "Operational understanding") (:dd "Glenn Thompson, who founded the company, has managed international engineering and compliance programmes as well as building software.")
              (:dt "Work you can check") (:dd "Much of our code is public. You can judge its quality before you call."))
            (:div :class "actions" (:a :class "btn" :href "/open-source" "See our open source") (:a :class "btn" :href "/about" "About Glenn"))))
    (:raw (call-to-action "Need another pair of experienced hands?" "Tell us about the project, the timescale and the skills you are missing. We will say plainly whether we are a good fit."))))

;;; ------------------------------------------------------------ open source

(defpage "/open-source" ("Open source | Paren.Works"
                         "Fluxion, Kairos, Sextant and other open-source software for Common Lisp, developed by Paren.Works.")
  (html
    (:raw (intro "open source" "<span class='code'><b>(</b>engineering-in-the-open<b>)</b></span>"
                 "Open source is a fundamental part of how we work. We develop, maintain and contribute to software for the Common Lisp ecosystem and for independent developers."))
    (:section :class "wrap projects"
      (dolist (p (projects-on "open-source"))
        (:article :class (format nil "project ~A" (getf p :accent)) :id (getf p :id)
          (:div (:p :class "kind" (getf p :category)) (:h2 (getf p :name)) (:p (getf p :summary)))
          (:dl :class "meta" (:div (:dt "Status") (:dd (getf p :status))) (:div (:dt "Licence") (:dd (getf p :licence))))
          (:div :class "go"
            (when (getf p :site) (:a :href (getf p :site) "Website" (:raw (icon "external"))))
            (:a :href (getf p :repository) :aria-label (format nil "~A source code" (getf p :name)) "Source" (:raw (icon "external")))
            (when (getf p :documentation) (:a :href (getf p :documentation) :aria-label (format nil "~A documentation" (getf p :name)) "Documentation" (:raw (icon "external"))))
            (when (getf p :page) (:a :href (getf p :page) :aria-label (format nil "About ~A" (getf p :name)) "Read more" (:raw (icon "arrow"))))))))
    (:section :class "wrap section split"
      (:div (:h2 "Contributing"))
      (:div (:p "Bug reports, questions and patches are welcome. Open an issue on the project's GitHub page first if the change is large, so we can agree the approach.")
            (:p "You can also find us in " (:a :href *webchat* "#paren.works on Libera.Chat") ".")
            (:a :class "more" :href "https://github.com/parenworks" "All repositories on GitHub" (:raw (icon "external")))))
    (:raw (call-to-action "Need help with one of our projects?" "We offer consultancy, integration help, sponsored development and commercial support for selected projects."))))

;;; ------------------------------------------------------------ projects

(defpage "/projects" ("Projects | Paren.Works"
                      "Explore Kairos, Fluxion, CLoak, Sextant, Rhizome, Hypomnema, Clatter and Samefold. See the software in use and find its guides and source code.")
  (html
    (:section :class "intro"
      (:div :class "wrap heading"
        (:div (:raw (label-html "open source")) (:h1 "Our " (:em "projects.")))
        (:div
          (:p :class "lead" "Kairos stores this site's project list. Fluxion serves the pages. See how the same two tools power " (:a :href "/work/sleevenotes" "Sleevenotes, an independent music journal") ".")
          (:nav :class "ways" :aria-label "Project sections"
            (:a :class "more" :href "#infrastructure" "Infrastructure" (:raw (icon "arrow")))
            (:a :class "more" :href "#tools" "Desktop and developer tools" (:raw (icon "arrow")))))))
    (:section :class "wrap section first" :id "infrastructure"
      (:h2 "Infrastructure")
      (:div :class "shows three" (dolist (p (projects-on "platforms")) (:raw (showcase p :directory t)))))
    (:section :class "wrap section" :id "tools"
      (:h2 "Desktop and developer tools")
      (:div :class "shows" (dolist (p (projects-on "tools")) (:raw (showcase p :directory t)))))
    (:section :class "wrap section" :id "next"
      (:h2 "In development")
      (dolist (p (projects-on "next")) (:raw (feature p))))
    (:section :class "wrap section split"
      (:h2 "More open source")
      (:div (:p "Looking for Gilt, CLabber or a way to contribute? Our open-source list includes project status, licences and repository links.")
            (:a :class "more" :href "/open-source" "All open-source projects" (:raw (icon "arrow")))))
    (:raw (call-to-action "Could one of these tools help your team?"
                          "Tell us what you want to build or connect. We can help with integration, training and development."))))

(defmacro deftool (id (title description) guide &body sections)
  "A project guide with a full-size screenshot and links from the register."
  `(defpage ,(format nil "/projects/~A" id) (,title ,description)
     (let ((p (project ,id)))
       (html
         (:section :class "intro"
           (:div :class "wrap tool-intro"
             (:div
               (:raw (label-html (string-downcase (getf p :category))))
               (:h1 (getf p :name))
               (:p :class "lead" (getf p :summary))
               (:raw (tags p))
               (:div :class "actions"
                 (when (getf p :site)
                   (:a :class "btn primary" :href (getf p :site) (format nil "Visit ~A" (getf p :name)) (:raw (icon "external"))))
                 (:a :class (if (getf p :site) "btn" "btn primary") :href (getf p :documentation) ,guide (:raw (icon "external")))
                 (:a :class "btn" :href (getf p :repository) "Source code" (:raw (icon "external")))))
             (:figure
               (:a :class "shot" :href (project-picture p) (:raw (project-image p :eager t)))
               (:figcaption (:a :href (project-picture p) "View full screenshot" (:raw (icon "external")))))))
         (:div :class "wrap study"
           ,@sections
           (:a :class "more" :href "/projects" "All projects" (:raw (icon "arrow"))))))))

(deftool "sextant" ("Sextant, a Common Lisp debugger and language server | Paren.Works"
                    "Follow a value through a running Lisp program, inspect stack frames and use a restart in Emacs, Vim, Neovim or VS Code.")
    "First session"
  (:section (:h2 "A live debugging session")
    (:p "A calculation has stopped because it expected a number. In the editor, Sextant shows the failing line beside the stack. The value of " (:code "WEIGHT") " is " (:code "NIL") ". Was it already missing when the caller passed it in?")
    (:p "Move up a frame and inspect the same object. Once you know what happened, choose the program's " (:code "USE-WEIGHT") " restart to supply a number and continue the calculation."))
  (:section (:h2 "Try the example")
    (:p "In the " (:a :href "https://sextant.paren.works/#demo" "interactive walkthrough") ", inspect the example frame and choose a replacement weight. The frame is simulated, but the Lisp restart runs on the server.")
    (:p "For a live debugger session, follow the first-session guide to build Sextant, then run " (:code "make demo") " in the project directory. The demo stops at a deliberate error and finishes with " (:code "Recovered: 36") "."))
  (:section (:h2 "Choose your editor")
    (:p "Sextant speaks the Language Server Protocol for editing and the Debug Adapter Protocol for debugging. The project includes clients for Emacs and Vim, with companion extensions for Neovim and VS Code.")))

(deftool "rhizome" ("Rhizome, a programmable Wayland window manager | Paren.Works"
                    "Explore a keyboard-driven Linux desktop with a Common Lisp window manager for the River Wayland compositor.")
    "Setup guide"
  (:section (:h2 "Divide the desktop")
    (:p "River draws the windows. Rhizome decides where they go, which window has focus and what a keystroke does. Tile an editor beside a terminal, float a reference window or call up a scratchpad without leaving the keyboard.")
    (:p "Try the " (:a :href "https://rhizome.paren.works/#playground" "layout playground") ". Switch between a grid, a master stack and a single frame, then select a window to bring it into focus. The simulation runs entirely in your browser."))
  (:section (:h2 "Change a running session")
    (:p "Open the live Lisp prompt and evaluate " (:code "*workspace-count*") " to see how many workspaces you have. The same prompt can run a command like " (:code "(switch-workspace 3)") " or redefine a layout.")
    (:p "Use hooks to respond to new windows or changes of focus. The application launcher, window rules and keyboard commands are all part of the same programmable desktop."))
  (:section (:h2 "Before you start")
    (:p "Rhizome is alpha software. The setup guide covers River, Common Lisp dependencies and session startup. Try a nested session before switching your everyday desktop.")))

(deftool "hypomnema" ("Hypomnema, a local notebook for research and planning | Paren.Works"
                      "Write notes, connect sources and plan follow-up work in a personal notebook on your desktop, in a terminal or in a local web browser.")
    "Notebook guide"
  (:section (:h2 "From a source to a draft")
    (:p "Start with a field recording. Attach it to a note, link the note to a reading list and add a checklist for the article you are writing. When you return to the draft, follow the link back to the original material.")
    (:p "Try the " (:a :href "https://hypomnema.paren.works/#notebook" "sample notebook") " with a fictional observation. Link it to a project and schedule a task."))
  (:section (:h2 "Plan the next session")
    (:p "Put an interview on the calendar or set aside an hour to review the transcript. The weekly view shows overlapping commitments side by side. Keep project decisions with the notes that led to them.")
    (:p "Explore the " (:a :href "https://hypomnema.paren.works/#history" "project history timeline") " to see why a harbour chart release was blocked on Thursday and approved on Friday."))
  (:section (:h2 "One local notebook")
    (:p "Write in the desktop application, add a reference from the terminal or use the local web interface to plan the week. The notebook lives on your machine and needs no online account or subscription.")))

(deftool "clatter" ("Clatter, IRC in Common Lisp and Emacs Lisp | Paren.Works"
                    "Explore CLatter, the original Common Lisp terminal client, the clatter-irc library, clatter.el for Emacs and the experimental clatter-clim client.")
    "Terminal guide"
  (:section (:h2 "CLatter")
    (:p "Glenn Thompson wrote " (:a :href "https://github.com/parenworks/CLatter" "CLatter") " in Common Lisp. The original client uses Croatoan and ncurses to put multiple IRC networks in one terminal. Switch between buffers with Ctrl-P and Ctrl-N, or split the display with Ctrl-W."))
  (:section (:h2 "clatter-irc")
    (:p "The protocol code from CLatter became " (:a :href "https://github.com/parenworks/clatter-irc" "clatter-irc") ", a Common Lisp library. Use it to parse IRCv3 messages, connect to a network or build a bot without bringing along the terminal interface."))
  (:section (:h2 "clatter.el")
    (:p (:a :href "https://github.com/parenworks/clatter.el" "clatter.el") " was written from scratch in Emacs Lisp. It gives each conversation its own buffer and does not depend on the Common Lisp library.")
    (:p "Install " (:code "clatter") " from MELPA in Emacs 30.1 or later and run " (:code "M-x clatter-quick-connect") ". See the " (:a :href "https://github.com/parenworks/clatter.el/blob/main/GUIDE.org" "Emacs guide") " for multi-network setup.")
    (:p "Compare " (:a :href (asset "images/clatter.webp") "the original Emacs screenshot") " with the same exchange replayed in the terminal above. Or try the " (:a :href "https://clatter.paren.works/#demo" "offline demo") " to see how " (:a :href "/work/cloak" "CLoak") " plays back messages while you catch up."))
  (:section (:h2 "clatter-clim")
    (:p (:a :href "https://github.com/parenworks/clatter-clim" "clatter-clim") " is an experimental McCLIM front end for clatter-irc. It treats nicknames and channels as objects you can act on. The first target is the native desktop, with terminal and browser support on the " (:a :href "https://github.com/parenworks/clatter-clim/blob/main/ROADMAP.org" "roadmap") ".")))

;;; ------------------------------------------------------------ work

(defpage "/work" ("Our work | Paren.Works"
                  "Explore Paren.Works case studies in business applications, independent publishing and software engineering, including FindFixProve and Sleevenotes.")
  (html
    (:raw (intro "our work" "Practical applications. <em>Demonstrable engineering.</em>"
                 "Explore our products, websites and open-source software. We use sample data for demonstrations and show customer work only with permission."))
    (:section :class "wrap section first"
      (:h2 "Business applications")
      (dolist (p (projects-on "business")) (:raw (feature p))))
    (:section :class "wrap section"
      (:h2 "Independent publishing")
      (dolist (p (projects-on "publishing")) (:raw (feature p))))
    (:section :class "wrap section"
      (:h2 "Software engineering")
      (:div :class "shows three" (dolist (p (projects-on "platforms")) (:raw (showcase p))))
      (:ul :class "grid four plain lined"
        (dolist (p (projects-on "software"))
          (:li (:p :class "kind" (getf p :category))
               (:h3 (:a :href (or (getf p :page) (getf p :repository)) (getf p :name)))
               (:p (getf p :summary))))))
    (:raw (call-to-action))))

(defmacro defcase (id (title description) &key overview challenge approach solution outcome technology related extra)
  "A case study. Each section is a list of HTML forms."
  `(defpage ,(format nil "/work/~A" id) (,title ,description)
     (let ((p (project ,id)))
       (html
         (:raw (intro (string-downcase (getf p :category)) (getf p :name) (getf p :summary)
                       (concatenate 'string (tags p)
                                    (if (getf p :site)
                                        (html (:div :class "actions"
                                                (:a :class "btn primary" :href (getf p :site) (format nil "Visit the ~A website" (getf p :name)) (:raw (icon "external")))
                                                (:a :class "btn" :href (getf p :repository) "Source code" (:raw (icon "external")))))
                                        ""))))
         (when (getf p :image) (:div :class "wrap" (:div :class (format nil "frame ~A" (getf p :accent)) (:raw (project-image p :eager t)))))
         (:div :class "wrap study"
           (:section (:h2 "Overview") ,@overview)
           (:section (:h2 "The challenge") ,@challenge)
           (:section (:h2 "The approach") ,@approach)
           (:section (:h2 "What it does") ,@solution)
           (:section (:h2 "Where it stands") ,@outcome)
           (:section (:h2 "Technology") ,@technology)
           (:section (:h2 "Related services") ,@related
             (:div :class "actions"
               (when (getf p :site) (:a :class "btn primary" :href (getf p :site) (format nil "Visit the ~A website" (getf p :name)) (:raw (icon "external"))))
               (:a :class (if (getf p :site) "btn" "btn primary") :href "/contact" "Discuss something similar" (:raw (icon "arrow")))
               (when (getf p :repository) (:a :class "btn" :href (getf p :repository) "Source code" (:raw (icon "external")))))))
         ,@extra))))

(defcase "findfixprove" ("FindFixProve, inspection and repair management | Paren.Works"
                         "FindFixProve follows every electrical finding from inspection to repair and sign-off. In development by Paren.Works.")
  :overview ((:p "FindFixProve is our own product for electrical teams who inspect and repair at many sites. It starts with what the inspector found and follows it to sign-off."))
  :challenge ((:p "A finding often passes through a report, an email, a work order, a parts request and a second inspection, in five different places. When the client asks whether it was fixed, someone has to go looking."))
  :approach ((:p "One record for each finding. It gets a number, a photo, a risk code and a regulation reference, and it stays open until the repair has been checked."))
  :solution ((:raw (bullets '("Inspection reports with photos, reviewed by a second person" "Re-inspection that starts from the original findings" "Work orders, material requests and stock" "Electrical work permits and safety checklists" "A re-inspection schedule across every site" "PDF reports in one consistent design"))))
  :outcome ((:p "In development, and not yet on general sale. The picture shows invented sites and people.")
            (:p "It keeps maintenance records. It does not issue electrical certificates or condition reports, and it does not yet schedule recurring maintenance."))
  :technology ((:p "Common Lisp on a PostgreSQL database, with server-rendered pages that work on a phone. Features can be switched on or off for each customer."))
  :related ((:p (:a :href "/solutions#inspection" "Inspection and compliance") " and " (:a :href "/solutions#maintenance" "maintenance and asset management") ".")))

(defcase "sleevenotes" ("Sleevenotes, a music journal built with Fluxion and Kairos | Paren.Works"
                        "How a collection of Markdown reviews became an illustrated music journal with a catalogue readers can explore by year.")
  :overview ((:p "In " (:a :href "https://sleevenotes.cc/beyond-the-sleeve" "Beyond the Sleeve") ", Glenn Thompson recalls reading the credits and essays on a record sleeve before the needle touched the vinyl. That ritual shaped the design of Sleevenotes."))
  :challenge ((:p "A new review belongs on the front page. A reader returning to an older record may want to know what else Glenn was listening to at the time. Keeping a separate list for every year would give the writer another job with each review."))
  :approach ((:p "We kept the existing Markdown files and article addresses. Each album gets an original Sleevenotes illustration. On a wide screen the sleeve stays beside the text as you read. On a phone it sits above the review."))
  :solution ((:p "Open the " (:a :href "https://sleevenotes.cc/albums/2024" "catalogue through 2024") " and look for Kim Deal. Then switch to " (:a :href "https://sleevenotes.cc/albums/2025" "2025") ". The earlier reviews are still there, joined by bdrmm's microtonic.")
             (:p "The dates refer to when Glenn reviewed each record, not when the album came out. The catalogue shows which reviews were available by then, not earlier drafts of the writing."))
  :outcome ((:p "The site went live with 26 existing pages and 11 illustrated album reviews. The newest review leads the homepage automatically. Readers can browse the " (:a :href "https://sleevenotes.cc/albums" "full collection") " and read every article without JavaScript."))
  :technology ((:p (:a :href "/work/fluxion" "Fluxion") " routes requests and serves complete HTML pages. At startup, the Common Lisp application reads the album index and adds each review to an in-memory " (:a :href "/work/kairos" "Kairos") " database in publication order. Each year link queries the catalogue as of that year's final review.")
               (:p "The Markdown files remain the source of the articles. The writer can rebuild the catalogue from those files without running a separate database service."))
  :related ((:p "We offer " (:a :href "/consultancy#lisp" "Common Lisp consultancy") " and " (:a :href "/solutions#applications" "bespoke application development") " for teams working with existing collections of content.")))

(defcase "cloak" ("CLoak, a persistent IRC bouncer | Paren.Works"
                   "How CLoak keeps an IRC conversation going across devices, with a live Fluxion operations console and optional Kairos storage.")
  :overview ((:p "An IRC bouncer connects to the network on your behalf. You can shut down your computer without leaving your channels."))
  :challenge ((:p "A phone and a laptop can be hours apart in the same conversation. Replaying the entire backlog on both makes it hard to find what is new."))
  :approach ((:p "CLoak keeps a separate playback position for each client. Administrators can check which devices and networks are connected in a private, live console."))
  :solution ((:p "In the " (:a :href "https://bouncer.paren.works/#demo" "playback demo") ", disconnect a simulated client, queue messages and reconnect. Only the client goes offline. The demo uses invented messages."))
  :outcome ((:p "We run CLoak ourselves. It works with IRC clients including " (:a :href "/projects/clatter" "clatter.el for Emacs") "."))
  :technology ((:p "The bouncer is written in Common Lisp. " (:a :href "/work/fluxion" "Fluxion") " powers the console. An optional, separate " (:a :href "/work/kairos" "Kairos") " worker stores encrypted snapshots of recent messages, client positions and operational events. The MIT licence covers the bouncer; the worker uses AGPL-3.0-or-later."))
  :related ((:p (:a :href "/consultancy" "Technical consultancy") " for self-hosted services and live monitoring.")))

(defcase "fluxion" ("Fluxion, live web interfaces in Common Lisp | Paren.Works"
                    "Fluxion is an open-source web framework for live, server-rendered interfaces in Common Lisp.")
  :overview ((:p "Fluxion is our open-source framework for web applications whose screens update as the data changes. This site runs on it."))
  :challenge ((:p "Live interfaces usually mean two programs: one on the server and a second, in JavaScript, in the browser. Both have to be written, tested and kept in step."))
  :approach ((:p "Keep the state and the logic on the server. When something changes, send the browser only the piece of the page that is different."))
  :solution ((:raw (bullets '("Components written as ordinary Lisp classes" "Reactive values that update whatever depends on them" "Page updates that keep the cursor and scroll position" "Sessions, routing, validation and protection against forged requests" "Database layers for PostgreSQL, SQLite and Kairos"))))
  :outcome ((:p "A 1.0 release candidate under the MIT licence. It runs this site, the Fluxion and Kairos sites, and the administration pages of our CLoak IRC bouncer.")
            (:p (:a :href "/demo" "The live demonstration") " on this site is a Fluxion component. See how " (:a :href "/work/sleevenotes" "Sleevenotes") " uses the same framework to serve a music journal."))
  :technology ((:p "Common Lisp, with a small browser runtime generated from Parenscript. Updates travel over Server-Sent Events."))
  :related ((:p (:a :href "/consultancy#lisp" "Common Lisp consultancy") " and " (:a :href "/solutions#applications" "bespoke business applications") ".")))

(defcase "kairos" ("Kairos, see your data as it was | Paren.Works"
                   "Kairos is an open-source immutable database for Common Lisp that can be queried as of any earlier moment.")
  :overview ((:p "Kairos is our open-source database that keeps its history. Nothing is overwritten, so you can ask what was true at any recorded moment."))
  :challenge ((:p "Most business systems store only the present. When a value changes, the old one is gone, and the audit trail is whatever somebody remembered to log."))
  :approach ((:p "Record every change as a new fact. The current state is the latest view, and every earlier view stays available to the same queries."))
  :solution ((:raw (bullets '("Queries against any past transaction, or the full history" "Comparison of two moments to see what changed" "Datalog queries with rules and recursion" "Encryption at rest, and TLS with roles for remote access" "Export to DuckDB for reporting tools"))))
  :outcome ((:p "Experimental, under the AGPL. We use it here for the project register, the live demonstration and enquiries sent through this site. We do not yet recommend it as the only store for critical records.")
            (:p "The " (:a :href "/work/sleevenotes" "Sleevenotes case study") " shows how to reconstruct a music catalogue by review date from Markdown files."))
  :technology ((:p "Common Lisp throughout, including storage, indexes and the query engine."))
  :related ((:p (:a :href "/consultancy#lisp" "Common Lisp consultancy") " and " (:a :href "/solutions#inspection" "systems that need a full audit history") ".")))

(defcase "clabber" ("CLabber, an XMPP client for the terminal | Paren.Works"
                    "CLabber is a terminal messaging client in Common Lisp with its own XMPP implementation and OMEMO encryption.")
  :overview ((:p "CLabber is a messaging client that runs in the terminal, driven by the keyboard."))
  :challenge ((:p "XMPP is an open messaging standard with years of extensions. A usable client has to handle encryption, history, group rooms and several devices, and stay quick."))
  :approach ((:p "Write the protocol ourselves rather than wrap a library, and draw the interface with plain terminal codes, so there is little to install."))
  :solution ((:raw (bullets '("End-to-end encryption with OMEMO" "Message history, corrections and typing notices" "Group rooms with a participant list" "File sharing over XMPP" "Themes, mouse selection and clickable links"))))
  :outcome ((:p "The source is public. There has been no formal release yet."))
  :technology ((:p "Common Lisp, with our own terminal library, charmed."))
  :related ((:p (:a :href "/consultancy#lisp" "Common Lisp consultancy") ".")))

;;; ------------------------------------------------------------ about

(defparameter *philosophy*
  '(("simplicity" "Build only what is needed to solve the problem.")
    ("reliability" "Design systems that can be maintained and supported.")
    ("transparency" "Be clear about scope, costs and limitations.")
    ("ownership" "Give customers clarity over their software and data.")
    ("openness" "Contribute to open-source software, and support it.")))

(defpage "/about" ("About | Paren.Works"
                   "ParenWorks Systems is an independent software and technology consultancy founded by Glenn Thompson.")
  (html
    (:raw (intro "about" "Independent engineering. <em>Practical experience.</em>"
                 "ParenWorks Systems is an independent software development and technology consultancy founded by Glenn Thompson."))
    (:section :class "wrap section first split" :id "founder"
      (:div (:h2 "The founder"))
      (:div
        (:p "Glenn's background spans electrical engineering, international programme management, quality assurance, regulatory compliance and software development.")
        (:p "Managing complex programmes across several countries, he has seen first-hand how hard it is to coordinate people, keep accurate records, manage compliance and get reliable information to decision-makers.")
        (:p "ParenWorks brings that experience together with a passion for software engineering and open source. The result is a practical approach to software, grounded in the people, processes and responsibilities it supports.")))
    (:section :class "band" :id "philosophy"
      (:div :class "wrap"
        (:h2 "How we think about engineering")
        (:dl :class "values"
          (loop for (word text) in *philosophy* do (:div (:dt (:b "(") word (:b ")")) (:dd text))))))
    (:section :class "wrap section split" :id "technology"
      (:div (:raw (label-html "technology")) (:h2 "Why Common Lisp?"))
      (:div
        (:p "Common Lisp lets us change and inspect a program while it runs. We can show you a working screen early, adjust it as we talk, and trace a fault in the live system rather than guess at it.")
        (:p "The language can be extended to use the terms of your business, which keeps the code short and close to the way you describe the work. It has had a published standard since 1994, so code written years ago still runs.")
        (:p "It is a less common choice, and we say so. Where another technology fits better, or your team already has one, we will recommend that instead. Alongside it we use PostgreSQL, SQLite, Linux, Python and ordinary web standards.")
        (:p "We also build the tools we use: " (:a :href "https://fluxion.paren.works/" "Fluxion") " for web interfaces, " (:a :href "https://kairos.paren.works/" "Kairos") " for data with a history, and "
            (:a :href "/projects/sextant" "Sextant") " for writing and debugging the code.")))
    (:section :class "wrap section split" :id "handover"
      (:div (:h2 "Built to be handed over"))
      (:div (:p "Commissioning software from a small company is a matter of trust. This is how we protect you.")
            (:dl :class "case"
              (:dt "Documentation") (:dd "You receive instructions for the people who use the system and for whoever has to run it.")
              (:dt "Testing") (:dd "We write automated checks for the parts that matter and run them before each release.")
              (:dt "Handover") (:dd "Source code, data and deployment steps are handed over on the terms in your contract, so another developer could take over.")
              (:dt "Maintenance") (:dd "We agree what support covers, how long it lasts and how to reach us."))))
    (:raw (call-to-action "Let's talk about your project."))))

;;; ------------------------------------------------------------ legal

(defpage "/privacy" ("Privacy policy | Paren.Works" "How PAREN.WORKS LTD handles personal information sent through this website.")
  (html
    (:raw (intro "legal" "Privacy policy" "What we collect through this website, why, and what you can ask us to do with it."))
    (:div :class "wrap prose"
      (:h2 "Who we are")
      (:p "PAREN.WORKS LTD, trading as ParenWorks Systems, is responsible for your information. We are registered in England and Wales, number 17251713, at 2nd Floor College House, 17 King Edwards Road, Ruislip, London, HA4 7AE. Write to " (:a :href (format nil "mailto:~A" *email*) *email*) " about anything on this page.")
      (:h2 "When you send an enquiry")
      (:p "We store what you enter in the form: your name, email address, enquiry and, if you give them, your organisation, timescale and budget. We use it to answer you and to discuss possible work. The legal basis is our legitimate interest in answering people who contact us, or steps you ask us to take before a contract.")
      (:p "A copy is sent to our mailbox. We delete enquiries from the website after 12 months. Emails, and records of any work we do together, are kept for as long as we need them for that work and for our legal and tax duties.")
      (:h2 "When you visit")
      (:p "We use no analytics, advertising or tracking. The site loads nothing from other companies.")
      (:p "Your address on the network (IP address) is held in memory for up to an hour if you send the form, to limit spam. Our hosting equipment may also keep short technical logs for security.")
      (:h2 "Cookies")
      (:p "Pages set no cookies, with one exception. If you open " (:a :href "/demo" "the live demonstration") ", it sets a cookie so the board remembers your changes. It holds a random number and stops working after 30 minutes without use. If you switch between light and dark, your browser stores that choice on your own device.")
      (:h2 "Who else handles it")
      (:p "The website runs on a server in Finland, provided by Hetzner. Our email is provided by Namecheap. They handle information only to provide those services to us. We do not sell or share it for marketing. Email may be handled outside the United Kingdom.")
      (:h2 "Your rights")
      (:p "You can ask for a copy of your information, or ask us to correct, delete or stop using it. Email us and we will reply within one month. If you are unhappy with our answer, you can complain to the " (:a :href "https://ico.org.uk/make-a-complaint/" "Information Commissioner's Office") ".")
      (:p :class "dated" "Last updated 24 December 2026."))))

(defpage "/terms" ("Terms of use | Paren.Works" "Terms for using the Paren.Works website, and company information for PAREN.WORKS LTD.")
  (html
    (:raw (intro "legal" "Terms of use" "The terms for using this website, and the company's registered details."))
    (:div :class "wrap prose"
      (:h2 "Company information")
      (:dl :class "case"
        (:dt "Registered name") (:dd "PAREN.WORKS LTD") (:dt "Trading name") (:dd "ParenWorks Systems")
        (:dt "Company number") (:dd "17251713, registered in England and Wales")
        (:dt "Registered office") (:dd "2nd Floor College House, 17 King Edwards Road, Ruislip, London, HA4 7AE, United Kingdom")
        (:dt "Email") (:dd (:a :href (format nil "mailto:~A" *email*) *email*)))
      (:h2 "Using this website")
      (:p "You may read, link to and print these pages. Please do not copy them for commercial use, disrupt the site or try to gain access to parts of it that are not public.")
      (:h2 "What the pages say")
      (:p "We take care to keep the information accurate, but it is general and may change. It is not a quotation or an offer. Work starts only under a written agreement, and that agreement sets its price, scope and ownership.")
      (:h2 "Demonstrations")
      (:p "Demonstrations use invented data and are provided as they are. Anything you enter may be deleted at any time. Do not enter personal or confidential information.")
      (:h2 "Open-source software")
      (:p "Each open-source project has its own licence, which applies to that project instead of these terms.")
      (:h2 "Links and liability")
      (:p "We are not responsible for other websites we link to. Nothing here limits liability that cannot be limited by law.")
      (:p "The law of England and Wales applies to these terms.")
      (:p :class "dated" "Last updated 24 December 2026."))))

;;; ------------------------------------------------------------ contact

(defparameter *questions*
  '(("How much does a bespoke application cost?" "It depends on the scope. After a first conversation we give you a written estimate, and a fixed price where the requirements are clear enough. You can start with one part and add to it.")
    ("How long does a typical project take?" "That depends on scope too. We work in short stages and show you something working early, so you can judge progress rather than wait for the end.")
    ("Can you integrate with our existing software?" "Usually, yes. If your system has an API, a database we can reach or files it can export, we can normally connect to it. We check this before giving you a price.")
    ("Can it be hosted on our own infrastructure?" "Yes. Our applications run on ordinary Linux servers, yours or ours.")
    ("Who owns the finished application and its source code?" "Your contract says so before work starts, including any open-source parts and their licences. Your data is always yours.")
    ("Do you provide ongoing maintenance and support?" "Yes, under an agreement that sets out what is covered.")
    ("Can you work alongside our development team?" "Yes. We can take on a defined part of the work, or join your team for a period.")
    ("Do you accept international and remote contracts?" "Yes. We work in English, mostly remotely, with clients in the United Kingdom, the Middle East and elsewhere.")
    ("What technologies do you use?" "Mainly Common Lisp, PostgreSQL, SQLite and Linux, with Python and standard web technologies. We will work with your existing stack where that makes more sense.")))

(defun field-html (name label control &key error hint required)
  "A labelled form field. CONTROL is a function of the attributes it must carry."
  (html
    (:div :class (if error "field bad" "field")
      (:label :for name label (unless required (:span "Optional")))
      (when hint (:p :class "hint" :id (format nil "~A-hint" name) hint))
      (when error (:p :class "problem" :id (format nil "~A-error" name) error))
      (:raw (funcall control (list :id name :name name
                                   :required required
                                   :aria-invalid (when error "true")
                                   :aria-describedby (let ((ids (append (when hint (list (format nil "~A-hint" name)))
                                                                        (when error (list (format nil "~A-error" name))))))
                                                       (when ids (format nil "~{~A~^ ~}" ids)))))))))

(defun contact-html (&optional values errors problem)
  "The contact page body, with VALUES filled in and ERRORS beside their fields."
  (flet ((val (name) (cdr (assoc name values :test #'string=)))
         (err (name) (cdr (assoc name errors :test #'string=))))
    (flet ((input (name label &rest args &key (type "text") autocomplete required hint maxlength)
             (declare (ignore args))
             (field-html name label (lambda (attrs) (html (:input :attrs attrs :type type :value (or (val name) "") :autocomplete autocomplete :maxlength maxlength)))
                         :error (err name) :required required :hint hint))
           (choice (name label options required)
             (field-html name label
                         (lambda (attrs)
                           (html (:select :attrs attrs
                                   (:option :value "" (if required "Choose one" "No preference"))
                                   (dolist (o options) (:option :value o :selected (equal o (val name)) o)))))
                         :error (err name) :required required)))
      (html
        (:raw (intro "contact" "Let's discuss <em>your requirements.</em>"
                     "Tell us about your organisation, the problem you are trying to solve and what you would like to achieve. You do not need a finished specification."))
        (:div :class "wrap contact-grid"
          (:form :method "post" :action "/contact" :class "enquiry" :novalidate t
            (when (or errors problem)
              (:div :class "summary" :role "alert" :tabindex "-1" :id "problems"
                (:h2 "Your enquiry has not been sent yet")
                (when problem (:p problem))
                (when errors
                  (:ul (dolist (e (remove-if-not #'cdr (mapcar (lambda (f) (assoc f errors :test #'string=)) '("name" "organisation" "email" "type" "message" "timescale" "budget"))))
                         (:li (:a :href (format nil "#~A" (car e)) (cdr e))))))))
            (:input :type "hidden" :name "token" :value (form-token))
            (:div :class "trap" :aria-hidden "true" (:label :for "website" "Leave this empty") (:input :id "website" :name "website" :tabindex "-1" :autocomplete "off"))
            (:div :class "pair"
              (:raw (input "name" "Name" :autocomplete "name" :required t :maxlength "120"))
              (:raw (input "organisation" "Organisation" :autocomplete "organization" :maxlength "160")))
            (:div :class "pair"
              (:raw (input "email" "Email address" :type "email" :autocomplete "email" :required t :maxlength "254"))
              (:raw (choice "type" "Enquiry type" *enquiry-types* t)))
            (:raw (field-html "message" "Project description"
                              (lambda (attrs) (html (:textarea :attrs attrs :rows "7" :maxlength "5000" (or (val "message") ""))))
                              :error (err "message") :required t :hint "What happens now, and what should be better?"))
            (:div :class "pair"
              (:raw (choice "timescale" "Preferred timescale" *timescales* nil))
              (:raw (choice "budget" "Indicative budget" *budgets* nil)))
            (:button :type "submit" :class "btn primary" "Send enquiry" (:raw (icon "arrow")))
            (:p :class "hint" "We use these details to answer you. See the " (:a :href "/privacy" "privacy policy") "."))
          (:aside
            (:h2 "Prefer email?")
            (:p (:a :class "big" :href (format nil "mailto:~A" *email*) *email*))
            (:p "We usually reply within 24 hours.")
            (:h2 "Developers")
            (:p "Issues and patches: " (:a :href "https://github.com/parenworks" "github.com/parenworks"))
            (:p "Chat: " (:a :href *webchat* "#paren.works on Libera.Chat"))))
        (:section :class "wrap section split" :id "questions"
          (:div (:h2 "Common questions"))
          (:div :class "questions"
            (loop for (question answer) in *questions* do (:details (:summary question) (:p answer)))))))))

(defun sent-html (reference)
  (html
    (:raw (intro "contact" "Thank you. <em>We have your enquiry.</em>" "We usually reply within 24 hours, to the email address you gave."
                 (html (:p "Your reference is " (:strong reference) ".")
                       (:div :class "actions" (:a :class "btn" :href "/work" "See our work") (:a :class "btn" :href "/" "Back to the home page")))))))
