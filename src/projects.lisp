;;;; projects.lisp - The project register: content/projects.lisp in a Kairos database.

(in-package #:paren.site)

(defvar *projects* nil "Database holding the project register.")

(defparameter *project-fields*
  '((:name . :project/name) (:kind . :project/kind) (:category . :project/category)
    (:status . :project/status) (:licence . :project/licence) (:accent . :project/accent)
    (:summary . :project/summary) (:commercial . :project/commercial) (:repository . :project/repository)
    (:documentation . :project/documentation) (:site . :project/site) (:page . :project/page)
    (:image . :project/image) (:alt . :project/alt)))

(defun load-projects ()
  (let ((entries (with-open-file (in "content/projects.lisp") (let ((*read-eval* nil)) (read in)))))
    (setf *projects*
          (open-database :memory
                         (kairos:defschema
                           (:project/id :db.type/string :db.card/one :unique :identity)
                           (:project/order :db.type/integer :db.card/one)
                           (:project/name :db.type/string :db.card/one)
                           (:project/kind :db.type/string :db.card/one)
                           (:project/category :db.type/string :db.card/one)
                           (:project/status :db.type/string :db.card/one)
                           (:project/licence :db.type/string :db.card/one)
                           (:project/accent :db.type/string :db.card/one)
                           (:project/summary :db.type/string :db.card/one)
                           (:project/commercial :db.type/string :db.card/one)
                           (:project/repository :db.type/string :db.card/one)
                           (:project/documentation :db.type/string :db.card/one)
                           (:project/site :db.type/string :db.card/one)
                           (:project/page :db.type/string :db.card/one)
                           (:project/image :db.type/string :db.card/one)
                           (:project/alt :db.type/string :db.card/one)
                           (:project/shown-on :db.type/string :db.card/many))))
    (with-database (*projects*)
      (loop for entry in entries
            for entity from 1
            do (kairos:transact
                (append (facts entity :project/id (getf entry :id) :project/order entity)
                        (loop for (key . attribute) in *project-fields*
                              append (facts entity attribute (getf entry key)))
                        (loop for place in (getf entry :shown-on)
                              append (facts entity :project/shown-on place))))))))

(defun project (id)
  "The project called ID as a plist with the keys used in content/projects.lisp."
  (with-database (*projects*)
    ;; Kairos takes query patterns literally, so match the ID here.
    (let* ((row (find id (kairos:q :select (?p ?id) :where ((?p :project/id ?id)))
                      :key (lambda (row) (value row '?id)) :test #'string=))
           (found (kairos:entity (value row '?p))))
      (list* :id id (loop for (key . attribute) in *project-fields*
                          append (list key (getf found attribute)))))))

(defun projects-on (place)
  "Projects listed for PLACE, in the order of the content file."
  (let ((rows (with-database (*projects*)
                (kairos:q :select (?order ?id ?place)
                          :where ((?p :project/shown-on ?place)
                                  (?p :project/id ?id)
                                  (?p :project/order ?order))))))
    (mapcar (lambda (row) (project (value row '?id)))
            (sort (remove place rows :key (lambda (row) (value row '?place)) :test-not #'string=)
                  #'< :key (lambda (row) (value row '?order))))))
