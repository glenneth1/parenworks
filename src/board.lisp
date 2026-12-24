;;;; board.lisp - The live demonstration: a small operations board.
;;;;
;;;; Every visitor who opens /demo gets a Fluxion component with its own Kairos
;;;; database in memory. The front page shows the same board as plain HTML.

(in-package #:paren.site)

(defparameter *stages* '("Open" "In progress" "Awaiting check" "Closed"))
(defparameter *next-step* '(("Open" . "Start work") ("In progress" . "Send for check") ("Awaiting check" . "Close")))

(defparameter *jobs*
  '(("1042" "Emergency lighting failed, stair B" "Harbour House" "High" "due today")
    ("1043" "Replace distribution board cover" "Mill Lane Depot" "High" "due today")
    ("1044" "Quarterly boiler service" "Harbour House" "Medium" "due Friday")
    ("1045" "Re-inspect repaired earth bond" "Mill Lane Depot" "Medium" "due Friday")
    ("1046" "Roller door sensor fault" "Unit 7" "Low" "due next week"))
  "Fictional work orders as (NUMBER TITLE SITE PRIORITY DUE).")

(defparameter *morning*
  '((2 "In progress") (4 "In progress") (4 "Awaiting check") (3 "In progress"))
  "What has already happened, as (JOB STAGE), one transaction each.")

(defun move-job (job stage)
  (kairos:transact (facts job :job/stage stage)))

(defun begin-board ()
  (kairos:connect :memory :cache-capacity 32
                          :schema (kairos:defschema (:job/stage :db.type/string :db.card/one)))
  (kairos:transact (loop for job from 1 to (length *jobs*) append (facts job :job/stage "Open")))
  (loop for (job stage) in *morning* do (move-job job stage)))

(defun stages-at (tx)
  "The stage of each job as it stood at transaction TX."
  (let ((rows (kairos:q :select (?job ?stage) :where ((?job :job/stage ?stage)) :in (:as-of tx))))
    (loop for job from 1 to (length *jobs*)
          collect (value (find job rows :key (lambda (row) (value row '?job))) '?stage))))

(defun change-at (tx)
  "What transaction TX did, in words."
  (if (= tx 1)
      "Day begins"
      (let ((job (mismatch (stages-at tx) (stages-at (1- tx)) :test #'equal)))
        (format nil "~A: ~A" (first (nth job *jobs*)) (nth job (stages-at tx))))))

(defun board-html (tx head live)
  "The board as at transaction TX. LIVE adds the controls."
  (let ((stages (stages-at tx)) (now (= tx head)))
    (spinneret:with-html-string
      (:div :id "board" :class (if live "board running" "board")
        (:div :class "board-top"
          (:h2 (:raw (icon "board")) "Today's work")
          (:span :class "live" (:i) (if live "Live demonstration" "Demonstration"))
          (:div :class "board-tools"
            (if live
                (:button :class "btn small" :data-on-click "/action/board/step" :data-param-op "reset" "Start again")
                (:a :class "btn small" :href "/demo" "Try it live" (:raw (icon "arrow"))))))
        (:dl :class "stats"
          (dolist (stage *stages*)
            (:div (:dt stage) (:dd (count stage stages :test #'string=)))))
        (:div :class "scroll" :role "region" :aria-label "Work orders" :tabindex "0"
          (:table
            (:thead (:tr (:th :scope "col" "Work order") (:th :scope "col" "Site") (:th :scope "col" "Priority")
                         (:th :scope "col" "Status") (when live (:th :scope "col" (:span :class "sr" "Next step")))))
            (:tbody
              (loop for (number title site priority due) in *jobs*
                    for stage in stages
                    for job from 1
                    for step = (cdr (assoc stage *next-step* :test #'string=))
                    do (:tr (:td (:strong title) (:small number ", " due))
                            (:td site)
                            (:td (:span :class (format nil "level ~(~A~)" priority) priority))
                            (:td (:span :class (format nil "stage s~D" (position stage *stages* :test #'string=)) stage))
                            (when live
                              (:td (when (and now step)
                                     (:button :class "btn small" :data-on-click "/action/board/step"
                                              :data-param-job job :data-param-head head
                                              :aria-label (format nil "~A: ~A" step title) step)))))))))
        (:div :class "history"
          (:p :role "status"
              (if now (:strong "Now.") (:strong "Looking back."))
              " " (change-at tx) ". "
              (if live "Choose a point to see the board as it stood then." "Every change is kept, so you can look back at any point."))
          (:div :class "points" :role "group" :aria-label "Earlier states of the board"
            (loop for n from 1 to head
                  do (if live
                         (:button :data-on-click "/action/board/step" :data-param-tx n
                                  :class (if (<= n tx) "past" "later") :aria-pressed (if (= n tx) "true" "false")
                                  :aria-label (change-at n) (:i))
                         (:span :class (if (= n tx) "past here" "past") (:i))))))))))

(defclass board (fx:component)
  ((database :reader database :initform (open-board-database))
   (shown :accessor shown :initform nil :documentation "Transaction on show, or NIL for the latest."))
  (:default-initargs :id "board"))

(defun open-board-database ()
  ;; BEGIN-BOARD connects with its own schema, replacing this first connection.
  (let ((database (open-database :memory (kairos:defschema (:job/stage :db.type/string :db.card/one)))))
    (with-database (database) (begin-board))
    database))

(defmethod fx:component-unmounted ((self board) session)
  (declare (ignore session))
  (funcall (database self) nil))

(defmethod fx:render ((self board))
  (with-database ((database self))
    (let ((head (kairos:db-basis)))
      (board-html (or (shown self) head) head t))))

(fx:defaction board :step (self params)
  (with-database ((database self))
    (let* ((head (kairos:db-basis))
           (tx (fx:action-field params "tx" :type :integer :min 1 :max head))
           (job (fx:action-field params "job" :type :integer :min 1 :max (length *jobs*))))
      (cond
        (tx (setf (shown self) (unless (= tx head) tx)))
        ((equal "reset" (fx:action-field params "op")) (begin-board) (setf (shown self) nil))
        ;; HEAD guards against a second click on a stale row.
        ((and job (null (shown self)) (eql head (fx:action-field params "head" :type :integer)))
         (let ((next (second (member (nth (1- job) (stages-at head)) *stages* :test #'string=))))
           (when next (move-job job next)))))))
  nil)

(defun sample-board ()
  "The board for the front page, with no controls and no session."
  (let ((database (open-board-database)))
    (unwind-protect (with-database (database)
                      (let ((head (kairos:db-basis))) (board-html head head nil)))
      (funcall database nil))))
