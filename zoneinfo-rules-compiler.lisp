;;;; Compile parsed IANA Rule, Zone and Link records into an indexed resource.

(defpackage #:zoneinfo-rules-compiler
  (:use #:cl)
  (:export #:write-zone-rules))
(in-package #:zoneinfo-rules-compiler)

(defun epoch-day (year month day)
  (let ((y (if (< month 3) (1- year) year)))
    (+ (* 365 y) (floor y 4) (- (floor y 100)) (floor y 400)
       (floor (+ (* 153 (mod (- month 3) 12)) 2) 5) day -719469)))

(defun month-length (year month)
  (- (if (= month 12) (epoch-day (1+ year) 1 1) (epoch-day year (1+ month) 1))
     (epoch-day year month 1)))

(defun weekday (symbol)
  (1+ (position (symbol-name symbol)
                '("MONDAY" "TUESDAY" "WEDNESDAY" "THURSDAY" "FRIDAY" "SATURDAY" "SUNDAY")
                :test #'string=)))

(defun day-spec (day)
  (if (integerp day) (values day 0)
      (let ((week (weekday (second day))))
        (cond ((eq (first day) 'last) (values -1 week))
              ((eq (first day) '>=) (values (third day) week))
              ;; Represent the previous weekday using the start of its seven-day interval.
              ((eq (first day) '<=) (values (- (third day) 6) week))
              (t (error "Unrecognized tzdb day ~S" day))))))

(defun event-day (year month day)
  (if (integerp day) (epoch-day year month day)
      (let* ((back (member (first day) '(last <=)))
             (anchor (if (eq (first day) 'last) (month-length year month) (third day)))
             (epoch (epoch-day year month anchor))
             (delta (- (weekday (second day)) (1+ (mod (+ epoch 3) 7)))))
        (+ epoch (if back (- (mod (- delta) 7)) (mod delta 7))))))

(defun clock-seconds (time)
  (destructuring-bind (&optional (h 0) (m 0) (s 0)) (cdr time)
    (+ (* 3600 h) (* 60 m) s)))

(defun clock-basis (time)
  (cond ((null time) :wall)
        ((string= (car time) "UNIVERSAL-TIME") :utc)
        ((string= (car time) "STANDARD-TIME") :standard)
        (t :wall)))

(defun epoch-second (civil basis standard saving)
  (- civil (ecase basis (:utc 0) (:standard standard) (:wall (+ standard saving)))))

(defun until-epoch (until standard saving)
  (when until
    (destructuring-bind (year &optional (month 1) (day 1) time) until
      (epoch-second (+ (* 86400 (event-day year month day)) (clock-seconds time))
                    (clock-basis time) standard saving))))

(defun rule-end (rule)
  (let ((end (fourth rule)))
    (cond ((integerp end) end) ((string= end "ONLY") (third rule)) (t nil))))

(defun events (rules end-year)
  (stable-sort
   (loop :for rule :in rules
         :append (destructuring-bind (name id from to month on time save letters) rule
                   (declare (ignore name id to letters))
                   (loop :for year :from from :to (min end-year (or (rule-end rule) end-year))
                         :collect (list (+ (* (event-day year month on) 86400) (clock-seconds time))
                                        (clock-basis time) (clock-seconds save) rule year))))
   #'< :key #'first))

(defun put-transition (epochs offsets when after)
  (cond ((null offsets) (values epochs (list after)))
        ((= after (first offsets)) (values epochs offsets))
        ((and epochs (= when (first epochs)))
         (if (= after (second offsets)) (values (rest epochs) (rest offsets))
             (values epochs (cons after (rest offsets)))))
        (t (values (cons when epochs) (cons after offsets)))))

(defun compile-eras (eras rule-table)
  (let ((standard-epochs nil) (standard-offsets nil)
        (wall-epochs nil) (wall-offsets nil) (recurring nil)
        (start nil) (start-year nil))
    (dolist (era eras)
      (destructuring-bind (raw-offset rule-set format until) era
        (declare (ignore format))
        (let* ((standard (clock-seconds raw-offset))
               (named (stringp rule-set))
               (rules (and named (or (gethash rule-set rule-table)
                                     (error "Unknown tzdb rule ~A" rule-set))))
               (future (remove-if #'rule-end rules))
               (last-year (or (first until)
                              (+ 2 (loop :for rule :in rules :maximize
                                         (or (rule-end rule) (third rule)) :into last
                                         :finally (return (max (or start-year 0) (or last 0)))))))
               (events (events rules last-year))
               (saving (if named 0 (clock-seconds rule-set)))
               (previous-standard (first standard-offsets))
               (previous-wall (first wall-offsets))
               ;; Java models negative saving as a change of standard offset.
               (minimum (if named
                            (loop :with low := 0 :for rule :in rules
                                  :when (and (or (null until) (<= (third rule) (first until)))
                                             (or (null start-year) (null (rule-end rule))
                                                 (>= (rule-end rule) start-year)))
                                    :do (setf low (min low (clock-seconds (eighth rule))))
                                  :finally (return low))
                            (min 0 saving))))
          (multiple-value-setq (standard-epochs standard-offsets)
            (put-transition standard-epochs standard-offsets start (+ standard minimum)))
          (loop :while (and events start)
                :for (civil basis next) := (first events)
                :while (<= (epoch-second civil basis previous-standard (- previous-wall previous-standard)) start)
                :do (setf saving next) (pop events))
          (multiple-value-setq (wall-epochs wall-offsets)
            (put-transition wall-epochs wall-offsets start (+ standard saving)))
          (dolist (event events)
            (destructuring-bind (civil basis next rule year) event
              (let ((instant (epoch-second civil basis (+ standard minimum) (- saving minimum)))
                    (end (until-epoch until (+ standard minimum) (- saving minimum))))
                (when (and end (>= instant end)) (return))
                (when (and (null until) (= year last-year) (member rule future))
                  (multiple-value-bind (dom weekday) (day-spec (sixth rule))
                    (push (list (fifth rule) dom weekday (clock-seconds (seventh rule)) basis
                                (+ standard minimum) (+ standard saving) (+ standard next)) recurring)))
                (multiple-value-setq (wall-epochs wall-offsets)
                  (put-transition wall-epochs wall-offsets instant (+ standard next)))
                (setf saving next))))
          (setf start (until-epoch until (+ standard minimum) (- saving minimum)) start-year (first until)))))
    (list (coerce (nreverse standard-epochs) 'vector) (coerce (nreverse standard-offsets) 'vector)
          (coerce (nreverse wall-epochs) 'vector) (coerce (nreverse wall-offsets) 'vector)
          (nreverse recurring))))

(defun write-zone-rules (dist-directory version)
  "Compile geographic sources and backward aliases. Write one Lisp record per shared rule."
  (let ((rules (make-hash-table :test #'equal)) (zones (make-hash-table :test #'equal))
        (links (make-hash-table :test #'equal)) (groups (make-hash-table :test #'equalp))
        (lookup (make-hash-table :test #'equal))
        (*read-eval* nil) (*package* (find-package :zoneinfo-parser))
        (*print-pretty* nil) (*print-base* 10) (*print-radix* nil)
        (*print-level* nil) (*print-length* nil) (*print-circle* nil))
    (dolist (file '("africa" "antarctica" "asia" "australasia" "europe" "northamerica"
                    "southamerica" "etcetera" "factory" "backward"))
      (with-open-file (in (merge-pathnames (make-pathname :name file :type "lisp") dist-directory))
        (dolist (row (read in))
          (cond ((string= (first row) "RULE") (push row (gethash (second row) rules)))
                ((string= (first row) "ZONE") (setf (gethash (second row) zones) (third row)))
                ((string= (first row) "LINK") (setf (gethash (third row) links) (second row)))))))
    (maphash (lambda (k v) (setf (gethash k rules) (nreverse v))) rules)
    (maphash (lambda (id eras)
               (let ((rule (compile-eras eras rules)))
                 (setf (gethash id lookup) rule)
                 (push id (gethash rule groups))))
             zones)
    (maphash (lambda (id target)
               (let ((visited (list id)))
                 (loop :while (gethash target links)
                       :do (when (member target visited :test #'equal) (error "Cyclic link ~A" id))
                           (push target visited) (setf target (gethash target links)))
                 (push id (gethash (or (gethash target lookup) (error "Unknown zone ~A" target)) groups))))
             links)
    (let ((records (loop :for rule :being :the :hash-keys :of groups :using (:hash-value ids)
                         :collect (list (sort ids #'string<) rule))))
      (with-open-file (out (merge-pathnames "zone-rules.sexp" dist-directory)
                           :direction :output :if-exists :supersede)
        (write (list version :backward) :stream out) (terpri out)
        (dolist (record (sort records #'string< :key #'caar))
          (write-line (write-to-string record) out))))))
