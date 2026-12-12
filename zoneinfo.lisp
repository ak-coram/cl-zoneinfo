;;;; zoneinfo.lisp

(defpackage #:zoneinfo
  (:use #:cl)
  (:export *tz-release*
           *info*
           get-info
           read-zone-rules-bundle bundle-version bundle-profile
           bundle-zone-ids bundle-rule

           ;; Symbols for types of time of day
           universal-time
           local-time
           standard-time
           daylight-saving-time

           ;; Symbols for weekdays
           monday
           tuesday
           wednesday
           thursday
           friday
           saturday
           sunday

           ;; Misc symbols for zones & rules
           zone
           rule
           only
           min
           max
           last
           >=
           <=))

(in-package #:zoneinfo)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((system (asdf:find-system 'zoneinfo t))
         (release-path (asdf:system-relative-pathname system "TZ_RELEASE")))
    (defparameter *zoneinfo-dist-dir*
      (asdf:system-relative-pathname system "zoneinfo-dist/"))

    (defparameter *tz-release*
      (string-trim '(#\linefeed #\return #\space)
                   (uiop:read-file-string release-path)))))

(defmacro read-resource (name)
  (with-open-file (stream (uiop:subpathname *zoneinfo-dist-dir* name))
    (let ((*read-eval* nil))
      `(quote ,(read stream)))))

(defmacro def-info ()
  `(defparameter *info*
     (list
      ,@(loop :for name :in (list "africa"
                                  "antarctica"
                                  "asia"
                                  "australasia"
                                  "backward"
                                  "backzone"
                                  "etcetera"
                                  "europe"
                                  "factory"
                                  "northamerica"
                                  "southamerica")
              :for sym := (intern (string-upcase name) :keyword)
              :collect `(cons (quote ,sym)
                              (read-resource ,(format nil "~a.lisp" name)))))))

(def-info)

(defun get-info (source)
  (let ((result (cdr (assoc source *info*))))
    (if result
        result
        (error "Unknown source ~a" source))))

(defstruct (rules-bundle (:constructor %bundle (version profile records)))
  version profile records)

(defun read-zone-rules-bundle (&optional pathname)
  "Read immutable rule records into an ID table. Aliases share the same record."
  (let ((path (or pathname (merge-pathnames "zone-rules.sexp" *zoneinfo-dist-dir*)))
        (records (make-hash-table :test #'equal))
        (*read-eval* nil))
    (with-open-file (in path)
      (destructuring-bind (version profile) (read in)
        (loop :for entry := (read in nil nil) :while entry
              :do (destructuring-bind (ids rule) entry
                    (dolist (id ids) (setf (gethash id records) rule))))
        (%bundle version profile records)))))

(defun bundle-version (bundle) (rules-bundle-version bundle))
(defun bundle-profile (bundle) (rules-bundle-profile bundle))

(defun bundle-zone-ids (bundle)
  (sort (loop :for key :being :the :hash-keys :of (rules-bundle-records bundle)
              :collect (copy-seq key)) #'string<))

(defun bundle-rule (bundle id)
  (gethash id (rules-bundle-records bundle)))
