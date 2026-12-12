;;;; zoneinfo-test.lisp

(defpackage #:zoneinfo-test
  (:use #:cl #:fiveam))

(in-package #:zoneinfo-test)

(def-suite :zoneinfo)
(in-suite :zoneinfo)

(test nop
  (is-true t))

(test signed-sub-hour-offset
  (let* ((result (zoneinfo-parser:parse-zoneinfo
                  (format nil "Zone Example/Subhour -0:01:15 - LMT~%")))
         (era (first (third (first result)))))
    (is (equal '(0 -1 -15) (rest (first era))))))

(test signed-fraction
  (let* ((result (zoneinfo-parser:parse-zoneinfo
                  (format nil "Zone Example/Test -0:00:00.010 - LMT~%")))
         (era (first (third (first result)))))
    (is (equal '(0 0 -1/100) (rest (first era))))))
