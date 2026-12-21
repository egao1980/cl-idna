(defpackage cl-idna/tests/main
  (:use :cl
   :cl-idna
   :rove))

(in-package :cl-idna/tests/main)

;;; UTS #46 conformance: IdnaTestV2.txt 18.0.0 (tests/data/), every line,
;;; toUnicode, toAsciiN and toAsciiT, with every flag on.

(defun test-data-file ()
  (asdf:system-relative-pathname "cl-idna" "tests/data/IdnaTestV2.txt"))

(defun unescape (string)
  "Expand \\uXXXX and \\x{X…} escapes of IdnaTestV2.txt.  NIL when the
Lisp has no character for one (CCL: surrogate code points)."
  (flet ((escaped (start end)
           (or (code-char (parse-integer string :start start :end end :radix 16))
               (return-from unescape nil))))
    (with-output-to-string (out)
      (loop with i = 0
            with n = (length string)
            while (< i n)
            do (let ((c (char string i)))
                 (cond ((and (char= c #\\) (< (1+ i) n) (char= (char string (1+ i)) #\u))
                        (write-char (escaped (+ i 2) (+ i 6)) out)
                        (incf i 6))
                       ((and (char= c #\\) (< (1+ i) n) (char= (char string (1+ i)) #\x))
                        (let ((close (position #\} string :start i)))
                          (write-char (escaped (+ i 3) close) out)
                          (setf i (1+ close))))
                       (t (write-char c out) (incf i))))))))

(defun split-fields (line)
  (loop for start = 0 then (1+ pos)
        for pos = (position #\; line :start start)
        collect (string-trim '(#\Space #\Tab) (subseq line start pos))
        while pos))

(defun parse-value (field default)
  (cond ((string= field "") default)
        ((string= field "\"\"") "")
        (t (unescape field))))

(defun parse-status (field default)
  "Status codes as a sorted list of strings; DEFAULT when FIELD is blank."
  (if (string= field "")
      default
      (sort (loop for code in (split-fields (substitute #\; #\, (string-trim "[]" field)))
                  unless (string= code "") collect code)
            #'string<)))

(defstruct (idna-case (:type list))
  line source to-unicode to-unicode-status
  to-ascii-n to-ascii-n-status to-ascii-t to-ascii-t-status)

(defun parse-case (line number)
  (destructuring-bind (c1 c2 c3 c4 c5 c6 c7)
      (split-fields (subseq line 0 (position #\# line)))
    (let* ((source (parse-value c1 ""))
           (to-unicode (parse-value c2 source))
           (to-unicode-status (parse-status c3 '()))
           (to-ascii-n (parse-value c4 to-unicode))
           (to-ascii-n-status (parse-status c5 to-unicode-status))
           (to-ascii-t (parse-value c6 to-ascii-n))
           (to-ascii-t-status (parse-status c7 to-ascii-n-status)))
      (when (and source to-unicode to-ascii-n to-ascii-t)
        (make-idna-case :line number :source source
                        :to-unicode to-unicode :to-unicode-status to-unicode-status
                        :to-ascii-n to-ascii-n :to-ascii-n-status to-ascii-n-status
                        :to-ascii-t to-ascii-t :to-ascii-t-status to-ascii-t-status)))))

(defvar *total-lines* 0
  "Number of IdnaTestV2.txt data lines read.")

(defvar *skipped-lines* 0
  "IdnaTestV2.txt lines skipped: a character this Lisp cannot hold (CCL: surrogates).")

(defun read-cases ()
  (with-open-file (in (test-data-file) :external-format :utf-8)
    (let ((cases '()) (total 0) (skipped 0))
      (loop for line = (read-line in nil)
            for number from 1
            while line
            unless (or (string= (string-trim '(#\Space #\Tab) line) "")
                       (char= (char line 0) #\#))
              do (incf total)
                 (let ((case (parse-case line number)))
                   (if case
                       (push case cases)
                       (incf skipped))))
      (setf *total-lines* total
            *skipped-lines* skipped)
      (nreverse cases))))

(defun run-op (function source &rest args)
  "Call FUNCTION. Values: the output (the partial result through the
CONTINUE restart on error) and the sorted status codes."
  (let ((codes '()))
    (let ((output
            (handler-bind ((idna-error
                             (lambda (c)
                               (setf codes (sort (mapcar #'string (idna-error-codes c)) #'string<))
                               (continue c))))
              (apply function source args))))
      (values output codes))))

(defstruct tally (total 0) (status 0) (output 0) (codes 0) (failures '()))

(defun check-op (tally case function expected expected-status &rest args)
  (multiple-value-bind (output codes) (apply #'run-op function (idna-case-source case) args)
    (let ((status-ok (eq (null codes) (null expected-status)))
          (output-ok (equal output expected)))
      (incf (tally-total tally))
      (when status-ok (incf (tally-status tally)))
      (when output-ok (incf (tally-output tally)))
      (when (equal codes expected-status) (incf (tally-codes tally)))
      (unless (and status-ok output-ok)
        (push (list (idna-case-line case) output codes expected expected-status)
              (tally-failures tally))))))

(defun report (name tally)
  (format t "~&~A: ~D lines, error status agrees ~D, output agrees ~D, exact codes ~D~%"
          name (tally-total tally) (tally-status tally) (tally-output tally) (tally-codes tally))
  (loop for failure in (reverse (tally-failures tally))
        repeat 10
        do (format t "  line ~{~S~^ ~}~%" failure)))

(defparameter *cases* nil)

(defun cases () (or *cases* (setf *cases* (read-cases))))

(defun conformance (name function expected expected-status &rest args)
  (let ((tally (make-tally)))
    (dolist (case (cases))
      (apply #'check-op tally case function
             (funcall expected case) (funcall expected-status case) args))
    (report name tally)
    tally))

(deftest idna-test-v2-to-unicode
  (let ((tally (conformance "toUnicode" #'to-unicode
                            #'idna-case-to-unicode #'idna-case-to-unicode-status)))
    (ok (= 6396 (+ (tally-total tally) *skipped-lines*)))
    (ok (or (zerop *skipped-lines*) (null (code-char #xD800))) "skips only without surrogates")
    (ok (null (tally-failures tally)))))

(deftest idna-test-v2-to-ascii-n
  (let ((tally (conformance "toAsciiN" #'to-ascii
                            #'idna-case-to-ascii-n #'idna-case-to-ascii-n-status)))
    (ok (= 6396 (+ (tally-total tally) *skipped-lines*)))
    (ok (or (zerop *skipped-lines*) (null (code-char #xD800))) "skips only without surrogates")
    (ok (null (tally-failures tally)))))

(deftest idna-test-v2-to-ascii-t
  (let ((tally (conformance "toAsciiT" #'to-ascii
                            #'idna-case-to-ascii-t #'idna-case-to-ascii-t-status
                            :transitional-processing-p t)))
    (ok (= 6396 (+ (tally-total tally) *skipped-lines*)))
    (ok (or (zerop *skipped-lines*) (null (code-char #xD800))) "skips only without surrogates")
    (ok (null (tally-failures tally)))))

;;; ICU4C 79.1 (Unicode 18.0) uidna_nameToASCII / nameToUnicode with
;;; nontransitional, STD3, CheckBidi and CheckJoiners, on the host names of
;;; tests/fixtures/icu-hosts.txt. Generator: tests/fixtures/gen-icu.c.

(defun read-icu-rows ()
  (with-open-file (in (asdf:system-relative-pathname "cl-idna" "tests/fixtures/icu-hosts.sexp"))
    (let ((*read-eval* nil))
      (loop for row = (read in nil) while row collect row))))

(deftest icu4c-hosts
  (let ((rows (read-icu-rows)))
    (ok (= 40 (length rows)))
    (dolist (row rows)
      (destructuring-bind (source ascii ascii-error-p unicode unicode-error-p) row
        (let ((source (map 'string #'code-char source)))
          (multiple-value-bind (output codes) (run-op #'to-ascii source)
            (ok (eq ascii-error-p (and codes t)) (format nil "to-ascii ~S error ~S" source codes))
            (unless ascii-error-p
              (ok (equal (map 'string #'code-char ascii) output) (format nil "to-ascii ~S" source))))
          (multiple-value-bind (output codes) (run-op #'to-unicode source)
            (ok (eq unicode-error-p (and codes t)) (format nil "to-unicode ~S error ~S" source codes))
            (unless unicode-error-p
              (ok (equal (map 'string #'code-char unicode) output) (format nil "to-unicode ~S" source)))))))))

;;; Issue #7 regressions and API.

(deftest std3-ascii-rules
  (ok (signals (to-ascii "a_b.com") 'idna-error))
  (ok (equal "a_b.com" (to-ascii "a_b.com" :use-std3-ascii-rules-p nil)))
  (ok (equal "a b.com" (to-ascii "a b.com" :use-std3-ascii-rules-p nil))))

(deftest punycode-rfc-3492
  ;; RFC 3492 7.1 samples (A) Arabic, (L) Japanese, (S) ASCII-only
  (let ((samples '(("egbpdaj6bu4bxfgehfvwxn"
                    #x0644 #x064A #x0647 #x0645 #x0627 #x0628 #x062A #x0643 #x0644
                    #x0645 #x0648 #x0634 #x0639 #x0631 #x0628 #x064A #x061F)
                   ("3B-ww4c5e180e575a65lsy2b"
                    #x0033 #x5E74 #x0042 #x7D44 #x91D1 #x516B #x5148 #x751F)
                   ("-> $1.00 <--"
                    #x002D #x003E #x0020 #x0024 #x0031 #x002E #x0030 #x0030
                    #x0020 #x003C #x002D))))
    (loop for (encoded . code-points) in samples
          for decoded = (map 'string #'code-char code-points)
          do (ok (equal decoded (punycode-decode encoded)))
             (ok (equal encoded (punycode-encode decoded)))))
  (ok (equal "münchen" (punycode-decode "mnchen-3ya")))
  (ok (signals (punycode-decode "0") 'punycode-error))
  (ok (signals (punycode-decode "a-ä") 'punycode-error)))

(deftest round-trips
  (ok (equal "xn--mnchen-3ya.de" (to-ascii "München.de")))
  (ok (equal "münchen.de" (to-unicode "xn--mnchen-3ya.de")))
  (ok (equal "xn--fiq80yua78t.tw" (to-ascii "中央大学.tw")))
  (ok (equal "xn--nxasmm1c.com" (to-ascii "βόλος.com")))
  (ok (equal "xn--10cl1a0b660p.com" (to-ascii "ශ්‍රී.com")))
  (ok (equal "xn--mgba3gch31f060k.com" (to-ascii "نامه‌ای.com")))
  (ok (equal "نامه‌ای.com" (to-unicode "xn--mgba3gch31f060k.com")))
  (ok (equal "example.com." (to-ascii "Example.COM." :verify-dns-length-p nil))))

(deftest multi-code-point-mappings
  ;; U+00BD VULGAR FRACTION ONE HALF maps to 1 U+2044 2
  (ok (equal (format nil "1~C2" (code-char #x2044)) (idna-map (string (code-char #xBD)))))
  ;; U+FB00 LATIN SMALL LIGATURE FF maps to ff
  (ok (equal "ff.de" (to-ascii (format nil "~C.de" (code-char #xFB00))))))

(deftest idna-error-condition
  (let ((condition (handler-case (to-ascii "a_b.com")
                     (idna-error (c) c))))
    (ok (typep condition 'idna-error))
    (ok (equal "a_b.com" (idna-error-input condition)))
    (ok (equal "a_b.com" (idna-error-result condition)))
    (ok (equal '(:u1) (idna-error-codes condition)))
    (ok (stringp (princ-to-string condition))))
  ;; CONTINUE returns the result with the errors recorded
  (ok (equal "a_b.com"
             (handler-bind ((idna-error #'continue))
               (to-ascii "a_b.com"))))
  ;; USE-VALUE returns a value of the caller's choice
  (ok (equal "fallback"
             (handler-bind ((idna-error (lambda (c) (use-value "fallback" c))))
               (to-ascii "a_b.com")))))
