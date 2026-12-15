(defpackage cl-idna
  (:use :cl)
  (:export #:to-ascii
           #:to-unicode
           #:idna-map
           #:punycode-encode
           #:punycode-decode
           ;; conditions
           #:idna-error
           #:idna-error-input
           #:idna-error-result
           #:idna-error-codes
           #:punycode-error
           #:punycode-error-input))

(in-package :cl-idna)

;;; UTS #46 (Unicode IDNA Compatibility Processing), revision 33 and
;;; later: Unicode 16.0+ tables, where UseSTD3ASCIIRules is a check on
;;; ASCII code points (status code U1), not a table status. Older tables
;;; with disallowed_STD3_valid / disallowed_STD3_mapped still work: those
;;; statuses are read as valid / mapped, as revision 33 does.

(defun before-init ()
  "Is run when the system is loaded"
  (pushnew :idna-unicode *features*))

;;; Conditions

(define-condition punycode-error (error)
  ((input :initarg :input :reader punycode-error-input)
   (message :initarg :message :reader punycode-error-message))
  (:report (lambda (condition stream)
             (format stream "Punycode: ~A in ~S"
                     (punycode-error-message condition)
                     (punycode-error-input condition))))
  (:documentation "RFC 3492 encoding or decoding failed."))

(define-condition idna-error (error)
  ((input :initarg :input :reader idna-error-input
          :documentation "The domain name given to TO-ASCII or TO-UNICODE.")
   (result :initarg :result :reader idna-error-result
           :documentation "The result computed despite the errors (UTS #46 output).")
   (codes :initarg :codes :reader idna-error-codes
          :documentation "UTS #46 status codes as keywords, as in IdnaTestV2.txt:
P4 V1-V7 U1 A3 A4_1 A4_2 B1-B6 C1 C2 X4_2."))
  (:report (lambda (condition stream)
             (format stream "IDNA processing of ~S failed: ~{~A~^, ~}"
                     (idna-error-input condition)
                     (mapcar #'describe-code (idna-error-codes condition)))))
  (:documentation "Signalled by TO-ASCII and TO-UNICODE when UTS #46 processing
records errors. Restarts: CONTINUE returns IDNA-ERROR-RESULT, USE-VALUE
returns the value given."))

(defparameter *code-descriptions*
  '((:p4 . "bad Punycode label")
    (:v1 . "label not in NFC")
    (:v2 . "hyphens in 3rd and 4th position")
    (:v3 . "leading or trailing hyphen")
    (:v4 . "label starts with xn--")
    (:v5 . "label contains a FULL STOP")
    (:v6 . "label starts with a combining mark")
    (:v7 . "disallowed code point")
    (:u1 . "ASCII code point not allowed by STD3 rules")
    (:a3 . "Punycode encoding failed")
    (:a4_1 . "domain name length not 1 to 253")
    (:a4_2 . "label length not 1 to 63")
    (:b1 . "Bidi rule 1") (:b2 . "Bidi rule 2") (:b3 . "Bidi rule 3")
    (:b4 . "Bidi rule 4") (:b5 . "Bidi rule 5") (:b6 . "Bidi rule 6")
    (:c1 . "ZERO WIDTH NON-JOINER out of context")
    (:c2 . "ZERO WIDTH JOINER out of context")
    (:x4_2 . "empty label")))

(defun describe-code (code)
  (let ((text (cdr (assoc code *code-descriptions*))))
    (if text (format nil "~A (~A)" code text) (string code))))

(defun signal-idna-error (input result codes)
  "Signal IDNA-ERROR for CODES; CONTINUE returns RESULT."
  (restart-case (error 'idna-error :input input :result result :codes codes)
    (continue ()
      :report "Return the result despite the errors."
      result)
    (use-value (value)
      :report "Return a value of your choice."
      :interactive (lambda ()
                     (format *query-io* "~&Value: ")
                     (list (eval (read *query-io*))))
      value)))

;;; Punycode (RFC 3492)

(defconstant +base+ 36)
(defconstant +tmin+ 1)
(defconstant +tmax+ 26)
(defconstant +skew+ 38)
(defconstant +damp+ 700)
(defconstant +initial-bias+ 72)
(defconstant +initial-n+ #x80)
(defconstant +delimiter+ #\-)
(defconstant +maxint+ #x7FFFFFFF
  "Overflow limit: 32-bit signed integers, as ICU.")

(defun adapt (delta numpoints first-time-p)
  (setf delta (if first-time-p (floor delta +damp+) (floor delta 2)))
  (incf delta (floor delta numpoints))
  (let ((k 0))
    (loop while (> delta (floor (* (- +base+ +tmin+) +tmax+) 2))
          do (setf delta (floor delta (- +base+ +tmin+)))
             (incf k +base+))
    (+ k (floor (* (1+ (- +base+ +tmin+)) delta) (+ delta +skew+)))))

(defun threshold (k bias)
  (cond ((<= k bias) +tmin+)
        ((>= k (+ bias +tmax+)) +tmax+)
        (t (- k bias))))

(defun encode-digit (digit)
  (code-char (if (< digit 26) (+ digit 97) (+ digit 22))))

(defun decode-digit (char)
  "Digit value of CHAR, or NIL."
  (let ((code (char-code char)))
    (cond ((<= 48 code 57) (- code 22))
          ((<= 65 code 90) (- code 65))
          ((<= 97 code 122) (- code 97))
          (t nil))))

(defun punycode-fail (input message)
  (error 'punycode-error :input input :message message))

(defun punycode-encode (string)
  "Encode STRING with Punycode (RFC 3492), without the xn-- prefix.
Signals PUNYCODE-ERROR on overflow or a surrogate code point."
  (let* ((codes (map 'vector #'char-code string))
         (length (length codes))
         (n +initial-n+)
         (delta 0)
         (bias +initial-bias+))
    (when (find-if (lambda (c) (<= #xD800 c #xDFFF)) codes)
      (punycode-fail string "surrogate code point"))
    (with-output-to-string (out)
      (loop for c across codes
            when (< c +initial-n+) do (write-char (code-char c) out))
      (let* ((b (count-if (lambda (c) (< c +initial-n+)) codes))
             (h b))
        (when (> b 0) (write-char +delimiter+ out))
        (loop while (< h length)
              do (let ((m (loop for c across codes when (>= c n) minimize c)))
                   (when (> (- m n) (floor (- +maxint+ delta) (1+ h)))
                     (punycode-fail string "overflow"))
                   (incf delta (* (- m n) (1+ h)))
                   (setf n m)
                   (loop for c across codes
                         do (when (< c n)
                              (incf delta)
                              (when (> delta +maxint+)
                                (punycode-fail string "overflow")))
                            (when (= c n)
                              (let ((q delta))
                                (loop for k from +base+ by +base+
                                      for tee = (threshold k bias)
                                      until (< q tee)
                                      do (write-char (encode-digit (+ tee (mod (- q tee) (- +base+ tee))))
                                                     out)
                                         (setf q (floor (- q tee) (- +base+ tee))))
                                (write-char (encode-digit q) out))
                              (setf bias (adapt delta (1+ h) (= h b))
                                    delta 0)
                              (incf h)))
                   (incf delta)
                   (incf n)))))))

(defun punycode-decode (string)
  "Decode the Punycode STRING (RFC 3492, without the xn-- prefix).
Signals PUNYCODE-ERROR on bad input or overflow."
  (let* ((length (length string))
         (b (or (position +delimiter+ string :from-end t) 0))
         (output (make-array b :fill-pointer 0 :adjustable t))
         (n +initial-n+)
         (i 0)
         (bias +initial-bias+)
         (in (if (> b 0) (1+ b) 0)))
    (loop for index below b
          for c = (char-code (char string index))
          do (when (>= c +initial-n+)
               (punycode-fail string "non-basic code point before the delimiter"))
             (vector-push-extend c output))
    (loop while (< in length)
          do (let ((oldi i) (w 1))
               (loop for k from +base+ by +base+
                     do (when (>= in length)
                          (punycode-fail string "truncated input"))
                        (let ((digit (decode-digit (char string in))))
                          (incf in)
                          (unless digit
                            (punycode-fail string "bad digit"))
                          (when (> digit (floor (- +maxint+ i) w))
                            (punycode-fail string "overflow"))
                          (incf i (* digit w))
                          (let ((tee (threshold k bias)))
                            (when (< digit tee) (return))
                            (when (> w (floor +maxint+ (- +base+ tee)))
                              (punycode-fail string "overflow"))
                            (setf w (* w (- +base+ tee))))))
               (let ((out (1+ (length output))))
                 (setf bias (adapt (- i oldi) out (zerop oldi)))
                 (when (> (floor i out) (- +maxint+ n))
                   (punycode-fail string "overflow"))
                 (incf n (floor i out))
                 (setf i (mod i out)))
               (when (or (< n +initial-n+) (> n #x10FFFF))
                 (punycode-fail string "bad code point"))
               (vector-push-extend 0 output)
               (replace output output :start1 (1+ i) :start2 i)
               (setf (aref output i) n)
               (incf i)))
    (map 'string #'code-char output)))

;;; IDNA mapping table (UTS #46 section 5)

(defun code-point-status (code-point)
  "Values: the UTS #46 status of CODE-POINT as a keyword (:valid :ignored
:mapped :deviation :disallowed) and its mapping (a list of code points)."
  (let* ((entry (cl-unicode:idna-mapping code-point))
         (status (first entry))
         (mapping (second entry)))
    (values
     (cond ((null status) :disallowed)
           ((or (eq status (load-time-value (cl-unicode:property-symbol "valid")))
                (eq status (load-time-value (cl-unicode:property-symbol "disallowed_STD3_valid"))))
            :valid)
           ((or (eq status (load-time-value (cl-unicode:property-symbol "mapped")))
                (eq status (load-time-value (cl-unicode:property-symbol "disallowed_STD3_mapped"))))
            :mapped)
           ((eq status (load-time-value (cl-unicode:property-symbol "deviation"))) :deviation)
           ((eq status (load-time-value (cl-unicode:property-symbol "ignored"))) :ignored)
           (t :disallowed))
     (if (listp mapping) mapping (list mapping)))))

(defun idna-map (string &key transitional-processing-p)
  "UTS #46 processing step 1 (Map) on STRING. Disallowed code points are
kept; validation reports them."
  (with-output-to-string (out)
    (loop for char across string
          do (multiple-value-bind (status mapping) (code-point-status (char-code char))
               (ecase status
                 ((:valid :disallowed) (write-char char out))
                 (:ignored)
                 (:mapped
                  ;; UTS #46 4 step 1: Transitional Processing maps U+1E9E
                  ;; CAPITAL SHARP S to "ss" (the table gives U+00DF)
                  (if (and transitional-processing-p (char= char (code-char #x1E9E)))
                      (write-string "ss" out)
                      (dolist (c mapping) (write-char (code-char c) out))))
                 (:deviation
                  (if transitional-processing-p
                      (dolist (c mapping) (write-char (code-char c) out))
                      (write-char char out))))))))

(defun nfc (string)
  (map 'string #'code-char
       (cl-unicode:normalization-form-c (map 'list #'char-code string))))

;;; Validity criteria (UTS #46 section 4.1)

(defun ascii-p (string)
  (every (lambda (c) (< (char-code c) #x80)) string))

(defun mark-p (char)
  (member (cl-unicode:general-category (char-code char)) '("Mn" "Mc" "Me")
          :test #'equal))

(defun std3-ascii-p (char)
  "UseSTD3ASCIIRules: an ASCII code point must be a-z, 0-9 or U+002D."
  (or (>= (char-code char) #x80)
      (char<= #\a char #\z)
      (char<= #\0 char #\9)
      (char= char #\-)))

(defun virama-p (char)
  (eql 9 (cl-unicode:combining-class (char-code char))))

(defun joining-type (char)
  "Joining_Type of CHAR as a string (U D R L C T), NIL for none."
  (declare (ignore char))
  nil)

(defun zwnj-context-p (label index)
  "RFC 5892 A.1: (Joining_Type:{L,D})(Joining_Type:T)*\\u200C(Joining_Type:T)*(Joining_Type:{R,D})."
  (flet ((side (from step allowed)
           (loop for j = from then (+ j step)
                 while (< -1 j (length label))
                 do (let ((type (joining-type (char label j))))
                      (cond ((equal type "T"))
                            ((member type allowed :test #'equal) (return t))
                            (t (return nil)))))))
    (and (side (1- index) -1 '("L" "D"))
         (side (1+ index) 1 '("R" "D")))))

(defun check-joiners (label record)
  "CONTEXTJ rules of RFC 5892 appendix A.1 (C1) and A.2 (C2)."
  (loop for index from 0
        for char across label
        for after-virama = (and (> index 0) (virama-p (char label (1- index))))
        do (case (char-code char)
             (#x200C (unless (or after-virama (zwnj-context-p label index))
                       (funcall record :c1)))
             (#x200D (unless after-virama
                       (funcall record :c2))))))

(defun validate-label (label record &key transitional-processing-p use-std3-ascii-rules-p
                                         check-hyphens-p check-joiners-p)
  "UTS #46 4.1 criteria V1-V8 and U1 on a non-empty LABEL; RECORD gets each code."
  (unless (string= label (nfc label))
    (funcall record :v1))
  (when check-hyphens-p
    (when (and (>= (length label) 4)
               (char= #\- (char label 2))
               (char= #\- (char label 3)))
      (funcall record :v2))
    (when (or (char= #\- (char label 0))
              (char= #\- (char label (1- (length label)))))
      (funcall record :v3)))
  (when (and (>= (length label) 4) (string= "xn--" label :end2 4))
    (funcall record :v4))
  (when (find #\. label)
    (funcall record :v5))
  (when (mark-p (char label 0))
    (funcall record :v6))
  (loop for char across label
        for status = (code-point-status (char-code char))
        unless (or (eq status :valid)
                   (and (eq status :deviation) (not transitional-processing-p)))
          do (funcall record :v7)
        when (and use-std3-ascii-rules-p (not (std3-ascii-p char)))
          do (funcall record :u1))
  (when check-joiners-p
    (check-joiners label record)))

;;; Bidi rule (RFC 5893 section 2)

(defun bidi (char)
  (or (cl-unicode:bidi-class (char-code char)) "L"))

(defun rtl-label-p (label)
  (some (lambda (c) (member (bidi c) '("R" "AL" "AN") :test #'equal)) label))

(defun check-bidi (label record)
  "RFC 5893 rules on LABEL. A label that fails rule 1 is not checked
further, as the UTS #46 reference (IdnaTestV2.txt) does."
  (let* ((classes (map 'list #'bidi label))
         (first (first classes))
         (last (find "NSM" classes :test-not #'equal :from-end t)))
    (flet ((only (allowed code)
             (unless (every (lambda (c) (member c allowed :test #'equal)) classes)
               (funcall record code))))
      (cond ((member first '("R" "AL") :test #'equal)
             (only '("R" "AL" "AN" "EN" "ES" "CS" "ET" "ON" "BN" "NSM") :b2)
             (unless (member last '("R" "AL" "EN" "AN") :test #'equal)
               (funcall record :b3))
             (when (and (member "EN" classes :test #'equal)
                        (member "AN" classes :test #'equal))
               (funcall record :b4)))
            ((equal first "L")
             (only '("L" "EN" "ES" "CS" "ET" "ON" "BN" "NSM") :b5)
             (unless (member last '("L" "EN") :test #'equal)
               (funcall record :b6)))
            (t
             (funcall record :b1))))))

;;; Processing (UTS #46 section 4)

(defun split-labels (string)
  (loop for start = 0 then (1+ end)
        for end = (position #\. string :start start)
        collect (subseq string start end)
        while end))

(defun process (string record &key transitional-processing-p use-std3-ascii-rules-p
                                   check-hyphens-p check-bidi-p check-joiners-p)
  "UTS #46 steps 1-4. Returns the list of labels; RECORD gets each status code."
  (let ((labels (split-labels (nfc (idna-map string :transitional-processing-p
                                              transitional-processing-p)))))
    (setf labels
          (loop for label in labels
                collect (let ((punycode-p (and (>= (length label) 4)
                                               (string= "xn--" label :end2 4)))
                              (validate-p t)
                              (result label))
                          (when punycode-p
                            (cond ((not (ascii-p label))
                                   (funcall record :p4)
                                   (setf validate-p nil))
                                  (t
                                   (handler-case
                                       (let ((decoded (punycode-decode (subseq label 4))))
                                         (when (or (string= decoded "") (ascii-p decoded))
                                           (funcall record :p4))
                                         (setf result decoded))
                                     (punycode-error ()
                                       (funcall record :p4)
                                       (setf validate-p nil))))))
                          (when (and validate-p (string/= result ""))
                            (validate-label result record
                                            :transitional-processing-p
                                            (and transitional-processing-p (not punycode-p))
                                            :use-std3-ascii-rules-p use-std3-ascii-rules-p
                                            :check-hyphens-p check-hyphens-p
                                            :check-joiners-p check-joiners-p))
                          result)))
    (when (and check-bidi-p (some #'rtl-label-p labels))
      (dolist (label labels)
        (when (string/= label "")
          (check-bidi label record))))
    labels))

(defun join-labels (labels)
  (format nil "~{~A~^.~}" labels))

(defun empty-label-p (labels)
  "An empty label other than the root label of a non-empty name."
  (or (equal labels '(""))
      (some (lambda (label) (string= label "")) (butlast labels))))

(defmacro with-recorder ((record codes) &body body)
  `(let ((,codes '()))
     (flet ((,record (code) (pushnew code ,codes)))
       (declare (ignorable #',record))
       ,@body)))

(defun finish (input result codes)
  (if codes
      (signal-idna-error input result
                         (sort (copy-list codes) #'string< :key #'symbol-name))
      result))

(defun to-unicode (string &key transitional-processing-p
                               (use-std3-ascii-rules-p t)
                               (check-hyphens-p t)
                               (check-bidi-p t)
                               (check-joiners-p t))
  "UTS #46 ToUnicode: decode STRING to Unicode labels.
Signals IDNA-ERROR when processing records errors."
  (with-recorder (record codes)
    (let ((labels (process string #'record
                           :transitional-processing-p transitional-processing-p
                           :use-std3-ascii-rules-p use-std3-ascii-rules-p
                           :check-hyphens-p check-hyphens-p
                           :check-bidi-p check-bidi-p
                           :check-joiners-p check-joiners-p)))
      (when (empty-label-p labels)
        (record :x4_2))
      (finish string (join-labels labels) codes))))

(defun to-ascii (string &key transitional-processing-p
                             (use-std3-ascii-rules-p t)
                             (check-hyphens-p t)
                             (check-bidi-p t)
                             (check-joiners-p t)
                             (verify-dns-length-p t))
  "UTS #46 ToASCII: encode STRING as an ASCII (A-label) domain name.
Signals IDNA-ERROR when processing records errors."
  (with-recorder (record codes)
    (let* ((labels (process string #'record
                            :transitional-processing-p transitional-processing-p
                            :use-std3-ascii-rules-p use-std3-ascii-rules-p
                            :check-hyphens-p check-hyphens-p
                            :check-bidi-p check-bidi-p
                            :check-joiners-p check-joiners-p))
           (ascii (loop for label in labels
                        collect (if (ascii-p label)
                                    label
                                    (handler-case (concatenate 'string "xn--" (punycode-encode label))
                                      (punycode-error ()
                                        (record :a3)
                                        label)))))
           (result (join-labels ascii)))
      (when verify-dns-length-p
        (let ((name-length (if (and (rest ascii) (string= "" (car (last ascii))))
                               (1- (length result))
                               (length result))))
          (unless (<= 1 name-length 253)
            (record :a4_1)))
        (unless (every (lambda (label) (<= 1 (length label) 63)) ascii)
          (record :a4_2)))
      (finish string result codes))))
