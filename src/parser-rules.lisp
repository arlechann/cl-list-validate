(in-package #:list-validate)

(defun %parse-decimal-string (text kind)
  (let* ((end (length text))
         (position 0)
         ;; A binary digit bound is conservative in decimal. Allow the
         ;; entire mantissa to offset the exponent before ruling it out.
         (exponent-limit
           (+ end
              (load-time-value
               (integer-length
                (max (numerator (rational most-positive-long-float))
                     (denominator (rational least-positive-long-float))))
               t))))
    (labels ((peek ()
               (when (< position end)
                 (char text position)))
             (read-sign ()
               (case (peek)
                 (#\+ (incf position) 1)
                 (#\- (incf position) -1)
                 (otherwise 1)))
             (read-digits (value &optional limit)
               (loop for character = (peek)
                     for digit = (and character (digit-char-p character 10))
                     while digit
                     do (incf position)
                        ;; Once out of range, consume the remaining digits
                        ;; without constructing an arbitrarily large exponent.
                        (when (or (null limit) (<= value limit))
                          (setf value (+ (* value 10) digit))))
               value))
      (let* ((sign (read-sign))
             (integer-start position)
             (mantissa (read-digits 0))
             (integer-digits (- position integer-start))
             (fraction-digits 0)
             (decimal-point (eql (peek) #\.)))
        (when decimal-point
          (incf position)
          (let ((fraction-start position))
            (setf mantissa (read-digits mantissa)
                  fraction-digits (- position fraction-start))))
        (when (zerop (+ integer-digits fraction-digits))
          (return-from %parse-decimal-string (values nil nil)))
        (when (and (= position end) (not decimal-point))
          (return-from %parse-decimal-string
            (if (eq kind :float)
                (values nil nil)
                (values t (* sign mantissa)))))
        (when (eq kind :integer)
          (return-from %parse-decimal-string (values nil nil)))
        (let* ((marker (peek))
               (format (case (and marker (char-downcase marker))
                         ((nil #\e #\f) 1.0f0)
                         (#\s 1.0s0)
                         (#\d 1.0d0)
                         (#\l 1.0l0)))
               (exponent 0))
          (unless format
            (return-from %parse-decimal-string (values nil nil)))
          (if marker
              (progn
                (incf position)
                (let* ((exponent-sign (read-sign))
                       (exponent-start position)
                       (magnitude (read-digits 0 exponent-limit)))
                  (when (= position exponent-start)
                    (return-from %parse-decimal-string (values nil nil)))
                  (setf exponent (* exponent-sign magnitude))))
              (when (zerop fraction-digits)
                (return-from %parse-decimal-string (values nil nil))))
          (unless (= position end)
            (return-from %parse-decimal-string (values nil nil)))
          (when (and (not (zerop mantissa)) (> exponent exponent-limit))
            (return-from %parse-decimal-string (values nil nil)))
          (handler-case
              (let ((value (if (or (zerop mantissa)
                                   (< exponent (- exponent-limit)))
                               (float 0 format)
                               (float (* mantissa
                                         (expt 10 (- exponent fraction-digits)))
                                      format))))
                (values t (if (minusp sign) (- value) value)))
            (arithmetic-error () (values nil nil))))))))

(defun %split-string (s sep)
  (let* ((sep-string
           (etypecase sep
             (character (string sep))
             (string sep)))
         (sep-len (length sep-string)))
    (when (zerop sep-len)
      (error "separator must not be empty string"))
    (let ((start 0)
          (parts nil))
      (loop
        for pos = (search sep-string s :start2 start)
        do (if pos
               (progn
                 (push (subseq s start pos) parts)
                 (setf start (+ pos sep-len)))
               (progn
                 (push (subseq s start) parts)
                 (return (nreverse parts))))))))

(defun %string-join (parts sep)
  (with-output-to-string (out)
    (loop for part in parts
          for first = t then nil
          do (unless first
               (princ sep out))
             (princ part out))))

(define-parser :identity (val)
  (values t val))

(define-parser :drop (_)
  (values t nil))

(define-parser (:default default-value) (val)
  (values t (if (null val) default-value val)))

(define-parser :integer (val)
  (typecase val
    (integer
     (values t val))
    (string
     (%parse-decimal-string val :integer))
    (t
     (values nil nil))))

(define-parser :float (val)
  (typecase val
    (float
     (values t val))
    (string
     (%parse-decimal-string val :float))
    (t
     (values nil nil))))

(define-parser :number (val)
  (typecase val
    (number
     (values t val))
    (string
     (%parse-decimal-string val :number))
    (t
     (values nil nil))))

(define-parser :boolean (val)
  (typecase val
    (null
     (values t nil))
    (symbol
     (cond
       ((eq val t) (values t t))
       ((eq val :true) (values t t))
       ((eq val :false) (values t nil))
       (t (values nil nil))))
    (number
     (cond
       ((= val 1) (values t t))
       ((= val 0) (values t nil))
       (t (values nil nil))))
    (string
     (let ((normalized (string-downcase
                        (string-trim '(#\Space #\Tab #\Newline #\Return)
                                     val))))
       (cond
         ((or (string= normalized "true")
              (string= normalized "1")
              (string= normalized "yes")
              (string= normalized "on"))
          (values t t))
         ((or (string= normalized "false")
              (string= normalized "0")
              (string= normalized "no")
              (string= normalized "off"))
          (values t nil))
         (t
          (values nil nil)))))
    (t
     (values nil nil))))

(define-parser :keyword (val)
  (typecase val
    (keyword
     (values t val))
    (symbol
     (values t (intern (string-upcase (symbol-name val)) :keyword)))
    (string
     (values t (intern (string-upcase val) :keyword)))
    (t
     (values nil nil))))

(define-parser :symbol (val)
  (typecase val
    (symbol
     (values t val))
    (string
     (values t (intern (string-upcase val))))
    (t
     (values nil nil))))

(define-parser :string (val)
  (if (stringp val)
      (values t val)
      (handler-case
          (values t (princ-to-string val))
        (error () (values nil nil)))))

(define-parser :trim (val)
  (if (stringp val)
      (values t (string-trim '(#\Space #\Tab #\Newline #\Return) val))
      (values nil nil)))

(define-parser :null-if-empty (val)
  (typecase val
    (null
     (values t nil))
    (string
     (if (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) val)))
         (values t nil)
         (values t val)))
    (t
     (values t val))))

(define-parser (:split sep) (val)
  (if (stringp val)
      (handler-case
          (values t (%split-string val sep))
        (error () (values nil nil)))
      (values nil nil)))

(define-parser (:join sep) (val)
  (if (proper-sequence-p val)
      (values t (%string-join (coerce val 'list) sep))
      (values nil nil)))

(define-parser :upper-string (val)
  (if (stringp val)
      (values t (string-upcase val))
      (values nil nil)))

(define-parser :lower-string (val)
  (if (stringp val)
      (values t (string-downcase val))
      (values nil nil)))

(define-parser (:or &rest rules) (val parse)
  (dolist (rule rules (values nil nil))
    (multiple-value-bind (ok parsed)
        (funcall parse rule val)
      (when ok
        (return (values t parsed))))))

(define-parser (:and &rest rules) (val parse)
  (let ((current val))
    (dolist (rule rules (values t current))
      (multiple-value-bind (ok parsed)
          (funcall parse rule current)
        (unless ok
          (return (values nil nil)))
        (setf current parsed)))))

(define-parser (:chain &rest rules) (val parse)
  (let ((current val))
    (dolist (rule rules (values t current))
      (multiple-value-bind (ok parsed)
          (funcall parse rule current)
        (unless ok
          (return (values nil nil)))
        (setf current parsed)))))

(define-parser (:list &rest rules) (val parse)
  (unless (proper-sequence-p val)
    (return-from :list (values nil nil)))
  (let ((list-value (coerce val 'list)))
    (unless rules
      (return-from :list (values t list-value)))
    (when (/= (length list-value) (length rules))
      (return-from :list (values nil nil)))
    (let ((parsed-elements nil))
      (loop for element in list-value
            for rule in rules
            do (multiple-value-bind (ok parsed)
                   (funcall parse rule element)
                 (unless ok
                   (return-from :list (values nil nil)))
                 (push parsed parsed-elements)))
      (values t (nreverse parsed-elements)))))

(define-parser (:map rule) (val parse)
  (unless (proper-sequence-p val)
    (return-from :map (values nil nil)))
  (let ((results nil))
    (loop for element in (coerce val 'list)
          do (multiple-value-bind (ok parsed)
                 (funcall parse rule element)
               (unless ok
                 (return-from :map (values nil nil)))
               (push parsed results)))
    (values t (nreverse results))))

(define-parser (:not rule) (val parse)
  (multiple-value-bind (ok parsed)
      (funcall parse rule val)
    (declare (ignore parsed))
    (if ok
        (values nil nil)
        (values t val))))
