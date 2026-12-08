(in-package #:terminal-backend-lisp)

;;; Byte codecs. UTF-8 encode and base64 go through encoding-protocol. The
;;; lenient UTF-8 decoder (invalid bytes → U+FFFD) and the lead-byte helpers
;;; the byte-at-a-time parser uses stay here until encoding-protocol has a
;;; lenient / incremental decoder (encoding-protocol#21).

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun %octets (sequence)
  "SEQUENCE of octets → a simple OCTETS vector (SEQUENCE itself when it is one)."
  (if (typep sequence 'octets) sequence (coerce sequence 'octets)))

(defun %empty-octets ()
  (make-array 0 :element-type '(unsigned-byte 8)))

(defun %utf8-encode (string)
  "STRING → OCTETS."
  (%octets (encoding-protocol:encode string :encoding :utf-8)))

(defun %ascii-octets (string)
  "An ASCII STRING → OCTETS."
  (map 'octets #'char-code string))

(defun %utf8-lead (byte)
  "→ (values continuation-count initial-bits minimum) for lead BYTE, or NIL."
  (cond ((<= #xC2 byte #xDF) (values 1 (logand byte #x1F) #x80))
        ((<= #xE0 byte #xEF) (values 2 (logand byte #x0F) #x800))
        ((<= #xF0 byte #xF4) (values 3 (logand byte #x07) #x10000))
        (t nil)))

(defun %valid-scalar-p (code minimum)
  (and (>= code minimum) (<= code #x10FFFF) (not (<= #xD800 code #xDFFF))))

(defun %utf8-decode (octets &key (start 0) (end (length octets)))
  "OCTETS[START, END) → string. Invalid sequences become U+FFFD."
  (with-output-to-string (out)
    (let ((i start))
      (loop while (< i end)
            do (let ((b (aref octets i)))
                 (incf i)
                 (if (< b #x80)
                     (write-char (code-char b) out)
                     (multiple-value-bind (need code minimum) (%utf8-lead b)
                       (if (null need)
                           (write-char (code-char #xFFFD) out)
                           (loop
                             (cond ((zerop need)
                                    (write-char (code-char (if (%valid-scalar-p code minimum)
                                                               code #xFFFD))
                                                out)
                                    (return))
                                   ((and (< i end) (<= #x80 (aref octets i) #xBF))
                                    (setf code (logior (ash code 6) (logand (aref octets i) #x3F)))
                                    (incf i)
                                    (decf need))
                                   (t (write-char (code-char #xFFFD) out)
                                      (return))))))))))))

(defun %base64-encode (octets)
  "OCTETS → base64 string with padding."
  (encoding-protocol:encode (%octets octets) :encoding :base64))

(defun %base64-decode (string)
  "Base64 STRING → OCTETS, or NIL if STRING is not valid base64. Padding is
optional; ASCII whitespace is skipped."
  (handler-case
      (%octets (encoding-protocol:decode string :encoding :base64 :strict nil))
    (encoding-protocol:encoding-error () nil)))
