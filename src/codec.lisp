(in-package #:terminal-backend-lisp)

;;; Byte codecs, all through encoding-protocol: UTF-8 encode, the lenient
;;; UTF-8 decoder (one U+FFFD per maximal subpart) and base64. The parser
;;; steps encoding-protocol's UTF-8 decoder a byte at a time.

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

(defun %utf8-decode (octets &key (start 0) (end (length octets)))
  "OCTETS[START, END) → string. Bad sequences become U+FFFD."
  (encoding-protocol:decode-utf-8-lenient octets :start start :end end))

(defun %base64-encode (octets)
  "OCTETS → base64 string with padding."
  (encoding-protocol:encode (%octets octets) :encoding :base64))

(defun %base64-decode (string)
  "Base64 STRING → OCTETS, or NIL if STRING is not valid base64. Padding is
optional; ASCII whitespace is skipped."
  (handler-case
      (%octets (encoding-protocol:decode string :encoding :base64 :strict nil))
    (encoding-protocol:encoding-error () nil)))
