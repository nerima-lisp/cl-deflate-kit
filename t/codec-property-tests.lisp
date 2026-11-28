(in-package #:deflate-kit/test)

;;; Generators and helpers (%PROP-*) live in corrupt-fixtures.lisp.

(cl-weave:describe "cl-deflate-kit codec round-trip properties"
  (cl-weave:it-property "raw DEFLATE round-trips generated shapes at every level"
      ((shape (%prop-gen-shape))
       (level (%prop-gen-level)))
    (let* ((input (%prop-shape-octets shape))
           (raw (deflate input :level level)))
      (multiple-value-bind (decoded consumed) (inflate raw)
        (assert (equalp input decoded))
        (assert (= consumed (length raw))))))

  (cl-weave:it-property "zlib round-trips generated shapes at every level"
      ((shape (%prop-gen-shape))
       (level (%prop-gen-level)))
    (let* ((input (%prop-shape-octets shape))
           (stream (zlib-encode input :level level)))
      (assert (equalp input (zlib-decode stream)))
      (assert (= (%prop-adler32 input)
                 (logior (ash (aref stream (- (length stream) 4)) 24)
                         (ash (aref stream (- (length stream) 3)) 16)
                         (ash (aref stream (- (length stream) 2)) 8)
                         (aref stream (- (length stream) 1)))))))

  (cl-weave:it-property "gzip round-trips generated shapes and header fields"
      ((shape (%prop-gen-shape))
       (level (%prop-gen-level))
       (mtime-low (cl-weave:gen-integer :min 0 :max #x7ffffffe))
       (mtime-high (%prop-gen-below 2))
       (name (%prop-gen-header-string))
       (comment (%prop-gen-header-string)))
    (let* ((input (%prop-shape-octets shape))
           (mtime (+ mtime-low (* mtime-high #x80000000)))
           (encoded (gzip-encode input :level level :mtime mtime
                                       :filename name :comment comment))
           (trailer (- (length encoded) 8)))
      (multiple-value-bind (decoded headers) (gzip-decode encoded)
        (assert (equalp input decoded))
        (assert (= 1 (length headers)))
        (let ((header (first headers)))
          (assert (= mtime (gzip-member-header-mtime header)))
          (assert (equalp (%prop-string-octets name)
                          (gzip-member-header-fname header)))
          (assert (equalp (%prop-string-octets comment)
                          (gzip-member-header-fcomment header)))))
      (assert (= (%prop-crc32 input) (%prop-u32-le encoded trailer)))
      (assert (= (length input) (%prop-u32-le encoded (+ trailer 4))))))

  (cl-weave:it-property "gzip-encode stores a modification time of 32 bits and rejects any other integer"
      ((shape (%prop-gen-shape :max-length 60))
       (raw (cl-weave:gen-integer :min 0 :max #x7ffffffe))
       (pick (%prop-gen-below 7))
       (edge (%prop-gen-below 5)))
    (let* ((input (%prop-shape-octets shape))
           ;; The four values around the limits half the time, then values
           ;; below, inside and above the range.
           (mtime (if (< edge 4)
                      (nth edge '(-1 0 4294967295 4294967296))
                      (ecase pick
                        (0 raw)
                        (1 (+ raw #x80000000))
                        (2 (- -1 raw))
                        (3 (+ 4294967296 raw))
                        (4 (+ (expt 2 40) raw))
                        (5 (- raw (expt 2 64)))
                        (6 (* (1+ raw) 4294967297)))))
           (valid (<= 0 mtime 4294967295)))
      (if valid
          (let ((encoded (gzip-encode input :mtime mtime)))
            (assert (= mtime (gzip-member-header-mtime (gzip-member-header-at encoded))))
            (assert (= mtime (%prop-u32-le encoded 4)))
            (assert (equalp encoded (gzip-compress input :mtime mtime))))
          (let ((condition (%prop-expect-error 'type-error
                                               (lambda () (gzip-encode input :mtime mtime)))))
            (assert (eql mtime (type-error-datum condition)))
            (assert (subtypep '(unsigned-byte 32) (type-error-expected-type condition)))))))

  (cl-weave:it-property "CRC-32 and Adler-32 match their bitwise definitions"
      ((shape (%prop-gen-shape)))
    (let ((input (%prop-shape-octets shape)))
      (assert (= (%prop-crc32 input) (crc32 input)))
      (assert (= (%prop-adler32 input) (adler32 input)))))

  (cl-weave:it "round-trips every container for every length to 40 and across block and window boundaries"
    (dolist (size (append (loop for size from 0 to 40 collect size)
                          '(257 258 259 32767 32768 32769 65535 65536 65537 131071 131072)))
      (dolist (kind *prop-shape-kinds*)
        (let ((input (%prop-octets kind size size)))
          (dolist (level '(0 1 4 9))
            (dolist (container '(:raw :gzip :zlib))
              (assert (equalp input (%prop-decode
                                     container
                                     (%prop-encode container input level)))
                      () "~S ~S size ~D level ~D" container kind size level)))))))

  (cl-weave:it-property "level 0 emits stored blocks of at most 65535 octets"
      ((shape (%prop-gen-shape)))
    (let* ((input (%prop-shape-octets shape))
           (size (length input)))
      (assert (= (length (deflate input :level 0))
                 (+ size (* 5 (max 1 (ceiling size 65535))))))))

  (cl-weave:it-property "a repeated octet compresses far below its length"
      ((size (cl-weave:gen-integer :min 1024 :max 8192))
       (value (%prop-gen-below 256))
       (level (cl-weave:gen-map #'1+ (%prop-gen-below 9))))
    (let* ((input (make-array size :element-type '(unsigned-byte 8)
                                   :initial-element value))
           (raw (deflate input :level level)))
      (assert (< (length raw) (floor size 8)) ()
              "~D octets compressed to ~D" size (length raw))))

  (cl-weave:it-property "TRUNCATE-AT returns the prefix and NIL consumed once reached"
      ((shape (%prop-gen-shape))
       (level (%prop-gen-level))
       (limit (cl-weave:gen-integer :min 0 :max 4300)))
    (let* ((input (%prop-shape-octets shape))
           (raw (deflate input :level level)))
      (multiple-value-bind (prefix consumed) (inflate raw :truncate-at limit)
        (assert (equalp (subseq input 0 (min limit (length input))) prefix))
        (if (<= limit (length input))
            (assert (null consumed))
            (assert (= consumed (length raw))))))))

(cl-weave:describe "cl-deflate-kit gzip position contracts"
  (cl-weave:it-property "the header end is absolute and a short :end is rejected"
      ((junk-length (cl-weave:gen-integer :min 0 :max 16))
       (shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (name (%prop-gen-header-string))
       (comment (%prop-gen-header-string)))
    (let* ((input (%prop-shape-octets shape))
           (junk (%prop-octets :random junk-length junk-length))
           (data (%prop-concat junk
                               (gzip-encode input :level level :filename name
                                                  :comment comment)))
           (end-of-header (+ junk-length (%prop-gzip-header-length name comment))))
      (multiple-value-bind (header next)
          (gzip-member-header-at data :start junk-length)
        (assert (gzip-member-header-p header))
        (assert (equalp (%prop-string-octets name)
                        (gzip-member-header-fname header)))
        (assert (equalp (%prop-string-octets comment)
                        (gzip-member-header-fcomment header)))
        (assert (= end-of-header next))
        ;; NEXT is where the DEFLATE data starts: the gzip trailer is 8 octets.
        (assert (equalp input (inflate data :start next
                                            :end (- (length data) 8)))))
      (assert (= end-of-header
                 (nth-value 1 (gzip-member-header-at
                               data :start junk-length :end end-of-header))))
      (loop for end from junk-length below end-of-header
            do (%prop-expect-error
                'invalid-container-error
                (lambda ()
                  (gzip-member-header-at data :start junk-length :end end))))))

  (cl-weave:it-property "gzip-decode-prefix reports bounded prefixes and absolute member ends"
      ((junk-length (cl-weave:gen-integer :min 0 :max 16))
       (first-shape (%prop-gen-shape))
       (second-shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (name (%prop-gen-header-string))
       (bound (cl-weave:gen-integer :min 0 :max 320)))
    (let* ((first-input (%prop-shape-octets first-shape))
           (second-input (%prop-shape-octets second-shape))
           (first-member (gzip-encode first-input :level level :filename name))
           (second-member (gzip-encode second-input :level level))
           (junk (%prop-octets :random junk-length junk-length))
           (data (%prop-concat junk first-member second-member))
           (size (length first-input))
           (after-first (+ junk-length (length first-member))))
      (dolist (max-output (remove-duplicates
                           (remove-if #'minusp
                                      (list bound 0 1 (1- size) size (1+ size)
                                            (+ size 2)))))
        (multiple-value-bind (prefix header next)
            (gzip-decode-prefix data :start junk-length :max-output max-output)
          (assert (gzip-member-header-p header))
          (assert (equalp (%prop-string-octets name)
                          (gzip-member-header-fname header)))
          (if (<= max-output size)
              (progn
                (assert (equalp (subseq first-input 0 max-output) prefix))
                (assert (null next)))
              (progn
                (assert (equalp first-input prefix))
                (assert (= after-first next))))))
      ;; Chaining each returned position decodes every member in turn.
      (multiple-value-bind (decoded header next)
          (gzip-decode-prefix data :start junk-length
                                   :max-output (+ size 1))
        (declare (ignore header))
        (assert (equalp first-input decoded))
        (multiple-value-bind (decoded-second header-second next-second)
            (gzip-decode-prefix data :start next
                                     :max-output (1+ (length second-input)))
          (assert (gzip-member-header-p header-second))
          (assert (equalp second-input decoded-second))
          (assert (= (length data) next-second))))))

  (cl-weave:it-property "gzip-decode-prefix validates the trailer only when the member ends before the bound"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (trailer-index (%prop-gen-below 8))
       (mask (cl-weave:gen-integer :min 1 :max 255)))
    (let* ((input (%prop-shape-octets shape))
           (encoded (gzip-encode input :level level))
           (damaged (%prop-corrupt encoded
                                   (+ (- (length encoded) 8) trailer-index)
                                   mask)))
      (%prop-expect-error
       (if (< trailer-index 4) 'checksum-error 'invalid-container-error)
       (lambda () (gzip-decode-prefix damaged :max-output (1+ (length input)))))
      (when (plusp (length input))
        (assert (equalp input (gzip-decode-prefix damaged
                                                  :max-output (length input))))))))
