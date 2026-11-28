(in-package #:deflate-kit/test)

;;; gzip and zlib framing specs.  Members and streams are assembled by the
;;; reference builders in oracles.lisp around reference DEFLATE bodies, so the
;;; decoders are checked against the RFC 1952 and RFC 1950 layouts directly.

(defun %ref-text-octets (rng size)
  "SIZE non-zero octets, or NIL when SIZE is negative (the field is absent)."
  (and (>= size 0)
       (let ((octets (%ref-random-octets rng size)))
         (map-into octets (lambda (octet) (1+ (mod octet 255))) octets))))

(defun %ref-random-member (rng &key fname fcomment)
  "A gzip member around a fresh random reference body.  Return the member and
its decoded octets."
  (let* ((blocks (%ref-random-deflate-blocks (funcall rng 65535)
                                             (1+ (funcall rng 4))))
         (input (%ref-deflate-output blocks)))
    (values (%ref-gzip-member (%ref-deflate blocks) input
                              :fname fname :fcomment fcomment)
            input)))

(cl-weave:describe "cl-deflate-kit gzip member headers"
  (cl-weave:it-property "every optional header field decodes to the octets that were written"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (ftext (%prop-gen-below 2))
       (mtime-low (cl-weave:gen-integer :min 0 :max #x7ffffffe))
       (mtime-high (%prop-gen-below 2))
       (xfl (%prop-gen-below 256))
       (os (%prop-gen-below 256))
       (extra-size (cl-weave:gen-integer :min -1 :max 299))
       (name-size (cl-weave:gen-integer :min -1 :max 299))
       (comment-size (cl-weave:gen-integer :min -1 :max 299))
       (with-crc (%prop-gen-below 2)))
    (let* ((rng (%ref-rng seed))
           (blocks (%ref-random-deflate-blocks seed block-count))
           (input (%ref-deflate-output blocks))
           (mtime (+ mtime-low (* mtime-high #x80000000)))
           (fextra (and (>= extra-size 0) (%ref-random-octets rng extra-size)))
           (fname (%ref-text-octets rng name-size))
           (fcomment (%ref-text-octets rng comment-size))
           (crc-p (= with-crc 1))
           (member (%ref-gzip-member (%ref-deflate blocks) input
                                     :flags-extra ftext :mtime mtime :xfl xfl
                                     :os os :fextra fextra :fname fname
                                     :fcomment fcomment :fhcrc crc-p))
           (before-crc (+ 10 (if fextra (+ 2 (length fextra)) 0)
                          (if fname (1+ (length fname)) 0)
                          (if fcomment (1+ (length fcomment)) 0))))
      (multiple-value-bind (decoded headers) (gzip-decode member)
        (assert (equalp input decoded))
        (assert (= 1 (length headers)))
        (let ((header (first headers)))
          (assert (gzip-member-header-p header))
          (assert (= (logior ftext (if crc-p 2 0) (if fextra 4 0) (if fname 8 0)
                             (if fcomment 16 0))
                     (gzip-member-header-flags header)))
          (assert (= mtime (gzip-member-header-mtime header)))
          (assert (= xfl (gzip-member-header-xfl header)
                     (gzip-member-header-extra-flags header)))
          (assert (= os (gzip-member-header-os header)
                     (gzip-member-header-operating-system header)))
          ;; NIL means absent; an empty vector means present and empty.
          (assert (equalp fextra (gzip-member-header-fextra header)))
          (assert (equalp fextra (gzip-member-header-extra header)))
          (assert (equalp fname (gzip-member-header-fname header)))
          (assert (equalp fcomment (gzip-member-header-fcomment header)))
          (assert (equal (and crc-p (logand (%prop-crc32 (subseq member 0 before-crc))
                                            #xffff))
                         (gzip-member-header-fhcrc header)))))
      (assert (= (+ before-crc (if crc-p 2 0))
                 (nth-value 1 (gzip-member-header-at member))))
      ;; A wrong header CRC is a checksum error, from both entry points.
      (when crc-p
        (let ((damaged (%ref-gzip-member (%ref-deflate blocks) input
                                         :flags-extra ftext :mtime mtime :xfl xfl
                                         :os os :fextra fextra :fname fname
                                         :fcomment fcomment :fhcrc :corrupt)))
          (%prop-expect-error 'checksum-error (lambda () (gzip-decode damaged)))
          (%prop-expect-error 'checksum-error
                              (lambda () (gzip-member-header-at damaged)))))
      ;; An FEXTRA length that runs past the input is a framing error.
      (when fextra
        (%prop-expect-error
         'invalid-container-error
         (lambda ()
           (gzip-decode (%ref-gzip-member (%ref-deflate blocks) input
                                          :fextra fextra
                                          :xlen (min 65535 (length member)))))))))

  (cl-weave:it-property "a reserved header flag is a container error"
      ((seed (%gen-seed))
       (reserved (%prop-gen-below 3))
       (ftext (%prop-gen-below 2)))
    (let* ((rng (%ref-rng seed))
           (member (%ref-random-member rng))
           (flag (ash #x20 reserved))
           (damaged (copy-seq member)))
      (setf (aref damaged 3) (logior flag ftext))
      (%prop-expect-error 'invalid-container-error
                          (lambda () (gzip-decode damaged :unbounded t)))
      (%prop-expect-error 'invalid-container-error
                          (lambda () (gzip-member-header-at damaged))))))

(cl-weave:describe "cl-deflate-kit gzip trailing padding"
  (cl-weave:it-property "zero padding after a member is accepted only on request"
      ((seed (%gen-seed))
       (member-count (cl-weave:gen-integer :min 1 :max 3))
       (padding (cl-weave:gen-integer :min 1 :max 9)))
    (let* ((rng (%ref-rng seed))
           (members nil) (inputs nil))
      (dotimes (index member-count)
        (multiple-value-bind (member input) (%ref-random-member rng)
          (push member members)
          (push input inputs)))
      (let* ((joined (apply #'%prop-concat (reverse members)))
             (expected (apply #'%prop-concat (reverse inputs)))
             (padded (%prop-concat joined (make-array padding
                                                      :element-type '(unsigned-byte 8)
                                                      :initial-element 0))))
        (multiple-value-bind (decoded headers)
            (gzip-decode padded :allow-trailing-padding t)
          (assert (equalp expected decoded))
          (assert (= member-count (length headers))))
        (assert (equalp expected (gzip-decode joined :allow-trailing-padding t)))
        (%prop-expect-error 'invalid-container-error
                            (lambda () (gzip-decode padded)))
        (%prop-expect-error 'invalid-container-error
                            (lambda () (gzip-decode padded :unbounded t))))))

  (cl-weave:it-property "padding is rejected between members, before the first, and when mixed with data"
      ((seed (%gen-seed))
       (zeros (cl-weave:gen-integer :min 0 :max 4))
       (byte (%prop-gen-below 255))
       (tail (cl-weave:gen-integer :min 0 :max 6)))
    (let* ((rng (%ref-rng seed))
           (first-member (%ref-random-member rng))
           (second-member (%ref-random-member rng))
           ;; Any non-zero octet that is not the gzip signature's first octet.
           (stray (let ((value (1+ byte))) (if (= value #x1f) #x20 value)))
           (zero-run (make-array (max zeros 1) :element-type '(unsigned-byte 8)
                                               :initial-element 0))
           (junk (%prop-concat (make-array zeros :element-type '(unsigned-byte 8)
                                                 :initial-element 0)
                               (%ref-octets stray)
                               (%ref-random-octets rng tail))))
      (flet ((rejected (data)
               (%prop-expect-error
                'invalid-container-error
                (lambda () (gzip-decode data :allow-trailing-padding t)))))
        ;; Zero octets between two members are not trailing padding.
        (rejected (%prop-concat first-member zero-run second-member))
        ;; Padding is allowed only after at least one member has decoded.
        (rejected zero-run)
        (rejected (%prop-concat zero-run first-member))
        ;; Non-zero data, with or without leading zeros, after a member.
        (rejected (%prop-concat first-member junk))
        (rejected (%prop-concat first-member second-member junk))
        (rejected (%ref-octets))))))

(cl-weave:describe "cl-deflate-kit gzip aggregate limit"
  (cl-weave:it "applies the default 16 MiB limit to all members together"
    ;; Single point: the default limit is one constant, and probing it needs
    ;; 16 MiB of output.
    (let* ((limit (* 16 1024 1024))
           (large (make-array limit :element-type '(unsigned-byte 8)
                                    :initial-element 65))
           (members (%prop-concat (gzip-encode large) (gzip-encode #(66)))))
      (assert (equalp large (gzip-decode (gzip-encode large))))
      ;; The second member's first octet is the first one past the limit.
      (let ((condition (%prop-expect-error 'inflate-size-limit-exceeded
                                           (lambda () (gzip-decode members)))))
        (assert (= limit (deflate-output-limit-limit condition)))
        (assert (= (1+ limit) (inflate-error-observed condition))))
      (assert (= (1+ limit) (length (gzip-decode members :unbounded t)))))))

(cl-weave:describe "cl-deflate-kit zlib headers"
  (cl-weave:it-property "zlib-encode writes a valid RFC 1950 header for the level"
      ((shape (%prop-gen-shape :max-length 200))
       (level (%prop-gen-level)))
    (let* ((stream (zlib-encode (%prop-shape-octets shape) :level level))
           (cmf (aref stream 0)) (flg (aref stream 1)))
      (assert (= #x78 cmf))
      (assert (zerop (mod (+ (* cmf 256) flg) 31)))
      (assert (zerop (logand flg #x20)))
      (assert (= (cond ((<= level 1) 0) ((<= level 5) 1) ((= level 6) 2) (t 3))
                 (ash flg -6)))))

  (cl-weave:it-property "a zlib window code accepts exactly the distances that fit it"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (pick (%prop-gen-below 3))
       (cinfo (%prop-gen-below 8))
       (flevel (%prop-gen-below 4)))
    (let* ((blocks (%ref-random-deflate-blocks seed block-count))
           (input (%ref-deflate-output blocks))
           (farthest (%ref-max-distance blocks))
           ;; The smallest window code that fits FARTHEST, or one smaller.
           (fitting (min 7 (max 0 (- (integer-length (max 0 (1- farthest))) 8))))
           (code (ecase pick
                   (0 cinfo)
                   (1 fitting)
                   (2 (max 0 (1- fitting)))))
           (stream (%ref-zlib-stream (%ref-deflate blocks) input
                                     :cinfo code :flevel flevel)))
      (if (<= farthest (ash 256 code))
          (assert (equalp input (zlib-decode stream)) ()
                  "distance ~D should fit window code ~D" farthest code)
          (let ((condition (%prop-expect-error 'inflate-invalid-data
                                               (lambda () (zlib-decode stream)))))
            (assert (eq :distance-before-output (inflate-error-reason condition)))))))

  (cl-weave:it-property "a zlib header is accepted exactly when method, window and dictionary flag allow"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (method (%prop-gen-below 16))
       (cinfo (%prop-gen-below 16))
       (flevel (%prop-gen-below 4))
       (fdict (%prop-gen-below 2))
       (wrong-check (cl-weave:gen-integer :min 0 :max 254)))
    ;; Distances stay within the smallest window, 256 octets, so the window
    ;; code alone decides whether the header is acceptable.
    (let* ((blocks (%ref-random-deflate-blocks seed block-count :max-distance 200))
           (input (%ref-deflate-output blocks))
           (stream (%ref-zlib-stream (%ref-deflate blocks) input
                                     :method method :cinfo cinfo :flevel flevel
                                     :fdict (= fdict 1))))
      (cond ((or (/= method 8) (> cinfo 7))
             (let ((condition (%prop-expect-error
                               'invalid-container-error
                               (lambda () (zlib-decode stream)))))
               (assert (not (typep condition 'unsupported-container-error)))))
            ((= fdict 1)
             ;; A preset dictionary is refused only after the header is valid.
             (%prop-expect-error 'unsupported-container-error
                                 (lambda () (zlib-decode stream))))
            (t (assert (equalp input (zlib-decode stream)))))
      ;; A check value that breaks the multiple-of-31 rule invalidates FLG.
      (let ((damaged (copy-seq stream))
            (candidate wrong-check))
        (loop while (zerop (mod (+ (* (aref stream 0) 256) candidate) 31))
              do (setf candidate (mod (1+ candidate) 256)))
        (setf (aref damaged 1) candidate)
        (let ((condition (%prop-expect-error 'invalid-container-error
                                             (lambda () (zlib-decode damaged)))))
          (assert (not (typep condition 'unsupported-container-error))))))))

(cl-weave:describe "cl-deflate-kit container error messages"
  (cl-weave:it-property "a container error has a message that matches its report and names its reason"
      ((shape (%prop-gen-shape :max-length 120))
       (level (%prop-gen-level))
       (kind (%prop-gen-below 5))
       (cut (cl-weave:gen-integer :min 0 :max 40))
       (id (cl-weave:gen-integer :min 1 :max 255)))
    (let* ((input (%prop-shape-octets shape))
           (gzip (gzip-encode input :level level))
           (zlib (zlib-encode input :level level))
           (blocks (list (list :raw (%ref-octets 1 2 3))))
           (condition
             (%prop-expect-error
              'invalid-container-error
              (ecase kind
                ;; A gzip member or zlib stream cut inside its framing.
                (0 (lambda () (gzip-decode (subseq gzip 0 (mod cut 10)))))
                (1 (lambda () (zlib-decode (subseq zlib 0 (mod cut 6)))))
                ;; A damaged gzip signature.
                (2 (lambda () (gzip-decode (%prop-corrupt gzip 0 (1+ (mod id 255))))))
                ;; Unsupported containers: a zlib preset dictionary and a
                ;; Zstandard frame that names a dictionary.
                (3 (lambda () (zlib-decode (%ref-zlib-stream (%ref-deflate nil) input
                                                             :fdict t))))
                (4 (lambda ()
                     (zstd-decode (%ref-zstd-frame blocks :dictionary-id-bytes 1
                                                          :dictionary-id id)))))))
           (message (deflate-error-message condition)))
      (assert (stringp message))
      (assert (string= message (princ-to-string condition)))
      (assert (search (princ-to-string (deflate-error-reason condition)) message))
      (assert (search (princ-to-string (deflate-error-format condition)) message))
      (assert (eq (> kind 2) (typep condition 'unsupported-container-error)))
      ;; A message given explicitly takes precedence over the report.
      (let ((given (format nil "given ~D" id)))
        (assert (string= given
                         (deflate-error-message
                          (make-condition (type-of condition)
                                          :message given
                                          :format (deflate-error-format condition)
                                          :reason (deflate-error-reason condition)))))))))
