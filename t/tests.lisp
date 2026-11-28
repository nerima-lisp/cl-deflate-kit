(in-package #:deflate-kit/test)

;;; Raw DEFLATE, streaming, gzip and zlib specs that compare the decoders with
;;; the reference constructions in oracles.lisp, plus the option contracts.

(defun %ref-literal-tokens (octets)
  (map 'list (lambda (octet) (list :lit octet)) octets))

(defun %gen-seed () (cl-weave:gen-integer :min 0 :max 65534))

(defun %gen-block-count () (cl-weave:gen-integer :min 1 :max 7))

(defun %write-octets (pathname octets)
  (with-open-file (stream pathname :direction :output :if-exists :supersede
                          :element-type '(unsigned-byte 8))
    (write-sequence octets stream)))

(defun %read-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((output (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence output stream)
      output)))

(cl-weave:describe "cl-deflate-kit raw DEFLATE against reference streams"
  (cl-weave:it "decodes the published fixed-Huffman vector for hello and agrees with the reference encoder"
    ;; Single point: RFC 1951 section 3.2.6 fixed codes for five literals.
    (let ((vector (%ref-octets 203 72 205 201 201 7 0))
          (hello (%prop-string-octets "hello")))
      (assert (equalp hello (inflate vector)))
      (assert (equalp vector
                      (%ref-deflate (list (list :fixed
                                                (%ref-literal-tokens hello))))))
      (multiple-value-bind (prefix consumed)
          (inflate vector :truncate-at 4)
        (assert (equalp (%prop-string-octets "hell") prefix))
        (assert (null consumed)))))

  (cl-weave:it-property "inflate decodes every stored and fixed-Huffman stream built from the RFC definitions"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (size-hint (cl-weave:gen-integer :min 0 :max 600))
       (truncate-at (cl-weave:gen-integer :min 0 :max 520)))
    (let* ((blocks (%ref-random-deflate-blocks seed block-count))
           (expected (%ref-deflate-output blocks))
           (stream (%ref-deflate blocks)))
      ;; SIZE-HINT reserves capacity and never changes the result.
      (multiple-value-bind (decoded consumed) (inflate stream :size-hint size-hint)
        (assert (equalp expected decoded))
        (assert (= consumed (length stream))))
      (multiple-value-bind (prefix consumed) (inflate stream :truncate-at truncate-at)
        (assert (equalp (subseq expected 0 (min truncate-at (length expected)))
                        prefix))
        (if (<= truncate-at (length expected))
            (assert (null consumed))
            (assert (= consumed (length stream)))))))

  (cl-weave:it-property "inflate accepts a distance exactly when it fits the window"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (choice (%prop-gen-below 5)))
    (let* ((blocks (%ref-random-deflate-blocks seed block-count))
           (expected (%ref-deflate-output blocks))
           (stream (%ref-deflate blocks))
           (farthest (%ref-max-distance blocks))
           (window (max 256 (min 32768
                                 (ecase choice
                                   (0 (1- farthest)) (1 farthest) (2 (1+ farthest))
                                   (3 256) (4 32768))))))
      (if (<= farthest window)
          (assert (equalp expected (inflate stream :window-size window)) ()
                  "Distance ~D should fit window ~D." farthest window)
          (let ((condition (%prop-expect-error
                            'inflate-invalid-data
                            (lambda () (inflate stream :window-size window)))))
            (assert (eq :distance-before-output (inflate-error-reason condition)))
            (assert (> (inflate-error-detail condition) window))))))

  (cl-weave:it-property "literal-only streams hit an output limit at exactly the first excess octet"
      ((seed (%gen-seed))
       (block-count (%gen-block-count))
       (limit (cl-weave:gen-integer :min 0 :max 400)))
    (let* ((blocks (%ref-random-deflate-blocks seed block-count :literal-only t))
           (expected (%ref-deflate-output blocks))
           (stream (%ref-deflate blocks))
           (size (length expected)))
      (dolist (bound (remove-duplicates (list limit 0 (max 0 (1- size)) size
                                              (1+ size))))
        (dolist (key '(:max-output-bytes :max-output))
          (if (>= bound size)
              (assert (equalp expected (inflate stream key bound)))
              (let ((condition (%prop-expect-error
                                'inflate-size-limit-exceeded
                                (lambda () (inflate stream key bound)))))
                (assert (= bound (deflate-output-limit-limit condition)))
                (assert (= (1+ bound) (inflate-error-observed condition)))
                (assert (eq :output-limit (inflate-error-reason condition)))))))))

  (cl-weave:it-property "a stored block whose length check fails, and a reserved block type, are rejected"
      ((length (%prop-gen-below 65536))
       (delta (cl-weave:gen-integer :min 1 :max 65535)))
    (let ((nlen (logxor #xffff length)))
      ;; Any NLEN other than the complement of LEN is a length mismatch.
      (let ((condition (%prop-expect-error
                        'inflate-invalid-data
                        (lambda ()
                          (inflate (%ref-octets-from-list
                                    (append (list 1)
                                            (%ref-u16-le length)
                                            (%ref-u16-le
                                             (logxor nlen delta)))))))))
        (assert (eq :stored-length-mismatch (inflate-error-reason condition))))
      ;; BTYPE 3 is reserved whatever follows it.
      (let ((condition (%prop-expect-error
                        'inflate-invalid-data
                        (lambda ()
                          (inflate (%ref-octets (logior 7 (ash (logand length 31) 3))
                                                (ldb (byte 8 8) length)))))))
        (assert (eq :reserved-block-type (inflate-error-reason condition)))))))

(cl-weave:describe "cl-deflate-kit condition reports"
  (cl-weave:it "prints a report for each condition class the library signals, naming the byte when it has one"
    ;; Finite domain: one instance of each condition class.
    (let* ((input (%prop-octets :text 3 40))
           (frame (%ref-zstd-frame (list (list :raw (%prop-octets :text 4 10)))))
           (damaged-gzip (let ((encoded (gzip-encode input)))
                           (%prop-corrupt encoded (- (length encoded) 8) 1)))
           (damaged-zlib (let ((encoded (zlib-encode input)))
                           (%prop-corrupt encoded (1- (length encoded)) 1)))
           (deflater (make-deflater)))
      (deflater-finish deflater)
      (dolist (call (list
                     (lambda () (inflate (%ref-octets 7 0)))
                     (lambda () (inflate (deflate input) :max-output 1))
                     (lambda () (gzip-decode (%ref-octets)))
                     (lambda () (zlib-decode (%ref-zlib-stream (%ref-deflate nil) input :fdict t)))
                     (lambda () (deflate input :level 10))
                     (lambda () (deflater-write deflater input))
                     (lambda () (deflate input :raw nil))
                     (lambda () (gzip-decode damaged-gzip))
                     (lambda () (zlib-decode damaged-zlib))
                     (lambda () (zstd-decode (%ref-zstd-frame
                                              (list (list :raw (%prop-octets :text 4 10)))
                                              :checksum t :corrupt-checksum 1)))
                     (lambda () (zstd-decode (%ref-octets)))
                     (lambda () (zstd-decode frame :max-output-bytes 1))
                     (lambda () (zstd-decode frame :max-input-bytes 1))
                     (lambda () (zstd-decode (%ref-octets 1 2 3)))
                     (lambda () (brotli-decode (%ref-octets 0)))
                     (lambda () (brotli-decode (%ref-brotli-stream 16 (list (list :data input)))
                                               :max-output-bytes 1))
                     (lambda () (let ((stream (make-brotli-stream :max-input-bytes 1)))
                                  (brotli-stream-push stream input)))))
        (let* ((condition (%prop-expect-error 'deflate-error call))
               (report (princ-to-string condition))
               (position (deflate-error-position condition)))
          (assert (plusp (length report)))
          ;; Container errors carry a reason instead of a message, so only
          ;; the checksum error is asked for one.
          (when (typep condition 'checksum-error)
            (assert (stringp (deflate-error-message condition))))
          (when position
            (assert (search (format nil "byte ~D" position) report) ()
                    "~S report ~S omits its position" (type-of condition) report)))))))

(cl-weave:describe "cl-deflate-kit checksum error reports"
  (cl-weave:it-property "a checksum failure prints as Invalid <FORMAT> checksum (expected X, got Y)"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (container (%prop-gen-pick '(:gzip :zlib)))
       (index (%prop-gen-below 4))
       (mask (cl-weave:gen-integer :min 1 :max 255)))
    (let* ((input (%prop-shape-octets shape))
           (encoded (%prop-encode container input level))
           (gzip-p (eq container :gzip))
           (trailer (- (length encoded) (if gzip-p 8 4)))
           (damaged (%prop-corrupt encoded (+ trailer index) mask))
           ;; The stored value is little-endian in gzip and big-endian in zlib.
           (stored (loop for offset below 4
                         sum (ash (aref damaged (+ trailer offset))
                                  (* 8 (if gzip-p offset (- 3 offset))))))
           (actual (if gzip-p (%prop-crc32 input) (%prop-adler32 input)))
           (condition (%prop-expect-error 'checksum-error
                                          (lambda () (%prop-decode container damaged)))))
      (assert (string= (format nil "Invalid ~A checksum (expected ~8,'0X, got ~8,'0X)"
                               (if gzip-p "GZIP" "ZLIB") stored actual)
                       (princ-to-string condition)))
      (assert (eq container (deflate-error-format condition)))
      (assert (stringp (deflate-error-reason condition)))
      (assert (stringp (deflate-error-message condition))))))

(cl-weave:describe "cl-deflate-kit option contracts"
  (cl-weave:it "rejects the unsupported deflate options and flush modes"
    ;; Finite domain: each keyword combination the API refuses.
    (let ((input (%prop-octets :text 1 40)))
      (%prop-expect-error 'deflate-error (lambda () (deflate input :raw nil)))
      (%prop-expect-error 'deflate-error (lambda () (deflate input :sync-flush t)))
      (%prop-expect-error 'deflate-error
                          (lambda () (deflater-flush (make-deflater) :sync nil)))))

  (cl-weave:it-property "compression levels outside 0 through 9 are rejected by every encoder"
      ((raw-level (cl-weave:gen-integer :min -50 :max 60)))
    (let* ((level (if (<= 0 raw-level 9) (+ raw-level 10) raw-level))
           (input (%prop-octets :text level 20)))
      (dolist (bad (list level (+ level 0.5) (format nil "~D" level) :fast nil))
        (dolist (call (list (lambda () (deflate input :level bad))
                            (lambda () (make-deflater :level bad))
                            (lambda () (make-deflate-stream :level bad))))
          (let ((condition (%prop-expect-error 'invalid-compression-level call)))
            (assert (equal bad (invalid-compression-level-level condition))))))
      (dolist (call (list (lambda () (gzip-encode input :level level))
                          (lambda () (zlib-encode input :level level))))
        (%prop-expect-error 'invalid-compression-level call))))

  (cl-weave:it-property "characters above 255 are rejected as data and as gzip header text"
      ((code (cl-weave:gen-integer :min 256 :max 1114110))
       (prefix (cl-weave:gen-integer :min 0 :max 12)))
    (let ((text (concatenate 'string (make-string prefix :initial-element #\a)
                             (string (code-char (min code 1114110))))))
      (dolist (call (list (lambda () (deflate text))
                          (lambda () (gzip-encode text))
                          (lambda () (zlib-encode text))
                          (lambda () (gzip-encode #(1) :filename text))
                          (lambda () (gzip-encode #(1) :comment text))))
        (%prop-expect-error 'type-error call))))

  (cl-weave:it-property "header text containing a NUL is rejected before encoding"
      ((prefix (cl-weave:gen-integer :min 0 :max 12))
       (suffix (cl-weave:gen-integer :min 0 :max 12))
       (field (%prop-gen-below 2)))
    (let ((text (concatenate 'string (make-string prefix :initial-element #\a)
                             (string (code-char 0))
                             (make-string suffix :initial-element #\b))))
      (%prop-expect-error
       'invalid-container-error
       (lambda ()
         (if (zerop field)
             (gzip-encode #(1) :filename text)
             (gzip-encode #(1) :comment text))))))

  (cl-weave:it-property "inflate reports an invalid option with the matching reason and does not for a valid one"
      ((seed (%gen-seed))
       (option (%prop-gen-below 6))
       (raw (cl-weave:gen-integer :min -300 :max 40000))
       (kind (%prop-gen-below 6))
       (edge (%prop-gen-below 10))
       (other (cl-weave:gen-integer :min 0 :max 5000)))
    (let* ((blocks (%ref-random-deflate-blocks seed 3 :max-distance 200))
           (expected (%ref-deflate-output blocks))
           (stream (%ref-deflate blocks))
           ;; Boundaries of the documented ranges, then values near them, then
           ;; values over the whole range of window sizes.
           (n (cond ((< edge 9) (nth edge '(-1 0 1 255 256 257 32767 32768 32769)))
                    ((evenp raw) (- (mod raw 700) 300))
                    (t raw)))
           ;; Integers, plus a float, a string and a keyword, which are never valid.
           (value (ecase kind
                    ((0 1 2) n) (3 (+ n 0.5)) (4 (format nil "~D" n)) (5 :bad)))
           (nonnegative (and (integerp value) (>= value 0)))
           (start (- (mod raw (+ (length stream) 9)) 4))
           (end (if (zerop (mod other 4))
                    nil
                    (- (mod other (+ (length stream) 9)) 4))))
      (flet ((reason-of (thunk)
               ;; The reason when THUNK signals invalid data, else NIL.  Any
               ;; other outcome must be a library error: a valid option may
               ;; still hit a limit or find the stream malformed.
               (let ((condition (%prop-condition thunk)))
                 (assert (or (null condition) (typep condition 'deflate-error)) ()
                         "Unexpected ~S: ~A" (type-of condition) condition)
                 (and (typep condition 'inflate-invalid-data)
                      (inflate-error-reason condition)))))
        (ecase option
          (0 (let ((reason (reason-of (lambda () (inflate stream :max-output-bytes value)))))
               (if nonnegative
                   (assert (null reason))
                   (assert (eq :invalid-output-limit reason)))))
          (1 (let ((reason (reason-of (lambda () (inflate stream :truncate-at value)))))
               (if nonnegative
                   (assert (null reason))
                   (assert (eq :invalid-truncate-at reason)))))
          (2 (let ((reason (reason-of (lambda () (inflate stream :size-hint value)))))
               (if nonnegative
                   (assert (null reason))
                   (assert (eq :invalid-size-hint reason)))))
          (3 (let ((reason (reason-of (lambda () (inflate stream :window-size value)))))
               (if (and (integerp value) (<= 256 value 32768))
                   (assert (null reason))
                   (assert (eq :invalid-window-size reason)))))
          (4 (let ((reason (reason-of (lambda () (make-inflate-stream :max-output value)))))
               (if nonnegative
                   (assert (null reason))
                   (assert (eq :invalid-output-limit reason)))))
          (5 (let ((reason (reason-of (lambda () (inflate stream :start start :end end))))
                   (valid (<= 0 start (or end (length stream)) (length stream))))
               (if valid
                   (assert (not (eq :invalid-input-range reason)))
                   (assert (eq :invalid-input-range reason)))))))
      (assert (equalp expected (inflate stream)))))

  (cl-weave:it-property "inflate rejects an input that is not a vector of octets, and accepts every vector of octets"
      ((items (cl-weave:gen-list (cl-weave:gen-integer :min -3 :max 301)
                                 :min-length 0 :max-length 6))
       (kind (%prop-gen-below 3)))
    (let* ((input (ecase kind
                    (0 (coerce items 'simple-vector))
                    (1 (format nil "~{~A~}" items))
                    (2 items)))
           ;; A vector all of whose elements are octets, vacuously so when
           ;; empty; strings hold characters and lists are not vectors.
           (octets-p (and (vectorp input)
                          (every (lambda (item) (and (integerp item) (<= 0 item 255)))
                                 input)))
           (condition (%prop-condition (lambda () (inflate input)))))
      (assert (or (null condition) (typep condition 'deflate-error)))
      (if octets-p
          ;; Even a stream the decoder then finds malformed is not an input-type error.
          (assert (not (and (typep condition 'inflate-invalid-data)
                            (eq :invalid-input-type (inflate-error-reason condition)))))
          (assert (and (typep condition 'inflate-invalid-data)
                       (eq :invalid-input-type (inflate-error-reason condition)))))))

  (cl-weave:it-property "UNBOUNDED cannot be combined with any output limit"
      ((value (cl-weave:gen-integer :min 0 :max 5000))
       (key (%prop-gen-pick '(:max-output-bytes :max-output))))
    (let ((stream (%ref-deflate (list (list :stored (%prop-octets :text value 20))))))
      (%prop-expect-error 'deflate-error
                          (lambda () (inflate stream :unbounded t key value)))
      (%prop-expect-error 'deflate-error
                          (lambda () (make-inflate-stream :unbounded t key value))))))

(cl-weave:describe "cl-deflate-kit streaming codecs"
  (cl-weave:it-property "deflater and deflate-stream pieces concatenate to a stream that inflates to the input"
      ((shape (%prop-gen-shape :max-length 1500))
       (level (%prop-gen-level))
       (plan (cl-weave:gen-list
              (cl-weave:gen-tuple (cl-weave:gen-integer :min 0 :max 80)
                                  (%prop-gen-below 3))
              :min-length 0 :max-length 300)))
    (let* ((input (%prop-shape-octets shape))
           (deflater (make-deflater :level level))
           (stream (make-deflate-stream :level level))
           (pieces nil) (stream-pieces nil) (position 0))
      (flet ((write-chunk (end)
               (let ((chunk (subseq input position end)))
                 (setf position end)
                 (push (deflater-write deflater chunk) pieces)
                 (push (deflate-stream-push stream chunk) stream-pieces))))
        (loop for (length action) in plan
              do (write-chunk (min (length input) (+ position length)))
                 (when (= action 1)
                   (let ((flushed (deflater-flush deflater)))
                     (push flushed pieces)
                     (push (deflate-stream-flush stream) stream-pieces)
                     ;; RFC 1951 section 3.2.4: an empty stored block ends a sync flush.
                     (assert (equalp #(0 0 255 255)
                                     (subseq flushed (- (length flushed) 4)))))))
        (write-chunk (length input)))
      (push (deflater-finish deflater) pieces)
      (push (deflate-stream-finish stream) stream-pieces)
      (let ((joined (apply #'%prop-concat (reverse pieces))))
        (assert (equalp joined (apply #'%prop-concat (reverse stream-pieces))))
        (assert (equalp joined (deflater-output deflater)))
        (multiple-value-bind (decoded consumed) (inflate joined)
          (assert (equalp input decoded))
          (assert (= consumed (length joined)))))
      (dolist (call (list (lambda () (deflater-write deflater (%ref-octets)))
                          (lambda () (deflater-flush deflater))
                          (lambda () (deflater-finish deflater))))
        (%prop-expect-error 'deflater-finished-error call))))

  (cl-weave:it-property "inflate-stream decodes any chunking and enforces its limit at finish"
      ((shape (%prop-gen-shape :max-length 1500))
       (level (%prop-gen-level))
       (widths (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 40)
                                  :min-length 0 :max-length 12))
       (limit (cl-weave:gen-integer :min 0 :max 1600)))
    (let* ((input (%prop-shape-octets shape))
           (encoded (deflate input :level level))
           (size (length input)))
      (flet ((push-all (stream)
               (dolist (chunk (%ref-chunks encoded widths))
                 (assert (null (inflate-stream-push stream chunk))))))
        (let ((stream (make-inflate-stream)))
          (push-all stream)
          (assert (equalp input (inflate-stream-finish stream)))
          (dolist (call (list (lambda () (inflate-stream-finish stream))
                              (lambda () (inflate-stream-push stream encoded))))
            (assert (eq :stream-finished
                        (inflate-error-reason
                         (%prop-expect-error 'inflate-invalid-data call))))))
        (let ((stream (make-inflate-stream :unbounded t)))
          (push-all stream)
          (assert (equalp input (inflate-stream-finish stream))))
        (dolist (bound (remove-duplicates (list limit (max 0 (1- size)) size)))
          (dolist (key '(:max-output-bytes :max-output))
            (let ((stream (make-inflate-stream key bound)))
              (push-all stream)
              (if (>= bound size)
                  (assert (equalp input (inflate-stream-finish stream)))
                  (let ((condition (%prop-expect-error
                                    'inflate-size-limit-exceeded
                                    (lambda () (inflate-stream-finish stream)))))
                    (assert (= bound (deflate-output-limit-limit condition)))))))))))

  (cl-weave:it-property "the compatibility names are the primary encoders and decoders"
      ((shape (%prop-gen-shape :max-length 600))
       (level (%prop-gen-level)))
    (let ((input (%prop-shape-octets shape)))
      (assert (equalp (gzip-encode input :level level)
                      (gzip-compress input :level level)))
      (assert (equalp (zlib-encode input :level level)
                      (zlib-compress input :level level)))
      (assert (equalp input (gzip-decompress (gzip-compress input :level level))))
      (assert (equalp input (zlib-decompress (zlib-compress input :level level)))))))

(cl-weave:describe "cl-deflate-kit large inputs"
  (cl-weave:around-each (next)
    ;; Each trial codes up to 200 KB through three containers.
    (let ((cl-weave:*property-test-count* 16))
      (funcall next)))
  (cl-weave:it-property "round-trips inputs across several stored-block and window sizes"
      ((size (cl-weave:gen-integer :min 60000 :max 200000))
       (kind (%prop-gen-pick '(:random :text :periodic :zeros :runs :ramp)))
       (seed (%gen-seed))
       (level (%prop-gen-level)))
    (let* ((input (%prop-octets kind seed size))
           (raw (deflate input :level level)))
      (assert (equalp input (inflate raw)))
      (assert (equalp input (gzip-decode (gzip-encode input :level level)
                                         :unbounded t)))
      (assert (equalp input (zlib-decode (zlib-encode input :level level)
                                         :max-output size)))
      (when (zerop level)
        (assert (= (length raw) (+ size (* 5 (ceiling size 65535))))))
      ;; Repetitive input compresses; this is the 128 KiB text case the old
      ;; example pinned at level 6.
      (when (and (plusp level) (member kind '(:text :zeros :runs :ramp)))
        (assert (< (length raw) size) ()
                "~S input of ~D octets did not shrink at level ~D" kind size
                level)))))

(cl-weave:describe "cl-deflate-kit block types follow the documented levels"
  (cl-weave:it-property "level 0 is stored, levels 1-3 fixed, and levels 4-9 dynamic from 32 octets"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level)))
    (let* ((input (%prop-shape-octets shape))
           (raw (deflate input :level level))
           (first-bits (logand (aref raw 0) 7))
           (expected (cond ((zerop level) #b001)
                           ((and (>= level 4) (>= (length input) 32)) #b101)
                           (t #b011))))
      ;; The low bits are BFINAL (always 1 here) and BTYPE, least significant first.
      (assert (= expected first-bits) ()
              "level ~D size ~D: first block bits ~3,'0B, expected ~3,'0B"
              level (length input) first-bits expected)
      ;; The 32-octet threshold itself, whatever size the shape drew.
      (dolist (size '(31 32 33))
        (let* ((sample (%prop-octets (first shape) (second shape) size))
               (bits (logand (aref (deflate sample :level level) 0) 7)))
          (assert (= (cond ((zerop level) #b001)
                           ((>= level 4) (if (>= size 32) #b101 #b011))
                           (t #b011))
                     bits)
                  () "level ~D size ~D: first block bits ~3,'0B" level size bits))))))

(cl-weave:describe "cl-deflate-kit checksums"
  (cl-weave:it "reference checksums match the published check values"
    ;; Single points: the CRC-32 and Adler-32 check values, and XXH64 of nothing.
    (let ((digits (%prop-string-octets "123456789"))
          (wikipedia (%prop-string-octets "Wikipedia")))
      (assert (= #xcbf43926 (%prop-crc32 digits) (crc32 digits)))
      (assert (= #x11e60398 (%prop-adler32 wikipedia) (adler32 wikipedia)))
      (assert (= #xef46db3751d8e999 (%ref-xxh64 (%ref-octets))))))

  (cl-weave:it-property "adler32 continues across any split and crc32 honours :start and :end"
      ((shape (%prop-gen-shape :max-length 900))
       (first-cut (cl-weave:gen-integer :min 0 :max 900))
       (second-cut (cl-weave:gen-integer :min 0 :max 900)))
    (let* ((input (%prop-shape-octets shape))
           (low (min first-cut second-cut (length input)))
           (high (min (max first-cut second-cut) (length input))))
      (assert (= (adler32 input)
                 (adler32 (subseq input low) :initial (adler32 (subseq input 0 low)))))
      (assert (= (adler32 (subseq input low high))
                 (adler32 input :start low :end high)))
      (assert (= (crc32 (subseq input low high))
                 (crc32 input :start low :end high)))
      (assert (= (%prop-crc32 (subseq input low high))
                 (crc32 input :start low :end high)))))

  (cl-weave:it-property "crc32 and adler32 accept exactly the ranges inside the input and report any other"
      ((shape (%prop-gen-shape :max-length 120))
       (start-raw (cl-weave:gen-integer :min -8 :max 130))
       (end-raw (cl-weave:gen-integer :min -8 :max 130))
       (end-pick (%prop-gen-below 4))
       (kind (%prop-gen-below 6))
       (end-kind (%prop-gen-below 4))
       (edge (%prop-gen-below 8)))
    (let* ((input (%prop-shape-octets shape))
           (size (length input))
           ;; Around the ends of the input and around START = END, then anything.
           (non-integer (>= kind 4))
           (non-integer-end (and (not non-integer) (>= end-kind 2)))
           ;; A float or string START lies inside the input and END is open, so
           ;; its type is the only thing wrong with the range.  Likewise a float
           ;; or string END lies between an integer START and the end of the
           ;; input, and a float is even equal to an integer.
           (start-number (cond ((or non-integer non-integer-end) (mod start-raw (1+ size)))
                               (t (case edge (2 size) (3 (1+ size)) (t start-raw)))))
           (end-number (when non-integer-end
                         (+ start-number (mod end-raw (1+ (- size start-number))))))
           (end (cond (non-integer nil)
                      (non-integer-end (if (= end-kind 2)
                                           (float end-number 1d0)
                                           (format nil "~D" end-number)))
                      (t (case edge
                           (0 (1+ size)) (1 size) (4 (1- start-number))
                           (t (if (zerop end-pick) nil end-raw))))))
           ;; Integers, plus a float and a string, which are never valid.
           (start (case kind (4 (+ start-number 0.5)) (5 (format nil "~D" start-number))
                    (t start-number)))
           (resolved-end (or end size))
           (valid (and (integerp start) (integerp resolved-end)
                       (<= 0 start resolved-end size))))
      (dolist (pair (list (cons #'crc32 #'%prop-crc32) (cons #'adler32 #'%prop-adler32)))
        (flet ((checksum () (funcall (car pair) input :start start :end end)))
          (if valid
              (assert (= (funcall (cdr pair) (subseq input start resolved-end))
                         (checksum)))
              (let ((condition (%prop-expect-error 'inflate-invalid-data #'checksum)))
                (assert (eq :invalid-input-range (inflate-error-reason condition)))
                (assert (equal (list start resolved-end size)
                               (inflate-error-detail condition))))))))))

(defun %run-gzip (arguments input-octets output-pathname)
  "Run the host gzip program on INPUT-OCTETS with ARGUMENTS, writing standard
output to OUTPUT-PATHNAME."
  (uiop:with-temporary-file (:pathname source :type "in" :keep nil)
    (%write-octets source input-octets)
    (uiop:run-program (append (list "gzip") arguments (list (namestring source)))
                      :output output-pathname :error-output :string)))

(cl-weave:describe "cl-deflate-kit against the host gzip program"
  (cl-weave:around-each (next)
    ;; Every trial starts two external processes.
    (let ((cl-weave:*property-test-count* 30))
      (funcall next)))
  (cl-weave:it-property "gzip -dc decodes our output and we decode gzip's output at every level"
      ((shape (%prop-gen-shape :max-length 9000))
       (level (%prop-gen-level))
       (external-level (cl-weave:gen-map #'1+ (%prop-gen-below 9)))
       (no-name (%prop-gen-pick '(nil t))))
    ;; Host fact: this needs a gzip executable on PATH, as the old example did.
    (let ((input (%prop-shape-octets shape)))
      (uiop:with-temporary-file (:pathname ours :type "gz" :keep nil)
        (uiop:with-temporary-file (:pathname decoded :type "out" :keep nil)
          (%write-octets ours (gzip-encode input :level level))
          (uiop:run-program (list "gzip" "-dc" (namestring ours))
                            :output decoded :error-output :string)
          (assert (equalp input (%read-octets decoded)) ()
                  "gzip -dc disagreed with our level ~D output" level)))
      (uiop:with-temporary-file (:pathname produced :type "gz" :keep nil)
        (%run-gzip (append (list (format nil "-~D" external-level) "-c")
                           (when no-name (list "-n")))
                   input produced)
        (assert (equalp input (gzip-decode (%read-octets produced) :unbounded t))
                () "we disagreed with gzip -~D output" external-level)))))

(defun run-tests ()
  (unless (cl-weave:run-all :pass-with-no-tests nil)
    (error "cl-weave reported a failing spec."))
  t)
