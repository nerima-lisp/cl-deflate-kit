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
                 (crc32 input :start low :end high))))))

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

;;; The Zstandard examples below are replaced in the next change.

(defun %octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun %assert-condition (type thunk)
  (handler-case
      (progn (funcall thunk) (error "Expected ~S" type))
    (condition (condition)
      (unless (typep condition type)
        (error "Expected ~S, got ~S" type (type-of condition))))))


(defun %test-zstd-predefined-tables ()
  (let ((checks 0))
    (labels ((check (passed)
               (incf checks)
               (assert passed))
             (table-rows (table)
               (let* ((entries (deflate-kit::zstd-fse-table-entries table))
                      (rows (make-array (length entries))))
                 (dotimes (state (length entries) rows)
                   (let ((entry (aref entries state)))
                     (setf (aref rows state)
                           (vector (deflate-kit::zstd-fse-entry-symbol entry)
                                   (deflate-kit::zstd-fse-entry-bits entry)
                                   (deflate-kit::zstd-fse-entry-baseline entry)))))))
             (check-table (table log expected)
               (check (and (= log (deflate-kit::zstd-fse-table-log table))
                           (equalp expected (table-rows table))))))
      ;; RFC 8878 Appendix A.1, Table 28, states 0-63.
      (check-table
       deflate-kit::+zstd-default-ll-table+
       6
       #(#(0 4 0) #(0 4 16) #(1 5 32) #(3 5 0)
         #(4 5 0) #(6 5 0) #(7 5 0) #(9 5 0)
         #(10 5 0) #(12 5 0) #(14 6 0) #(16 5 0)
         #(18 5 0) #(19 5 0) #(21 5 0) #(22 5 0)
         #(24 5 0) #(25 5 32) #(26 5 0) #(27 6 0)
         #(29 6 0) #(31 6 0) #(0 4 32) #(1 4 0)
         #(2 5 0) #(4 5 32) #(5 5 0) #(7 5 32)
         #(8 5 0) #(10 5 32) #(11 5 0) #(13 6 0)
         #(16 5 32) #(17 5 0) #(19 5 32) #(20 5 0)
         #(22 5 32) #(23 5 0) #(25 4 0) #(25 4 16)
         #(26 5 32) #(28 6 0) #(30 6 0) #(0 4 48)
         #(1 4 16) #(2 5 32) #(3 5 32) #(5 5 32)
         #(6 5 32) #(8 5 32) #(9 5 32) #(11 5 32)
         #(12 5 32) #(15 6 0) #(17 5 32) #(18 5 32)
         #(20 5 32) #(21 5 32) #(23 5 32) #(24 5 32)
         #(35 6 0) #(34 6 0) #(33 6 0) #(32 6 0)))
      ;; RFC 8878 Appendix A.2, Table 29, states 0-63.
      (check-table
       deflate-kit::+zstd-default-ml-table+
       6
       #(#(0 6 0) #(1 4 0) #(2 5 32) #(3 5 0)
         #(5 5 0) #(6 5 0) #(8 5 0) #(10 6 0)
         #(13 6 0) #(16 6 0) #(19 6 0) #(22 6 0)
         #(25 6 0) #(28 6 0) #(31 6 0) #(33 6 0)
         #(35 6 0) #(37 6 0) #(39 6 0) #(41 6 0)
         #(43 6 0) #(45 6 0) #(1 4 16) #(2 4 0)
         #(3 5 32) #(4 5 0) #(6 5 32) #(7 5 0)
         #(9 6 0) #(12 6 0) #(15 6 0) #(18 6 0)
         #(21 6 0) #(24 6 0) #(27 6 0) #(30 6 0)
         #(32 6 0) #(34 6 0) #(36 6 0) #(38 6 0)
         #(40 6 0) #(42 6 0) #(44 6 0) #(1 4 32)
         #(1 4 48) #(2 4 16) #(4 5 32) #(5 5 32)
         #(7 5 32) #(8 5 32) #(11 6 0) #(14 6 0)
         #(17 6 0) #(20 6 0) #(23 6 0) #(26 6 0)
         #(29 6 0) #(52 6 0) #(51 6 0) #(50 6 0)
         #(49 6 0) #(48 6 0) #(47 6 0) #(46 6 0)))
      ;; RFC 8878 Appendix A.3, Table 30, states 0-31.
      (check-table
       deflate-kit::+zstd-default-of-table+
       5
       #(#(0 5 0) #(6 4 0) #(9 5 0) #(15 5 0)
         #(21 5 0) #(3 5 0) #(7 4 0) #(12 5 0)
         #(18 5 0) #(23 5 0) #(5 5 0) #(8 4 0)
         #(14 5 0) #(20 5 0) #(2 5 0) #(7 4 16)
         #(11 5 0) #(17 5 0) #(22 5 0) #(4 5 0)
         #(8 4 16) #(13 5 0) #(19 5 0) #(1 5 0)
         #(6 4 16) #(10 5 0) #(16 5 0) #(28 5 0)
         #(27 5 0) #(26 5 0) #(25 5 0) #(24 5 0)))
    (format t "RFC 8878 predefined FSE table checks passed: ~D~%" checks)
    checks)))
(defun %test-zstd-api-contract ()
  (let ((checks 0))
    (labels ((fixture (name)
               (asdf:system-relative-pathname
                "cl-deflate-kit"
                (format nil "t/zstd-fixtures/~A" name)))
             (check (passed)
               (incf checks)
               (assert passed))
             (rejects (type thunk)
               (incf checks)
               (%assert-condition type thunk))
             (expect-input-limit (thunk limit observed)
               (let ((caught nil))
                 (handler-case (funcall thunk)
                   (zstd-input-limit-exceeded (condition)
                     (setf caught condition)))
                 (check
                  (and (typep caught 'deflate-error)
                       (typep caught 'deflate-input-limit)
                       (not (typep caught 'deflate-output-limit))
                       (eq :input-limit (inflate-error-reason caught))
                       (eql limit (deflate-input-limit-limit caught))
                       (eql observed (inflate-error-observed caught))
                       (eql limit (deflate-error-position caught))
                       (search (format nil "byte ~D" limit)
                               (princ-to-string caught))
                       (search "Zstandard input size limit exceeded"
                               (princ-to-string caught)))))))
      (let* ((plain (%read-octets (fixture "plain.txt")))
             (plain-frame (%read-octets (fixture "plain.zst")))
             (frame-length (length plain-frame))
             (large-frame (%read-octets (fixture "window-9m.zst")))
             (large-output (make-array (* 9 1024 1024)
                                       :element-type '(unsigned-byte 8)
                                       :initial-element #x57)))
        (check (equalp plain
                       (zstd-decode plain-frame :max-output (length plain))))
        (let ((default-input-size (* 16 1024 1024)))
          (check (= default-input-size
                    deflate-kit::+zstd-default-max-input-bytes+))
          (check (= default-input-size
                    (deflate-kit::zstd-stream-max-input-bytes
                     (make-zstd-stream))))
          (expect-input-limit
           (lambda ()
             (zstd-decode
              (make-array (1+ default-input-size)
                          :element-type '(unsigned-byte 8)
                          :initial-element 0)))
           default-input-size (1+ default-input-size)))
        (let ((caught nil))
          (handler-case
              (zstd-decode plain-frame
                           :max-output (length plain)
                           :max-output-bytes (length plain))
            (zstd-invalid-data (condition)
              (setf caught condition)))
          (check (and (typep caught 'zstd-invalid-data)
                      (eq :conflicting-output-limits
                          (inflate-error-reason caught)))))
        (check (equalp large-output
                       (zstd-decode
                        large-frame :unbounded t
                        :max-window-size-bytes (* 9 1024 1024))))
        (check (equalp plain
                       (zstd-decode plain-frame
                                    :max-input-bytes frame-length)))
        (expect-input-limit
         (lambda ()
           (zstd-decode plain-frame :max-input-bytes (1- frame-length)))
         (1- frame-length) frame-length)
        (let ((stream (make-zstd-stream :max-input-bytes frame-length)))
          (zstd-stream-push stream plain-frame)
          (check (equalp plain (zstd-stream-finish stream))))
        (expect-input-limit
         (lambda ()
           (let ((stream (make-zstd-stream
                          :max-input-bytes (1- frame-length))))
             (zstd-stream-push stream plain-frame)))
         (1- frame-length) frame-length)
        (let* ((split (floor frame-length 2))
               (buffer (make-array (max split (- frame-length split))
                                   :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0))
               (stream (make-zstd-stream)))
          (loop for index below split
                do (vector-push-extend (aref plain-frame index) buffer))
          (zstd-stream-push stream buffer)
          (setf (fill-pointer buffer) 0)
          (loop for index from split below frame-length
                do (vector-push-extend (aref plain-frame index) buffer))
          (zstd-stream-push stream buffer)
          (check (equalp plain (zstd-stream-finish stream))))
        (let ((caught nil))
          (handler-case
              (zstd-decode (subseq plain-frame 0 (1- frame-length)))
            (zstd-invalid-data (condition)
              (setf caught condition)))
          (check (and (typep caught 'deflate-error)
                      (eq :truncated-input (inflate-error-reason caught))
                      (listp (inflate-error-detail caught))
                      (integerp (deflate-error-position caught))))))
      (format t "FR-013 Zstandard API checks passed: ~D~%" checks)
      checks)))

(defun %test-zstd ()
  (let ((checks 0))
    (labels ((fixture (name)
               (asdf:system-relative-pathname
                "cl-deflate-kit"
                (format nil "t/zstd-fixtures/~A" name)))
             (check (passed)
               (incf checks)
               (assert passed))
             (rejects (type thunk)
               (incf checks)
               (%assert-condition type thunk))
             (decode-at-split (compressed expected split)
               (let ((stream (make-zstd-stream)))
                 (zstd-stream-push stream (subseq compressed 0 split))
                 (zstd-stream-push stream (subseq compressed split))
                 (equalp expected (zstd-stream-finish stream))))
             (check-splits (compressed expected)
               (let ((length (length compressed)))
                 (dolist (split (remove-duplicates
                                 (list 1 4 (floor length 2) (1- length))))
                   (when (< 0 split length)
                     (check (decode-at-split compressed expected split))))))
             (first-block-header-offset (frame)
               (let* ((descriptor (aref frame 4))
                      (single-segment (logtest #x20 descriptor))
                      (content-size-flag (ldb (byte 2 6) descriptor))
                      (dictionary-id-size
                        (aref #(0 1 2 4) (ldb (byte 2 0) descriptor)))
                      (content-size-size
                        (case content-size-flag
                          (0 (if single-segment 1 0))
                          (1 2)
                          (2 4)
                          (3 8))))
                 (+ 5 (if single-segment 0 1)
                    dictionary-id-size content-size-size))))
      (let* ((plain (%read-octets (fixture "plain.txt")))
             (plain-frame (%read-octets (fixture "plain.zst")))
             (checksum-frame (%read-octets (fixture "checksum.zst")))
             (rle-output (%read-octets (fixture "rle-256k.bin")))
             (rle-frame (%read-octets (fixture "rle-256k.zst")))
             (raw-multiblock (%read-octets
                              (fixture "raw-multiblock.bin")))
             (raw-multiblock-frame (%read-octets
                                    (fixture "raw-multiblock.zst"))))
        (dolist (pair (list (list "plain.zst" "plain.txt")
                            (list "checksum.zst" "checksum.txt")
                            (list "empty.zst" "empty.txt")
                            (list "rle-256k.zst" "rle-256k.bin")
                            (list "raw-multiblock.zst" "raw-multiblock.bin")
                            (list "multilingual.zst" "multilingual.txt")
                            (list "multiframe.zst" "multiframe.bin")
                            (list "ncount.zst" "ncount.txt")))
          (check (equalp (%read-octets (fixture (second pair)))
                         (zstd-decode (%read-octets
                                       (fixture (first pair)))))))
        (dolist (name (list "block-128k" "empty-block"
                            "rle-first-block" "zeroSeq_2B"))
          (check (equalp (%read-octets (fixture (concatenate 'string name ".bin")))
                         (zstd-decode
                          (%read-octets
                           (fixture (concatenate 'string name ".zst")))))))
        (check (equalp plain (zstd-decode plain-frame)))
        (check-splits plain-frame plain)
        (check-splits raw-multiblock-frame raw-multiblock)
        (let* ((joined-frame (concatenate '(vector (unsigned-byte 8))
                                          plain-frame plain-frame))
               (joined-output (concatenate '(vector (unsigned-byte 8))
                                           plain plain)))
          (check (equalp joined-output (zstd-decode joined-frame)))
          (check (decode-at-split joined-frame joined-output
                                  (length plain-frame))))
        (let* ((skippable-frame #(95 42 77 24 3 0 0 0 1 2 3))
               (prefixed (concatenate '(vector (unsigned-byte 8))
                                      skippable-frame plain-frame)))
          (check (equalp plain (zstd-decode prefixed)))
          (check (equalp #() (zstd-decode skippable-frame))))
        (let ((bad-checksum (copy-seq checksum-frame)))
          (setf (aref bad-checksum (1- (length bad-checksum)))
                (logxor (aref bad-checksum (1- (length bad-checksum))) 1))
          (rejects 'checksum-error (lambda () (zstd-decode bad-checksum))))
        (rejects 'unsupported-container-error
                 (lambda ()
                   (zstd-decode
                    (%read-octets (fixture "dictionary-id-12345.zst")))))
        (check (equalp rle-output
                       (zstd-decode rle-frame
                                    :max-output-bytes (length rle-output))))
        (rejects 'zstd-size-limit-exceeded
                 (lambda ()
                   (zstd-decode rle-frame
                                :max-output-bytes (1- (length rle-output)))))
        (rejects 'zstd-size-limit-exceeded
                 (lambda ()
                   (zstd-decode
                    (%read-octets (fixture "window-9m.zst"))
                    :max-output-bytes (* 10 1024 1024))))
        (check (equalp (make-array (* 9 1024 1024)
                                   :element-type '(unsigned-byte 8)
                                   :initial-element #x57)
                       (zstd-decode
                        (%read-octets (fixture "window-9m.zst"))
                        :max-output-bytes (* 10 1024 1024)
                        :max-window-size-bytes (* 9 1024 1024))))
        (rejects 'zstd-invalid-data
                 (lambda ()
                   (zstd-decode (subseq plain-frame 0 (1- (length plain-frame))))))
        (progn
          (rejects 'zstd-invalid-data
                   (lambda () (zstd-decode #(0 0 0 0))))
          ;; This zero-count run overruns max-symbol 2 in the normalized-count table.
          (rejects 'zstd-invalid-data
                   (lambda ()
                     (deflate-kit::%zstd-parse-fse-table #(0 6) 0 2 2 9))))
        (let* ((bad-block (copy-seq plain-frame))
               (offset (first-block-header-offset plain-frame)))
          (setf (aref bad-block offset)
                (logior #x06 (logand #xf9 (aref bad-block offset))))
          (progn
            (rejects 'zstd-invalid-data
                     (lambda () (zstd-decode bad-block)))
            (check
             (let* ((output (deflate-kit::%make-zstd-output 8))
                    (data (make-array 4 :element-type '(unsigned-byte 8)
                                      :adjustable t :fill-pointer 3
                                      :initial-contents #(17 34 51 0))))
               (setf (deflate-kit::zstd-output-data output) data)
               (deflate-kit::%zstd-append-output output #(68) 0 1)
               (check (and (= 4 (fill-pointer data))
                           (= 4 (array-total-size data))))
               (deflate-kit::%zstd-backref-output output 1 3)
               (equalp #(17 34 51 68 68 68 68)
                       (subseq (deflate-kit::zstd-output-data output) 0
                               (fill-pointer (deflate-kit::zstd-output-data output))))))
            ;; Offset 3 exceeds the two bytes already in output history.
            (check
             (let ((output (deflate-kit::%make-zstd-output 8))
                   (caught nil))
               (deflate-kit::%zstd-append-output output #(1 2) 0 2)
               (handler-case
                   (deflate-kit::%zstd-backref-output output 3 1)
                 (zstd-invalid-data (condition)
                   (setf caught condition)))
               (and (typep caught 'zstd-invalid-data)
                    (eq :offset-out-of-range
                        (inflate-error-reason caught))))))))
    (format t "FR-013 focused tests passed: ~D~%" checks)
    checks)))
(defun %test-zstd-security-regressions ()
  (let ((checks 0))
    (labels ((fixture (name)
               (asdf:system-relative-pathname
                "cl-deflate-kit"
                (format nil "t/zstd-fixtures/~A" name)))
             (check (passed)
               (incf checks)
               (assert passed))
             (named-check (name passed)
               (check passed)
               (format t "Zstandard regression passed: ~A~%" name))
             (block-start (frame wanted-type)
               (let* ((descriptor (aref frame 4))
                      (single-segment (logtest #x20 descriptor))
                      (content-size-flag (ldb (byte 2 6) descriptor))
                      (dictionary-size
                        (aref #(0 1 2 4) (ldb (byte 2 0) descriptor)))
                      (content-size-size
                        (case content-size-flag
                          (0 (if single-segment 1 0))
                          (1 2)
                          (2 4)
                          (3 8)))
                      (position (+ 5 (if single-segment 0 1)
                                    dictionary-size content-size-size))
                      (end (length frame)))
                 (loop
                   (when (> (+ position 3) end)
                     (return nil))
                   (multiple-value-bind (header after-header)
                       (deflate-kit::%zstd-read-uint-le frame position 3 end)
                     (let ((type (ldb (byte 2 1) header))
                           (size (ash header -3))
                           (last-p (logbitp 0 header)))
                       (when (= type wanted-type)
                         (return position))
                       (when last-p
                         (return nil))
                       (setf position (+ after-header
                                         (if (= type 1) 1 size))))))))
             (check-block-limit (name frame type)
               (let* ((position (block-start frame type))
                      (end (length frame)))
                 (unless position
                   (error "Zstandard fixture has no block of type ~D." type))
                 (let* ((header
                          (nth-value 0
                                     (deflate-kit::%zstd-read-uint-le
                                      frame position 3 end)))
                        (size (ash header -3))
                        (output (deflate-kit::%make-zstd-output (1- size)))
                        (state
                          (deflate-kit::make-zstd-frame-state
                           :window-size (* 128 1024)
                           :block-max (* 128 1024)))
                        (caught nil))
                   (handler-case
                       (deflate-kit::%zstd-decode-block
                        frame position end output 0 state)
                     (zstd-size-limit-exceeded (condition)
                       (setf caught condition)))
                   (named-check
                    name
                    (and caught
                         (eq :output-size-limit (inflate-error-reason caught))
                         (= (1- size) (deflate-output-limit-limit caught))
                         (= size (inflate-error-observed caught))
                         (= position (deflate-error-position caught))
                         (zerop (fill-pointer
                                 (deflate-kit::zstd-output-data output)))))))))
      (let* ((window-frame (%read-octets (fixture "window-9m.zst")))
             (plain-frame (%read-octets (fixture "plain.zst")))
             (checksum-frame (%read-octets (fixture "checksum.zst")))
             (dictionary-frame
               (%read-octets (fixture "dictionary-id-12345.zst")))
             (raw-frame (%read-octets (fixture "raw-multiblock.zst")))
             (rle-frame (%read-octets (fixture "rle-first-block.zst")))
             (window-limit (* 8 1024 1024)))
        (named-check
         "zstd-window-default-is-8-mib"
         (and (= window-limit deflate-kit::+zstd-default-max-window-size-bytes+)
              (= window-limit
                 (deflate-kit::zstd-stream-max-window-size-bytes
                  (make-zstd-stream)))))
        (let ((caught nil))
          (handler-case
              (zstd-decode window-frame :unbounded t)
            (zstd-size-limit-exceeded (condition)
              (setf caught condition)))
          (named-check
           "zstd-window-default-rejects-9-mib"
           (and caught
                (eq :window-size-limit (inflate-error-reason caught))
                (= window-limit (deflate-output-limit-limit caught))
                (> (inflate-error-observed caught) window-limit))))
        (named-check
         "zstd-window-explicit-override-accepts-9-mib"
         (= (* 9 1024 1024)
            (length (zstd-decode
                     window-frame :unbounded t
                     :max-window-size-bytes (* 9 1024 1024)))))
        (progn
          (let ((caught nil))
            (handler-case
                (zstd-decode #() :max-output-bytes "bad")
              (error (condition)
                (setf caught condition)))
            (named-check
             "zstd-invalid-output-limit-condition"
             (and (typep caught 'zstd-invalid-data)
                  (typep caught 'deflate-error)
                  (not (typep caught 'type-error))
                  (eq :invalid-limit (inflate-error-reason caught)))))
          (dolist (case
                   (list
                    (cons "zstd-invalid-output-alias-limit-type"
                          (lambda ()
                            (zstd-decode #() :max-output 1.5)))
                    (cons "zstd-invalid-input-limit-type"
                          (lambda ()
                            (zstd-decode #() :max-input-bytes 1.5)))
                    (cons "zstd-invalid-window-limit-type"
                          (lambda ()
                            (zstd-decode #() :max-window-size-bytes "bad")))
                    (cons "zstd-stream-invalid-output-alias-limit-type"
                          (lambda ()
                            (make-zstd-stream :max-output "bad")))
                    (cons "zstd-stream-invalid-output-limit-type"
                          (lambda ()
                            (make-zstd-stream :max-output-bytes 1.5)))
                    (cons "zstd-stream-invalid-input-limit-type"
                          (lambda ()
                            (make-zstd-stream :max-input-bytes "bad")))
                    (cons "zstd-stream-invalid-window-limit-type"
                          (lambda ()
                            (make-zstd-stream :max-window-size-bytes 1.5)))))
            (let ((caught nil))
              (handler-case
                  (funcall (cdr case))
                (error (condition)
                  (setf caught condition)))
              (named-check
               (car case)
               (and (typep caught 'zstd-invalid-data)
                    (not (typep caught 'type-error))
                    (eq :invalid-limit (inflate-error-reason caught)))))))
        (check-block-limit "zstd-raw-block-output-limit" raw-frame 0)
        (check-block-limit "zstd-rle-block-output-limit" rle-frame 1)
        (let* ((output (deflate-kit::%make-zstd-output 32))
               (state (deflate-kit::make-zstd-frame-state
                       :window-size (* 128 1024) :block-max (* 128 1024)))
               (caught nil))
          (deflate-kit::%zstd-append-output output #(65) 0 1)
          (handler-case
              (deflate-kit::%zstd-emit-sequence
               output 0 0 state #() 0 0 4 65536 29)
            (zstd-size-limit-exceeded (condition)
              (setf caught condition)))
          (named-check
           "zstd-long-match-output-limit"
           (and caught
                (eq :output-size-limit (inflate-error-reason caught))
                (= 32 (deflate-output-limit-limit caught))
                (= 65537 (inflate-error-observed caught))
                (= 29 (deflate-error-position caught))
                (= 1 (fill-pointer
                      (deflate-kit::zstd-output-data output))))))
        (let ((caught nil))
          (handler-case
              (deflate-kit::%zstd-huffman-table-from-weights #(12))
            (zstd-invalid-data (condition)
              (setf caught condition)))
          (named-check
           "zstd-invalid-huffman-weight"
           (and caught
                (eq :invalid-huffman-table (inflate-error-reason caught))
                (eql 12 (inflate-error-detail caught)))))
        (let* ((state (deflate-kit::make-zstd-frame-state
                       :window-size 1024 :block-max 1024))
               (offsets (deflate-kit::zstd-frame-state-offsets state))
               (first (deflate-kit::%zstd-repeat-offset state 2 1))
               (first-history (copy-seq offsets))
               (second (deflate-kit::%zstd-repeat-offset state 3 0))
               (second-history (copy-seq offsets))
               (third (deflate-kit::%zstd-repeat-offset state 6 1))
               (third-history (copy-seq offsets)))
          (named-check
           "zstd-repeat-offset-transition"
           (and (= first 4) (equalp first-history #(4 1 8))
                (= second 3) (equalp second-history #(3 4 1))
                (= third 3) (equalp third-history #(3 3 4)))))
        (let ((caught nil)
              (frame-end (length plain-frame)))
          (handler-case
              (zstd-decode
               (concatenate '(vector (unsigned-byte 8)) plain-frame #(0)))
            (zstd-invalid-data (condition)
              (setf caught condition)))
          (named-check
           "zstd-trailing-byte-after-frame"
           (and caught
                (eq :truncated-input (inflate-error-reason caught))
                (= frame-end (deflate-error-position caught)))))
        (let ((bad-checksum (copy-seq checksum-frame))
              (caught nil))
          (setf (aref bad-checksum (1- (length bad-checksum)))
                (logxor (aref bad-checksum (1- (length bad-checksum))) 1))
          (handler-case
              (zstd-decode bad-checksum)
            (checksum-error (condition)
              (setf caught condition)))
          (named-check
           "zstd-checksum-error-position"
           (and caught
                (= (- (length checksum-frame) 4)
                   (deflate-error-position caught)))))
        (let* ((descriptor (aref dictionary-frame 4))
               (dictionary-position (+ 5 (if (logbitp 5 descriptor) 0 1)))
               (caught nil))
          (handler-case
              (zstd-decode dictionary-frame)
            (unsupported-container-error (condition)
              (setf caught condition)))
          (named-check
           "zstd-dictionary-id-error-position"
           (and caught
                (eq :dictionary-id (deflate-error-reason caught))
                (= dictionary-position (deflate-error-position caught)))))
        (let* ((max-input (1- (length plain-frame)))
               (split (floor (length plain-frame) 2))
               (stream (make-zstd-stream :max-input-bytes max-input))
               (caught nil))
          (handler-case
              (progn
                (zstd-stream-push stream (subseq plain-frame 0 split))
                (zstd-stream-push stream (subseq plain-frame split)))
            (zstd-input-limit-exceeded (condition)
              (setf caught condition)))
          (named-check
           "zstd-input-limit-across-pushes"
           (and caught
                (typep caught 'deflate-input-limit)
                (not (typep caught 'deflate-output-limit))
                (eq :input-limit (inflate-error-reason caught))
                (= max-input (deflate-input-limit-limit caught))
                (= (1+ max-input) (inflate-error-observed caught))
                (= max-input (deflate-error-position caught)))))))
    (format t "FR-013 Zstandard security regressions passed: ~D~%" checks)
    checks))

(defun run-tests ()
  (unless (cl-weave:run-all :pass-with-no-tests nil)
    (error "cl-weave reported a failing spec."))
  (%test-zstd-predefined-tables)
  (%test-zstd-api-contract)
  (%test-zstd)
  (%test-zstd-security-regressions)
  (format t "FR-002 focused tests passed~%")
  t)
