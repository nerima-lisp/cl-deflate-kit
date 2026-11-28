(in-package #:deflate-kit/test)

;;; Zstandard decoder specs.  Frames made of raw and RLE blocks are built by
;;; %REF-ZSTD-FRAME from the RFC 8878 layout.  The fixtures in t/zstd-fixtures
;;; come from the reference encoder and cover compressed blocks.  Their
;;; expected output is the committed .bin or .txt file next to each frame.

(defparameter *zstd-fixture-pairs*
  '(("plain.zst" "plain.txt") ("checksum.zst" "checksum.txt")
    ("empty.zst" "empty.txt") ("rle-256k.zst" "rle-256k.bin")
    ("raw-multiblock.zst" "raw-multiblock.bin")
    ("multilingual.zst" "multilingual.txt") ("multiframe.zst" "multiframe.bin")
    ("ncount.zst" "ncount.txt") ("block-128k.zst" "block-128k.bin")
    ("empty-block.zst" "empty-block.bin")
    ("rle-first-block.zst" "rle-first-block.bin")
    ("zeroSeq_2B.zst" "zeroSeq_2B.bin"))
  "Reference-encoder frames paired with the data they decode to.")

(defvar *zstd-fixture-cache* (make-hash-table :test 'equal))

(defun %zstd-fixture (name)
  (or (gethash name *zstd-fixture-cache*)
      (setf (gethash name *zstd-fixture-cache*)
            (%read-octets (asdf:system-relative-pathname
                           "cl-deflate-kit" (format nil "t/zstd-fixtures/~A" name))))))

(defun %zstd-random-blocks (rng count max-size)
  (loop repeat count
        collect (let ((size (if (zerop (funcall rng 8))
                                (funcall rng (1+ max-size))
                                (funcall rng 61))))
                  (if (zerop (funcall rng 2))
                      (list :raw (%ref-random-octets rng size))
                      (list :rle (funcall rng 256) size)))))

(defun %zstd-block-offsets (blocks header-length)
  "Offsets of each block header inside a frame, given the header length."
  (let ((offset header-length))
    (loop for block in blocks
          collect offset
          do (incf offset (+ 3 (if (eq (first block) :raw)
                                   (length (second block))
                                   1))))))

(defun %zstd-random-frame (rng &key (checksum :random))
  "Return a frame, its content, and a plist describing its layout."
  (let* ((blocks (%zstd-random-blocks rng (funcall rng 5) 3000))
         (sizes (mapcar (lambda (block) (length (%ref-zstd-block-content block)))
                        blocks))
         (content-size (reduce #'+ sizes))
         (largest (reduce #'max sizes :initial-value 0))
         (single (zerop (funcall rng 2)))
         (choices (append (unless single (list nil))
                          (when (and single (<= content-size 255)) (list 1))
                          (when (<= 256 content-size 65791) (list 2))
                          (list 4 8)))
         (size-bytes (nth (funcall rng (length choices)) choices))
         (smallest-exponent (loop for exponent from 0
                                  when (>= (ash 1 (+ 10 exponent)) largest)
                                    return exponent))
         (exponent (+ smallest-exponent (funcall rng 3)))
         (mantissa (funcall rng 8))
         (id-bytes (nth (funcall rng 4) '(0 1 2 4)))
         (checksum-p (if (eq checksum :random) (zerop (funcall rng 2)) checksum))
         (frame (%ref-zstd-frame blocks :checksum checksum-p
                                        :single-segment single
                                        :content-size-bytes size-bytes
                                        :window-exponent exponent
                                        :window-mantissa mantissa
                                        :dictionary-id-bytes id-bytes
                                        :dictionary-id 0)))
    (values frame (%ref-zstd-content blocks)
            (list :blocks blocks
                  :block-offsets (%zstd-block-offsets
                                  (or blocks (list (list :raw (%ref-octets))))
                                  (%ref-zstd-header-length
                                   :single-segment single
                                   :content-size-bytes size-bytes
                                   :dictionary-id-bytes id-bytes))))))

(defun %zstd-random-stream (rng)
  "Return one or more frames with skippable frames among them, the data they
decode to, and the offset after each complete frame."
  (let ((parts nil) (content nil) (boundaries nil) (offset 0)
        (skippable-only (zerop (funcall rng 8))))
    (dotimes (index (1+ (funcall rng 3)))
      (when (or skippable-only (zerop (funcall rng 4)))
        (let ((skippable (%ref-zstd-skippable
                          (funcall rng 16)
                          (%ref-random-octets rng (funcall rng 21)))))
          (push skippable parts)
          (incf offset (length skippable))
          (push offset boundaries)))
      (unless skippable-only
        (multiple-value-bind (frame data) (%zstd-random-frame rng)
          (push frame parts)
          (push data content)
          (incf offset (length frame))
          (push offset boundaries))))
    (values (apply #'%prop-concat (reverse parts))
            (apply #'%prop-concat (reverse content))
            (reverse boundaries))))

(defun %zstd-subject (index seed)
  "A frame sequence and its decoded data: one of the reference-encoder
fixtures for INDEX below 12, otherwise built from SEED."
  (if (< index (length *zstd-fixture-pairs*))
      (destructuring-bind (frame data) (nth index *zstd-fixture-pairs*)
        (values (%zstd-fixture frame) (%zstd-fixture data)))
      (%zstd-random-stream (%ref-rng seed))))

(defun %gen-zstd-subject () (%prop-gen-below 20))

(defun %zstd-raw-byte (info choice)
  "Locate the CHOICE-th (modulo the count) octet held by raw blocks.  Return
its index in the frame and in the decoded content, or NIL without raw octets."
  (let ((total (loop for block in (getf info :blocks)
                     when (eq (first block) :raw) sum (length (second block)))))
    (when (plusp total)
      (let ((wanted (mod choice total)) (content-index 0))
        (loop for block in (or (getf info :blocks) (list (list :raw (%ref-octets))))
              for offset in (getf info :block-offsets)
              do (let ((size (if (eq (first block) :raw) (length (second block)) (third block))))
                   (when (and (eq (first block) :raw) (< wanted size))
                     (return (list (+ offset 3 wanted) (+ content-index wanted))))
                   (when (eq (first block) :raw) (decf wanted size))
                   (incf content-index size)))))))

(defun %zstd-stream-decode (octets widths &rest keys)
  "Push OCTETS through a stream in chunks cycling through WIDTHS, then finish
it.  Each pushed buffer is overwritten afterwards: the stream copies its input."
  (let ((stream (apply #'make-zstd-stream keys)))
    (dolist (chunk (if (integerp widths)
                       (%ref-two-chunks octets widths)
                       (%ref-chunks octets widths)))
      (let ((buffer (make-array (length chunk) :element-type '(unsigned-byte 8)
                                               :adjustable t
                                               :fill-pointer (length chunk))))
        (replace buffer chunk)
        (assert (null (zstd-stream-push stream buffer)))
        (fill buffer #xa5)))
    (zstd-stream-finish stream)))

(cl-weave:describe "cl-deflate-kit Zstandard frame decoding"
  (cl-weave:around-each (next)
    ;; Several subjects are fixtures of up to 256 KiB, decoded many times.
    (let ((cl-weave:*property-test-count* 40))
      (funcall next)))
  (cl-weave:it "decodes every reference-encoder fixture to its committed data"
    ;; Exhaustive over the finite fixture set; no encoder oracle is available
    ;; in the test environment, so the committed data is the oracle.
    (loop for (frame data) in *zstd-fixture-pairs*
          do (assert (equalp (%zstd-fixture data)
                             (zstd-decode (%zstd-fixture frame)
                                          :max-output-bytes
                                          (length (%zstd-fixture data))))
                     () "fixture ~A" frame)))

  (cl-weave:it-property "decodes frame sequences to their data and honours exact output limits"
      ((index (%gen-zstd-subject))
       (seed (%gen-seed))
       (limit (cl-weave:gen-integer :min 0 :max 5000)))
    (multiple-value-bind (frames data) (%zstd-subject index seed)
      (let ((size (length data)))
        (assert (equalp data (zstd-decode frames :unbounded t)))
        (dolist (bound (remove-duplicates (list limit 0 (max 0 (1- size)) size
                                                (1+ size))))
          (dolist (key '(:max-output-bytes :max-output))
            (if (>= bound size)
                (assert (equalp data (zstd-decode frames key bound)))
                (let ((condition (%prop-expect-error
                                  'zstd-size-limit-exceeded
                                  (lambda () (zstd-decode frames key bound)))))
                  (assert (= bound (deflate-output-limit-limit condition)))
                  (assert (eq :output-size-limit (inflate-error-reason condition)))
                  (assert (> (inflate-error-observed condition) bound)))))))))

  (cl-weave:it-property "the stream decodes any chunking and copies its input"
      ((index (%gen-zstd-subject))
       (seed (%gen-seed))
       (widths (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 90)
                                  :min-length 0 :max-length 10))
       (split (cl-weave:gen-integer :min 0 :max 4000))
       (cut-pick (%prop-gen-below 4))
       (limit (cl-weave:gen-integer :min 0 :max 5000)))
    (multiple-value-bind (frames data) (%zstd-subject index seed)
      (assert (equalp data (%zstd-stream-decode frames widths)))
      ;; One cut, the old two-push shape: a generated position, the middle of
      ;; the frames, one octet before the end, or one octet in.  The fixed
      ;; positions reach the middle and the end of the large fixtures, which a
      ;; generated position below 4000 does not.
      (assert (equalp data (%zstd-stream-decode
                            frames (ecase cut-pick
                                     (0 split)
                                     (1 (floor (length frames) 2))
                                     (2 (1- (length frames)))
                                     (3 1)))))
      (assert (equalp data (%zstd-stream-decode frames widths :unbounded t)))
      (assert (equalp data (%zstd-stream-decode frames widths
                                                :max-output-bytes
                                                (max limit (length data)))))
      (when (plusp (length data))
        (dolist (bound (remove-duplicates (list (min limit (1- (length data)))
                                                (1- (length data)))))
          (%prop-expect-error
           'zstd-size-limit-exceeded
           (lambda () (%zstd-stream-decode frames widths :max-output bound)))))
      ;; A finished stream refuses more work and reports how much it took.
      (let ((stream (make-zstd-stream)))
        (zstd-stream-push stream frames)
        (zstd-stream-finish stream)
        (dolist (call (list (lambda () (zstd-stream-push stream frames))
                            (lambda () (zstd-stream-finish stream))))
          (let ((condition (%prop-expect-error 'zstd-invalid-data call)))
            (assert (eq :stream-finished (inflate-error-reason condition)))
            (assert (= (length frames) (deflate-error-position condition))))))))

  (cl-weave:it-property "an input limit is enforced exactly, for one-shot decoding and across pushes"
      ((index (%gen-zstd-subject))
       (seed (%gen-seed))
       (widths (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 90)
                                  :min-length 0 :max-length 10))
       (limit (cl-weave:gen-integer :min 0 :max 3000)))
    (multiple-value-bind (frames data) (%zstd-subject index seed)
      (let ((size (length frames)))
        (dolist (bound (remove-duplicates (list limit 0 (max 0 (1- size)) size
                                                (1+ size))))
          (flet ((check-input-limit (condition observed)
                   (assert (typep condition 'deflate-input-limit))
                   (assert (not (typep condition 'deflate-output-limit)))
                   (assert (eq :input-limit (inflate-error-reason condition)))
                   (assert (= bound (deflate-input-limit-limit condition)))
                   (assert (= observed (inflate-error-observed condition)))
                   (assert (= bound (deflate-error-position condition)))
                   (let ((report (princ-to-string condition)))
                     (assert (search (format nil "byte ~D" bound) report))
                     (assert (search "Zstandard input size limit exceeded" report)))))
            (if (>= bound size)
                (progn
                  (assert (equalp data (zstd-decode frames :max-input-bytes bound)))
                  (assert (equalp data (%zstd-stream-decode
                                        frames widths :max-input-bytes bound))))
                (progn
                  (check-input-limit
                   (%prop-expect-error
                    'zstd-input-limit-exceeded
                    (lambda () (zstd-decode frames :max-input-bytes bound)))
                   size)
                  ;; The push that crosses the limit reports the running total.
                  (let ((stream (make-zstd-stream :max-input-bytes bound))
                        (total 0))
                    (dolist (chunk (%ref-chunks frames widths))
                      (incf total (length chunk))
                      (if (<= total bound)
                          (assert (null (zstd-stream-push stream chunk)))
                          (progn
                            (check-input-limit
                             (%prop-expect-error
                              'zstd-input-limit-exceeded
                              (lambda () (zstd-stream-push stream chunk)))
                             total)
                            (return))))))))))))

  (cl-weave:it-property "a truncated frame sequence is an error unless the cut falls between frames"
      ((index (%gen-zstd-subject))
       (seed (%gen-seed))
       (cuts (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 4000)
                                :min-length 0 :max-length 6)))
    (multiple-value-bind (frames data boundaries) (%zstd-subject index seed)
      (let* ((size (length frames))
             ;; Generated frames are cut at every length; the large fixtures at
             ;; the ends, in the middle, and at the generated cuts.
             (positions (if (<= size 600)
                            (loop for cut from 0 below size collect cut)
                            (remove-duplicates
                             (remove-if (lambda (cut) (>= cut size))
                                        (append (list 0 1 2 3 4 5 6 7 8
                                                      (floor size 2) (- size 4)
                                                      (- size 1))
                                                cuts))))))
        (dolist (cut positions)
          (let* ((prefix (subseq frames 0 cut))
                 (outcome (%prop-condition (lambda () (zstd-decode prefix)))))
            (cond ((zerop cut)
                   (assert (typep outcome 'zstd-invalid-data))
                   (assert (eq :empty-input (inflate-error-reason outcome))))
                  ((null outcome)
                   ;; Decoding succeeded: the cut is a frame boundary, and the
                   ;; output is a prefix of the full data.  Boundaries of the
                   ;; generated sequences are known exactly.
                   (assert (or (member cut boundaries) (< index 12)) ()
                           "cut ~D decoded but is not a frame boundary" cut)
                   (let ((output (zstd-decode prefix)))
                     (assert (equalp output (subseq data 0 (length output))))))
                  (t
                   (assert (not (member cut boundaries)) ()
                           "cut ~D is a frame boundary but failed: ~A" cut outcome)
                   (assert (typep outcome 'zstd-invalid-data))
                   (assert (eq :truncated-input (inflate-error-reason outcome)))
                   (assert (listp (inflate-error-detail outcome)))
                   (assert (integerp (deflate-error-position outcome)))))))))))

(cl-weave:describe "cl-deflate-kit Zstandard frame header and block errors"
  (cl-weave:it-property "a damaged checksum or content is a checksum error, and without a checksum the damage goes unnoticed"
      ((seed (%gen-seed))
       (bit (%prop-gen-below 32))
       (damage (cl-weave:gen-integer :min 0 :max 100000))
       (flip (cl-weave:gen-integer :min 1 :max 255)))
    (multiple-value-bind (frame content info)
        (%zstd-random-frame (%ref-rng seed) :checksum t)
      (assert (equalp content (zstd-decode frame)))
      (let* ((trailer (- (length frame) 4))
             (damaged (%prop-corrupt frame (+ trailer (floor bit 8))
                                     (ash 1 (mod bit 8))))
             (condition (%prop-expect-error 'checksum-error
                                            (lambda () (zstd-decode damaged)))))
        (assert (= trailer (deflate-error-position condition)))
        (assert (/= (deflate-kit::checksum-error-expected condition)
                    (deflate-kit::checksum-error-actual condition)))
        ;; The decoder computed the same XXH64 as the reference.
        (assert (= (ldb (byte 32 0) (%ref-xxh64 content))
                   (deflate-kit::checksum-error-actual condition))))
      (let ((target (%zstd-raw-byte info damage)))
        (when target
          (let ((condition (%prop-expect-error
                            'checksum-error
                            (lambda ()
                              (zstd-decode (%prop-corrupt frame (first target) flip))))))
            (assert (= (- (length frame) 4) (deflate-error-position condition))))
          ;; The same frame without a checksum decodes to the damaged content.
          (multiple-value-bind (plain plain-content plain-info)
              (%zstd-random-frame (%ref-rng seed) :checksum nil)
            (assert (equalp content plain-content))
            (let* ((place (%zstd-raw-byte plain-info damage))
                   (expected (copy-seq plain-content)))
              (setf (aref expected (second place))
                    (logxor (aref expected (second place)) flip))
              (assert (equalp expected
                              (zstd-decode (%prop-corrupt plain (first place)
                                                          flip))))))))))

  (cl-weave:it-property "a non-zero dictionary id is refused at the id field"
      ((seed (%gen-seed))
       (id-bytes (%prop-gen-below 3))
       (id (cl-weave:gen-integer :min 1 :max 255))
       (single (%prop-gen-below 2)))
    (let* ((rng (%ref-rng seed))
           (blocks (%zstd-random-blocks rng 2 200))
           (width (nth id-bytes '(1 2 4)))
           (single-p (= single 1))
           (frame (%ref-zstd-frame blocks :dictionary-id-bytes width
                                          :dictionary-id id
                                          :single-segment single-p
                                          :content-size-bytes (and single-p 8)
                                          :window-exponent 3)))
      (let ((condition (%prop-expect-error 'unsupported-container-error
                                           (lambda () (zstd-decode frame)))))
        (assert (eq :dictionary-id (deflate-error-reason condition)))
        (assert (= (+ 5 (if single-p 0 1)) (deflate-error-position condition))))))

  (cl-weave:it-property "bytes after a complete frame are a truncation or a bad magic number"
      ((seed (%gen-seed))
       (junk-length (cl-weave:gen-map #'1+ (%prop-gen-below 8)))
       (top (%prop-gen-below 24)))
    (let ((rng (%ref-rng seed)))
      (multiple-value-bind (frame content) (%zstd-random-frame rng)
        (declare (ignore content))
        (let* ((junk (%ref-random-octets rng junk-length)))
          ;; The fourth octet below 0x18 rules out both magic numbers.
          (when (>= junk-length 4) (setf (aref junk 3) top))
          (let ((condition (%prop-expect-error
                            'zstd-invalid-data
                            (lambda () (zstd-decode (%prop-concat frame junk))))))
            (assert (eq (if (< junk-length 4) :truncated-input :invalid-frame-magic)
                        (inflate-error-reason condition)))
            (assert (= (length frame) (deflate-error-position condition)))))
        ;; Junk alone, with no frame before it, fails at the first octet.
        (let* ((alone (%ref-random-octets rng (+ 1 (funcall rng 8)))))
          (when (>= (length alone) 4) (setf (aref alone 3) top))
          (let ((condition (%prop-expect-error 'zstd-invalid-data
                                               (lambda () (zstd-decode alone)))))
            (assert (eq (if (< (length alone) 4) :truncated-input :invalid-frame-magic)
                        (inflate-error-reason condition)))
            (assert (= 0 (deflate-error-position condition))))))))

  (cl-weave:it-property "block sizes above the block maximum and the reserved block type are rejected"
      ((seed (%gen-seed))
       (excess (cl-weave:gen-integer :min 1 :max 2001))
       (kind (%prop-gen-below 3))
       (near (%prop-gen-below 2)))
    (let* ((rng (%ref-rng seed))
           (exponent (funcall rng 8))
           (window (ash 1 (+ 10 exponent)))
           (block-max (min window (* 128 1024)))
           (type (nth (mod kind 3) '(0 1 3)))
           (frame (%ref-zstd-frame (list (list :raw (%ref-random-octets rng 5)))
                                   :window-exponent exponent))
           (offset (%ref-zstd-header-length))
           (damaged (copy-seq frame))
           ;; One past the maximum half the time, where an off-by-one hides.
           (size (if (= type 3)
                     5
                     (min (1- (ash 1 21))
                          (+ block-max (if (zerop near) 1 excess))))))
      (let ((header (logior 1 (ash type 1) (ash size 3))))
        (setf (aref damaged offset) (ldb (byte 8 0) header)
              (aref damaged (+ offset 1)) (ldb (byte 8 8) header)
              (aref damaged (+ offset 2)) (ldb (byte 8 16) header)))
      (let ((condition (%prop-expect-error 'zstd-invalid-data
                                           (lambda () (zstd-decode damaged)))))
        (assert (eq (if (= type 3) :reserved-block-type :block-size-limit)
                    (inflate-error-reason condition)))
        (assert (= offset (deflate-error-position condition))))
      ;; A block of exactly the maximum size is still accepted.
      (let ((full (zstd-decode (%ref-zstd-frame (list (list :rle 9 block-max))
                                                :window-exponent exponent))))
        (assert (= block-max (length full)))
        (assert (every (lambda (octet) (= 9 octet)) full)))))

  (cl-weave:it-property "a declared content size must match the decoded size and fit the output limit"
      ((seed (%gen-seed))
       (delta (cl-weave:gen-integer :min 1 :max 301))
       (limit (cl-weave:gen-integer :min 0 :max 200)))
    (let* ((rng (%ref-rng seed))
           (blocks (%zstd-random-blocks rng 2 100))
           (actual (length (%ref-zstd-content blocks)))
           (declared (+ actual delta)))
      ;; Declared size larger than the data: the frame ends short of it.
      (let ((condition (%prop-expect-error
                        'zstd-invalid-data
                        (lambda ()
                          (zstd-decode
                           (%ref-zstd-frame blocks :single-segment t
                                                   :content-size-bytes 4
                                                   :content-size-override
                                                   declared))))))
        (assert (eq :content-size-mismatch (inflate-error-reason condition))))
      ;; A declared size over the limit is refused before any block is read.
      (when (< limit declared)
        (let ((condition (%prop-expect-error
                          'zstd-size-limit-exceeded
                          (lambda ()
                            (zstd-decode
                             (%ref-zstd-frame blocks :single-segment t
                                                     :content-size-bytes 4
                                                     :content-size-override declared)
                             :max-output-bytes limit)))))
          (assert (= limit (deflate-output-limit-limit condition)))
          (assert (= declared (inflate-error-observed condition)))
          (assert (eq :output-size-limit (inflate-error-reason condition)))))))

  (cl-weave:it-property "the window limit is exact for window descriptors and single-segment sizes"
      ((exponent (%prop-gen-below 32))
       (mantissa (%prop-gen-below 8))
       (choice (%prop-gen-below 4))
       (size (cl-weave:gen-integer :min 0 :max 300)))
    (let* ((base (ash 1 (+ 10 exponent)))
           (window (+ base (* (floor base 8) mantissa)))
           (frame (%ref-zstd-frame (list (list :rle 7 5)) :window-exponent exponent
                                                          :window-mantissa mantissa))
           (bound (ecase choice (0 (1- window)) (1 window) (2 (1+ window))
                    (3 deflate-kit::+zstd-default-max-window-size-bytes+))))
      (if (<= window bound)
          (assert (equalp (%ref-octets 7 7 7 7 7)
                          (zstd-decode frame :max-window-size-bytes bound)))
          (let ((condition (%prop-expect-error
                            'zstd-size-limit-exceeded
                            (lambda () (zstd-decode frame :max-window-size-bytes bound)))))
            (assert (eq :window-size-limit (inflate-error-reason condition)))
            (assert (= bound (deflate-output-limit-limit condition)))
            (assert (= window (inflate-error-observed condition)))))
      ;; Without the keyword the default of 8 MiB applies.
      (unless (<= window deflate-kit::+zstd-default-max-window-size-bytes+)
        (%prop-expect-error 'zstd-size-limit-exceeded
                            (lambda () (zstd-decode frame))))
      ;; A single-segment frame's window is its content size.
      (let* ((content (make-array size :element-type '(unsigned-byte 8)
                                       :initial-element 3))
             (single (%ref-zstd-frame (list (list :raw content)) :single-segment t
                                                                 :content-size-bytes 8))
             (limit (ecase choice (0 (1- size)) (1 size) (2 (1+ size)) (3 size))))
        (if (and (>= limit 0) (< limit size))
            (%prop-expect-error 'zstd-size-limit-exceeded
                                (lambda () (zstd-decode single
                                                        :max-window-size-bytes limit)))
            (assert (equalp content (zstd-decode single
                                                 :max-window-size-bytes
                                                 (max limit 0))))))))

  (cl-weave:it-property "the reserved frame header bit is rejected"
      ((seed (%gen-seed)))
    (multiple-value-bind (frame content) (%zstd-random-frame (%ref-rng seed))
      (declare (ignore content))
      (let ((damaged (copy-seq frame)))
        (setf (aref damaged 4) (logior (aref damaged 4) 8))
        (let ((condition (%prop-expect-error 'zstd-invalid-data
                                             (lambda () (zstd-decode damaged)))))
          (assert (eq :reserved-frame-header-bit (inflate-error-reason condition))))))))

(cl-weave:describe "cl-deflate-kit Zstandard fixtures and defaults"
  (cl-weave:it "rejects the reference-encoder frame that names a dictionary"
    (let* ((frame (%zstd-fixture "dictionary-id-12345.zst"))
           (descriptor (aref frame 4))
           (condition (%prop-expect-error 'unsupported-container-error
                                          (lambda () (zstd-decode frame)))))
      (assert (eq :dictionary-id (deflate-error-reason condition)))
      (assert (= (+ 5 (if (logbitp 5 descriptor) 0 1))
                 (deflate-error-position condition)))))

  (cl-weave:it "reports a flipped bit in the reference-encoder checksum at the trailer"
    (let* ((frame (%zstd-fixture "checksum.zst"))
           (damaged (%prop-corrupt frame (1- (length frame)) 1))
           (condition (%prop-expect-error 'checksum-error
                                          (lambda () (zstd-decode damaged)))))
      (assert (= (- (length frame) 4) (deflate-error-position condition)))))

  (cl-weave:it "applies the default 8 MiB window and 16 MiB input limits to the 9 MiB window frame"
    ;; Single point: the defaults are constants, and window-9m.zst is the
    ;; reference encoder's frame of 9 MiB of one octet.
    (let* ((frame (%zstd-fixture "window-9m.zst"))
           (window-limit (* 8 1024 1024))
           (nine (* 9 1024 1024)))
      (assert (= window-limit deflate-kit::+zstd-default-max-window-size-bytes+))
      (assert (= window-limit
                 (deflate-kit::zstd-stream-max-window-size-bytes (make-zstd-stream))))
      (assert (= (* 16 1024 1024) deflate-kit::+zstd-default-max-input-bytes+))
      (assert (= (* 16 1024 1024)
                 (deflate-kit::zstd-stream-max-input-bytes (make-zstd-stream))))
      (dolist (keys '((:unbounded t) (:max-output-bytes #.(* 10 1024 1024))))
        (let ((condition (%prop-expect-error
                          'zstd-size-limit-exceeded
                          (lambda () (apply #'zstd-decode frame keys)))))
          (assert (eq :window-size-limit (inflate-error-reason condition)))
          (assert (= window-limit (deflate-output-limit-limit condition)))
          (assert (> (inflate-error-observed condition) window-limit))))
      (let ((decoded (zstd-decode frame :unbounded t
                                        :max-window-size-bytes nine)))
        (assert (= nine (length decoded)))
        (assert (every (lambda (octet) (= #x57 octet)) decoded)))
      ;; The default input limit, one octet over, is refused up front.
      (let ((condition (%prop-expect-error
                        'zstd-input-limit-exceeded
                        (lambda ()
                          (zstd-decode (make-array (1+ (* 16 1024 1024))
                                                   :element-type '(unsigned-byte 8)
                                                   :initial-element 0))))))
        (assert (= (* 16 1024 1024) (deflate-input-limit-limit condition)))
        (assert (= (1+ (* 16 1024 1024)) (inflate-error-observed condition))))
      ;; The default output limit is 8 MiB: a frame declaring more is refused.
      (let ((condition (%prop-expect-error
                        'zstd-size-limit-exceeded
                        (lambda ()
                          (zstd-decode
                           (%ref-zstd-frame (list (list :rle 1 4))
                                            :single-segment t :content-size-bytes 8
                                            :content-size-override
                                            (1+ deflate-kit::+zstd-default-max-output-bytes+))
                           :max-window-size-bytes (* 16 1024 1024))))))
        (assert (= deflate-kit::+zstd-default-max-output-bytes+
                   (deflate-output-limit-limit condition))))))

  (cl-weave:it-property "a limit keyword accepts a non-negative integer and reports any other value as invalid data"
      ((keyword (%prop-gen-pick '(:max-output-bytes :max-output :max-input-bytes
                                  :max-window-size-bytes)))
       (raw (cl-weave:gen-integer :min -300 :max 300))
       (edge (%prop-gen-below 4))
       (kind (%prop-gen-below 6)))
    (let* ((n (if (< edge 3) (nth edge '(-1 0 1)) raw))
           (value (ecase kind
                    ((0 1) n)
                    (2 (+ n 0.5))
                    (3 (format nil "~D" n))
                    (4 :bad)
                    (5 (/ (1+ (* 2 n)) 2))))
           (valid (and (integerp value) (>= value 0))))
      ;; Both entry points validate before looking at the input, so an empty
      ;; input is refused as empty exactly when the limit was acceptable.
      (dolist (call (list (lambda () (zstd-decode (%ref-octets) keyword value))
                          (lambda () (make-zstd-stream keyword value))))
        (let ((condition (%prop-condition call)))
          (cond ((not valid)
                 (assert (typep condition 'zstd-invalid-data))
                 (assert (not (typep condition 'type-error)))
                 (assert (eq :invalid-limit (inflate-error-reason condition)))
                 (assert (equal value (getf (inflate-error-detail condition) :value))))
                ((typep condition 'zstd-invalid-data)
                 (assert (eq :empty-input (inflate-error-reason condition))))
                (t (assert (null condition))))))))

  (cl-weave:it-property "output limits that conflict with each other or with UNBOUNDED are invalid data"
      ((first-limit (cl-weave:gen-integer :min 0 :max 5000))
       (second-limit (cl-weave:gen-integer :min 0 :max 5000))
       (shape (%prop-gen-below 3)))
    (dolist (call (ecase shape
                    (0 (list (lambda () (zstd-decode (%ref-octets) :max-output first-limit
                                                                  :max-output-bytes second-limit))
                             (lambda () (make-zstd-stream :max-output first-limit
                                                          :max-output-bytes second-limit))))
                    (1 (list (lambda () (zstd-decode (%ref-octets) :unbounded t
                                                                  :max-output first-limit))
                             (lambda () (make-zstd-stream :unbounded t
                                                          :max-output first-limit))))
                    (2 (list (lambda () (zstd-decode (%ref-octets) :unbounded t
                                                                  :max-output-bytes second-limit))
                             (lambda () (make-zstd-stream :unbounded t
                                                          :max-output-bytes second-limit))))))
      (let ((condition (%prop-expect-error 'zstd-invalid-data call)))
        (assert (eq :conflicting-output-limits (inflate-error-reason condition))))))

  (cl-weave:it-property "stream pushes and inputs that are not octet vectors are refused, and a non-stream is a type error"
      ((size (cl-weave:gen-integer :min 0 :max 40))
       (kind (%prop-gen-below 6))
       (items (cl-weave:gen-list (cl-weave:gen-integer :min -3 :max 301)
                                 :min-length 1 :max-length 5)))
    (let* ((good (%prop-octets :random size size))
           ;; Not a vector, a string, or a vector holding a non-octet.
           (bad (ecase kind
                  (0 size)
                  (1 nil)
                  (2 (format nil "~{~A~}" items))
                  (3 (coerce (cons 256 items) 'simple-vector))
                  (4 (coerce (cons -1 items) 'simple-vector))
                  (5 items)))
           (stream (make-zstd-stream)))
      (assert (null (zstd-stream-push stream good)))
      (let ((condition (%prop-expect-error 'zstd-invalid-data
                                           (lambda () (zstd-stream-push stream bad)))))
        (assert (eq :invalid-input-type (inflate-error-reason condition)))
        ;; The position is how much input the stream already holds.
        (assert (= size (deflate-error-position condition))))
      (let ((condition (%prop-expect-error 'zstd-invalid-data
                                           (lambda () (zstd-decode bad)))))
        (assert (eq :invalid-input-type (inflate-error-reason condition)))
        (assert (= 0 (deflate-error-position condition))))
      (%prop-expect-error 'type-error (lambda () (zstd-stream-push bad good)))
      (%prop-expect-error 'type-error (lambda () (zstd-stream-finish bad))))))

;;; ---------------------------------------------------------------------------
;;; Decoder internals, checked against models written from the RFC text.

(defun %ref-fse-table (counts log)
  "RFC 8878 section 4.1.1: the decoding table for normalized COUNTS, as a
list of (symbol bits baseline) per state."
  (let* ((size (ash 1 log))
         (step (+ (ash size -1) (ash size -3) 3))
         (table (make-array size :initial-element nil))
         (next (make-array (length counts) :initial-element 0))
         (high (1- size))
         (position 0))
    (loop for count across counts
          for symbol from 0
          do (cond ((= count -1)
                    (setf (aref table high) symbol (aref next symbol) 1)
                    (decf high))
                   (t (setf (aref next symbol) count))))
    (loop for count across counts
          for symbol from 0
          do (loop repeat (max count 0)
                   do (setf (aref table position) symbol)
                      (loop do (setf position (logand (+ position step) (1- size)))
                            while (> position high))))
    (loop for state below size
          collect (let* ((symbol (aref table state))
                         (following (aref next symbol))
                         (bits (- log (1- (integer-length following)))))
                    (incf (aref next symbol))
                    (list symbol bits (- (ash following bits) size))))))

(defun %ref-fse-header (counts log)
  "RFC 8878 section 4.1.1: the header octets that describe COUNTS."
  (let ((bits (%ref-make-bits))
        (remaining (1+ (ash 1 log)))
        (threshold (ash 1 log))
        (width (1+ log))
        (index 0)
        (length (length counts)))
    (%ref-put bits (- log 5) 4)
    (loop while (< index length)
          do (let* ((normalized (aref counts index))
                    (count (1+ normalized))
                    (maximum (- (1- (* 2 threshold)) remaining))
                    (coded (if (>= count threshold) (+ count maximum) count)))
               (%ref-put bits coded (if (< count maximum) (1- width) width))
               (decf remaining (abs normalized))
               (incf index)
               (loop while (< remaining threshold)
                     do (decf width) (setf threshold (ash threshold -1)))
               (when (zerop normalized)
                 ;; A zero probability is followed by repeat flags for the
                 ;; further zero probabilities that come right after it.
                 (let ((zeros 0))
                   (loop while (and (< index length) (zerop (aref counts index)))
                         do (incf zeros) (incf index))
                   (loop while (>= zeros 3)
                         do (%ref-put bits 3 2) (decf zeros 3))
                   (%ref-put bits zeros 2)))))
    (%ref-bits-octets bits)))

(defun %ref-fse-counts (rng log symbol-limit)
  "Random normalized counts for LOG, using at most SYMBOL-LIMIT symbols."
  (let* ((symbols (+ 2 (funcall rng (1- symbol-limit))))
         (counts (make-array symbols :initial-element 0)))
    (setf (aref counts 0) 1 (aref counts (1- symbols)) 1)
    (dotimes (unit (- (ash 1 log) 2))
      (incf (aref counts (funcall rng symbols))))
    (dotimes (symbol symbols counts)
      (when (and (= 1 (aref counts symbol)) (zerop (funcall rng 3)))
        (setf (aref counts symbol) -1)))))

(defun %zstd-table-rows (table)
  (map 'list (lambda (entry)
               (list (deflate-kit::zstd-fse-entry-symbol entry)
                     (deflate-kit::zstd-fse-entry-bits entry)
                     (deflate-kit::zstd-fse-entry-baseline entry)))
       (deflate-kit::zstd-fse-table-entries table)))

(cl-weave:describe "cl-deflate-kit Zstandard FSE tables"
  (cl-weave:it "the predefined tables match the RFC 8878 appendix vectors"
    ;; Single points: Tables 28, 29 and 30 as printed in RFC 8878 Appendix A.
    (flet ((check-table (table log expected)
             (assert (= log (deflate-kit::zstd-fse-table-log table)))
             (assert (equalp (map 'list (lambda (row) (coerce row 'list)) expected)
                             (%zstd-table-rows table)))))
      ;; Appendix A.1, Table 28, states 0-63.
      (check-table deflate-kit::+zstd-default-ll-table+ 6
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
      ;; Appendix A.2, Table 29, states 0-63.
      (check-table deflate-kit::+zstd-default-ml-table+ 6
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
      ;; Appendix A.3, Table 30, states 0-31.
      (check-table deflate-kit::+zstd-default-of-table+ 5
                   #(#(0 5 0) #(6 4 0) #(9 5 0) #(15 5 0)
         #(21 5 0) #(3 5 0) #(7 4 0) #(12 5 0)
         #(18 5 0) #(23 5 0) #(5 5 0) #(8 4 0)
         #(14 5 0) #(20 5 0) #(2 5 0) #(7 4 16)
         #(11 5 0) #(17 5 0) #(22 5 0) #(4 5 0)
         #(8 4 16) #(13 5 0) #(19 5 0) #(1 5 0)
         #(6 4 16) #(10 5 0) #(16 5 0) #(28 5 0)
         #(27 5 0) #(26 5 0) #(25 5 0) #(24 5 0)))))

  (cl-weave:it-property "tables and headers built from any valid distribution match the RFC construction"
      ((seed (%gen-seed))
       (log-choice (%prop-gen-below 5))
       (profile (%prop-gen-below 3))
       (junk (cl-weave:gen-integer :min 0 :max 4)))
    (let* ((rng (%ref-rng seed))
           (log (+ 5 log-choice))
           ;; Literal-length, match-length and offset symbol limits and accuracy logs.
           (max-symbol (nth profile '(35 52 31)))
           (max-log (nth profile '(9 9 8)))
           (counts (%ref-fse-counts rng (min log max-log) (min 36 (1+ max-symbol))))
           (log (min log max-log))
           (header (%ref-fse-header counts log))
           (padded (%prop-concat header (%ref-random-octets rng junk))))
      (multiple-value-bind (parsed parsed-log next)
          (deflate-kit::%zstd-read-normalized-counts padded 0 (length padded)
                                                     max-symbol max-log)
        (assert (equalp counts parsed))
        (assert (= log parsed-log))
        (assert (= (length header) next)))
      (assert (equal (%ref-fse-table counts log)
                     (%zstd-table-rows (deflate-kit::%zstd-build-fse-table counts log))))
      (multiple-value-bind (table next)
          (deflate-kit::%zstd-parse-fse-table padded 0 (length padded) max-symbol max-log)
        (assert (equal (%ref-fse-table counts log) (%zstd-table-rows table)))
        (assert (= (length header) next)))))

  (cl-weave:it "every two-octet table header is parsed or rejected as invalid data"
    ;; Exhaustive over the 65536 two-octet headers, including the zero-count
    ;; run that overruns the symbol limit (0 6), which the old example pinned.
    (let ((parsed 0))
      (dotimes (first 256)
        (dotimes (second 256)
          (let ((octets (%ref-octets first second)))
            (handler-case
                (multiple-value-bind (counts log)
                    (deflate-kit::%zstd-read-normalized-counts octets 0 2 2 9)
                  (incf parsed)
                  (assert (= (ash 1 log)
                             (reduce #'+ (map 'list #'abs counts)))))
              (zstd-invalid-data () nil)))))
      (assert (plusp parsed)))
    (%prop-expect-error 'zstd-invalid-data
                        (lambda () (deflate-kit::%zstd-parse-fse-table
                                    (%ref-octets 0 6) 0 2 2 9)))))

(cl-weave:describe "cl-deflate-kit Zstandard sequence execution"
  (cl-weave:it-property "XXH64 matches the reference algorithm on any range"
      ((shape (%prop-gen-shape :max-length 900))
       (first-cut (cl-weave:gen-integer :min 0 :max 900))
       (second-cut (cl-weave:gen-integer :min 0 :max 900)))
    (let* ((input (%prop-shape-octets shape))
           (low (min first-cut second-cut (length input)))
           (high (min (max first-cut second-cut) (length input))))
      (assert (= (%ref-xxh64 (subseq input low high))
                 (deflate-kit::%zstd-xxh64 input low high)))))

  (cl-weave:it-property "the output buffer follows a list model for appends, repeats and back references"
      ((seed (%gen-seed))
       (operations (cl-weave:gen-map #'1+ (%prop-gen-below 12)))
       (limit-choice (cl-weave:gen-integer :min 0 :max 300))
       (spare (%prop-gen-below 5)))
    (let* ((rng (%ref-rng seed))
           (prefix (%ref-random-octets rng (funcall rng 7)))
           (limit (if (> limit-choice 200) nil (max limit-choice (length prefix))))
           (output (deflate-kit::%make-zstd-output limit))
           (model (make-array (length prefix) :element-type '(unsigned-byte 8)
                                              :adjustable t :fill-pointer t
                                              :initial-contents prefix)))
      (setf (deflate-kit::zstd-output-data output)
            (let ((data (make-array (+ (length prefix) spare)
                                    :element-type '(unsigned-byte 8)
                                    :adjustable t :fill-pointer (length prefix))))
              (replace data prefix)
              data))
      (dotimes (step operations)
        (let* ((fill (length model))
               (kind (funcall rng 3))
               (count (funcall rng 31))
               (octets (%ref-random-octets rng (+ count 3)))
               (byte (funcall rng 256))
               (invalid (and (= kind 2) (zerop (funcall rng 6))))
               (offset (if invalid
                           (if (zerop (funcall rng 2)) 0 (1+ fill))
                           (1+ (funcall rng (max fill 1)))))
               (end (+ fill count))
               (capacity (array-total-size (deflate-kit::zstd-output-data output))))
          (flet ((run ()
                   (ecase kind
                     (0 (deflate-kit::%zstd-append-output output octets 1 (+ 1 count)))
                     (1 (deflate-kit::%zstd-repeat-output output byte count))
                     (2 (deflate-kit::%zstd-backref-output output offset count)))))
            (cond ((and limit (> end limit))
                   (let ((condition (%prop-expect-error 'zstd-size-limit-exceeded #'run)))
                     (assert (= limit (deflate-output-limit-limit condition)))
                     (assert (= end (inflate-error-observed condition)))
                     (assert (= fill (fill-pointer (deflate-kit::zstd-output-data output)))))
                   (return))
                  ((and (= kind 2) (or (zerop offset) (> offset fill)))
                   (let ((condition (%prop-expect-error 'zstd-invalid-data #'run)))
                     (assert (eq :offset-out-of-range (inflate-error-reason condition))))
                   (return))
                  (t
                   (run)
                   (ecase kind
                     (0 (loop for index from 1 to count
                              do (vector-push-extend (aref octets index) model)))
                     (1 (loop repeat count do (vector-push-extend byte model)))
                     (2 (loop repeat count
                              do (vector-push-extend (aref model (- (length model) offset))
                                                     model))))
                   (let* ((data (deflate-kit::zstd-output-data output))
                          (grown (array-total-size data)))
                     (assert (equalp model (subseq data 0 (fill-pointer data))))
                     ;; Capacity changes only when the data no longer fits, and
                     ;; then stays within the output limit.
                     (if (<= end capacity)
                         (assert (= capacity grown))
                         (assert (and (>= grown end)
                                      (or (null limit) (<= grown (max limit capacity)))))))))))))
    )

  (cl-weave:it-property "repeat offsets follow the RFC 8878 history rules"
      ((seed (%gen-seed))
       (steps (cl-weave:gen-map #'1+ (%prop-gen-below 12))))
    (let* ((rng (%ref-rng seed))
           (state (deflate-kit::make-zstd-frame-state :window-size 1024
                                                      :block-max 1024))
           (history (list 1 4 8)))
      (dotimes (step steps)
        (let* ((value (1+ (funcall rng 9)))
               (literal-length (funcall rng 4))
               (offset nil) (updated nil))
          (flet ((front (index)
                   (let ((chosen (nth index history)))
                     (setf offset chosen
                           updated (cons chosen (append (subseq history 0 index)
                                                        (nthcdr (1+ index) history)))))))
            (cond ((> value 3)
                   (setf offset (- value 3)
                         updated (list offset (first history) (second history))))
                  ((zerop literal-length)
                   (ecase value
                     (1 (front 1))
                     (2 (front 2))
                     (3 (setf offset (1- (first history))
                              updated (list offset (first history) (second history))))))
                  (t (front (1- value)))))
          (if (<= offset 0)
              (progn
                (let ((condition (%prop-expect-error
                                  'zstd-invalid-data
                                  (lambda () (deflate-kit::%zstd-repeat-offset
                                              state value literal-length)))))
                  (assert (eq :offset-out-of-range (inflate-error-reason condition))))
                (return))
              (progn
                (assert (= offset (deflate-kit::%zstd-repeat-offset
                                   state value literal-length)))
                (setf history updated)
                (assert (equal history
                               (coerce (deflate-kit::zstd-frame-state-offsets state)
                                       'list)))))))))

  (cl-weave:it-property "a sequence copies its literals and match, and each violation is reported"
      ((seed (%gen-seed))
       (scenario (%prop-gen-below 9)))
    (let* ((rng (%ref-rng seed))
           (history-size (+ 2 (funcall rng 39)))
           (history (%ref-random-octets rng history-size))
           (literals (%ref-random-octets rng 30))
           (literal-position (funcall rng 5))
           (literal-length (if (= scenario 3) (1+ (funcall rng 11)) (funcall rng 12)))
           (match-length (cond ((member scenario '(4 7)) (1+ (funcall rng 29)))
                               ((= scenario 8) (+ 60000 (funcall rng 10000)))
                               (t (funcall rng 30))))
           (offset (if (= scenario 6)
                       (+ 2 (funcall rng (1- history-size)))
                       (1+ (funcall rng history-size))))
           (window (+ history-size literal-length 2 (funcall rng 5)))
           (block-max 100000)
           (limit nil)
           (position 29)
           (expected-error nil))
      (ecase scenario
        (0)
        (1 (setf limit (+ history-size literal-length match-length)))
        (2 (setf literal-length (+ (- (length literals) literal-position) 1
                                   (funcall rng 4))
                 expected-error :sequence-literals-out-of-range))
        (3 (setf limit (+ history-size literal-length -1)
                 expected-error :limit))
        (4 (setf limit (+ history-size literal-length match-length -1)
                 expected-error :limit))
        (5 (setf offset (+ history-size literal-length 1 (funcall rng 5))
                 window (+ offset 10)
                 expected-error :offset-out-of-range))
        (6 (setf window (1+ (funcall rng (1- offset)))
                 expected-error :offset-out-of-range))
        (7 (setf block-max (+ literal-length match-length -1)
                 expected-error :block-output-size-limit))
        ;; A match far beyond a small limit, as in a long-match overflow.
        (8 (setf limit (+ history-size literal-length (funcall rng 20))
                 window (+ history-size literal-length 2)
                 expected-error :limit)))
      (let* ((output (deflate-kit::%make-zstd-output limit))
             (state (deflate-kit::make-zstd-frame-state :window-size window
                                                        :block-max block-max)))
        (deflate-kit::%zstd-append-output output history 0 history-size)
        (flet ((emit ()
                 (deflate-kit::%zstd-emit-sequence
                  output 0 history-size state literals literal-position
                  literal-length (+ offset 3) match-length position))
               (check-partial-output ()
                 ;; After an error the history is intact and the literals are
                 ;; appended exactly when the error came after that step: a bad
                 ;; literal range or a limit hit by the literals leaves nothing.
                 (let* ((data (deflate-kit::zstd-output-data output))
                        (appended (if (member scenario '(2 3)) 0 literal-length)))
                   (assert (= (+ history-size appended) (fill-pointer data)))
                   (assert (equalp history (subseq data 0 history-size)))
                   (assert (equalp (subseq literals literal-position
                                           (+ literal-position appended))
                                   (subseq data history-size
                                           (+ history-size appended)))))))
          (cond ((null expected-error)
                 (assert (= (+ literal-position literal-length) (emit)))
                 (let ((model (make-array 0 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0)))
                   (loop for octet across history do (vector-push-extend octet model))
                   (loop for index from literal-position
                           below (+ literal-position literal-length)
                         do (vector-push-extend (aref literals index) model))
                   (loop repeat match-length
                         do (vector-push-extend (aref model (- (length model) offset))
                                                model))
                   (let ((data (deflate-kit::zstd-output-data output)))
                     (assert (equalp model (subseq data 0 (fill-pointer data)))))))
                ((eq expected-error :limit)
                 (let ((condition (%prop-expect-error 'zstd-size-limit-exceeded #'emit)))
                   (assert (= limit (deflate-output-limit-limit condition)))
                   (assert (= (if (= scenario 3)
                                  (+ history-size literal-length)
                                  (+ history-size literal-length match-length))
                              (inflate-error-observed condition)))
                   (assert (= position (deflate-error-position condition)))
                   (check-partial-output)))
                (t
                 (let ((condition (%prop-expect-error 'zstd-invalid-data #'emit)))
                   (assert (eq expected-error (inflate-error-reason condition)))
                   (assert (= position (deflate-error-position condition)))
                   (check-partial-output))))))))

  (cl-weave:it-property "a raw or RLE block that would pass the output limit is refused without writing"
      ((seed (%gen-seed))
       (size (cl-weave:gen-integer :min 1 :max 301))
       (kind (%prop-gen-below 2))
       (slack (cl-weave:gen-integer :min 0 :max 6)))
    (let* ((rng (%ref-rng seed))
           (block (if (zerop kind)
                      (list :raw (%ref-random-octets rng size))
                      (list :rle (funcall rng 256) size)))
           (octets (%ref-zstd-block-bytes block t))
           (state (deflate-kit::make-zstd-frame-state :window-size (* 128 1024)
                                                      :block-max (* 128 1024))))
      (let* ((limit (max 0 (- size 1 slack)))
             (output (deflate-kit::%make-zstd-output limit))
             (condition (%prop-expect-error
                         'zstd-size-limit-exceeded
                         (lambda ()
                           (deflate-kit::%zstd-decode-block octets 0 (length octets)
                                                            output 0 state)))))
        (assert (eq :output-size-limit (inflate-error-reason condition)))
        (assert (= limit (deflate-output-limit-limit condition)))
        (assert (= size (inflate-error-observed condition)))
        (assert (= 0 (deflate-error-position condition)))
        (assert (zerop (fill-pointer (deflate-kit::zstd-output-data output)))))
      (let ((output (deflate-kit::%make-zstd-output size)))
        (multiple-value-bind (next last-p)
            (deflate-kit::%zstd-decode-block octets 0 (length octets) output 0 state)
          (assert (= (length octets) next))
          (assert last-p)
          (let ((data (deflate-kit::zstd-output-data output)))
            (assert (equalp (%ref-zstd-block-content block)
                            (subseq data 0 (fill-pointer data)))))))))

  (cl-weave:it-property "Huffman weights above 11, or too many weights, are rejected with the offending value"
      ((seed (%gen-seed))
       (count (cl-weave:gen-integer :min 1 :max 41))
       (far (cl-weave:gen-integer :min 12 :max 254))
       (near (%prop-gen-below 2))
       (place (cl-weave:gen-integer :min 0 :max 40))
       (extra (cl-weave:gen-integer :min 0 :max 40)))
    (let* ((rng (%ref-rng seed))
           ;; Half the time the smallest invalid weight, 12, where an
           ;; off-by-one in the limit hides.
           (bad (if (zerop near) 12 far))
           (weights (let ((octets (%ref-random-octets rng count)))
                      (map-into octets (lambda (value) (mod value 12)) octets)))
           (oversized (make-array (+ 256 extra) :element-type '(unsigned-byte 8)
                                                :initial-element 1)))
      (setf (aref weights (mod place count)) bad)
      (let ((condition (%prop-expect-error
                        'zstd-invalid-data
                        (lambda () (deflate-kit::%zstd-huffman-table-from-weights
                                    weights)))))
        (assert (eq :invalid-huffman-table (inflate-error-reason condition)))
        (assert (eql bad (inflate-error-detail condition))))
      (let ((condition (%prop-expect-error
                        'zstd-invalid-data
                        (lambda () (deflate-kit::%zstd-huffman-table-from-weights
                                    oversized)))))
        (assert (eq :invalid-huffman-table (inflate-error-reason condition)))
        (assert (eql (length oversized) (inflate-error-detail condition)))))))

(cl-weave:describe "cl-deflate-kit Zstandard decoder robustness"
  (cl-weave:it-fuzz "zstd-decode signals only DEFLATE errors on arbitrary octets"
      ((prefix (%prop-gen-below 3))
       (octets (cl-weave:gen-vector (%prop-gen-below 256)
                                    :min-length 0 :max-length 80)))
      (:trials 300)
    ;; A real magic number and frame header descriptor get the fuzz past the
    ;; first two checks.
    (let ((data (%prop-concat (ecase prefix
                                (0 (%ref-octets))
                                (1 (%ref-octets #x28 #xb5 #x2f #xfd))
                                (2 (%ref-octets #x28 #xb5 #x2f #xfd #x00 #x58)))
                              octets)))
      (handler-case (zstd-decode data :max-output-bytes 65536)
        (deflate-error () nil))))

  (cl-weave:it-fuzz "zstd-decode signals only DEFLATE errors on mutated fixtures and generated frames"
      ((index (%gen-zstd-subject))
       (seed (%gen-seed))
       (edits (cl-weave:gen-list
               (cl-weave:gen-tuple (cl-weave:gen-integer :min 0 :max 100000)
                                   (%prop-gen-below 256))
               :min-length 1 :max-length 5)))
      (:trials 120)
    (let ((frames (copy-seq (%zstd-subject index seed))))
      (loop for (offset value) in edits
            do (setf (aref frames (mod offset (length frames))) value))
      (handler-case (zstd-decode frames :max-output-bytes (* 1024 1024))
        (deflate-error () nil)))))
