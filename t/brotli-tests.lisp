(in-package #:deflate-kit/test)

;;; Brotli decoder specs.  Streams made of uncompressed and metadata
;;; meta-blocks are built by %REF-BROTLI-STREAM from the RFC 7932 layout.  The
;;; fixtures in t/fixtures/brotli come from the reference encoder and cover
;;; compressed meta-blocks; each is paired with the file it decodes to.

(defparameter *brotli-fixture-pairs*
  '(("empty.br" "empty") ("simple.txt.br" "simple.txt")
    ("dictionary.txt.br" "dictionary.txt") ("large.txt.br" "large.txt")
    ("cyrillic.br" "cyrillic.txt") ("cyrillic-q5.br" "cyrillic.txt")
    ("hebrew.br" "hebrew.txt") ("arabic.br" "arabic.txt") ("cjk.br" "cjk.txt"))
  "Reference-encoder streams paired with the data they decode to.")

(defvar *brotli-fixture-cache* (make-hash-table :test 'equal))

(defun %brotli-fixture (name)
  (or (gethash name *brotli-fixture-cache*)
      (setf (gethash name *brotli-fixture-cache*)
            (%read-octets (asdf:system-relative-pathname
                           "cl-deflate-kit/test"
                           (format nil "t/fixtures/brotli/~A" name))))))

(defun %brotli-random-stream (rng)
  "Return a stream of uncompressed and metadata meta-blocks, the data it
decodes to, its window code, and its meta-block pieces."
  (let* ((window (+ 10 (funcall rng 15)))
         (pieces
           (loop repeat (funcall rng 5)
                 collect (if (zerop (funcall rng 3))
                             (list :metadata
                                   (%ref-random-octets
                                    rng (if (zerop (funcall rng 4))
                                            (nth (funcall rng 6) '(1 2 255 256 257 258))
                                            (funcall rng 40))))
                             (list :data
                                   (%ref-random-octets
                                    rng (case (funcall rng 16)
                                          (0 (nth (funcall rng 3) '(65535 65536 65537)))
                                          (1 1)
                                          (t (1+ (funcall rng 80))))))))))
    (values (%ref-brotli-stream window pieces) (%ref-brotli-output pieces)
            window pieces)))

(defun %brotli-subject (index seed)
  "A stream and the data it decodes to: a reference-encoder fixture for INDEX
below 9, otherwise a stream built from SEED."
  (if (< index (length *brotli-fixture-pairs*))
      (destructuring-bind (stream data) (nth index *brotli-fixture-pairs*)
        (values (%brotli-fixture stream) (%brotli-fixture data)))
      (%brotli-random-stream (%ref-rng seed))))

(defun %gen-brotli-subject () (%prop-gen-below 24))

(defun %brotli-stream-decode (octets widths &rest keys)
  "Push OCTETS in chunks cycling through WIDTHS (or cut once, when WIDTHS is an
integer) through a stream, overwriting each pushed buffer afterwards.  The
stream must have kept its own copy: its retained input is compared with OCTETS
before finishing."
  (let ((stream (apply #'make-brotli-stream keys)) (total 0))
    (dolist (chunk (if (integerp widths)
                       (%ref-two-chunks octets widths)
                       (%ref-chunks octets widths)))
      (let ((buffer (make-array (length chunk) :element-type '(unsigned-byte 8)
                                               :adjustable t
                                               :fill-pointer (length chunk))))
        (replace buffer chunk)
        (assert (null (brotli-stream-push stream buffer)))
        (fill buffer #xa5)
        (incf total (length chunk))))
    (let ((input (deflate-kit::brotli-stream-input stream)))
      (assert (= total (fill-pointer input)))
      (assert (equalp octets (subseq input 0 total))))
    (brotli-stream-finish stream)))

(defun %check-output-limit (condition limit)
  (assert (typep condition 'deflate-output-limit))
  (assert (= limit (deflate-output-limit-limit condition)))
  (assert (eq :output-limit (inflate-error-reason condition)))
  (assert (> (inflate-error-observed condition) limit)))

(defun %brotli-rewindow (compressed window)
  "COMPRESSED with its window code replaced by the code for WINDOW."
  (let ((reader (deflate-kit::%make-brotli-bit-reader compressed))
        (bits (%ref-make-bits)))
    (deflate-kit::%brotli-read-window-bits reader)
    (let ((consumed (- (* 8 (deflate-kit::brotli-bit-reader-position reader))
                       (deflate-kit::brotli-bit-reader-bits reader))))
      (%ref-brotli-window-bits bits window)
      (loop repeat (- (* 8 (length compressed)) consumed)
            do (%ref-put bits (deflate-kit::%brotli-read-bits reader 1) 1)))
    (%ref-bits-octets bits)))

(cl-weave:describe "cl-deflate-kit Brotli stream decoding"
  (cl-weave:around-each (next)
    ;; Some subjects are the 1 MiB fixture, decoded several times per trial.
    (let ((cl-weave:*property-test-count* 40))
      (funcall next)))
  (cl-weave:it "decodes every reference-encoder fixture to its committed data"
    ;; Exhaustive over the finite fixture set; no encoder oracle is available
    ;; in the test environment, so the committed data is the oracle.
    (loop for (stream data) in *brotli-fixture-pairs*
          do (multiple-value-bind (decoded position)
                 (brotli-decode (%brotli-fixture stream))
               (assert (typep decoded '(vector (unsigned-byte 8))))
               (assert (equalp (%brotli-fixture data) decoded) () "fixture ~A" stream)
               (assert (= position (length (%brotli-fixture stream))))))
    (assert (zerop (length (%brotli-fixture "empty"))))
    (assert (= #x100000 (length (%brotli-fixture "large.txt"))))
    ;; The reference encoder leaves the final padding bits zero; setting one is
    ;; an error.
    (let* ((empty (%brotli-fixture "empty.br")) (last (1- (length empty))))
      (assert (zerop (logand #x80 (aref empty last))))
      (%prop-expect-error 'brotli-invalid-data
                          (lambda () (brotli-decode (%prop-corrupt empty last #x80))))))

  (cl-weave:it-property "decodes streams of meta-blocks and honours exact output limits"
      ((index (%gen-brotli-subject))
       (seed (%gen-seed))
       (limit (cl-weave:gen-integer :min 0 :max 5000)))
    (multiple-value-bind (stream data) (%brotli-subject index seed)
      (let ((size (length data)))
        (assert (equalp data (brotli-decode stream :unbounded t)))
        (dolist (bound (remove-duplicates (list limit 0 (max 0 (1- size)) size
                                                (1+ size))))
          (dolist (key (if (< size 100000)
                           '(:max-output-bytes :max-output)
                           '(:max-output-bytes)))
            (if (>= bound size)
                (assert (equalp data (brotli-decode stream key bound)))
                (%check-output-limit
                 (%prop-expect-error 'brotli-size-limit-exceeded
                                     (lambda () (brotli-decode stream key bound)))
                 bound)))))))

  (cl-weave:it-property "the stream decodes any chunking, copies its input, and enforces both limits"
      ((index (%gen-brotli-subject))
       (seed (%gen-seed))
       (widths (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 90)
                                  :min-length 0 :max-length 10))
       (split (cl-weave:gen-integer :min 0 :max 4000))
       (cut-pick (%prop-gen-below 4))
       (limit (cl-weave:gen-integer :min 0 :max 5000))
       (input-limit (cl-weave:gen-integer :min 0 :max 3000)))
    (multiple-value-bind (stream data) (%brotli-subject index seed)
      (let ((size (length stream)))
        (assert (equalp data (%brotli-stream-decode stream widths)))
        ;; One cut: a generated position, the middle, one octet before the end,
        ;; or one octet in.  The fixed positions reach the large fixture, which
        ;; a position below 4000 does not.
        (assert (equalp data (%brotli-stream-decode
                              stream (ecase cut-pick
                                       (0 split)
                                       (1 (floor size 2))
                                       (2 (1- size))
                                       (3 1)))))
        (assert (equalp data (%brotli-stream-decode stream widths :unbounded t)))
        (assert (equalp data (%brotli-stream-decode stream widths
                                                    :max-output-bytes
                                                    (max limit (length data)))))
        (when (plusp (length data))
          (%check-output-limit
           (%prop-expect-error
            'brotli-size-limit-exceeded
            (lambda () (%brotli-stream-decode stream widths :max-output
                                                            (1- (length data)))))
           (1- (length data))))
        ;; The push that crosses an input limit reports the attempted total.
        (dolist (bound (remove-duplicates (list input-limit 0 (max 0 (1- size))
                                                size)))
          (let ((brotli (make-brotli-stream :max-input-bytes bound)) (total 0))
            (dolist (chunk (%ref-chunks stream widths))
              (incf total (length chunk))
              (if (<= total bound)
                  (assert (null (brotli-stream-push brotli chunk)))
                  (let ((condition (%prop-expect-error
                                    'brotli-input-limit-exceeded
                                    (lambda () (brotli-stream-push brotli chunk)))))
                    (assert (typep condition 'deflate-input-limit))
                    (assert (= bound (deflate-input-limit-limit condition)))
                    (assert (eq :input-limit (inflate-error-reason condition)))
                    (assert (= total (inflate-error-observed condition)))
                    (assert (= bound (deflate-error-position condition)))
                    (let ((report (format nil "~A" condition)))
                      (assert (search (format nil "byte ~D" bound) report))
                      (assert (search (deflate-error-message condition) report)))
                    (return))))))
        ;; A finished stream refuses more work.
        (let ((brotli (make-brotli-stream)))
          (brotli-stream-push brotli stream)
          (brotli-stream-finish brotli)
          (dolist (call (list (lambda () (brotli-stream-push brotli stream))
                              (lambda () (brotli-stream-finish brotli))))
            (let ((condition (%prop-expect-error 'brotli-invalid-data call)))
              (assert (eq :stream-finished (inflate-error-reason condition)))))))))

  (cl-weave:it-property "every strict prefix of a stream, and a stream followed by more octets, is rejected"
      ((index (%gen-brotli-subject))
       (seed (%gen-seed))
       (cuts (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 4000)
                                :min-length 0 :max-length 6))
       (extra (cl-weave:gen-integer :min 1 :max 5)))
    (multiple-value-bind (stream data) (%brotli-subject index seed)
      (declare (ignore data))
      (let* ((size (length stream))
             (positions (if (<= size 600)
                            (loop for cut from 0 below size collect cut)
                            (remove-duplicates
                             (remove-if (lambda (cut) (>= cut size))
                                        (append (list 0 1 2 3 (floor size 2)
                                                      (- size 2) (- size 1))
                                                cuts)))))
             (generated (>= index 9)))
        (dolist (cut positions)
          (let ((condition (%prop-expect-error
                            'brotli-invalid-data
                            (lambda () (brotli-decode (subseq stream 0 cut))))))
            (assert (typep condition 'deflate-error))
            (when generated
              ;; Every prefix of a generated stream ends inside some field.
              (assert (eq :truncated-input (inflate-error-reason condition)))
              (let ((position (deflate-error-position condition)))
                (assert (integerp position))
                (assert (eql position (inflate-error-detail condition)))
                (let ((report (format nil "~A" condition)))
                  (assert (search (format nil "byte ~D" position) report))
                  (assert (search (deflate-error-message condition) report)))))))
        ;; Any octets after the final meta-block are rejected, one-shot and streamed.
        (let ((condition (%prop-expect-error
                          'brotli-invalid-data
                          (lambda ()
                            (brotli-decode (%prop-concat
                                            stream (%ref-random-octets
                                                    (%ref-rng seed) extra)))))))
          (assert (eq :trailing-input (inflate-error-reason condition))))
        (%prop-expect-error
         'brotli-invalid-data
         (lambda ()
           (let ((brotli (make-brotli-stream)))
             (brotli-stream-push brotli (subseq stream 0 (1- size)))
             (brotli-stream-finish brotli)))))))

  (cl-weave:it-property "a set bit anywhere in the final padding is rejected"
      ((seed (%gen-seed)))
    (multiple-value-bind (stream data window pieces)
        (%brotli-random-stream (%ref-rng seed))
      ;; The final empty meta-block is the two bits 11; whatever follows them
      ;; in the last octet is padding.  After a data piece they open a fresh
      ;; octet; otherwise they follow the window code.  Every padding bit is
      ;; set in turn.
      (let* ((prefix-bits (cond ((= window 16) 1) ((<= 18 window 24) 4) (t 7)))
             (padding-start (if pieces 2 (mod (+ prefix-bits 2) 8))))
        (assert (equalp data (brotli-decode stream)))
        (loop for index from padding-start below 8
              do (let* ((damaged (%prop-corrupt stream (1- (length stream))
                                                (ash 1 index)))
                        (condition (%prop-expect-error
                                    'brotli-invalid-data
                                    (lambda () (brotli-decode damaged)))))
                   (assert (typep condition 'deflate-error) ()
                           "padding bit ~D was accepted" index)))))))

(cl-weave:describe "cl-deflate-kit Brotli window codes"
  (cl-weave:it "decodes the simple fixture under every window code from 10 to 24"
    ;; Finite domain: the fifteen valid window codes.
    (let ((simple (%brotli-fixture "simple.txt.br"))
          (data (%brotli-fixture "simple.txt")))
      (loop for window from 10 to 24
            do (assert (equalp data (brotli-decode (%brotli-rewindow simple window)))
                       () "window ~D" window))))

  (cl-weave:it-property "a reserved window code is rejected whatever follows it"
      ((high-bit (%prop-gen-below 2))
       (tail (cl-weave:gen-integer :min 0 :max 6))
       (seed (%gen-seed)))
    ;; The seven bits 1000001 are reserved; the eighth bit and the octets
    ;; after the first are free.
    (let ((octets (%prop-concat (%ref-octets (logior #x11 (ash high-bit 7)))
                                (%ref-random-octets (%ref-rng seed) tail))))
      (let ((condition (%prop-expect-error 'brotli-invalid-data
                                           (lambda () (brotli-decode octets)))))
        (assert (eq :reserved-window-size (inflate-error-reason condition)))))))

(cl-weave:describe "cl-deflate-kit Brotli limits and defaults"
  (cl-weave:it "reports ill-typed and conflicting limits as invalid data"
    ;; Finite domain: each limit keyword of each entry point against bad values.
    (dolist (keyword '(:max-output-bytes :max-output))
      (dolist (bad '("bad" 1.5 -1 :four 1/2))
        (dolist (call (list (lambda () (brotli-decode (%ref-octets 6) keyword bad))
                            (lambda () (make-brotli-stream keyword bad))))
          (let ((condition (%prop-expect-error 'brotli-invalid-data call)))
            (assert (not (typep condition 'type-error)))
            (assert (eq :invalid-output-limit (inflate-error-reason condition)))))))
    (dolist (bad '("bad" 1.5 -1 :four))
      (let ((condition (%prop-expect-error
                        'brotli-invalid-data
                        (lambda () (make-brotli-stream :max-input-bytes bad)))))
        (assert (eq :invalid-input-limit (inflate-error-reason condition)))))
    (dolist (call (list (lambda () (brotli-decode (%ref-octets 6) :max-output 8
                                                                   :max-output-bytes 9))
                        (lambda () (brotli-decode (%ref-octets 6) :unbounded t
                                                                   :max-output 8))
                        (lambda () (brotli-decode (%ref-octets 6) :unbounded t
                                                                   :max-output-bytes 8))
                        (lambda () (make-brotli-stream :max-output 8 :max-output-bytes 9))
                        (lambda () (make-brotli-stream :unbounded t :max-output 8))
                        (lambda () (make-brotli-stream :unbounded t
                                                       :max-output-bytes 8))))
      (let ((condition (%prop-expect-error 'brotli-invalid-data call)))
        (assert (eq :conflicting-output-limits (inflate-error-reason condition)))))
    (%prop-expect-error 'brotli-invalid-data (lambda () (brotli-decode "text")))
    (%prop-expect-error 'brotli-invalid-data
                        (lambda () (brotli-stream-push (make-brotli-stream) 5))))

  (cl-weave:it-property "repeated empty pushes keep the retained input at zero length, fill-pointer and capacity"
      ((count (cl-weave:gen-integer :min 0 :max 200))
       (limit (%prop-gen-below 3))
       (kind (%prop-gen-below 3)))
    ;; A zero input limit accepts empty pushes, and none of them may allocate.
    (let ((stream (make-brotli-stream :max-input-bytes limit)))
      (dotimes (push count)
        (let ((empty (ecase kind
                       (0 (%ref-octets))
                       (1 (make-array 0 :element-type '(unsigned-byte 8)
                                        :adjustable t :fill-pointer 0))
                       (2 (vector)))))
          (assert (null (brotli-stream-push stream empty)))
          (let ((input (deflate-kit::brotli-stream-input stream)))
            (assert (zerop (fill-pointer input)))
            (assert (zerop (length input)))
            (assert (zerop (array-total-size input))))))))

  (cl-weave:it "applies the default 16 MiB output and input caps"
    ;; Single point: the defaults are constants.
    (assert (= (* 16 1024 1024) deflate-kit::+brotli-default-max-output-bytes+))
    (assert (= (* 16 1024 1024)
               (deflate-kit::brotli-stream-max-input-bytes (make-brotli-stream))))
    (assert (= (* 16 1024 1024)
               (deflate-kit::brotli-stream-max-output-bytes (make-brotli-stream))))
    (assert (null (deflate-kit::brotli-stream-max-output-bytes
                   (make-brotli-stream :unbounded t))))))

(defun %check-huffman-lengths (lengths)
  "Assert that building a prefix code from LENGTHS succeeds exactly when the
lengths are complete (Kraft sum 1) or name a single symbol, and otherwise
reports the matching reason."
  (let* ((used (remove 0 (coerce lengths 'list)))
         (kraft (reduce #'+ (mapcar (lambda (length) (/ 1 (expt 2 length))) used)))
         (reason (lambda ()
                   (inflate-error-reason
                    (%prop-expect-error
                     'brotli-invalid-data
                     (lambda () (deflate-kit::%brotli-build-huffman-table lengths)))))))
    (cond ((null used) (assert (eq :empty-tree (funcall reason)) () "~S" lengths))
          ((> kraft 1) (assert (eq :oversubscribed-tree (funcall reason)) () "~S" lengths))
          ((and (< kraft 1) (> (length used) 1))
           (assert (eq :incomplete-tree (funcall reason)) () "~S" lengths))
          (t
           (let ((table (deflate-kit::%brotli-build-huffman-table lengths)))
             (assert (= (reduce #'max used)
                        (deflate-kit::brotli-huffman-table-max-length table)))
             (assert (= (length used)
                        (length (deflate-kit::brotli-huffman-table-symbols table)))))))))

(cl-weave:describe "cl-deflate-kit Brotli tables and helpers"
  (cl-weave:it "the UTF-8 context tables match their RFC 7932 section 7.1 checksums"
    ;; Single points: the two published 256-entry tables and the signed-class
    ;; table derived from the library's classifier.
    (let ((lut2 (make-array 256 :element-type '(unsigned-byte 8))))
      (dotimes (byte 256)
        (setf (aref lut2 byte) (deflate-kit::%brotli-signed-lut byte)))
      (assert (and (= 256 (length deflate-kit::+brotli-utf8-lut0+))
                   (= #x8e91efb7 (%prop-crc32 deflate-kit::+brotli-utf8-lut0+))))
      (assert (and (= 256 (length deflate-kit::+brotli-utf8-lut1+))
                   (= #xd01a32f4 (%prop-crc32 deflate-kit::+brotli-utf8-lut1+))))
      (assert (and (= 256 (length lut2))
                   (= #x0dd7a0d6 (%prop-crc32 lut2))))))

  (cl-weave:it "literal contexts match the RFC definitions for every mode and byte pair"
    ;; Exhaustive over 4 modes and 256 x 256 previous-byte pairs.
    (flet ((signed (byte) (deflate-kit::%brotli-signed-lut byte)))
      (dotimes (mode 4)
        (dotimes (previous 256)
          (dotimes (before 256)
            (assert (= (ecase mode
                         (0 (logand previous #x3f))
                         (1 (ash previous -2))
                         (2 (logior (aref deflate-kit::+brotli-utf8-lut0+ previous)
                                    (aref deflate-kit::+brotli-utf8-lut1+ before)))
                         (3 (logior (ash (signed previous) 3) (signed before))))
                       (deflate-kit::%brotli-literal-context mode previous before))
                    () "mode ~D previous ~D before ~D" mode previous before)))))
    ;; Hand-derived values from the RFC tables, one per mode.
    (assert (= 43 (deflate-kit::%brotli-literal-context 0 #xab 0)))
    (assert (= 42 (deflate-kit::%brotli-literal-context 1 #xab 0)))
    (assert (= 51 (deflate-kit::%brotli-literal-context 2 #x41 #x61)))
    (assert (= 28 (deflate-kit::%brotli-literal-context 3 #x7f #x80))))

  (cl-weave:it-property "short distance codes resolve against the distance cache as RFC 7932 section 4 defines"
      ((seed (%gen-seed))
       (code (%prop-gen-below 16)))
    (let* ((rng (%ref-rng seed))
           (cache (coerce (loop repeat 4 collect (1+ (funcall rng 1000))) 'vector))
           (deltas '(-1 1 -2 2 -3 3))
           (expected (cond ((< code 4) (aref cache code))
                           ((< code 10) (+ (aref cache 0) (nth (- code 4) deltas)))
                           (t (+ (aref cache 1) (nth (- code 10) deltas))))))
      (assert (= expected (deflate-kit::%brotli-resolve-short-distance cache code)))
      ;; Pushing a distance shifts the cache and drops the oldest entry.
      (let ((updated (copy-seq cache)) (distance (1+ (funcall rng 1000))))
        (deflate-kit::%brotli-update-distance-cache updated distance)
        (assert (equalp (vector distance (aref cache 0) (aref cache 1) (aref cache 2))
                        updated)))))

  (cl-weave:it-property "a back reference copies overlapping history, and bad distances and limits are reported"
      ((seed (%gen-seed))
       (history-size (cl-weave:gen-integer :min 0 :max 40))
       (distance (cl-weave:gen-integer :min -3 :max 45))
       (length (cl-weave:gen-integer :min 0 :max 30))
       (limit-choice (cl-weave:gen-integer :min 0 :max 90)))
    (let* ((rng (%ref-rng seed))
           (history (%ref-random-octets rng history-size))
           (limit (if (> limit-choice 60) nil limit-choice))
           (output (make-array history-size :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer history-size
                                            :initial-contents history)))
      (flet ((copy () (deflate-kit::%brotli-copy-reference output distance length limit)))
        (cond ((<= distance 0)
               (let ((condition (%prop-expect-error 'brotli-invalid-data #'copy)))
                 (assert (eq :invalid-distance (inflate-error-reason condition)))
                 (assert (eql distance (inflate-error-detail condition)))))
              ((> distance history-size)
               (let ((condition (%prop-expect-error 'brotli-invalid-data #'copy)))
                 (assert (eq :distance-before-output (inflate-error-reason condition)))))
              ((and limit (plusp length) (> (+ history-size length) limit))
               (let ((condition (%prop-expect-error 'brotli-size-limit-exceeded #'copy)))
                 (assert (= limit (deflate-output-limit-limit condition)))
                 (assert (= (1+ (max limit history-size))
                            (inflate-error-observed condition)))))
              (t
               (assert (= length (copy)))
               (let ((model (make-array history-size :element-type '(unsigned-byte 8)
                                                     :adjustable t :fill-pointer t
                                                     :initial-contents history)))
                 (loop repeat length
                       do (vector-push-extend (aref model (- (length model) distance))
                                              model))
                 (assert (equalp model (subseq output 0 (fill-pointer output))))))))))

  (cl-weave:it-property "a prefix code is built exactly when its lengths are complete or name a single symbol"
      ((seed (%gen-seed))
       (leaves (cl-weave:gen-integer :min 1 :max 31))
       (mutation (%prop-gen-below 4)))
    (let* ((rng (%ref-rng seed))
           (depths (list 0)))
      ;; Split leaves to get a complete code, then optionally break it.
      (dotimes (step (1- leaves))
        (let* ((candidates (remove-if (lambda (depth) (>= depth 15)) depths))
               (chosen (and candidates (nth (funcall rng (length candidates)) candidates))))
          (when chosen
            (setf depths (append (list (1+ chosen) (1+ chosen))
                                 (remove chosen depths :count 1))))))
      (let* ((lengths (make-array (+ (length depths) (funcall rng 4))
                                  :initial-element 0))
             (slots (loop for index below (length lengths) collect index))
             (used-slots (loop for depth in depths
                               collect (let ((slot (nth (funcall rng (length slots)) slots)))
                                         (setf slots (remove slot slots))
                                         (setf (aref lengths slot) depth)
                                         slot)))
             (victim (nth (funcall rng (length used-slots)) used-slots)))
        (case mutation
          (1 (when (< (aref lengths victim) 15) (incf (aref lengths victim))))
          (2 (when (> (aref lengths victim) 1) (decf (aref lengths victim))))
          ;; Arbitrary short arrays of short lengths: both broken and complete
          ;; codes over a few symbols, such as #(2 2) and #(1 1 1).
          (3 (let ((maximum (1+ (funcall rng 4))))
               (setf lengths (make-array (1+ (funcall rng 8))))
               (dotimes (index (length lengths))
                 (setf (aref lengths index) (funcall rng (1+ maximum)))))))
        (%check-huffman-lengths lengths))))

  (cl-weave:it "every array of up to four code lengths from 0 to 4 is classified by its Kraft sum"
    ;; Exhaustive over 5^1 + ... + 5^4 arrays: it includes the incomplete
    ;; #(2 2), the oversubscribed #(1 1 1), the empty tree and every complete code.
    (loop for size from 1 to 4
          do (dotimes (code (expt 5 size))
               (let ((lengths (make-array size)))
                 (dotimes (index size)
                   (setf (aref lengths index) (mod (floor code (expt 5 index)) 5)))
                 (%check-huffman-lengths lengths))))))

(defun %ref-brotli-transform (word prefix kind suffix)
  "RFC 7932 section 8 and Appendix B: PREFIX, WORD transformed by KIND, SUFFIX.
KIND is the reference decoder's transform type: 0 identity, 1-9 omit that many
octets from the end, 10 upper-case the first character, 11 upper-case every
character, 12-20 omit kind-11 octets from the start.  The second value is true
when an upper-casing step reaches past the end of the transformed word, a case
the RFC text does not pin down."
  (let* ((length (length word))
         (body (cond ((<= 1 kind 9) (subseq word 0 (max 0 (- length kind))))
                     ((<= 12 kind 20) (subseq word (min length (- kind 11))))
                     (t (copy-seq word))))
         (past-the-end nil))
    (labels ((flip (position mask)
               (if (< position (length body))
                   (setf (aref body position) (logxor (aref body position) mask))
                   (setf past-the-end t)))
             (ferment (position)
               (let ((first (aref body position)))
                 (cond ((< first #xc0)
                        (when (<= 97 first 122) (flip position 32))
                        1)
                       ((< first #xe0) (flip (+ position 1) 32) 2)
                       (t (flip (+ position 2) 5) 3)))))
      (case kind
        (10 (when (plusp (length body)) (ferment 0)))
        (11 (let ((position 0))
              (loop while (< position (length body))
                    do (incf position (ferment position)))))))
    (values (%prop-concat prefix body suffix) past-the-end)))

(defun %brotli-dictionary-octets (length index)
  (let ((start (+ (aref deflate-kit::+brotli-dictionary-offsets+ length)
                  (* length index))))
    (subseq deflate-kit::+brotli-dictionary+ start (+ start length))))

(defun %check-dictionary-word (length index transform)
  "Copy word INDEX of LENGTH under TRANSFORM and compare it with the reference."
  (let* ((bits (aref deflate-kit::+brotli-dictionary-length-bits+ length))
         (entry (aref deflate-kit::+brotli-dictionary-transforms+ transform))
         (output (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0)))
    (multiple-value-bind (expected past-the-end)
        (%ref-brotli-transform (%brotli-dictionary-octets length index)
                               (aref entry 0) (aref entry 1) (aref entry 2))
      (assert (= (length expected)
                 (deflate-kit::%brotli-copy-dictionary-word
                  output length (+ 1 (ash transform bits) index) 0
                  (length expected) nil))
              () "length ~D index ~D transform ~D" length index transform)
      (assert (= (length expected) (length output)))
      (unless past-the-end
        (assert (equalp expected (subseq output 0 (length output))) ()
                "length ~D index ~D transform ~D" length index transform))
      expected)))

(defun %ref-context-map (octets contexts trees)
  "RFC 7932 section 7.3: the context map in OCTETS, or :INVALID.  Run lengths
may not pass the end of the map, and every tree must be used."
  (handler-case
      (let* ((reader (deflate-kit::%make-brotli-bit-reader octets))
             (map (make-array contexts :initial-element 0)))
        (flet ((bits (count) (deflate-kit::%brotli-read-bits reader count)))
          (when (> trees 1)
            (let* ((rle-max (if (zerop (bits 1)) 0 (1+ (bits 4))))
                   (table (deflate-kit::%brotli-read-huffman-table reader (+ trees rle-max)))
                   (position 0))
              (loop while (< position contexts)
                    do (let ((code (deflate-kit::%brotli-decode-symbol reader table)))
                         (cond ((zerop code) (incf position))
                               ((<= code rle-max)
                                (let ((run (+ (ash 1 code) (bits code))))
                                  (when (> (+ position run) contexts)
                                    (return-from %ref-context-map :invalid))
                                  (incf position run)))
                               (t (when (>= (- code rle-max) trees)
                                    (return-from %ref-context-map :invalid))
                                  (setf (aref map position) (- code rle-max))
                                  (incf position)))))
              ;; The inverse move-to-front transform, when its flag is set.
              (when (= 1 (bits 1))
                (let ((front (loop for value below 256 collect value)))
                  (dotimes (index contexts)
                    (let ((value (nth (aref map index) front)))
                      (setf (aref map index) value
                            front (cons value (remove value front :count 1))))))))))
        (if (and (every (lambda (value) (< value trees)) map)
                 (loop for tree below trees always (find tree map)))
            map
            :invalid))
    (brotli-invalid-data () :invalid)))

(defun %single-symbol-table (symbol alphabet)
  "A prefix code over ALPHABET symbols in which only SYMBOL is used, so that
decoding it reads no bits."
  (let ((lengths (make-array alphabet :initial-element 0)))
    (setf (aref lengths symbol) 1)
    (deflate-kit::%brotli-build-huffman-table lengths)))

(cl-weave:describe "cl-deflate-kit Brotli static dictionary, block switching and context maps"
  (cl-weave:it "every transform of the first and last word of every length matches the reference"
    ;; Exhaustive over the 121 transforms and the lengths 4 to 24.
    (dotimes (transform (length deflate-kit::+brotli-dictionary-transforms+))
      (loop for length from 4 to 24
            for words = (ash 1 (aref deflate-kit::+brotli-dictionary-length-bits+ length))
            do (dolist (index (list 0 1 (1- words)))
                 (%check-dictionary-word length index transform))))
    ;; The first four-octet word is "time"; transform 4 capitalizes it and appends a space.
    (assert (equalp (%prop-string-octets "Time ") (%check-dictionary-word 4 0 4))))

  (cl-weave:it-property "a dictionary reference copies the transformed word, or reports what is wrong with it"
      ((length (cl-weave:gen-integer :min 4 :max 24))
       (raw (cl-weave:gen-integer :min 0 :max 8190))
       (transform (cl-weave:gen-integer :min 0 :max 120))
       (scenario (%prop-gen-below 5)))
    (let* ((bits (aref deflate-kit::+brotli-dictionary-length-bits+ length))
           (index (mod raw (ash 1 bits)))
           (expected (%check-dictionary-word length index transform))
           (output (make-array 0 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)))
      (flet ((copy (word-length word-id remaining limit)
               (deflate-kit::%brotli-copy-dictionary-word
                output word-length (+ 1 word-id) 0 remaining limit)))
        (let ((word-id (+ (ash transform bits) index)))
          (ecase scenario
            (0)
            ;; A word longer than what is left of the meta-block.
            (1 (when (plusp (length expected))
                 (let ((condition (%prop-expect-error
                                   'brotli-invalid-data
                                   (lambda () (copy length word-id
                                                    (1- (length expected)) nil)))))
                   (assert (eq :dictionary-word-overrun (inflate-error-reason condition))))))
            ;; A transform number past the 121 defined ones.
            (2 (let ((condition (%prop-expect-error
                                 'brotli-invalid-data
                                 (lambda () (copy length
                                                  (+ (ash (+ 121 (mod raw 100)) bits) index)
                                                  1000 nil)))))
                 (assert (eq :invalid-dictionary-reference (inflate-error-reason condition)))))
            ;; A word length outside 4 to 24.
            (3 (let ((condition (%prop-expect-error
                                 'brotli-invalid-data
                                 (lambda () (copy (if (evenp raw) (mod raw 4) (+ 25 (mod raw 10)))
                                                  word-id 1000 nil)))))
                 (assert (eq :invalid-dictionary-length (inflate-error-reason condition)))))
            ;; An output limit below the word's size.
            (4 (when (plusp (length expected))
                 (let ((condition (%prop-expect-error
                                   'brotli-size-limit-exceeded
                                   (lambda () (copy length word-id 1000
                                                    (1- (length expected)))))))
                   (assert (= (1- (length expected)) (deflate-output-limit-limit condition)))
                   (assert (= (length expected) (inflate-error-observed condition)))))))))))

  (cl-weave:it "block switching follows RFC 7932 section 6 for every type count, state and type code"
    ;; Exhaustive over 2 to 6 block types, every current and previous type,
    ;; every block-type code of the alphabet, and every block-length extra value.
    (loop for type-count from 2 to 6
          do (dotimes (current type-count)
               (dotimes (previous type-count)
                 (dotimes (code (+ type-count 2))
                   (dotimes (extra 4)
                     (let* ((reader (deflate-kit::%make-brotli-bit-reader (%ref-octets extra)))
                            (state (deflate-kit::%make-brotli-block-state
                                    :type-count type-count
                                    :type-tree (%single-symbol-table code (+ type-count 2))
                                    :count-tree (%single-symbol-table 0 26)
                                    :current-type current :previous-type previous
                                    :remaining 0))
                            (next (case code
                                    (0 previous)
                                    (1 (mod (1+ current) type-count))
                                    (t (- code 2)))))
                       (assert (= next (deflate-kit::%brotli-switch-block-if-needed
                                        reader state)))
                       (assert (= current (deflate-kit::brotli-block-state-previous-type state)))
                       (assert (= next (deflate-kit::brotli-block-state-current-type state)))
                       ;; Block-length code 0 is an offset of 1 plus two extra bits.
                       (assert (= (1+ extra) (deflate-kit::brotli-block-state-remaining state)))
                       ;; The type changes only after the block's octets are used up.
                       (loop repeat (1+ extra)
                             do (assert (= next (deflate-kit::%brotli-switch-block-if-needed
                                                 reader state)))
                                (deflate-kit::%brotli-decrement-block-count state))
                       (assert (zerop (deflate-kit::brotli-block-state-remaining state)))))))))
    ;; With one block type there is nothing to switch.
    (let ((state (deflate-kit::%make-brotli-block-state :type-count 1)))
      (assert (= 0 (deflate-kit::%brotli-switch-block-if-needed
                    (deflate-kit::%make-brotli-bit-reader (%ref-octets)) state)))))

  (cl-weave:it "every two-octet context map is read as the RFC describes, or rejected, exactly as the decoder does"
    ;; Exhaustive over the 65536 two-octet inputs for four map shapes, against
    ;; a second reading of RFC 7932 section 7.3 that shares only the bit reader
    ;; and the prefix-code reader with the decoder.
    (let ((read 0) (rejected 0))
      (dolist (shape '((64 2) (8 3) (4 2) (5 4)))
        (destructuring-bind (contexts trees) shape
          (dotimes (first 256)
            (dotimes (second 256)
              (let* ((octets (%ref-octets first second))
                     (expected (%ref-context-map octets contexts trees))
                     (actual (handler-case
                                 (deflate-kit::%brotli-read-context-map
                                  (deflate-kit::%make-brotli-bit-reader octets)
                                  contexts trees)
                               (brotli-invalid-data () :invalid))))
                (if (eq expected :invalid) (incf rejected) (incf read))
                (assert (equalp expected actual) ()
                        "octets ~D ~D, ~D contexts, ~D trees" first second contexts trees))))))
      ;; Both outcomes occur, so the enumeration is not vacuous.
      (assert (plusp read))
      (assert (plusp rejected)))
    ;; #x02 is RLEMAX=0 and a one-symbol tree whose only symbol is 0: all 64
    ;; entries decode to 0, which omits the second tree.
    (let ((condition (%prop-expect-error
                      'brotli-invalid-data
                      (lambda ()
                        (deflate-kit::%brotli-read-context-map
                         (deflate-kit::%make-brotli-bit-reader (%ref-octets #x02))
                         64 2)))))
      (assert (eq :invalid-context-map (inflate-error-reason condition))))))

(cl-weave:describe "cl-deflate-kit Brotli hand-assembled meta-blocks"
  (cl-weave:it "decodes the compressed meta-blocks assembled by hand from RFC 7932"
    ;; Examples, kept: each stream is one compressed meta-block built bit by
    ;; bit.  Generating others needs an encoder for prefix codes, context maps
    ;; and commands, and the test environment has none.
    (flet ((decode (&rest octets) (brotli-decode (apply #'%ref-octets octets))))
      ;; One-symbol simple prefix trees decode an explicit distance.
      (assert (equalp (%prop-string-octets "AAAAA")
                      (decode #x82 #x00 #x00 #x00 #x44 #x50 #x28 #x12 #x10)))
      ;; One-shot decoding resets the distance cache before a dictionary reference.
      (assert (equalp (%prop-string-octets "left")
                      (decode #x62 #x00 #x00 #x00 #x04 #x40 #x08 #x10 #x00)))
      ;; Distance code 10 resolves to the second-to-last distance minus one,
      ;; which here is zero.
      (let ((condition (%prop-expect-error
                        'brotli-invalid-data
                        (lambda ()
                          (decode #x42 #x01 #x00 #x04 #x44 #x50
                                  #x29 #x00 #x48 #x29 #x20 #x3e)))))
        (assert (eq :invalid-distance (inflate-error-reason condition))))))

  (cl-weave:it "reads the block-switch state from hand-assembled prefix codes"
    ;; Example, kept: the two prefix codes the state reads (block types and
    ;; block counts) are assembled by hand; writing them needs a prefix-code
    ;; encoder.  The transitions themselves are enumerated above.
    (flet ((pack (bits)
             (let ((octets (make-array (ceiling (length bits) 8)
                                       :element-type '(unsigned-byte 8)
                                       :initial-element 0)))
               (loop for bit in bits for index from 0
                     do (setf (aref octets (floor index 8))
                              (logior (aref octets (floor index 8))
                                      (ash bit (mod index 8)))))
               octets)))
      (let* ((reader (deflate-kit::%make-brotli-bit-reader
                      (pack '(1 0 1 0 0 0 1 0
                              1 0 0 0 0 0 0 0 0
                              0 0
                              1
                              0 0))))
             (state (deflate-kit::%brotli-read-block-state reader 2)))
        (assert (= 0 (deflate-kit::%brotli-switch-block-if-needed reader state)))
        (deflate-kit::%brotli-decrement-block-count state)
        (assert (= 1 (deflate-kit::%brotli-switch-block-if-needed reader state)))))))

(cl-weave:describe "cl-deflate-kit Brotli decoder robustness"
  (cl-weave:it-fuzz "brotli-decode signals only DEFLATE errors on arbitrary octets"
      ((octets (cl-weave:gen-vector (%prop-gen-below 256)
                                    :min-length 0 :max-length 80)))
      (:trials 300)
    (handler-case (brotli-decode (coerce octets '(vector (unsigned-byte 8)))
                                 :max-output-bytes 65536)
      (deflate-error () nil)))

  (cl-weave:it-fuzz "brotli-decode signals only DEFLATE errors on mutated fixtures and generated streams"
      ((index (%gen-brotli-subject))
       (seed (%gen-seed))
       (edits (cl-weave:gen-list
               (cl-weave:gen-tuple (cl-weave:gen-integer :min 0 :max 100000)
                                   (%prop-gen-below 256))
               :min-length 1 :max-length 5)))
      (:trials 120)
    (let ((stream (copy-seq (%brotli-subject index seed))))
      (loop for (offset value) in edits
            do (setf (aref stream (mod offset (length stream))) value))
      (handler-case (brotli-decode stream :max-output-bytes (* 1024 1024))
        (deflate-error () nil)))))
