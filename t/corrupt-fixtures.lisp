(in-package #:deflate-kit/test)

;;; Shared generators and helpers for the property specs in this file and in
;;; codec-property-tests.lisp.  Inputs are described by small integer recipes
;;; (shape kind, seed, length) and expanded inside the property body, because
;;; GEN-MAP does not shrink: integer recipes shrink to a short, readable input.

(defparameter *prop-shape-kinds* '(:random :zeros :runs :text :periodic :ramp)
  "Input shapes: noise, one repeated byte, random runs, words, a repeating
random pattern (long-distance matches), and a counting ramp.")

(defparameter *prop-words*
  #("the" "quick" "brown" "fox" "deflate" "window" "gzip" "stream"
    "block" "kit" "lisp" "of" "and" "a" "to" "in"))

(defparameter *prop-header-strings*
  (list nil "" "a" "first.bin" "name with spaces"
        (map 'string #'code-char '(1 127 128 233 255)))
  "FNAME/FCOMMENT choices: absent, empty, ASCII, and 8-bit text.")

(defun %prop-octets (kind seed length)
  "Return LENGTH octets of shape KIND, determined by SEED."
  (let ((out (make-array length :element-type '(unsigned-byte 8)))
        (state (logand (+ (* (1+ seed) 2654435761) 88172645463325252)
                       #xffffffffffffffff))
        (index 0))
    (labels ((next ()
               (setf state (logand (+ (* state 6364136223846793005)
                                      1442695040888963407)
                                   #xffffffffffffffff))
               (ldb (byte 16 40) state))
             (below (limit) (mod (next) limit))
             (emit (value)
               (when (< index length)
                 (setf (aref out index) value)
                 (incf index))))
      (ecase kind
        (:random (loop while (< index length) do (emit (below 256))))
        (:zeros (let ((value (below 256)))
                  (loop while (< index length) do (emit value))))
        (:runs (loop while (< index length)
                     do (let ((value (below 256)) (count (1+ (below 300))))
                          (loop repeat count do (emit value)))))
        (:text (loop while (< index length)
                     do (loop for char across (aref *prop-words*
                                                    (below (length *prop-words*)))
                              do (emit (char-code char)))
                        (emit (if (zerop (below 8)) 10 32))))
        (:periodic (let* ((period (1+ (below 1024)))
                          (pattern (coerce (loop repeat period collect (below 256))
                                           'vector)))
                     (loop for position from 0
                           while (< index length)
                           do (emit (aref pattern (mod position period))))))
        (:ramp (loop while (< index length)
                     do (emit (mod (+ seed index) 256))))))
    out))

;;; cl-weave v1.3.0 draws integers as (mod state limit) from a linear
;;; congruential generator modulo 2^31 (unchanged in v1.6.0).  The low bits of
;;; such a generator repeat with a short period, so when a property draws a
;;; fixed number of values per trial, a binding whose range size is a power of
;;; two can take the same value in every trial, and two adjacent bindings with
;;; even range sizes are functionally dependent.  Every generator below
;;; therefore draws from a range of odd size; empty and tiny lengths are
;;; covered by exhaustive specs.

(defun %prop-gen-below (count)
  "Generate an integer in [0, COUNT) from an odd-sized underlying range."
  (let ((size (if (oddp count) count (1+ count))))
    (cl-weave:gen-map (lambda (value) (mod value count))
                      (cl-weave:gen-integer :min 0 :max (1- size)))))

(defun %prop-gen-pick (choices)
  (cl-weave:gen-map (lambda (index) (nth index choices))
                    (%prop-gen-below (length choices))))

(defun %prop-gen-length (max-length)
  "MAX-LENGTH must be even so that the range has an odd number of values."
  (cl-weave:gen-integer :min 0 :max max-length))

(defun %prop-gen-shape (&key (max-length 4200))
  (cl-weave:gen-tuple (%prop-gen-pick *prop-shape-kinds*)
                      (cl-weave:gen-integer :min 0 :max 65534)
                      (%prop-gen-length max-length)))

(defun %prop-gen-level () (%prop-gen-below 10))

(defun %prop-gen-header-string ()
  (%prop-gen-pick *prop-header-strings*))

(defun %prop-shape-octets (shape) (apply #'%prop-octets shape))

(defun %prop-string-octets (string)
  (and string (map '(vector (unsigned-byte 8)) #'char-code string)))

(defun %prop-concat (&rest vectors)
  (apply #'concatenate '(vector (unsigned-byte 8)) vectors))

(defun %prop-gzip-header-length (name comment)
  "Length of a gzip header that carries NAME and COMMENT (strings or NIL)."
  (+ 10 (if name (1+ (length name)) 0) (if comment (1+ (length comment)) 0)))

(defun %prop-corrupt (octets index mask)
  "Return a copy of OCTETS with MASK xor-ed into the octet at INDEX."
  (let ((copy (copy-seq octets)))
    (setf (aref copy index) (logxor (aref copy index) mask))
    copy))

(defun %prop-condition (thunk)
  "Return the ERROR THUNK signals, or NIL when it returns normally."
  (handler-case (progn (funcall thunk) nil)
    (error (condition) condition)))

(defun %prop-expect-error (type thunk)
  "Assert that THUNK signals an error of TYPE and return that condition."
  (let ((condition (%prop-condition thunk)))
    (assert (typep condition type) ()
            "Expected ~S, got ~A."
            type
            (if condition
                (format nil "~S: ~A" (type-of condition) condition)
                "a normal return"))
    condition))

(defun %prop-adler32 (octets)
  "Bitwise RFC 1950 reference, independent of the library's ADLER32."
  (let ((a 1) (b 0))
    (loop for octet across octets
          do (setf a (mod (+ a octet) 65521)
                   b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun %prop-crc32 (octets)
  "Bitwise RFC 1952 reference, independent of the library's CRC32."
  (let ((crc #xffffffff))
    (loop for octet across octets
          do (setf crc (logxor crc octet))
             (dotimes (bit 8)
               (setf crc (if (logbitp 0 crc)
                             (logxor (ash crc -1) #xedb88320)
                             (ash crc -1)))))
    (logxor crc #xffffffff)))

(defun %prop-u32-le (octets index)
  (loop for offset below 4
        sum (ash (aref octets (+ index offset)) (* 8 offset))))

(deftype %prop-container-error ()
  "What a damaged gzip or zlib stream may signal: framing, raw payload, or
checksum errors, never a limit error and never a bare DEFLATE-ERROR."
  '(or invalid-container-error inflate-invalid-data checksum-error))

(defun %prop-decode (container octets &rest keys)
  (ecase container
    (:raw (apply #'inflate octets keys))
    (:gzip (apply #'gzip-decode octets keys))
    (:zlib (apply #'zlib-decode octets keys))))

(defun %prop-encode (container input level)
  (ecase container
    (:raw (deflate input :level level))
    (:gzip (gzip-encode input :level level))
    (:zlib (zlib-encode input :level level))))

(cl-weave:describe "cl-deflate-kit malformed input and bounds"
  (cl-weave:it "rejects every empty and single-octet raw DEFLATE stream"
    (%prop-expect-error 'inflate-invalid-data
                        (lambda () (inflate (%prop-octets :random 0 0))))
    (loop for value from 0 to 255
          do (%prop-expect-error
              'inflate-invalid-data
              (lambda ()
                (inflate (make-array 1 :element-type '(unsigned-byte 8)
                                       :initial-element value)
                         :unbounded t)))))

  (cl-weave:it-property "rejects a raw DEFLATE stream cut at every shorter length"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level)))
    (let ((raw (deflate (%prop-shape-octets shape) :level level)))
      (dotimes (cut (length raw))
        (%prop-expect-error 'inflate-invalid-data
                            (lambda () (inflate (subseq raw 0 cut)))))))

  (cl-weave:it-property "rejects a gzip member cut at every shorter length"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (name (%prop-gen-header-string))
       (comment (%prop-gen-header-string)))
    (let* ((member-octets (gzip-encode (%prop-shape-octets shape)
                                       :level level :filename name
                                       :comment comment))
           (framing (+ (%prop-gzip-header-length name comment) 8)))
      (dotimes (cut (length member-octets))
        (%prop-expect-error
         (if (< cut framing) 'invalid-container-error '%prop-container-error)
         (lambda () (gzip-decode (subseq member-octets 0 cut) :unbounded t))))))

  (cl-weave:it-property "rejects a zlib stream cut at every shorter length"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level)))
    (let ((stream (zlib-encode (%prop-shape-octets shape) :level level)))
      (dotimes (cut (length stream))
        (%prop-expect-error
         (if (< cut 6) 'invalid-container-error '%prop-container-error)
         (lambda () (zlib-decode (subseq stream 0 cut)))))))

  (cl-weave:it-property "gzip payload bit flips decode to the input or signal a DEFLATE error"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (offset (cl-weave:gen-integer :min 0 :max 100000))
       (bit (%prop-gen-below 8)))
    (let* ((input (%prop-shape-octets shape))
           (encoded (gzip-encode input :level level))
           (payload-length (- (length encoded) 10 8))
           (index (+ 10 (mod offset payload-length)))
           (condition (%prop-condition
                       (lambda ()
                         (let ((decoded (gzip-decode
                                         (%prop-corrupt encoded index (ash 1 bit))
                                         :max-output (* 1024 1024))))
                           (assert (equalp input decoded) ()
                                   "Flipping bit ~D of octet ~D changed the output silently."
                                   bit index))))))
      (assert (or (null condition) (typep condition 'deflate-error)) ()
              "Unexpected ~S: ~A" (type-of condition) condition)))

  (cl-weave:it-property "gzip trailer damage is a checksum or size error"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (name (%prop-gen-header-string))
       (trailer-index (%prop-gen-below 8))
       (mask (cl-weave:gen-integer :min 1 :max 255)))
    (let* ((input (%prop-shape-octets shape))
           (encoded (gzip-encode input :level level :filename name))
           (damaged (%prop-corrupt encoded
                                   (+ (- (length encoded) 8) trailer-index)
                                   mask))
           (expected (if (< trailer-index 4)
                         'checksum-error
                         'invalid-container-error)))
      (assert (equalp input (gzip-decode encoded :unbounded t)))
      (%prop-expect-error expected
                          (lambda () (gzip-decode damaged :unbounded t)))))

  (cl-weave:it-property "damaging the gzip signature or method is a container error"
      ((shape (%prop-gen-shape :max-length 64))
       (level (%prop-gen-level))
       (field-index (cl-weave:gen-integer :min 0 :max 2))
       (mask (cl-weave:gen-integer :min 1 :max 255)))
    (let ((damaged (%prop-corrupt (gzip-encode (%prop-shape-octets shape)
                                               :level level)
                                  field-index mask)))
      (%prop-expect-error 'invalid-container-error
                          (lambda () (gzip-decode damaged :unbounded t)))
      (%prop-expect-error 'invalid-container-error
                          (lambda () (gzip-member-header-at damaged)))))

  (cl-weave:it-property "damaging a zlib header or Adler-32 trailer is detected"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (header-bit (%prop-gen-below 16))
       (trailer-index (%prop-gen-below 4))
       (mask (cl-weave:gen-integer :min 1 :max 255)))
    (let* ((input (%prop-shape-octets shape))
           (stream (zlib-encode input :level level)))
      ;; A single flipped bit never preserves CMF*256+FLG = 0 (mod 31).
      (%prop-expect-error
       'invalid-container-error
       (lambda ()
         (zlib-decode (%prop-corrupt stream (floor header-bit 8)
                                     (ash 1 (mod header-bit 8))))))
      (%prop-expect-error
       'checksum-error
       (lambda ()
         (zlib-decode (%prop-corrupt stream
                                     (+ (- (length stream) 4) trailer-index)
                                     mask))))))

  (cl-weave:it-property "trailing garbage after a stream is rejected"
      ((shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (garbage (cl-weave:gen-tuple
                 (cl-weave:gen-integer :min 0 :max 65534)
                 (cl-weave:gen-map #'1+ (%prop-gen-below 24)))))
    (let* ((input (%prop-shape-octets shape))
           (junk (%prop-octets :random (first garbage) (second garbage))))
      (%prop-expect-error
       'inflate-invalid-data
       (lambda () (inflate (%prop-concat (deflate input :level level) junk))))
      (%prop-expect-error
       'invalid-container-error
       (lambda () (zlib-decode (%prop-concat (zlib-encode input :level level)
                                             junk))))
      (%prop-expect-error
       '%prop-container-error
       (lambda () (gzip-decode (%prop-concat (gzip-encode input :level level)
                                             junk)
                               :unbounded t)))))

  (cl-weave:it-property "output limits return the full output or signal the limit error"
      ((shape (%prop-gen-shape))
       (level (%prop-gen-level))
       (limit (cl-weave:gen-integer :min 0 :max 4300)))
    (let* ((input (%prop-shape-octets shape))
           (size (length input))
           (raw (deflate input :level level))
           (gzip (gzip-encode input :level level))
           (zlib (zlib-encode input :level level)))
      (dolist (bound (remove-duplicates
                      (list limit (max 0 (1- size)) size (1+ size))))
        (dolist (decoder
                 (list (lambda (key) (inflate raw key bound))
                       (lambda (key) (gzip-decode gzip key bound))
                       (lambda (key) (zlib-decode zlib key bound))))
          (dolist (key '(:max-output-bytes :max-output))
            (if (>= bound size)
                (assert (equalp input (funcall decoder key)) ()
                        "Limit ~D should allow ~D octets." bound size)
                (let ((condition (%prop-expect-error
                                  'inflate-size-limit-exceeded
                                  (lambda () (funcall decoder key)))))
                  (assert (= bound (deflate-output-limit-limit condition)))
                  (assert (> (inflate-error-observed condition) bound)))))))
      ;; UNBOUNDED removes the limit, and cannot be combined with one.
      (assert (equalp input (inflate raw :unbounded t)))
      (assert (equalp input (gzip-decode gzip :unbounded t)))
      (%prop-expect-error 'deflate-error
                          (lambda () (inflate raw :unbounded t
                                                  :max-output-bytes limit)))
      (%prop-expect-error 'deflate-error
                          (lambda () (gzip-decode gzip :unbounded t
                                                       :max-output limit)))
      (%prop-expect-error 'deflate-error
                          (lambda () (gzip-decode gzip :max-output limit
                                                       :max-output-bytes limit)))
      (%prop-expect-error 'deflate-error
                          (lambda () (zlib-decode zlib :max-output limit
                                                       :max-output-bytes limit)))
      ;; :MAX-OUTPUT is an alias of :MAX-OUTPUT-BYTES; giving both is the plain
      ;; conflict error, never a size error or a decode, whether they agree or not.
      (flet ((conflict (thunk)
               (let ((condition (%prop-expect-error 'deflate-error thunk)))
                 (assert (eq 'deflate-error (type-of condition)) ()
                         "expected the conflict error, got ~S" (type-of condition))
                 (assert (search "only one" (deflate-error-message condition))))))
        (dolist (other (list limit (1+ limit) (* 2 (1+ size))))
          (conflict (lambda () (inflate raw :max-output limit :max-output-bytes other)))
          (conflict (lambda () (make-inflate-stream :max-output limit
                                                    :max-output-bytes other)))
          (conflict (lambda () (gzip-decode gzip :max-output limit
                                                 :max-output-bytes other)))
          (conflict (lambda () (zlib-decode zlib :max-output limit
                                                 :max-output-bytes other))))
      ;; Naming both keywords is the conflict even when one value is NIL, and
      ;; whichever keyword comes first.
      (dolist (pair (list (cons nil nil) (cons nil limit) (cons limit nil)))
        (conflict (lambda () (inflate raw :max-output (car pair)
                                          :max-output-bytes (cdr pair))))
        (conflict (lambda () (inflate raw :max-output-bytes (cdr pair)
                                          :max-output (car pair))))
        (conflict (lambda () (make-inflate-stream :max-output (car pair)
                                                  :max-output-bytes (cdr pair))))
        (conflict (lambda () (make-inflate-stream :max-output-bytes (cdr pair)
                                                  :max-output (car pair)))))
      ;; Naming one keyword is not a conflict: NIL asks for the default limit in
      ;; INFLATE and is an invalid limit for a stream, as before.
      (dolist (key '(:max-output :max-output-bytes))
        (assert (equalp input (inflate raw key nil)))
        (let ((condition (%prop-expect-error 'inflate-invalid-data
                                             (lambda () (make-inflate-stream key nil)))))
          (assert (eq :invalid-output-limit (inflate-error-reason condition))))))
      ;; GZIP-DECODE-PREFIX requires a non-negative :MAX-OUTPUT.
      (%prop-expect-error 'type-error (lambda () (gzip-decode-prefix gzip)))
      (%prop-expect-error 'type-error
                          (lambda ()
                            (gzip-decode-prefix gzip :max-output (- -1 limit))))))

  (cl-weave:it-property "concatenated gzip members decode to the concatenated inputs"
      ((members (cl-weave:gen-list
                 (cl-weave:gen-tuple (%prop-gen-shape :max-length 300)
                                     (%prop-gen-level)
                                     (%prop-gen-header-string)
                                     (%prop-gen-header-string))
                 :min-length 1 :max-length 5))
       (limit (cl-weave:gen-integer :min 0 :max 1300)))
    (let* ((inputs (mapcar (lambda (member-spec)
                             (%prop-shape-octets (first member-spec)))
                           members))
           (joined (apply #'%prop-concat
                          (mapcar (lambda (member-spec input)
                                    (destructuring-bind (shape level name comment)
                                        member-spec
                                      (declare (ignore shape))
                                      (gzip-encode input :level level
                                                         :filename name
                                                         :comment comment)))
                                  members inputs)))
           (expected (apply #'%prop-concat inputs))
           (total (length expected)))
      (multiple-value-bind (decoded headers) (gzip-decode joined :unbounded t)
        (assert (equalp expected decoded))
        (assert (= (length members) (length headers)))
        (loop for member-spec in members
              for header in headers
              do (assert (equalp (%prop-string-octets (third member-spec))
                                 (gzip-member-header-fname header)))
                 (assert (equalp (%prop-string-octets (fourth member-spec))
                                 (gzip-member-header-fcomment header)))))
      ;; The output limit covers all members together.
      (dolist (key '(:max-output :max-output-bytes))
        (if (>= limit total)
            (assert (equalp expected (gzip-decode joined key limit)))
            ;; The condition describes the whole decode: the limit the caller
            ;; passed, and a size past it that includes the literal or
            ;; back-reference copy that was refused.
            (let ((condition (%prop-expect-error
                              'inflate-size-limit-exceeded
                              (lambda () (gzip-decode joined key limit)))))
              (assert (= limit (deflate-output-limit-limit condition)))
              (assert (<= (1+ limit) (inflate-error-observed condition) total) ()
                      "limit ~D, total ~D, observed ~D" limit total
                      (inflate-error-observed condition)))))))

  (cl-weave:it "a refused back-reference is counted in full after an earlier member"
    ;; A 2-octet member, then a member of one literal and a 10-octet copy, under
    ;; a limit of 5: the literal fits, and the copy would end at 2 + 1 + 10.
    (let* ((first-octets (%ref-octets 7 8))
           (tokens (list (list :lit 65) (list :match 10 1)))
           (second-blocks (list (list :fixed tokens)))
           (joined (%prop-concat
                    (%ref-gzip-member (%ref-deflate (list (list :stored first-octets)))
                                      first-octets)
                    (%ref-gzip-member (%ref-deflate second-blocks)
                                      (%ref-deflate-output second-blocks))))
           (condition (%prop-expect-error 'inflate-size-limit-exceeded
                                          (lambda () (gzip-decode joined :max-output 5)))))
      (assert (= 5 (deflate-output-limit-limit condition)))
      (assert (= 13 (inflate-error-observed condition)))))

  (cl-weave:it-property "a literal or a back-reference past the aggregate limit is counted up to its end"
      ((prior (cl-weave:gen-integer :min 1 :max 41))
       (literals (cl-weave:gen-integer :min 1 :max 7))
       (length (cl-weave:gen-map (lambda (offset) (+ 3 offset)) (%prop-gen-below 256)))
       (distance-pick (cl-weave:gen-integer :min 0 :max 6))
       (extra (cl-weave:gen-integer :min 0 :max 270))
       (seed (%gen-seed)))
    (let* ((rng (%ref-rng seed))
           (first-octets (%ref-random-octets rng prior))
           (distance (1+ (mod distance-pick literals)))
           (tokens (append (loop repeat literals collect (list :lit (funcall rng 256)))
                           (list (list :match length distance))))
           (second-blocks (list (list :fixed tokens)))
           (joined (%prop-concat
                    (%ref-gzip-member (%ref-deflate (list (list :stored first-octets)))
                                      first-octets)
                    (%ref-gzip-member (%ref-deflate second-blocks)
                                      (%ref-deflate-output second-blocks))))
           (total (+ prior literals length))
           ;; The first member always fits; the limit falls anywhere after it.
           (limit (+ prior extra)))
      (dolist (key '(:max-output :max-output-bytes))
        (if (>= limit total)
            (assert (= total (length (gzip-decode joined key limit))))
            (let ((condition (%prop-expect-error
                              'inflate-size-limit-exceeded
                              (lambda () (gzip-decode joined key limit)))))
              (assert (= limit (deflate-output-limit-limit condition)))
              ;; A literal is refused alone; the copy is refused whole.
              (assert (= (if (< limit (+ prior literals)) (1+ limit) total)
                         (inflate-error-observed condition)) ()
                      "prior ~D, ~D literals, copy ~D, limit ~D, observed ~D"
                      prior literals length limit (inflate-error-observed condition)))))))

  (cl-weave:it-fuzz "decoders signal only DEFLATE errors on arbitrary octets"
      ((container (%prop-gen-pick '(:raw :gzip :zlib)))
       (octets (cl-weave:gen-vector (%prop-gen-below 256)
                                    :min-length 0 :max-length 64)))
      (:trials 300)
    (let ((data (%prop-concat (ecase container
                                (:raw #())
                                (:gzip #(31 139 8 0 0 0 0 0 0 255))
                                (:zlib #(120 156)))
                              octets)))
      (dolist (decode (list (lambda ()
                              (%prop-decode container data :max-output 65536))
                            (lambda () (gzip-member-header-at data))
                            (lambda () (gzip-decode-prefix data :max-output 64))))
        (handler-case (funcall decode)
          (deflate-error () nil)))))

  (cl-weave:it-fuzz "decoders signal only DEFLATE errors on mutated valid streams"
      ((container (%prop-gen-pick '(:raw :gzip :zlib)))
       (shape (%prop-gen-shape :max-length 300))
       (level (%prop-gen-level))
       (edits (cl-weave:gen-list
               (cl-weave:gen-tuple (cl-weave:gen-integer :min 0 :max 100000)
                                   (%prop-gen-below 256))
               :min-length 1 :max-length 5)))
      (:trials 300)
    (let ((stream (%prop-encode container (%prop-shape-octets shape) level)))
      (loop for (offset value) in edits
            do (setf (aref stream (mod offset (length stream))) value))
      (handler-case (%prop-decode container stream :max-output 65536)
        (deflate-error () nil)))))
