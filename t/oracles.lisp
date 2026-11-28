(in-package #:deflate-kit/test)

;;; Test-side reference encoders.  They build valid input for the decoders from
;;; the RFC definitions alone and never call the library's encoders, so a
;;; decoder property can compare its output with the construction.  Recipes are
;;; small integers; the constructions expand them with %REF-RNG, a 64-bit
;;; linear congruential generator that draws from its high bits.

(defun %ref-rng (seed)
  "Return a function mapping a positive LIMIT to an integer in [0, LIMIT)."
  (let ((state (logand (+ (* (1+ seed) 2654435761) 88172645463325252)
                       #xffffffffffffffff)))
    (lambda (limit)
      (setf state (logand (+ (* state 6364136223846793005)
                             1442695040888963407)
                          #xffffffffffffffff))
      (mod (ldb (byte 24 36) state) limit))))

(defun %ref-octets (&rest values)
  (make-array (length values) :element-type '(unsigned-byte 8)
                              :initial-contents values))

(defun %ref-octets-from-list (values)
  (make-array (length values) :element-type '(unsigned-byte 8)
                              :initial-contents values))

(defun %ref-random-octets (rng count)
  (let ((out (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (index count out)
      (setf (aref out index) (funcall rng 256)))))

(defun %ref-u16-le (value) (list (ldb (byte 8 0) value) (ldb (byte 8 8) value)))

(defun %ref-u32-le (value)
  (loop for shift from 0 below 32 by 8 collect (ldb (byte 8 shift) value)))

(defun %ref-u64-le (value)
  (loop for shift from 0 below 64 by 8 collect (ldb (byte 8 shift) value)))

;;; LSB-first bit writer shared by the DEFLATE and Brotli constructions.

(defstruct (ref-bits (:constructor %ref-make-bits ()))
  (octets (make-array 0 :element-type '(unsigned-byte 8)
                        :adjustable t :fill-pointer 0))
  (buffer 0)
  (count 0))

(defun %ref-put (bits value count)
  "Append the COUNT low bits of VALUE, least significant bit first."
  (setf (ref-bits-buffer bits)
        (logior (ref-bits-buffer bits) (ash (ldb (byte count 0) value)
                                            (ref-bits-count bits))))
  (incf (ref-bits-count bits) count)
  (loop while (>= (ref-bits-count bits) 8)
        do (vector-push-extend (ldb (byte 8 0) (ref-bits-buffer bits))
                               (ref-bits-octets bits))
           (setf (ref-bits-buffer bits) (ash (ref-bits-buffer bits) -8))
           (decf (ref-bits-count bits) 8)))

(defun %ref-put-code (bits code length)
  "Append a Huffman CODE of LENGTH bits, most significant bit first."
  (dotimes (index length)
    (%ref-put bits (ldb (byte 1 (- length 1 index)) code) 1)))

(defun %ref-align (bits)
  (when (plusp (ref-bits-count bits))
    (%ref-put bits 0 (- 8 (ref-bits-count bits)))))

(defun %ref-put-octets (bits octets)
  "Append whole OCTETS; BITS must be byte aligned."
  (loop for octet across octets do (%ref-put bits octet 8)))

(defun %ref-bits-octets (bits)
  (%ref-align bits)
  (coerce (ref-bits-octets bits) '(simple-array (unsigned-byte 8) (*))))

;;; Splitting an input into pushes for the streaming decoders.

(defun %ref-chunks (octets widths)
  "Split OCTETS into chunks whose sizes cycle through WIDTHS.  Inputs above
2000 octets scale every width up, so the large fixtures stay cheap.  When no
width is positive, each zero width gives an empty chunk and the last chunk is
the whole input."
  (let* ((scale (max 1 (floor (length octets) 2000)))
         (scaled (mapcar (lambda (width) (* width scale)) widths))
         (position 0) (chunks nil))
    (if (notany #'plusp scaled)
        (progn (dolist (width scaled) (declare (ignore width))
                 (push (subseq octets 0 0) chunks))
               (push octets chunks))
        (loop while (< position (length octets))
              do (dolist (width scaled)
                   (let ((end (min (length octets) (+ position width))))
                     (push (subseq octets position end) chunks)
                     (setf position end)))))
    (nreverse chunks)))

(defun %ref-two-chunks (octets split)
  "OCTETS cut once at SPLIT, or whole when SPLIT is past the end."
  (let ((cut (min split (length octets))))
    (list (subseq octets 0 cut) (subseq octets cut))))

;;; RFC 1951: stored and fixed-Huffman blocks.

(defparameter *ref-length-bases*
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163
    195 227 258))
(defparameter *ref-length-extra*
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *ref-distance-bases*
  #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049
    3073 4097 6145 8193 12289 16385 24577))
(defparameter *ref-distance-extra*
  #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defun %ref-class (value bases)
  (position-if (lambda (base) (<= base value)) bases :from-end t))

(defun %ref-put-fixed-symbol (bits symbol)
  (cond ((< symbol 144) (%ref-put-code bits (+ #x30 symbol) 8))
        ((< symbol 256) (%ref-put-code bits (+ #x190 (- symbol 144)) 9))
        ((< symbol 280) (%ref-put-code bits (- symbol 256) 7))
        (t (%ref-put-code bits (+ #xc0 (- symbol 280)) 8))))

(defun %ref-put-fixed-token (bits token)
  (ecase (first token)
    (:lit (%ref-put-fixed-symbol bits (second token)))
    (:match
     (destructuring-bind (length distance) (rest token)
       (let ((length-class (%ref-class length *ref-length-bases*))
             (distance-class (%ref-class distance *ref-distance-bases*)))
         (%ref-put-fixed-symbol bits (+ 257 length-class))
         (%ref-put bits (- length (aref *ref-length-bases* length-class))
                   (aref *ref-length-extra* length-class))
         (%ref-put-code bits distance-class 5)
         (%ref-put bits (- distance (aref *ref-distance-bases* distance-class))
                   (aref *ref-distance-extra* distance-class)))))))

(defun %ref-deflate (blocks)
  "Encode BLOCKS as a raw DEFLATE stream.  A block is (:stored OCTETS) or
(:fixed TOKENS), where a token is (:lit OCTET) or (:match LENGTH DISTANCE)."
  (let ((bits (%ref-make-bits)))
    (loop for (block . rest) on blocks
          do (%ref-put bits (if rest 0 1) 1)
             (ecase (first block)
               (:stored
                (let ((octets (second block)))
                  (%ref-put bits 0 2)
                  (%ref-align bits)
                  (%ref-put bits (length octets) 16)
                  (%ref-put bits (logxor #xffff (length octets)) 16)
                  (%ref-put-octets bits octets)))
               (:fixed
                (%ref-put bits 1 2)
                (dolist (token (second block))
                  (%ref-put-fixed-token bits token))
                (%ref-put-fixed-symbol bits 256))))
    (%ref-bits-octets bits)))

(defun %ref-deflate-output (blocks)
  "The octets the DEFLATE stream for BLOCKS decodes to."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (dolist (block blocks)
      (ecase (first block)
        (:stored (loop for octet across (second block)
                       do (vector-push-extend octet out)))
        (:fixed
         (dolist (token (second block))
           (ecase (first token)
             (:lit (vector-push-extend (second token) out))
             (:match
              (destructuring-bind (length distance) (rest token)
                (dotimes (index length)
                  (vector-push-extend (aref out (- (length out) distance))
                                      out)))))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %ref-max-distance (blocks)
  (let ((largest 0))
    (dolist (block blocks largest)
      (when (eq (first block) :fixed)
        (dolist (token (second block))
          (when (eq (first token) :match)
            (setf largest (max largest (third token)))))))))

(defun %ref-random-deflate-blocks (seed block-count &key (max-distance 32768)
                                                        (literal-only nil))
  "Random stored and fixed-Huffman blocks.  Match distances never exceed
MAX-DISTANCE or the output so far."
  (let ((rng (%ref-rng seed)) (produced 0) (blocks nil))
    (dotimes (index block-count)
      (if (zerop (funcall rng 3))
          (let ((size (funcall rng 40)))
            (push (list :stored (%ref-random-octets rng size)) blocks)
            (incf produced size))
          (let ((tokens nil))
            (dotimes (token-index (funcall rng 80))
              (if (or literal-only (zerop produced) (< (funcall rng 10) 4))
                  (progn (push (list :lit (funcall rng 256)) tokens)
                         (incf produced))
                  (let* ((length (+ 3 (case (funcall rng 4)
                                        (0 (funcall rng 256))
                                        (t (funcall rng 12)))))
                         (limit (min produced max-distance))
                         (distance (1+ (case (funcall rng 3)
                                         (0 (funcall rng limit))
                                         (1 (min (1- limit) (funcall rng 8)))
                                         (t (- limit 1 (funcall rng
                                                                (min limit 64))))))))
                    (push (list :match (min length 258) distance) tokens)
                    (incf produced (min length 258)))))
            (push (list :fixed (nreverse tokens)) blocks))))
    (nreverse blocks)))

;;; RFC 1952 gzip members with every optional header field.

(defun %ref-gzip-member (body input &key (flags-extra 0) mtime (xfl 0) (os 255)
                                      fextra fname fcomment fhcrc
                                      (xlen nil) (crc-delta 0) (size-delta 0))
  "Build a gzip member around the raw DEFLATE BODY, whose decoded form is
INPUT.  FEXTRA, FNAME and FCOMMENT are octet vectors or NIL; FHCRC is T for a
correct header CRC, :CORRUPT for a wrong one, or NIL.  XLEN overrides the
encoded FEXTRA length."
  (let* ((flags (logior flags-extra
                        (if fhcrc 2 0) (if fextra 4 0)
                        (if fname 8 0) (if fcomment 16 0)))
         (header (append (list #x1f #x8b 8 flags)
                         (%ref-u32-le (or mtime 0))
                         (list xfl os)
                         (when fextra
                           (append (%ref-u16-le (or xlen (length fextra)))
                                   (coerce fextra 'list)))
                         (when fname (append (coerce fname 'list) (list 0)))
                         (when fcomment
                           (append (coerce fcomment 'list) (list 0)))))
         (header-octets (%ref-octets-from-list header))
         (header-crc (logand (%prop-crc32 header-octets) #xffff)))
    (%prop-concat
     header-octets
     (when fhcrc
       (%ref-octets-from-list
        (%ref-u16-le (if (eq fhcrc :corrupt) (logxor header-crc #x5a5a)
                         header-crc))))
     body
     (%ref-octets-from-list
      (append (%ref-u32-le (logand (+ (%prop-crc32 input) crc-delta)
                                   #xffffffff))
              (%ref-u32-le (logand (+ (length input) size-delta)
                                   #xffffffff)))))))

;;; RFC 1950 zlib streams with an explicit window code.

(defun %ref-zlib-stream (body input &key (cinfo 7) (flevel 2) fdict (method 8))
  (let* ((cmf (logior method (ash cinfo 4)))
         (flg-base (logior (ash flevel 6) (if fdict #x20 0)))
         (fcheck (mod (- 31 (mod (+ (* cmf 256) flg-base) 31)) 31))
         (adler (%prop-adler32 input)))
    (%prop-concat
     (%ref-octets cmf (logior flg-base fcheck))
     body
     (%ref-octets-from-list
      (loop for shift from 24 downto 0 by 8 collect (ldb (byte 8 shift) adler))))))

;;; XXH64, the Zstandard content checksum.

(defconstant +ref-xxh-p1+ 11400714785074694791)
(defconstant +ref-xxh-p2+ 14029467366897019727)
(defconstant +ref-xxh-p3+ 1609587929392839161)
(defconstant +ref-xxh-p4+ 9650029242287828579)
(defconstant +ref-xxh-p5+ 2870177450012600261)

(defun %ref-xxh64 (octets)
  "XXH64 of OCTETS with seed 0, written from the algorithm description."
  (labels ((u64 (value) (ldb (byte 64 0) value))
           (rotl (value count)
             (u64 (logior (ash value count) (ash value (- count 64)))))
           (lane (index width)
             (loop for offset below width
                   sum (ash (aref octets (+ index offset)) (* 8 offset))))
           (round-step (accumulator input)
             (u64 (* +ref-xxh-p1+
                     (rotl (u64 (+ accumulator (* input +ref-xxh-p2+))) 31))))
           (merge-step (accumulator value)
             (u64 (+ (* (logxor accumulator (round-step 0 value)) +ref-xxh-p1+)
                     +ref-xxh-p4+))))
    (let* ((length (length octets))
           (index 0)
           (hash 0))
      (if (>= length 32)
          (let ((v1 (u64 (+ +ref-xxh-p1+ +ref-xxh-p2+)))
                (v2 +ref-xxh-p2+)
                (v3 0)
                (v4 (u64 (- +ref-xxh-p1+))))
            (loop while (<= (+ index 32) length)
                  do (setf v1 (round-step v1 (lane index 8))
                           v2 (round-step v2 (lane (+ index 8) 8))
                           v3 (round-step v3 (lane (+ index 16) 8))
                           v4 (round-step v4 (lane (+ index 24) 8)))
                     (incf index 32))
            (setf hash (u64 (+ (rotl v1 1) (rotl v2 7) (rotl v3 12)
                               (rotl v4 18))))
            (dolist (v (list v1 v2 v3 v4))
              (setf hash (merge-step hash v))))
          (setf hash +ref-xxh-p5+))
      (setf hash (u64 (+ hash length)))
      (loop while (<= (+ index 8) length)
            do (setf hash (u64 (+ (* (rotl (logxor hash (round-step 0 (lane index 8)))
                                           27)
                                     +ref-xxh-p1+)
                                  +ref-xxh-p4+)))
               (incf index 8))
      (when (<= (+ index 4) length)
        (setf hash (u64 (+ (* (rotl (logxor hash (u64 (* (lane index 4)
                                                          +ref-xxh-p1+)))
                                    23)
                              +ref-xxh-p2+)
                           +ref-xxh-p3+)))
        (incf index 4))
      (loop while (< index length)
            do (setf hash (u64 (* (rotl (logxor hash (u64 (* (aref octets index)
                                                              +ref-xxh-p5+)))
                                        11)
                                  +ref-xxh-p1+)))
               (incf index))
      (setf hash (u64 (* (logxor hash (ash hash -33)) +ref-xxh-p2+)))
      (setf hash (u64 (* (logxor hash (ash hash -29)) +ref-xxh-p3+)))
      (logxor hash (ash hash -32)))))

;;; RFC 8878 Zstandard frames made of raw and RLE blocks.

(defun %ref-zstd-block-content (block)
  (ecase (first block)
    (:raw (second block))
    (:rle (make-array (third block) :element-type '(unsigned-byte 8)
                                    :initial-element (second block)))))

(defun %ref-zstd-content (blocks)
  (apply #'%prop-concat (mapcar #'%ref-zstd-block-content blocks)))

(defun %ref-zstd-block-bytes (block lastp &key type-override size-override)
  (let* ((type (or type-override (ecase (first block) (:raw 0) (:rle 1))))
         (size (or size-override
                   (ecase (first block) (:raw (length (second block)))
                     (:rle (third block)))))
         (header (logior (if lastp 1 0) (ash type 1) (ash size 3))))
    (%prop-concat
     (%ref-octets-from-list (list (ldb (byte 8 0) header)
                                  (ldb (byte 8 8) header)
                                  (ldb (byte 8 16) header)))
     (ecase (first block)
       (:raw (second block))
       (:rle (%ref-octets (second block)))))))

(defun %ref-zstd-frame (blocks &key checksum single-segment content-size-bytes
                                 (window-exponent 7) (window-mantissa 0)
                                 (dictionary-id-bytes 0) (dictionary-id 0)
                                 content-size-override reserved-bit
                                 corrupt-checksum)
  "Build one Zstandard frame from BLOCKS, each (:RAW OCTETS) or (:RLE BYTE
COUNT).  CONTENT-SIZE-BYTES is NIL (absent), 1 (single segment only), 2, 4 or
8.  An empty BLOCKS list yields one empty raw block."
  (let* ((blocks (or blocks (list (list :raw (%ref-octets)))))
         (content (%ref-zstd-content blocks))
         (size (or content-size-override (length content)))
         (size-flag (ecase content-size-bytes
                      ((nil 1) 0) (2 1) (4 2) (8 3)))
         (descriptor (logior (ash size-flag 6)
                             (if single-segment #x20 0)
                             (if reserved-bit 8 0)
                             (if checksum 4 0)
                             (ecase dictionary-id-bytes (0 0) (1 1) (2 2) (4 3)))))
    (%prop-concat
     (%ref-octets-from-list (%ref-u32-le #xfd2fb528))
     (%ref-octets descriptor)
     (unless single-segment
       (%ref-octets (logior (ash window-exponent 3) window-mantissa)))
     (%ref-octets-from-list
      (loop for index below dictionary-id-bytes
            collect (ldb (byte 8 (* 8 index)) dictionary-id)))
     (%ref-octets-from-list
      (when content-size-bytes
        (if (= content-size-bytes 2)
            (%ref-u16-le (- size 256))
            (loop for index below content-size-bytes
                  collect (ldb (byte 8 (* 8 index)) size)))))
     (apply #'%prop-concat
            (loop for (block . rest) on blocks
                  collect (%ref-zstd-block-bytes block (null rest))))
     (when checksum
       (%ref-octets-from-list
        (%ref-u32-le (logxor (ldb (byte 32 0) (%ref-xxh64 content))
                             (if corrupt-checksum corrupt-checksum 0))))))))

(defun %ref-zstd-skippable (nibble payload)
  (%prop-concat (%ref-octets-from-list (%ref-u32-le (+ #x184d2a50 nibble)))
                (%ref-octets-from-list (%ref-u32-le (length payload)))
                payload))

(defun %ref-zstd-header-length (&key single-segment content-size-bytes
                                  (dictionary-id-bytes 0))
  "Octets before the first block header, including the magic number."
  (+ 5 (if single-segment 0 1) dictionary-id-bytes (or content-size-bytes 0)))

;;; RFC 7932 Brotli: stream header, uncompressed and metadata meta-blocks.

(defun %ref-brotli-window-bits (bits window)
  "Write the WBITS field for WINDOW (10 through 24)."
  (cond ((= window 16) (%ref-put bits 0 1))
        ((= window 17) (%ref-put bits #b0000001 7))
        ((<= 18 window 24)
         (%ref-put bits 1 1) (%ref-put bits (- window 17) 3))
        ((<= 10 window 15)
         (%ref-put bits 1 1) (%ref-put bits 0 3) (%ref-put bits (- window 8) 3))
        (t (error "Unsupported window ~D." window))))

(defun %ref-brotli-uncompressed (bits octets)
  "Write an uncompressed meta-block holding OCTETS (1 through 2^24 octets)."
  (let* ((length-1 (1- (length octets)))
         (nibbles (max 4 (ceiling (integer-length length-1) 4))))
    (%ref-put bits 0 1)                       ; ISLAST
    (%ref-put bits (- nibbles 4) 2)           ; MNIBBLES
    (%ref-put bits length-1 (* 4 nibbles))    ; MLEN - 1
    (%ref-put bits 1 1)                       ; ISUNCOMPRESSED
    (%ref-align bits)
    (%ref-put-octets bits octets)))

(defun %ref-brotli-metadata (bits skipped)
  "Write a metadata meta-block that skips the octets of SKIPPED."
  (let* ((length (length skipped))
         ;; MSKIPLEN - 1 occupies MSKIPBYTES octets, and a multi-octet field
         ;; must not end in a zero octet, so one octet is the minimum.
         (skip-bytes (if (zerop length)
                         0
                         (max 1 (ceiling (integer-length (1- length)) 8)))))
    (%ref-put bits 0 1)                       ; ISLAST
    (%ref-put bits 3 2)                       ; MNIBBLES = 0 (metadata)
    (%ref-put bits 0 1)                       ; reserved
    (%ref-put bits skip-bytes 2)
    (when (plusp skip-bytes)
      (%ref-put bits (1- length) (* 8 skip-bytes)))
    (%ref-align bits)
    (%ref-put-octets bits skipped)))

(defun %ref-brotli-stream (window pieces)
  "A Brotli stream with the given WINDOW and PIECES, each (:DATA OCTETS) or
(:METADATA OCTETS), ended by an empty final meta-block."
  (let ((bits (%ref-make-bits)))
    (%ref-brotli-window-bits bits window)
    (dolist (piece pieces)
      (ecase (first piece)
        (:data (%ref-brotli-uncompressed bits (second piece)))
        (:metadata (%ref-brotli-metadata bits (second piece)))))
    (%ref-put bits 3 2)                       ; ISLAST, ISLASTEMPTY
    (%ref-bits-octets bits)))

(defun %ref-brotli-output (pieces)
  (apply #'%prop-concat
         (loop for piece in pieces
               when (eq (first piece) :data) collect (second piece))))
