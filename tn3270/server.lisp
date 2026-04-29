;;;; server.lisp
;;;
;;; TN3270/TN3270E server implementation built on the tacle class hierarchy.
;;; Organized bottom-up: utilities, protocol, session methods, server methods, demo.

(in-package #:lithe.tn3270)

;;; ============================================================
;;; Buffer Address Encoding/Decoding
;;; ============================================================

(defparameter *6bit-table*
  #(#x40 #xC1 #xC2 #xC3 #xC4 #xC5 #xC6 #xC7
    #xC8 #xC9 #x4A #x4B #x4C #x4D #x4E #x4F
    #x50 #xD1 #xD2 #xD3 #xD4 #xD5 #xD6 #xD7
    #xD8 #xD9 #x5A #x5B #x5C #x5D #x5E #x5F
    #x60 #x61 #xE2 #xE3 #xE4 #xE5 #xE6 #xE7
    #xE8 #xE9 #x6A #x6B #x6C #x6D #x6E #x6F
    #xF0 #xF1 #xF2 #xF3 #xF4 #xF5 #xF6 #xF7
    #xF8 #xF9 #x7A #x7B #x7C #x7D #x7E #x7F)
  "3270 6-bit address encoding table.")

(defun encode-6bit (val)
  "Encode a 6-bit value into the 3270 address character."
  (aref *6bit-table* (logand val #x3F)))

(defun decode-6bit (byte)
  "Decode a 3270 address byte to 6-bit value."
  (or (position byte *6bit-table*) 0))

(defun encode-address (addr)
  "Encode a linear address into 2-byte 12-bit format."
  (list (encode-6bit (ash addr -6))
        (encode-6bit (logand addr #x3F))))

(defun encode-buffer-address (row col cols)
  "Encode row/col (0-indexed) into 2-byte 12-bit buffer address.
COLS is the screen width (typically 80 or 132)."
  (encode-address (+ (* row cols) col)))

(defun decode-buffer-address (b1 b2)
  "Decode 2-byte buffer address into linear address."
  (+ (ash (decode-6bit b1) 6) (decode-6bit b2)))

;;; ============================================================
;;; EBCDIC <-> ASCII Conversion
;;; ============================================================

(defun ascii-to-ebcdic (char)
  "Convert ASCII character to EBCDIC byte."
  (ebcdic-code-cp037 char))

(defun ebcdic-to-ascii (byte)
  "Convert EBCDIC byte to ASCII character."
  (ebcdic-code-cp037 byte))

(defun string-to-ebcdic (str)
  "Convert ASCII string to list of EBCDIC bytes."
  (map 'list #'ascii-to-ebcdic str))

(defun ebcdic-to-string (bytes)
  "Convert list of EBCDIC bytes to ASCII string."
  (coerce (mapcar #'ebcdic-to-ascii bytes) 'string))

;;; ============================================================
;;; Telnet Byte-Level I/O
;;; ============================================================

(defun send-raw-bytes (stream bytes)
  "Write a sequence of bytes to a raw stream and flush."
  (write-sequence (coerce bytes '(vector (unsigned-byte 8))) stream)
  (force-output stream))

(defun escape-iac (bytes)
  "Escape IAC (#xFF) bytes in the data stream by doubling them."
  (let ((result (make-array (length bytes)
                            :element-type '(unsigned-byte 8)
                            :adjustable t
                            :fill-pointer 0)))
    (dotimes (i (length bytes))
      (let ((b (aref bytes i)))
        (vector-push-extend b result)
        (when (= b +iac+)
          (vector-push-extend b result))))
    result))

(defun read-until-iac-se (stream)
  "Read bytes from stream until IAC SE, returning list of data bytes.
Handles IAC IAC escaping. Returns NIL on timeout or error."
  (let ((result nil)
        (timeout-count 0))
    (loop
      (unless (listen stream)
        (sleep 0.05)
        (incf timeout-count)
        (when (> timeout-count 60)  ; 3 second timeout
          (return nil)))
      (when (listen stream)
        (setf timeout-count 0)
        (let ((b (read-byte stream nil nil)))
          (unless b (return nil))
          (cond
            ((= b +iac+)
             (let ((next (read-byte stream nil nil)))
               (cond
                 ((null next) (return nil))
                 ((= next +se+) (return (nreverse result)))
                 ((= next +iac+) (push +iac+ result))
                 (t (push b result) (push next result)))))
            (t (push b result))))))))

(defun bytes-to-string (bytes)
  "Convert a list of bytes to an ASCII string."
  (coerce (mapcar #'code-char bytes) 'string))

(defun string-to-bytes (str)
  "Convert an ASCII string to a list of bytes."
  (map 'list #'char-code str))

;;; ============================================================
;;; 3270 Data Stream Builder
;;; ============================================================

(defclass stream-builder ()
  ((buffer :initform (make-array 4096 :element-type '(unsigned-byte 8)
                                      :adjustable t :fill-pointer 0)
           :accessor buffer)
   (cols   :initarg :cols
           :initform 80
           :accessor builder-cols
           :documentation "Screen width for buffer address encoding"))
  (:documentation "Accumulates a 3270 outbound data stream.
COLS is used by builder-sba and builder-ra for address encoding."))

(defun make-builder (&key (cols 80))
  (make-instance 'stream-builder :cols cols))

(defun builder-emit (builder &rest bytes)
  "Add bytes to the data stream."
  (dolist (b bytes)
    (etypecase b
      (integer (vector-push-extend b (buffer builder)))
      (list (dolist (x b) (builder-emit builder x))))))

(defun builder-emit-string (builder str)
  "Add EBCDIC-encoded string to the data stream."
  (builder-emit builder (string-to-ebcdic str)))

(defun builder-sba (builder row col)
  "Emit Set Buffer Address order."
  (builder-emit builder +order-sba+)
  (builder-emit builder (encode-buffer-address row col (builder-cols builder))))

(defun builder-sf (builder attr)
  "Emit Start Field order with attribute byte."
  (builder-emit builder +order-sf+ attr))

(defun builder-sfe (builder &rest attr-pairs)
  "Emit Start Field Extended with attribute type/value pairs."
  (builder-emit builder +order-sfe+ (length attr-pairs))
  (dolist (pair attr-pairs)
    (builder-emit builder (first pair) (second pair))))

(defun builder-sa (builder attr-type attr-value)
  "Emit Set Attribute order."
  (builder-emit builder +order-sa+ attr-type attr-value))

(defun builder-ic (builder)
  "Emit Insert Cursor order."
  (builder-emit builder +order-ic+))

(defun builder-ra (builder row col char)
  "Emit Repeat to Address order."
  (builder-emit builder +order-ra+)
  (builder-emit builder (encode-buffer-address row col (builder-cols builder)))
  (builder-emit builder (ascii-to-ebcdic char)))

(defun builder-ge (builder &rest codes)
  "Emit Graphic Escape sequences for APL characters.
Each code is prefixed with GE (0x08) to indicate it's an APL/special character.
Use this when SA charset is set to APL. Common APL GE codes include:
  #xC4 = └  #xC5 = ┌  #xD4 = ┘  #xD5 = ┐  (box corners)
  #xBF = │  #xA2 = ─  #xD3 = ┼            (box lines)
  #xC6 = ├  #xD6 = ┤  #xC7 = ┴  #xD7 = ┬  (box tees)
  #xBA = ∇  #xBB = ∆                      (triangles)
  #x8A = ↑  #x8B = ↓  #x9F = ←  #x8F = →  (arrows)"
  (dolist (code codes)
    (builder-emit builder +order-ge+ code)))

(defun builder-result (builder)
  "Get the built data stream as a vector."
  (copy-seq (buffer builder)))

;;; ============================================================
;;; TN3270E Header Functions
;;; ============================================================

(defun next-sequence-number (session)
  "Return next TN3270E sequence number (wraps at 65535)."
  (setf (session-sequence session)
        (logand (1+ (session-sequence session)) #xFFFF)))

(defun make-tn3270e-header (session data-type &optional (request-flag +rf-no-response+))
  "Create a 5-byte TN3270E header as a vector."
  (let ((seq (next-sequence-number session)))
    (vector data-type
            request-flag
            +rsf-no-response+
            (ash seq -8)
            (logand seq #xFF))))

(defun parse-tn3270e-header (data)
  "Parse TN3270E header from data.
Returns (values data-type request-flag response-flag sequence-num payload)."
  (when (>= (length data) 5)
    (values (aref data 0)
            (aref data 1)
            (aref data 2)
            (+ (ash (aref data 3) 8) (aref data 4))
            (subseq data 5))))

;;; ============================================================
;;; 3270 Response Parsing
;;; ============================================================

(defun parse-3270-response (data)
  "Parse a 3270 inbound data stream. Returns (values aid cursor-addr fields)."
  (when (< (length data) 3)
    (return-from parse-3270-response (values nil nil nil)))
  (let ((aid (aref data 0))
        (cursor-addr (decode-buffer-address (aref data 1) (aref data 2)))
        (fields '())
        (pos 3))
    (loop while (< pos (length data)) do
      (cond
        ((= (aref data pos) +order-sba+)
         (when (< (+ pos 3) (length data))
           (let* ((field-addr (decode-buffer-address
                               (aref data (+ pos 1))
                               (aref data (+ pos 2))))
                  (content-start (+ pos 3))
                  (content-end content-start))
             (loop while (and (< content-end (length data))
                              (not (= (aref data content-end) +order-sba+)))
                   do (incf content-end))
             (let ((content (subseq data content-start content-end)))
               (push (list field-addr (ebcdic-to-string (coerce content 'list)))
                     fields))
             (setf pos content-end))))
        (t (incf pos))))
    (values aid cursor-addr (nreverse fields))))

(defun aid-to-string (aid)
  "Convert AID byte to descriptive string."
  (cond
    ((= aid +aid-enter+) "ENTER")
    ((= aid +aid-clear+) "CLEAR")
    ((= aid +aid-pa1+) "PA1")
    ((= aid +aid-pa2+) "PA2")
    ((= aid +aid-pa3+) "PA3")
    ((= aid +aid-pf1+) "PF1")   ((= aid +aid-pf2+) "PF2")
    ((= aid +aid-pf3+) "PF3")   ((= aid +aid-pf4+) "PF4")
    ((= aid +aid-pf5+) "PF5")   ((= aid +aid-pf6+) "PF6")
    ((= aid +aid-pf7+) "PF7")   ((= aid +aid-pf8+) "PF8")
    ((= aid +aid-pf9+) "PF9")   ((= aid +aid-pf10+) "PF10")
    ((= aid +aid-pf11+) "PF11") ((= aid +aid-pf12+) "PF12")
    (t (format nil "AID:#x~2,'0X" aid))))

;;; ============================================================
;;; TN3270E Subnegotiation Helpers
;;; ============================================================

(defun send-tn3270e-subneg (stream &rest data)
  "Send a TN3270E subnegotiation: IAC SB TN3270E <data> IAC SE"
  (send-raw-bytes stream (concatenate 'list
                                      (list +iac+ +sb+ +telopt-tn3270e+)
                                      data
                                      (list +iac+ +se+))))

(defun negotiate-tn3270e-device-type (session)
  "Negotiate TN3270E device type with client.
Returns T on success, NIL on failure."
  (format t "~&TN3270E: Starting device-type negotiation~%")
  (let ((stream (connection-stream (session-connection session))))
    (send-tn3270e-subneg stream +tn3270e-send+ +tn3270e-device-type+)
    (sleep 0.1)
    (loop repeat 30 do
      (when (listen stream)
        (let ((b (read-byte stream nil nil)))
          (when (and b (= b +iac+))
            (let ((cmd (read-byte stream nil nil)))
              (when (= cmd +sb+)
                (let ((opt (read-byte stream nil nil)))
                  (when (= opt +telopt-tn3270e+)
                    (let ((data (read-until-iac-se stream)))
                      (when (and data (>= (length data) 2)
                                 (= (first data) +tn3270e-device-type+))
                        (let ((subcmd (second data)))
                          (cond
                            ((= subcmd +tn3270e-request+)
                             (let* ((rest (cddr data))
                                    (connect-pos (position +tn3270e-connect+ rest))
                                    (device-bytes (if connect-pos
                                                      (subseq rest 0 connect-pos)
                                                      rest))
                                    (device-type (bytes-to-string device-bytes)))
                               (format t "~&TN3270E: Client requests device type: ~A~%" device-type)
                               (setf (session-device-type session) device-type)
                               (let ((response (concatenate 'list
                                                            (list +tn3270e-device-type+ +tn3270e-is+)
                                                            (string-to-bytes device-type)
                                                            (list +tn3270e-connect+)
                                                            (string-to-bytes (or (session-lu-name session)
                                                                                 "TACLE001")))))
                                 (apply #'send-tn3270e-subneg stream response)
                                 (format t "~&TN3270E: Assigned LU name: ~A~%" (session-lu-name session))
                                 (return-from negotiate-tn3270e-device-type t))))
                            ((= subcmd +tn3270e-reject+)
                             (format t "~&TN3270E: Client rejected device-type negotiation~%")
                             (return-from negotiate-tn3270e-device-type nil))
                            (t
                             (format t "~&TN3270E: Unexpected device-type subcmd: ~A~%" subcmd)))))))))))))
      (sleep 0.1))
    (format t "~&TN3270E: Device-type negotiation timed out~%")
    nil))

(defun negotiate-tn3270e-functions (session)
  "Negotiate TN3270E functions with client.
Returns T on success, NIL on failure."
  (format t "~&TN3270E: Starting functions negotiation~%")
  (let ((stream (connection-stream (session-connection session))))
    (send-tn3270e-subneg stream +tn3270e-functions+ +tn3270e-request+
                         +fn-bind-image+ +fn-responses+)
    (sleep 0.1)
    (loop repeat 30 do
      (when (listen stream)
        (let ((b (read-byte stream nil nil)))
          (when (and b (= b +iac+))
            (let ((cmd (read-byte stream nil nil)))
              (when (= cmd +sb+)
                (let ((opt (read-byte stream nil nil)))
                  (when (= opt +telopt-tn3270e+)
                    (let ((data (read-until-iac-se stream)))
                      (when (and data (>= (length data) 2)
                                 (= (first data) +tn3270e-functions+))
                        (let ((subcmd (second data)))
                          (cond
                            ((= subcmd +tn3270e-is+)
                             (let ((functions (cddr data)))
                               (setf (session-functions session) functions)
                               (format t "~&TN3270E: Negotiated functions: ~A~%" functions)
                               (return-from negotiate-tn3270e-functions t)))
                            ((= subcmd +tn3270e-request+)
                             (let ((functions (cddr data)))
                               (setf (session-functions session)
                                     (intersection functions (list +fn-bind-image+ +fn-responses+)))
                               (apply #'send-tn3270e-subneg stream
                                      +tn3270e-functions+ +tn3270e-is+
                                      (session-functions session))
                               (format t "~&TN3270E: Agreed on functions: ~A~%"
                                       (session-functions session))
                               (return-from negotiate-tn3270e-functions t)))
                            (t
                             (format t "~&TN3270E: Unexpected functions subcmd: ~A~%" subcmd)))))))))))))
      (sleep 0.1))
    (format t "~&TN3270E: Functions negotiation timed out~%")
    nil))

(defun negotiate-tn3270e (session)
  "Complete full TN3270E subnegotiation after WILL/DO exchange.
Returns T if TN3270E mode established, NIL to fall back to basic TN3270."
  (format t "~&TN3270E: Beginning extended negotiation~%")
  (handler-case
      (when (and (negotiate-tn3270e-device-type session)
                 (negotiate-tn3270e-functions session))
        (setf (session-tn3270e-p session) t)
        (format t "~&TN3270E: Extended mode established~%")
        (send-bind-image session)
        t)
    (error (e)
      (format t "~&TN3270E: Negotiation failed with error: ~A~%" e)
      (format t "~&TN3270E: Falling back to basic TN3270 mode~%")
      nil)))

(defun send-bind-image (session)
  "Send a BIND-IMAGE to establish character set support including APL."
  (let ((stream (connection-stream (session-connection session))))
    (when (member +fn-bind-image+ (session-functions session))
      (format t "~&TN3270E: Sending BIND-IMAGE with APL charset support~%")
      (let* ((bind-data
               (vector
                #x31 #x01 #x03 #x03 #x00 #x00 #x00 #x00
                #x00 #x00 #x85 #x00
                24 80 24 80       ; default and alternate screen sizes
                #x02              ; number of character sets
                #x00 #x02 #xB9 #x00 #x25  ; charset 0: EBCDIC Latin
                #xF1 #x01 #x36 #x00 #x00  ; charset 1: APL/Text
                ))
             (header (make-tn3270e-header session +dt-bind-image+))
             (full-data (concatenate 'vector header bind-data))
             (escaped-data (escape-iac full-data)))
        (send-raw-bytes stream escaped-data)
        (send-raw-bytes stream (list +iac+ +eor+))
        t))))

;;; ============================================================
;;; Telnet Negotiation — Session Methods
;;; ============================================================

(defun send-telnet-negotiation (stream)
  "Send initial TN3270 telnet option negotiations."
  (send-raw-bytes stream (list +iac+ +will+ +telopt-binary+
                               +iac+ +will+ +telopt-eor+
                               +iac+ +do+ +telopt-binary+
                               +iac+ +do+ +telopt-eor+
                               +iac+ +do+ +telopt-ttype+
                               +iac+ +do+ +telopt-tn3270e+)))

(defun handle-telnet-command (session)
  "Handle an incoming telnet command after seeing IAC.
Updates session slots directly instead of global variables."
  (let* ((stream (connection-stream (session-connection session)))
         (cmd (read-byte stream nil nil)))
    (unless cmd (return-from handle-telnet-command nil))
    (case cmd
      ;; WILL - client offers to enable an option
      (#xFB
       (let ((opt (read-byte stream nil nil)))
         (when opt
           (cond
             ((= opt +telopt-binary+)
              (send-raw-bytes stream (list +iac+ +do+ +telopt-binary+)))
             ((= opt +telopt-eor+)
              (send-raw-bytes stream (list +iac+ +do+ +telopt-eor+)))
             ((= opt +telopt-ttype+)
              (send-raw-bytes stream (list +iac+ +do+ +telopt-ttype+))
              (sleep 0.05)
              (send-raw-bytes stream (list +iac+ +sb+ +telopt-ttype+ +ttype-send+ +iac+ +se+)))
             ((= opt +telopt-tn3270e+)
              (setf (session-tn3270e-p session) t)
              (send-raw-bytes stream (list +iac+ +do+ +telopt-tn3270e+)))
             (t
              (send-raw-bytes stream (list +iac+ +dont+ opt)))))))

      ;; DO - client requests we enable an option
      (#xFD
       (let ((opt (read-byte stream nil nil)))
         (when opt
           (cond
             ((= opt +telopt-binary+)
              (send-raw-bytes stream (list +iac+ +will+ +telopt-binary+)))
             ((= opt +telopt-eor+)
              (send-raw-bytes stream (list +iac+ +will+ +telopt-eor+)))
             ((= opt +telopt-ttype+)
              (send-raw-bytes stream (list +iac+ +will+ +telopt-ttype+)))
             ((= opt +telopt-tn3270e+)
              (setf (session-tn3270e-p session) t)
              (send-raw-bytes stream (list +iac+ +will+ +telopt-tn3270e+)))
             (t
              (send-raw-bytes stream (list +iac+ +wont+ opt)))))))

      ;; WONT - client refuses option
      (#xFC
       (let ((opt (read-byte stream nil nil)))
         (when (and opt (= opt +telopt-tn3270e+))
           (setf (session-tn3270e-p session) nil))))

      ;; DONT - client tells us not to use option
      (#xFE
       (let ((opt (read-byte stream nil nil)))
         (when (and opt (= opt +telopt-tn3270e+))
           (setf (session-tn3270e-p session) nil))))

      ;; SB - Subnegotiation
      (#xFA
       (let ((opt (read-byte stream nil nil)))
         (cond
           ((= opt +telopt-ttype+)
            (let ((subcmd (read-byte stream nil nil)))
              (cond
                ((= subcmd +ttype-is+)
                 (let ((ttype-bytes nil))
                   (loop
                     (let ((b (read-byte stream nil nil)))
                       (unless b (return))
                       (cond
                         ((= b +iac+)
                          (let ((next (read-byte stream nil nil)))
                            (cond
                              ((= next +se+)
                               (setf (session-terminal-type session)
                                     (coerce (mapcar #'code-char (nreverse ttype-bytes)) 'string))
                               (let ((ttype (session-terminal-type session)))
                                 (cond ((string= ttype "IBM-3279-2-E")
                                        (setf (session-screen-cols session) 80
                                              (session-screen-rows session) 24))
                                       ((string= ttype "IBM-3279-3-E")
                                        (setf (session-screen-cols session) 80
                                              (session-screen-rows session) 32))
                                       ((string= ttype "IBM-3279-4-E")
                                        (setf (session-screen-cols session) 80
                                              (session-screen-rows session) 43))
                                       ((string= ttype "IBM-3279-5-E")
                                        (setf (session-screen-cols session) 132
                                              (session-screen-rows session) 27))))
                               (return))
                              ((= next +iac+)
                               (push +iac+ ttype-bytes))
                              (t
                               (push b ttype-bytes)
                               (push next ttype-bytes)))))
                         (t
                          (push b ttype-bytes)))))))
                ((= subcmd +ttype-send+)
                 (send-raw-bytes stream (concatenate 'list
                                                     (list +iac+ +sb+ +telopt-ttype+ +ttype-is+)
                                                     (map 'list #'char-code "IBM-3278-2-E")
                                                     (list +iac+ +se+)))))))

           ;; TN3270E subnegotiation handled separately in negotiate-tn3270e
           ((= opt +telopt-tn3270e+)
            (read-until-iac-se stream))

           (t
            ;; Unknown subnegotiation - drain until IAC SE
            (loop
              (let ((b (read-byte stream nil nil)))
                (unless b (return))
                (when (= b +iac+)
                  (let ((next (read-byte stream nil nil)))
                    (when (or (null next) (= next +se+))
                      (return))))))))))
      (t nil)))
  nil)

(defmethod negotiate ((session session-3270))
  "Complete telnet negotiation including TN3270E if supported.
Sets session-tn3270e-p optimistically during option exchange;
clears it if extended negotiation fails."
  ;; Reset negotiation state
  (setf (session-tn3270e-p session) nil
        (session-terminal-type session) nil
        (session-device-type session) nil
        (session-functions session) nil
        (session-sequence session) 0)

  (send-telnet-negotiation (connection-stream (session-connection session)))

  ;; Process initial responses for basic options
  (loop repeat 30 do
    (sleep 0.1)
    (loop :while (listen (connection-stream (session-connection session)))
          :do (let ((b (read-byte (connection-stream (session-connection session))
                                  nil nil)))
                (when (and b (= b +iac+))
                  (handle-telnet-command session)))))

  ;; If client indicated TN3270E support, attempt extended negotiation.
  ;; session-tn3270e-p was set to T by handle-telnet-command when the client
  ;; sent WILL TN3270E.  We now either confirm it or clear it.
  (when (session-tn3270e-p session)
    ;; Reset to nil — negotiate-tn3270e will set it back to T on success
    (setf (session-tn3270e-p session) nil)
    (negotiate-tn3270e session))

  (format t "~&Negotiation complete: TN3270E=~A, Terminal=~A, Display=~Dx~D~%"
          (session-tn3270e-p session) (session-terminal-type session)
          (session-screen-cols session) (session-screen-rows session))
  t)

;;; ============================================================
;;; Session I/O Methods
;;; ============================================================

(defmethod send-screen ((session session-3270) builder-or-bytes &key (erase t))
  "Send 3270 data stream with proper framing.
BUILDER-OR-BYTES is either a stream-builder or a byte vector.
In TN3270E mode, prepends the 5-byte header."
  (let* ((stream (connection-stream (session-connection session)))
         (data (etypecase builder-or-bytes
                 (stream-builder (builder-result builder-or-bytes))
                 (sequence builder-or-bytes)))
         (cmd (cond ((not erase) +cmd-write+)
                    ((or (> (session-screen-rows session) 24)
                         (> (session-screen-cols session) 80))
                     +cmd-erase-write-alternate+)
                    (t +cmd-erase-write+)))
         (wcc #x42)
         (full-data (concatenate 'vector (vector cmd wcc) data)))
    (when (session-tn3270e-p session)
      (setf full-data (concatenate 'vector
                                   (make-tn3270e-header session +dt-3270-data+)
                                   full-data)))
    (let ((escaped-data (escape-iac full-data)))
      (send-raw-bytes stream escaped-data)
      (send-raw-bytes stream (list +iac+ +eor+)))))

(defun read-3270-response (session)
  "Read a 3270 response from terminal (until IAC EOR).
In TN3270E mode, strips the 5-byte header.
Returns the payload byte vector, or NIL on disconnect."
  (let ((stream (connection-stream (session-connection session)))
        (buffer (make-array 1024 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0))
        (prev-byte nil))
    (loop
      (let ((byte (read-byte stream nil nil)))
        (unless byte (return nil))
        (cond
          ((and (eql prev-byte +iac+) (eql byte +iac+))
           (setf prev-byte nil))
          ((and (eql prev-byte +iac+) (eql byte +eor+))
           (decf (fill-pointer buffer))
           (return (if (and (session-tn3270e-p session) (>= (length buffer) 5))
                       (subseq buffer 5)
                       buffer)))
          (t
           (vector-push-extend byte buffer)
           (setf prev-byte byte)))))))

;;; ============================================================
;;; Server Methods
;;; ============================================================

(defvar *session-counter* 0
  "Monotonically increasing session ID counter.")

(defmethod accept-connection ((server telnet-server))
  "Accept a new TCP connection and create a session.
Returns the new session, or NIL if no connection was waiting."
  (let ((client-socket (usocket:socket-accept (server-socket server)
                                              :element-type '(unsigned-byte 8))))
    (when client-socket
      (let* ((conn (make-instance 'connection
                                  :socket client-socket
                                  :stream (usocket:socket-stream client-socket)
                                  :peer-address (usocket:get-peer-address client-socket)
                                  :peer-port (usocket:get-peer-port client-socket)))
             (session (make-instance (server-session-class server)
                                    :id (incf *session-counter*)
                                    :connection conn)))
        (setf (gethash (session-id session) (server-sessions server)) session)
        (format t "~&Client connected from ~A:~A (session ~D)~%"
                (peer-address conn) (peer-port conn) (session-id session))
        session))))

(defmethod remove-session ((server telnet-server) (session session))
  "Remove SESSION from the server's registry and close its connection."
  (remhash (session-id session) (server-sessions server))
  (handler-case
      (usocket:socket-close (connection-socket (session-connection session)))
    (error () nil))
  (setf (session-state session) :closed)
  (format t "~&Session ~D closed~%" (session-id session)))

;;; ============================================================
;;; Demo Application State
;;; ============================================================

(defstruct demo-state
  (entered-text "")
  (messages (make-array 10 :initial-element ""))
  (message-count 0)
  (color-mode 0)
  (highlight-mode 0))

(defun cycle-color (state)
  "Cycle through colors."
  (setf (demo-state-color-mode state)
        (mod (1+ (demo-state-color-mode state)) 8)))

(defun cycle-highlight (state)
  "Cycle through highlight modes."
  (setf (demo-state-highlight-mode state)
        (mod (1+ (demo-state-highlight-mode state)) 4)))

(defun get-current-color (state)
  "Get current color code."
  (aref #(#xF7 #xF1 #xF2 #xF3 #xF4 #xF5 #xF6 #x00)
        (demo-state-color-mode state)))

(defun get-color-name (state)
  (aref #("White" "Blue" "Red" "Pink" "Green" "Turquoise" "Yellow" "Default")
        (demo-state-color-mode state)))

(defun get-current-highlight (state)
  "Get current highlight code."
  (aref #(#x00 #xF1 #xF2 #xF4)
        (demo-state-highlight-mode state)))

(defun get-highlight-name (state)
  (aref #("Normal" "Blink" "Reverse" "Underscore")
        (demo-state-highlight-mode state)))

(defun add-message (state text)
  "Add a message to the message history."
  (let ((idx (mod (demo-state-message-count state) 10)))
    (setf (aref (demo-state-messages state) idx) text)
    (incf (demo-state-message-count state))))

;;; ============================================================
;;; Demo Screen Building
;;; ============================================================

(defun build-demo-screen (session state)
  "Build the demo application screen.
SESSION provides screen geometry and protocol state.
STATE is the demo-state struct."
  (let ((b (make-builder :cols (session-screen-cols session)))
        (rows (session-screen-rows session))
        (cols (session-screen-cols session)))

    ;; Title bar - row 0
    (builder-sba b 0 0)
    (builder-sa b +xa-color+ +color-white+)
    (builder-sa b +xa-highlight+ +highlight-reverse+)
    (builder-emit-string b (format nil "~VA"
                                   cols
                                   (if (session-tn3270e-p session)
                                       "  TN3270E Demo Server - Common Lisp Implementation"
                                       "  TN3270 Demo Server - Common Lisp Implementation")))

    (builder-sa b +xa-highlight+ +highlight-default+)

    ;; Connection info - row 1
    (builder-sba b 1 2)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b (format nil "Mode: ~A  Terminal: ~A  LU: ~A"
                                   (if (session-tn3270e-p session) "TN3270E" "TN3270")
                                   (or (session-terminal-type session) "Unknown")
                                   (if (session-tn3270e-p session)
                                       (or (session-lu-name session) "N/A")
                                       "N/A")))

    ;; Color demonstration section - row 3
    (builder-sba b 3 2)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b "Color Demonstration:")

    (builder-sba b 4 4)
    (builder-sa b +xa-color+ +color-blue+)
    (builder-emit-string b "Blue")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-red+)
    (builder-emit-string b "Red")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-pink+)
    (builder-emit-string b "Pink")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-green+)
    (builder-emit-string b "Green")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b "Turquoise")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-yellow+)
    (builder-emit-string b "Yellow")
    (builder-sa b +xa-color+ +color-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-color+ +color-white+)
    (builder-emit-string b "White")

    ;; APL characters
    (builder-sba b 5 2)
    (builder-emit-string b "APL box: ")
    (builder-sa b +xa-charset+ +charset-apltext+)
    (builder-ge b #xC5 #xA2 #xA2 #xD5)
    (builder-sba b 5 21)
    (builder-sa b +xa-charset+ +charset-default+)
    (builder-emit-string b "Arrows: ")
    (builder-sa b +xa-charset+ +charset-apltext+)
    (builder-ge b #x8A #x8B #x9F #x8F)
    (builder-sa b +xa-charset+ +charset-default+)

    ;; Highlight demonstration - row 6
    (builder-sba b 6 2)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b "Highlight Modes:")

    (builder-sba b 7 4)
    (builder-sa b +xa-color+ +color-green+)
    (builder-sa b +xa-highlight+ +highlight-default+)
    (builder-emit-string b "Normal")
    (builder-emit-string b "  ")
    (builder-sa b +xa-highlight+ +highlight-underscore+)
    (builder-emit-string b "Underscore")
    (builder-sa b +xa-highlight+ +highlight-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-highlight+ +highlight-reverse+)
    (builder-emit-string b "Reverse")
    (builder-sa b +xa-highlight+ +highlight-default+)
    (builder-emit-string b "  ")
    (builder-sa b +xa-highlight+ +highlight-blink+)
    (builder-emit-string b "Blink")
    (builder-sa b +xa-highlight+ +highlight-default+)

    ;; Input section - row 9-10
    (builder-sba b 9 2)
    (builder-sa b +xa-color+ +color-yellow+)
    (builder-emit-string b "Enter text below and press ENTER to submit:")

    (builder-sba b 10 2)
    (builder-sa b +xa-color+ +color-white+)
    (builder-emit-string b "[")
    (builder-sf b (logior +fa-intensity-high+ +fa-mdt+))
    (builder-sa b +xa-color+ (get-current-color state))
    (builder-sa b +xa-highlight+ (get-current-highlight state))
    (builder-emit-string b (format nil "~50A" ""))
    (builder-sf b (logior +fa-protect+ +fa-intensity-normal+))
    (builder-sa b +xa-color+ +color-white+)
    (builder-sa b +xa-highlight+ +highlight-default+)
    (builder-emit-string b "]")

    (builder-sba b 11 2)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b (format nil "Input color: ~A  Highlight: ~A"
                                   (get-color-name state)
                                   (get-highlight-name state)))

    ;; Function key help - row 13
    (builder-sba b 13 2)
    (builder-sa b +xa-color+ +color-pink+)
    (builder-emit-string b "Function Keys:")

    (builder-sba b 14 4)
    (builder-sa b +xa-color+ +color-white+)
    (builder-emit-string b "PF1=Help  PF2=Cycle Color  PF3=Cycle Highlight  PF4=Clear Messages")

    (builder-sba b 15 4)
    (builder-emit-string b "PF5-PF12=Show Key Pressed  ENTER=Submit Text  CLEAR=Refresh")

    ;; Message history section - row 17
    (builder-sba b 17 2)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b "Message History:")

    (let ((msgs (demo-state-messages state))
          (count (demo-state-message-count state)))
      (loop for i from 0 below (min count (- rows 18))
            for msg-idx = (mod (- count 1 i) 10)
            for row = (+ 18 i)
            do (builder-sba b row 4)
               (builder-sa b +xa-color+ +color-green+)
               (builder-emit-string b (format nil "~70A" (aref msgs msg-idx)))))

    ;; Status bar - last row
    (builder-sba b (1- rows) 0)
    (builder-sa b +xa-color+ +color-white+)
    (builder-sa b +xa-highlight+ +highlight-reverse+)
    (builder-emit-string b (format nil "~VA"
                                   cols
                                   (format nil "  ~A Demo | Messages: ~D | Position cursor in field and type"
                                           (if (session-tn3270e-p session) "TN3270E" "TN3270")
                                           (demo-state-message-count state))))
    (builder-sa b +xa-highlight+ +highlight-default+)

    ;; Position cursor in input field
    (builder-sba b 10 4)
    (builder-ic b)

    b))

(defun build-help-screen (session)
  "Build a help screen."
  (let ((b (make-builder :cols (session-screen-cols session)))
        (cols (session-screen-cols session)))

    (builder-sba b 0 0)
    (builder-sa b +xa-color+ +color-white+)
    (builder-sa b +xa-highlight+ +highlight-reverse+)
    (builder-emit-string b (format nil "~VA" cols "  TN3270 Demo - Help Screen"))
    (builder-sa b +xa-highlight+ +highlight-default+)

    (builder-sba b 3 5)
    (builder-sa b +xa-color+ +color-yellow+)
    (builder-emit-string b "Welcome to the TN3270 Demo Server!")

    (builder-sba b 5 5)
    (builder-sa b +xa-color+ +color-turquoise+)
    (builder-emit-string b "This demo showcases IBM 3270 terminal features:")

    (builder-sba b 7 8)
    (builder-sa b +xa-color+ +color-green+)
    (builder-emit-string b "* Extended color attributes (7 colors)")

    (builder-sba b 8 8)
    (builder-emit-string b "* Highlight modes (blink, reverse, underscore)")

    (builder-sba b 9 8)
    (builder-emit-string b "* Protected and unprotected fields")

    (builder-sba b 10 8)
    (builder-emit-string b "* AID key handling (Enter, Clear, PF keys)")

    (builder-sba b 11 8)
    (builder-emit-string b "* Field input and modified data tag (MDT)")

    (builder-sba b 12 8)
    (builder-emit-string b "* TN3270E extended protocol support (RFC 2355)")

    (builder-sba b 14 5)
    (builder-sa b +xa-color+ +color-pink+)
    (builder-emit-string b "Implementation Details:")

    (builder-sba b 16 8)
    (builder-sa b +xa-color+ +color-white+)
    (builder-emit-string b "Written in Common Lisp using usocket for networking.")

    (builder-sba b 17 8)
    (builder-emit-string b "Supports both TN3270 and TN3270E protocols.")

    (builder-sba b 20 5)
    (builder-sa b +xa-color+ +color-yellow+)
    (builder-emit-string b "Press any key to return to the main screen...")

    (builder-sba b 20 55)
    (builder-ic b)

    b))

;;; ============================================================
;;; Session Run Loop
;;; ============================================================

(defun run-session (session)
  "Run the main interaction loop for a 3270 demo session.
Negotiates, sends the initial screen, then loops reading input."
  (let ((state (make-demo-state))
        (show-help nil))
    (handler-case
        (progn
          (negotiate session)
          (send-screen session (build-demo-screen session state))

          (loop
            (let ((response (read-3270-response session)))
              (unless response
                (format t "~&Session ~D: Client disconnected~%" (session-id session))
                (return))

              (multiple-value-bind (aid cursor fields)
                  (parse-3270-response response)
                (declare (ignore cursor))
                (format t "~&Session ~D: AID=~A Fields=~S~%"
                        (session-id session) (aid-to-string aid) fields)

                (cond
                  (show-help
                   (setf show-help nil))

                  ((= aid +aid-enter+)
                   (let ((text (string-trim '(#\Space #\Null)
                                            (or (second (first fields)) ""))))
                     (when (plusp (length text))
                       (add-message state (format nil "You entered: ~A" text))
                       (setf (demo-state-entered-text state) text))))

                  ((= aid +aid-clear+)
                   (add-message state "Screen refreshed"))

                  ((= aid +aid-pf1+)
                   (setf show-help t))

                  ((= aid +aid-pf2+)
                   (cycle-color state)
                   (add-message state (format nil "Input color changed to: ~A"
                                              (get-color-name state))))

                  ((= aid +aid-pf3+)
                   (cycle-highlight state)
                   (add-message state (format nil "Highlight changed to: ~A"
                                              (get-highlight-name state))))

                  ((= aid +aid-pf4+)
                   (setf (demo-state-message-count state) 0)
                   (loop for i from 0 below 10 do
                     (setf (aref (demo-state-messages state) i) "")))

                  ((member aid (list +aid-pf5+ +aid-pf6+ +aid-pf7+ +aid-pf8+
                                     +aid-pf9+ +aid-pf10+ +aid-pf11+ +aid-pf12+))
                   (add-message state (format nil "You pressed: ~A"
                                              (aid-to-string aid))))

                  ((member aid (list +aid-pa1+ +aid-pa2+ +aid-pa3+))
                   (add-message state (format nil "Program Attention: ~A"
                                              (aid-to-string aid)))))

                (if show-help
                    (send-screen session (build-help-screen session))
                    (send-screen session (build-demo-screen session state)))))))

      (error (e)
        (format t "~&Session ~D: Error: ~A~%" (session-id session) e)))))

;;; ============================================================
;;; Server Start/Stop
;;; ============================================================

(defmethod start-server ((server telnet-server))
  "Start the TN3270 server on the configured port."
  (when (server-socket server)
    (format t "Server already running. Call (stop-server) first.~%")
    (return-from start-server nil))

  (setf (server-running-p server) t)
  (setf (server-socket server)
        (usocket:socket-listen "0.0.0.0" (server-port server)
                               :reuse-address t :element-type '(unsigned-byte 8)))

  (format t "~&======================================~%")
  (format t "TN3270/TN3270E Server started.~%")
  (format t "Port: ~D~%" (server-port server))
  (format t "Connect with a 3270 emulator:~%")
  (format t "  c3270 localhost:~D~%" (server-port server))
  (format t "  x3270 localhost:~D~%" (server-port server))
  (format t "======================================~%")

  (unwind-protect
       (loop :while (server-running-p server) :do
         (handler-case
             (when (usocket:wait-for-input (server-socket server) :timeout 1)
               (let ((session (accept-connection server)))
                 (when session
                   (unwind-protect
                        (run-session session)
                     (remove-session server session)))))
           (error (e)
             (unless (typep e 'usocket:socket-error)
               (format t "~&Server error: ~A~%" e)))))

    (when (server-socket server)
      (usocket:socket-close (server-socket server))
      (setf (server-socket server) nil)))

  (format t "~&Server stopped.~%"))

(defmethod stop-server ((server telnet-server))
  "Stop the TN3270 server."
  (setf (server-running-p server) nil)
  (format t "~&Stopping server...~%"))
