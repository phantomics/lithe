;;;; lithe.lisp

(in-package #:lithe)

;;; ============================================================
;;; Server
;;; ============================================================

(defclass telnet-server ()
  ((%port          :initarg :port
                   :accessor server-port
                   :initform 3270
                   :type fixnum
                   :documentation "TCP port to listen on")
   (%socket        :initform nil
                   :accessor server-socket
                   :documentation "The listening usocket server-socket")
   (%sessions      :initform (make-hash-table)
                   :accessor server-sessions
                   :documentation "Hash table of session-id -> session")
   (%running-p     :initform nil
                   :accessor server-running-p
                   :documentation "True while the server accept loop is active")
   (%session-class :initarg :session-class
                   :accessor server-session-class
                   :initform 'session-3270
                   :documentation "Class to instantiate for new connections. Allows subclassed servers to produce subclassed sessions without overriding the accept method."))
  (:documentation "Top-level telnet server. Listens for incoming connections, creates sessions of the configured class, and manages the session registry."))

;;; ============================================================
;;; Telnet Option Negotiation State
;;; ============================================================

(defclass telnet-option ()
  ((%code      :initarg :code
               :accessor option-code
               :type (unsigned-byte 8)
               :documentation "Telnet option number (e.g. #x00 BINARY, #x19 EOR)")
   (%us        :initform :wont
               :accessor option-us
               :type (member :will :wont)
               :documentation "Our announced state (WILL/WONT)")
   (%them      :initform :dont
               :accessor option-them
               :type (member :do :dont)
               :documentation "Their announced state (DO/DONT)")
   (%requested :initform nil
               :accessor option-requested-p
               :documentation "Have we sent an initial request for this option?"))
  (:documentation "Tracks the negotiation state of a single telnet option.
Each option has independent WILL/WONT (us) and DO/DONT (them) state."))

;;; ============================================================
;;; Connection
;;; ============================================================

(defclass connection ()
  ((socket       :initarg :socket
                 :accessor connection-socket
                 :documentation "The underlying usocket object")
   (stream       :initarg :stream
                 :accessor connection-stream
                 :documentation "Binary (unsigned-byte 8) stream from usocket")
   (peer-address :initarg :peer-address
                 :accessor peer-address
                 :documentation "Remote IP address")
   (peer-port    :initarg :peer-port
                 :accessor peer-port
                 :documentation "Remote port number")
   (options      :initform (make-hash-table)
                 :accessor connection-options
                 :documentation "Hash table of option-code -> telnet-option instance")
   (state        :initform :new
                 :accessor connection-state
                 :type (member :new :negotiating :established :closed)
                 :documentation "Current connection lifecycle state"))
  (:documentation "A raw TCP connection with telnet protocol framing.
Handles IAC escaping, option negotiation tracking, and byte-level I/O.
Does not know what application protocol runs on top."))

;;; ============================================================
;;; Screen (3270 Panel)
;;; ============================================================

(defclass screen-3270 ()
  ((matrix         :initarg :matrix
                   :accessor screen-matrix
                   :type character-matrix
                   :documentation "The character data backing this screen")
   (fields         :initform '()
                   :accessor screen-fields
                   :type list
                   :documentation "Ordered list of field objects overlaying the matrix")
   (cursor-address :initform 0
                   :accessor screen-cursor-address
                   :type fixnum
                   :documentation "Linear buffer address of the cursor")
   (dirty-p        :initform t
                   :accessor screen-dirty-p
                   :documentation "True when the screen needs retransmission")
   (name           :initarg :name
                   :accessor screen-name
                   :initform nil
                   :documentation "Symbolic name for panel lookup and debugging"))
  (:documentation "A 3270 panel: a character-matrix with overlaid field definitions
and cursor state.  Multiple screens can exist simultaneously; the session
determines which one is currently displayed."))

;;; ============================================================
;;; Field (3270)
;;; ============================================================

(defclass field ()
  ((address   :initarg :address
              :accessor field-address
              :type fixnum
              :documentation "Linear buffer address (row * cols + col)")
   (length    :initarg :length
              :accessor field-length
              :type fixnum
              :documentation "Number of character positions in this field")
   (attribute :initarg :attribute
              :accessor field-attribute
              :type (unsigned-byte 8)
              :documentation "Classic 3270 field attribute byte.
Encodes protected, numeric, intensity, and MDT bits.")
   (color     :initform #x00
              :initarg :color
              :accessor field-color
              :type (unsigned-byte 8)
              :documentation "Extended color attribute")
   (highlight :initform #x00
              :initarg :highlight
              :accessor field-highlight
              :type (unsigned-byte 8)
              :documentation "Extended highlight attribute")
   (charset   :initform #x00
              :initarg :charset
              :accessor field-charset
              :type (unsigned-byte 8)
              :documentation "Extended character set attribute"))
  (:documentation "A 3270 field: a contiguous run of the character matrix
governed by a single set of attributes.  The attribute byte at the field's
start position determines editability, visibility, and input constraints."))

;;; --- Field attribute byte decoders ---

(defmethod field-protected-p ((f field))
  "True if the field is protected (read-only)."
  (logbitp 5 (field-attribute f)))

(defmethod field-numeric-p ((f field))
  "True if the field accepts only numeric input."
  (logbitp 4 (field-attribute f)))

(defmethod field-hidden-p ((f field))
  "True if the field is non-display (invisible)."
  (= (logand (field-attribute f) #x0C) #x0C))

(defmethod field-intensified-p ((f field))
  "True if the field is high-intensity."
  (= (logand (field-attribute f) #x0C) #x08))

(defmethod field-modified-p ((f field))
  "True if the modified data tag (MDT) is set."
  (logbitp 0 (field-attribute f)))

;;; ============================================================
;;; Character Matrix and Cell
;;; ============================================================

(defclass character-matrix ()
  ((rows  :initarg :rows
          :accessor matrix-rows
          :type fixnum
          :documentation "Number of rows")
   (cols  :initarg :cols
          :accessor matrix-cols
          :type fixnum
          :documentation "Number of columns")
   (cells :accessor matrix-cells
          :documentation "Flat simple-vector of cell structs, row-major order"))
  (:documentation "A rows x cols grid of cells.
Fundamental storage for screen content and off-screen panel templates.
Cells are addressed either by (row, col) or by linear buffer address."))

(defstruct (cell (:constructor make-cell
                     (&optional (char-code #x00) (color #x00)
                                (highlight #x00) (charset #x00))))
  "A single position in a character matrix.
Stores an EBCDIC character code and extended attributes."
  (char-code  #x00 :type (unsigned-byte 8))
  (color      #x00 :type (unsigned-byte 8))
  (highlight  #x00 :type (unsigned-byte 8))
  (charset    #x00 :type (unsigned-byte 8)))

(defmethod initialize-instance :after ((m character-matrix) &key)
  "Allocate the cells vector after rows and cols are known."
  (let ((size (* (matrix-rows m) (matrix-cols m))))
    (setf (matrix-cells m)
          (let ((v (make-array size)))
            (dotimes (i size v)
              (setf (aref v i) (make-cell)))))))

;;; ============================================================
;;; Session
;;; ============================================================

(defclass session ()
  ((id         :initarg :id
               :accessor session-id
               :documentation "Unique session identifier")
   (connection :initarg :connection
               :accessor session-connection
               :type connection
               :documentation "The underlying telnet connection")
   (state      :initform :new
               :accessor session-state
               :type (member :new :negotiating :active :closed)
               :documentation "Session lifecycle state")
   (created-at :initform (get-universal-time)
               :accessor session-created-at
               :documentation "Universal time when the session was created"))
  (:documentation "Base session class.  Binds a connection to application state.
Subclass this for specific terminal protocols."))

(defclass session-3270 (session)
  ((terminal-type    :initform nil
                     :accessor session-terminal-type
                     :documentation "Terminal type string from negotiation (e.g. IBM-3279-2-E)")
   (tn3270e-p        :initform nil
                     :accessor session-tn3270e-p
                     :documentation "True if TN3270E extended mode is active")
   (functions        :initform nil
                     :accessor session-functions
                     :documentation "Available TN3270E functions")
   (device-type      :initform nil
                     :accessor session-device-type
                     :documentation "TN3270E negotiated device type string")
   (lu-name          :initform nil
                     :accessor session-lu-name
                     :documentation "TN3270E logical unit name")
   (screen-rows      :initform 24
                     :accessor session-screen-rows
                     :type fixnum)
   (screen-cols      :initform 80
                     :accessor session-screen-cols
                     :type fixnum)
   (current-screen   :initform nil
                     :accessor session-current-screen
                     :type (or null screen-3270)
                     :documentation "The screen currently displayed on the terminal")
   (screen-stack     :initform '()
                     :accessor session-screen-stack
                     :type list
                     :documentation "Stack of previous screens for push/pop panel navigation")
   (tn3270e-sequence :initform 0
                     :accessor session-sequence
                     :type fixnum
                      :documentation "TN3270E header sequence counter"))
  (:documentation "A 3270 terminal session.  Extends the base session with
screen geometry, TN3270E protocol state, and panel management."))

;;; ============================================================
;;; Generic Functions — Connection
;;; ============================================================

(defgeneric connection-option (connection code)
  (:documentation "Look up or create the telnet-option for CODE on this connection."))

(defgeneric send-bytes (connection bytes)
  (:documentation "Write a sequence of bytes to the connection's stream and flush."))

(defgeneric close-connection (connection)
  (:documentation "Shut down the socket and mark the connection closed."))

;;; ============================================================
;;; Generic Functions — Character Matrix
;;; ============================================================

(defgeneric cell-at (matrix row col)
  (:documentation "Return the cell struct at (ROW, COL)."))

(defgeneric (setf cell-at) (cell matrix row col)
  (:documentation "Set the cell struct at (ROW, COL)."))

(defgeneric clear-matrix (matrix &key char-code)
  (:documentation "Reset every cell in the matrix to defaults.
If CHAR-CODE is supplied, fill with that EBCDIC value instead of #x00."))

(defgeneric copy-matrix (matrix)
  (:documentation "Return a fresh deep copy of MATRIX (cells are copied)."))

(defgeneric blit (source target source-row source-col target-row target-col rows cols)
  (:documentation "Copy a rectangular region of ROWS x COLS cells
from SOURCE at (SOURCE-ROW, SOURCE-COL)
to TARGET at (TARGET-ROW, TARGET-COL)."))

;;; ============================================================
;;; Generic Functions — Screen / Panel
;;; ============================================================

(defgeneric define-field (screen address length attribute &key color highlight charset)
  (:documentation "Add a field definition to SCREEN at the given buffer ADDRESS.
Returns the new field object."))

(defgeneric field-at-address (screen address)
  (:documentation "Return the field whose range contains ADDRESS, or NIL."))

(defgeneric set-text (screen row col string)
  (:documentation "Write STRING into the character matrix starting at (ROW, COL).
Characters are converted to EBCDIC and stored in successive cells."))

(defgeneric read-field-content (screen field)
  (:documentation "Extract the character content of FIELD from the matrix as a string."))

(defgeneric build-datastream (screen &key erase)
  (:documentation "Serialize SCREEN into a 3270 data stream byte vector
suitable for transmission.  If ERASE is true, use Erase/Write; otherwise Write."))

(defgeneric apply-input (screen aid cursor-address field-data)
  (:documentation "Update SCREEN state from parsed inbound 3270 data.
AID is the attention identifier byte, CURSOR-ADDRESS is where the cursor was,
and FIELD-DATA is the list of (address content) pairs for modified fields."))

;;; ============================================================
;;; Generic Functions — Session
;;; ============================================================

(defgeneric negotiate (session)
  (:documentation "Run telnet and protocol-specific option negotiation.
For session-3270 this includes BINARY, EOR, TTYPE, and optionally TN3270E."))

(defgeneric handle-input (session data)
  (:documentation "Process inbound data received from the terminal.
DATA is the raw byte vector after telnet deframing."))

(defgeneric send-screen (session screen &key)
  (:documentation "Serialize SCREEN and transmit it to the session's terminal.
SCREEN may be a screen-3270, stream-builder, or byte vector depending on the method.
Handles TN3270E header framing when applicable."))

(defgeneric push-screen (session screen)
  (:documentation "Push the current screen onto the stack and display SCREEN."))

(defgeneric pop-screen (session)
  (:documentation "Pop the top screen from the stack and display it.
Returns NIL if the stack is empty."))

(defgeneric close-session (session)
  (:documentation "Shut down the session: close the connection and clean up state."))

;;; ============================================================
;;; Generic Functions — Server
;;; ============================================================

(defgeneric start-server (server)
  (:documentation "Open the listening socket and enter the accept loop."))

(defgeneric stop-server (server)
  (:documentation "Signal the accept loop to stop and close the listening socket."))

(defgeneric accept-connection (server)
  (:documentation "Accept a new TCP connection and create a session of the
server's configured session-class.  Returns the new session."))

(defgeneric remove-session (server session)
  (:documentation "Remove SESSION from the server's registry and close it."))
