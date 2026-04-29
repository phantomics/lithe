;;;; package.lisp

(defpackage #:lithe
  (:use #:cl)
  (:shadowing-import-from #:usocket #:socket-listen #:socket-accept #:socket-close
                          #:socket-error #:socket-stream #:get-peer-address #:get-peer-port
                          #:wait-for-input)
  (:export
   ;; Telnet option
   #:telnet-option
   #:option-code
   #:option-us
   #:option-them
   #:option-requested-p

   ;; Connection
   #:connection
   #:connection-socket
   #:connection-stream
   #:peer-address
   #:peer-port
   #:connection-options
   #:connection-state
   #:connection-option
   #:send-bytes
   #:close-connection

   ;; Cell (struct)
   #:cell
   #:make-cell
   #:cell-char-code
   #:cell-color
   #:cell-highlight
   #:cell-charset

   ;; Character matrix
   #:character-matrix
   #:matrix-rows
   #:matrix-cols
   #:matrix-cells
   #:cell-at
   #:clear-matrix
   #:copy-matrix
   #:blit

   ;; Field
   #:field
   #:field-address
   #:field-length
   #:field-attribute
   #:field-color
   #:field-highlight
   #:field-charset
   #:field-protected-p
   #:field-numeric-p
   #:field-hidden-p
   #:field-intensified-p
   #:field-modified-p

   ;; Screen
   #:screen-3270
   #:screen-matrix
   #:screen-fields
   #:screen-cursor-address
   #:screen-dirty-p
   #:screen-name
   #:define-field
   #:field-at-address
   #:set-text
   #:read-field-content
   #:build-datastream
   #:apply-input

   ;; Session
   #:session
   #:session-id
   #:session-connection
   #:session-state
   #:session-created-at
   #:negotiate
   #:handle-input
   #:send-screen
   #:push-screen
   #:pop-screen
   #:close-session

   ;; Session-3270
   #:session-3270
   #:session-terminal-type
   #:session-tn3270e-p
   #:session-functions
   #:session-device-type
   #:session-lu-name
   #:session-screen-rows
   #:session-screen-cols
   #:session-current-screen
   #:session-screen-stack
   #:session-sequence

   ;; Server
   #:telnet-server
   #:server-port
   #:server-socket
   #:server-sessions
   #:server-running-p
   #:server-session-class
   #:start-server
   #:stop-server
   #:accept-connection
   #:remove-session))
