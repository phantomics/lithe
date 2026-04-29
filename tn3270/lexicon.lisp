;;;; lexicon.lisp

(defpackage #:lithe/tn3270.lexicon
  (:use :cl)
  (:export #:+iac+ #:+dont+ #:+do+ #:+wont+ #:+will+ #:+sb+ #:+se+
           #:+eor+ #:+telopt-binary+ #:+telopt-eor+ #:+telopt-ttype+
           #:+telopt-tn3270e+ #:+ttype-is+ #:+ttype-send+
           #:+tn3270e-associate+ #:+tn3270e-connect+ #:+tn3270e-device-type+
           #:+tn3270e-functions+ #:+tn3270e-is+ #:+tn3270e-reason+
           #:+tn3270e-reject+ #:+tn3270e-request+ #:+tn3270e-send+
           #:+reason-conn-partner+ #:+reason-device-in-use+
           #:+reason-inv-associate+ #:+reason-inv-name+
           #:+reason-inv-device-type+ #:+reason-type-name-error+
           #:+reason-unknown-error+ #:+reason-unsupported-req+ #:+fn-bind-image+
           #:+fn-data-stream-ctl+ #:+fn-responses+ #:+fn-scs-ctl-codes+
           #:+fn-sysreq+ #:+dt-3270-data+ #:+dt-scs-data+ #:+dt-response+
           #:+dt-bind-image+ #:+dt-unbind+ #:+dt-nvt-data+ #:+dt-request+
           #:+dt-sscp-lu-data+ #:+dt-print-eoj+ #:+rf-no-response+
           #:+rf-error-response+ #:+rf-always-response+ #:+rsf-no-response+
           #:+rsf-positive+ #:+rsf-negative+ #:+cmd-write+ #:+cmd-erase-write+
           #:+cmd-erase-write-alternate+ #:+cmd-read-buffer+ #:+cmd-read-modified+
           #:+cmd-erase-all-unprotected+ #:+order-sf+ #:+order-sfe+ #:+order-sba+
           #:+order-sa+ #:+order-ic+ #:+order-pt+ #:+order-ra+ #:+order-eua+
           #:+order-mf+ #:+order-ge+ #:+xa-3270+ #:+xa-highlight+ #:+xa-color+
           #:+xa-charset+ #:+xa-bgcolor+ #:+charset-default+ #:+charset-apltext+
           #:+charset-dbcs+ #:+color-default+ #:+color-blue+ #:+color-red+
           #:+color-pink+ #:+color-green+ #:+color-turquoise+ #:+color-yellow+
           #:+color-white+ #:+highlight-default+ #:+highlight-blink+
           #:+highlight-reverse+ #:+highlight-underscore+ #:+fa-protect+
           #:+fa-numeric+ #:+fa-intensity-normal+ #:+fa-intensity-high+
           #:+fa-intensity-invisible+ #:+fa-mdt+ #:+aid-none+ #:+aid-enter+
           #:+aid-clear+ #:+aid-pa1+ #:+aid-pa2+ #:+aid-pa3+ #:+aid-pf1+
           #:+aid-pf2+ #:+aid-pf3+ #:+aid-pf4+ #:+aid-pf5+ #:+aid-pf6+
           #:+aid-pf7+ #:+aid-pf8+ #:+aid-pf9+ #:+aid-pf10+ #:+aid-pf11+
           #:+aid-pf12+ #:+aid-pf13+ #:+aid-pf14+ #:+aid-pf15+ #:+aid-pf16+
           #:+aid-pf17+ #:+aid-pf18+ #:+aid-pf19+ #:+aid-pf20+ #:+aid-pf21+
           #:+aid-pf22+ #:+aid-pf23+ #:+aid-pf24+))

(in-package #:lithe/tn3270.lexicon)

;;; ============================================================
;;; Constants and Protocol Definitions
;;; ============================================================

;; Telnet commands
(defconstant +iac+  #xFF)       ; Interpret As Command
(defconstant +dont+ #xFE)
(defconstant +do+   #xFD)
(defconstant +wont+ #xFC)
(defconstant +will+ #xFB)
(defconstant +sb+   #xFA)       ; Subnegotiation Begin
(defconstant +se+   #xF0)       ; Subnegotiation End
(defconstant +eor+  #xEF)       ; End of Record

;; Telnet options
(defconstant +telopt-binary+  #x00)
(defconstant +telopt-eor+     #x19)  ; End of Record option
(defconstant +telopt-ttype+   #x18)  ; Terminal Type
(defconstant +telopt-tn3270e+ #x28)  ; TN3270E

;; Terminal type subnegotiation commands
(defconstant +ttype-is+ #x00)
(defconstant +ttype-send+ #x01)

;; TN3270E subnegotiation commands (RFC 2355)
(defconstant +tn3270e-associate+   #x00)
(defconstant +tn3270e-connect+     #x01)
(defconstant +tn3270e-device-type+ #x02)
(defconstant +tn3270e-functions+   #x03)
(defconstant +tn3270e-is+          #x04)
(defconstant +tn3270e-reason+      #x05)
(defconstant +tn3270e-reject+      #x06)
(defconstant +tn3270e-request+     #x07)
(defconstant +tn3270e-send+        #x08)

;; TN3270E reason codes (for REJECT)
(defconstant +reason-conn-partner+    #x00)
(defconstant +reason-device-in-use+   #x01)
(defconstant +reason-inv-associate+   #x02)
(defconstant +reason-inv-name+        #x03)
(defconstant +reason-inv-device-type+ #x04)
(defconstant +reason-type-name-error+ #x05)
(defconstant +reason-unknown-error+   #x06)
(defconstant +reason-unsupported-req+ #x07)

;; TN3270E function codes
(defconstant +fn-bind-image+      #x00)
(defconstant +fn-data-stream-ctl+ #x01)
(defconstant +fn-responses+       #x02)
(defconstant +fn-scs-ctl-codes+   #x03)
(defconstant +fn-sysreq+          #x04)

;; TN3270E data types (header byte 0)
(defconstant +dt-3270-data+    #x00)
(defconstant +dt-scs-data+     #x01)
(defconstant +dt-response+     #x02)
(defconstant +dt-bind-image+   #x03)
(defconstant +dt-unbind+       #x04)
(defconstant +dt-nvt-data+     #x05)
(defconstant +dt-request+      #x06)
(defconstant +dt-sscp-lu-data+ #x07)
(defconstant +dt-print-eoj+    #x08)

;; TN3270E request flags (header byte 1)
(defconstant +rf-no-response+     #x00)
(defconstant +rf-error-response+  #x01)
(defconstant +rf-always-response+ #x02)

;; TN3270E response flags (header byte 2)
(defconstant +rsf-no-response+ #x00)
(defconstant +rsf-positive+    #x00)
(defconstant +rsf-negative+    #x01)

;; 3270 Commands (outbound)
(defconstant +cmd-write+                 #xF1)
(defconstant +cmd-erase-write+           #xF5)
(defconstant +cmd-erase-write-alternate+ #x7E)
(defconstant +cmd-read-buffer+           #xF2)
(defconstant +cmd-read-modified+         #xF6)
(defconstant +cmd-erase-all-unprotected+ #x6F)

;; 3270 Orders
(defconstant +order-sf+  #x1D)   ; Start Field
(defconstant +order-sfe+ #x29)   ; Start Field Extended
(defconstant +order-sba+ #x11)   ; Set Buffer Address
(defconstant +order-sa+  #x28)   ; Set Attribute
(defconstant +order-ic+  #x13)   ; Insert Cursor
(defconstant +order-pt+  #x05)   ; Program Tab
(defconstant +order-ra+  #x3C)   ; Repeat to Address
(defconstant +order-eua+ #x12)   ; Erase Unprotected to Address
(defconstant +order-mf+  #x2C)   ; Modify Field
(defconstant +order-ge+  #x08)   ; Graphic Escape (for APL characters)

;; Extended Attribute Types
(defconstant +xa-3270+      #xC0) ; 3270 attribute
(defconstant +xa-highlight+ #x41) ; Highlighting
(defconstant +xa-color+     #x42) ; Foreground color
(defconstant +xa-charset+   #x43) ; Character set
(defconstant +xa-bgcolor+   #x45) ; Background color

;; Character sets
(defconstant +charset-default+ #x00)
(defconstant +charset-apltext+ #xF1)
(defconstant +charset-dbcs+    #xF8)

;; Colors (for SA order with color attribute)
(defconstant +color-default+   #x00)
(defconstant +color-blue+      #xF1)
(defconstant +color-red+       #xF2)
(defconstant +color-pink+      #xF3)
(defconstant +color-green+     #xF4)
(defconstant +color-turquoise+ #xF5)
(defconstant +color-yellow+    #xF6)
(defconstant +color-white+     #xF7)

;; Highlighting
(defconstant +highlight-default+    #x00)
(defconstant +highlight-blink+      #xF1)
(defconstant +highlight-reverse+    #xF2)
(defconstant +highlight-underscore+ #xF4)

;; Field Attributes (for SF order)
(defconstant +fa-protect+             #x20) ; Protected field
(defconstant +fa-numeric+             #x10) ; Numeric only
(defconstant +fa-intensity-normal+    #x00)
(defconstant +fa-intensity-high+      #x08)
(defconstant +fa-intensity-invisible+ #x0C)
(defconstant +fa-mdt+                 #x01) ; Modified Data Tag

;; AID (Attention Identifier) bytes - what the terminal sends
(defconstant +aid-none+   #x60)
(defconstant +aid-enter+  #x7D)
(defconstant +aid-clear+  #x6D)
(defconstant +aid-pa1+    #x6C)
(defconstant +aid-pa2+    #x6E)
(defconstant +aid-pa3+    #x6B)
(defconstant +aid-pf1+    #xF1)
(defconstant +aid-pf2+    #xF2)
(defconstant +aid-pf3+    #xF3)
(defconstant +aid-pf4+    #xF4)
(defconstant +aid-pf5+    #xF5)
(defconstant +aid-pf6+    #xF6)
(defconstant +aid-pf7+    #xF7)
(defconstant +aid-pf8+    #xF8)
(defconstant +aid-pf9+    #xF9)
(defconstant +aid-pf10+   #x7A)
(defconstant +aid-pf11+   #x7B)
(defconstant +aid-pf12+   #x7C)
(defconstant +aid-pf13+   #xC1)
(defconstant +aid-pf14+   #xC2)
(defconstant +aid-pf15+   #xC3)
(defconstant +aid-pf16+   #xC4)
(defconstant +aid-pf17+   #xC5)
(defconstant +aid-pf18+   #xC6)
(defconstant +aid-pf19+   #xC7)
(defconstant +aid-pf20+   #xC8)
(defconstant +aid-pf21+   #xC9)
(defconstant +aid-pf22+   #x4A)
(defconstant +aid-pf23+   #x4B)
(defconstant +aid-pf24+   #x4C)
