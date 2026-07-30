; 10  GN_MakeAdjoinNote_MS.lsp — Create + insert ADJOIN_NOTE in Model Space (sizes in INCHES)
(vl-load-com)

(defun GN:in->ft (x) (/ x 12.0)) ; inches → feet (your drawings are in feet)
(setq *GN:blkname* "ADJOIN_NOTE")

; 20  -- Make layer if missing
(defun GN:MakeLayer (nm col /)
  (if (not (tblsearch "LAYER" nm))
    (entmakex (list (cons 0 "LAYER") (cons 2 nm) (cons 62 col) (cons 70 0))))
  nm)

; 30  -- Build ATTDEF list (MTEXT attribute), owned by BLOCK
(defun GN:AttdefList (owner pt tag prompt hgt width /)
  (list
    (cons 0   "ATTDEF")             ; attribute definition
    (cons 330 owner)                ; owned by the BLOCK record
; 40
    (cons 100 "AcDbEntity")
    (cons 8   "Adjoiners")          ; layer
    (cons 100 "AcDbText")
    (cons 10  pt)                   ; insert point
    (cons 40  hgt)                  ; text height
    (cons 1   "")                   ; default value
; 50
    (cons 7   "Standard")           ; text style (change if needed)
    (cons 72  1)                    ; H align: 0=Left 1=Center 2=Right
    (cons 11  pt)                   ; alignment point (same as 10)
    (cons 100 "AcDbAttributeDefinition")
    (cons 2   tag)                  ; TAG
; 60
    (cons 3   prompt)               ; Prompt
    (cons 70  0)                    ; flags (0=normal)
    (cons 74  2)                    ; V align: 0=Base 1=Bottom 2=Middle 3=Top
    (cons 280 1)                    ; **MTEXT attribute ON**
    (cons 41  width)                ; **wrap width**
  ))

; 70  -- Create or redefine the block definition
(defun GN:MakeBlock (bname h_in dy_in w_in / h dy w base blk pfx lot sub own pin dee pla)
  (GN:MakeLayer "Adjoiners" 130)
  (setq h  (GN:in->ft h_in))        ; convert all inch inputs to feet
  (setq dy (GN:in->ft dy_in))
; 80
  (setq w  (GN:in->ft w_in))
  (setq base '(0.0 0.0 0.0))

  ;; If block exists AND is referenced, we’ll just redefine by creating a fresh def (allowed).
  ;; Build a new BLOCK header:
  (setq blk (entmakex
; 90
    (list (cons 0 "BLOCK")
          (cons 2 bname)
          (cons 70 0)
          (cons 10 base)
          (cons 8 "0"))))

  ;; 7 stacked lines (top→bottom): PREFIX, LOT, SUBDIV, OWNER, PIN, DEED, PLAT
;100
  (setq pfx (list 0.0 (* 3 dy) 0.0))
  (setq lot (list 0.0 (* 2 dy) 0.0))
  (setq sub (list 0.0 (* 1 dy) 0.0))
  (setq own (list 0.0 0.0       0.0))
  (setq pin (list 0.0 (* -1 dy) 0.0))
;110
  (setq dee (list 0.0 (* -2 dy) 0.0))
  (setq pla (list 0.0 (* -3 dy) 0.0))

  (entmakex (GN:AttdefList blk pfx "ADJ_PREFIX" "Prefix (e.g., N/F)"            h w))
  (entmakex (GN:AttdefList blk lot "ADJ_LOT"    "LOT #"                         h w))
;120
  (entmakex (GN:AttdefList blk sub "ADJ_SUBDIV" "Subdivision Name"              h w))
  (entmakex (GN:AttdefList blk own "ADJ_OWNER"  "Owner Name"                    h w))
  (entmakex (GN:AttdefList blk pin "ADJ_PIN"    "PIN: ###########"              h w))
  (entmakex (GN:AttdefList blk dee "ADJ_DEED"   "DB: ____  PG: ____"            h w))
  (entmakex (GN:AttdefList blk pla "ADJ_PLAT"   "PB: ____  PC: ____"            h w))
;130
  (entmakex (list (cons 0 "ENDBLK") (cons 8 "0") (cons 330 blk)))
  T)

; 140 -- Insert one instance in Model Space at picked point, rotation 0, scale 1
(defun GN:InsertOne (bname / ms ins)
  (setq ms (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))
  (prompt (strcat "\nPick insert point in MODEL SPACE for " bname ": "))
;150
  (setq ins (getpoint))
  (if ins
    (command "_.-INSERT" bname ins 1 1 0)
    (prompt "\n(No point picked; skipped insert.)")
  )
  (princ))

;160 -- Public command: build + insert (inputs in INCHES)
(defun C:GN_MAKE_ADJOIN_NOTE_MS ( / cmde bname h_in dy_in w_in ok)
  (setq bname *GN:blkname*)
  (setq cmde (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)
;170
  ;; If exists, allow redefine by purging first when no refs; else we still build a new def (AutoCAD will keep latest).
  (if (tblsearch "BLOCK" bname)
    (prompt "\nNote: Block exists; this will redefine the block header with current settings."))

  ;; Ask for INCH inputs
  (setq h_in  (getreal "\nText height (INCHES, e.g., 0.08): "))
;180
  (if (not h_in) (setq h_in 0.08))
  (setq dy_in (getreal "\nVertical spacing (INCHES, e.g., 0.09): "))
  (if (not dy_in) (setq dy_in 0.09))
  (setq w_in  (getreal "\nWrap width (INCHES, e.g., 2.00): "))
  (if (not w_in) (setq w_in 2.00))
;190
  (setq ok (GN:MakeBlock bname h_in dy_in w_in))
  (if ok
    (progn
      (prompt (strcat "\nBlock " bname " created/redefined."))
      (GN:InsertOne bname)
      (prompt "\nTip: Save this drawing/template so the definition travels to all new DWGs.")
;200
    )
    (prompt "\nBlock creation failed."))
  (setvar 'CMDECHO cmde)
  (princ)
)
