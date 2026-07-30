; 10  GN_MakeAdjoinNote_Fixed.lsp — defines ADJOIN_NOTE block cleanly with 7 stacked MTEXT attributes
(vl-load-com)

(defun GN-MakeLayer (nm col /)
  (if (not (tblsearch "LAYER" nm))
    (entmakex (list (cons 0 "LAYER") (cons 2 nm) (cons 62 col) (cons 70 0))))
  nm)
; 20
(defun GN-MTextAttdefList (owner pt tag prompt hgt width /)
  (list
    (cons 0   "ATTDEF")                    ; attribute definition
    (cons 330 owner)                       ; **owned by block**
    (cons 100 "AcDbEntity")
    (cons 8   "Adjoiners")                 ; layer
; 30
    (cons 100 "AcDbText")
    (cons 10  pt)                          ; insertion point
    (cons 40  hgt)                         ; text height
    (cons 1   "")                          ; default value
    (cons 7   "Standard")                  ; text style (change to your style if needed)
    (cons 72  1)                           ; H align: 0=Left 1=Center 2=Right
; 40
    (cons 73  0)
    (cons 11  pt)                          ; alignment point (same as ins pt)
    (cons 100 "AcDbAttributeDefinition")
    (cons 2   tag)                         ; TAG
    (cons 3   prompt)                      ; Prompt
; 50
    (cons 70  0)                           ; flags: 0=normal
    (cons 74  2)                           ; V align: 0=Base 1=Bottom 2=Middle 3=Top
    (cons 280 1)                           ; **MTEXT attribute ON**
    (cons 41  width)                       ; **wrap width**
  ))
; 60
(defun C:GN_MAKE_ADJOIN_NOTE_FIXED ( / base h w dy blk bname pfx lot sub own pin dee pla
                                       att1 att2 att3 att4 att5 att6 att7 )
  (GN-MakeLayer "Adjoiners" 130)
  (setq bname "ADJOIN_NOTE")

  (if (tblsearch "BLOCK" bname)
; 70
    (progn
      (prompt "\nBlock ADJOIN_NOTE already exists. Purge it first (-PURGE > Blocks > ADJOIN_NOTE) or use a new drawing.")
      (princ)
    )
    (progn
      (setq h (getreal "\nText height (e.g., 0.10): "))
; 80
      (if (not h) (setq h 0.10))
      (setq w (getreal "\nMTEXT wrap width (e.g., 1.20): "))
      (if (not w) (setq w 1.20))

      (setq dy (* h 1.20))                 ; vertical spacing
      (setq base (list 0.0 0.0 0.0))       ; block base at 0,0
; 90
      ;; create BLOCK header
      (setq blk (entmakex
        (list (cons 0 "BLOCK")
              (cons 2 bname)
              (cons 70 0)
              (cons 10 base)
              (cons 8 "0"))))
; 100
      ;; build 7 stacked attributes (top to bottom)
      (setq pfx (list 0.0 (* 3 dy) 0.0))   ; ADJ_PREFIX (top)
      (setq lot (list 0.0 (* 2 dy) 0.0))   ; ADJ_LOT
      (setq sub (list 0.0 (* 1 dy) 0.0))   ; ADJ_SUBDIV
      (setq own (list 0.0 0.0      0.0))   ; ADJ_OWNER
      (setq pin (list 0.0 (* -1 dy) 0.0))  ; ADJ_PIN
; 110
      (setq dee (list 0.0 (* -2 dy) 0.0))  ; ADJ_DEED
      (setq pla (list 0.0 (* -3 dy) 0.0))  ; ADJ_PLAT

      (setq att1 (entmakex (GN-MTextAttdefList blk pfx "ADJ_PREFIX" "Prefix (e.g., N/F)"              h w)))
      (setq att2 (entmakex (GN-MTextAttdefList blk lot "ADJ_LOT"    "LOT #"                           h w)))
      (setq att3 (entmakex (GN-MTextAttdefList blk sub "ADJ_SUBDIV" "Subdivision Name"                h w)))
; 120
      (setq att4 (entmakex (GN-MTextAttdefList blk own "ADJ_OWNER"  "Owner Name"                      h w)))
      (setq att5 (entmakex (GN-MTextAttdefList blk pin "ADJ_PIN"    "PIN: ###########"                h w)))
      (setq att6 (entmakex (GN-MTextAttdefList blk dee "ADJ_DEED"   "DB: ____  PG: ____"              h w)))
      (setq att7 (entmakex (GN-MTextAttdefList blk pla "ADJ_PLAT"   "PB: ____  PC: ____"              h w)))

      ;; close block
; 130
      (entmakex (list (cons 0 "ENDBLK") (cons 8 "0") (cons 330 blk)))

      (prompt "\nBlock ADJOIN_NOTE created with attributes:")
      (prompt "\n ADJ_PREFIX, ADJ_LOT, ADJ_SUBDIV, ADJ_OWNER, ADJ_PIN, ADJ_DEED, ADJ_PLAT")
      (prompt "\nInsert once to preview; then save into your template.")
    )
; 140
  )
  (princ)
)
