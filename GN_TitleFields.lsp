(vl-load-com)

;;; ----------------------- CONFIG (edit if you want) -----------------------
(setq *GN-FIRM-NAME*            "GeoNexa LLC")
(setq *GN-FIRM-NUMBER*          "NC Firm P3099 / SC Firm 7609")
(setq *GN-SURVEYOR*             "Licensed Professional Land Surveyor")
(setq *GN-LICENSE-NUMBER-PHONE* "Lic. # SC43369 NC L-5626  •  (864) 616-6163")
;; Keys we will create as DWG Custom Properties (UPPERCASE)
(setq *GN-PROP-KEYS*
  '("CLIENT_NAME" "PROJECT_ADDRESS" "CITY_STATE_ZIP" "COUNTY"
    "PARCEL_PIN" "ZONING"
    "DEED_BOOK" "DEED_PAGE" "PLAT_BOOK" "PLAT_PAGE"
    "FIELD_DATE" "SCALE" "DRAWNBY" "CHECKER" "SHEET_ID"
    "FIRM_NAME" "FIRM_NUMBER" "SURVEYOR" "LICENSE_NUMBER_PHONE"))

;;; ----------------------- DWG Custom Properties API -----------------------
(defun GN:SummaryInfo ( / app doc)
  (setq app (vlax-get-acad-object))
  (setq doc (vla-get-ActiveDocument app))
  (vla-get-SummaryInfo doc))

(defun GN:RemoveAllCustomProps ( / si n i nm val)
  (setq si (GN:SummaryInfo))
  (setq n  (vla-get-NumCustomInfo si))
  ;; remove from last to first so indices stay valid
  (repeat n
    (setq i (1- n))
    (vla-GetCustomByIndex si i 'nm 'val)
    (vla-RemoveCustomByKey si nm)
    (setq n (1- n)))
  (princ))

(defun GN:SetProp (k v / si)
  (setq si (GN:SummaryInfo))
  (if (and k (not (eq k "")))
    (progn
      (setq v (if v (vl-princ-to-string v) ""))
      (if (vl-catch-all-error-p
            (vl-catch-all-apply 'vla-SetCustomByKey (list si k v)))
        (if (vl-catch-all-error-p
              (vl-catch-all-apply 'vla-AddCustomInfo (list si k v)))
          (progn
            (if (not (vl-catch-all-error-p
                      (vl-catch-all-apply 'vla-RemoveCustomByKey (list si k))))
              (vla-AddCustomInfo si k v))))))
  (princ))

;;; ----------------------- Utility: paper/model target ----------------------
(defun GN:TargetSpace ( / doc)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (if (= (getvar 'TILEMODE) 0)
    (vla-get-PaperSpace doc)
    (vla-get-ModelSpace doc)))

;;; ----------------------- Make FIELD strings --------------------------------
(defun GN:FieldForProp (key)
  (strcat "%<\\AcVar CustomProp." key ">%"))

;;; ----------------------- Build ATTDEF or MTEXT ----------------------------
(defun GN:MakeAttdef (owner pt tag prompt hgt / )
  (entmakex
    (list
      (cons 0   "ATTDEF")
      (cons 100 "AcDbEntity")
      (cons 8   (getvar 'clayer))
      (cons 100 "AcDbText")
      (cons 10  pt)
      (cons 40  hgt)
      (cons 1   (GN:FieldForProp tag))  ;; default = FIELD text
      (cons 7   (getvar 'textstyle))
      (cons 72  0)                      ;; left justification
      (cons 11  pt)
      (cons 100 "AcDbAttributeDefinition")
      (cons 2   tag)                    ;; TAG
      (cons 3   prompt)                 ;; prompt
      (cons 70  0)                      ;; flags
    )))

(defun GN:MakeMText (space pt hgt key / obj)
  (setq obj (vla-AddMText space (vlax-3d-point pt) 0.0 (GN:FieldForProp key)))
  (vla-put-Height obj hgt)
  obj)

;;; ----------------------- COMMAND 1: reset properties ----------------------
(defun C:GN-PROPS-RESET ( / blanks)
  (prompt "\nGN: Removing ALL existing DWG Custom Properties...")
  (GN:RemoveAllCustomProps)

  ;; Start with all keys blank
  (foreach k *GN-PROP-KEYS* (GN:SetProp k ""))

  ;; Fill firm/surveyor constants
  (GN:SetProp "FIRM_NAME"            *GN-FIRM-NAME*)
  (GN:SetProp "FIRM_NUMBER"          *GN-FIRM-NUMBER*)
  (GN:SetProp "SURVEYOR"             *GN-SURVEYOR*)
  (GN:SetProp "LICENSE_NUMBER_PHONE" *GN-LICENSE-NUMBER-PHONE*)

  (prompt "\nGN: Custom properties reset. Use DWGPROPS > Custom to verify.")
  (princ))

;;; ---- COMMAND 2: create a block with ATTDEFs that read Custom Properties ---
(defun C:GN-MAKE-TITLE-FIELD-BANK ( / space bname blk h sp base y tags)
  (setq space (GN:TargetSpace))
  (setq bname "GN_TITLE_FIELD_BANK")
  (setq h  (cond ((getreal "\nText height (paper inches), e.g., 0.10: ")) (t 0.10)))
  (setq sp (cond ((getreal "\nVertical spacing (inches), e.g., 0.12: ")) (t 0.12)))
  (setq base (getpoint "\nInsertion point for the field bank: "))
  (if (not base) (setq base (getvar 'viewctr)))

  ;; Create/Redefine the block definition
  (if (tblsearch "BLOCK" bname)
    (progn (command "_.-purge" "_b" bname "_n") (princ)))
  (setq blk (entmakex (list (cons 0 "BLOCK") (cons 2 bname) (cons 70 0) (cons 10 '(0 0 0)))))

  ;; Order you like to see stacked (top to bottom)
  (setq tags
    '("CLIENT_NAME" "PROJECT_ADDRESS" "CITY_STATE_ZIP" "COUNTY"
      "PARCEL_PIN" "ZONING"
      "DEED_BOOK" "DEED_PAGE" "PLAT_BOOK" "PLAT_PAGE"
      "FIELD_DATE" "SCALE" "DRAWNBY" "CHECKER" "SHEET_ID"
      "FIRM_NAME" "FIRM_NUMBER" "SURVEYOR" "LICENSE_NUMBER_PHONE"))

  (setq y 0.0)
  (foreach tg tags
    (GN:MakeAttdef blk (list 0.0 (- y) 0.0) tg tg h)
    (setq y (+ y sp))
  )
  (entmakex (list (cons 0 "ENDBLK") (cons 8 "0")))

  ;; Insert one copy so you can move pieces into your title block
  (command "_.-INSERT" bname base 1 1 0)
  (prompt (strcat
    "\nGN: Block " bname " created and inserted." 
    "\n    Each ATTDEF’s default is a FIELD to a DWG custom property."
    "\n    Move/Copy the ones you need into your title block, or BEDIT and paste."))
  (princ))

;;; ---- COMMAND 3: (optional) MTEXT versions instead of attributes -----------
(defun C:GN-MAKE-TITLE-FIELD-MTEXT ( / space h sp base y)
  (setq space (GN:TargetSpace))
  (setq h  (cond ((getreal "\nText height (paper inches), e.g., 0.10: ")) (t 0.10)))
  (setq sp (cond ((getreal "\nVertical spacing (inches), e.g., 0.12: ")) (t 0.12)))
  (setq base (getpoint "\nBase point for stacked MTEXT fields: "))
  (if (not base) (setq base (getvar 'viewctr)))

  (setq y 0.0)
  (foreach k *GN-PROP-KEYS*
    (GN:MakeMText space (list (car base) (- (cadr base) y) 0.0) h k)
    (setq y (+ y sp))
  )
  (prompt "\nGN: MTEXT fields created; move them where you want in your title area.")
  (princ))
