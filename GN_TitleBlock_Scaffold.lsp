(vl-load-com)

;; ------------------------------
;; Config
;; ------------------------------
(setq *gn-txt-height* 0.10)   ;; text/attribute height
(setq *gn-step*       5.0)    ;; vertical spacing
(setq *gn-static-x*   60.0)   ;; X for static MTEXT column
(setq *gn-layer*      "0")    ;; target layer
(setq *gn-style*      (getvar "TEXTSTYLE"))

;; ------------------------------
;; Custom Property Keys (dynamic)
;; ------------------------------
(defun gn:prop-keys ()
  '(
    ("CurrentOwner"      . "Current owner name")
    ("OrderedBy"         . "Who ordered the survey")
    ("SurveyAddr1"       . "Survey address line 1")
    ("SurveyAddr2"       . "Survey address line 2 (City, ST ZIP)")
    ("SubdivisionLot"    . "Subdivision / Lot #")
    ("Township"          . "Township")
    ("InCityLimits"      . "In city limits? (Yes/No)")
    ("SurveyTitle"       . "Survey title")
    ("SurveyType"        . "Survey type")
    ("Zoning"            . "Zoning")
    ("FemaMapNumber"     . "FEMA map number")
    ("FemaEffectiveDate" . "FEMA effective date (YYYY-MM-DD)")
    ("NGSMonumentName"   . "NGS monument name")
    ("NGSCombinedScale"  . "NGS combined scale")
    ("SetbacksFSR"       . "Setbacks F/S/R (e.g. F=25' S=10' R=20')")
    ("DeedBook"          . "Deed book")
    ("DeedPage"          . "Deed page")
    ("PlatBook"          . "Plat book")
    ("PlatPage"          . "Plat page")
    ("AcresLots"         . "Acres / Lots (e.g. 1.24 ac / 3 lots)")
   )
)

;; ------------------------------
;; Static Surveyor/Firm info (MTEXT)
;; ------------------------------
(defun gn:static-lines ()
  '(
    "SURVEYOR INFORMATION"
    "Surveyor: Christopher J. Bedford"
    "Licenses #: SC 43369  •  NC L-5626"
    "Address: 18 Sunriff Ct"
    "Greer, SC 29651"
    "Phone: (864) 616-6163"
    "Email: CHRISTOPHER.BEDFORD@GEONEXALLC.COM"
    ""
    "FIRM INFORMATION"
    "Name: GeoNexa, LLC, PLLC"
    "Firm #: SC 7609  •  NC P-3099"
    "Address: 18 Sunriff Ct"
    "Greer, SC 29651"
    "Phone: (864) 616-6163"
  )
)

;; ------------------------------
;; DWG Custom Properties helpers (robust SummaryInfo access)
;; ------------------------------
(defun gn:_doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun gn:_sum ( / doc)
  (setq doc (gn:_doc))
  (cond
    ((and (fboundp 'vla-get-SummaryInfo)
          (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-get-SummaryInfo (list doc)))))
     (vla-get-SummaryInfo doc))
    ((and (fboundp 'vla-GetSummaryInfo)
          (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-GetSummaryInfo (list doc)))))
     (vla-GetSummaryInfo doc))
    (T
      (princ
        "\nNOTE: SummaryInfo (DWG Custom Properties) not available in this session/version. Property ops will be skipped.")
      nil)
  )
)

(defun gn:get-prop (key / si v)
  (if (setq si (gn:_sum))
    (progn
      (setq v "")
      (vl-catch-all-apply '(lambda () (vla-GetCustomByKey si key 'v)))
      (if (null v) "" v))
    ""))

(defun gn:put-prop (key val / si)
  (if (setq si (gn:_sum))
    (progn
      (if (vl-catch-all-error-p
            (vl-catch-all-apply
              '(lambda () (vla-SetCustomByKey si key (if val val "")))))
        (vl-catch-all-apply
          '(lambda () (vla-AddCustomInfo si key (if val val "")))))
      val)
    val))

(defun c:GNENSUREPROPS ( / p)
  (if (gn:_sum)
    (progn
      (foreach p (gn:prop-keys)
        (if (= (gn:get-prop (car p)) "")
          (progn (gn:put-prop (car p) "") (princ (strcat "\nAdded key: " (car p))))
          (princ (strcat "\nExists: " (car p)))))
      (princ "\nDWG Custom Properties ensured."))
    (princ "\nSkipped creating DWG Custom Properties (SummaryInfo not available)."))
  (princ)
)

;; ------------------------------
;; Geometry creators (ATTDEF + MTEXT)
;; ------------------------------
(defun gn:ms () (vla-get-ModelSpace (gn:_doc)))

(defun gn:add-mtext (pt w txt / obj)
  (setq obj (vla-AddMText (gn:ms) (vlax-3d-point pt) (float w) txt))
  (vla-put-Layer obj *gn-layer*)
  (vla-put-Height obj *gn-txt-height*)
  (vla-put-AttachmentPoint obj acAttachmentPointTopLeft)
  (vla-put-StyleName obj *gn-style*)
  obj
)

(defun gn:add-attdef (pt tag prompt def / ed)
  (entmakex
    (list
      (cons 0  "ATTDEF")
      (cons 8  *gn-layer*)
      (cons 10 (list (car pt) (cadr pt) 0.0))
      (cons 40 *gn-txt-height*)
      (cons 1  (if def def ""))          ;; default value (will get real data on refresh)
      (cons 3  (if prompt prompt tag))    ;; prompt
      (cons 2  tag)                       ;; TAG = Custom Property key
      (cons 70 0)                         ;; flags: normal
      (cons 72 0)                         ;; left-justified
      (cons 73 0)                         ;; field length
      (cons 7  *gn-style*)                ;; text style
      (cons 41 1.0)                       ;; width factor
      (cons 50 0.0)                       ;; rotation
      (cons 71 0)                         ;; text gen flags
      (cons 11 (list (car pt) (cadr pt) 0.0))
    )
  )
)

;; ------------------------------
;; Main: build the stack + static text
;; ------------------------------
(defun c:GN-MAKE-TB-ATTRS ( / y p key label def)
  (princ "\nCreating title-block attributes at (0, 0), step 5…")
  (c:GNENSUREPROPS)
  (setq y 0.0)

  ;; Dynamic attribute column
  (foreach p (gn:prop-keys)
    (setq key   (car p))
    (setq label (cdr p))
    (setq def   (gn:get-prop key)) ;; use prop value if it exists
    (gn:add-attdef (list 0.0 y 0.0) key label def)
    (setq y (+ y *gn-step*))
  )

  ;; Static firm/surveyor info as MTEXT at X = *gn-static-x*
  (princ "\nPlacing static firm/surveyor MTEXT at X=60…")
  (setq y 0.0)
  (foreach txt (gn:static-lines)
    (gn:add-mtext (list *gn-static-x* y 0.0) 200.0 txt)
    (setq y (+ y *gn-step*))
  )

  (princ "\nDone. Window these and make your Title Block block.")
  (princ)
)

;; ------------------------------
;; Optional: refresh block attributes from DWG Custom Properties
;; ------------------------------
(defun gn:prop-map () (mapcar 'car (gn:prop-keys)))

(defun gn:sync-atts-in-obj (vlaObj / att coll tag val)
  (if (and vlaObj (= (vla-get-ObjectName vlaObj) "AcDbBlockReference"))
    (progn
      (setq coll (vlax-invoke vlaObj 'GetAttributes))
      (if coll
        (foreach att (vlax-safearray->list (vlax-variant-value coll))
          (setq tag (strcase (vla-get-TagString att)))
          (if (member tag (mapcar 'strcase (gn:prop-map)))
            (progn
              (setq val (gn:get-prop tag))
              (vla-put-TextString att (if val val ""))
            )
          )
        )
      )
    )
  )
)

(defun c:GN-ATTR-REFRESH ( / ss i en vla)
  (if (null (gn:_sum))
    (progn (princ "\nNo SummaryInfo in this session; cannot read DWG Custom Properties.") (princ))
    (progn
      (princ "\nSelect title blocks to update (or press Enter for ALL): ")
      (setq ss (ssget "_:L" '((0 . "INSERT"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq en  (ssname ss i))
            (setq vla (vlax-ename->vla-object en))
            (gn:sync-atts-in-obj vla)
            (setq i (1+ i))
          )
        )
        (vlax-for obj (gn:ms) (gn:sync-atts-in-obj obj))
      )
      (command "_.REGEN")
      (princ "\nAttributes synced from DWG Custom Properties.")
    )
  )
  (princ)
)
