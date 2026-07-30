;; ------------------------------------------------------------
;; ADJOINLABELALL.LSP  -  One centered MTEXT label per CSV row
;; Prompts for CSV, then prompts for insertion point per row.
;; Line rules:
;; 1) N/F
;; 2) OWNER
;; 2) PIN
;; 3) DEED: DeedBk / DeedPg
;; 4) PLAT: PlatBk / PlatPg
;; 5) SUB LOT <SubLot>   (or SUB only / LOT only if missing parts)
;; 6) ZONING (or ZONEING)
;; Skips missing lines (no empty lines).
;; Layer: V-PROP-IDEN
;; Style: NOTES RS
;; ------------------------------------------------------------
(vl-load-com)

(setq *GN_ADJOIN_LAYER* "V-PROP-IDEN")
(setq *GN_ADJOIN_STYLE* "NOTES RS")

(if (not (boundp 'acAllViewports)) (setq acAllViewports 2))

(defun gn:trim (s) (if s (vl-string-trim " \t\r\n" s) ""))

(defun gn:defaultTextHeight (/ h)
  (setq h (getvar "TEXTSIZE"))
  (if (or (null h) (<= h 1e-8)) 0.1 h)
)

(defun gn:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun gn:ensureLayerOn (lname / d lays lay)
  (setq d (gn:doc))
  (setq lays (vla-get-Layers d))
  (if (not (tblsearch "LAYER" lname))
    (vla-add lays lname)
  )
  (setq lay (vla-item lays lname))
  (vla-put-LayerOn lay :vlax-true)
  (vla-put-Freeze  lay :vlax-false)
  (vla-put-Lock    lay :vlax-false)
  lname
)

;; CSV parser (handles quotes and doubled quotes)
(defun gn:csvParseLine (s / i ch inq field out nextch)
  (setq i 1 inq nil field "" out '())
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (cond
      ((= ch "\"")
       (if inq
         (progn
           (setq nextch (if (< i (strlen s)) (substr s (+ i 1) 1) ""))
           (if (= nextch "\"")
             (progn (setq field (strcat field "\"")) (setq i (1+ i)))
             (setq inq nil)
           )
         )
         (setq inq T)
       )
      )
      ((and (not inq) (= ch ","))
       (setq out (cons field out))
       (setq field "")
      )
      (T (setq field (strcat field ch)))
    )
    (setq i (1+ i))
  )
  (reverse (cons field out))
)

(defun gn:readCSV (path / fh line rows)
  (setq rows '())
  (setq fh (open path "r"))
  (if (not fh)
    nil
    (progn
      (while (setq line (read-line fh))
        (if (> (strlen (gn:trim line)) 0)
          (setq rows (cons (gn:csvParseLine line) rows))
        )
      )
      (close fh)
      (reverse rows)
    )
  )
)

(defun gn:indexOf (headers target / i res)
  (setq i 0 res nil)
  (while (< i (length headers))
    (if (= (strcase (gn:trim (nth i headers))) (strcase target))
      (progn (setq res i) (setq i (length headers)))
      (setq i (1+ i))
    )
  )
  res
)

(defun gn:indexOfAfter (headers target start / i res)
  (setq i (1+ start) res nil)
  (while (< i (length headers))
    (if (= (strcase (gn:trim (nth i headers))) (strcase target))
      (progn (setq res i) (setq i (length headers)))
      (setq i (1+ i))
    )
  )
  res
)

(defun gn:indexOfAny (headers names / idx)
  (setq idx nil)
  (while (and names (null idx))
    (setq idx (gn:indexOf headers (car names)))
    (setq names (cdr names))
  )
  idx
)

(defun gn:indexOfAfterAny (headers names start / idx)
  (setq idx nil)
  (while (and names (null idx))
    (setq idx (gn:indexOfAfter headers (car names) start))
    (setq names (cdr names))
  )
  idx
)

(defun gn:field (row idx)
  (if (and row (numberp idx) (>= idx 0) (< idx (length row)))
    (gn:trim (nth idx row))
    ""
  )
)

(defun gn:joinLines (lines / out s)
  (setq out "")
  (foreach s lines
    (if (/= (gn:trim s) "")
      (if (= out "")
        (setq out s)
        (setq out (strcat out "\\P" s))
      )
    )
  )
  out
)

(defun gn:formatBkPg (prefix bk pg)
  (cond
    ((and (/= bk "") (/= pg "")) (strcat prefix ": " bk " / " pg))
    ((/= bk "")                 (strcat prefix ": " bk))
    ((/= pg "")                 (strcat prefix ": " pg))
    (T "")
  )
)

(defun gn:buildLabelForRow (r idxOWNER idxPIN idxDeedBk idxDeedPg idxPlatBk idxPlatPg idxSub idxSubLot idxZone / lines owner pin deedbk deedpg platbk platpg sub lot zone l3 l4 l5)
  (setq lines  (list "N/F"))
  (setq owner  (gn:field r idxOWNER))
  (setq pin    (gn:field r idxPIN))
  (setq deedbk (gn:field r idxDeedBk))
  (setq deedpg (gn:field r idxDeedPg))
  (setq platbk (gn:field r idxPlatBk))
  (setq platpg (gn:field r idxPlatPg))
  (setq sub    (gn:field r idxSub))
  (setq lot    (gn:field r idxSubLot))
  (setq zone   (gn:field r idxZone))

  ;; Line 2: OWNER: <value>
  (if (/= owner "") (setq lines (append lines (list (strcat "OWNER: " owner)))))

  ;; Line 2: PIN: <value>
  (if (/= pin "") (setq lines (append lines (list (strcat "PIN: " pin)))))

  ;; Line 3: Deed book/page
  (setq l3 (gn:formatBkPg "DEED" deedbk deedpg))
  (if (/= l3 "") (setq lines (append lines (list l3))))

  ;; Line 4: Plat book/page
  (setq l4 (gn:formatBkPg "PLAT" platbk platpg))
  (if (/= l4 "") (setq lines (append lines (list l4))))

  ;; Line 5: Subdivision + LOT number
  (cond
    ((and (/= sub "") (/= lot "")) (setq l5 (strcat sub " LOT " lot)))
    ((/= sub "")                   (setq l5 sub))
    ((/= lot "")                   (setq l5 (strcat "LOT " lot)))
    (T                             (setq l5 ""))
  )
  (if (/= l5 "") (setq lines (append lines (list l5))))

  ;; Line 6: ZONING: <value>
  (if (/= zone "") (setq lines (append lines (list (strcat "ZONING: " zone)))))

  (gn:joinLines lines)
)

(defun gn:makeMTextEntity (ipt height layer style contents / ipw e)
  (setq ipw (trans ipt 1 0)) ;; UCS -> WCS
  (setq e
    (entmakex
      (list
        '(0 . "MTEXT")
        '(100 . "AcDbEntity")
        (cons 8 layer)
        '(100 . "AcDbMText")
        (cons 10 ipw)
        (cons 40 height)
        (cons 41 0.0)
        (cons 71 2)          ; Top Center (centered text)
        (cons 7 style)
        (cons 1 contents)
        (cons 50 0.0)
        (cons 210 (list 0.0 0.0 1.0))
      )
    )
  )
  e
)

(defun c:ADJOINLABELALL ( / csvPath rows headers data
                           idxOWNER idxPIN idxDeedBk idxDeedPg idxPlatBk idxPlatPg idxSub idxSubLot idxZone pgNameList
                           layer style ht total i r remaining ipt labelStr ent made)

  (setq layer *GN_ADJOIN_LAYER*)
  (setq style *GN_ADJOIN_STYLE*)

  ;; Pick CSV
  (setq csvPath (getfiled "Select Adjoiners CSV" "" "csv" 0))

  (cond
    ((or (null csvPath) (= csvPath ""))
     (princ "\nNo file selected."))

    ((not (findfile csvPath))
     (alert (strcat "CSV not found:\n" csvPath)))

    ((not (tblsearch "STYLE" style))
     (alert (strcat "Text style not found in this drawing: \"" style "\"\nImport it, then rerun ADJOINLABELALL.")))

    (T
     (setq rows (gn:readCSV csvPath))
     (if (or (null rows) (< (length rows) 2))
       (alert "CSV is empty or unreadable.")
       (progn
         (setq headers (car rows))
         (setq data    (cdr rows))

         ;; Headers expected (case-insensitive):
         ;; OWNER, PIN, Deed Bk, Pg, Plat Bk, Pg, SUB, SUB LOT, ZONEING
         (setq idxOWNER  (gn:indexOfAny headers (list "OWNER")))
         (setq idxPIN    (gn:indexOfAny headers (list "PIN")))
         (setq idxDeedBk (gn:indexOfAny headers (list "Deed Bk" "DEED BK" "DEED BOOK")))
         (setq idxPlatBk (gn:indexOfAny headers (list "Plat Bk" "PLAT BK" "PLAT BOOK")))
         (setq idxSub    (gn:indexOfAny headers (list "SUB" "SUBDIVISION")))
         (setq idxSubLot (gn:indexOfAny headers (list "SUB LOT" "LOT" "SUBLOT")))
         (setq idxZone   (gn:indexOfAny headers (list "ZONEING" "ZONING")))

         ;; Find Pg columns AFTER Deed Bk and AFTER Plat Bk
         (setq pgNameList (list "Pg" "PG"))
         (setq idxDeedPg (if idxDeedBk (gn:indexOfAfterAny headers pgNameList idxDeedBk) nil))
         (setq idxPlatPg (if idxPlatBk (gn:indexOfAfterAny headers pgNameList idxPlatBk) nil))

         (if (or (null idxPIN) (null idxDeedBk) (null idxDeedPg) (null idxPlatBk) (null idxPlatPg))
           (alert "Could not map required columns. Need at least: PIN, Deed Bk, Pg, Plat Bk, Pg")
           (progn
             ;; Text height once
             (setq ht (getdist (strcat "\nText height <" (rtos (gn:defaultTextHeight) 2 2) ">: ")))
             (if (null ht) (setq ht (gn:defaultTextHeight)))

             ;; Ensure layer visible
             (gn:ensureLayerOn layer)

             (setq total (length data))
             (setq remaining data)
             (setq i 1)
             (setq made 0)

             (while remaining
               (setq r (car remaining))
               (setq remaining (cdr remaining))

               (setq ipt
                 (getpoint
                   (strcat "\nPick insertion point for label "
                           (itoa i) " of " (itoa total) ": ")
                 )
               )

               (if (null ipt)
                 (progn
                   (princ "\nCancelled. Stopping placement.")
                   (setq remaining nil)
                 )
                 (progn
                   (setq labelStr (gn:buildLabelForRow r idxOWNER idxPIN idxDeedBk idxDeedPg idxPlatBk idxPlatPg idxSub idxSubLot idxZone))
                   (setq ent (gn:makeMTextEntity ipt ht layer style labelStr))
                   (if ent (setq made (1+ made)) (princ "\n**ERROR: MTEXT not created.**"))
                   (setq i (1+ i))
                 )
               )
             )

             (vla-regen (gn:doc) acAllViewports)
             (princ (strcat "\nDone. Created " (itoa made) " label(s)."))
           )
         )
       )
     )
    )
  )
  (princ)
)

(princ "\nLoaded: ADJOINLABELALL (centered 6-line labels, skips missing lines).")
(princ)
