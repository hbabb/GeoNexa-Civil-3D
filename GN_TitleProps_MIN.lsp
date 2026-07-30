; GN_TitleProps_READY.lsp — CSV ⇄ DWG Custom Properties + Auto-Bind Title Block Attributes
; Minimal, robust, ASCII-only. Line markers every 5 lines for quick patching.
;--------------------------------------------------------------------------------------
;  1
(vl-load-com)

(defun GN-Trim (s)
  (if (and s (setq s (vl-princ-to-string s)))
    (vl-string-trim " \t\r\n" s)
    ""
;  5
  )
)

(defun GN-StripQuotes (s)
  (setq s (GN-Trim s))
  (if (and (> (strlen s) 1)
           (= (substr s 1 1) "\"")
; 10
           (= (substr s (strlen s) 1) "\""))
    (substr s 2 (- (strlen s) 2))
    s
  )
)

; 15
; --- Robust SummaryInfo getter (works across versions) ---
(defun GN-GetSummaryInfo ( / app doc sum )
  (vl-load-com)
  (setq app (vlax-get-acad-object))
  (setq doc (vla-get-ActiveDocument app))
; 20
  (setq sum (vl-catch-all-apply 'vla-get-SummaryInfo (list doc)))
  (if (vl-catch-all-error-p sum)
    (progn
      (setq sum (vl-catch-all-apply 'vlax-get-property (list doc 'SummaryInfo)))
; 25
      (if (vl-catch-all-error-p sum) (setq sum nil))
    )
  )
  (if (and sum (not (vl-catch-all-error-p sum))) sum nil)
)

; 30
(defun GN-SetCustomKV (sum key val / ok)
  (if (and sum key val (> (strlen (GN-Trim key)) 0))
    (progn
      (setq ok (vl-catch-all-apply 'vla-SetCustomByKey (list sum key val)))
      (if (vl-catch-all-error-p ok)
; 35
        (vl-catch-all-apply 'vla-AddCustomInfo (list sum key val))
      )
      T
    )
    nil
; 40
  )
)

(defun GN-AllCustomProps (/ sum n i k v acc)
  (setq sum (GN-GetSummaryInfo))
  (setq acc '())
  (if sum
; 45
    (progn
      (setq n (vla-NumCustomInfo sum))
      (setq i 0)
      (while (< i n)
        (vla-GetCustomByIndex sum i 'k 'v)
; 50
        (setq acc (cons (list (vlax-variant-value k) (vlax-variant-value v)) acc))
        (setq i (1+ i))
      )
    )
  )
; 55
  (reverse acc)
)

; --- CSV helpers (tolerant of commas/quotes; header optional) ----------------
(defun GN-SafeCSV-Split (line / out i c buf inQ)
  (setq out '() buf "" inQ nil i 0)
; 60
  (repeat (strlen line)
    (setq i (1+ i) c (substr line i 1))
    (cond
      ((= c "\"") (setq inQ (not inQ)) (setq buf (strcat buf c)))
      ((and (not inQ) (= c ",")) (setq out (cons (GN-StripQuotes buf) out)) (setq buf ""))
; 65
      (T (setq buf (strcat buf c)))
    )
  )
  (setq out (cons (GN-StripQuotes buf) out))
  (reverse out)
; 70
)

(defun GN-ReadCSV (path / f line rows cols k v)
  (setq rows '())
  (setq f (open path "r"))
  (if (not f)
; 75
    (progn (prompt (strcat "\nCannot open file: " path)) nil)
    (progn
      (while (setq line (read-line f))
        (setq line (GN-Trim line))
        (if (and line (> (strlen line) 0))
; 80
          (progn
            (setq cols (GN-SafeCSV-Split line))
            ;; skip header if present
            (if (and (>= (length cols) 2)
                     (not (wcmatch (strcase (car cols)) "*KEY*"))
; 85
                     (not (wcmatch (strcase (cadr cols)) "*VALUE*")))
              (progn
                (setq k (GN-Trim (car cols)))
                ;; join any extra columns into value so commas survive
                (setq v (cadr cols))
; 90
                (if (> (length cols) 2)
                  (foreach extra (cddr cols)
                    (setq v (strcat v "," extra))
                  )
                )
; 95
                (setq v (GN-Trim v))
                (if (> (strlen k) 0)
                  (setq rows (cons (list k v) rows))
                )
              )
;100
            )
          )
        )
      )
      (close f)
;105
      (reverse rows)
    )
  )
)

; 110
(defun GN-WriteCSV (path rows / f)
  (setq f (open path "w"))
  (if f
    (progn
      (write-line "Key,Value" f)
;115
      (foreach r rows
        (write-line (strcat (car r) "," (cadr r)) f)
      )
      (close f)
      T
;120
    )
    (progn (prompt (strcat "\nCannot write file: " path)) nil)
  )
)

(defun GN-ApplyRowsToDWGProps (rows / sum n)
;125
  (setq sum (GN-GetSummaryInfo))
  (if (not sum) (progn (prompt "\nCould not access SummaryInfo object.") (setq n 0)))
  (if sum
    (progn
      (setq n 0)
;130
      (foreach r rows
        (if (and (= (length r) 2)
                 (GN-SetCustomKV sum (car r) (cadr r)))
          (setq n (1+ n))
        )
;135
      )
    )
  )
  n
)

; 140
(defun GN-MapFromRows (rows) ; -> ( (UPPERKEY . Value) ... )
  (mapcar '(lambda (r) (cons (strcase (car r)) (cadr r))) rows)
)

(defun GN-Prop->FieldCode (key)
;145
  (strcat "%<\\AcVar CustomDP." key ">%")
)

(defun GN-BindAttrToField (att key / fc)
  (setq fc (GN-Prop->FieldCode key))
  (vla-put-TextString att fc)
;150
  T
)

(defun GN-BindBlockRefs (/ doc sel i ent vlaEnt attColl att tag mp cnt)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
;155
  (setq mp (GN-MapFromRows (GN-AllCustomProps)))
  (setq cnt 0)
  (prompt "\nSelect block references to bind (or Enter for ALL in Model Space): ")
  (setq sel (ssget))
  (if sel
;160
    (progn
      (setq i 0)
      (while (< i (sslength sel))
        (setq ent (ssname sel i))
        (setq i (1+ i))
;165
        (setq vlaEnt (vlax-ename->vla-object ent))
        (if (= (vla-get-ObjectName vlaEnt) "AcDbBlockReference")
          (progn
            (setq attColl (vla-GetAttributes vlaEnt))
            (vlax-for att attColl
;170
              (setq tag (strcase (vla-get-TagString att)))
              (foreach kv mp
                (if (= tag (car kv))
                  (if (GN-BindAttrToField att (car kv))
                    (setq cnt (1+ cnt))
;175
                  )
                )
              )
            )
          )
        )
;180
      )
      (prompt (strcat "\nBound " (itoa cnt) " attributes to fields."))
    )
    (progn
      (vlax-for ent (vla-get-ModelSpace doc)
;185
        (if (= (vla-get-ObjectName ent) "AcDbBlockReference")
          (progn
            (setq attColl (vla-GetAttributes ent))
            (vlax-for att attColl
              (setq tag (strcase (vla-get-TagString att)))
;190
              (foreach kv mp
                (if (= tag (car kv))
                  (GN-BindAttrToField att (car kv))
                )
              )
            )
;195
          )
        )
      )
      (prompt "\nBinding complete.")
    )
  )
;200
  (princ)
)

; ------------------------- PUBLIC COMMANDS -----------------------------------
(defun C:GN-PROPS-APPLY (/ p rows n)
  (setq p (getfiled "Select CSV (Key,Value)" "" "csv" 0))
;205
  (if p
    (progn
      (setq rows (GN-ReadCSV p))
      (if rows
        (progn
;210
          (setq n (GN-ApplyRowsToDWGProps rows))
          (prompt (strcat "\nApplied/updated " (itoa n) " custom properties."))
        )
        (prompt "\nNo rows found in CSV (expect Key,Value).")
      )
;215
    )
  )
  (princ)
)

(defun C:GN-PROPS-EXPORT (/ p rows ok)
;220
  (setq p (getfiled "Save CSV of Custom Properties" "TitleBlockProps.csv" "csv" 1))
  (if p
    (progn
      (setq rows (GN-AllCustomProps))
      (if (setq ok (GN-WriteCSV p rows))
;225
        (prompt (strcat "\nExported " (itoa (length rows)) " properties to: " p))
        (prompt "\nExport failed.")
      )
    )
  )
;230
  (princ)
)

(defun C:GN-BIND-TBLOCKS () (GN-BindBlockRefs))
; 235
; --- Hyphen-free aliases (optional) ---
(defun c:GNPAPPLY  () (C:GN-PROPS-APPLY))
(defun c:GNPEXPORT () (C:GN-PROPS-EXPORT))
(defun c:GNPTBIND  () (C:GN-BIND-TBLOCKS))
; 240
(princ "\nCommands: GN-PROPS-APPLY, GN-PROPS-EXPORT, GN-BIND-TBLOCKS (aliases: GNPAPPLY, GNPEXPORT, GNPTBIND)")
