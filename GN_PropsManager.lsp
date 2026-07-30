(vl-load-com)

(setq *gn-props*
  (list
    (list "CurrentOwner"     "CURRENT OWNER (name & deed text)")
    (list "OrderedBy"        "WHO ORDERED SURVEY")
    (list "SurveyAddr1"      "SURVEY ADDRESS LINE 1")
    (list "SurveyAddr2"      "SURVEY ADDRESS LINE 2")
    (list "SubdivisionLot"   "SUBDIVISION LOT #")
    (list "Township"         "TOWNSHIP")
    (list "InCityLimits"     "IN CITY LIMITS? (Yes/No)")
    (list "SurveyTitle"      "SURVEY TITLE")
    (list "SurveyType"       "SURVEY TYPE")
    (list "Zoning"           "ZONING")
    (list "FemaMapNumber"    "FEMA MAP NUMBER")
    (list "FemaEffectiveDate""FEMA EFFECTIVE DATE (YYYY-MM-DD)")
    (list "NGSMonumentName"  "NGS MONUMENT NAME")
    (list "NGSCombinedScale" "NGS COMBINED SCALE")
    (list "SetbacksFSR"      "SETBACKS (F=.. S=.. R=..)")
    (list "DeedBook"         "DEED BOOK")
    (list "DeedPage"         "DEED PAGE #")
    (list "PlatBook"         "PLAT BOOK")
    (list "PlatPage"         "PLAT PAGE #")
    (list "AcresLots"        "ACRES / LOTS (e.g. 1.23 ac / 3 lots)")
  )
)

(defun gn-trim (s) (vl-string-trim " \t\r\n" (if s s "")))
(defun gn-unquote (s)
  (if (and s (> (strlen s) 1)
           (= (substr s 1 1) "\"")
           (= (substr s (strlen s) 1) "\""))
    (substr s 2 (- (strlen s) 2))
    s))

(defun gn-get-si ( / acad doc )
  (setq acad (vlax-get-acad-object)
        doc  (vla-get-ActiveDocument acad))
  (vla-get-SummaryInfo doc)
)

(defun gn-prop-get (si key / n i k v)
  (setq n (vla-NumCustomInfo si) i 0 key (strcase key))
  (while (< i n)
    (vla-GetCustomByIndex si i 'k 'v)
    (if (= (strcase k) key) (progn (setq i n) v) (setq i (1+ i)))
  )
)

(defun gn-prop-put (si key val / n i k v done)
  (setq n (vla-NumCustomInfo si) i 0 done nil
        key (gn-trim key) val (if val (vl-princ-to-string val) ""))
  (while (< i n)
    (vla-GetCustomByIndex si i 'k 'v)
    (if (= (strcase k) (strcase key))
      (progn (vla-SetCustomByIndex si i key val) (setq done T i n))
      (setq i (1+ i))))
  (if (not done) (vla-AddCustomInfo si key val))
  val
)

(defun gn-prop-remove (si key / n i k v removed hasRemove)
  (setq removed nil
        hasRemove (vlax-method-applicable-p (gn-get-si) 'RemoveCustomByIndex))
  (setq n (vla-NumCustomInfo (gn-get-si)) i (1- n))
  (while (>= i 0)
    (vla-GetCustomByIndex (gn-get-si) i 'k 'v)
    (if (= (strcase k) (strcase key))
      (progn
        (if hasRemove
          (vla-RemoveCustomByIndex (gn-get-si) i)
          (vla-SetCustomByIndex (gn-get-si) i k "")) ; fallback: blank
        (setq removed T)))
    (setq i (1- i)))
  removed
)

(defun c:GNREFRESH ( / )
  (setvar "FIELDEVAL" 31)
  (command "_.REGENALL")
  (vl-catch-all-apply 'command (list "_.UPDATEFIELD" "_ALL" ""))
  (princ "\nGNREFRESH: fields updated.")
  (princ)
)

(defun c:GN_PROPS_LIST ( / si )
  (setq si (gn-get-si))
  (princ "\n--- GeoNexa Custom Properties ---")
  (foreach p *gn-props*
    (princ (strcat
      "\n" (cadr p) "  [" (car p) "] : "
      (if (gn-prop-get si (car p)) (gn-prop-get si (car p)) ""))))
  (princ)
)

(defun c:GN_PROPS_SET ( / si key label cur inp pairs )
  (setq si (gn-get-si) pairs '())
  (princ "\nPress Enter to keep current value.\n")
  (foreach p *gn-props*
    (setq key   (car p)
          label (cadr p)
          cur   (gn-prop-get si key)
          inp   (getstring T
            (strcat "\n" label (if (and cur (> (strlen cur) 0)) (strcat " <" cur ">: ") " : "))))
    (if (or inp cur)
      (setq pairs (cons (list key (if (= (strlen (gn-trim inp)) 0) cur inp)) pairs))
    )
  )
  (if pairs
    (progn
      (setq pairs (reverse pairs))
      (foreach q pairs (gn-prop-put si (car q) (cadr q)))
      (c:GNREFRESH)
      (princ "\nGN_PROPS_SET: properties saved.")))
  (princ)
)

(defun gn-parse-line (s / pos k v)
  (setq s (gn-trim s))
  (cond
    ( (or (= s "") (= (substr s 1 1) "#")) nil )
    ( (setq pos (vl-string-search "," s))
      (setq k (gn-trim (substr s 1 pos))
            v (gn-trim (substr s (+ pos 2)))) )
    ( (setq pos (vl-string-search "=" s))
      (setq k (gn-trim (substr s 1 pos))
            v (gn-trim (substr s (+ pos 2)))) )
    ( T (setq k s v "")) )
  (if k (list (gn-trim (gn-unquote k)) (gn-trim (gn-unquote v))))
)

(defun c:GN_PROPS_LOADCSV ( / fn f line rec si count )
  (setq fn (getfiled "Select CSV (Key,Value or Key=Value)" "" "csv;txt" 0))
  (if (not fn) (progn (princ "\nCanceled.") (princ)) )
  (setq f (open fn "r"))
  (if (not f) (progn (princ "\nUnable to open file.") (princ)))
  (setq si (gn-get-si) count 0)
  (while (setq line (read-line f))
    (setq rec (gn-parse-line line))
    (if (and rec (= 2 (length rec)))
      (progn (gn-prop-put si (car rec) (cadr rec)) (setq count (1+ count)))))
  (close f)
  (princ (strcat "\nImported " (itoa count) " entries from " fn))
  (c:GNREFRESH)
  (princ)
)

(defun c:GN_PROPS_CLEAR ( / si removed )
  (setq si (gn-get-si) removed 0)
  (foreach p *gn-props*
    (if (gn-prop-remove si (car p)) (setq removed (1+ removed))))
  (princ (strcat "\nCleared " (itoa removed) " managed properties."))
  (c:GNREFRESH)
  (princ)
)

(princ "\nGeoNexa Props Manager loaded. Commands: GN_PROPS_SET, GN_PROPS_LIST, GN_PROPS_LOADCSV, GN_PROPS_CLEAR, GNREFRESH")
(princ)
