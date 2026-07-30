;; ------------------------------------------------------------
;; ADJOINLABELALL.LSP  -  One centered MTEXT label per CSV row
;;
;; Locates the adjoiner CSV (auto-uses the GNX_ADJOINER_CSV
;; environment variable set by the Civil3D export step, when it
;; points at a real file; otherwise falls back to a file picker),
;; then prompts for one insertion point per row and drops a
;; centered MTEXT label there.
;;
;; Each label can contain up to 7 lines, built in this order.
;; Any line whose source data is missing from the CSV is skipped
;; entirely -- you never get a blank line, you just get a shorter
;; label:
;;   1) N/F                          (always present)
;;   2) OWNER: <owner>
;;   3) PIN: <pin>
;;   4) DEED: <deed bk> / <deed pg>
;;   5) PLAT: <plat bk> / <plat pg>
;;   6) <sub> LOT <lot>   (or just SUB, or just LOT, if one half is missing)
;;   7) ZONING: <zoning>
;;
;; Layer: V-PROP-IDEN
;; Style: NOTES RS
;; ------------------------------------------------------------
(vl-load-com)

;; Only set these if they aren't already bound, so reloading this file
;; mid-session doesn't stomp on a value you deliberately changed at the
;; command line for a one-off test. Same defensive pattern as the
;; acAllViewports check right below.
(if (not (boundp '*GN_ADJOIN_LAYER*)) (setq *GN_ADJOIN_LAYER* "V-PROP-IDEN"))
(if (not (boundp '*GN_ADJOIN_STYLE*)) (setq *GN_ADJOIN_STYLE* "NOTES RS"))

;; acAllViewports is normally an ActiveX/VBA enum constant. Plain AutoLISP
;; with just (vl-load-com) doesn't predefine it, so we supply the raw
;; value (2 = "all viewports") ourselves if nothing else already has.
(if (not (boundp 'acAllViewports)) (setq acAllViewports 2))

;; ------------------------------------------------------------
;; gn:trim -- wrapper around vl-string-trim for whitespace cleanup.
;; ------------------------------------------------------------
(defun gn:trim (s) (if s (vl-string-trim " \t\r\n" s) ""))

;; ------------------------------------------------------------
;; gn:defaultTextHeight -- current TEXTSIZE sysvar, or 0.1 if that's
;; unset/zero/negative (guards against a corrupt or 0-value TEXTSIZE).
;; ------------------------------------------------------------
(defun gn:defaultTextHeight (/ h)
  (setq h (getvar "TEXTSIZE"))
  (if (or (null h) (<= h 1e-8)) 0.1 h)
)

;; ------------------------------------------------------------
;; gn:doc -- shorthand for the active document's ActiveX object.
;; ------------------------------------------------------------
(defun gn:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

;; ------------------------------------------------------------
;; gn:ensureLayerOn -- turns a layer on, thaws it, and unlocks it,
;; creating the layer first if it doesn't already exist.
;;
;; IMPORTANT: this checks existence via vla-item (wrapped in
;; vl-catch-all-apply) instead of (tblsearch "LAYER" lname). tblsearch
;; reads AutoCAD's symbol table directly, and in a drawing where a
;; layer was purged/erased earlier in the same session, tblsearch can
;; report "not found" while the ActiveX Layers collection still
;; considers the name taken. Calling vla-add in that situation throws
;; "Automation Error: Invalid layer" -- which is exactly the error that
;; was crashing this routine.
;;
;; Returns lname on success, or nil if the layer could not be created
;; or retrieved at all (the caller should check for this and abort
;; instead of trying to draw on a layer that doesn't exist).
;; ------------------------------------------------------------
(defun gn:ensureLayerOn (lname / d lays lay res)
  (setq d (gn:doc))
  (setq lays (vla-get-Layers d))

  (setq res (vl-catch-all-apply 'vla-item (list lays lname)))
  (if (vl-catch-all-error-p res)
    ;; vla-item failed -> the layer genuinely doesn't exist yet.
    (progn
      (setq res (vl-catch-all-apply 'vla-add (list lays lname)))
      (if (vl-catch-all-error-p res)
        (progn
          (princ (strcat "\n**ERROR: Could not create layer \"" lname
                          "\" -- " (vl-catch-all-error-message res) "**"))
          (setq lay nil)
        )
        (setq lay res)
      )
    )
    ;; vla-item succeeded -> the layer already exists, reuse it.
    (setq lay res)
  )

  (if lay
    (progn
      (vla-put-LayerOn lay :vlax-true)
      (vla-put-Freeze  lay :vlax-false)
      (vla-put-Lock    lay :vlax-false)
      lname
    )
    nil
  )
)

;; ------------------------------------------------------------
;; gn:styleExists -- same idea as the layer check above: ask the
;; ActiveX TextStyles collection directly rather than trusting
;; (tblsearch "STYLE" ...), so a stale/purged style entry can't slip
;; past validation right before an entmakex call fails on it.
;; ------------------------------------------------------------
(defun gn:styleExists (sname / d styles res)
  (setq d (gn:doc))
  (setq styles (vla-get-TextStyles d))
  (setq res (vl-catch-all-apply 'vla-item (list styles sname)))
  (not (vl-catch-all-error-p res))
)

;; ------------------------------------------------------------
;; gn:stripBOM -- strips a UTF-8 byte-order-mark from the start of a
;; string, if present. Excel's "CSV UTF-8" export option prepends this
;; to the file. Left alone, it silently corrupts whichever header name
;; happens to be first in the CSV, and gn:indexOf will never find a
;; match for it. Only needs to run on the very first line read.
;; ------------------------------------------------------------
(defun gn:stripBOM (s / c1)
  (if (> (strlen s) 0)
    (progn
      (setq c1 (ascii (substr s 1 1)))
      (cond
        ((= c1 239)   (substr s 4)) ; raw UTF-8 BOM bytes (EF BB BF)
        ((= c1 65279) (substr s 2)) ; BOM already decoded to a single char
        (T s)
      )
    )
    s
  )
)

;; ------------------------------------------------------------
;; gn:csvParseLine -- splits one CSV line into fields. Handles quoted
;; fields (so a quoted comma doesn't split the field) and doubled
;; quotes ("" inside a quoted field means a literal ").
;; ------------------------------------------------------------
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

;; ------------------------------------------------------------
;; gn:readCSV -- reads every non-blank line of a CSV file into a list
;; of parsed-field lists. Strips a BOM off the first line if present.
;; Returns nil if the file couldn't be opened.
;; ------------------------------------------------------------
(defun gn:readCSV (path / fh line rows firstLine)
  (setq rows '())
  (setq fh (open path "r"))
  (if (not fh)
    nil
    (progn
      (setq firstLine T)
      (while (setq line (read-line fh))
        (if firstLine
          (progn
            (setq line (gn:stripBOM line))
            (setq firstLine nil)
          )
        )
        (if (> (strlen (gn:trim line)) 0)
          (setq rows (cons (gn:csvParseLine line) rows))
        )
      )
      (close fh)
      (reverse rows)
    )
  )
)

;; ------------------------------------------------------------
;; gn:indexOf -- 0-based index of the header matching target
;; (case-insensitive, trimmed), or nil if not found.
;; ------------------------------------------------------------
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

;; ------------------------------------------------------------
;; gn:indexOfAfter -- same as gn:indexOf, but only looks at columns
;; after position `start`. Used to find the second "Pg" column (the
;; one that follows "Plat Bk") without matching the first one again.
;; ------------------------------------------------------------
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

;; ------------------------------------------------------------
;; gn:indexOfAny -- tries each name in `names`, in order, and returns
;; the index of the first one that matches a header. Since gn:indexOf
;; is already case-insensitive, only include names here that are
;; genuinely different spellings (e.g. "SUB LOT" vs "SUBLOT"), not
;; case variants of the same word.
;; ------------------------------------------------------------
(defun gn:indexOfAny (headers names / idx)
  (setq idx nil)
  (while (and names (null idx))
    (setq idx (gn:indexOf headers (car names)))
    (setq names (cdr names))
  )
  idx
)

;; ------------------------------------------------------------
;; gn:indexOfAfterAny -- gn:indexOfAny, restricted to columns after
;; `start`.
;; ------------------------------------------------------------
(defun gn:indexOfAfterAny (headers names start / idx)
  (setq idx nil)
  (while (and names (null idx))
    (setq idx (gn:indexOfAfter headers (car names) start))
    (setq names (cdr names))
  )
  idx
)

;; ------------------------------------------------------------
;; gn:field -- safely reads row[idx], trimmed, or "" if idx is nil or
;; out of range for this particular row (handles ragged rows that have
;; fewer columns than the header).
;; ------------------------------------------------------------
(defun gn:field (row idx)
  (if (and row (numberp idx) (>= idx 0) (< idx (length row)))
    (gn:trim (nth idx row))
    ""
  )
)

;; ------------------------------------------------------------
;; gn:joinLines -- joins the non-empty strings in `lines` with MTEXT
;; paragraph breaks (\P), dropping any empty ones.
;; ------------------------------------------------------------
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

;; ------------------------------------------------------------
;; gn:formatBkPg -- formats "PREFIX: bk / pg", dropping whichever half
;; is missing, or "" if both are missing.
;; ------------------------------------------------------------
(defun gn:formatBkPg (prefix bk pg)
  (cond
    ((and (/= bk "") (/= pg "")) (strcat prefix ": " bk " / " pg))
    ((/= bk "")                 (strcat prefix ": " bk))
    ((/= pg "")                 (strcat prefix ": " pg))
    (T "")
  )
)

;; ------------------------------------------------------------
;; gn:buildLabelForRow -- assembles the full label string (see the
;; file header for line order/rules) for one CSV row.
;; ------------------------------------------------------------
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

  ;; Line: OWNER: <value>
  (if (/= owner "") (setq lines (append lines (list (strcat "OWNER: " owner)))))

  ;; Line: PIN: <value>
  (if (/= pin "") (setq lines (append lines (list (strcat "PIN: " pin)))))

  ;; Line: Deed book/page
  (setq l3 (gn:formatBkPg "DEED" deedbk deedpg))
  (if (/= l3 "") (setq lines (append lines (list l3))))

  ;; Line: Plat book/page
  (setq l4 (gn:formatBkPg "PLAT" platbk platpg))
  (if (/= l4 "") (setq lines (append lines (list l4))))

  ;; Line: Subdivision + LOT number
  (cond
    ((and (/= sub "") (/= lot "")) (setq l5 (strcat sub " LOT " lot)))
    ((/= sub "")                   (setq l5 sub))
    ((/= lot "")                   (setq l5 (strcat "LOT " lot)))
    (T                             (setq l5 ""))
  )
  (if (/= l5 "") (setq lines (append lines (list l5))))

  ;; Line: ZONING: <value>
  (if (/= zone "") (setq lines (append lines (list (strcat "ZONING: " zone)))))

  (gn:joinLines lines)
)

;; ------------------------------------------------------------
;; gn:makeMTextEntity -- creates one MTEXT entity via entmakex.
;; Attachment point 71=2 is "Top Center", so the pick point becomes
;; the horizontal center of the label's top line. Width (41) is 0,
;; meaning "no automatic wrap" -- fine here since line breaks are
;; explicit \P codes already baked into `contents`.
;; Returns the new entity name, or nil if creation failed.
;; ------------------------------------------------------------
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

;; ------------------------------------------------------------
;; c:ADJOINLABELALL -- the command itself.
;; ------------------------------------------------------------
(defun c:ADJOINLABELALL ( / csvPath envPath rows headers data
                           idxOWNER idxPIN idxDeedBk idxDeedPg idxPlatBk idxPlatPg idxSub idxSubLot idxZone pgNameList
                           layer style ht total i r remaining ipt labelStr ent made olderr layerOK)

  ;; --- Local error trap ---------------------------------------------
  ;; Restores the previous *error* handler on any exit path, and prints
  ;; a plain message instead of AutoCAD's raw "; error:" dump, so a
  ;; crash mid-loop still tells you roughly what happened without
  ;; needing to reproduce it.
  (setq olderr *error*)
  (defun *error* (msg)
    (setq *error* olderr)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\n**ADJOINLABELALL stopped: " msg "**"))
    )
    (princ)
  )

  (setq layer *GN_ADJOIN_LAYER*)
  (setq style *GN_ADJOIN_STYLE*)

  ;; --- Locate the CSV --------------------------------------------------
  ;; The Civil3D export step sets GNX_ADJOINER_CSV to the file it just
  ;; wrote. Use that automatically when it points at a real file, so you
  ;; don't have to re-browse to the same path by hand every time. Fall
  ;; back to the file picker if the variable isn't set or the file has
  ;; since moved or been deleted.
  (setq envPath (getenv "GNX_ADJOINER_CSV"))
  (if (and envPath (/= envPath "") (findfile envPath))
    (progn
      (setq csvPath envPath)
      (princ (strcat "\nUsing CSV from GNX_ADJOINER_CSV: " csvPath))
    )
    (setq csvPath (getfiled "Select Adjoiners CSV" "" "csv" 0))
  )

  (cond
    ((or (null csvPath) (= csvPath ""))
     (princ "\nNo file selected."))

    ((not (findfile csvPath))
     (alert (strcat "CSV not found:\n" csvPath)))

    ((not (gn:styleExists style))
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
         (setq idxDeedBk (gn:indexOfAny headers (list "Deed Bk" "DEED BOOK")))
         (setq idxPlatBk (gn:indexOfAny headers (list "Plat Bk" "PLAT BOOK")))
         (setq idxSub    (gn:indexOfAny headers (list "SUB" "SUBDIVISION")))
         (setq idxSubLot (gn:indexOfAny headers (list "SUB LOT" "LOT" "SUBLOT")))
         (setq idxZone   (gn:indexOfAny headers (list "ZONEING" "ZONING")))

         ;; Find the Pg columns that follow Deed Bk and Plat Bk respectively.
         ;; (The CSV has two columns both literally named "Pg", so a plain
         ;; name search would always find the first one twice.)
         (setq pgNameList (list "Pg"))
         (setq idxDeedPg (if idxDeedBk (gn:indexOfAfterAny headers pgNameList idxDeedBk) nil))
         (setq idxPlatPg (if idxPlatBk (gn:indexOfAfterAny headers pgNameList idxPlatBk) nil))

         (if (or (null idxPIN) (null idxDeedBk) (null idxDeedPg) (null idxPlatBk) (null idxPlatPg))
           (alert "Could not map required columns. Need at least: PIN, Deed Bk, Pg, Plat Bk, Pg")
           (progn
             ;; Text height once, reused for every label.
             (setq ht (getdist (strcat "\nText height <" (rtos (gn:defaultTextHeight) 2 2) ">: ")))
             (if (null ht) (setq ht (gn:defaultTextHeight)))

             ;; Make sure the label layer exists and is visible BEFORE we
             ;; start prompting for points. If it fails, bail out now
             ;; instead of making you click through every row for nothing.
             (setq layerOK (gn:ensureLayerOn layer))

             (if (not layerOK)
               (alert (strcat "Could not create or access layer \"" layer "\".\nAborting."))
               (progn
                 (setq total (length data))
                 (setq remaining data)
                 (setq i 1)
                 (setq made 0)

                 (while remaining
                   (setq r (car remaining))
                   (setq remaining (cdr remaining))

                   ;; Owner name is echoed in the prompt so you can confirm
                   ;; you're clicking the right parcel before you commit.
                   (setq ipt
                     (getpoint
                       (strcat "\nPick insertion point for label "
                               (itoa i) " of " (itoa total)
                               " (" (gn:field r idxOWNER) "): ")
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
                       (if ent
                         (setq made (1+ made))
                         (princ (strcat "\n**ERROR: MTEXT not created for row " (itoa i) ".**"))
                       )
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
    )
  )

  ;; Restore the caller's *error* handler now that we've finished normally.
  (setq *error* olderr)
  (princ)
)

(princ "\nLoaded: ADJOINLABELALL (centered labels, auto-CSV via GNX_ADJOINER_CSV, skips missing lines).")
(princ)