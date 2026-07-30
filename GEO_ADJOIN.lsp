(vl-load-com)

;;; ---------- tiny self-test ----------
(defun c:GN-ADJOIN-PING ( ) (prompt "\nGEO_ADJOIN OK.") (princ))

;;; ---------- helpers ----------
(defun gnx-trim (s) (vl-string-trim " \t\r\n" (if s s "")))

;; CSV parser that handles quotes and commas-in-quotes
(defun gnx-csv-parse-line (s / i len ch inq buf out)
  (setq s (if s s "") i 1 len (strlen s) inq nil buf "" out '())
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((and (= ch "\"") (not inq)) (setq inq T))
      ((and (= ch "\"") inq)
       (if (and (< i len) (= (substr s (1+ i) 1) "\""))
         (progn (setq buf (strcat buf "\"")) (setq i (1+ i)))
         (setq inq nil)))
      ((and (= ch ",") (not inq))
       (setq out (append out (list buf)) buf ""))
      (T (setq buf (strcat buf ch))))
    (setq i (1+ i)))
  (append out (list buf)))

(defun gnx-read-lines (fp / f xs ln)
  (setq xs '())
  (if (and fp (setq f (open fp "r")))
    (progn
      (while (setq ln (read-line f)) (setq xs (append xs (list ln))))
      (close f)))
  xs)

(defun gnx-map-key (k)
  (setq k (strcase (gnx-trim k) T))
  (cond
    ((member k '("subdivision" "subdiv")) "subdiv")
    ((member k '("parcel" "parcel_id" "pin" "tax_pin" "tmk")) "pin")
    ((member k '("owner" "owner_name")) "owner")
    ((member k '("lot" "lotnum" "lot#")) "lot")
    ((member k '("prefix" "dir" "side")) "prefix")
    ((member k '("deed" "deed_ref" "deedbookpage")) "deed")
    ((member k '("plat" "plat_ref" "platbookpage")) "plat")
    (T k)))

(defun gnx-take-n (lst n / out)
  (setq out '())
  (while (and lst (> n 0))
    (setq out (append out (list (car lst))))
    (setq lst (cdr lst) n (1- n)))
  out)

(defun gnx-read-csv-table (fp / lines hdr cols rows vals)
  (setq lines (gnx-read-lines fp) rows '())
  (if lines
    (progn
      (setq hdr (gnx-csv-parse-line (car lines)))
      (setq cols (mapcar 'gnx-map-key hdr))
      (foreach ln (cdr lines)
        (if (> (strlen (vl-string-trim " \t\r\n" ln)) 0)
          (progn
            (setq vals (gnx-csv-parse-line ln))
            (while (< (length vals) (length cols)) (setq vals (append vals (list ""))))
            (if (> (length vals) (length cols)) (setq vals (gnx-take-n vals (length cols))))
            (setq rows (append rows (list (mapcar 'cons cols (mapcar 'gnx-trim vals)))))))))
  rows)

(defun gnx-get (row key) (cdr (assoc (strcase key T) row)))

(defun gnx-3dpt (p) (vlax-3d-point (if (= (length p) 3) p (append p (list 0.0)))))

;;; ---------- attribute handling ----------
;; Required TAGs in the block:
;;  ADJ__PREFIX ADJ__LOT ADJ__SUBDIV ADJ__OWNER ADJ__PIN ADJ__DEED ADJ__PLAT
(defun gnx-fill-attrs (br vals / vAtts n i att tag hits)
  (setq hits 0)
  (if (and br (vlax-property-available-p br 'HasAttributes))
    (progn
      (setq vAtts (vlax-invoke br 'GetAttributes))
      (if vAtts
        (progn
          (setq n (1+ (vlax-safearray-get-u-bound (vlax-variant-value vAtts) 1)))
          (setq i 0)
          (while (< i n)
            (setq att (vlax-safearray-get-element (vlax-variant-value vAtts) i))
            (setq tag (strcase (vla-get-TagString att)))
            (cond
              ((= tag "ADJ__PREFIX") (vla-put-TextString att (or (gnx-get vals "prefix") "")) (setq hits (1+ hits)))
              ((= tag "ADJ__LOT")    (vla-put-TextString att (or (gnx-get vals "lot") ""))    (setq hits (1+ hits)))
              ((= tag "ADJ__SUBDIV") (vla-put-TextString att (or (gnx-get vals "subdiv") "")) (setq hits (1+ hits)))
              ((= tag "ADJ__OWNER")  (vla-put-TextString att (or (gnx-get vals "owner") ""))  (setq hits (1+ hits)))
              ((= tag "ADJ__PIN")    (vla-put-TextString att (or (gnx-get vals "pin") ""))    (setq hits (1+ hits)))
              ((= tag "ADJ__DEED")   (vla-put-TextString att (or (gnx-get vals "deed") ""))   (setq hits (1+ hits)))
              ((= tag "ADJ__PLAT")   (vla-put-TextString att (or (gnx-get vals "plat") ""))   (setq hits (1+ hits))))
            (setq i (1+ i)))
          (vla-Update br)))))
  hits)

(defun gnx-insert-adjoin (blk ins rot vals / acad doc ms br)
  (setq acad (vlax-get-acad-object)
        doc  (vla-get-ActiveDocument acad)
        ms   (vla-get-ModelSpace doc))
  (setq br (vla-InsertBlock ms (gnx-3dpt ins) blk 1.0 1.0 1.0 (* pi (/ rot 180.0))))
  (gnx-fill-attrs br vals)
  br)

;;; ---------- commands ----------
(defun c:GN-ADJOIN-DUMP (/ ent br vAtts n i att)
  (prompt "\nSelect adjoining block:")
  (if (setq ent (car (entsel)))
    (progn
      (setq br (vlax-ename->vla-object ent))
      (if (and br (vlax-property-available-p br 'HasAttributes))
        (progn
          (setq vAtts (vlax-invoke br 'GetAttributes)
                n (1+ (vlax-safearray-get-u-bound (vlax-variant-value vAtts) 1))
                i 0)
          (while (< i n)
            (setq att (vlax-safearray-get-element (vlax-variant-value vAtts) i))
            (prompt (strcat "\nTAG: " (vla-get-TagString att) "  TEXT: " (vla-get-TextString att)))
            (setq i (1+ i))))
        (prompt "\n[ERR] Selected entity has no attributes."))))
  (princ))

(defun c:GN-ADJOIN-FROM-CSV (/ csv blk rows bp dy rot idx ip r vals oldfd)
  (prompt "\nGeoNexa: Insert adjoining from CSV")
  (setq oldfd (getvar 'FILEDIA)) (setvar 'FILEDIA 1)
  (setq csv (getfiled "CSV file" "" "csv" 0))
  (if (and csv (setq blk (getfiled "ADJOIN_NOTE DWG" "" "dwg" 0)))
    (progn
      (setq rows (gnx-read-csv-table csv))
      (if (not rows)
        (prompt "\n[ERR] No rows found.")
        (progn
          (setq bp (getpoint "\nBase point: "))
          (if bp
            (progn
              (setq dy (getreal "\nRow spacing <10>: ")) (if (not dy) (setq dy 10.0))
              (setq rot (getreal "\nRotation (deg) <0>: ")) (if (not rot) (setq rot 0.0))
              (setq idx 0)
              (foreach r rows
                (setq vals (list
                  (cons "prefix" (or (gnx-get r "prefix") ""))
                  (cons "lot"    (or (gnx-get r "lot") ""))
                  (cons "subdiv" (or (gnx-get r "subdiv") ""))
                  (cons "owner"  (or (gnx-get r "owner") ""))
                  (cons "pin"    (or (gnx-get r "pin") ""))
                  (cons "deed"   (or (gnx-get r "deed") ""))
                  (cons "plat"   (or (gnx-get r "plat") ""))))
                (setq ip (list (car bp) (- (cadr bp) (* idx dy)) 0.0))
                (gnx-insert-adjoin blk ip rot vals)
                (setq idx (1+ idx)))))))) )
  (setvar 'FILEDIA oldfd)
  (princ))

(princ)
