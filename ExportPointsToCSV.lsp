;;; ================================================================
;;; Helper Functions
;;; ================================================================

;;; clean-for-filename (Robust Version)
;;; Replaces characters that are invalid for filenames with a hyphen.
(defun clean-for-filename (str / new-str char-list invalid-char-codes char-code)
  ;; Invalid char codes for / \ : * ? " < > | ; =
  (setq invalid-char-codes (list 47 92 58 42 63 34 60 62 124 59 61))
  (setq new-str "")
  (if (and str (= (type str) 'STR))
    (progn
      (setq char-list (vl-string->list str))
      (foreach char-code char-list
        (if (member char-code invalid-char-codes)
          (setq new-str (strcat new-str "-"))
          (setq new-str (strcat new-str (chr char-code)))
        )
      )
      new-str
    )
    ""
  )
)

;;; is-wcs-polyline-clockwise-p
;;; Determines if a list of WCS points is clockwise (evaluated on the XY plane).
(defun is-wcs-polyline-clockwise-p (wcs_points / area n i p1 p2)
  (setq area 0.0 n (length wcs_points))
  (if (< n 3) nil
    (progn
      (setq i 0)
      (repeat n
        (setq p1 (nth i wcs_points) p2 (nth (rem (1+ i) n) wcs_points))
        (setq area (+ area (- (* (car p1) (cadr p2)) (* (car p2) (cadr p1)))))
        (setq i (1+ i)))
      (< area 0.0)
    )
  )
)

;;; reverse-polyline-data
;;; Reverses a list of polyline vertices ((point bulge) pairs) and adjusts bulge values.
(defun reverse-polyline-data (pList / reversed-points bulges rev-bulges shifted-bulges new-bulges)
  (setq reversed-points (reverse (mapcar 'car pList)))
  (setq bulges (mapcar 'cadr pList))
  (setq rev-bulges (reverse bulges))
  (setq shifted-bulges (append (cdr rev-bulges) (list (car rev-bulges))))
  (setq new-bulges (mapcar '- shifted-bulges))
  (mapcar 'list reversed-points new-bulges)
)

;;; get-polyline-vertices
;;; Gets the vertices and the bulge of the segment starting at that vertex.
(defun get-polyline-vertices (entData / verticesWithBulge currentPoint currentBulge)
  (setq verticesWithBulge nil currentPoint nil currentBulge 0.0)
  (foreach item entData
    (cond
      ((= (car item) 10)
       (if (and currentPoint (listp currentPoint))
         (setq verticesWithBulge (cons (list currentPoint currentBulge) verticesWithBulge)))
       (setq currentPoint (cdr item) currentBulge 0.0))
      ((= (car item) 42) (setq currentBulge (cdr item)))
    )
  )
  (if (and currentPoint (listp currentPoint))
    (setq verticesWithBulge (cons (list currentPoint currentBulge) verticesWithBulge)))
  (reverse verticesWithBulge)
)

;;; get-other-object-vertices
;;; Extracts vertices from non-polyline objects and returns them in the same list format.
(defun get-other-object-vertices (entData objType / pList)
  (setq pList nil)
  (cond
    ((= objType "LINE")
     (let ((start_pt (cdr (assoc 10 entData))) (end_pt (cdr (assoc 11 entData))))
       (if (and (listp start_pt) (listp end_pt))
         (setq pList (list (list start_pt 0.0) (list end_pt 0.0))))))
    ((or (= objType "CIRCLE") (= objType "ARC") (= objType "POINT") (= objType "INSERT"))
     (let ((center_pt (cdr (assoc 10 entData))))
       (if (listp center_pt) (setq pList (list (list center_pt 0.0)))))))
  pList
)

;;; get-all-vertices-wcs
;;; Extracts only the WCS vertex list from any object type for calculating the base point.
(defun get-all-vertices-wcs (entData objType / pList-with-bulge)
  (setq pList-with-bulge
    (cond
      ((or (= objType "LWPOLYLINE") (= objType "POLYLINE")) (get-polyline-vertices entData))
      (t (get-other-object-vertices entData objType))
    )
  )
  (if pList-with-bulge (mapcar 'car pList-with-bulge) nil)
)

;; グローバル変数を定義 (初期値は nil)
(setq *lastSavedDir* nil)

;;; ================================================================
;;; Main Command
;;; ================================================================
(defun c:ExportPointsToCSV (/ selSet outFile base-point-ucs
                                            all-wcs-points min-sum pt-sum ucs-pt wcs-pt
                                            obj ent entData objType pList pointCount i
                                            is-closed wcs-points-for-check
                                            ; Variables for filename generation
                                            polylineLayer textContentsList defaultFileName text-content tempName
                                            ; Variables for geometry filtering
                                            geomSelSet validGeomTypes
                                           )
  (vl-load-com)

  (princ "
Select objects to get layer/text for filename and to export coordinates.")
  (setq selSet (ssget))

  (if (null selSet)
    (progn (alert "No objects selected. Aborting.") (exit)))

  ;; --- Generate Default Filename (Robust Version) ---
  (setq polylineLayer nil)
  (setq textContentsList nil)
  (setq i -1)
  (while (< (setq i (1+ i)) (sslength selSet))
    (setq ent (ssname selSet i))
    (setq entData (entget ent))
    (setq objType (cdr (assoc 0 entData)))

    (if (and (not polylineLayer) (or (= objType "LWPOLYLINE") (= objType "POLYLINE")))
      (setq polylineLayer (cdr (assoc 8 entData))))

    (if (or (= objType "TEXT") (= objType "MTEXT"))
      (progn
        (setq text-content (cdr (assoc 1 entData)))
        (if (and text-content (> (strlen text-content) 0))
          (setq textContentsList (cons text-content textContentsList))))))
  (setq textContentsList (reverse textContentsList))

  ;; Assemble the filename
  (setq defaultFileName "")
  (setq tempName "")

  (if (and polylineLayer (> (strlen polylineLayer) 0))
    (setq defaultFileName (clean-for-filename polylineLayer)))

  (if textContentsList
    (foreach txt textContentsList
      (setq tempName (clean-for-filename txt))
      (if (> (strlen tempName) 0)
        (if (> (strlen defaultFileName) 0)
          (setq defaultFileName (strcat defaultFileName "_" tempName))
          (setq defaultFileName tempName)))))

  (if (= (strlen defaultFileName) 0)
    (setq defaultFileName "Export"))

  ;; --- Filter for geometric objects only ---
  (setq validGeomTypes '("LINE" "LWPOLYLINE" "POLYLINE" "CIRCLE" "ARC" "POINT" "INSERT"))
  (setq geomSelSet (ssadd))
  (setq i -1)
  (while (< (setq i (1+ i)) (sslength selSet))
    (setq ent (ssname selSet i))
    (setq entData (entget ent))
    (if (member (cdr (assoc 0 entData)) validGeomTypes)
      (ssadd ent geomSelSet)))

  (if (= (sslength geomSelSet) 0)
    (progn (alert "No geometric objects selected for export.") (exit)))

  ;; --- Calculate Base Point (using geomSelSet) ---
  (setq all-wcs-points nil)
  (setq i -1)
  (while (< (setq i (1+ i)) (sslength geomSelSet))
    (setq ent (ssname geomSelSet i))
    (setq entData (entget ent))
    (setq objType (cdr (assoc 0 entData)))
    (setq pList (get-all-vertices-wcs entData objType))
    (if pList (setq all-wcs-points (append pList all-wcs-points))))

  (if (null all-wcs-points)
    (progn (alert "Could not find any objects with valid vertices.") (exit)))

  (setq min-sum nil base-point-ucs nil)
  (foreach wcs-pt all-wcs-points
    (setq ucs-pt (trans wcs-pt 0 1))
    (setq pt-sum (+ (car ucs-pt) (cadr ucs-pt)))
    (if (or (null min-sum) (< pt-sum min-sum))
      (setq min-sum pt-sum base-point-ucs ucs-pt)))

  (if (null base-point-ucs)
    (progn (alert "Could not calculate a base point. Aborting.") (exit)))
  (princ (strcat "
New base point (UCS): " (rtos (car base-point-ucs) 2 3) ", " (rtos (cadr base-point-ucs) 2 3)))


  ;; --- Write to CSV file ---
  
  ;; getfiledの初期ディレクトリを決定
  (setq initialDir "")

  (if *lastSavedDir*
    ;; 最後に保存したディレクトリがあればそれを使用
    (setq initialDir *lastSavedDir*)
    ;; なければ、現在のCADファイルのあるディレクトリを使用
    (setq initialDir (getvar "dwgprefix")))
  
  ;; initialDirの末尾にパス区切り文字を追加
  ;; 例: "C:\\Users\\Desktop" -> "C:\\Users\\Desktop\\"
  (if (not (= (substr initialDir (strlen initialDir) 1) "\\"))
      (setq initialDir (strcat initialDir "\\")))

  (setq outFile (getfiled "Save CSV (relative coords from new base point)"
                          (strcat initialDir defaultFileName) "csv" 1))

  (if (null outFile)
    (progn (alert "File not selected. Aborting.") (exit)))
  
  ;; 保存したパスからディレクトリ部分を抽出し、グローバル変数に格納
  (setq *lastSavedDir* (vl-filename-directory outFile))

  (setq obj (open outFile "w"))
  (write-line "No.,X(mm),Y(mm),Z(mm),Bulge,X(m),Y(m),Z(m),Type,Handle,EntityName" obj)

  (setq pointCount 0)
  (setq i -1)
  (while (< (setq i (1+ i)) (sslength geomSelSet))
    (setq ent (ssname geomSelSet i))
    (setq entData (entget ent))
    (setq objType (cdr (assoc 0 entData)))
    (setq entHandle (cdr (assoc 5 entData)))
    (setq entName "")
    (setq vlaObj (vlax-ename->vla-object ent))
    (if (and vlaObj (vlax-property-available-p vlaObj 'ObjectName))
      (setq entName (vlax-get-property vlaObj 'ObjectName)))

    (setq pList nil)
    (if (or (= objType "LWPOLYLINE") (= objType "POLYLINE"))
      (progn
        (setq pList (get-polyline-vertices entData))
        (if pList
          (progn
            (setq wcs-points-for-check (mapcar 'car pList))
            (if (is-wcs-polyline-clockwise-p wcs-points-for-check)
              (progn
                (princ (strcat "
Info: Polyline " entHandle " is clockwise. Reversing."))
                (setq pList (reverse-polyline-data pList)))))))
      (setq pList (get-other-object-vertices entData objType)))

    (if (and pList (not (member nil pList)))
      (foreach pointAndBulge pList
        (setq wcsPoint (car pointAndBulge))
        (setq currentBulgeValue (cadr pointAndBulge))
        (setq pointCount (1+ pointCount))
        (setq ucsPoint (trans wcsPoint 0 1))
        (setq relX (- (car ucsPoint) (car base-point-ucs)))
        (setq relY (- (cadr ucsPoint) (cadr base-point-ucs)))
        (setq relZ (- (caddr ucsPoint) (caddr base-point-ucs)))
        (setq ptXM (/ relX 1000.0))
        (setq ptYM (/ relY 1000.0))
        (setq ptZM (/ relZ 1000.0))
        (write-line
          (strcat
            (itoa pointCount) ","
            (rtos relX 2 8) "," (rtos relY 2 8) "," (rtos relZ 2 8) ","
            (rtos currentBulgeValue 2 8) ","
            (rtos ptXM 2 8) "," (rtos ptYM 2 8) "," (rtos ptZM 2 8) ","
            objType "," entHandle "," entName
          )
          obj
        ))
      (princ (strcat "
Warning: Could not extract valid coordinates from object " entHandle " (" objType "). Skipping.
"))))

  (close obj)
  (alert (strcat "Relative coordinates (mm/m) and object info were written to " outFile "."))
  (princ)
)

(princ "
ExportPointsToCSV.lsp loaded. Command: ExportPointsToCSV")
(princ)
