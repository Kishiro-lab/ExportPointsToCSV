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

;; The default is kept in AutoCAD's environment so it survives reloads/restarts.
(setq *defaultReportName* (getenv "ExportPointsToCSV_DefaultReport"))

;;; ================================================================
;;; Ryokuchi Manager folder integration
;;; ================================================================

(defun path-join (left right)
  (if (= (substr left (strlen left) 1) "\\")
    (strcat left right)
    (strcat left "\\" right))
)

(defun read-text-file (path / file line result)
  (setq result "")
  (if (setq file (if (= (getvar "LISPSYS") 0)
                  (open path "r")
                  (open path "r" "utf8")))
    (progn
      (while (setq line (read-line file))
        (setq result (strcat result line "\n")))
      (close file)
      result)
    nil)
)

(defun string-replace-all (new old text / position)
  (setq position 0)
  (while (setq position (vl-string-search old text position))
    (setq text (vl-string-subst new old text position))
    (setq position (+ position (strlen new))))
  text
)

;;; Reads the string value of a simple JSON property. This is sufficient for
;;; Ryokuchi Manager's generated config.json (paths contain escaped backslashes).
(defun json-string-value (json property / key keyPos colonPos tail endPos value)
  (setq key (strcat "\"" property "\""))
  (if (and json (setq keyPos (vl-string-search key json)))
    (if (setq colonPos (vl-string-search ":" json (+ keyPos (strlen key))))
      (progn
        (setq tail (vl-string-left-trim " \t\r\n" (substr json (+ colonPos 2))))
        (if (and (= (substr tail 1 1) "\"")
                 (setq endPos (vl-string-search "\"" tail 1)))
          (progn
            (setq value (substr tail 2 (1- endPos)))
            (setq value (string-replace-all "\\" "\\\\" value))
            (string-replace-all "/" "\\/" value))))))
)

(defun ryokuchi-config-path (/ overridePath localPath legacyPath)
  (setq overridePath (getenv "RYOKUCHI_CONFIG_DIR"))
  (setq localPath
    (path-join (path-join (getenv "LOCALAPPDATA") "RyokuchiManager") "config.json"))
  (setq legacyPath
    (path-join (path-join (getenv "APPDATA") "RyokuchiManager") "config.json"))
  (cond
    ((and overridePath (findfile (path-join overridePath "config.json")))
     (path-join overridePath "config.json"))
    ((findfile localPath) localPath)
    ((findfile legacyPath) legacyPath)
    (t nil))
)

(defun ryokuchi-root-directory (/ configPath configText)
  (if (setq configPath (ryokuchi-config-path))
    (progn
      (setq configText (read-text-file configPath))
      (json-string-value configText "ryokuchi_root_directory")))
)

(defun report-root-directory (/ root diagrams legacy)
  (if (setq root (ryokuchi-root-directory))
    (progn
      (setq diagrams (path-join root "diagrams"))
      (setq legacy (path-join root "求積図"))
      (cond
        ((vl-file-directory-p diagrams) diagrams)
        ((vl-file-directory-p legacy) legacy)
        (t diagrams))))
)

(defun report-names (/ reportRoot entries names entry)
  (setq names nil)
  (if (and (setq reportRoot (report-root-directory))
           (vl-file-directory-p reportRoot))
    (progn
      (setq entries (vl-directory-files reportRoot nil -1))
      (foreach entry entries
        (if (and (/= entry ".") (/= entry "..")
                 (vl-file-directory-p (path-join reportRoot entry)))
          (setq names (cons entry names))))
      (vl-sort names '(lambda (a b) (< (strcase a) (strcase b))))))
)

(defun report-number (name names / index found item)
  (setq index 1 found nil)
  (foreach item names
    (if (= item name) (setq found index))
    (setq index (1+ index)))
  found
)

(defun report-default-number (preferredName names / number)
  (cond
    ((setq number (report-number preferredName names)) number)
    ((setq number (report-number *defaultReportName* names)) number)
    (t 1))
)

(defun choose-report (promptText names preferredName / defaultNo index choice name)
  (if names
    (progn
      (setq defaultNo (report-default-number preferredName names))
      (princ "\nRegistered report folders:")
      (setq index 1)
      (foreach name names
        (princ (strcat "\n  " (itoa index) ": " name
                       (if (= index defaultNo) "  [default]" "")))
        (setq index (1+ index)))
      (initget 6)
      (setq choice
        (getint (strcat "\n" promptText " <" (itoa defaultNo) ">: ")))
      (if (null choice) (setq choice defaultNo))
      (if (<= choice (length names))
        (nth (1- choice) names)
        (progn (alert "The selected report number does not exist.") nil)))
    (progn
      (alert
        "No report folders were found. Check Ryokuchi Manager's root setting and register a report first.")
      nil))
)

(defun report-csv-directory (reportName / csvDir)
  (setq csvDir
    (path-join (path-join (report-root-directory) reportName) "csv"))
  (if (not (vl-file-directory-p csvDir)) (vl-mkdir csvDir))
  csvDir
)

(defun c:SetDefaultCSVReport (/ reportName)
  (vl-load-com)
  (if (setq reportName (choose-report "Select the default report number" (report-names) nil))
    (progn
      (setq *defaultReportName* reportName)
      (setenv "ExportPointsToCSV_DefaultReport" reportName)
      (princ (strcat "\nDefault CSV report: " reportName))))
  (princ)
)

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
                                            ; Variables for report destination
                                            initialDir selectedReport configPath preferredReport names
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
  
  ;; Choose the Ryokuchi Manager report. Enter accepts the displayed default.
  (if (setq configPath (ryokuchi-config-path))
    (setq preferredReport
      (json-string-value (read-text-file configPath) "ui_agreement_report_name")))
  (setq names (report-names))
  (setq selectedReport (choose-report "Select the destination report number" names preferredReport))
  (if (null selectedReport)
    (progn (alert "Destination report not selected. Aborting.") (exit)))
  (if (and (null *defaultReportName*) (not (member preferredReport names)))
    (progn
      (setq *defaultReportName* selectedReport)
      (setenv "ExportPointsToCSV_DefaultReport" selectedReport)))
  (setq initialDir (report-csv-directory selectedReport))
  
  ;; initialDirの末尾にパス区切り文字を追加
  ;; 例: "C:\\Users\\Desktop" -> "C:\\Users\\Desktop\\"
  (if (not (= (substr initialDir (strlen initialDir) 1) "\\"))
      (setq initialDir (strcat initialDir "\\")))

  (setq outFile (getfiled "Save CSV (relative coords from new base point)"
                          (strcat initialDir defaultFileName) "csv" 1))

  (if (null outFile)
    (progn (alert "File not selected. Aborting.") (exit)))
  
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
ExportPointsToCSV.lsp v1.0.0 loaded. Commands: ExportPointsToCSV, SetDefaultCSVReport")
(princ)
