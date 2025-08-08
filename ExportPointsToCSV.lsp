(defun c:ExportPointsToCSV (/ outFile selSet objType pList obj ent pointCount entData ptX ptY ptZ
                                            ucsPoint ; trans関数によるUCS変換後の点
                                            ptXM ptYM ptZM ; メートル単位の座標
                                            entHandle entName vlaObj
                                            currentBulgeValue ; 現在の点の膨らみ値
                                           )
  ;; VL-拡張関数をロードする
  (vl-load-com)

  ;; CSVファイル名とパスを設定
  (setq outFile (getfiled "CSVファイルを保存 (UCS座標)" (getvar "dwgprefix") "csv" 1))

  ;; ファイルが選択されなかった場合は終了
  (if (null outFile)
    (progn
      (alert "ファイルが選択されませんでした。処理を中断します。")
      (exit)
    )
  )

  ;; ユーザーにオブジェクトを選択させる
  (princ "\nUCSの座標を抽出するオブジェクトを選択してください。")
  (setq selSet (ssget))

  ;; オブジェクトが選択されなかった場合は終了
  (if (null selSet)
    (progn
      (alert "オブジェクトが選択されませんでした。処理を中断します。")
      (exit)
    )
  )

  ;; CSVファイルを開く
  (setq obj (open outFile "w"))

  ;; ヘッダー行を書き込む - Bulge列を追加
  (write-line "No.,X(mm),Y(mm),Z(mm),Bulge,X(m),Y(m),Z(m),Type,Handle,EntityName" obj)

  ;; 選択セット内の各オブジェクトを処理
  (setq pointCount 0)
  (setq i -1) ; 選択セットのインデックス用
  (while (< (setq i (1+ i)) (sslength selSet))
    (setq ent (ssname selSet i)) ; 選択セットからエンティティ名を取得
    (setq entData (entget ent)) ; エンティティのデータリストを取得
    (setq objType (cdr (assoc 0 entData))) ; オブジェクトタイプを取得
    (setq entHandle (cdr (assoc 5 entData))) ; オブジェクトのハンドルを取得 (グループコード5)

    ;; エンティティ名 (VLAオブジェクト名) を取得
    (setq entName "") ; デフォルトは空文字列
    (setq vlaObj (vlax-ename->vla-object ent)) ; VLAオブジェクトに変換
    (if (and vlaObj (vlax-property-available-p vlaObj 'ObjectName))
      (setq entName (vlax-get-property vlaObj 'ObjectName))
    )

    (setq pList nil) ; 点のリストを初期化 (各エンティティごとにリセット)

    (cond
      ((= objType "LINE")
       (setq start_pt (cdr (assoc 10 entData)))
       (setq end_pt (cdr (assoc 11 entData)))
       (if (and (listp start_pt) (listp end_pt)) ; 座標がリストであることを確認
         (setq pList (list (list start_pt 0.0) (list end_pt 0.0))) ; 点と膨らみ0.0のペアで格納
         (princ (strcat "\n警告: LINEオブジェクト " entHandle " の開始点または終了点が見つからないか、不正です。スキップします。\n"))
       )
      )
      ((or (= objType "CIRCLE") (= objType "ARC") (= objType "POINT") (= objType "INSERT"))
       (setq center_pt (cdr (assoc 10 entData)))
       (if (listp center_pt) ; 座標がリストであることを確認
         (setq pList (list (list center_pt 0.0))) ; 点と膨らみ0.0のペアで格納
         (princ (strcat "\n警告: " objType "オブジェクト " entHandle " の中心点/挿入点が見つからないか、不正です。スキップします。\n"))
       )
      )
      ((or (= objType "LWPOLYLINE") (= objType "POLYLINE"))
       ;; get-polyline-vertices 関数内で nil チェックを行う
       (setq pList (get-polyline-vertices entData))
       (if (not pList)
         (princ (strcat "\n警告: " objType "オブジェクト " entHandle " の頂点が見つかりません。スキップします。\n"))
       )
      )
    )

    ;; 取得したWCS座標の点をUCS座標に変換し、メートル単位に変換してCSVに書き込む
    ;; pListが空ではなく、かつ nil を含まないことを確認
    (if (and pList (not (member nil pList)))
      (foreach pointAndBulge pList ; pListの要素は (wcs_point bulge_value) の形式
        (setq wcsPoint (car pointAndBulge)) ; 実際のWCS座標点
        (setq currentBulgeValue (cadr pointAndBulge)) ; この点から始まるセグメントの膨らみ

        (setq pointCount (1+ pointCount))

        ;; WCS座標を現在のUCS座標に変換
        (setq ucsPoint (trans wcsPoint 0 1)) ; (trans 点 WCSからUCSへ)

        (setq ptX (car ucsPoint))
        (setq ptY (cadr ucsPoint))
        (setq ptZ (caddr ucsPoint))

        ;; ミリメートルからメートルに変換
        (setq ptXM (/ ptX 1000.0))
        (setq ptYM (/ ptY 1000.0))
        (setq ptZM (/ ptZ 1000.0))


        (write-line
          (strcat
            (itoa pointCount) ","
            (rtos ptX 2 8) "," ; UCSミリメートル X座標
            (rtos ptY 2 8) "," ; UCSミリメートル Y座標
            (rtos ptZ 2 8) "," ; UCSミリメートル Z座標
            (rtos currentBulgeValue 2 8) "," ; 膨らみ (新しい列)
            (rtos ptXM 2 8) "," ; UCSメートル X座標
            (rtos ptYM 2 8) "," ; UCSメートル Y座標
            (rtos ptZM 2 8) "," ; UCSメートル Z座標
            objType ","       ; オブジェクトタイプ
            entHandle ","     ; オブジェクトハンドル
            entName           ; エンティティ名 (最後にカンマなし)
          )
          obj
        )
      ) ; end foreach
      (progn
        ;; pListが空であるか、nilを含む場合
        (princ (strcat "\n警告: オブジェクト " entHandle " (" objType ") から有効な座標を抽出できませんでした。このオブジェクトはスキップされます。\n"))
      )
    ) ; end if pList
  ) ; end while

  ;; CSVファイルを閉じる
  (close obj)

  (alert (strcat "UCS座標(mm/m)とオブジェクト情報が " outFile " に書き出されました。"))
  (princ)
)

;; ポリラインの頂点と、その頂点から始まるセグメントの膨らみを取得するヘルパー関数
;; 戻り値: ((WCS点1 膨らみ1) (WCS点2 膨らみ2) ...) の形式のリスト
;; 膨らみがない場合は 0.0 が格納される
(defun get-polyline-vertices (entData / verticesWithBulge currentPoint currentBulge)
  (setq verticesWithBulge nil)
  (setq currentPoint nil)
  (setq currentBulge 0.0) ; デフォルトの膨らみ値

  ;; LWPOLYLINE の entData は (10 . point) と (42 . bulge) が交互に現れる
  (foreach item entData
    (cond
      ((= (car item) 10) ; グループコード10は頂点座標
       ;; 前の点があれば、それと前の膨らみを結果リストに追加
       (if (and currentPoint (listp currentPoint))
         (setq verticesWithBulge (cons (list currentPoint currentBulge) verticesWithBulge))
       )
       ;; 新しい点をセットし、膨らみはリセット
       (setq currentPoint (cdr item))
       (setq currentBulge 0.0) ; 次の膨らみが見つかるまでリセット
      )
      ((= (car item) 42) ; グループコード42は膨らみ
       (setq currentBulge (cdr item))
      )
    )
  )
  ;; ループ終了後に最後の点を追加
  (if (and currentPoint (listp currentPoint))
    (setq verticesWithBulge (cons (list currentPoint currentBulge) verticesWithBulge))
  )
  (reverse verticesWithBulge) ; 順序を元に戻す
)