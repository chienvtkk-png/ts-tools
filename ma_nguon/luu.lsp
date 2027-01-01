;; ts_luu.lsp - Luu ban moi: luu ca 3D va ban ve 2D cua cum vao dung thu muc cu, ten noi so tiep (Ten-09 -> Ten-10).
;; Khong bao gio ghi de file cu. Noi luu nho theo tung cum trong luu_model.txt. Can ts_tab.lsp, ts_nhom.lsp
(in-package :ts-tools)

(defvar *ts-lu-o* nil)
(defvar *ts-lu-f* nil)
(defun ts-lu-dong (f)            ; doc file utf-8 thanh cac dong da tach cot
  (let ((l nil) (x nil))
    (when (probe-file f)
      (with-open-file (s f :direction :input :external-format :utf-8)
        (loop (setq x (read-line s nil nil)) (when (null x) (return))
              (when (and (> (length x) 0) (= (char-code (char x 0)) 65279)) (setq x (subseq x 1)))
              (push (ts-tach (string-right-trim (list (code-char 13)) x)) l))))
    (nreverse l)))
(defun ts-lu-xuoi (s)            ; duong dan kieu Creo: gach xuoi, khong gach cuoi
  (string-right-trim "/" (substitute #\/ #\\ s)))
(defun ts-lu-goc (o)             ; cum tren cung chua o
  (let ((p (sd-inq-parent-obj o)) (r (sd-pathname-to-obj "/")))
    (loop (when (or (null p) (ts-lu-bang p r)) (return o)) (setq o p p (sd-inq-parent-obj o)))))
(defun ts-lu-bang (a b) (equal (sd-inq-obj-pathname a) (sd-inq-obj-pathname b)))
(defun ts-lu-tren ()             ; moi thu o cap cao nhat
  (remove-if-not #'(lambda (x) (or (sd-inq-part-p x) (sd-inq-assembly-p x) (sd-inq-container-p x))) (sd-inq-obj-children (sd-pathname-to-obj "/"))))
(defun ts-lu-cum ()              ; cum can luu: cum duy nhat dang mo (khong ke chi tiet roi), hoac cum dang lam
  (let* ((l (ts-lu-tren)) (k (remove-if #'sd-inq-part-p l)) (c (ts-goi "SD-INQ-CURR-PART")))
    (cond ((= (length l) 1) (first l)) ((= (length k) 1) (first k)) ((and c l) (ts-lu-goc c)) (t nil))))

;; ---- ten noi so
(defun ts-lu-tach (n)            ; "Ten-09" -> ("Ten-" 9 2); khong co so cuoi -> (n nil 0)
  (let ((i (length n)))
    (loop (when (or (= i 0) (not (digit-char-p (char n (- i 1))))) (return)) (setq i (- i 1)))
    (if (and (< i (length n)) (> i 0) (<= (- (length n) i) 3) (find (char n (- i 1)) "-_ .")) (list (subseq n 0 i) (parse-integer n :start i) (- (length n) i)) (list n nil 0))))
(defun ts-lu-file (dir)          ; cac file .bdl trong thu muc: (ten ngay)
  (mapcar #'(lambda (p) (list (pathname-name p) (or (file-write-date p) 0))) (directory (format nil "~A/*.bdl" dir))))
(defun ts-lu-tiep (dir ten)      ; ten ban tiep theo cua ho ten nay
  (let* ((a (ts-lu-tach ten)) (g (if (second a) (first a) (format nil "~A-" ten))) (m (or (second a) 0)) (w (max 2 (third a))))
    (dolist (f (ts-lu-file dir))
      (let ((b (ts-lu-tach (first f)))) (when (and (second b) (string-equal (first b) g)) (setq m (max m (second b)) w (max w (third b))))))
    (format nil "~A~V,'0D" g w (+ m 1))))
(defun ts-lu-moi-nhat (dir)
  (let ((m nil)) (dolist (f (ts-lu-file dir)) (when (or (null m) (> (second f) (second m))) (setq m f))) (first m)))

;; ---- noi luu da nho
(defun ts-lu-khoa (o) (ts-bom-goc-ten (sd-inq-obj-basename o)))
(defun ts-lu-nho (o)             ; (thu-muc ten) hoac nil
  (let ((x (find-if #'(lambda (l) (and (>= (length l) 3) (equal (first l) (ts-lu-khoa o)))) (ts-lu-dong "@DIR@/luu_model.txt"))))
    (if x (list (second x) (third x)) nil)))
(defun ts-lu-ghi (o dir ten)
  (let ((l (remove-if #'(lambda (x) (or (< (length x) 3) (equal (first x) (ts-lu-khoa o)))) (ts-lu-dong "@DIR@/luu_model.txt"))) (tab (code-char 9)))
    (with-open-file (s "@DIR@/luu_model.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
      (dolist (x (cons (list (ts-lu-khoa o) dir ten) l)) (format s "~A~A~A~A~A~%" (first x) tab (second x) tab (third x))))))
(defun ts-lu-du-an (o)           ; thu muc du an da khai trong phan mem
  (let* ((l (ts-lu-dong "@DIR@/du_an.txt")) (m (find-if #'(lambda (x) (and (equal (first x) "M") (equal (second x) (ts-lu-khoa o)))) l))
         (d (if m (find-if #'(lambda (x) (and (equal (first x) "D") (equal (second x) (third m)))) l) nil)))
    (if d (ts-lu-xuoi (third d)) nil)))
(defun ts-lu-goi-y (o)           ; (thu-muc ten-moi da-nho)
  (let ((n (ts-lu-nho o)))
    (if (and n (ts-lu-co-dir (first n))) (list (first n) (ts-lu-tiep (first n) (second n)) t)
      (let ((d (or (ts-lu-du-an o) (ts-lu-xuoi (or (ts-goi "SD-GET-CURRENT-WORKING-DIRECTORY") "")))))
        (list d (ts-lu-tiep d (or (ts-lu-moi-nhat d) (ts-lu-khoa o))) nil)))))
(defun ts-lu-co-dir (d) (and d (> (length d) 2) (or (probe-file (format nil "~A/" d)) (directory (format nil "~A/*" d))) t))

;; ---- luu. Tra ve cau bao loi hoac nil
(defun ts-lu-lam (o dir ten)
  ;; may dang dung giua chung sau khi Chay may: tra moi cum ve goc roi moi luu
  (when (and (fboundp 'ts-cm-ve-nha) (boundp '*ts-cm-nha*) (symbol-value '*ts-cm-nha*)) (funcall 'ts-cm-ve-nha))
  (let ((f (format nil "~A/~A.bdl" dir ten)))
    (cond ((find-if #'(lambda (c) (find c "\\/:*?\"<>|")) ten) (ts-vn "Tên file không được có các ký tự \\ / : * ? < > |"))
          ((equal ten "") (ts-vn "Hãy gõ tên file."))
          ((not (ts-lu-co-dir dir)) (format nil "~A ~A" (ts-vn "Không thấy thư mục:") dir))
          ((probe-file f) (format nil "~A ~A" (ts-vn "Đã có file này nên không ghi đè:") f))
          (t (setq *ts-lu-o* o *ts-lu-f* f *ts-nh-loi* "")
             (let ((c (and (find-package "DOCU") (find-symbol "AM_SAVE_BUNDLE" "DOCU")))) (if c (ts-nh-do (list c :partassy '*ts-lu-o* :fname '*ts-lu-f*)) (setq *ts-nh-loi* (ts-vn "Phần Annotation chưa bật."))))
             (if (probe-file f) (progn (ts-lu-ghi o dir ten) nil)
               (format nil "~A ~A" (ts-vn "Creo không lưu được.") *ts-nh-loi*))))))
;; ---- nut bam: da nho cho luu thi luu thang; chua nho thi hoi mot lan.
;; Creo chi cho luu tu trong mot hop thoai (goi thang tu nut thi bao Illegal call), nen nut chay ts_luu_moi complete
(defun ts-lu-xong (o)
  (when (fboundp 'ts-nk-chup) (funcall 'ts-nk-chup "LUU" 6)) ; ghi nhat ky thay doi, file da luu xong roi
  (let ((n (ts-lu-nho o)) (r (remove-if-not #'sd-inq-part-p (remove-if #'(lambda (x) (ts-lu-bang x o)) (ts-lu-tren)))))
    (ts-bao (format nil "~A ~A.bdl~%~A~A" (ts-vn "Đã lưu:") (second n) (first n)
                    (if r (format nil "~%~A ~A~{, ~A~}~A" (ts-vn "Chưa lưu vì nằm ngoài cụm:") (sd-inq-obj-basename (first r)) (mapcar #'sd-inq-obj-basename (subseq r 1 (min 5 (length r)))) (if (> (length r) 5) "..." "")) "")))))
(defun ts-lu-nut ()
  (let* ((o (ts-lu-cum)) (g (if o (ts-lu-goi-y o) nil)))
    (cond ((null o) (ts-bao (ts-vn "Đang mở nhiều cụm. Hãy bấm đúp vào một chi tiết của cụm cần lưu rồi bấm lại.")))
          ((third g) (let ((e (ts-lu-lam o (first g) (second g)))) (if e (ts-bao e) (ts-lu-xong o))))
          (t (ts-goi "SD-PUT-BUFFER" "ts_luu_cho")))))
(sd-defdialog 'ts_luu_moi :dialog-title (ts-vn "TKC Lưu bản mới") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để lưu"))) :ok-action '(ts-lu-nut))
(sd-defdialog 'ts_luu_cho
  :dialog-title (ts-vn "TKC Lưu bản mới")
  :toolbox-button nil
  :variables
  `((L_CUM :value-type :part-assembly :modifies nil :initial-value (ts-lu-cum) :title ,(ts-vn "Cụm") :prompt-text ,(ts-vn "Bấm cụm cần lưu")
           :after-input (let ((g (ts-lu-goi-y l_cum))) (setq l_muc (first g) l_ten (second g))))
    (L_MUC :value-type :string :initial-value (let ((o (ts-lu-cum))) (if o (first (ts-lu-goi-y o)) "")) :title ,(ts-vn "Thư mục"))
    (L_TEN :value-type :string :initial-value (let ((o (ts-lu-cum))) (if o (second (ts-lu-goi-y o)) "")) :title ,(ts-vn "Tên file")))
  :ok-action
  '(let ((e (ts-lu-lam l_cum (ts-lu-xuoi l_muc) l_ten))) (if e (ts-bao e) (ts-lu-xong l_cum))))
(push :luu *ts-them*)
