;; ts_them.lsp - bang chi tiet, tim vat lieu, cot vat lieu tren cay. Nap tu ts_tab.lsp.
;; Chi sua model khi chon tren bang chi tiet. KHONG tu luu model.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors.

(in-package :ts-tools)
(use-package :oli)
(setq *ts-them* nil)

;; ---------------------------------------------------------------- xem thong tin ngay trong Creo

;; ty trong goc, g/cm3
(defun ts-tt-dens (p)
  (let ((d (ts-goi "SD-INQ-PART-DENSITY" p :contents)))
    (if (and (numberp d) (> d 0) (< d 1)) (format nil "~,2F g/cm3" (* d 1000)) (ts-vn "(chưa đặt)"))))

;; "/May/Cum A/Cum B/Chi tiet" -> "May > Cum A > Cum B"
(defun ts-tt-cum (p)
  (let ((s (ts-goi "SD-INQ-OBJ-PATHNAME" p)) (l nil) (i 0) (j nil) (out ""))
    (when (stringp s)
      (loop
        (setq j (position #\/ s :start i))
        (when (> (or j (length s)) i) (push (subseq s i j) l))
        (when (null j) (return))
        (setq i (+ j 1)))
      (dolist (x (reverse (cdr l)))
        (setq out (if (equal out "") x (concatenate 'string out " > " x)))))
    (if (equal out "") "-" out)))

;; con la chi tiet, cum hoac thung chua; bo qua mat phang ve va cac thu khac
(defun ts-con (o)
  (remove-if-not #'(lambda (k) (or (sd-inq-part-p k) (sd-inq-assembly-p k) (sd-inq-container-p k)))
                 (sd-inq-obj-children o)))

;; so luong trong ca phien: moi ban dung chung noi dung tinh la 1
(defun ts-tt-dem (id o)
  (cond ((sd-inq-part-p o) (if (equal (sd-inq-obj-contents-sysid o) id) 1 0))
        (t (let ((n 0)) (dolist (k (ts-con o)) (setq n (+ n (ts-tt-dem id k)))) n))))
(defun ts-tt-sl (p)
  (format nil "~D" (ts-tt-dem (sd-inq-obj-contents-sysid p) (sd-pathname-to-obj "/"))))

(defun ts-mua-ngoai ()
  (let ((h (make-hash-table :test 'equal)) (line nil) (f nil) (file "@DIR@/mua_ngoai.txt"))
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-tach (string-right-trim (list (code-char 13)) line)))
          (when (>= (length f) 2) (setf (gethash (first f) h) (rest f))))))
    h))

;; ---- bang chi tiet: xem va sua ngay tren bang
(defvar *ts-tt-loai* nil)        ; loai vua chon trong phien nay: (ma loai)
(defvar *ts-tt-bang* nil)        ; bang phan loai cua phan mem

(defun ts-tt-tr (s) (if (equal s "") "-" s))
(defun ts-tt-gt (s) (if (or (null s) (equal s "-")) "" s))

;; danh sach chon: chua gan, cac muc san co, va muc dang dung neu khong co trong thu vien
(defun ts-tt-ds (ds cur)
  (cons (list "-" :label (ts-vn "(chưa gán)"))
        (if (or (equal cur "") (member cur ds :test #'equal)) ds (cons cur ds))))
(defun ts-tt-vl-ds (p) (ts-tt-ds (ts-vl-ten) (if p (ts-mat p) "")))
(defun ts-tt-xl-ds (loai i p) (ts-tt-ds (cddr (ts-xl-ds loai)) (if p (ts-xl p i) "")))

(defun ts-tt-loai (p)
  (let* ((id (sd-inq-obj-contents-sysid p)) (kb (ts-tkc-doc p "TKC_BOM" :LOAI))
         (m (if (equal kb "") (assoc id *ts-tt-loai* :test #'equal) (list id kb)))
         (b (if m nil (second (gethash id *ts-tt-bang*)))))
    (cond (m (second m)) ((or (equal b "GC") (equal b "KC") (equal b "MN") (equal b "SP")) b) (t "TU"))))

;; ghi 1 muc roi doc lai de chac la da vao model. Tra ve cau bao
(defun ts-tt-ghi (p muc gia-tri ty)
  (let* ((s (ts-tt-gt gia-tri)) (e9 nil) (ok nil))
    (cond ((null p) (ts-vn "Hãy bấm chọn chi tiết trước"))
          ((equal muc :loai)
           (with-open-file (f "@DIR@/phan_loai_creo.txt" :direction :output :if-exists :append
                              :if-does-not-exist :create :external-format :utf-8)
             (format f "~A~A~A~A~A~%" gia-tri (code-char 9) (sd-inq-obj-contents-sysid p)
                     (code-char 9) (sd-inq-obj-basename p)))
           (push (list (sd-inq-obj-contents-sysid p) gia-tri) *ts-tt-loai*)
           (ts-loai-model p gia-tri)
           (ts-vn "Đã ghi loại"))
          ((sd-inq-obj-contents-read-only-p p) (ts-vn "KHÔNG ghi được: chi tiết chỉ đọc"))
          (t
           (cond ((equal muc :vl)
                  (setq e9 (second (assoc s (ts-vl-doc) :test #'equal)))
                  (setq ok (if (equal s "") (ts-del-mat p) (ts-set-mat p s))))
                 ((equal muc :nhiet) (setq ok (ts-set-xl p s nil)))
                 (t (setq ok (ts-set-xl p nil s))))
           (cond ((not ok) (ts-vn "KHÔNG ghi được vào model"))
                 ((and (equal muc :vl) ty e9 (> e9 0) (not (ts-set-dens p e9)))
                  (ts-vn "Đã ghi vật liệu, chưa ghi được tỷ trọng"))
                 (t (when (equal muc :vl) (setq *ts-vl-cu* (if (equal s "") nil s)))
                    (ts-cay-moi)
                    (format nil "~A ~A" (ts-vn "Đã ghi:") (if (equal s "") (ts-vn "(chưa gán)") s))))))))

;; chua chon chi tiet hoac chi tiet chi doc: tra o ve dung gia tri trong model
(defun ts-tt-lai (p muc gia-tri)
  (cond ((null p) "-")
        ((not (sd-inq-obj-contents-read-only-p p)) gia-tri)
        ((equal muc :vl) (ts-tt-tr (ts-mat p)))
        (t (ts-tt-tr (ts-xl p muc)))))

;; bam OK: ghi not nhung muc tren bang con khac trong model
(defun ts-tt-ok (p vl nhiet bemat ty)
  (let ((loi nil) (s nil))
    (when p
      (dolist (m (list (list :vl vl (ts-mat p)) (list :nhiet nhiet (ts-xl p :NHIET))
                       (list :bemat bemat (ts-xl p :BEMAT))))
        (unless (equal (ts-tt-gt (second m)) (third m))
          (setq s (ts-tt-ghi p (first m) (second m) ty))
          (unless (equal (ts-tt-gt (second m))
                         (cond ((equal (first m) :vl) (ts-mat p))
                               ((equal (first m) :nhiet) (ts-xl p :NHIET))
                               (t (ts-xl p :BEMAT))))
            (push s loi)))))
    (when loi (ts-bao (first loi)))))

(sd-defdialog 'ts_thong_tin
  :dialog-title (ts-vn "TKC Bảng chi tiết")
  :toolbox-button nil
  :variables
  `((CHI_TIET :value-type :part :modifies nil :initial-value nil :initial-optional t
              :title ,(ts-vn "Chi tiết")
              :prompt-text ,(ts-vn "Bấm vào chi tiết để xem và sửa. Sửa xong bấm luôn chi tiết kế tiếp")
              :after-input
              (when chi_tiet
                (setq tt_ten (sd-inq-obj-basename chi_tiet))
                (setq tt_cum (ts-tt-cum chi_tiet))
                (setq tt_sl (ts-tt-sl chi_tiet))
                (sd-set-range 'vl_ct (ts-tt-vl-ds chi_tiet))
                (sd-set-range 'nhiet_ct (ts-tt-xl-ds "N" :NHIET chi_tiet))
                (sd-set-range 'bemat_ct (ts-tt-xl-ds "B" :BEMAT chi_tiet))
                (setq vl_ct (ts-tt-tr (ts-mat chi_tiet)))
                (setq nhiet_ct (ts-tt-tr (ts-xl chi_tiet :NHIET)))
                (setq bemat_ct (ts-tt-tr (ts-xl chi_tiet :BEMAT)))
                (setq loai_ct (ts-tt-loai chi_tiet))
                (setq tt_ty (ts-tt-dens chi_tiet))
                (setq tt_bv (ts-bv-cua chi_tiet))
                (setq tt_kq (if (sd-inq-obj-contents-read-only-p chi_tiet)
                                (ts-vn "Chi tiết chỉ đọc, không sửa được") ""))))
    ("-")
    (TT_TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Tên"))
    (TT_CUM :value-type :display-only :initial-value "" :title ,(ts-vn "Nằm ở"))
    (TT_SL :value-type :display-only :initial-value "" :title ,(ts-vn "Số lượng"))
    (TT_BV :value-type :display-only :initial-value "" :title ,(ts-vn "Bản vẽ đã có"))
    ("-")
    (LOAI_CT :range (("GC" :label ,(ts-vn "Gia công")) ("KC" :label ,(ts-vn "Kết cấu (kim loại tấm)")) ("MN" :label ,(ts-vn "Mua ngoài")) ("SP" :label ,(ts-vn "Sản phẩm (có sẵn)"))
                     ("TU" :label ,(ts-vn "Tự động theo tên")))
             :initial-value "TU"
             :title ,(ts-vn "Loại")
             :after-input (setq tt_kq (ts-tt-ghi chi_tiet :loai loai_ct nil)))
    (VL_CT :range ,(ts-tt-vl-ds nil) :initial-value "-"
           :title ,(ts-vn "Vật liệu")
           :after-input (progn (setq tt_kq (ts-tt-ghi chi_tiet :vl vl_ct ty_co))
                               (setq vl_ct (ts-tt-lai chi_tiet :vl vl_ct))
                               (when chi_tiet (setq tt_ty (ts-tt-dens chi_tiet)))))
    (NHIET_CT :range ,(ts-tt-xl-ds "N" :NHIET nil) :initial-value "-"
              :title ,(ts-vn "Xử lý vật liệu")
              :after-input (progn (setq tt_kq (ts-tt-ghi chi_tiet :nhiet nhiet_ct nil))
                                  (setq nhiet_ct (ts-tt-lai chi_tiet :NHIET nhiet_ct))))
    (BEMAT_CT :range ,(ts-tt-xl-ds "B" :BEMAT nil) :initial-value "-"
              :title ,(ts-vn "Xử lý bề mặt")
              :after-input (progn (setq tt_kq (ts-tt-ghi chi_tiet :bemat bemat_ct nil))
                                  (setq bemat_ct (ts-tt-lai chi_tiet :BEMAT bemat_ct))))
    (TT_TY :value-type :display-only :initial-value "" :title ,(ts-vn "Tỷ trọng"))
    (TY_CO :value-type :boolean :initial-value t :title ,(ts-vn "Đổi tỷ trọng theo vật liệu"))
    ("-")
    (TT_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả")))
  :after-initialization
  '(progn
     (setq *ts-tt-bang* (ts-mua-ngoai))
     (ts-bv-nap)
     (sd-set-range 'vl_ct (ts-tt-vl-ds nil))
     (sd-set-range 'nhiet_ct (ts-tt-xl-ds "N" :NHIET nil))
     (sd-set-range 'bemat_ct (ts-tt-xl-ds "B" :BEMAT nil)))
  :prompt-variable 'chi_tiet
  :ok-action
  '(ts-tt-ok chi_tiet vl_ct nhiet_ct bemat_ct ty_co))

(push :tt *ts-them*)

;; ---------------------------------------------------------------- loai cum: lap rap, chi han, han roi gia cong
(defun ts-cum-nhom (vl)          ; nhom vat lieu han duoc voi nhau; nil neu khong ro
  (let ((s (string-upcase vl)))
    (flet ((co (l) (some #'(lambda (x) (eql (search x s) 0)) l)))
      (cond ((co '("SUS" "INOX" "STS")) :inox)
            ((co '("SS4" "S45" "S50" "SPH" "SPC" "SPCC" "Q235" "Q345" "CT3" "STK" "STKR" "SM4" "SECC" "SGCC" "A36")) :thep)
            ((co '("A5" "A6" "A1" "AL5" "AL6")) :nhom)
            (t nil)))))
;; goi y: co hang mua ngoai hoac cum lap ben trong -> lap rap; moi chi tiet cung nhom vat lieu han duoc -> han
(defun ts-cum-goi (o bang)
  (let ((n 0) (nhom nil) (kq "H") (g nil))
    (dolist (k (ts-con o))
      (setq n (+ n 1))
      (cond ((sd-inq-part-p k)
             (setq g (ts-cum-nhom (ts-mat k)))
             (cond ((equal (first (gethash (sd-inq-obj-contents-sysid k) bang)) "1") (setq kq "L"))
                   ((equal kq "L") nil)
                   ((null g) (setq kq ""))
                   ((null nhom) (setq nhom g))
                   ((not (eq nhom g)) (setq kq "L"))))
            ((equal (ts-cum-loai k) "L") (setq kq "L"))
            ((equal kq "L") nil)
            ((equal (ts-cum-loai k) "") (setq kq (if (equal (ts-cum-goi k bang) "L") "L" (if (equal (ts-cum-goi k bang) "H") kq ""))))))
    (if (< n 2) "" kq)))
(defun ts-cum-ten (l)
  (cond ((equal l "L") (ts-vn "Lắp ráp")) ((equal l "H") (ts-vn "Chỉ hàn"))
        ((equal l "G") (ts-vn "Hàn rồi gia công")) (t (ts-vn "chưa rõ"))))
(defun ts-cum-can (l)
  (cond ((equal l "L") (ts-vn "1 tờ: bản lắp")) ((equal l "H") (ts-vn "1 tờ: bản tổng hàn"))
        ((equal l "G") (ts-vn "2 tờ: tổng hàn và gia công sau hàn")) (t "-")))
(defun ts-cum-dem (id o)
  (let ((n (if (equal (sd-inq-obj-contents-sysid o) id) 1 0)))
    (dolist (k (ts-con o)) (unless (sd-inq-part-p k) (setq n (+ n (ts-cum-dem id k)))))
    n))

;; ban ve da biet cua chi tiet hoac cum: phan mem ghi so_ban_ve.txt moi lan mo In PDF, Danh so
(defvar *ts-bv-bang* nil)
(defun ts-bv-nap ()
  (let ((line nil) (f nil) (file "@DIR@/so_ban_ve.txt"))
    (setq *ts-bv-bang* (make-hash-table :test 'equal))
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-tach (string-right-trim (list (code-char 13)) line)))
          (when (= (length f) 8) (push f (gethash (third f) *ts-bv-bang*))))))
    ;; to dang mo trong Creo nay ma chua kip ghi vao file
    (when (and (fboundp 'ts-kt-owner0) (find-symbol "SD-AM-INQ-ALL-SHEETS" "OLI") (fboundp (find-symbol "SD-AM-INQ-ALL-SHEETS" "OLI")))
      (dolist (s (ts-goi "SD-AM-INQ-ALL-SHEETS"))
        (let* ((o (funcall 'ts-kt-owner0 s)) (id (if o (sd-inq-obj-contents-sysid o) nil)))
          (when (and id (null (gethash id *ts-bv-bang*))) (push (list (ts-vn "đang mở") (format nil "~A" (ts-goi "SD-AM-INQ-NAME" s)) id) (gethash id *ts-bv-bang*))))))))
(defun ts-bv-cua (o)
  (let ((l (reverse (gethash (sd-inq-obj-contents-sysid o) *ts-bv-bang*))) (s ""))
    (if (null l) (ts-vn "Chưa có")
      (progn
        (dolist (x l) (setq s (format nil "~A~A~A ~A (~A)" s (if (equal s "") "" "; ") (ts-vn "Tờ") (second x) (first x))))
        s))))

(sd-defdialog 'ts_loai_cum
  :dialog-title (ts-vn "TKC Loại cụm")
  :toolbox-button nil
  :variables
  `((CUM_CT :value-type :assembly :modifies nil :initial-value nil :initial-optional t
            :title ,(ts-vn "Cụm")
            :prompt-text ,(ts-vn "Bấm vào cụm trên cây hoặc trên 3D. Chọn loại xong bấm luôn cụm kế tiếp")
            :after-input
            (when cum_ct
              (setq cu_ten (sd-inq-obj-basename cum_ct))
              (setq cu_sl (format nil "~D" (ts-cum-dem (sd-inq-obj-contents-sysid cum_ct) (sd-pathname-to-obj "/"))))
              (setq cu_goi (ts-cum-ten (ts-cum-goi cum_ct *ts-tt-bang*)))
              (setq cu_bv (ts-bv-cua cum_ct))
              (setq cu_loai (ts-tt-tr (ts-cum-loai cum_ct)))
              (setq cu_can (ts-cum-can cu_loai))
              (setq cu_kq (if (sd-inq-obj-contents-read-only-p cum_ct) (ts-vn "Cụm chỉ đọc, không sửa được") ""))))
    ("-")
    (CU_TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Tên"))
    (CU_SL :value-type :display-only :initial-value "" :title ,(ts-vn "Số lượng"))
    (CU_GOI :value-type :display-only :initial-value "" :title ,(ts-vn "Gợi ý"))
    ("-")
    (CU_LOAI :range (("-" :label ,(ts-vn "(chưa chọn)")) ("L" :label ,(ts-vn "Lắp ráp"))
                     ("H" :label ,(ts-vn "Chỉ hàn")) ("G" :label ,(ts-vn "Hàn rồi gia công")))
             :initial-value "-"
             :title ,(ts-vn "Loại cụm")
             :after-input
             (cond ((null cum_ct) (setq cu_loai "-") (setq cu_kq (ts-vn "Hãy bấm chọn cụm trước")))
                   ((ts-set-cum cum_ct (ts-tt-gt cu_loai))
                    (setq cu_can (ts-cum-can cu_loai))
                    (setq cu_kq (ts-vn "Đã ghi vào model")))
                   (t (setq cu_loai (ts-tt-tr (ts-cum-loai cum_ct)))
                      (setq cu_kq (ts-vn "KHÔNG ghi được vào model")))))
    (CU_CAN :value-type :display-only :initial-value "-" :title ,(ts-vn "Bản vẽ cần có"))
    (CU_BV :value-type :display-only :initial-value "" :title ,(ts-vn "Bản vẽ đã có"))
    ("-")
    (CU_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả")))
  :after-initialization
  '(progn (setq *ts-tt-bang* (ts-mua-ngoai)) (ts-bv-nap))
  :prompt-variable 'cum_ct
  :ok-action
  '(progn t))
(push :cum *ts-them*)

;; ---------------------------------------------------------------- 3D la goc: so ban ve luu trong model
(defvar *ts-cay-ma* nil)         ; ma cua lan bam nut
(defvar *ts-cay-id* nil)
(defvar *ts-b3-o* nil)
(defvar *ts-cay-ct* nil)         ; cac chi tiet cua lan bam nut, de do hinh tim ban Copy

;; moi noi dung ghi 1 lan: A3 cum, P3 chi tiet, O3 cac con (co lap lai de dem), D3 dinh
(defun ts-cay-di (o s roi)
  (let ((id (sd-inq-obj-contents-sysid o)) (tab (code-char 9)) (ro (if (sd-inq-obj-contents-read-only-p o) 1 0)) (l nil))
    (unless (gethash id roi)
      (setf (gethash id roi) t)
      (when (and (fboundp 'ts-bom-kb) (member (funcall 'ts-bom-kb o :LOAI) '("MN" "SP") :test #'equal)) (format s "M3~A~A~%" tab id)) ; da khai la hang mua
      (when (sd-inq-part-p o) (push o *ts-cay-ct*))
      (if (sd-inq-part-p o)
          (format s "P3~A~A~A~A~A~A~A~A~A~A~A~D~%" tab id tab (sd-inq-obj-basename o) tab (ts-mat o)
                  tab (ts-tkc-doc o "TKC_SO" :SO) tab (ts-tkc-doc o "TKC_SO" :GOC) tab ro)
        (progn
          (format s "A3~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~D~%" tab id tab (sd-inq-obj-basename o) tab (ts-cum-loai o)
                  tab (ts-tkc-doc o "TKC_SO" :SO) tab (ts-tkc-doc o "TKC_SO" :GOC)
                  tab (ts-tkc-doc o "TKC_GOC" :MA) tab (ts-tkc-doc o "TKC_GOC" :TEN) tab ro)
          (setq l (ts-con o))
          (format s "O3~A~A~A~{~A~^|~}~%" tab id tab (mapcar #'sd-inq-obj-contents-sysid l))
          (dolist (k l) (ts-cay-di k s roi)))))))
(defun ts-cay-tin (s ba)         ; ba = t: bam tu 3D, tu dat ma lan bam
  (let ((roi (make-hash-table :test #'equal)) (tab (code-char 9)))
    (setq *ts-cay-ct* nil)
    (when ba
      (setq *ts-cay-ma* (format nil "~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
      (format s "H~A~A~A~A~A~%" tab *ts-cay-ma* tab tab tab))
    (dolist (o (ts-con (sd-pathname-to-obj "/")))
      (unless (sd-inq-part-p o) (format s "D3~A~A~%" tab (sd-inq-obj-contents-sysid o)))
      (ts-cay-di o s roi))))

;; v: cac dong (R3 id ma ten) (C id loai) (S3 id so goc). Tra ve cac ma khong ghi duoc
(defun ts-cay-ghi (v)
  (let ((h (make-hash-table :test #'equal)) (roi (make-hash-table :test #'equal)) (hong nil))
    (dolist (x v)
      (when (member (first x) '("R3" "C" "S3") :test #'equal) (push x (gethash (second x) h))))
    (labels ((di (o)
               (let ((id (sd-inq-obj-contents-sysid o)))
                 (unless (gethash id roi)
                   (setf (gethash id roi) t)
                   (dolist (x (gethash id h))
                     (unless (cond ((equal (first x) "C") (or (equal (ts-cum-loai o) (third x)) (ts-set-cum o (third x))))
                                   ((equal (first x) "R3") (ts-tkc-ghi o "TKC_GOC" :MA (third x) :TEN (fourth x)))
                                   (t (ts-tkc-ghi o "TKC_SO" :SO (third x) :GOC (fourth x))))
                       (pushnew id hong :test #'equal)))
                   (unless (sd-inq-part-p o) (dolist (k (ts-con o)) (di k)))))))
      (when (> (hash-table-count h) 0)
        (dolist (o (ts-con (sd-pathname-to-obj "/"))) (di o))))
    hong))

;; do the tich, dien tich chi tiet co ma nam trong hinh_viec.txt (toi da 8 giay) de phan mem tim ban Copy giong het
(defun ts-cay-hinh-tinh (x)      ; x: (ma-viec . cac ma-3D)
  (let ((tab (code-char 9)) (t0 (get-universal-time)) (v nil) (a nil) (id nil))
    (with-open-file (s "@DIR@/hinh_kq.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
      (format s "~A~A~%" (car x) tab)
      (dolist (o *ts-cay-ct*)
        (setq id (sd-inq-obj-contents-sysid o))
        (when (and (member id (cdr x) :test #'equal) (< (- (get-universal-time) t0) 8))
          (setq *ts-b3-o* o)
          (setq v (ts-b3-do '(get_vol_prop :for_part :part *ts-b3-o* :volume)) a (if v (ts-b3-do '(get_vol_prop :for_part :part *ts-b3-o* :area)) nil))
          (when (and v a) (format s "V~A~A~A~,3F~A~,3F~%" tab id tab (coerce v 'double-float) tab (coerce a 'double-float)))))
      (setq *ts-b3-o* nil)
      (format s "HET~%"))
    nil))
(defun ts-cay-hinh ()
  (let ((l nil) (ds nil) (f "@DIR@/hinh_viec.txt"))
    (when (and *ts-cay-ma* (fboundp 'ts-b3-do) (probe-file f))
      (with-open-file (s f :direction :input :external-format :utf-8)
        (setq l (ts-tach (read-line s nil "")))
        (loop (let ((q (read-line s nil nil))) (when (or (null q) (equal q "HET")) (return)) (push q ds))))
      (when (equal (first l) *ts-cay-ma*)
        (delete-file f)
        (unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))
        (unless *ts-vc-id* (ts-viec-dat "HINH" (list (cons "hinh" (cons (second l) ds))) #'ts-cay-hinh-tinh nil))))))

(defun ts-cay-bat ()
  (let ((out nil) (l nil) (f "@DIR@/cay_viec.txt"))
    (when (and *ts-cay-ma* (probe-file f))
      (with-open-file (s f :direction :input :external-format :utf-8)
        (loop (setq l (read-line s nil nil)) (when (or (null l) (equal l "HET")) (return)) (push (ts-tach l) out)))
      (setq out (nreverse out))
      (when (and l (equal (first (first out)) *ts-cay-ma*))
        (delete-file f)
        (setq *ts-cay-id* (second (first out)) *ts-cay-ma* nil)
        (unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))
        (ts-viec-dat "CAY" (list (cons "3D" out))
                     #'(lambda (v)
                         (let ((hong (ts-cay-ghi v)) (tab (code-char 9)))
                           (when (fboundp 'ts-nk-chup) (funcall 'ts-nk-chup "SO" 0))
                           (with-open-file (s "@DIR@/cay_kq.txt" :direction :output :if-exists :supersede
                                              :if-does-not-exist :create :external-format :utf-8)
                             (format s "~A~AXONG~%" *ts-cay-id* tab)
                             (dolist (x hong) (format s "W~A~A~%" tab x))
                             (format s "HET~%"))
                           nil))
                     nil)))))
(push :cay3 *ts-them*)

;; ---------------------------------------------------------------- tim va lam noi chi tiet theo vat lieu
;; Chi lam noi tam thoi va an, hien tren man hinh. Khong doi mau, khong sua model
(defvar *ts-tim-ds* nil)         ; (chi-tiet vat-lieu nhiet be-mat mua-ngoai)
(defvar *ts-tim-biet* nil)       ; phan mem da phan loai model nay chua
(defvar *ts-hien-cu* nil)        ; (khung-nhin cac-vat-dang-hien) truoc khi chi hien ket qua

(defun ts-tim-gom (o h)
  (if (sd-inq-part-p o)
      (let ((m (first (gethash (sd-inq-obj-contents-sysid o) h))))
        (when m (setq *ts-tim-biet* t))
        (push (list o (ts-mat o) (ts-xl o :NHIET) (ts-xl o :BEMAT) (equal m "1")) *ts-tim-ds*))
    (dolist (k (ts-con o)) (ts-tim-gom k h))))

(defun ts-tim-nap ()
  (setq *ts-tim-ds* nil *ts-tim-biet* nil)
  (ts-tim-gom (sd-pathname-to-obj "/") (ts-mua-ngoai))
  (setq *ts-tim-ds* (nreverse *ts-tim-ds*)))

(defun ts-tim-o (x theo)
  (cond ((equal theo "N") (third x)) ((equal theo "B") (fourth x)) (t (second x))))

(defun ts-tim-loc (theo bo-mua)
  (remove-if #'(lambda (x) (and bo-mua (fifth x) (equal (ts-tim-o x theo) ""))) *ts-tim-ds*))

;; danh sach de chon, kem so chi tiet; "chua gan" dung dau
(defun ts-tim-muc (theo bo-mua)
  (let ((l nil) (c nil))
    (dolist (x (ts-tim-loc theo bo-mua))
      (setq c (assoc (ts-tim-o x theo) l :test #'equal))
      (if c (setf (second c) (+ (second c) 1)) (push (list (ts-tim-o x theo) 1) l)))
    (setq l (sort l #'(lambda (a b) (string< (first a) (first b)))))
    (if l
        (mapcar #'(lambda (a)
                    (list (if (equal (first a) "") "-" (first a)) :label
                          (format nil "~A  (~D)" (if (equal (first a) "") (ts-vn "Chưa gán") (first a)) (second a))))
                l)
      (list (list "-" :label (ts-vn "Chưa gán  (0)"))))))

(defun ts-tim-tim (theo muc bo-mua)
  (let ((v (if (equal muc "-") "" muc)) (out nil))
    (dolist (x (ts-tim-loc theo bo-mua))
      (when (equal (ts-tim-o x theo) v) (push (first x) out)))
    (nreverse out)))

(defun ts-tim-chu (l theo muc)
  (format nil "~D ~A, ~D ~A~A" (length l) (ts-vn "chi tiết") (length (ts-gop l)) (ts-vn "loại")
          (if (and (equal muc "-") (not (equal theo "N")) (not (equal theo "B")) (not *ts-tim-biet*))
              (ts-vn " (gồm cả hàng mua ngoài)") "")))

(defun ts-dl-dung (vp l bo)
  (and (sd-inq-vp-drawlist-member-p vp (first l))
       (or (null bo) (not (sd-inq-vp-drawlist-member-p vp bo)))))

;; thu tung cach goi, cach nao Creo lam dung thi dung lai
(defun ts-dl-dat (vp l bo)
  (or (progn (sd-call-cmds (set_vp_drawlist vp :without-wp l) :failure nil) (ts-dl-dung vp l bo))
      (progn (sd-call-cmds (set_vp_drawlist vp l) :failure nil) (ts-dl-dung vp l bo))
      (progn (sd-call-cmds (set_vp_drawlist vp :without-wp l :ok) :failure nil) (ts-dl-dung vp l bo))))

(defun ts-tim-chay (l khi)
  (let ((vp (sd-inq-current-vp)))
    (cond ((equal khi "NOI") nil)
          ((equal khi "HET")
           (cond ((null *ts-hien-cu*) (ts-bao (ts-vn "Chưa ẩn chi tiết nào nên không có gì để hiện lại.")))
                 ((ts-dl-dat (first *ts-hien-cu*) (second *ts-hien-cu*) nil) (setq *ts-hien-cu* nil))
                 (t (ts-bao (ts-vn "Không hiện lại được. Hãy bấm chuột phải trong cây cấu trúc, chọn thêm tất cả vào Drawlist.")))))
          ((null l) (ts-bao (ts-vn "Không có chi tiết nào để hiện.")))
          ((null vp) (ts-bao (ts-vn "Không thấy khung nhìn 3D.")))
          ((sd-inq-vp-drawlist-locked-p vp) (ts-bao (ts-vn "Khung nhìn đang khoá Drawlist nên không ẩn được chi tiết khác.")))
          (t
           (let ((cu (sd-inq-vp-drawlist-objects vp))
                 (bo (first (find-if #'(lambda (x) (not (member (first x) l :test #'equal))) *ts-tim-ds*))))
             (if (ts-dl-dat vp l bo)
                 (unless *ts-hien-cu* (setq *ts-hien-cu* (list vp cu)))
               (ts-bao (ts-vn "Creo không cho ẩn các chi tiết khác bằng lệnh này."))))))))

(sd-defdialog 'ts_tim_vl
  :dialog-title (ts-vn "TKC Tìm vật liệu")
  :toolbox-button nil
  :variables
  `((THEO :range (("V" :label ,(ts-vn "Vật liệu"))
                  ("N" :label ,(ts-vn "Xử lý vật liệu"))
                  ("B" :label ,(ts-vn "Xử lý bề mặt")))
          :title ,(ts-vn "Tìm theo")
          :initial-value "V"
          :after-input
          (let ((m (ts-tim-muc theo bo_mua)))
            (sd-set-range 'muc m)
            (setq muc (first (first m)))
            (setq thay (ts-tim-tim theo muc bo_mua))
            (setq kq (ts-tim-chu thay theo muc))))
    (MUC :range (("-" :label ,(ts-vn "Chưa gán")))
         :title ,(ts-vn "Loại")
         :initial-value "-"
         :after-input
         (progn
           (setq thay (ts-tim-tim theo muc bo_mua))
           (setq kq (ts-tim-chu thay theo muc))))
    (BO_MUA :value-type :boolean
            :initial-value t
            :title ,(ts-vn "Bỏ hàng mua ngoài")
            :after-input
            (let ((m (ts-tim-muc theo bo_mua)))
              (sd-set-range 'muc m)
              (unless (assoc muc m :test #'equal) (setq muc (first (first m))))
              (setq thay (ts-tim-tim theo muc bo_mua))
              (setq kq (ts-tim-chu thay theo muc))))
    ("-")
    (KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Tìm thấy"))
    ;; mau hong tim, giu noi trong luc hop thoai con mo
    (THAY :value-type :part :multiple-items t :modifies nil :initial-value nil :initial-optional t
          :persistent-highlight t :color 16711935
          :title ,(ts-vn "Đang làm nổi")
          :prompt-text ,(ts-vn "Các chi tiết tìm thấy đang nổi trên 3D"))
    ("-")
    (KHI :range (("NOI" :label ,(ts-vn "Đóng, không ẩn gì"))
                 ("CHI" :label ,(ts-vn "Chỉ hiện các chi tiết này"))
                 ("HET" :label ,(ts-vn "Hiện lại như cũ")))
         :title ,(ts-vn "Bấm OK thì")
         :initial-value "NOI"))
  :after-initialization
  '(let ((m nil))
     (ts-tim-nap)
     (setq m (ts-tim-muc theo bo_mua))
     (sd-set-range 'muc m)
     (setq muc (first (first m)))
     (setq thay (ts-tim-tim theo muc bo_mua))
     (setq kq (ts-tim-chu thay theo muc))
     (setq khi (if *ts-hien-cu* "HET" "NOI")))
  :ok-action
  '(ts-tim-chay thay khi))
(push :tim *ts-them*)

;; ---- cot khai bao canh ten chi tiet trong cay cau truc: noi dung cot o ts_khai.lsp
(defvar *ts-cay-co* nil)         ; kieu hien thi TKC da khai bao
(defvar *ts-cay-bat* nil)        ; dang hien cot
(defvar *ts-cay-im* nil)         ; t: dang ghi nhieu cai, chua ve lai
(defun ts-cay-hien () nil)
;; bam lan 1: hien cot, bam lan 2: an cot
;; khong hop thoai nao cua TKC dang mo. (SD-CALL-ACTION-ACTIVE-P khong dung duoc: hop thoai dang mo no van bao ranh, da thu tren Creo that)
(defun ts-cay-ranh-p ()
  (not (or (ts-goi "SD-CALL-ACTION-ACTIVE-P") (some #'(lambda (x) (and (boundp x) (symbol-value x))) '(*ts-kb-mo* *ts-b3-dang*)))))
(defun ts-cay-doi ()
  (cond ((not (ts-cay-ranh-p)) (ts-bao (ts-vn "Hãy đóng hộp thoại đang mở rồi bấm lại.")))
        ((and *ts-cay-bat* (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P"))
         (ts-goi "SD-ACTIVATE-DETAIL-CONFIGURATION" nil)
         (setq *ts-cay-bat* nil))
        ((ts-cay-hien) (setq *ts-cay-bat* t))
        (t (ts-bao (ts-vn "Creo này không cho thêm cột vào cây cấu trúc.")))))

;; sau khi gan, xoa: ve lai cot neu dang hien
;; KHONG goi lenh ve cay o day: dang trong lenh ghi model, cac nut cua cay da cu, ep ve lai la Creo sap (gbrowser.dll).
;; o day chi danh dau, dong hop thoai xong moi ve lai mot lan (ts-cay-xa)
(defvar *ts-cay-cho* nil)
(defun ts-cay-moi () (setq *ts-cay-cho* t) (when (boundp '*ts-kb-luc*) (set '*ts-kb-luc* nil)) nil)
(defun ts-cay-xa ()              ; goi o cleanup-action cua hop thoai
  (when (and *ts-cay-cho* (ts-cay-ranh-p))
    (setq *ts-cay-cho* nil)
    (when (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P") (ts-goi "SD-BROWSER-EXEC-CMD" "parcel-gbrowser" :refresh-tree)))
  nil)
(push :cay *ts-them*)
