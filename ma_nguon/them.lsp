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
  (let* ((id (sd-inq-obj-contents-sysid p)) (m (assoc id *ts-tt-loai* :test #'equal))
         (b (if m nil (second (gethash id *ts-tt-bang*)))))
    (cond (m (second m)) ((or (equal b "GC") (equal b "MN")) b) (t "TU"))))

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
                (setq tt_kq (if (sd-inq-obj-contents-read-only-p chi_tiet)
                                (ts-vn "Chi tiết chỉ đọc, không sửa được") ""))))
    ("-")
    (TT_TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Tên"))
    (TT_CUM :value-type :display-only :initial-value "" :title ,(ts-vn "Nằm ở"))
    (TT_SL :value-type :display-only :initial-value "" :title ,(ts-vn "Số lượng"))
    ("-")
    (LOAI_CT :range (("GC" :label ,(ts-vn "Gia công")) ("MN" :label ,(ts-vn "Mua ngoài"))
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
     (sd-set-range 'vl_ct (ts-tt-vl-ds nil))
     (sd-set-range 'nhiet_ct (ts-tt-xl-ds "N" :NHIET nil))
     (sd-set-range 'bemat_ct (ts-tt-xl-ds "B" :BEMAT nil)))
  :prompt-variable 'chi_tiet
  :ok-action
  '(ts-tt-ok chi_tiet vl_ct nhiet_ct bemat_ct ty_co))

(push :tt *ts-them*)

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

;; ---- cot vat lieu canh ten chi tiet trong cay cau truc
(defun ts-cay-o (node viec)
  (let* ((d (ts-goi "BROWSERNODE-OBJPATH" node)) (p (if d (sd-pathname-to-obj d) nil)))
    (if (and p (sd-inq-part-p p)) (funcall viec p) "")))
(defun ts-cay-vl (node) (ts-cay-o node #'ts-mat))
(defun ts-cay-nhiet (node) (ts-cay-o node #'(lambda (p) (ts-xl p :NHIET))))
(defun ts-cay-bemat (node) (ts-cay-o node #'(lambda (p) (ts-xl p :BEMAT))))

(defvar *ts-cay-co* nil)         ; da khai bao kieu hien thi TKC
(defvar *ts-cay-bat* nil)        ; dang hien cot vat lieu

(defun ts-cay-khai ()
  (unless *ts-cay-co*
    (ts-goi "SD-CREATE-COLUMN-DEFINITION" :tkc-vat-lieu :title (ts-vn "Vật liệu") :display-fnc 'ts-cay-vl)
    (ts-goi "SD-CREATE-COLUMN-DEFINITION" :tkc-xu-ly :title (ts-vn "Xử lý vật liệu") :display-fnc 'ts-cay-nhiet)
    (ts-goi "SD-CREATE-COLUMN-DEFINITION" :tkc-be-mat :title (ts-vn "Xử lý bề mặt") :display-fnc 'ts-cay-bemat)
    (setq *ts-cay-co*
          (ts-goi "SD-CREATE-BROWSER-VIEW" "TKC" :title (ts-vn "TKC Vật liệu") :tree-config '(:instance-name)
                  :detail-config '(:tkc-vat-lieu :tkc-xu-ly :tkc-be-mat)
                  :activate-detail-configuration t)))
  *ts-cay-co*)

(defun ts-cay-hien ()
  (and (ts-cay-khai)
       (ts-goi "SD-SET-CURRENT-BROWSER-VIEW" "TKC")
       (progn (ts-goi "SD-ACTIVATE-DETAIL-CONFIGURATION" t) t)))

;; bam lan 1: hien cot, bam lan 2: an cot
(defun ts-cay-doi ()
  (cond ((and *ts-cay-bat* (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P"))
         (ts-goi "SD-ACTIVATE-DETAIL-CONFIGURATION" nil)
         (setq *ts-cay-bat* nil))
        ((ts-cay-hien) (setq *ts-cay-bat* t))
        (t (ts-bao (ts-vn "Creo này không cho thêm cột vào cây cấu trúc.")))))

;; sau khi gan, xoa: ve lai cot neu dang hien
(defun ts-cay-moi ()
  (when (and *ts-cay-bat* (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P"))
    (ts-cay-hien)))
(push :cay *ts-them*)

;; ---------------------------------------------------------------- 2D: thay khung ten, giu dung vi tri khung cu
(defun ts-k2-goc (sh)            ; (goc-duoi-trai goc-tren-phai) cua khung mot to
  (let* ((st (sd-am-inq-sheet sh)) (c (if st (ts-goi "SD-AM-SHEET-STRUCT-CORNERS" st) nil)))
    (if (and (listp c) (= (length c) 2) (first c) (second c)) c nil)))
(defun ts-k2-tam (c) (sd-vec-scale (sd-vec-add (first c) (second c)) 0.5))
(defun ts-k2-cheo (c) (sd-vec-length (sd-vec-subtract (second c) (first c))))

(defun ts-k2-duoi-p (duoi ten)
  (let ((n (length ten)) (m (length duoi)))
    (and (>= n m) (equal duoi (subseq ten (- n m))))))

(defun ts-k2-ghi (&rest a)       ; nhat ky de tim loi
  (with-open-file (s "@DIR@/khung_log.txt" :direction :output :if-exists :append :if-does-not-exist :create)
    (format s "~{~A ~}~%" a)))

(defun ts-k2-so (p) (if (gpnt2d-p p) (format nil "(~,2F ~,2F)" (gpnt2d_x p) (gpnt2d_y p)) (format nil "~A" p)))

;; tam trung binh cua cac hinh chieu tren to; nil neu khong doc duoc
(defun ts-k2-hinh (sh)
  (let* ((st (sd-am-inq-sheet sh)) (x 0.0) (y 0.0) (n 0) (o nil) (vs nil))
    (dolist (v (if st (ts-goi "SD-AM-SHEET-STRUCT-VIEWS" st) nil))
      (setq vs (ts-goi "SD-AM-INQ-VIEW" v))
      (setq o (if vs (ts-goi "SD-AM-VIEW-STRUCT-OFFSET" vs) nil))
      (when (gpnt2d-p o) (setq x (+ x (gpnt2d_x o)) y (+ y (gpnt2d_y o)) n (+ n 1))))
    (if (> n 0) (make-gpnt2d :x (/ x n) :y (/ y n)) nil)))

;; tam mot chieu: a b la hai mep, w la co that, h la vi tri hinh (hoac nil)
(defun ts-k2-truc (a b w h)
  (let ((t1 (+ a (/ w 2.0))) (t2 (- b (/ w 2.0))))
    (cond ((< (abs (- (- b a) w)) 3.0) (/ (+ a b) 2.0))
          ((null h) t2)
          ((< (abs (- t1 h)) (abs (- t2 h))) t1)
          (t t2))))

;; (duoi tam) cua khung cu. Khung cu co the lan diem an o xa nen phai doi chieu voi co giay.
(defun ts-k2-cu (c h)
  (let* ((x1 (gpnt2d_x (first c))) (y1 (gpnt2d_y (first c))) (x2 (gpnt2d_x (second c))) (y2 (gpnt2d_y (second c)))
         (r (- x2 x1)) (g (- y2 y1)) (kq nil) (k 0) (d 0))
    (dolist (z '(("A3" 420.0 297.0) ("A4" 297.0 210.0)))
      (setq d (+ (if (< (abs (- r (second z))) 3.0) 1 0) (if (< (abs (- g (third z))) 3.0) 1 0)))
      (when (and (> d k) (> r (- (second z) 3.0)) (> g (- (third z) 3.0)))
        (setq k d)
        (setq kq (list (first z)
                       (make-gpnt2d :x (ts-k2-truc x1 x2 (second z) (if h (gpnt2d_x h) nil))
                                    :y (ts-k2-truc y1 y2 (third z) (if h (gpnt2d_y h) nil)))))))
    (or kq (list (if (< (ts-k2-cheo c) 440) "A4" "A3") (ts-k2-tam c)))))

(defun ts-k2-ngoai-p (h tam duoi)     ; hinh nam ngoai khung cu
  (let ((w (if (equal duoi "A4") 148.5 210.0)) (g (if (equal duoi "A4") 105.0 148.5)))
    (or (> (abs (- (gpnt2d_x h) (gpnt2d_x tam))) w) (> (abs (- (gpnt2d_y h) (gpnt2d_y tam))) g))))

(defun ts-k2-chon (ten duoi)
  (if (not (equal ten "TU")) ten
    (find-if #'(lambda (k) (ts-k2-duoi-p duoi k)) *ts-khung-da*)))

;; ---- chep file khung sang vi tri moi, lam theo byte de giu nguyen chu co dau
(defun ts-k2-dong-doc (s)        ; mot dong (danh sach byte), nil khi het file
  (let ((b (read-byte s nil nil)) (l nil))
    (if (null b) nil
      (loop
        (when (or (null b) (= b 10)) (return (cons 0 (nreverse l))))
        (unless (= b 13) (push b l))
        (setq b (read-byte s nil nil))))))
(defun ts-k2-chu (l) (map 'string #'code-char l))
(defun ts-k2-gia (l)
  (let ((*read-default-float-format* 'long-float)) (float (read-from-string (ts-k2-chu l)) 1.0L0)))
(defun ts-k2-byte (v) (map 'list #'char-code (string-trim " " (format nil "~,7F" v))))
(defun ts-k2-ra (l s) (dolist (b l) (write-byte b s)) (write-byte 13 s) (write-byte 10 s))

(defun ts-k2-doc-tam (file)      ; tam khung ghi trong dau file
  (let ((l nil) (o nil) (i 0) (v nil))
    (with-open-file (s file :direction :input :element-type '(unsigned-byte 8))
      (loop
        (setq l (ts-k2-dong-doc s))
        (when (or (null l) (> i 17)) (return nil))
        (cond (o (when (and (>= i 13) (<= i 16)) (push (ts-k2-gia (cdr l)) v)) (setq i (+ i 1)))
              ((equal (ts-k2-chu (cdr l)) "#~3") (setq o t)))))
    (setq v (nreverse v))
    (make-gpnt2d :x (/ (+ (first v) (second v)) 2) :y (/ (+ (third v) (fourth v)) 2))))

(defun ts-k2-chep (file ra dx dy)
  (let ((l nil) (kieu nil) (i 0) (n 0) (dau nil) (d nil))
    (with-open-file (s file :direction :input :element-type '(unsigned-byte 8))
      (with-open-file (r ra :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (loop
          (setq l (ts-k2-dong-doc s))
          (when (null l) (return t))
          (setq l (cdr l) d nil)
          (cond ((and l (cdr l) (= (first l) 35) (= (second l) 126))
                 (setq i 0 kieu nil dau (equal (ts-k2-chu l) "#~3")))
                ((and l (cdr l) (null (cddr l)) (= (first l) 124) (= (second l) 126)) (setq i 0 kieu nil))
                (dau (cond ((or (= i 13) (= i 14)) (setq d dx)) ((or (= i 15) (= i 16)) (setq d dy)))
                     (setq i (+ i 1)))
                (t
                 (cond ((= i 0) (setq kieu (if (< (length l) 6) (ts-k2-chu l) "")))
                       ((equal kieu "P") (cond ((= i 2) (setq d dx)) ((= i 3) (setq d dy))))
                       ((equal kieu "ASSE")
                        (cond ((= i 2) (setq n (round (ts-k2-gia l))))
                              ((and (> i 2) (= i (+ n 7))) (setq d dx))
                              ((and (> i 2) (= i (+ n 8))) (setq d dy))))
                       ((equal kieu "TEX")
                        (cond ((= i 6) (setq n (round (ts-k2-gia l))))
                              ((and (> i 6) (= i (+ n 10))) (setq d dx))
                              ((and (> i 6) (= i (+ n 13))) (setq d dy)))))
                 (setq i (+ i 1))))
          (ts-k2-ra (if d (ts-k2-byte (+ (ts-k2-gia l) d)) l) r))))))

(defun ts-k2-san (moi tam so)       ; khung moi da dat san dung cho; tra ve ten de goi, nil neu khong co file
  (let ((f (cdr (assoc moi *ts-khung-file* :test #'equal))) (c nil) (lan (if (equal (cdr (assoc so *ts-k2-lan* :test #'equal)) "A") "B" "A"))
        (ten nil) (ra nil))
    (if (or (null f) (null (probe-file f))) nil
      (progn
        ;; hai ten thay phien nhau, de Creo khong bo qua khi thay lai cung mot to
        (setq *ts-k2-lan* (cons (cons so lan) *ts-k2-lan*))
        (setq ten (format nil "TKC dat san ~A" lan) ra (format nil "@DIR@/khung/dat_san_~A.mi" lan))
        (setq c (ts-k2-doc-tam f))
        (ts-k2-chep f ra (- (gpnt2d_x tam) (gpnt2d_x c)) (- (gpnt2d_y tam) (gpnt2d_y c)))
        (unless (member lan *ts-k2-dk* :test #'equal)
          (ts-kt-docu "DOCU-REGISTER-FRAME" :ui-name ten :wm-name "" :file ra :default nil)
          (push lan *ts-k2-dk*))
        ten))))

(defun ts-k2-lech (sh tam)       ; khoang lech, nil neu khong doc duoc khung
  (let ((c (ts-k2-goc sh)))
    (if c (sd-vec-length (sd-vec-subtract (ts-k2-tam c) tam)) nil)))

(defun ts-k2-mot (sh ten)        ; nil: xong; chuoi: vi sao khong duoc
  (let* ((so (sd-am-inq-name sh)) (c (ts-k2-goc sh)) (h (if c (ts-k2-hinh sh) nil))
         (cu (if c (ts-k2-cu c h) nil)) (duoi (first cu)) (tam (second cu))
         (moi (if c (ts-k2-chon ten duoi) nil)) (sai nil) (goi nil) (d nil) (kq nil))
    (ts-k2-ghi "@BAN@ to" so "cu" (if c (ts-k2-so (first c)) nil) (if c (ts-k2-so (second c)) nil) "hinh" (ts-k2-so h) "khung" cu "moi" moi)
    (cond ((null c) (ts-vn "không có khung"))
          ((null moi) (ts-vn "không có khung cùng cỡ"))
          (t
           (when (and h (ts-k2-ngoai-p h tam duoi)) (setq sai t tam h))
           (setq goi (or (ts-k2-san moi tam so) moi))
           (sd-call-cmds (am_current_sheet so) :failure nil)
           (setq kq (sd-call-cmds (am_sheet_resize :sheet so :frame-type goi) :success t :failure nil))
           (unless kq
             (setq kq (sd-call-cmds (am_sheet_prop :the_sheet sh :frame-type goi) :success t :failure nil)))
           (setq d (ts-k2-lech sh tam))
           (ts-k2-ghi "  dich" (ts-k2-so tam) "goi" goi "kq" kq "lech" d "goc" (mapcar #'ts-k2-so (ts-k2-goc sh)) (ts-goi "SD-AM-ERRORS" :get_last))
           (when (and kq d (> d 3.0))
             (sd-call-cmds (am_frame_move tam) :failure nil)
             (setq d (ts-k2-lech sh tam))
             (ts-k2-ghi "  doi: lech" d (ts-goi "SD-AM-ERRORS" :get_last)))
           (cond ((null kq) (ts-vn "Creo không đổi được khung"))
                 ((null d) (ts-vn "mất khung, hãy Undo"))
                 ((> d 3.0) (ts-vn "đã thay nhưng lệch vị trí"))
                 (sai (ts-vn "đã thay, đặt theo các hình vì khung cũ nằm sai chỗ, hãy xem lại vị trí"))
                 (t nil))))))

(defun ts-k2-mot-ten (so ten)    ; tim lai to theo ten, vi co the vua tam dung
  (let ((sh (find-if #'(lambda (s) (equal (sd-am-inq-name s) so)) (sd-am-inq-all-sheets))))
    (if sh (ts-k2-mot sh ten) (ts-vn "không còn tờ này"))))

(defun ts-k2-bao (kq)
  (let ((loi (remove-if #'(lambda (x) (null (second x))) kq)))
    (ts-bao (format nil "~A ~D ~A~{~%~A~}" (ts-vn "Đã thay khung") (- (length kq) (length loi)) (ts-vn "tờ.")
                    (mapcar #'(lambda (x) (format nil "~A ~A: ~A" (ts-vn "Tờ") (first x) (second x))) loi)))))

(defun ts-k2-chay (ten het)
  (let ((cu (sd-am-inq-curr-sheet)) (ve nil))
    (cond ((null cu) (ts-bao (ts-vn "Hãy mở bản vẽ trước.")))
          ((and het (not (eq :yes (ts-goi "SD-DISPLAY-QUESTION"
                                          (format nil "~A ~D ~A" (ts-vn "Khung của cả") (length (sd-am-inq-all-sheets))
                                                  (ts-vn "tờ trong bản vẽ này sẽ được thay. Bạn có chắc không?"))
                                          :title (ts-vn "TKC Xác nhận thay khung mọi tờ")
                                          :push-1 (ts-vn "Thay mọi tờ") :push-2 (ts-vn "Không")))))
           nil)
          (t
           (setq ve (sd-am-inq-name cu))
           (ts-viec-dat "THAY"
                        (mapcar #'(lambda (s) (cons (format nil "~A" (sd-am-inq-name s)) (sd-am-inq-name s)))
                                (if het (sd-am-inq-all-sheets) (list cu)))
                        #'(lambda (so) (ts-k2-mot-ten so ten))
                        #'(lambda (kq huy cua)
                            (unless (or huy (equal ve (sd-am-inq-name (sd-am-inq-curr-sheet))))
                              (sd-call-cmds (am_current_sheet ve) :failure nil))
                            (unless cua (ts-k2-bao kq))))
           (ts-viec-chay)))))

(defun ts-k2-ds ()
  (cons (list "TU" :label (ts-vn "Theo cỡ khung cũ (A3, A4)"))
        (mapcar #'(lambda (k) (list k :label k)) (reverse *ts-khung-da*))))

(sd-defdialog 'ts_thay_khung
  :dialog-title (ts-vn "TKC Thay khung tên")
  :toolbox-button nil
  :variables
  `((KHUNG_MOI :range ,(ts-k2-ds) :initial-value "TU" :title ,(ts-vn "Khung mới"))
    (MOI_TO :value-type :boolean :initial-value nil :title ,(ts-vn "Thay cho mọi tờ")))
  :after-initialization
  '(sd-set-range 'khung_moi (ts-k2-ds))
  :ok-action
  '(ts-k2-chay khung_moi moi_to))
(push :khung2d *ts-them*)
