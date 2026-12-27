;; ts_them.lsp - cac nut xem va tim trong Creo. Nap tu ts_tab.lsp. Chi doc, khong sua model.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors.

(in-package :ts-tools)
(use-package :oli)
(setq *ts-them* nil)

;; ---------------------------------------------------------------- xem thong tin ngay trong Creo. Chi doc, khong sua model

(defun ts-tt-chu (s) (if (or (null s) (equal s "")) (ts-vn "(chưa gán)") s))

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

;; ten, cum, so luong, vat lieu, xu ly vat lieu, xu ly be mat, ty trong
(defun ts-tt-doc (p)
  (if p
      (list (sd-inq-obj-basename p) (ts-tt-cum p) (ts-tt-sl p) (ts-tt-chu (ts-mat p))
            (ts-tt-chu (ts-xl p :NHIET)) (ts-tt-chu (ts-xl p :BEMAT)) (ts-tt-dens p))
    (list "" "" "" "" "" "" "")))

(sd-defdialog 'ts_thong_tin
  :dialog-title (ts-vn "TKC Thông tin chi tiết")
  :toolbox-button nil
  :variables
  `((CHI_TIET :value-type :part :modifies nil :initial-value nil
              :title ,(ts-vn "Chi tiết")
              :prompt-text ,(ts-vn "Bấm vào chi tiết trên 3D hoặc trong cây để xem vật liệu")
              :after-input
              (let ((l (ts-tt-doc chi_tiet)))
                (setq tt_ten (first l))
                (setq tt_cum (second l))
                (setq tt_sl (third l))
                (setq tt_vl (fourth l))
                (setq tt_nhiet (fifth l))
                (setq tt_bemat (sixth l))
                (setq tt_ty (seventh l))))
    ("-")
    (TT_TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Tên"))
    (TT_CUM :value-type :display-only :initial-value "" :title ,(ts-vn "Nằm ở"))
    (TT_SL :value-type :display-only :initial-value "" :title ,(ts-vn "Số lượng"))
    ("-")
    (TT_VL :value-type :display-only :initial-value "" :title ,(ts-vn "Vật liệu"))
    (TT_NHIET :value-type :display-only :initial-value "" :title ,(ts-vn "Xử lý vật liệu"))
    (TT_BEMAT :value-type :display-only :initial-value "" :title ,(ts-vn "Xử lý bề mặt"))
    (TT_TY :value-type :display-only :initial-value "" :title ,(ts-vn "Tỷ trọng")))
  :prompt-variable 'chi_tiet)
(push :tt *ts-them*)

;; ---------------------------------------------------------------- tim va lam noi chi tiet theo vat lieu
;; Chi lam noi tam thoi va an, hien tren man hinh. Khong doi mau, khong sua model
(defvar *ts-tim-ds* nil)         ; (chi-tiet vat-lieu nhiet be-mat mua-ngoai)
(defvar *ts-tim-biet* nil)       ; phan mem da phan loai model nay chua
(defvar *ts-hien-cu* nil)        ; (khung-nhin cac-vat-dang-hien) truoc khi chi hien ket qua

(defun ts-mua-ngoai ()
  (let ((h (make-hash-table :test 'equal)) (line nil) (f nil) (file "@DIR@/mua_ngoai.txt"))
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-tach (string-right-trim (list (code-char 13)) line)))
          (when (= (length f) 2) (setf (gethash (first f) h) (second f))))))
    h))

(defun ts-tim-gom (o h)
  (if (sd-inq-part-p o)
      (let ((m (gethash (sd-inq-obj-contents-sysid o) h)))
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
