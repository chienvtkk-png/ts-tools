;; ts_tab.lsp - tab TKC tren thanh cong cu cua Creo Elements/Direct Modeling 20.x
;; Nap luc khoi dong. Chi sua model khi bam OK trong hop thoai Gan vat lieu. KHONG tu luu model.
;; Chu trong (ts-vn "...") duoc phan mem doi sang ma #xxxx# khi chep, nen file nay toan ASCII.

(load "@DIR@/ts_chung.lsp")
(in-package :ts-tools)
(use-package :oli)

(defvar *ts-tab-ok* nil)
(defvar *ts-lib* nil)
(defvar *ts-vl-cu* nil)          ; vat lieu dung lan truoc

;; "G#e1#n" -> chu co dau
(defun ts-vn (s)
  (let ((out nil) (i 0) (j 0) (n (length s)))
    (loop
      (when (>= i n) (return))
      (if (char= (char s i) #\#)
          (progn
            (setq j (position #\# s :start (+ i 1)))
            (push (code-char (parse-integer s :start (+ i 1) :end j :radix 16)) out)
            (setq i (+ j 1)))
        (progn (push (char s i) out) (setq i (+ i 1)))))
    (coerce (nreverse out) 'string)))

;; Goi ham cua Creo theo ten; Creo khong co ham do thi bo qua
(defun ts-goi (name &rest args)
  (let ((f (find-symbol name "OLI")))
    (if (and f (fboundp f)) (apply f args) nil)))

(defun ts-bao (s) (ts-goi "SD-DISPLAY-MESSAGE" s))

;; ---------------------------------------------------------------- thu vien vat lieu
(defun ts-tach (line)
  (let ((out nil) (start 0) (pos nil) (tab (code-char 9)))
    (loop
      (setq pos (position tab line :start start))
      (push (subseq line start pos) out)
      (when (null pos) (return (nreverse out)))
      (setq start (+ pos 1)))))

;; "7.85" (g/cm3) -> 7850000 (1e-9 g/mm3); 0 neu khong hieu
(defun ts-e9 (s)
  (let ((v 0) (le nil) (n 0) (d nil))
    (dotimes (i (length s))
      (setq d (digit-char-p (char s i)))
      (cond ((and d (< n 6)) (setq v (+ (* v 10) d)) (when le (setq n (+ n 1))))
            (d nil)
            ((and (null le) (or (char= (char s i) #\.) (char= (char s i) #\,))) (setq le t))
            (t (return-from ts-e9 0))))
    (* v (expt 10 (- 6 n)))))

(defun ts-vl-doc ()
  (let ((l nil) (line nil) (f nil) (file "@DIR@/vat_lieu.txt"))
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (when (and (> (length line) 0) (= (char-code (char line 0)) 65279))
            (setq line (subseq line 1)))
          (setq f (ts-tach (string-right-trim (list (code-char 13)) line)))
          (when (and (>= (length f) 3) (> (length (first f)) 0))
            (push (list (first f) (ts-e9 (third f))) l)))))
    (if l (nreverse l) (list (list "SS400" 7850000)))))

(defun ts-vl-ten () (mapcar #'first (ts-vl-doc)))
(defun ts-vl-dau ()
  (if (member *ts-vl-cu* (ts-vl-ten) :test #'equal) *ts-vl-cu* (ts-ch-giu)))

;; ---------------------------------------------------------------- gan vat lieu, xu ly tren 3D
(defun ts-ch-giu () (ts-vn "(giữ nguyên)"))
(defun ts-ch-khong () (ts-vn "Không"))

;; loai: "N" xu ly vat lieu, "B" xu ly be mat
(defun ts-xl-ds (loai)
  (let ((l nil) (line nil) (f nil) (file "@DIR@/xu_ly.txt"))
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-tach (string-right-trim (list (code-char 13)) line)))
          (when (and (= (length f) 2) (equal (first f) loai)) (push (second f) l)))))
    (cons (ts-ch-giu) (cons (ts-ch-khong) (nreverse l)))))

(defun ts-vl-chon () (cons (ts-ch-giu) (ts-vl-ten)))
(defun ts-xl-gt (s) (cond ((equal s (ts-ch-giu)) nil) ((equal s (ts-ch-khong)) "") (t s)))

(defun ts-gan-3d-chay (parts mat with-dens nhiet bemat)
  (if (and (equal mat (ts-ch-giu)) (equal nhiet (ts-ch-giu)) (equal bemat (ts-ch-giu)))
      (ts-bao (ts-vn "Chưa chọn vật liệu hay xử lý nào nên không có gì thay đổi."))
      (ts-gan-3d-lam parts mat with-dens nhiet bemat)))

(defun ts-gan-3d-lam (parts mat with-dens nhiet bemat)
  (let ((e9 (second (assoc mat (ts-vl-doc) :test #'equal))) (ok 0) (loi nil)
        (giu (equal mat (ts-ch-giu))) (a (ts-xl-gt nhiet)) (b (ts-xl-gt bemat)))
    (dolist (p (ts-gop parts))
      (cond ((sd-inq-obj-contents-read-only-p p)
             (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "chỉ đọc")) loi))
            ((and (not giu) (not (ts-set-mat p mat)))
             (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "không ghi được vật liệu")) loi))
            ((and (or a b) (not (ts-set-xl p a b)))
             (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "không ghi được xử lý vật liệu, bề mặt")) loi))
            ((and (not giu) with-dens e9 (> e9 0) (not (ts-set-dens p e9)))
             (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "đã ghi vật liệu, chưa ghi được tỷ trọng")) loi))
            (t (setq ok (+ ok 1)))))
    (setq *ts-vl-cu* (if giu nil mat))
    (ts-cay-moi)
    (ts-bao (format nil "~A ~D ~A~%~A: ~A~%~A: ~A~%~A: ~A~{~%~A~}" (ts-vn "Đã gán") ok (ts-vn "chi tiết.")
                    (ts-vn "Vật liệu") mat (ts-vn "Xử lý vật liệu") nhiet (ts-vn "Xử lý bề mặt") bemat (nreverse loi)))))

(sd-defdialog 'ts_gan_3d
  :dialog-title (ts-vn "TKC Gán vật liệu")
  :toolbox-button nil
  :variables
  `((PARTS :value-type :part
           :multiple-items t
           :modifies nil
           :initial-value nil
           :title ,(ts-vn "Chi tiết")
           :prompt-text ,(ts-vn "Bấm chọn các chi tiết trên 3D hoặc trong cây cấu trúc"))
    (VAT_LIEU :range ,(ts-vl-chon)
              :title ,(ts-vn "Vật liệu"))
    (NHIET :range ,(ts-xl-ds "N")
           :title ,(ts-vn "Xử lý vật liệu"))
    (BE_MAT :range ,(ts-xl-ds "B")
            :title ,(ts-vn "Xử lý bề mặt"))
    (TYTRONG :value-type :boolean
             :title ,(ts-vn "Ghi cả tỷ trọng")
             :initial-value t))
  ;; doc lai thu vien moi lan mo hop thoai, chon san vat lieu lan truoc
  :after-initialization
  '(progn
     (sd-set-range 'vat_lieu (ts-vl-chon))
     (sd-set-range 'nhiet (ts-xl-ds "N"))
     (sd-set-range 'be_mat (ts-xl-ds "B"))
     (setq vat_lieu (ts-vl-dau))
     (setq nhiet (ts-ch-giu))
     (setq be_mat (ts-ch-giu)))
  :ok-action
  '(ts-gan-3d-chay parts vat_lieu tytrong nhiet be_mat))

;; ---------------------------------------------------------------- xoa vat lieu
(defun ts-gop (parts)
  ;; moi noi dung chi lam 1 lan
  (let ((seen nil) (out nil) (id nil))
    (dolist (p parts)
      (setq id (sd-inq-obj-contents-sysid p))
      (unless (member id seen :test #'equal) (push id seen) (push p out)))
    (nreverse out)))

(defun ts-xoa-vl-chay (parts)
  (let ((ok 0) (loi nil))
    (dolist (p (ts-gop parts))
      (cond ((sd-inq-obj-contents-read-only-p p)
             (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "chỉ đọc")) loi))
            ((and (ts-del-mat p) (ts-set-xl p "" "")) (setq ok (+ ok 1)))
            (t (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "không xoá được")) loi))))
    (ts-cay-moi)
    (ts-bao (format nil "~A: ~D ~A~{~%~A~}" (ts-vn "Đã xoá vật liệu, xử lý") ok
                    (ts-vn "chi tiết. Tỷ trọng giữ nguyên.") (nreverse loi)))))

(sd-defdialog 'ts_xoa_vl
  :dialog-title (ts-vn "TKC Xoá vật liệu")
  :toolbox-button nil
  :variables
  `((PARTS :value-type :part :multiple-items t :modifies nil :initial-value nil
           :title ,(ts-vn "Chi tiết")
           :prompt-text ,(ts-vn "Bấm chọn các chi tiết cần xoá vật liệu")))
  :ok-action
  '(ts-xoa-vl-chay parts))

;; ---------------------------------------------------------------- xem thong tin ngay trong Creo. Chi doc, khong sua model
(defvar *ts-loi* nil)            ; phan nao khong tao duoc, de nut "Toi gap loi" bao lai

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

(handler-case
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
  (error (e) (push (format nil "thong tin: ~A" e) *ts-loi*)))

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

;; thu tung cach goi, cach nao Creo lam dung thi dung lai
(defun ts-dl-dat (vp l bo)
  (flet ((dung ()
           (and (sd-inq-vp-drawlist-member-p vp (first l))
                (or (null bo) (not (sd-inq-vp-drawlist-member-p vp bo))))))
    (or (ignore-errors (sd-call-cmds (set_vp_drawlist vp :without-wp l) :failure nil) (dung))
        (ignore-errors (sd-call-cmds (set_vp_drawlist vp l) :failure nil) (dung))
        (ignore-errors (sd-call-cmds (set_vp_drawlist vp :without-wp l :ok) :failure nil) (dung)))))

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

(handler-case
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
  (error (e) (push (format nil "tim vat lieu: ~A" e) *ts-loi*)))

;; ---- cot vat lieu canh ten chi tiet trong cay cau truc
(defun ts-cay-o (node viec)
  (or (ignore-errors
        (let ((p (sd-pathname-to-obj (ts-goi "BROWSERNODE-OBJPATH" node))))
          (if (and p (sd-inq-part-p p)) (funcall viec p) "")))
      ""))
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
  (handler-case
    (cond ((and *ts-cay-bat* (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P"))
           (ts-goi "SD-ACTIVATE-DETAIL-CONFIGURATION" nil)
           (setq *ts-cay-bat* nil))
          ((ts-cay-hien) (setq *ts-cay-bat* t))
          (t (ts-bao (ts-vn "Creo này không cho thêm cột vào cây cấu trúc."))))
    (error (e) (ts-bao (format nil "~A ~A" (ts-vn "Không hiện được cột vật liệu trong cây:") e)))))

;; sau khi gan, xoa: ve lai cot neu dang hien
(defun ts-cay-moi ()
  (when (and *ts-cay-bat* (ignore-errors (ts-goi "SD-DETAIL-CONFIGURATION-ACTIVE-P")))
    (ignore-errors (ts-cay-hien))))

;; ---------------------------------------------------------------- phan loai: ghi ra file, phan mem doc sau. Khong sua model
(defun ts-pl-chay (parts loai)
  (let ((l (ts-gop parts)) (tab (code-char 9)))
    (with-open-file (s "@DIR@/phan_loai_creo.txt" :direction :output :if-exists :append
                       :if-does-not-exist :create :external-format :utf-8)
      (dolist (p l)
        (format s "~A~A~A~A~A~%" loai tab (sd-inq-obj-contents-sysid p) tab (sd-inq-obj-basename p))))
    (ts-bao (format nil "~A ~D ~A" (ts-vn "Đã xếp loại") (length l) (ts-vn "chi tiết.")))))

(sd-defdialog 'ts_phan_loai
  :dialog-title (ts-vn "TKC Phân loại")
  :toolbox-button nil
  :variables
  `((PARTS :value-type :part :multiple-items t :modifies nil :initial-value nil
           :title ,(ts-vn "Chi tiết")
           :prompt-text ,(ts-vn "Bấm chọn các chi tiết cần xếp loại"))
    (LOAI :range (("GC" :label ,(ts-vn "Gia công"))
                  ("MN" :label ,(ts-vn "Mua ngoài"))
                  ("TU" :label ,(ts-vn "Tự động theo tên")))
          :title ,(ts-vn "Loại")))
  :ok-action
  '(ts-pl-chay parts loai))

;; ---------------------------------------------------------------- goi phan mem lam viec
(defun ts-doc-dong (file)
  (if (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (string-right-trim (list (code-char 13)) (read-line s nil "")))
    nil))

;; Ghi yeu cau roi goi phan mem. cay = t: doc cay cua Creo nay truoc. cum: cac cum da chon
;; Cac to cua ban ve dang mo: (ten-to ma-noi-dung ten-3D loai), nil neu khong mo ban ve
(defun ts-to-ve ()
  (let ((out nil) (o nil))
    (when (and (find-package "DOCU") (ts-goi "SD-AM-INQ-DRAWING-NO"))
      (let ((*ts-lib* t)) (load "@DIR@/ts_khung_ten.lsp"))
      (dolist (sh (ts-goi "SD-AM-INQ-ALL-SHEETS"))
        (setq o (ts-kt-owner sh))
        (push (list (sd-am-inq-name sh)
                    (if o (sd-inq-obj-contents-sysid o) "")
                    (if o (sd-inq-obj-basename o) "")
                    (if (and o (sd-inq-part-p o)) "P" "A"))
              out)))
    (nreverse out)))


;; cay = t: phai co model; cay = :neu-co: co thi gui, khong co cung mo. ve = t: gui kem cac to ban ve dang mo
(defun ts-tab-mo (viec &optional (cay t) (cum nil) (ve nil))
  (let ((exe (ts-doc-dong "@DIR@/tkc_exe.txt")) (tab (code-char 9)))
    (cond ((or (null exe) (equal exe "") (null (probe-file exe)))
           (ts-bao (ts-vn "Không tìm thấy TKC Design Tools. Hãy mở phần mềm một lần rồi bấm lại.")))
          (t
           (when cay (load "@DIR@/ts_doc_cum.lsp"))
           (if (and (eq cay t) (null (ts-roots)))
               (ts-bao (ts-vn "Chưa có model nào trong Creo này."))
             (let ((to (if ve (ts-to-ve) nil)))
               (with-open-file (s "@DIR@/yeu_cau.txt" :direction :output :if-exists :supersede
                                  :if-does-not-exist :create :external-format :utf-8)
                 (format s "~A~A~A~%" viec tab (if (and cay (ts-roots)) *ts-id* "0"))
                 (dolist (c cum) (format s "C~A~A~%" tab (sd-inq-obj-contents-sysid c)))
                 (when ve
                   (format s "V~A~A~%" tab (if to "1" "0"))
                   (dolist (x to)
                     (format s "S~A~A~A~A~A~A~A~A~%" tab (first x) tab (second x) tab (third x) tab (fourth x))))
                 (format s "HET~%"))
               (ts-goi "SD-SHELL-EXECUTE" "open" exe nil nil 5)))))))

(sd-defdialog 'ts_bom_cum
  :dialog-title (ts-vn "TKC Excel theo cụm")
  :toolbox-button nil
  :variables
  `((CUM :value-type :assembly :multiple-items t :modifies nil :initial-value nil
         :title ,(ts-vn "Cụm")
         :prompt-text ,(ts-vn "Bấm chọn các cụm cần lấy danh sách")))
  :ok-action
  '(ts-tab-mo "EXCEL" t cum))

;; ---------------------------------------------------------------- tab
;; moi nhom: (ma ten nut...), moi nut: (ma ten lenh hinh mo-ta to?)
(defun ts-nut-khung ()
  (list "KhungTen" (ts-vn "Khung tên 2D") '(ts-tools::ts-tab-mo "KHUNG" t nil t) "Annotation/Drawing/modify_frametype"
        (ts-vn "Đặt mã bản vẽ và điền khung tên") t))
(defun ts-nut-xuat ()
  (list "Xuat" (ts-vn "Xuất STEP, DXF cắt") '(ts-tools::ts-tab-mo "XUAT") "SolidDesigner/Filing/save_step"
        (ts-vn "Xuất file gửi gia công theo cụm, có trải tấm") t))
(defun ts-nut-dxf-2d ()
  (list "XuatDxf2D" (ts-vn "Xuất DXF bản vẽ") '(ts-tools::ts-tab-mo "XUAT2D" t nil t) "Annotation/Filing/save_drawing"
        (ts-vn "Xuất từng tờ bản vẽ ra DXF, tên file theo Draw No") t))
(defun ts-nut-excel ()
  (list "ExcelMay" (ts-vn "Excel cả máy") '(ts-tools::ts-tab-mo "EXCEL") "SolidDesigner/Bom/am_bom_table"
        (ts-vn "Xuất danh sách chi tiết của cả model ra Excel") t))
(defun ts-nut-cai-dat ()
  (list "CaiDat" (ts-vn "Cài đặt") '(ts-tools::ts-tab-mo "CAIDAT" :neu-co) "SheetAdvisor/settings"
        (ts-vn "Thư mục dự án, thư viện vật liệu, quy tắc tên, hệ số K, bảng ren, cập nhật") t))

;; 3D: viec lam tren model. 2D: viec lam tren ban ve. Thu it dung nam trong Cai dat
(defun ts-tab-3d-ds ()
  (list
   (list "TKC_VL" (ts-vn "Chi tiết")
         (list "GanVatLieu" (ts-vn "Gán vật liệu") "ts_gan_3d" "SolidDesigner/Settings/part_properties"
               (ts-vn "Chọn chi tiết trên 3D rồi gán vật liệu, xử lý vật liệu, xử lý bề mặt") t)
         (list "ThongTin" (ts-vn "Thông tin chi tiết") "ts_thong_tin" "SolidDesigner/Measure/meas_part_mass_prop"
               (ts-vn "Bấm vào chi tiết để xem vật liệu, xử lý, tỷ trọng và nằm ở cụm nào") t)
         (list "TimVatLieu" (ts-vn "Tìm vật liệu") "ts_tim_vl" "SolidDesigner/Drawlist/drawlist_browser_draw_only"
               (ts-vn "Làm nổi trên 3D các chi tiết cùng vật liệu, cùng xử lý hoặc chưa gán") t)
         (list "CayVatLieu" (ts-vn "Vật liệu trên cây") '(ts-tools::ts-cay-doi) "SolidDesigner/View/structure_browser"
               (ts-vn "Hiện hoặc ẩn cột vật liệu trong cây cấu trúc của Creo") t)
         (list "XoaVatLieu" (ts-vn "Xoá vật liệu") "ts_xoa_vl" "SolidDesigner/Delete/delete_part"
               (ts-vn "Xoá vật liệu và xử lý của các chi tiết đã chọn") nil)
         (list "PhanLoai" (ts-vn "Phân loại") "ts_phan_loai" "SolidDesigner/Bom/bom_numbers"
               (ts-vn "Xếp chi tiết vào Gia công hoặc Mua ngoài") nil)
         (list "DanhSach" (ts-vn "Xem danh sách") '(ts-tools::ts-tab-mo "MO") "SolidDesigner/Bom/bom_settings"
               (ts-vn "Mở cửa sổ danh sách để xem và sửa hàng loạt") nil))
   (list "TKC_DS" (ts-vn "Xuất file")
         (ts-nut-excel)
         (list "ExcelCum" (ts-vn "Excel theo cụm") "ts_bom_cum" "SolidDesigner/Bom/am_bom_draw"
               (ts-vn "Chọn cụm trên 3D rồi xuất danh sách ra Excel") t)
         (ts-nut-xuat))
   (list "TKC_TL" (ts-vn "Thiết lập") (ts-nut-cai-dat))))

(defun ts-tab-2d-ds ()
  (list (list "TKC_BV2" (ts-vn "Bản vẽ") (ts-nut-khung) (ts-nut-dxf-2d))
        (list "TKC_TL2" (ts-vn "Thiết lập") (ts-nut-cai-dat))))

(defvar *ts-tab-da* nil)         ; cac tab da tao xong trong phien nay
(defvar *ts-tab-lenh* nil)       ; cac ung dung da khai bao lenh

(defun ts-tab-lam (tab app anno ds)
  (let ((kq nil))
    (unless (member app *ts-tab-lenh* :test #'equal)
      (dolist (g ds)
        (dolist (x (cddr g))
          (push (ts-goi "SD-DEFINE-AVAILABLE-COMMAND" app "TKC" (first x)
                        :groupTitle "TKC" :commandTitle (second x) :action (third x)
                        :image (fourth x) :description (fifth x)
                        :update-unknown-commands (equal (first x) "CaiDat"))
                kq)))
      (push app *ts-tab-lenh*))
    (when (ts-goi "SD-FLUENTUI-RIBBON-TAB-EXIST-P" tab :annotationRibbon anno)
      (ts-goi "SD-FLUENTUI-DESTROY-RIBBON-TAB" tab :annotationRibbon anno))
    (when (ts-goi "SD-FLUENTUI-ADD-RIBBON-TAB" tab :application app :title "TKC" :annotationRibbon anno)
      (push tab *ts-tab-da*)
      (push t kq)
      (dolist (g ds)
        (push (ts-goi "SD-FLUENTUI-ADD-RIBBON-GROUP" (first g) :parent tab :title (second g)
                      :annotationRibbon anno) kq)
        (dolist (x (cddr g))
          (push (ts-goi "SD-FLUENTUI-ADD-RIBBON-BUTTON" :parent (list tab (first g))
                        :largeImage (sixth x) :annotationRibbon anno
                        :availCmd (list app "TKC" (first x))) kq)))
      (ts-goi "SD-FLUENTUI-RECALC-RIBBON-LAYOUT" :annotationRibbon anno))
    ;; de nut "Toi gap loi" biet buoc nao khong duoc
    (with-open-file (s (if anno "@DIR@/tab_creo_2d.txt" "@DIR@/tab_creo.txt")
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "~A ~{~A~}~{ | ~A~}~%" (if (member tab *ts-tab-da* :test #'equal) "co" "khong")
              (mapcar #'(lambda (v) (if v "1" "0")) (nreverse kq)) *ts-loi*))))

(defun ts-tab-can (tab anno)
  (not (and (member tab *ts-tab-da* :test #'equal)
            (ts-goi "SD-FLUENTUI-RIBBON-TAB-EXIST-P" tab :annotationRibbon anno))))

(defun ts-tab-tao ()
  (when (ts-tab-can "TKC_TAB" nil)
    (ts-tab-lam "TKC_TAB" "SolidDesigner" nil (ts-tab-3d-ds)))
  ;; phong khi am_customize khong nap duoc tab 2D
  (when (and (fboundp 'ts-tab-tao-2d) (ts-goi "SD-MODULE-ACTIVE-P" "ANNOTATION")) (ts-tab-tao-2d)))

;; goi tu ts_tab_2d.lsp khi Creo nap Annotation
(defun ts-tab-tao-2d ()
  (when (ts-tab-can "TKC_TAB_2D" t)
    (ts-tab-lam "TKC_TAB_2D" "Annotation" t (ts-tab-2d-ds))))

(ts-tab-tao)
