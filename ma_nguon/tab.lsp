;; ts_tab.lsp - tab TKC tren thanh cong cu cua Creo Elements/Direct Modeling 20.x
;; Nap luc khoi dong. Chi sua model khi bam OK trong hop thoai Gan vat lieu. KHONG tu luu model.
;; Chu trong (ts-vn "...") duoc phan mem doi sang ma #xxxx# khi chep, nen file nay toan ASCII.

(load "@DIR@/ts_chung.lsp")
(in-package :ts-tools)
(use-package :oli)

(defvar *ts-tab-ok* nil)
(defvar *ts-ban* nil)            ; ban dang chay trong Creo nay; ts_doc_cum.lsp so voi ban da cai
(setq *ts-ban* "@BAN@")
(defvar *ts-lib* nil)
(defvar *ts-vl-cu* nil)          ; vat lieu dung lan truoc
(defvar *ts-2d* nil)             ; ts_tab_2d.lsp dat t khi Creo bat Annotation
(defvar *ts-khung-file* nil)     ; (ten . file) cua cac khung do
(defvar *ts-k2-lan* nil)         ; (to . lan) da thay khung
(defvar *ts-k2-dk* nil)          ; da dang ky khung dat san
(defvar *ts-khung-da* nil)       ; cac khung da dang ky trong phien nay
(defvar *ts-them* nil)           ; cac phan cua ts_them.lsp da nap duoc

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

;; Annotation da bat that chua. Goi DOCU co san tu luc mo Creo nen khong dung de biet duoc
(defun ts-2d-chay-p () (let ((f (find-symbol "SD-AM-INQ-CURR-SHEET" "OLI"))) (if (and f (fboundp f)) t nil)))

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

;; chon ca cum: lay moi chi tiet ben trong, tru hang mua ngoai. Chi tiet bam truc tiep thi luon lay
(defvar *ts-mo-bo* 0)
(defun ts-mo-cum (ds)
  (let ((out nil) (mua (if (fboundp 'ts-mua-ngoai) (funcall 'ts-mua-ngoai) (make-hash-table :test #'equal))))
    (setq *ts-mo-bo* 0)
    (labels ((mua-p (p) (let ((kb (ts-tkc-doc p "TKC_BOM" :LOAI)) (x (gethash (sd-inq-obj-contents-sysid p) mua)))
                          (cond ((member kb '("MN" "SP") :test #'equal) t) ((not (equal kb "")) nil) (t (equal (first x) "1")))))
             (di (o) (dolist (k (sd-inq-obj-children o))
                       (cond ((sd-inq-part-p k) (if (mua-p k) (setq *ts-mo-bo* (+ 1 *ts-mo-bo*)) (push k out)))
                             ((or (sd-inq-assembly-p k) (sd-inq-container-p k)) (di k))))))
      (dolist (o (if (listp ds) ds (list ds)))
        (if (sd-inq-part-p o) (push o out) (di o))))
    (ts-gop (nreverse out))))
(defun ts-mo-chu () (if (> *ts-mo-bo* 0) (format nil "~%~A ~D ~A" (ts-vn "Trong cụm: bỏ qua") *ts-mo-bo* (ts-vn "hàng mua ngoài.")) ""))

(defun ts-gan-3d-chay (ds mat with-dens nhiet bemat &optional (loai "="))
  (let ((parts (ts-mo-cum ds)))
    (cond ((null parts) (ts-bao (ts-vn "Trong phần đã chọn không có chi tiết tự làm nào. Muốn gán cho hàng mua thì bấm thẳng vào chi tiết đó.")))
          (t (unless (equal loai "=") (ts-loai-nhieu parts loai))
             (if (and (not (equal loai "=")) (equal mat (ts-ch-giu)) (equal nhiet (ts-ch-giu)) (equal bemat (ts-ch-giu)))
                 (ts-bao (format nil "~A ~D ~A~A" (ts-vn "Đã xếp loại") (length parts) (ts-vn "chi tiết.") (ts-mo-chu)))
               (ts-gan-3d-chay2 parts mat with-dens nhiet bemat))))))
(defun ts-gan-3d-chay2 (parts mat with-dens nhiet bemat)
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
    (when (fboundp 'ts-cay-moi) (funcall 'ts-cay-moi))
    (ts-bao (format nil "~A ~D ~A~%~A: ~A~%~A: ~A~%~A: ~A~{~%~A~}~A" (ts-vn "Đã gán") ok (ts-vn "chi tiết.")
                    (ts-vn "Vật liệu") mat (ts-vn "Xử lý vật liệu") nhiet (ts-vn "Xử lý bề mặt") bemat (nreverse loi) (ts-mo-chu)))))

(sd-defdialog 'ts_gan_3d
  :dialog-title (ts-vn "TKC Gán thuộc tính")
  :toolbox-button nil
  :variables
  `((PARTS :value-type :part-assembly
           :multiple-items t
           :modifies nil
           :initial-value nil
           :title ,(ts-vn "Chi tiết, cụm")
           :prompt-text ,(ts-vn "Chọn nhiều chi tiết hoặc cả cụm, trên 3D hoặc trong cây cấu trúc"))
    (LOAI_G :range (("=" :label ,(ts-vn "(giữ nguyên)")) ("GC" :label ,(ts-vn "Gia công")) ("KC" :label ,(ts-vn "Kết cấu (kim loại tấm)")) ("MN" :label ,(ts-vn "Mua ngoài")) ("SP" :label ,(ts-vn "Sản phẩm (có sẵn)")) ("TU" :label ,(ts-vn "Tự động theo tên")))
            :initial-value "=" :title ,(ts-vn "Loại"))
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
  '(ts-gan-3d-chay parts vat_lieu tytrong nhiet be_mat loai_g))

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
    (when (fboundp 'ts-cay-moi) (funcall 'ts-cay-moi))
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

;; ---------------------------------------------------------------- phan loai: ghi ra file, phan mem doc sau. Khong sua model
(defun ts-pl-chay (ds loai)
  (let ((l (ts-mo-cum ds)))
    (ts-loai-nhieu l loai)
    (ts-bao (format nil "~A ~D ~A~A" (ts-vn "Đã xếp loại") (length l) (ts-vn "chi tiết.") (ts-mo-chu)))))
(defun ts-loai-nhieu (l loai)
  (let ((tab (code-char 9)))
    (dolist (p l)
      (ts-loai-model p loai)
      (when (boundp '*ts-tt-loai*) (set '*ts-tt-loai* (cons (list (sd-inq-obj-contents-sysid p) loai) (symbol-value '*ts-tt-loai*)))))
    (with-open-file (s "@DIR@/phan_loai_creo.txt" :direction :output :if-exists :append
                       :if-does-not-exist :create :external-format :utf-8)
      (dolist (p l)
        (format s "~A~A~A~A~A~%" loai tab (sd-inq-obj-contents-sysid p) tab (sd-inq-obj-basename p))))))

(sd-defdialog 'ts_phan_loai
  :dialog-title (ts-vn "TKC Phân loại")
  :toolbox-button nil
  :variables
  `((PARTS :value-type :part-assembly :multiple-items t :modifies nil :initial-value nil
           :title ,(ts-vn "Chi tiết, cụm")
           :prompt-text ,(ts-vn "Chọn nhiều chi tiết hoặc cả cụm cần xếp loại"))
    (LOAI :range (("GC" :label ,(ts-vn "Gia công"))
                  ("KC" :label ,(ts-vn "Kết cấu (kim loại tấm)"))
                  ("MN" :label ,(ts-vn "Mua ngoài")) ("SP" :label ,(ts-vn "Sản phẩm (có sẵn)"))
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
        (push (list (ts-goi "SD-AM-INQ-NAME" sh)
                    (if o (sd-inq-obj-contents-sysid o) "")
                    (if o (sd-inq-obj-basename o) "")
                    (if (and o (sd-inq-part-p o)) "P" "A"))
              out)))
    (nreverse out)))


;; cay = t: phai co model; cay = :neu-co: co thi gui, khong co cung mo. ve = t: gui kem cac to ban ve dang mo
;; Cua so cua phan mem di kem lenh nay. Creo chuyen lenh khac thi lenh nay bi ngat, phan mem thay va tu dong cua so.
(defvar *ts-giu-tok* nil)        ; ma cua lan bam nut trong Creo nay
(defvar *ts-giu-so* nil)
(defvar *ts-giu-cho* nil)
(defvar *ts-giu-on* nil)
(defun ts-giu-ghi (v)
  (when (or (equal v "BAT") *ts-giu-on*)
    (setq *ts-giu-on* (equal v "BAT"))
    (when *ts-giu-on* (setq *ts-giu-cho* nil))
    (with-open-file (s "@DIR@/giu.txt" :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format s "~A~A~A~%" *ts-giu-so* (code-char 9) v))))
(defun ts-giu-goi ()             ; phan mem goi: bat hoac bo lenh giu, chi trong Creo da bam nut
  (let* ((l (ts-doc-dong "@DIR@/giu_viec.txt")) (v (if l (ts-tach l) nil)))
    (when (and v *ts-giu-tok* (equal (first v) *ts-giu-tok*))
      (cond ((equal (third v) "BAT")
             (setq *ts-giu-so* (second v) *ts-giu-on* nil *ts-giu-cho* t)
             (ts-goi "SD-PUT-BUFFER" "ts_giu"))
            (*ts-giu-on* (ts-goi "SD-PUT-BUFFER" "cancel"))))
    nil))
(sd-defdialog 'ts_giu
  :dialog-title (ts-vn "TKC đang mở")
  :toolbox-button nil
  :variables
  `((INFO :title ,(ts-vn "Bấm lệnh khác để đóng cửa sổ TKC")))
  :after-initialization '(if *ts-giu-cho* (ts-giu-ghi "BAT") (ts-goi "SD-PUT-BUFFER" "cancel"))
  :cleanup-action '(ts-giu-ghi "DONG")
  :ok-action '(progn t))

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
                 (when *ts-giu-on* (ts-goi "SD-PUT-BUFFER" "cancel"))
                 (setq *ts-giu-tok* (format nil "G~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
                 (format s "GIU~A~A~%" tab *ts-giu-tok*)
                 (dolist (c cum) (format s "C~A~A~%" tab (sd-inq-obj-contents-sysid c)))
                 (when ve
                   (format s "V~A~A~%" tab (if to "1" "0"))
                   (dolist (x to)
                     (format s "S~A~A~A~A~A~A~A~A~%" tab (first x) tab (second x) tab (third x) tab (fourth x))))
                 (when (and (equal viec "INPDF") to (fboundp 'ts-so-tin)) (funcall 'ts-so-tin s) (funcall 'ts-in-cum s))
                 (when (and (equal viec "CAY2D") to (fboundp 'ts-in-tin)) (funcall 'ts-in-tin s) (funcall 'ts-cay-tin s nil))
                 (when (and (equal viec "KTBOM") to (fboundp 'ts-bom-kiem)) (funcall 'ts-bom-kiem s))
                 (when (and (equal viec "CAY3D") (fboundp 'ts-cay-tin)) (funcall 'ts-cay-tin s t))
                 (when (and (equal viec "DANHSO") to (fboundp 'ts-so-tin)) (funcall 'ts-so-tin s) (funcall 'ts-in-cum s))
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
(defun ts-nut-thu-vien (ma)
  (list ma (ts-vn "Thư viện") '(ts-tools::ts-tab-mo "THUVIEN" nil) "SheetAdvisor/material"
        (ts-vn "Tự thêm, sửa, bỏ bớt vật liệu, xử lý vật liệu, xử lý bề mặt, người ký") t))
(defun ts-nut-du-an ()
  (list "DuAn" (ts-vn "Thư mục dự án") '(ts-tools::ts-tab-mo "DUAN" :neu-co) "SolidDesigner/Filing/load_sd"
        (ts-vn "Chọn thư mục lưu Excel, STEP, DXF, PDF của model này") nil))
(defun ts-nut-luu ()
  (list "LuuMoi" (ts-vn "Lưu bản mới") "ts_luu_moi complete" "SolidDesigner/Filing/save_sd"
        (ts-vn "Lưu cả 3D và bản vẽ 2D vào đúng thư mục cũ, tên nối số tiếp theo, không ghi đè và không hỏi lại") t))
(defun ts-nut-luu-cho ()
  (list "LuuCho" (ts-vn "Đổi chỗ lưu") "ts_luu_cho" "SolidDesigner/Filing/load_sd"
        (ts-vn "Đổi thư mục hoặc tên file của nút Lưu bản mới") nil))
(defun ts-nut-chung ()           ; hai nut cuoi, ben nao cung co
  (list (list "CapNhat" (ts-vn "Cập nhật phần mềm") '(ts-tools::ts-tab-mo "CAPNHAT" nil) "SolidDesigner/ModelManager/reload"
              (ts-vn "Kiểm tra và cài bản mới") nil)
        (list "BaoLoi" (ts-vn "Tôi gặp lỗi") '(ts-tools::ts-tab-mo "BAOLOI" nil) "SolidDesigner/Help/help"
              (ts-vn "Sao chép thông tin để gửi hỗ trợ") nil)))

;; 3D: viec lam tren model. 2D: viec lam tren ban ve. Cac thiet lap nam thang tren tab
(defun ts-tab-3d-ds ()
  (list
   ;; nut cua phan them chi co khi phan do da nap duoc
   (remove nil
    (list "TKC_VL" (ts-vn "Làm trên 3D")
         (when (member :khai *ts-them*)
           (list "KhaiBao" (ts-vn "1. Khai báo") '(ts-tools::ts-kb-mo) "SolidDesigner/View/structure_browser"
               (ts-vn "Khai báo ngay trên cây 3D: loại, tên, vật liệu, xử lý. Bản vẽ 2D lấy từ đây") t))
         (when (and (member :tt *ts-them*) (not (member :khai *ts-them*)))
           (list "ThongTin" (ts-vn "Bảng chi tiết") "ts_thong_tin" "SolidDesigner/Measure/meas_part_mass_prop"
               (ts-vn "Bấm vào chi tiết để xem và sửa loại, vật liệu, xử lý, xem đã có bản vẽ chưa") t))
         (unless (member :khai *ts-them*) (list "GanVatLieu" (ts-vn "Gán thuộc tính") "ts_gan_3d" "SolidDesigner/Settings/part_properties"
               (ts-vn "Chọn nhiều chi tiết hoặc cả cụm rồi gán loại, vật liệu, xử lý một lần") t))
         (when (member :cay3 *ts-them*)
           (list "Cay3D" (ts-vn "Đánh số 3D") '(ts-tools::ts-tab-mo "CAY3D") "SolidDesigner/Bom/bom_numbers"
               (ts-vn "Đánh số bản vẽ theo cây 3D, chọn loại cụm, đặt mã cụm. Bản vẽ 2D sẽ chạy theo") t))
         (when (member :bom3 *ts-them*)
           (list "Bom3D" (ts-vn "BOM 3D") "ts_bom3d" "SolidDesigner/Bom/am_bom_table"
               (ts-vn "Bảng BOM ngay trong 3D: bấm dòng thì chi tiết nổi lên, sửa hoặc bỏ khỏi BOM tại chỗ. 2D cập nhật theo") t))
         (when (member :dl *ts-them*)
           (list "DucLo" (ts-vn "Đục lỗ") "ts_duc_lo" "SolidDesigner/Machine/bore"
               (ts-vn "Bấm mặt, chọn lỗ ren, hạ bậc bulong, lỗ trơn hoặc hạt đậu, đặt một lỗ, cả hàng, lưới, 4 góc, vòng tròn hoặc theo toạ độ") t))
         (when (member :sl *ts-them*)
           (list "SuaLo" (ts-vn "Sửa lỗ") "ts_sua_lo" "SolidDesigner/Machine/mill"
               (ts-vn "Bấm một lỗ, đổi loại, cỡ hoặc chiều sâu. Mọi lỗ giống nó đổi theo") t))
         (when (member :bl *ts-them*)
           (list "LapBl" (ts-vn "Lắp bulong") "ts_lap_bl" "SolidDesigner/Part_Assy/position_align_axis"
               (ts-vn "Bấm một lỗ, lắp bulong vào mọi lỗ giống nó cùng lúc. Tự tính chiều dài theo lỗ ren bên dưới, kèm đệm và đai ốc") t))
         (when (member :nhom *ts-them*)
           (list "NhomLay" (ts-vn "Nhôm định hình") "ts_nhom_lay" "SolidDesigner/Machine/extrude"
               (ts-vn "Chọn mẫu nhôm trong thư viện, gõ chiều dài, thanh nhôm được dựng ngay trong máy") t))
         (when (member :nhom *ts-them*)
           (list "NhomThem" (ts-vn "Thêm mẫu nhôm") "ts_nhom_them" "SolidDesigner/Create_2d/cross_section"
               (ts-vn "Bấm một thanh nhôm có sẵn trên 3D để lưu biên dạng vào thư viện") nil))
         (when (and (member :cum *ts-them*) (not (member :khai *ts-them*)))
           (list "LoaiCum" (ts-vn "Loại cụm") "ts_loai_cum" "SolidDesigner/Bom/am_bom_draw"
               (ts-vn "Bấm vào từng cụm để chọn lắp ráp, chỉ hàn hay hàn rồi gia công") nil))
         (when (member :tim *ts-them*)
           (list "TimVatLieu" (ts-vn "Tìm vật liệu") "ts_tim_vl" "SolidDesigner/Drawlist/drawlist_browser_draw_only"
               (ts-vn "Làm nổi trên 3D các chi tiết cùng vật liệu, cùng xử lý hoặc chưa gán") nil))
         (when (member :cay *ts-them*)
           (list "CayVatLieu" (ts-vn "Cột trên cây") '(ts-tools::ts-cay-doi) "SolidDesigner/View/structure_browser"
               (ts-vn "Hiện hoặc ẩn các cột khai báo trong cây cấu trúc của Creo") nil))
         (when (member :khai *ts-them*)
           (list "MoBom" (ts-vn "Mở cây theo BOM") '(ts-tools::ts-cay-mo-bom) "SolidDesigner/Drawlist/drawlist_browser_draw_only"
               (ts-vn "Cây 3D chỉ mở những dòng sẽ vào BOM trên bản vẽ. Thiết bị mua và cụm để gọn thì đóng lại") nil))
         (list "XoaVatLieu" (ts-vn "Xoá vật liệu") "ts_xoa_vl" "SolidDesigner/Delete/delete_part"
               (ts-vn "Xoá vật liệu và xử lý của các chi tiết đã chọn") nil)
         (unless (member :khai *ts-them*) (list "PhanLoai" (ts-vn "Phân loại") "ts_phan_loai" "SolidDesigner/Bom/bom_numbers"
               (ts-vn "Xếp chi tiết hoặc cả cụm vào Gia công, Kết cấu hoặc Mua ngoài") nil))
         (list "DanhSach" (ts-vn "Xem danh sách") '(ts-tools::ts-tab-mo "MO") "SolidDesigner/Bom/bom_settings"
               (ts-vn "Mở cửa sổ danh sách để xem và sửa hàng loạt") nil)))
   (remove nil (list "TKC_DS" (ts-vn "Xuất file")
         (when (member :luu *ts-them*) (ts-nut-luu))
         (ts-nut-excel)
         (ts-nut-xuat)
         (list "ExcelCum" (ts-vn "Excel theo cụm") "ts_bom_cum" "SolidDesigner/Bom/am_bom_draw"
               (ts-vn "Chọn cụm trên 3D rồi xuất danh sách ra Excel") nil)
         (when (member :luu *ts-them*) (ts-nut-luu-cho))))
   (append
    (list "TKC_TL" (ts-vn "Thiết lập") (ts-nut-thu-vien "ThuVien") (ts-nut-du-an)
          (list "QuyTac" (ts-vn "Quy tắc phân loại") '(ts-tools::ts-tab-mo "QUYTAC" nil) "SolidDesigner/Settings/browser_settings"
                (ts-vn "Tên nào là Gia công, tên nào là Mua ngoài") nil)
          (list "HeSoK" (ts-vn "Hệ số K") '(ts-tools::ts-tab-mo "HESOK" nil) "SheetAdvisor/modify_bend"
                (ts-vn "Hệ số K dùng khi trải tấm uốn") nil)
          (list "BangRen" (ts-vn "Bảng ren") '(ts-tools::ts-tab-mo "BANGREN" nil) "Annotation/dimension/dim_set_thread"
                (ts-vn "Đường kính khoan trước khi taro") nil))
    (ts-nut-chung))))

(defun ts-nho (n) (append (subseq n 0 5) (list nil)))
(defun ts-tab-2d-ds ()
  (remove nil (list (remove nil
          (list "TKC_BV2" (ts-vn "Bản vẽ")
              (when (and (member :danhso *ts-them*) (member :cay3 *ts-them*))
                (list "Cay2D" (ts-vn "Cập nhật từ 3D") '(ts-tools::ts-tab-mo "CAY2D" t nil t) "Annotation/Drawing/mod_sheet_num"
                      (ts-vn "Một lần bấm: số tờ, khung, Draw No, tên, dòng Bước hàn, ghi chú dùng chung đều theo 3D") t))
              (when (member :dien *ts-them*)
                (list "DienKhung" (ts-vn "Điền khung tên") "ts_dien_khung" "Annotation/Drawing/modify_framename"
                      (ts-vn "Sửa tay các ô khung tên: người ký, revision, số lượng") t))
              (when (member :ve *ts-them*)
                (list "TaoVe" (ts-vn "Tạo bản vẽ") "ts_tao_ve" "Annotation/Drawing/new_sheet"
                      (ts-vn "Bấm vào số trên bản tổng: tự tạo tờ, hình chiếu, khung tên và kích thước cơ bản") t))
              (when (member :ve *ts-them*)
                (list "GhiLo" (ts-vn "Ghi lỗ") "ts_ghi_lo" "Annotation/dimension/dim_diameter"
                      (ts-vn "Bấm vào lỗ rồi bấm chỗ đặt chữ: ra đủ số lượng, đường kính, chiều sâu. Lỗ hạ bậc ghi chung một cụm") t))
              (when (member :banglo *ts-them*)
                (list "BangLo" (ts-vn "Bảng lỗ") "ts_bang_lo" "SolidDesigner/Bom/am_bom_table"
                      (ts-vn "Bảng các loại lỗ của chi tiết trên tờ này, có ký hiệu A, B, C cạnh từng lỗ") t))
              (when (member :cn *ts-them*)
                (list "CapLo" (ts-vn "Cập nhật lỗ") "ts_cap_lo complete" "Annotation/Drawing/mod_sheet_num"
                      (ts-vn "Sau khi sửa lỗ bên 3D: một lần bấm, mọi chữ ghi lỗ và bảng lỗ trên tờ này đổi theo") t))
              (when (member :inpdf *ts-them*)
                (list "InPdf" (ts-vn "In PDF") '(ts-tools::ts-tab-mo "INPDF" nil nil t) "SolidDesigner/Print/print"
                      (ts-vn "In cả bản vẽ, theo cụm hoặc tờ tuỳ chọn. Màu in cũng nằm ở đây") t))
              (when (member :luu *ts-them*) (ts-nut-luu))
              (ts-nho (ts-nut-dxf-2d))
              (when (member :khung2d *ts-them*)
                (list "ThayKhung" (ts-vn "Thay khung") "ts_thay_khung" "Annotation/Drawing/modify_framepos"
                      (ts-vn "Đổi sang khung tên của công ty, giữ đúng vị trí khung cũ") nil))
              (list "LamTiep" (ts-vn "Làm tiếp") "ts_viec_lam_tiep" "Annotation/Drawing/reset_standard_views"
                    (ts-vn "Làm tiếp việc đã bấm Tạm dừng ở cửa sổ tiến trình") nil)))
        (when (member :bom2 *ts-them*)
          (list "TKC_BOM2" "BOM"
                (list "BomLap" (ts-vn "Lập BOM") "ts_bom_lap complete" "SolidDesigner/Bom/am_bom_table"
                      (ts-vn "Lấy hết chi tiết gia công và hàng mua từ 3D vào một bảng. Bấm lại khi 3D đổi để làm mới") t)
                (list "BomKt" (ts-vn "Kiểm tra BOM") '(ts-tools::ts-tab-mo "KTBOM" nil nil t) "SolidDesigner/Bom/bom_update"
                      (ts-vn "So bảng BOM với 3D và khung tên các tờ, chỉ xem, không sửa gì") nil)
                (list "BomTuDong" (ts-vn "Đánh số tự động") "ts_so_tu_dong" "SolidDesigner/Bom/bom_numbers"
                      (ts-vn "Đánh số mọi dòng BOM chưa có số, mũi tên nằm ngang") t)
                (list "BomGan" (ts-vn "Gắn số") "ts_so_gan" "SolidDesigner/Bom/create_posflag"
                      (ts-vn "Bấm vào chi tiết chưa có số, rồi bấm chỗ đặt bên trái hoặc bên phải. Chi tiết đã có số thì không chọn được") t)
                (list "BomDoi" (ts-vn "Dời số") "ts_bom_doi complete" "SolidDesigner/Bom/move_posflag"
                      (ts-vn "Chuyển số vị trí sang chỗ khác") nil)
                (list "BomDat" (ts-vn "Đặt bảng chỗ khác") "ts_bom_dat complete" "SolidDesigner/Bom/am_bom_draw"
                      (ts-vn "Vẽ lại bảng BOM ở chỗ bạn bấm") nil)))
        (append
         (list "TKC_TL2" (ts-vn "Thiết lập") (ts-nut-thu-vien "ThuVien") (ts-nut-du-an)
               (list "MauIn" (ts-vn "Màu in bản vẽ") '(ts-tools::ts-tab-mo "MAUIN" nil) "Annotation/print/transform"
                     (ts-vn "Màu và độ dày nét khi in PDF") nil))
         (ts-nut-chung)))))

(defvar *ts-tab-da* nil)         ; cac tab da tao xong trong phien nay
(defvar *ts-tab-lenh* nil)       ; cac lenh da khai bao: (ung-dung ma)
(defvar *ts-tab-gon* nil)        ; tab dang hien da bo cac nut trung voi Khai bao
(defvar *ts-tab-so* nil)         ; phan them dang co nut tren tab

(defun ts-tab-lam (tab app anno ds)
  (let ((kq nil))
    (dolist (g ds)
      (dolist (x (cddr g))
        (unless (member (list app (first x)) *ts-tab-lenh* :test #'equal)
          (push (list app (first x)) *ts-tab-lenh*)
          (push (ts-goi "SD-DEFINE-AVAILABLE-COMMAND" app "TKC" (first x)
                        :groupTitle "TKC" :commandTitle (second x) :action (third x)
                        :image (fourth x) :description (fifth x)
                        :update-unknown-commands (equal (first x) "BaoLoi"))
                kq))))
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
      (format s "~A ~{~A~} them ~{~A ~}~%" (if (member tab *ts-tab-da* :test #'equal) "co" "khong")
              (mapcar #'(lambda (v) (if v "1" "0")) (nreverse kq)) (reverse *ts-them*)))))

(defun ts-tab-can (tab anno)
  (not (and (member tab *ts-tab-da* :test #'equal)
            (ts-goi "SD-FLUENTUI-RIBBON-TAB-EXIST-P" tab :annotationRibbon anno))))

(defun ts-tab-tao ()
  (when (ts-tab-can "TKC_TAB" nil)
    (setq *ts-tab-so* *ts-them* *ts-tab-gon* (if (member :khai *ts-them*) t nil))
    (ts-tab-lam "TKC_TAB" "SolidDesigner" nil (ts-tab-3d-ds)))
  ;; phong khi am_customize khong nap duoc tab 2D
  (when (and (fboundp 'ts-tab-tao-2d) (ts-goi "SD-MODULE-ACTIVE-P" "ANNOTATION")) (ts-tab-tao-2d)))

;; goi tu ts_tab_2d.lsp khi Creo nap Annotation
(defun ts-tab-tao-2d ()
  (when (ts-tab-can "TKC_TAB_2D" t)
    (ts-tab-lam "TKC_TAB_2D" "Annotation" t (ts-tab-2d-ds))))

;; Creo dang mo, tab da co: chi them nut con thieu, khong dung den nut dang co
(defun ts-tab-bu (tab app anno ds)
  (let ((n 0))
    (dolist (g ds)
      (unless (some #'(lambda (x) (member (list app (first x)) *ts-tab-lenh* :test #'equal)) (cddr g))
        (ts-goi "SD-FLUENTUI-ADD-RIBBON-GROUP" (first g) :parent tab :title (second g) :annotationRibbon anno))
      (dolist (x (cddr g))
        (unless (member (list app (first x)) *ts-tab-lenh* :test #'equal)
          (push (list app (first x)) *ts-tab-lenh*)
          (setq n (+ n 1))
          (ts-goi "SD-DEFINE-AVAILABLE-COMMAND" app "TKC" (first x)
                  :groupTitle "TKC" :commandTitle (second x) :action (third x)
                  :image (fourth x) :description (fifth x) :update-unknown-commands nil)
          (ts-goi "SD-FLUENTUI-ADD-RIBBON-BUTTON" :parent (list tab (first g))
                  :largeImage (sixth x) :annotationRibbon anno :availCmd (list app "TKC" (first x))))))
    (when (> n 0) (ts-goi "SD-FLUENTUI-RECALC-RIBBON-LAYOUT" :annotationRibbon anno))
    n))

;; ---- san sang cho 2D: nhom o tu dien "TKC" va khung ten rieng cua may nay
(defun ts-khung-dk (ten file)
  (setq *ts-khung-file* (cons (cons ten file) (remove ten *ts-khung-file* :key #'car :test #'equal)))
  (when (and (probe-file file) (not (member ten *ts-khung-da* :test #'equal)))
    (push ten *ts-khung-da*)
    (ts-kt-docu "DOCU-REGISTER-FRAME" :ui-name ten :wm-name "" :file file :default nil)))

(defun ts-2d-san ()
  (when (find-package "DOCU")
    (let ((*ts-lib* t)) (load "@DIR@/ts_khung_ten.lsp"))
    (ts-kt-san)
    (when (probe-file "@DIR@/khung/dang_ky.lsp") (load "@DIR@/khung/dang_ky.lsp"))))

;; Mo Creo: tao tab voi cac nut chinh TRUOC, roi moi nap phan them (file rieng) va them nut.
;; Phan them co hong thi tab va cac nut chinh van con.
;; Nap lai khi Creo dang mo (sau khi cap nhat): thay lenh moi, them nut con thieu.
(when (probe-file "@DIR@/ts_viec.lsp") (load "@DIR@/ts_viec.lsp"))
(let ((co (not (ts-tab-can "TKC_TAB" nil))))
  (unless co (ts-tab-tao))
  (when (probe-file "@DIR@/ts_them.lsp") (load "@DIR@/ts_them.lsp"))
  (when (probe-file "@DIR@/ts_bom.lsp") (load "@DIR@/ts_bom.lsp"))
  (when (and (probe-file "@DIR@/ts_dien.lsp") (or *ts-2d* (ts-2d-chay-p))) (load "@DIR@/ts_dien.lsp")
    (when (probe-file "@DIR@/ts_so.lsp") (load "@DIR@/ts_so.lsp"))
    (when (probe-file "@DIR@/ts_ve.lsp") (load "@DIR@/ts_ve.lsp")))
  (when (probe-file "@DIR@/ts_bom3d.lsp") (load "@DIR@/ts_bom3d.lsp"))
  (when (probe-file "@DIR@/ts_khai.lsp") (load "@DIR@/ts_khai.lsp"))
  (when (probe-file "@DIR@/ts_nhom.lsp") (load "@DIR@/ts_nhom.lsp"))
  ;; duc lo, lap bulong la viec 3D: khong phu thuoc Annotation
  (when (probe-file "@DIR@/ts_dl.lsp") (load "@DIR@/ts_dl.lsp"))
  (when (probe-file "@DIR@/ts_bl.lsp") (load "@DIR@/ts_bl.lsp"))
  (when (probe-file "@DIR@/ts_luu.lsp") (load "@DIR@/ts_luu.lsp"))
  (cond (co (if (or *ts-tab-gon* (not (member :khai *ts-them*))) (ts-tab-bu "TKC_TAB" "SolidDesigner" nil (ts-tab-3d-ds))
              ;; tab cu con nut trung voi Khai bao: dung lai tab mot lan
              (progn (setq *ts-tab-da* (remove "TKC_TAB" *ts-tab-da* :test #'equal)) (ts-tab-tao)))
            (unless (ts-tab-can "TKC_TAB_2D" t)
              (ts-tab-bu "TKC_TAB_2D" "Annotation" t (ts-tab-2d-ds))
              (ts-2d-san)))
        ((not (equal *ts-them* *ts-tab-so*))
         (setq *ts-tab-da* (remove "TKC_TAB" *ts-tab-da* :test #'equal))
         (ts-tab-tao))))

;; bao cho phan mem biet Creo da nhan ban nay
(with-open-file (s "@DIR@/ban_creo.txt" :direction :output :if-exists :supersede
                   :if-does-not-exist :create :external-format :utf-8)
  (format s "~A~%" *ts-ban*))
