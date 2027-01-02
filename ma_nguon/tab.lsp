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
(defvar *ts-giu-cua* nil)        ; ma cua cua so ma lenh giu dang mo di kem
(defun ts-giu-ghi (v)
  (when (or (equal v "BAT") *ts-giu-on*)
    (setq *ts-giu-on* (equal v "BAT") *ts-giu-cua* (if (equal v "BAT") *ts-giu-tok* nil))
    (when *ts-giu-on* (setq *ts-giu-cho* nil))
    (with-open-file (s "@DIR@/giu.txt" :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format s "~A~A~A~%" *ts-giu-so* (code-char 9) v))))
(defun ts-giu-goi ()             ; phan mem goi: bat hoac bo lenh giu, chi trong Creo da bam nut
  (let* ((l (ts-doc-dong "@DIR@/giu_viec.txt")) (v (if l (ts-tach l) nil)))
    (when (and v *ts-giu-tok* (equal (first v) *ts-giu-tok*))
      (cond ((and (equal (third v) "BAT") *ts-giu-on* (equal *ts-giu-cua* *ts-giu-tok*))
             (setq *ts-giu-so* (second v)) (ts-giu-ghi "BAT")) ; dang giu cho chinh cua so nay roi: chi bao lai
            ((equal (third v) "BAT")
             ;; Creo cham, phan mem goi lai lan nua: lenh ts_giu lan truoc con trong bo dem thi khong dat them, hai lenh se tat nhau va cua so TKC bi dong oan
             (let ((dang *ts-giu-cho*))
               (setq *ts-giu-so* (second v) *ts-giu-on* nil *ts-giu-cho* t)
               (unless dang (ts-goi "SD-PUT-BUFFER" "ts_giu"))))
            ((equal (third v) "LENH")
             (setq *ts-giu-tok* nil)
             (when (member (fourth v) '("ts_nhom_them" "ts_luu_cho" "ts_lap_bl" "(ts-tools::ts-bl-kho)" "ts_tv_nap complete" "ts_tt_nap complete" "ts_tv_cat" "ts_tv_hinh complete") :test #'equal) (ts-goi "SD-PUT-BUFFER" (fourth v))))
            (t (setq *ts-giu-cho* nil) (when *ts-giu-on* (ts-goi "SD-PUT-BUFFER" "cancel")))))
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
                 (setq *ts-giu-cho* nil *ts-giu-tok* (format nil "G~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
                 (format s "GIU~A~A~%" tab *ts-giu-tok*)
                 (dolist (c cum) (format s "C~A~A~%" tab (sd-inq-obj-contents-sysid c)))
                 (when ve
                   (format s "V~A~A~%" tab (if to "1" "0"))
                   (dolist (x to)
                     (format s "S~A~A~A~A~A~A~A~A~%" tab (first x) tab (second x) tab (third x) tab (fourth x))))
                 (when (and (equal viec "INPDF") to (fboundp 'ts-so-tin)) (funcall 'ts-so-tin s) (funcall 'ts-in-cum s))
                 (when (and (equal viec "CAY2D") to (fboundp 'ts-in-tin)) (funcall 'ts-in-tin s) (funcall 'ts-cay-tin s nil) (funcall 'ts-kc-doc) (funcall 'ts-kc-tin s))
                 (when (and (equal viec "KTBOM") to (fboundp 'ts-bom-kiem)) (funcall 'ts-bom-kiem s))
                 (when (and (equal viec "CAY3D") (fboundp 'ts-cay-tin)) (funcall 'ts-cay-tin s t))
                 (when (and (equal viec "DANHSO") to (fboundp 'ts-so-tin)) (funcall 'ts-so-tin s) (funcall 'ts-in-cum s))
                 (format s "HET~%"))
               (ts-goi "SD-SHELL-EXECUTE" "open" exe nil nil 5)))))))

(defvar *ts-xf-3* "EXCEL") (defvar *ts-xf-2* "PDF") ; lan truoc xuat gi
(sd-defdialog 'ts_bom_cum
  :dialog-title (ts-vn "TKC Xuất file")
  :toolbox-button nil
  :variables
  `((XF_3 :range (("EXCEL" :label ,(ts-vn "Danh sách Excel")) ("XUAT" :label ,(ts-vn "STEP, DXF cắt"))) :initial-value "EXCEL" :title ,(ts-vn "Xuất ra"))
    (CUM :value-type :assembly :multiple-items t :modifies nil :initial-value nil :initial-optional t
         :title ,(ts-vn "Cụm")
         :prompt-text ,(ts-vn "Bấm OK luôn để xuất cả máy. Excel: có thể bấm chọn vài cụm rồi OK"))
    (INFO :title ,(ts-vn "Để trống: cả máy")))
  :after-initialization '(setq xf_3 *ts-xf-3*)
  :prompt-variable 'cum
  :ok-action
  '(progn (setq *ts-xf-3* xf_3) (if (equal xf_3 "XUAT") (ts-tab-mo "XUAT") (ts-tab-mo "EXCEL" t cum))))
(sd-defdialog 'ts_xuat_2d
  :dialog-title (ts-vn "TKC Xuất file")
  :toolbox-button nil
  :variables
  `((XF_2 :range (("PDF" :label "PDF") ("DXF" :label "DXF")) :initial-value "PDF" :title ,(ts-vn "Xuất ra") :prompt-text ,(ts-vn "PDF: in cả bản vẽ hoặc tờ tuỳ chọn. DXF: mỗi tờ một file")))
  :after-initialization '(setq xf_2 *ts-xf-2*)
  :ok-action
  '(progn (setq *ts-xf-2* xf_2) (when (and (fboundp 'ts-buoc-lam-moi) (ts-2d-co)) (funcall 'ts-buoc-lam-moi)) (if (equal xf_2 "DXF") (ts-tab-mo "XUAT2D" t nil t) (ts-tab-mo "INPDF" nil nil t))))

;; ---------------------------------------------------------------- tab
;; moi nhom: (ma ten nut...), moi nut: (ma ten lenh hinh mo-ta to?)
(defun ts-nut (co ma ten lenh hinh mo to) ; co = phan them can co, nil thi luon hien
  (if (or (null co) (member co *ts-them*)) (list ma ten lenh hinh mo to) nil))
(defun ts-nut-luu ()
  (ts-nut :luu "LuuMoi" (ts-vn "Lưu bản mới") "ts_luu_moi complete" "SolidDesigner/Filing/save_sd"
          (ts-vn "Lưu cả 3D và bản vẽ 2D vào đúng thư mục cũ, tên nối số tiếp theo, không ghi đè và không hỏi lại") t))
(defun ts-nut-nk ()
  (ts-nut :nk "NhatKy" (ts-vn "Nhật ký thay đổi") "ts_nhat_ky complete" (if (probe-file "@DIR@/tkc_nhat_ky.png") "@DIR@/tkc_nhat_ky.png" "SolidDesigner/Bom/bom_update")
          (ts-vn "Xem lại model đã thay đổi gì: chi tiết mới, đã xoá, sửa hình, đổi vật liệu, số lượng, mã bản vẽ. Lọc theo ngày, dự án, đánh dấu đúng hay cần sửa") t))
;; nhom cuoi, ben nao cung giong nhau. Moi thiet lap gom vao cua so Thu vien
(defun ts-nhom-thu-vien (ma)
  (list ma (ts-vn "Thư viện")
        (ts-nut nil "ThuVienKe" (ts-vn "Thư viện") '(ts-tools::ts-tab-mo "CAIDAT" :neu-co)
                (if (probe-file "@DIR@/tkc_thu_vien.png") "@DIR@/tkc_thu_vien.png" "SheetAdvisor/material") ; hinh rieng phai ghi ca duong dan va duoi .png
                (ts-vn "Vật liệu, xử lý, người ký, mẫu nhôm, quy tắc phân loại, bảng ren, hệ số K, màu in, thư mục lưu, cập nhật phần mềm, gửi lỗi") t)))
(defun ts-nhom-gon (g) (if (cddr (remove nil g)) (remove nil g) nil)) ; bo nut khong co, bo nhom rong

;; Thu tu trai sang phai theo quy trinh. 3D: dung, khai bao va danh so, xuat file, luu
(defvar *ts-bo-cuc* nil)         ; doi so khi sap xep lai nut: Creo dang mo se dung lai tab mot lan
(setq *ts-bo-cuc* "203")
(defvar *ts-bc-3d* nil) (defvar *ts-bc-2d* nil) ; bo cuc cua tab dang hien
(defun ts-tab-3d-ds ()
  (remove nil (mapcar #'ts-nhom-gon (list
    (list "TKC_DUNG" (ts-vn "1. Dựng 3D")
      (ts-nut :nhom "NhomLay" (ts-vn "Nhôm định hình") "ts_nhom_lay" "SolidDesigner/Machine/extrude"
              (ts-vn "Chọn mẫu nhôm trong thư viện, gõ chiều dài, thanh nhôm được dựng ngay trong máy. Thêm mẫu mới cũng ở đây") t)
      (ts-nut :dl "DucLoCreo" (ts-vn "Đục, sửa lỗ") "ts_lo_creo" "SolidDesigner/Machine/bore"
              (ts-vn "Đục bằng lệnh của Creo: hạ bậc theo cỡ bulong, ren thông, ren kín, đáy phẳng, khoan mũi. Bắn nhiều lỗ theo 1 hướng, 2 hướng, vòng tròn. Thêm hạt đậu, lỗ trơn") t)
      (ts-nut :bl "LapBulong" (ts-vn "Lắp bulong") "ts_lap_bl" "SolidDesigner/Part_Assy/position_align_axis"
              (ts-vn "Bấm một lỗ, lắp bulong vào mọi lỗ giống nó cùng lúc. Chọn loại bằng hình, tự tính chiều dài, kèm đệm và đai ốc, đổi được loại đã lắp") t)
      (ts-nut :tv "LayThietBi" (ts-vn "Lấy thiết bị") '(ts-tools::ts-tab-mo "TVIEN" nil) (if (probe-file "@DIR@/tkc_lay_tb.png") "@DIR@/tkc_lay_tb.png" "SolidDesigner/Filing/load_step")
              (ts-vn "Đưa xi lanh, động cơ, cảm biến vào máy: chọn trong thư viện của anh, hoặc lấy thẳng file STEP, ZIP vừa tải về") t)
      (ts-nut :tt "ThayThietBi" (ts-vn "Thay thiết bị") "ts_tt_chon" (if (probe-file "@DIR@/tkc_thay_tb.png") "@DIR@/tkc_thay_tb.png" "SolidLib/sl_part_replace")
              (ts-vn "Bấm thiết bị cũ, chọn thiết bị mới: vào đúng chỗ cũ, thay mọi cái giống nhau một lần, giữ loại, ghi chú và cơ cấu Chạy máy, so lỗ bắt cũ và mới") t))
    (list "TKC_KHAI" (ts-vn "2. Khai báo, đánh số")
      (ts-nut :khai "KhaiBaoMoi" (ts-vn "Khai báo") '(ts-tools::ts-kb-mo) "SolidDesigner/View/structure_browser"
              (ts-vn "Gán loại, tên, vật liệu, xử lý cho một chi tiết hoặc cả loạt. Bản vẽ 2D lấy từ đây") t)
      ;; du phong khi phan Khai bao khong nap duoc
      (if (member :khai *ts-them*) nil
        (ts-nut nil "GanVatLieu" (ts-vn "Gán thuộc tính") "ts_gan_3d" "SolidDesigner/Settings/part_properties"
                (ts-vn "Chọn nhiều chi tiết hoặc cả cụm rồi gán loại, vật liệu, xử lý một lần") t))
      (if (member :khai *ts-them*) nil
        (ts-nut :cum "LoaiCum" (ts-vn "Loại cụm") "ts_loai_cum" "SolidDesigner/Bom/am_bom_draw"
                (ts-vn "Bấm vào từng cụm để chọn lắp ráp, chỉ hàn hay hàn rồi gia công") nil))
      (ts-nut :kt3 "KiemTra3D" (ts-vn "Kiểm tra 3D") "ts_kiem_3d" "SolidDesigner/Bom/bom_update"
              (ts-vn "Soát cả máy trước khi đánh số: thiếu vật liệu, chưa phân loại, hàng lẫn nhau, đặt chồng, bản rời. Bấm dòng nào chi tiết đó sáng lên") t)
      (if (member :kt3 *ts-them*) (ts-nut :cay3 "Cay3Dk" (ts-vn "Đánh số 3D") '(ts-tools::ts-k3-so) "SolidDesigner/Bom/bom_numbers"
              (ts-vn "Đánh số bản vẽ theo cây 3D, chọn loại cụm, đặt mã cụm. Bản vẽ 2D sẽ chạy theo") t) nil)
      (if (member :kt3 *ts-them*) nil (ts-nut :cay3 "Cay3D" (ts-vn "Đánh số 3D") '(ts-tools::ts-tab-mo "CAY3D") "SolidDesigner/Bom/bom_numbers"
              (ts-vn "Đánh số bản vẽ theo cây 3D, chọn loại cụm, đặt mã cụm. Bản vẽ 2D sẽ chạy theo") t))
      (ts-nut :bom3 "Bom3D" (ts-vn "BOM 3D") "ts_bom3d" "SolidDesigner/Bom/am_bom_table"
              (ts-vn "Bảng BOM ngay trong 3D: bấm dòng thì chi tiết nổi lên, sửa hoặc bỏ khỏi BOM tại chỗ. 2D cập nhật theo") t)
      (ts-nut :khai "MoBomCay" (ts-vn "Cây theo BOM") '(ts-tools::ts-cay-mo-bom) "SolidDesigner/Drawlist/drawlist_browser_draw_only"
              (ts-vn "Mở cây đúng như bảng BOM: xổ cụm lắp và nhóm, đóng gọn hàng mua ngoài và cụm hàn") t))
    (list "TKC_XUAT" (ts-vn "3. Xuất file, lưu")
      (ts-nut nil "XuatFile" (ts-vn "Xuất file") "ts_bom_cum" "SolidDesigner/Filing/save_step"
              (ts-vn "Danh sách chi tiết ra Excel, hoặc STEP, DXF cắt gửi gia công") t)
      (ts-nut-luu) (ts-nut-nk))
    (ts-nhom-thu-vien "TKC_TV")
    ;; khong nam trong quy trinh ban ve: de cuoi cung. Creo luon tu dat nhom Utilities cua no o mep phai
    (list "TKC_TRUYEN" (ts-vn "Truyền động")
      (ts-nut :td "TruyenDong" (ts-vn "Truyền động") "ts_truyen_dong" (if (probe-file "@DIR@/tkc_truyen_dong.png") "@DIR@/tkc_truyen_dong.png" "SolidDesigner/Part_Assy/position_align_axis")
              (ts-vn "Hai trục, một dây: bấm trục chủ động, trục bị động, chọn loại và số răng. Xích 35B, 40B hoặc đai T5, T10, S3M, S5M, S8M") t)
      (ts-nut :nb "NhieuBanh" (ts-vn "Nhiều bánh") "ts_nhieu_banh" (if (probe-file "@DIR@/tkc_nhieu_banh.png") "@DIR@/tkc_nhieu_banh.png" "SolidDesigner/Part_Assy/position_align_axis")
              (ts-vn "Một xích hoặc đai vòng qua nhiều trục, có bánh căng: bấm lần lượt các trục theo đường dây đi") t)
      (ts-nut :nb "BanhRang" (ts-vn "Bánh răng") "ts_banh_rang" (if (probe-file "@DIR@/tkc_banh_rang.png") "@DIR@/tkc_banh_rang.png" "SolidDesigner/Part_Assy/position_align_axis")
              (ts-vn "Hai bánh răng thẳng ăn khớp: bấm hai trục, chọn module, máy tự tính số răng theo khoảng cách trục và tỉ số") t)
      (ts-nut :td "ChayThu" (ts-vn "Chạy thử") "ts_td_chay complete" (if (probe-file "@DIR@/tkc_chay_thu.png") "@DIR@/tkc_chay_thu.png" "SolidDesigner/Animation/anim_animation")
              (ts-vn "Cho mọi xích, đai, bánh răng trong máy chạy vài giây để xem chiều quay và tỉ số. Không làm thay đổi mô hình") t)
      (ts-nut :cm "ChayMay" (ts-vn "Chạy máy") "ts_chay_may complete" (if (probe-file "@DIR@/tkc_chay_may.png") "@DIR@/tkc_chay_may.png" "SolidDesigner/Animation/anim_animation")
              (ts-vn "Khai xi lanh, bàn trượt, tay quay rồi lập trình tự: xem cả máy chạy, tính cycle time, sản lượng mỗi giờ và bước nào làm chậm máy") t)
      (ts-nut :vm "ViDuMau" (ts-vn "Ví dụ mẫu") "ts_vi_du complete" (if (probe-file "@DIR@/tkc_vi_du.png") "@DIR@/tkc_vi_du.png" "SolidDesigner/View/structure_browser")
              (ts-vn "7 ví dụ làm sẵn về đai, xích, bánh răng, xi lanh, tay gắp, bàn xoay: xem máy chạy rồi tự làm theo từng bước") t))))))

;; 2D: ban tong va BOM, to chi tiet, cap nhat khi 3D doi, xuat va luu
(defun ts-tab-2d-ds ()
  (remove nil (mapcar #'ts-nhom-gon (list
    (list "TKC_BOM2" (ts-vn "1. Bản tổng, BOM")
      (ts-nut :bom2 "BomLap" (ts-vn "Lập BOM") "ts_bom_lap complete" "SolidDesigner/Bom/am_bom_table"
              (ts-vn "Cụm mới: tự tạo bản tổng. Rồi lấy hết chi tiết gia công và hàng mua từ 3D vào một bảng. Bấm lại khi 3D đổi để làm mới") t)
      (ts-nut :bom2 "DanhSoVt" (ts-vn "Đánh số vị trí") "ts_so_tu_dong" "SolidDesigner/Bom/bom_numbers"
              (ts-vn "Bấm OK là đánh số mọi dòng BOM. Trong đó có Gắn từng số, Dời số, Dời bảng BOM") t))
    (list "TKC_BV2" (ts-vn "2. Bản vẽ chi tiết")
      (ts-nut :ve "TaoVe" (ts-vn "Tạo bản vẽ") "ts_tao_ve" "Annotation/Drawing/new_sheet"
              (ts-vn "Bấm vào số trên bản tổng: tự tạo tờ, hình chiếu, khung tên và kích thước cơ bản cho chi tiết đó") t)
      (ts-nut :ve "GhiLo" (ts-vn "Ghi lỗ") "ts_ghi_lo" "Annotation/dimension/dim_diameter"
              (ts-vn "Bấm vào lỗ rồi bấm chỗ đặt chữ: ra đủ số lượng, đường kính, chiều sâu, hạ bậc, ren. Trong đó có Bảng lỗ và Cập nhật lỗ") t)
      (ts-nut :dien "DienKhung" (ts-vn "Điền khung tên") "ts_dien_khung" "Annotation/Drawing/modify_framename"
              (ts-vn "Sửa tay các ô khung tên: người ký, revision, số lượng. Đổi khung cũng ở đây") t))
    (list "TKC_CN2" (ts-vn "3. Khi 3D thay đổi")
      (if (and (member :danhso *ts-them*) (member :cay3 *ts-them*))
          (ts-nut nil "Cay2D" (ts-vn "Cập nhật từ 3D") '(ts-tools::ts-tab-mo "CAY2D" t nil t) "Annotation/Drawing/mod_sheet_num"
                  (ts-vn "Một lần bấm: số tờ, khung, Draw No, tên, dòng Bước hàn, ghi chú dùng chung đều theo 3D") t) nil)
      (ts-nut :kt2 "KiemTra2D" (ts-vn "Kiểm tra 2D") "ts_kiem_2d" "SolidDesigner/Bom/bom_update"
              (ts-vn "Soát mọi tờ trước khi gửi: thiếu tờ, hình cũ hơn 3D, kích thước không khớp, lỗ chưa ghi, chữ đè nhau, BOM lệch, khung tên trống. Bấm dòng nào tờ đó mở ra") t)
      (if (member :kt2 *ts-them*) nil (ts-nut :bom2 "BomKt" (ts-vn "Kiểm tra BOM") '(ts-tools::ts-tab-mo "KTBOM" nil nil t) "SolidDesigner/Bom/bom_update"
              (ts-vn "So bảng BOM với 3D và khung tên các tờ, chỉ xem, không sửa gì") t)))
    (list "TKC_XUAT2" (ts-vn "4. Xuất file, lưu")
      (ts-nut :inpdf "XuatFile2D" (ts-vn "Xuất PDF, DXF") "ts_xuat_2d" "SolidDesigner/Print/print"
              (ts-vn "In PDF cả bản vẽ, theo cụm hoặc tờ tuỳ chọn, hoặc xuất từng tờ ra DXF") t)
      (ts-nut-luu) (ts-nut-nk))
    (ts-nhom-thu-vien "TKC_TV2")))))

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
    (setq *ts-tab-so* *ts-them* *ts-tab-gon* (if (member :khai *ts-them*) t nil) *ts-bc-3d* *ts-bo-cuc*)
    (ts-tab-lam "TKC_TAB" "SolidDesigner" nil (ts-tab-3d-ds)))
  ;; phong khi am_customize khong nap duoc tab 2D
  (when (and (fboundp 'ts-tab-tao-2d) (ts-goi "SD-MODULE-ACTIVE-P" "ANNOTATION")) (ts-tab-tao-2d)))

;; goi tu ts_tab_2d.lsp khi Creo nap Annotation
(defun ts-tab-tao-2d ()
  (when (ts-tab-can "TKC_TAB_2D" t)
    (setq *ts-bc-2d* *ts-bo-cuc*)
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
  (when (probe-file "@DIR@/ts_kt3.lsp") (load "@DIR@/ts_kt3.lsp"))
  (when (probe-file "@DIR@/ts_nhom.lsp") (load "@DIR@/ts_nhom.lsp"))
  ;; duc lo, lap bulong la viec 3D: khong phu thuoc Annotation
  (when (probe-file "@DIR@/ts_dl.lsp") (load "@DIR@/ts_dl.lsp"))
  (when (probe-file "@DIR@/ts_bl.lsp") (load "@DIR@/ts_bl.lsp"))
  (when (probe-file "@DIR@/ts_td.lsp") (load "@DIR@/ts_td.lsp"))
  (when (probe-file "@DIR@/ts_cm.lsp") (load "@DIR@/ts_cm.lsp"))
  (when (probe-file "@DIR@/ts_vm.lsp") (load "@DIR@/ts_vm.lsp"))
  (when (and (probe-file "@DIR@/ts_kt2.lsp") (or *ts-2d* (ts-2d-chay-p)) (member :ve *ts-them*)) (load "@DIR@/ts_kt2.lsp"))
  (when (probe-file "@DIR@/ts_luu.lsp") (load "@DIR@/ts_luu.lsp"))
  (when (probe-file "@DIR@/ts_tv.lsp") (load "@DIR@/ts_tv.lsp"))
  (when (probe-file "@DIR@/ts_nk.lsp") (load "@DIR@/ts_nk.lsp"))
  (cond (co (if (and (equal *ts-bc-3d* *ts-bo-cuc*) (or *ts-tab-gon* (not (member :khai *ts-them*)))) (ts-tab-bu "TKC_TAB" "SolidDesigner" nil (ts-tab-3d-ds))
              ;; tab cu xep kieu khac, hoac con nut trung voi Khai bao: dung lai tab mot lan
              (progn (setq *ts-tab-da* (remove "TKC_TAB" *ts-tab-da* :test #'equal)) (ts-tab-tao)))
            (unless (ts-tab-can "TKC_TAB_2D" t)
              (if (equal *ts-bc-2d* *ts-bo-cuc*) (ts-tab-bu "TKC_TAB_2D" "Annotation" t (ts-tab-2d-ds))
                (progn (setq *ts-tab-da* (remove "TKC_TAB_2D" *ts-tab-da* :test #'equal)) (ts-tab-tao-2d)))
              (ts-2d-san)))
        ((not (equal *ts-them* *ts-tab-so*))
         (setq *ts-tab-da* (remove "TKC_TAB" *ts-tab-da* :test #'equal))
         (ts-tab-tao))))

;; bao cho phan mem biet Creo da nhan ban nay
(with-open-file (s "@DIR@/ban_creo.txt" :direction :output :if-exists :supersede
                   :if-does-not-exist :create :external-format :utf-8)
  (format s "~A~%" *ts-ban*))
