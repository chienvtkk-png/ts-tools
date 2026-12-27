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
  (let ((l (ts-vl-ten)))
    (if (member *ts-vl-cu* l :test #'equal) *ts-vl-cu* (first l))))

;; ---------------------------------------------------------------- gan vat lieu tren 3D
(defun ts-gan-3d-chay (parts mat with-dens)
  (let ((e9 (second (assoc mat (ts-vl-doc) :test #'equal))) (seen nil) (ok 0) (loi nil) (id nil))
    (dolist (p parts)
      (setq id (sd-inq-obj-contents-sysid p))
      (unless (member id seen :test #'equal)
        (push id seen)
        (cond ((sd-inq-obj-contents-read-only-p p)
               (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "chỉ đọc")) loi))
              ((not (ts-set-mat p mat))
               (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "không ghi được vật liệu")) loi))
              ((and with-dens e9 (> e9 0) (not (ts-set-dens p e9)))
               (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "đã ghi vật liệu, chưa ghi được tỷ trọng")) loi))
              (t (setq ok (+ ok 1))))))
    (setq *ts-vl-cu* mat)
    (ts-bao (format nil "~A ~A: ~D ~A~{~%~A~}" (ts-vn "Đã gán") mat ok (ts-vn "chi tiết") (nreverse loi)))))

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
    (VAT_LIEU :range ,(ts-vl-ten)
              :title ,(ts-vn "Vật liệu"))
    (TYTRONG :value-type :boolean
             :title ,(ts-vn "Ghi cả tỷ trọng")
             :initial-value t))
  ;; doc lai thu vien moi lan mo hop thoai, chon san vat lieu lan truoc
  :after-initialization
  '(progn
     (sd-set-range 'vat_lieu (ts-vl-ten))
     (setq vat_lieu (ts-vl-dau)))
  :ok-action
  '(ts-gan-3d-chay parts vat_lieu tytrong))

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
            ((ts-del-mat p) (setq ok (+ ok 1)))
            (t (push (format nil "~A: ~A" (sd-inq-obj-basename p) (ts-vn "không xoá được")) loi))))
    (ts-bao (format nil "~A: ~D ~A~{~%~A~}" (ts-vn "Đã xoá vật liệu") ok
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


;; ve = t: gui kem cac to ban ve dang mo
(defun ts-tab-mo (viec &optional (cay t) (cum nil) (ve nil))
  (let ((exe (ts-doc-dong "@DIR@/tkc_exe.txt")) (tab (code-char 9)))
    (cond ((or (null exe) (equal exe "") (null (probe-file exe)))
           (ts-bao (ts-vn "Không tìm thấy TKC Design Tools. Hãy mở phần mềm một lần rồi bấm lại.")))
          (t
           (when cay (load "@DIR@/ts_doc_cum.lsp"))
           (if (and cay (null (ts-roots)))
               (ts-bao (ts-vn "Chưa có model nào trong Creo này."))
             (let ((to (if ve (ts-to-ve) nil)))
               (with-open-file (s "@DIR@/yeu_cau.txt" :direction :output :if-exists :supersede
                                  :if-does-not-exist :create :external-format :utf-8)
                 (format s "~A~A~A~%" viec tab (if cay *ts-id* "0"))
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
(defun ts-nut-du-an ()
  (list "DuAn" (ts-vn "Thư mục dự án") '(ts-tools::ts-tab-mo "DUAN") "SolidDesigner/Filing/database"
        (ts-vn "Chọn thư mục dự án để lưu Excel, STEP, DXF của model này") nil))
(defun ts-nut-cap-nhat ()
  (list "CapNhat" (ts-vn "Cập nhật") '(ts-tools::ts-tab-mo "CAPNHAT" nil) "SolidDesigner/ModelManager/refresh"
        (ts-vn "Kiểm tra bản mới của TKC Design Tools") nil))

(defun ts-tab-3d-ds ()
  (list
   (list "TKC_VL" (ts-vn "Vật liệu")
         (list "GanVatLieu" (ts-vn "Gán vật liệu") "ts_gan_3d" "SolidDesigner/Settings/part_properties"
               (ts-vn "Chọn chi tiết trên 3D rồi gán vật liệu và tỷ trọng") t)
         (list "XoaVatLieu" (ts-vn "Xoá vật liệu") "ts_xoa_vl" "SolidDesigner/Delete/delete_part"
               (ts-vn "Xoá vật liệu của các chi tiết đã chọn") nil)
         (list "ThuVien" (ts-vn "Thư viện") '(ts-tools::ts-tab-mo "THUVIEN" nil) "SolidDesigner/Settings/3d_object_settings"
               (ts-vn "Thêm, sửa vật liệu và tỷ trọng") nil))
   (list "TKC_DS" (ts-vn "Danh sách")
         (ts-nut-excel)
         (list "ExcelCum" (ts-vn "Excel theo cụm") "ts_bom_cum" "SolidDesigner/Bom/am_bom_draw"
               (ts-vn "Chọn cụm trên 3D rồi xuất danh sách ra Excel") t)
         (list "PhanLoai" (ts-vn "Phân loại") "ts_phan_loai" "SolidDesigner/Bom/bom_numbers"
               (ts-vn "Xếp chi tiết vào Gia công hoặc Mua ngoài") nil)
         (list "QuyTac" (ts-vn "Quy tắc tên") '(ts-tools::ts-tab-mo "QUYTAC" nil) "SolidDesigner/Bom/bom_settings"
               (ts-vn "Quy tắc phân loại theo tên chi tiết") nil)
         (list "DanhSach" (ts-vn "Xem danh sách") '(ts-tools::ts-tab-mo "MO") "SolidDesigner/View/structure_browser"
               (ts-vn "Mở cửa sổ danh sách để xem và sửa hàng loạt") nil))
   (list "TKC_BV" (ts-vn "Gửi gia công") (ts-nut-xuat))
   (list "TKC_TL" (ts-vn "Thiết lập")
         (ts-nut-du-an)
         (list "HeSoK" (ts-vn "Hệ số K") '(ts-tools::ts-tab-mo "HESOK" nil) "SheetAdvisor/settings"
               (ts-vn "Hệ số K theo vật liệu và độ dày") nil)
         (list "BangRen" (ts-vn "Bảng ren") '(ts-tools::ts-tab-mo "BANGREN" nil) "Annotation/Dimension/dim_set_thread"
               (ts-vn "Đường kính khoan trước khi taro") nil)
         (ts-nut-cap-nhat))))

;; Recorder la cong cu co san cua Creo (goodies)
(defun ts-ghi-thao-tac ()
  (load "recorder")
  (ts-bao (ts-vn "Đã bật Recorder của Creo. Mở Toolbox, bấm Recorder rồi bấm Start để ghi, bấm Stop khi xong.")))

(defun ts-tab-2d-ds ()
  (list (list "TKC_BV2" (ts-vn "Bản vẽ 2D") (ts-nut-khung) (ts-nut-dxf-2d))
        (list "TKC_TL2" (ts-vn "Thiết lập") (ts-nut-du-an) (ts-nut-cap-nhat)
              (list "GhiThaoTac" (ts-vn "Ghi thao tác") '(ts-tools::ts-ghi-thao-tac) "Annotation/Drawing/drawing_settings"
                    (ts-vn "Bật Recorder có sẵn của Creo để ghi mẫu cách dựng bản vẽ") nil))))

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
                        :update-unknown-commands (equal (first x) "CapNhat"))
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
      (format s "~A ~{~A~}~%" (if (member tab *ts-tab-da* :test #'equal) "co" "khong")
              (mapcar #'(lambda (v) (if v "1" "0")) (nreverse kq))))))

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
