;; ts_bom3d.lsp - TKC BOM 3D: bang BOM ngay trong Creo 3D, bam dong thi chi tiet noi len, sua va bo khoi BOM tai cho.
;; Khong xoa, khong doi hinh hoc cua model: chi ghi khai bao kem theo chi tiet.
(in-package :ts-tools)
(defvar *ts-b3-ds* nil)          ; cac muc trong BOM
(defvar *ts-b3-bo* nil)          ; cac muc da bo khoi BOM
(defvar *ts-b3-hang* nil)        ; moi dong: (nhan muc cac-o can-xem)
(defvar *ts-b3-goc* nil)         ; cac cum tong: (nhan cum)
(defvar *ts-b3-r* nil)           ; cum tong dang xem
(defvar *ts-b3-ve* nil)          ; bang: ma-3D da co to ban ve
(defvar *ts-b3-chon* nil)        ; cac muc dang chon
(defvar *ts-b3-cum* nil)         ; cac cum da bam ca cum tren 3D (khong phai mot dong)
(defvar *ts-b3-le* nil)          ; cac muc chon rieng, khong qua cum
(defvar *ts-b3-boqua* 0)         ; so dong mua ngoai nam trong cum da bam, khong chon
(defvar *ts-b3-tam* nil)         ; bang: ma-3D -> (day) neu dang tam, :khong neu khong phai
(defvar *ts-b3-v* nil)           ; gia tri dua len hop thoai
(defvar *ts-b3-lt* nil) (defvar *ts-b3-dt* nil) (defvar *ts-b3-cu* nil)
;; Nap lai khi Creo dang mo (vua cap nhat): bang cua ban truoc co the khac so cot. Bo het bang cu, ten bang theo ban nen khong bao gio dung lai
(dolist (x (list *ts-b3-dt* "TKC-BOM3D-DTAB" "TKC-BOM3D-2-DTAB" "TKC-BOM3D-3-DTAB"))
  (when (and x (ts-goi "SD-DISPLAY-TABLE-P" x)) (ts-goi "SD-HIDE-DISPLAY-TABLE" x :ignorePin t) (ts-goi "SD-DESTROY-DISPLAY-TABLE" x)))
(dolist (x (list *ts-b3-lt* "TKC-BOM3D-LTAB" "TKC-BOM3D-2-LTAB" "TKC-BOM3D-3-LTAB"))
  (when (and x (ts-goi "SD-LOGICAL-TABLE-P" x)) (ts-goi "SD-DESTROY-LOGICAL-TABLE" x)))
(setq *ts-b3-lt* "TKC-BOM3D-@BAN@-LTAB" *ts-b3-dt* "TKC-BOM3D-@BAN@-DTAB" *ts-b3-cu* nil)

;; ---- cum tong: cum da dat ma (Danh so 3D), khong co thi cac cum ngoai cung
(defun ts-b3-tim-goc ()
  (let ((l nil) (n 0) (roi nil))
    (labels ((di (o) (dolist (k (ts-con o))
                       (unless (sd-inq-part-p k)
                         (when (and (sd-inq-assembly-p k) (sd-inq-item-attribute k "TKC_GOC" :values :attachment :contents)
                                    (not (member (sd-inq-obj-contents-sysid k) roi :test #'equal)))
                           (push (sd-inq-obj-contents-sysid k) roi) (push k l))
                         (di k)))))
      (di (sd-pathname-to-obj "/")))
    (setq l (nreverse l))
    (dolist (k (ts-con (sd-pathname-to-obj "/")))
      (when (and (sd-inq-assembly-p k) (not (member (sd-inq-obj-contents-sysid k) roi :test #'equal)))
        (push (sd-inq-obj-contents-sysid k) roi) (setq l (append l (list k)))))
    ;; duoi moi cum tong la cac cum con cua no, de xem bang rieng (chinh la Partlist tren ban ve cum con)
    (setq *ts-bom-mua* (ts-mua-ngoai) *ts-bom-coso* (make-hash-table :test #'equal))
    (when (fboundp 'ts-kb-dem) (funcall 'ts-kb-dem))
    (let ((ra nil))
      (dolist (k l)
        (push (list k nil) ra)
        (dolist (c (ts-bom-cac-cum k)) (unless (member (sd-inq-obj-contents-sysid c) roi :test #'equal) (push (sd-inq-obj-contents-sysid c) roi) (push (list c t) ra))))
      (setq *ts-b3-goc* (mapcar #'(lambda (x) (setq n (+ n 1)) (list (format nil "~D" n) (first x) (second x))) (nreverse ra))))))
(defun ts-b3-goc-range ()
  (or (mapcar #'(lambda (x) (list (first x) :label (format nil "~A~A" (if (third x) "   - " "") (sd-inq-obj-basename (second x))))) *ts-b3-goc*)
      (list (list "0" :label (ts-vn "(chưa có cụm nào)")))))

;; ---- tinh lai bang tu 3D
(defun ts-b3-co-ve ()            ; cac ma-3D da co to, theo so_ban_ve.txt
  (setq *ts-b3-ve* (make-hash-table :test #'equal))
  (when (probe-file "@DIR@/so_ban_ve.txt")
    (with-open-file (s "@DIR@/so_ban_ve.txt" :direction :input :external-format :utf-8)
      (let ((l nil) (v nil))
        (loop (setq l (read-line s nil nil)) (when (null l) (return))
              (setq v (ts-tach l)) (when (> (length v) 3) (setf (gethash (third v) *ts-b3-ve*) t))))))
  ;; va cac to dang mo trong Creo nay: to vua tao chua kip ghi vao so_ban_ve.txt
  (when (and (fboundp 'ts-kt-owner0) (find-symbol "SD-AM-INQ-ALL-SHEETS" "OLI") (fboundp (find-symbol "SD-AM-INQ-ALL-SHEETS" "OLI")))
    (dolist (s (ts-goi "SD-AM-INQ-ALL-SHEETS")) (let ((o (funcall 'ts-kt-owner0 s))) (when o (setf (gethash (sd-inq-obj-contents-sysid o) *ts-b3-ve*) t))))))
(defun ts-b3-thieu (m)           ; (chua-vat-lieu chua-ban-ve chua-phan-loai)
  (let ((o (aref m 2)) (k (aref m 3)))
    (list (and (member k '(:gc :la)) (sd-inq-part-p o) (null (ts-bom-co (ts-mat o))))
          (and (member k '(:gc :cum :la)) (not (gethash (aref m 1) *ts-b3-ve*)))
          (eq k :la))))
(defun ts-b3-tt (th)
  (let ((r nil))
    (when (third th) (push (ts-vn "chưa phân loại") r))
    (when (first th) (push (ts-vn "chưa vật liệu") r))
    (when (second th) (push (ts-vn "chưa có bản vẽ") r))
    (format nil "~{~A~^, ~}" (nreverse r))))
;; Treatment, Finish da co cot rieng nen Note chi con: loai dac biet va ghi chu cua nguoi dung
(defun ts-b3-note (m)
  (let* ((o (aref m 2)) (k (aref m 3)) (l nil))
    (cond ((ts-bom-sp-p m) (push (ts-vn "Sản phẩm") l))
          ((eq k :mua) (push (ts-vn "Mua ngoài") l))
          ((member (ts-cum-loai o) '("H" "G") :test #'equal) (push (ts-vn "Cụm hàn") l)))
    (when (ts-bom-kc-p m) (push (ts-vn "Kết cấu") l))
    (when (ts-bom-co (ts-bom-kb o :NOTE)) (push (ts-bom-kb o :NOTE) l))
    (format nil "~{~A~^, ~}" (nreverse l))))
(defun ts-b3-dong (m nhan bo)
  (setq *ts-bom-muc* m)
  (let* ((o (aref m 2)) (th (ts-b3-thieu m))
         (l (list nhan (if (eq (aref m 3) :mua) (ts-bom-ten-mua m) (ts-bom-c-ten o)) (ts-bom-c-sl o) (ts-bom-c-so o) (ts-bom-c-vl o)
                  (ts-bom-c-chung o) (ts-b3-note m) (if bo (ts-vn "ĐÃ BỎ KHỎI BOM") (ts-b3-tt th)) (sd-inq-obj-basename o)
                  (if (sd-inq-part-p o) (ts-xl o :NHIET) "") (if (sd-inq-part-p o) (ts-xl o :BEMAT) ""))))
    (setq *ts-bom-muc* nil)
    (list nhan m l (if bo nil th) bo)))
(defun ts-b3-tinh ()
  (let ((n 0) (g nil))
    (setq *ts-b3-ds* nil *ts-b3-bo* nil *ts-b3-hang* nil)
    (when *ts-b3-r*
      (setq *ts-bom-2d* nil *ts-bom-mua* (ts-mua-ngoai) *ts-bom-goc* (make-hash-table :test #'equal) *ts-bom-cu* (make-hash-table :test #'equal)
            *ts-bom-coso* (make-hash-table :test #'equal) *ts-bom-day* (sd-inq-obj-contents-sysid (ts-bom-goc-cua *ts-b3-r*)) *ts-bom-so* "" *ts-bom-cua0* (list nil :het)
            *ts-bom-la-tong* (equal *ts-bom-day* (sd-inq-obj-contents-sysid *ts-b3-r*)) *ts-bom-muc* nil *ts-bom-le* 0 *ts-bom-nuot* 0)
      (unless *ts-bom-la-tong* (setq *ts-bom-so* (ts-tkc-doc *ts-b3-r* "TKC_SO" :SO)))
      (ts-bom-gom-goc (sd-pathname-to-obj "/"))
      (setq g (gethash *ts-bom-day* *ts-bom-goc*) *ts-bom-ma* (ts-bom-co (first g)) *ts-bom-ten* (ts-bom-co (second g)))
      (setq *ts-b3-ds* (ts-bom-cay *ts-b3-r*) *ts-b3-bo* (copy-list *ts-bom-bo*))
      ;; ben 2D phai quet lai: khai bao co the vua doi
      (when (boundp '*ts-bom-r-id*) (set '*ts-bom-r-id* nil))
      (dolist (m *ts-b3-ds*) (push (ts-b3-dong m (aref m 9) nil) *ts-b3-hang*))
      (setq n 0)
      (dolist (m *ts-b3-bo*) (setq n (+ n 1)) (push (ts-b3-dong m (format nil "x~D" n) t) *ts-b3-hang*))
      (setq *ts-b3-hang* (nreverse *ts-b3-hang*)))
    (length *ts-b3-ds*)))

;; ---- do xem chi tiet co phai dang tam khong. Chi do khi nguoi dung bam nhom "Co dang tam"
;; day = 2 x the tich / dien tich; phai mong (den 6 mm), mat rong, va phan lon be mat la mat phang (loai truc, ong)
(defvar *ts-b3-o* nil)
(defun ts-b3-do (l) (let ((v (eval (list 'sd-call-cmds l :failure nil)))) (when (consp v) (setq v (first v))) (if (numberp v) v nil)))
(defun ts-b3-phang (dt)          ; t neu mat phang chiem tu nua dien tich tro len
  (let ((l (eval '(sd-call-cmds (get_selection :focus_type *sd-plane-seltype* :select :selected_part *ts-b3-o* :all_3d) :failure nil))) (tong 0) (n 0) (co nil) (x nil) (o *ts-b3-o*))
    (unless (listp l) (setq l (list l)))
    (dolist (f l)
      (when (or (> n 80) (> (* 2 tong) dt)) (return))
      (setq n (+ n 1) *ts-b3-o* f x (ts-b3-do '(get_vol_prop :for_face *ts-b3-o* :area)))
      (when x (setq co t tong (+ tong x))))
    (setq *ts-b3-o* o)
    (or (not co) (>= (* 2 tong) dt)))) ; Creo khong do duoc tung mat thi bo qua buoc nay, nguoi dung tu xem lai
(defun ts-b3-do-tam (o)          ; (day the-tich dien-tich) hoac nil
  (let ((sm (ts-goi "SD-INQ-PART-SHEET-METAL-MATERIAL" o)) (v nil) (a nil) (d nil))
    (setq *ts-b3-o* o)
    (cond ((consp sm) (list (if (numberp (second sm)) (second sm) 0) 0 0))
          (t (setq v (ts-b3-do '(get_vol_prop :for_part :part *ts-b3-o* :volume)) a (ts-b3-do '(get_vol_prop :for_part :part *ts-b3-o* :area)))
             (if (and v a (> v 0) (> a 0))
                 (progn (setq d (/ (* 2.0 v) a))
                        (if (and (<= d 6.0) (>= a (* 120 d d)) (ts-b3-phang a)) (list d v a) nil))
               :loi)))))
(defun ts-b3-do-het ()           ; do moi chi tiet tu lam; tra ve so chi tiet khong do duoc
  (let ((loi 0) (k nil) (id nil))
    (unless *ts-b3-tam* (setq *ts-b3-tam* (make-hash-table :test #'equal)))
    (with-open-file (s "@DIR@/nhat_ky_tam.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
      (dolist (m *ts-b3-ds*)
        (when (and (member (aref m 3) '(:gc :la)) (sd-inq-part-p (aref m 2)))
          (setq id (aref m 1))
          (unless (gethash id *ts-b3-tam*)
            (setq k (ts-b3-do-tam (aref m 2)))
            (if (eq k :loi) (setq loi (+ loi 1)) (setf (gethash id *ts-b3-tam*) (or k :khong)))
            (format s "~A ~A~%" (aref m 7) k)))))
    (setq *ts-b3-o* nil)
    loi))
(defun ts-b3-tam-p (m) (and *ts-b3-tam* (consp (gethash (aref m 1) *ts-b3-tam*)) (member (aref m 3) '(:gc :la)) (not (ts-bom-kc-p m)) t))

;; ---- nhom de loc va lam noi
(defun ts-b3-thuoc (h nhom)
  (let ((m (second h)) (th (fourth h)) (bo (fifth h)))
    (cond ((equal nhom "BO") bo)
          (bo (equal nhom "TAT"))
          ((equal nhom "XEM") (some #'identity th))
          ((equal nhom "VL") (first th)) ((equal nhom "BV") (second th)) ((equal nhom "PL") (third th))
          ((equal nhom "GC") (and (member (aref m 3) '(:gc :cum :la)) (not (ts-bom-kc-p m))))
          ((equal nhom "KC") (ts-bom-kc-p m))
          ((equal nhom "TAM") (ts-b3-tam-p m))
          ((equal nhom "MUA") (and (eq (aref m 3) :mua) (not (ts-bom-sp-p m))))
          ((equal nhom "SP") (ts-bom-sp-p m))
          (t t))))
(defun ts-b3-loc (nhom) (remove-if-not #'(lambda (h) (ts-b3-thuoc h nhom)) *ts-b3-hang*))
(defun ts-b3-nhom-range ()
  (mapcar #'(lambda (x) (list (first x) :label (format nil "~A  (~A)" (second x)
                                                       (cond ((equal (first x) "TAT") (length *ts-b3-ds*))
                                                             ((and (equal (first x) "TAM") (null *ts-b3-tam*)) "?")
                                                             (t (length (ts-b3-loc (first x))))))))
          (list (list "TAT" (ts-vn "Tất cả")) (list "XEM" (ts-vn "Cần xem lại")) (list "VL" (ts-vn "Chưa gán vật liệu"))
                (list "BV" (ts-vn "Chưa có bản vẽ")) (list "PL" (ts-vn "Chưa phân loại")) (list "GC" (ts-vn "Gia công"))
                (list "KC" (ts-vn "Kết cấu"))
                (list "TAM" (ts-vn "Có dạng tấm, chưa xếp Kết cấu")) (list "MUA" (ts-vn "Mua ngoài")) (list "SP" (ts-vn "Sản phẩm (có sẵn)")) (list "BO" (ts-vn "Đã bỏ khỏi BOM")))))

;; ---- chi tiet 3D cua mot muc (cum mua ngoai: moi chi tiet ben trong)
(defun ts-b3-ct (o) (if (sd-inq-part-p o) (list o) (let ((l nil)) (dolist (k (ts-con o)) (setq l (append l (ts-b3-ct k)))) l)))
(defun ts-b3-vat (m) (let ((l nil)) (dolist (o (aref m 8)) (setq l (append (ts-b3-ct o) l))) (remove-duplicates l :test #'equal)))
(defun ts-b3-vat-nhom (nhom) (let ((l nil)) (dolist (h (ts-b3-loc nhom)) (setq l (append (ts-b3-vat (second h)) l))) l))

;; ---- cum con: gon mot dong hay xo ra
(defun ts-b3-cum-p (m) (and (eq (aref m 3) :cum) (not (equal (ts-bom-kb (aref m 2) :BO) "1"))))
;; hai o rieng Gon, Xo ra: Creo khong bao khi bam lai dung o vua bam, nen khong dung chung mot o cho hai viec
(defun ts-b3-xo-chu (h xo)
  (let ((m (second h))) (cond ((or (fifth h) (not (ts-b3-cum-p m))) "") ((if (ts-bom-xo-p (aref m 2)) xo (not xo)) "[x]") (t "[  ]"))))
(defun ts-b3-xo (os xo)          ; doi cac cum os, tinh lai bang. Tra ve cau bao
  (let ((ok 0) (hong 0))
    (dolist (o os) (if (ts-bom-xo-ghi o xo) (setq ok (+ ok 1)) (setq hong (+ hong 1))))
    (ts-b3-tinh) (ts-b3-bo-chon)
    (format nil "~A ~D ~A~A" (if xo (ts-vn "Đã xổ ra") (ts-vn "Đã để gọn")) ok (ts-vn "cụm")
            (if (> hong 0) (format nil ", ~D ~A" hong (ts-vn "cụm chỉ đọc không đổi được")) ""))))
(defun ts-b3-xo-het (xo) (if *ts-b3-r* (ts-b3-xo (ts-bom-cac-cum *ts-b3-r*) xo) ""))

;; ---- bang cua Creo
(defvar *ts-b3-cot* nil)
(setq *ts-b3-cot* '(:chon :no :gon :xo :goc :ten :ma :sl :vl :nhiet :bemat :chung :note :tt :sua))
(defvar *ts-b3-nhom* "TAT")      ; nhom dang hien tren bang
(defvar *ts-b3-cu* nil)          ; noi dung dang hien
(defvar *ts-b3-cu-no* nil)       ; so dong cua tung hang dang hien
(defun ts-b3-o-bang (h)          ; cac o cua mot hang, dung thu tu cot
  (let ((l (third h)))
    (list (if (member (second h) *ts-b3-chon* :test #'eq) "[x]" "[  ]") (first l) (ts-b3-xo-chu h nil) (ts-b3-xo-chu h t) (ninth l) (second l) (fourth l) (third l) (fifth l)
          (nth 9 l) (nth 10 l) (sixth l) (seventh l) (eighth l) (ts-vn "Sửa"))))
(defun ts-b3-ghi-o (cu ds)       ; chi ghi cac o khac nhau de bang khong nhay ve dau. nil neu khong ghi duoc
  (let ((n 0) (i 0) (ok t))
    (cond ((/= (length cu) (length ds)) nil)
          (t (mapc #'(lambda (a b) (mapc #'(lambda (x y) (unless (equal x y) (setq n (+ n 1)))) a b)) cu ds)
             (when (<= n 150)
               (mapc #'(lambda (a b)
                         (mapc #'(lambda (x y c) (when (and ok (not (equal x y)))
                                                   (setq ok (ts-goi "SD-WRITE-LOGICAL-TABLE-CELL" *ts-b3-lt* :row i :column c :value y))))
                               a b *ts-b3-cot*)
                         (setq i (+ i 1)))
                     cu ds)
               ok)))))
(defun ts-b3-bang (nhom)
  (setq *ts-b3-nhom* nhom)
  (let* ((hs (ts-b3-loc nhom)) (ds (mapcar #'ts-b3-o-bang hs)) (co (ts-goi "SD-LOGICAL-TABLE-P" *ts-b3-lt*)))
    (cond ((and co *ts-b3-cu* (ts-b3-ghi-o *ts-b3-cu* ds)) t)
          (co (ts-goi "SD-CHANGE-LOGICAL-TABLE-CONTENTS" *ts-b3-lt* :contents ds))
          (t (ts-goi "SD-CREATE-LOGICAL-TABLE" *ts-b3-lt* :columns *ts-b3-cot*
                     :columnNames (list (ts-vn "Chọn") "No." (ts-vn "Gọn") (ts-vn "Xổ ra") (ts-vn "Tên 3D") "Part Name" "Draw No" "Q.ty" "Material" "Treatment" "Finish" (ts-vn "Dùng chung") "Note" (ts-vn "Cần xem") (ts-vn "Sửa"))
                     :types (mapcar #'(lambda (c) c :string) *ts-b3-cot*) :contents ds)))
    (setq *ts-b3-cu* ds *ts-b3-cu-no* (mapcar #'first hs))
    (unless (ts-goi "SD-DISPLAY-TABLE-P" *ts-b3-dt*)
      (ts-goi "SD-CREATE-DISPLAY-TABLE" *ts-b3-dt* :logicalTable *ts-b3-lt* :tableTitle (ts-vn "TKC BOM 3D (bảng)")
              :columns *ts-b3-cot* :columnSortUI t :displayWidth '(900 1440) :displayHeight '(200 255) :selectionMode :single-cell
              :applyAction nil :bottomLine nil :selectionAction 'ts-b3-bam))))
;; Hien bang duoi hop thoai. Creo khong cho biet vi tri khung nhin nen goi phan mem (chay ngam) dat lai cho chinh xac
(defun ts-b3-hien ()
  (or (ts-goi "SD-SHOW-DISPLAY-TABLE" *ts-b3-dt* :position '(nil :mouse_relative 50 520))
      (ts-goi "SD-SHOW-DISPLAY-TABLE" *ts-b3-dt*))
  (let ((exe (ts-doc-dong "@DIR@/tkc_exe.txt")))
    (when (and exe (not (equal exe "")) (probe-file exe))
      (ts-goi "SD-SHELL-EXECUTE" "open" exe "xep_bom" nil 0))))
(defun ts-b3-an () (when (ts-goi "SD-DISPLAY-TABLE-P" *ts-b3-dt*) (ts-goi "SD-HIDE-DISPLAY-TABLE" *ts-b3-dt* :ignorePin t)))
(defvar *ts-b3-dang* nil)        ; hop thoai dang mo: :chinh, :sua
(defvar *ts-b3-chuyen* nil)      ; t: dang chuyen giua hai hop thoai, giu bang lai
(defvar *ts-b3-tiep* nil)        ; t: mo lai hop thoai chinh, giu nguyen nhom va dong dang chon
;; bam mot o tren bang. Cot Chon: them, bot dong (T). Cot Sua: mo hop thoai sua (S). O khac: chi dong do (C)
(defun ts-b3-bam (tb)
  (let* ((c (ts-goi "SD-GET-DISPLAY-TABLE-SELECTION" tb :units :internal)) (i (if (consp c) (first c) nil)) (cot (if (consp c) (second c) nil)) (no nil))
    (when (consp i) (setq i (first i)))
    (setq *ts-b3-chuyen* nil)
    (when (and (integerp i) (>= i 0)) (setq no (nth i *ts-b3-cu-no*)))
    (when (and no *ts-b3-dang*)
      (ts-goi "SD-PUT-BUFFER" (format nil ":dong ~S" (format nil "~A ~A" (cond ((eq cot :chon) "T") ((eq cot :sua) "S") ((eq cot :xo) "X") ((eq cot :gon) "G") (t "C")) no))))))
(defun ts-b3-nha () (ts-goi "SD-RESET-DISPLAY-TABLE-SELECTION" *ts-b3-dt*)) ; de bam lai dung o do van co tac dung
(defun ts-b3-nhan (s)            ; xu ly chuoi tu bang hoac so dong go tay. t neu la nut Sua
  (let* ((k (if (and (> (length s) 2) (char= (char s 1) #\Space)) (char s 0) nil)) (l (ts-b3-theo-no (if k (subseq s 2) s))) (m (first l)) (cu *ts-b3-chon*))
    (when (member k '(#\X #\G)) (ts-b3-nha))
    (cond ((and (member k '(#\X #\G)) m (ts-b3-cum-p m))
           (unless (eq (ts-bom-xo-p (aref m 2)) (eql k #\X)) (ts-b3-xo (ts-b3-doc-hd m) (eql k #\X))))
          ((and (eql k #\S) m (rest cu) (member m cu :test #'eq)) nil) ; dong nam trong cac dong dang chon: sua ca loat
          ((and (eql k #\T) m)
           (setq *ts-b3-cum* nil *ts-b3-le* nil *ts-b3-boqua* 0)
           (setq l (if (member m cu :test #'eq) (remove m cu :test #'eq) (cons m cu)))
           (ts-b3-lay (remove-if-not #'(lambda (x) (member x l :test #'eq)) (mapcar #'second *ts-b3-hang*))))
          (t (setq *ts-b3-cum* nil *ts-b3-le* nil *ts-b3-boqua* 0) (ts-b3-lay l)))
    (ts-b3-bang *ts-b3-nhom*)
    (ts-b3-nha)
    (and (eql k #\S) *ts-b3-chon* t)))
(defun ts-b3-mo-sua ()
  (when *ts-b3-chon* (setq *ts-b3-chuyen* t) (ts-goi "SD-PUT-BUFFER" "ts_bom3d_sua")))
(defun ts-b3-mo-lai () (setq *ts-b3-chuyen* t *ts-b3-tiep* t) (ts-goi "SD-PUT-BUFFER" "ts_bom3d"))
(defun ts-b3-dong-lai ()         ; hop thoai dong: chi giu bang khi dang chuyen sang hop thoai kia
  (setq *ts-b3-dang* nil)
  (unless *ts-b3-chuyen* (ts-b3-an) (setq *ts-b3-tiep* nil) (when (fboundp 'ts-cay-xa) (funcall 'ts-cay-xa)))
  (setq *ts-b3-chuyen* nil))

;; ---- chon muc
(defun ts-b3-tach-no (s)         ; "3, 5 x1" -> ("3" "5" "x1")
  (let ((l nil) (c nil))
    (dotimes (i (+ 1 (length s)))
      (let ((k (if (< i (length s)) (char s i) #\,)))
        (if (member k '(#\, #\Space #\;)) (progn (when c (push (coerce (nreverse c) 'string) l)) (setq c nil)) (push k c))))
    (nreverse l)))
(defun ts-b3-theo-no (s)         ; cac muc theo so dong
  (let ((l nil) (h nil))
    (dolist (n (ts-b3-tach-no (or s "")))
      (setq h (find n *ts-b3-hang* :key #'first :test #'string-equal))
      (when h (push (second h) l)))
    (remove-duplicates (nreverse l) :test #'eq)))
(defun ts-b3-ids (o h)           ; ma-3D cua o va moi thu ben trong, ghi vao bang h
  (setf (gethash (sd-inq-obj-contents-sysid o) h) t)
  (unless (sd-inq-part-p o) (dolist (k (ts-con o)) (ts-b3-ids k h)))
  h)
(defun ts-b3-theo-ds (ds)        ; bam chi tiet, cum tren 3D: cac dong lien quan. Ca cum thi khong lay hang mua ben trong
  (let ((ra nil) (h nil) (l nil) (g nil))
    (setq *ts-b3-cum* nil *ts-b3-le* nil *ts-b3-boqua* 0)
    (dolist (o (if (listp ds) ds (list ds)))
      (when o
        (let ((id (sd-inq-obj-contents-sysid o)))
          (setq g (find-if #'(lambda (x) (some #'(lambda (k) (equal (sd-inq-obj-contents-sysid k) id)) (aref (second x) 8))) *ts-b3-hang*))
          (cond ((and g (or (sd-inq-part-p o) (eq (aref (second g) 3) :mua) (fifth g))) (push (second g) ra) (push (second g) *ts-b3-le*))
                ((not (sd-inq-part-p o))
                 (setq h (ts-b3-ids o (make-hash-table :test #'equal)))
                 (setq l (mapcar #'second (remove-if-not #'(lambda (x) (and (not (fifth x)) (some #'(lambda (k) (gethash (sd-inq-obj-contents-sysid k) h)) (aref (second x) 8)))) *ts-b3-hang*)))
                 (when l
                   (push o *ts-b3-cum*)
                   (let ((lam (remove-if #'(lambda (m) (eq (aref m 3) :mua)) l)))
                     (when lam (setq *ts-b3-boqua* (+ *ts-b3-boqua* (- (length l) (length lam))) l lam)))
                   (setq ra (append l ra)))))
          ;; bam trung mot thu nam ben trong hang mua: lay dong cua hang mua do
          (when (and (null g) (null l))
            (setq g (find-if #'(lambda (x) (and (not (sd-inq-part-p (aref (second x) 2)))
                                                (some #'(lambda (k) (gethash id (ts-b3-ids k (make-hash-table :test #'equal)))) (aref (second x) 8)))) *ts-b3-hang*))
            (when g (push (second g) ra) (push (second g) *ts-b3-le*)))
          (setq l nil))))
    (remove-if-not #'(lambda (m) (member m ra :test #'eq)) (mapcar #'second *ts-b3-hang*))))
(defun ts-b3-hang-cua (m) (find m *ts-b3-hang* :key #'second))
(defun ts-b3-doc-hd (m)          ; cac noi dung khac nhau cua mot muc
  (remove-duplicates (aref m 8) :key #'sd-inq-obj-contents-sysid :test #'equal))
(defun ts-b3-chung (l) (cond ((null l) "-") ((every #'(lambda (x) (equal x (first l))) (rest l)) (first l)) (t "*")))
(defun ts-b3-tron (s) (if (equal s "*") "" s))
(defun ts-b3-ct-chon () (remove-if-not #'sd-inq-part-p (mapcar #'(lambda (m) (aref m 2)) *ts-b3-chon*)))
(defun ts-b3-ds-chon (goc l)     ; danh sach de chon: thu vien, gia tri dang dung, va "khac nhau" khi cac chi tiet khong giong nhau
  (let ((ds goc))
    (dolist (x l) (unless (or (equal x "") (member x ds :test #'equal)) (setq ds (append ds (list x)))))
    (if (equal (ts-b3-chung l) "*") (cons (list "*" :label (ts-vn "(đang khác nhau)")) ds) ds)))
(defun ts-b3-loai-ds ()
  (let ((l (list (list "TU" :label (ts-vn "Tự động")) (list "GC" :label (ts-vn "Gia công")) (list "KC" :label (ts-vn "Kết cấu (kim loại tấm)")) (list "MN" :label (ts-vn "Mua ngoài")) (list "SP" :label (ts-vn "Sản phẩm (có sẵn)")))))
    (if (equal (fifth *ts-b3-v*) "*") (cons (list "*" :label (ts-vn "(đang khác nhau)")) l) l)))
(defun ts-b3-kb-loai (o) (let ((s (ts-bom-kb o :LOAI))) (if (equal s "") "TU" s)))
;; (dong ten so-luong ma loai vat-lieu nhiet be-mat ten-rieng ghi-chu trong-bom)
(defun ts-b3-lay (ms)
  (setq *ts-b3-chon* ms)
  (let* ((hs (mapcar #'ts-b3-hang-cua ms)) (l (if hs (third (first hs)) nil)) (os (mapcar #'(lambda (m) (aref m 2)) ms)) (cs (ts-b3-ct-chon)))
    (setq *ts-b3-v*
          (if (null ms) (list "" "" "" "" "TU" "-" "-" "-" "" "" t)
            (list (format nil "~{~A~^, ~}" (mapcar #'first hs))
                  (if (rest ms) (format nil "~D ~A" (length ms) (ts-vn "dòng")) (second l))
                  (if (rest ms) (let ((n 0)) (dolist (m ms) (setq n (+ n (aref m 4)))) (format nil "~D" n)) (third l))
                  (if (or (rest ms) (equal (fourth l) "")) "-" (fourth l))
                  (ts-b3-chung (mapcar #'ts-b3-kb-loai os))
                  (ts-b3-chung (mapcar #'(lambda (o) (ts-tt-tr (ts-mat o))) cs))
                  (ts-b3-chung (mapcar #'(lambda (o) (ts-tt-tr (ts-xl o :NHIET))) cs))
                  (ts-b3-chung (mapcar #'(lambda (o) (ts-tt-tr (ts-xl o :BEMAT))) cs))
                  (if (rest ms) "" (ts-bom-kb (first os) :TEN))
                  (ts-b3-tron (ts-b3-chung (mapcar #'(lambda (o) (ts-bom-kb o :NOTE)) os)))
                  (notany #'fifth hs))))
    *ts-b3-v*))
(defun ts-b3-noi () (let ((l nil)) (dolist (m *ts-b3-chon*) (setq l (append (ts-b3-vat m) l))) l))
(defun ts-b3-chu ()              ; cau mo ta phan dang chon
  (let* ((h (if *ts-b3-chon* (ts-b3-hang-cua (first *ts-b3-chon*)) nil)) (tt (if h (eighth (third h)) "")))
    (cond ((null h) (ts-vn "chưa chọn"))
          ((> *ts-b3-boqua* 0) (format nil "~A ~D ~A" (ts-vn "Không chọn") *ts-b3-boqua* (ts-vn "dòng hàng mua trong cụm")))
          ((rest *ts-b3-chon*) (format nil "~D ~A" (length *ts-b3-chon*) (ts-vn "dòng")))
          ((null (ts-b3-vat (first *ts-b3-chon*))) (ts-vn "Cụm này rỗng: không có chi tiết nào để làm nổi"))
          ((equal tt "") (ts-vn "Đủ thông tin")) (t tt))))

;; ---- sua: ghi vao model roi tinh lai ca bang. Tra ve cau bao
(defun ts-b3-kb-o (o muc v)      ; ghi khai bao rieng cho mot noi dung
  (if (member muc '(:LOAI :BO))
      (ts-tkc-ghi o "TKC_BOM" :LOAI (if (eq muc :LOAI) v (ts-bom-kb o :LOAI)) :BO (if (eq muc :BO) v (ts-bom-kb o :BO)))
    (ts-tkc-ghi o "TKC_BOMG" :NOTE (if (eq muc :NOTE) v (ts-bom-kb o :NOTE)) :TEN (if (eq muc :TEN) v (ts-bom-kb o :TEN)))))
(defun ts-b3-loai-o (o v)        ; loai cua mot chi tiet: ghi vao model va bao cho phan mem
  (let ((ok (ts-b3-kb-o o :LOAI v))) (when (and ok (sd-inq-part-p o)) (ts-tt-ghi o :loai (if (equal v "") "TU" v) nil)) ok))
(defun ts-b3-sua-muc (m muc v)   ; mot dong. t neu ghi duoc het
  (let ((ok t) (hang-mua (eq (aref m 3) :mua)))
    (dolist (o (ts-b3-doc-hd m))
      (cond ((member muc '(:vl :nhiet :bemat))
             (let ((s (ts-tt-gt v)))
               (ts-tt-ghi o muc v t)
               (unless (equal s (cond ((eq muc :vl) (ts-mat o)) ((eq muc :nhiet) (ts-xl o :NHIET)) (t (ts-xl o :BEMAT)))) (setq ok nil))))
            ((not (eq muc :LOAI)) (unless (ts-b3-kb-o o muc v) (setq ok nil)))
            (t (unless (ts-b3-loai-o o v) (setq ok nil))
               ;; ca cum doi sang gia cong, ket cau: chi tiet ben trong theo loai do. "Tu dong" chi go khai bao cua cum. Cum han thi khong dong den hang mua o trong
               (unless (or (sd-inq-part-p o) (not (member v '("GC" "KC") :test #'equal)))
                 (dolist (k (ts-gop (ts-b3-ct o)))
                   (when (or hang-mua (not (eq (ts-bom-xep k) :mua))) (unless (ts-b3-loai-o k v) (setq ok nil))))))))
    ok))
(defun ts-b3-goc-p (o) (or (equal (sd-inq-obj-contents-sysid o) *ts-bom-day*) (sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents)))
(defun ts-b3-sua (muc v)
  (let ((ms *ts-b3-chon*) (cums (ts-gop *ts-b3-cum*)) (ok 0) (hong 0) (qua 0) (nho nil))
    (cond ((null ms) (ts-vn "Hãy chọn dòng trước"))
          ((equal v "*") "")
          ((and (eq muc :TEN) (rest ms)) (ts-vn "Tên chỉ đặt được cho từng dòng một"))
          ((and cums (or (and (eq muc :LOAI) (member v '("MN" "SP") :test #'equal)) (and (eq muc :BO) (equal v "1"))) (some #'ts-b3-goc-p cums))
           (ts-vn "Đây là cụm tổng, không thể xếp mua ngoài, sản phẩm hay bỏ cả cụm tổng"))
          (t
           (setq nho (append (mapcar #'(lambda (o) (sd-inq-obj-contents-sysid o)) cums)
                             (mapcar #'(lambda (m) (sd-inq-obj-contents-sysid (aref m 2))) ms)))
           ;; mua ngoai hoac bo ca cum: ghi len chinh cum do, thanh mot dong. Khong dong den chi tiet dung chung o cum khac
           (when (and cums (or (and (eq muc :LOAI) (member v '("MN" "SP") :test #'equal)) (and (eq muc :BO) (equal v "1"))))
             (dolist (o cums) (if (ts-b3-kb-o o muc v) (setq ok (+ ok 1)) (setq hong (+ hong 1))))
             (setq ms *ts-b3-le*))
           (dolist (m ms)
             (cond ((and (member muc '(:vl :nhiet :bemat)) (not (sd-inq-part-p (aref m 2)))) (setq qua (+ qua 1)))
                   ;; cum lap: Gia cong, Ket cau la cua tung chi tiet, khong doi lay ca cum
                   ((and (eq muc :LOAI) (member v '("GC" "KC") :test #'equal) (eq (aref m 3) :cum) (not (member (ts-bom-kieu (aref m 2)) '("H" "G") :test #'equal))) (setq qua (+ qua 1)))
                   ((ts-b3-sua-muc m muc v) (setq ok (+ ok 1)))
                   (t (setq hong (+ hong 1)))))
           (ts-b3-tinh)
           (setq *ts-b3-cum* nil *ts-b3-le* nil *ts-b3-boqua* 0)
           (setq *ts-b3-chon* (ts-b3-tim-lai nho))
           (format nil "~A~A~A"
                   (cond ((= ok 0) "") ((and (eq muc :BO) (equal v "1")) (format nil "~A ~D ~A" (ts-vn "Đã bỏ") ok (ts-vn "dòng khỏi BOM, 3D vẫn còn.")))
                         ((eq muc :BO) (format nil "~A ~D ~A" (ts-vn "Đã đưa lại") ok (ts-vn "dòng vào BOM."))) (t (format nil "~A ~D ~A" (ts-vn "Đã ghi") ok (ts-vn "dòng."))))
                   (if (> hong 0) (format nil " ~D ~A" hong (ts-vn "dòng KHÔNG ghi được (chỉ đọc).")) "")
                   (if (> qua 0) (format nil " ~A ~D ~A" (ts-vn "Bỏ qua") qua (ts-vn "cụm: mục này chỉ gán cho chi tiết.")) ""))))))
(defun ts-b3-tim-lai (ids)       ; sau khi tinh lai: cac dong chua nhung thu vua chon
  (mapcar #'second (remove-if-not #'(lambda (h) (some #'(lambda (o) (member (sd-inq-obj-contents-sysid o) ids :test #'equal)) (aref (second h) 8))) *ts-b3-hang*)))

(defvar *ts-b3-dat* nil)         ; doan lenh dua *ts-b3-v* len cac o chung cua hai hop thoai
(setq *ts-b3-dat*
      '((setq dong (nth 0 *ts-b3-v*)) (setq b_ten (nth 1 *ts-b3-v*)) (setq b_sl (nth 2 *ts-b3-v*)) (setq b_ma (nth 3 *ts-b3-v*))
        (setq noi (if *ts-b3-chon* (ts-b3-noi) (if (equal *ts-b3-nhom* "TAT") nil (ts-b3-vat-nhom *ts-b3-nhom*))))
        (setq b_tt (ts-b3-chu))))
(defvar *ts-b3-dat2* nil)        ; them cac o sua
(setq *ts-b3-dat2*
      (append *ts-b3-dat*
      '((let ((c (ts-b3-ct-chon)))
          (sd-set-range 'loai_b (ts-b3-loai-ds))
          (sd-set-range 'vl_b (ts-b3-ds-chon (ts-tt-vl-ds nil) (mapcar #'(lambda (o) (ts-mat o)) c)))
          (sd-set-range 'nhiet_b (ts-b3-ds-chon (ts-tt-xl-ds "N" :NHIET nil) (mapcar #'(lambda (o) (ts-xl o :NHIET)) c)))
          (sd-set-range 'bemat_b (ts-b3-ds-chon (ts-tt-xl-ds "B" :BEMAT nil) (mapcar #'(lambda (o) (ts-xl o :BEMAT)) c))))
        (setq loai_b (nth 4 *ts-b3-v*)) (setq vl_b (nth 5 *ts-b3-v*)) (setq nhiet_b (nth 6 *ts-b3-v*)) (setq bemat_b (nth 7 *ts-b3-v*))
        (setq ten_b (nth 8 *ts-b3-v*)) (setq note_b (nth 9 *ts-b3-v*)) (setq trong_b (nth 10 *ts-b3-v*)))))
(defun ts-b3-lam-moi ()          ; sau khi sua: ghi lai bang, giu cac dong dang chon
  (ts-b3-lay *ts-b3-chon*)
  (ts-b3-bang *ts-b3-nhom*))
(defun ts-b3-bo-chon () (setq *ts-b3-cum* nil *ts-b3-le* nil *ts-b3-boqua* 0) (ts-b3-lay nil))
(defun ts-b3-goc-so ()           ; so cua cum tong dang xem trong danh sach
  (let ((g (find-if #'(lambda (x) (and *ts-b3-r* (equal (sd-inq-obj-contents-sysid (second x)) (sd-inq-obj-contents-sysid *ts-b3-r*)))) *ts-b3-goc*)))
    (if g (first g) (if *ts-b3-goc* "1" "0"))))
(defun ts-b3-chon-3d (ds)        ; chon tren 3D. Cau bao neu khong co dong nao
  (ts-b3-lay (ts-b3-theo-ds ds))
  (ts-b3-bang *ts-b3-nhom*)
  (if *ts-b3-chon* "" (ts-vn "Phần đã chọn không thuộc cụm tổng đang xem")))

;; ---- hop thoai chinh: xem, loc, chon
(sd-defdialog 'ts_bom3d
  :dialog-title (ts-vn "TKC BOM 3D")
  :toolbox-button nil
  :variables
  `((GOC_B :range ,(ts-b3-goc-range) :initial-value "0" :title ,(ts-vn "BOM của cụm")
           :after-input (progn (setq *ts-b3-r* (second (assoc goc_b *ts-b3-goc* :test #'equal))) (setq *ts-b3-tam* nil) (ts-b3-tinh) (ts-b3-bo-chon)
                               (sd-set-range 'nhom (ts-b3-nhom-range)) (setq nhom "TAT") (ts-b3-bang "TAT") ,@*ts-b3-dat* (setq kq_b "")))
    (NHOM :range (("TAT" :label ,(ts-vn "Tất cả"))) :initial-value "TAT" :title ,(ts-vn "Xem nhóm")
          :after-input (let ((loi 0))
                         (when (equal nhom "TAM") (setq loi (ts-b3-do-het)) (sd-set-range 'nhom (ts-b3-nhom-range)) (setq nhom "TAM"))
                         (ts-b3-bo-chon) (ts-b3-bang nhom) ,@*ts-b3-dat*
                         (setq kq_b (cond ((> loi 0) (format nil "~D ~A" loi (ts-vn "chi tiết không đo được chiều dày")))
                                          ((equal nhom "TAM") (ts-vn "Xem các chi tiết đang nổi, bấm Chọn hết rồi Sửa, đổi Loại sang Kết cấu")) (t "")))))
    (HET_B :push-action (progn (ts-b3-bo-chon) (ts-b3-lay (mapcar #'second (ts-b3-loc nhom))) (ts-b3-bang nhom) ,@*ts-b3-dat* (setq kq_b "")) :title ,(ts-vn "Chọn hết"))
    (BO_B :push-action (progn (ts-b3-bo-chon) (ts-b3-bang nhom) ,@*ts-b3-dat* (setq kq_b "")) :title ,(ts-vn "Bỏ chọn"))
    (XO_B :push-action (let ((s (ts-b3-xo-het t))) (sd-set-range 'nhom (ts-b3-nhom-range)) (setq nhom *ts-b3-nhom*) (ts-b3-bang nhom) ,@*ts-b3-dat* (setq kq_b s)) :title ,(ts-vn "Xổ hết"))
    (GON_B :push-action (let ((s (ts-b3-xo-het nil))) (sd-set-range 'nhom (ts-b3-nhom-range)) (setq nhom *ts-b3-nhom*) (ts-b3-bang nhom) ,@*ts-b3-dat* (setq kq_b s)) :title ,(ts-vn "Gọn hết"))
    (SUA_B :push-action (if *ts-b3-chon* (ts-b3-mo-sua) (setq kq_b (ts-vn "Hãy chọn dòng trước"))) :title ,(ts-vn "Sửa"))
    ("-")
    (CT_B :value-type :part-assembly :multiple-items t :modifies nil :initial-value nil :initial-optional t :title ,(ts-vn "Chọn trên 3D")
          :prompt-text ,(ts-vn "Bấm Sửa ở cuối dòng, hoặc chọn chi tiết, cả cụm trên 3D để sửa")
          :after-input (when ct_b
                         (let ((s (ts-b3-chon-3d ct_b))) ,@*ts-b3-dat* (setq kq_b s) (ts-b3-mo-sua))))
    (DONG :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Dòng số")
          :after-input (let ((s (ts-b3-nhan dong))) (sd-set-range 'nhom (ts-b3-nhom-range)) (setq nhom *ts-b3-nhom*) ,@*ts-b3-dat* (setq kq_b "") (when s (ts-b3-mo-sua))))
    (B_TEN :value-type :display-only :initial-value "" :title "Part Name")
    (B_SL :value-type :display-only :initial-value "" :title "Q.ty")
    (B_MA :value-type :display-only :initial-value "" :title "Draw No")
    (B_TT :value-type :display-only :initial-value "" :title ,(ts-vn "Tình trạng"))
    ("-")
    (KQ_B :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả"))
    (NOI :value-type :part :multiple-items t :modifies nil :initial-value nil :initial-optional t
         :persistent-highlight t :color 16711935 :title ,(ts-vn "Đang làm nổi"))
    (MO_BANG :push-action (ts-b3-hien) :title ,(ts-vn "Hiện bảng"))
    (MO_CAY :push-action (ts-goi "SD-PUT-BUFFER" "cancel (ts-tools::ts-cay-mo-bom)") :title ,(ts-vn "Mở cây theo BOM"))
    (KHI :range (("NOI" :label ,(ts-vn "Đóng, không ẩn gì"))
                 ("CHI" :label ,(ts-vn "Chỉ hiện các chi tiết đang nổi"))
                 ("HET" :label ,(ts-vn "Hiện lại như cũ")))
         :title ,(ts-vn "Bấm OK thì") :initial-value "NOI"))
  :after-initialization
  '(let ((tiep (and *ts-b3-tiep* *ts-b3-r* t)))
     (setq *ts-b3-tiep* nil *ts-b3-chuyen* nil *ts-b3-dang* :chinh)
     (ts-b3-tim-goc)
     (sd-set-range 'goc_b (ts-b3-goc-range))
     (unless tiep
       (ts-b3-co-ve)
       (setq *ts-b3-r* (second (first *ts-b3-goc*)) *ts-b3-chon* nil *ts-b3-tam* nil *ts-b3-nhom* "TAT" *ts-b3-cu* nil)
       (ts-b3-tinh) (ts-b3-bo-chon))
     (setq goc_b (ts-b3-goc-so))
     (sd-set-range 'nhom (ts-b3-nhom-range))
     (setq nhom *ts-b3-nhom*)
     (ts-b3-bang nhom)
     (unless tiep (ts-b3-hien))
     (setq dong (nth 0 *ts-b3-v*) b_ten (nth 1 *ts-b3-v*) b_sl (nth 2 *ts-b3-v*) b_ma (nth 3 *ts-b3-v*))
     (setq noi (if *ts-b3-chon* (ts-b3-noi) nil))
     (setq b_tt (ts-b3-chu) khi (if *ts-hien-cu* "HET" "NOI"))
     (setq kq_b (if *ts-b3-r* "" (ts-vn "Chưa có cụm nào trong 3D"))))
  :prompt-variable 'ct_b
  :cleanup-action '(ts-b3-dong-lai)
  :ok-action '(ts-tim-chay noi khi))

;; ---- hop thoai sua: hien len khi bam Sua o cuoi dong. Chon xong la ghi ngay vao model
(sd-defdialog 'ts_bom3d_sua
  :dialog-title (ts-vn "TKC Sửa thuộc tính")
  :toolbox-button nil
  :variables
  `((B_TEN :value-type :display-only :initial-value "" :title "Part Name")
    (B_MA :value-type :display-only :initial-value "" :title "Draw No")
    (B_SL :value-type :display-only :initial-value "" :title "Q.ty")
    (B_TT :value-type :display-only :initial-value "" :title ,(ts-vn "Tình trạng"))
    ("-")
    (LOAI_B :range ,(ts-b3-loai-ds) :initial-value "TU" :title ,(ts-vn "Loại")
            :after-input (let ((s (ts-b3-sua :LOAI (if (equal loai_b "TU") "" loai_b)))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (VL_B :range ,(ts-tt-vl-ds nil) :initial-value "-" :title "Material"
          :after-input (let ((s (ts-b3-sua :vl vl_b))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (NHIET_B :range ,(ts-tt-xl-ds "N" :NHIET nil) :initial-value "-" :title "Treatment"
             :after-input (let ((s (ts-b3-sua :nhiet nhiet_b))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (BEMAT_B :range ,(ts-tt-xl-ds "B" :BEMAT nil) :initial-value "-" :title "Finish"
             :after-input (let ((s (ts-b3-sua :bemat bemat_b))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (NOTE_B :value-type :string :initial-value "" :initial-optional t :title "Note"
            :after-input (let ((s (ts-b3-sua :NOTE note_b))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (TEN_B :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên riêng")
           :after-input (let ((s (ts-b3-sua :TEN ten_b))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (TRONG_B :value-type :boolean :initial-value t :title ,(ts-vn "Vào BOM")
             :after-input (let ((s (ts-b3-sua :BO (if trong_b "" "1")))) (ts-b3-lam-moi) ,@*ts-b3-dat2* (setq kq_b s)))
    (KQ_B :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả"))
    ("-")
    (CT_B :value-type :part-assembly :multiple-items t :modifies nil :initial-value nil :initial-optional t :title ,(ts-vn "Chọn cái khác")
          :prompt-text ,(ts-vn "Sửa trong hộp thoại này. Bấm Sửa ở dòng khác hoặc chọn trên 3D để sửa tiếp. OK để về bảng BOM")
          :after-input (when ct_b (let ((s (ts-b3-chon-3d ct_b))) ,@*ts-b3-dat2* (setq kq_b s))))
    (DONG :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Dòng số")
          :after-input (progn (ts-b3-nhan dong) ,@*ts-b3-dat2* (setq kq_b "")))
    (NOI :value-type :part :multiple-items t :modifies nil :initial-value nil :initial-optional t
         :persistent-highlight t :color 16711935 :title ,(ts-vn "Đang làm nổi")))
  :after-initialization
  `(progn
     (setq *ts-b3-chuyen* nil *ts-b3-dang* :sua)
     (ts-b3-lay *ts-b3-chon*)
     ,@*ts-b3-dat2*
     (setq kq_b ""))
  :prompt-variable 'ct_b
  :cleanup-action '(ts-b3-dong-lai)
  :ok-action '(ts-b3-mo-lai))
(push :bom3 *ts-them*)
