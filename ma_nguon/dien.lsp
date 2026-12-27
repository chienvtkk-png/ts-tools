;; ts_dien.lsp - bang dien khung ten ngay trong Creo 2D. Nap tu ts_tab.lsp, sau ts_them.lsp.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors.

(in-package :ts-tools)
(use-package :oli)

(defun ts-dk-to (so) (find-if #'(lambda (s) (equal (sd-am-inq-name s) so)) (sd-am-inq-all-sheets)))
(defun ts-dk-so (s) (or (parse-integer s :junk-allowed t) 0))
(defun ts-dk-cac-to ()
  (let ((l (mapcar #'(lambda (s) (format nil "~A" (sd-am-inq-name s)))
                   (if (sd-am-inq-curr-sheet) (sd-am-inq-all-sheets) nil))))
    (or (sort l #'(lambda (a b) (< (ts-dk-so a) (ts-dk-so b)))) (list "-"))))

(defun ts-dk-gon (v)             ; bo tab, dau cach thua
  (if (stringp v) (string-trim " " (substitute #\Space (code-char 9) v)) ""))

;; nho 1 gia tri: de trong hoac giong gia tri tu dong thi khong ghi la dien tay
(defun ts-dk-dat (khoa muc v auto)
  (let ((k (list (ts-kt-bv) khoa muc)) (s (ts-dk-gon v)))
    (if (or (equal s "") (equal s (or auto ""))) (remhash k *ts-kt-tay*) (setf (gethash k *ts-kt-tay*) s))))

(defvar *ts-kt-nho* nil)
(defvar *ts-dk-cm* '("MAY" "TENCUM" "MACHUNG" "DES" "CHK" "APP"))
(defvar *ts-dk-luu* nil)         ; cac gia tri chung truoc khi sua: (khoa . gia-tri)
(defvar *ts-dk-sua* nil)         ; ten cac to da sua phan rieng trong lan mo nay
(defvar *ts-dk-giu* nil)         ; vua tra loi Khong o cau xac nhan: lan mo sau giu noi dung da dien

(defun ts-dk-tu-dong (so muc)    ; gia tri tu dong cua muc chung khi khong ai dien
  (let ((sh (ts-dk-to so)))
    (or (cond ((null sh) nil)
              ((equal muc "MAY") (or (ts-kt-co (ts-kt-bv)) (ts-kt-app-o sh 0)))
              ((equal muc "DES") (ts-kt-app-o sh 9))
              ((equal muc "CHK") (ts-kt-app-o sh 10))
              ((equal muc "APP") (ts-kt-app-o sh 11)))
        "")))
(defun ts-dk-chung (so muc)
  (let ((sh (ts-dk-to so))) (or (if sh (ts-kt-chung sh muc) nil) (ts-dk-tu-dong so muc))))

(defun ts-dk-cac-chung ()        ; cac khoa chung cua ban ve nay
  (let ((l nil))
    (maphash #'(lambda (k v) (when (and (equal (first k) (ts-kt-bv)) (member (third k) *ts-dk-cm* :test #'equal))
                               (push (cons k v) l)))
             *ts-kt-tay*)
    l))
(defun ts-dk-nho () (setq *ts-dk-luu* (ts-dk-cac-chung)))

;; Dat phan chung theo gia tri tren bang. pham-vi "HET": moi to giong nhau; "MOT": chi to so
(defun ts-dk-nap (pham-vi so vals)
  (dolist (x (ts-dk-cac-chung)) (remhash (car x) *ts-kt-tay*))
  (unless (equal pham-vi "HET")
    (dolist (x *ts-dk-luu*) (setf (gethash (car x) *ts-kt-tay*) (cdr x))))
  (let ((m *ts-dk-cm*) (sh (ts-dk-to so)) (khoa nil))
    (when sh
      (setq khoa (if (equal pham-vi "HET") "*" (ts-kt-to-khoa sh)))
      (dolist (v vals)
        (remhash (list (ts-kt-bv) khoa (first m)) *ts-kt-tay*)
        (ts-dk-dat khoa (first m) v (ts-dk-chung so (first m)))
        (setq m (rest m))))))

(defun ts-dk-ghi-sua (so) (unless (member so *ts-dk-sua* :test #'equal) (push so *ts-dk-sua*)))

(defun ts-dk-xem (so i) (let ((sh (ts-dk-to so))) (or (if sh (ts-kt-gia sh i) nil) "")))
(defun ts-dk-rev (so) (let ((v (ts-dk-xem so 5))) (if (equal v "") "R0" v)))
(defun ts-dk-o (so i) (let ((v (ts-dk-xem so i))) (if (equal v "") "-" v)))
(defun ts-dk-sua (so i v)        ; tra ve gia tri that su se dung
  (let ((sh (ts-dk-to so)) (s (if (and (member i '(3 7 8)) (equal v "-")) "" v)))
    (when sh
      (ts-dk-ghi-sua so)
      (remhash (list (ts-kt-bv) (ts-kt-to-khoa sh) (nth i *ts-kt-muc*)) *ts-kt-tay*)
      (ts-dk-dat (ts-kt-to-khoa sh) (nth i *ts-kt-muc*) s (if (= i 5) (ts-dk-rev so) (ts-kt-gia sh i)))))
  (cond ((member i '(3 7 8)) (ts-dk-o so i)) ((= i 5) (ts-dk-rev so)) (t (ts-dk-xem so i))))

(defun ts-dk-ct (so)
  (let* ((sh (ts-dk-to so)) (o (if sh (ts-kt-owner sh) nil)))
    (if o (sd-inq-obj-basename o) (ts-vn "(chưa nạp 3D của tờ này)"))))

(defun ts-dk-kq (so)             ; muc nao cua to dang la dien tay
  (let ((sh (ts-dk-to so)) (l nil))
    (when sh
      (dolist (x (list (list "TEN" "Part name") (list "DNO" "Draw No") (list "REV" "Revision") (list "SL" "Qty")
                       (list "VL" "Material") (list "TRE" "Treatment") (list "FIN" "Finish")))
        (when (ts-kt-tay (ts-kt-to-khoa sh) (first x)) (push (second x) l))))
    (if l (format nil "~A ~{~A~^, ~}" (ts-vn "Điền tay:") (nreverse l)) (ts-vn "Tất cả tự động"))))

(defun ts-dk-ds (loai so i)
  (ts-tt-ds (if (equal loai "V") (ts-vl-ten) (cddr (ts-xl-ds loai))) (ts-dk-xem so i)))

;; Vat lieu, xu ly chon o day: chi tiet da nap 3D thi ghi vao model de BOM va ban ve giong nhau
(defun ts-dk-co-vl ()            ; co to nao dien tay vat lieu, xu ly khong
  (let ((co nil))
    (maphash #'(lambda (k v) (when (and v (member (third k) '("VL" "TRE" "FIN") :test #'equal)) (setq co t)))
             *ts-kt-tay*)
    co))
(defun ts-dk-model ()
  (let ((n 0) (o nil) (v nil) (k nil))
    (dolist (sh (if (ts-dk-co-vl) (sd-am-inq-all-sheets) nil))
      (setq o (ts-kt-owner sh))
      (when (and o (sd-inq-part-p o) (not (sd-inq-obj-contents-read-only-p o)))
        (dolist (x '((3 :vl) (7 :nhiet) (8 :bemat)))
          (setq v (ts-kt-tay (ts-kt-to-khoa sh) (nth (first x) *ts-kt-muc*)))
          (when v
            (ts-tt-ghi o (second x) v t)
            (setq n (+ n 1))
            (setq k (list (ts-kt-bv) (ts-kt-to-khoa sh) (nth (first x) *ts-kt-muc*)))
            (when (equal (ts-kt-auto sh (first x)) v) (remhash k *ts-kt-tay*))))))
    n))

(defun ts-dk-hoi (ds)            ; t neu dong y ap dung cho moi to
  (eq (ts-goi "SD-DISPLAY-QUESTION"
              (format nil "~A ~D ~A~%~%~A" (ts-vn "Phần chung sẽ được ghi giống nhau cho cả") (length ds)
                      (ts-vn "tờ của bản vẽ này.")
                      (ts-vn "Tờ nào đang có phần chung riêng cũng bị thay. Bạn có chắc không?"))
              :title (ts-vn "TKC Xác nhận áp dụng cho mọi tờ")
              :push-1 (ts-vn "Áp dụng mọi tờ") :push-2 (ts-vn "Không"))
      :yes))

(defun ts-dk-ok (so pham-vi vals)
  (let ((n 0) (ds nil) (het (equal pham-vi "HET")))
    (when (ts-dk-to so)
      (ts-dk-nap pham-vi so vals)
      (cond ((and het (not (ts-dk-hoi (ts-dk-cac-to))))
             (setq *ts-dk-giu* t)
             (ts-bao (ts-vn "Chưa áp dụng gì. Bấm lại Điền khung tên, nội dung vừa điền vẫn còn.")))
            (t
             (setq n (ts-dk-model))
             (ts-kt-tay-ghi)
             (ts-kt-san)
             (ts-dk-ghi-sua so)
             (setq ds (if het (ts-dk-cac-to)
                        (remove-if-not #'(lambda (x) (member x *ts-dk-sua* :test #'equal)) (ts-dk-cac-to))))
             (ts-kt-viec ds so
               #'(lambda (m)
                   (ts-bao (format nil "~A ~D ~A~A" (ts-vn "Đã điền khung tên cho") m (ts-vn "tờ.")
                                   (if (> n 0) (ts-vn " Vật liệu, xử lý đã ghi vào 3D, hãy lưu cả model.") "")))))
             (ts-viec-chay))))))

(defun ts-dk-dau ()              ; mo bang: doc lai file, tru khi vua chon Khong
  (setq *ts-kt-nho* (ts-kt-bang))
  (unless *ts-dk-giu*
    (ts-kt-read)
    (setq *ts-dk-sua* nil)
    (ts-dk-nho)))

(sd-defdialog 'ts_dien_khung
  :dialog-title (ts-vn "TKC Điền khung tên")
  :toolbox-button nil
  :variables
  `((TO_VE :range ,(ts-dk-cac-to) :title ,(ts-vn "Tờ")
           :initial-value ,(first (ts-dk-cac-to))
           :after-input (progn
             (unless (equal pham_vi "HET") (ts-dk-nho) (progn (setq c_may (ts-dk-chung to_ve "MAY"))
      (setq c_cum (ts-dk-chung to_ve "TENCUM"))
      (setq c_ma (ts-dk-chung to_ve "MACHUNG"))
      (setq c_des (ts-dk-chung to_ve "DES"))
      (setq c_chk (ts-dk-chung to_ve "CHK"))
      (setq c_app (ts-dk-chung to_ve "APP"))))
             (progn (setq t_ct (ts-dk-ct to_ve))
      (setq t_ten (ts-dk-xem to_ve 1))
      (setq t_rev (ts-dk-rev to_ve))
      (setq t_dno (ts-dk-xem to_ve 6))
      (setq t_sl (ts-dk-xem to_ve 4))
      (sd-set-range 't_vl (ts-dk-ds "V" to_ve 3))
      (sd-set-range 't_tre (ts-dk-ds "N" to_ve 7))
      (sd-set-range 't_fin (ts-dk-ds "B" to_ve 8))
      (setq t_vl (ts-dk-o to_ve 3))
      (setq t_tre (ts-dk-o to_ve 7))
      (setq t_fin (ts-dk-o to_ve 8))
      (setq t_kq (ts-dk-kq to_ve)))))
    ("-")
    (PHAM_VI :range (("MOT" :label ,(ts-vn "Chỉ tờ này")) ("HET" :label ,(ts-vn "Mọi tờ")))
             :initial-value "MOT" :title ,(ts-vn "PHẦN CHUNG áp dụng")
             :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))))
    (C_MAY :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên máy")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_may (ts-dk-chung to_ve "MAY"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_CUM :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên cụm")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_cum (ts-dk-chung to_ve "TENCUM"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_MA :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Mã dự án - mã cụm")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_ma (ts-dk-chung to_ve "MACHUNG"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_DES :value-type :string :initial-value "" :initial-optional t :title "Designer"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_des (ts-dk-chung to_ve "DES"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_CHK :value-type :string :initial-value "" :initial-optional t :title "Check"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_chk (ts-dk-chung to_ve "CHK"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_APP :value-type :string :initial-value "" :initial-optional t :title "Approved"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma c_des c_chk c_app))
                               (setq c_app (ts-dk-chung to_ve "APP"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    ("-")
    (H_RIENG :value-type :display-only :initial-value ,(ts-vn "chỉ tờ này, để trống = tự động") :title ,(ts-vn "PHẦN RIÊNG"))
    (T_CT :value-type :display-only :initial-value "" :title ,(ts-vn "Chi tiết 3D"))
    (T_TEN :value-type :string :initial-value "" :initial-optional t :title "Part name"
           :after-input (progn (setq t_ten (ts-dk-sua to_ve 1 t_ten)) (setq t_kq (ts-dk-kq to_ve))))
    (T_REV :value-type :string :initial-value "" :initial-optional t :title "Revision"
           :after-input (progn (setq t_rev (ts-dk-sua to_ve 5 t_rev)) (setq t_dno (ts-dk-xem to_ve 6)) (setq t_kq (ts-dk-kq to_ve))))
    (T_DNO :value-type :string :initial-value "" :initial-optional t :title "Draw No"
           :after-input (progn (setq t_dno (ts-dk-sua to_ve 6 t_dno)) (setq t_kq (ts-dk-kq to_ve))))
    (T_SL :value-type :string :initial-value "" :initial-optional t :title "Qty"
           :after-input (progn (setq t_sl (ts-dk-sua to_ve 4 t_sl)) (setq t_kq (ts-dk-kq to_ve))))
    (T_VL :range (("-" :label "-")) :initial-value "-" :title "Material"
           :after-input (progn (setq t_vl (ts-dk-sua to_ve 3 t_vl)) (setq t_kq (ts-dk-kq to_ve))))
    (T_TRE :range (("-" :label "-")) :initial-value "-" :title "Treatment"
           :after-input (progn (setq t_tre (ts-dk-sua to_ve 7 t_tre)) (setq t_kq (ts-dk-kq to_ve))))
    (T_FIN :range (("-" :label "-")) :initial-value "-" :title "Finish"
           :after-input (progn (setq t_fin (ts-dk-sua to_ve 8 t_fin)) (setq t_kq (ts-dk-kq to_ve))))
    (T_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Tờ này")))
  :after-initialization
  '(progn
     (ts-dk-dau)
     (setq pham_vi (if *ts-dk-giu* "HET" "MOT"))
     (setq *ts-dk-giu* nil)
     (sd-set-range 'to_ve (ts-dk-cac-to))
     (setq to_ve (if (sd-am-inq-curr-sheet) (format nil "~A" (sd-am-inq-name (sd-am-inq-curr-sheet))) "-"))
     (progn (setq c_may (ts-dk-chung to_ve "MAY"))
      (setq c_cum (ts-dk-chung to_ve "TENCUM"))
      (setq c_ma (ts-dk-chung to_ve "MACHUNG"))
      (setq c_des (ts-dk-chung to_ve "DES"))
      (setq c_chk (ts-dk-chung to_ve "CHK"))
      (setq c_app (ts-dk-chung to_ve "APP")))
     (progn (setq t_ct (ts-dk-ct to_ve))
      (setq t_ten (ts-dk-xem to_ve 1))
      (setq t_rev (ts-dk-rev to_ve))
      (setq t_dno (ts-dk-xem to_ve 6))
      (setq t_sl (ts-dk-xem to_ve 4))
      (sd-set-range 't_vl (ts-dk-ds "V" to_ve 3))
      (sd-set-range 't_tre (ts-dk-ds "N" to_ve 7))
      (sd-set-range 't_fin (ts-dk-ds "B" to_ve 8))
      (setq t_vl (ts-dk-o to_ve 3))
      (setq t_tre (ts-dk-o to_ve 7))
      (setq t_fin (ts-dk-o to_ve 8))
      (setq t_kq (ts-dk-kq to_ve))))
  :cleanup-action
  '(setq *ts-kt-nho* nil)
  :ok-action
  '(ts-dk-ok to_ve pham_vi (list c_may c_cum c_ma c_des c_chk c_app)))

(push :dien *ts-them*)
