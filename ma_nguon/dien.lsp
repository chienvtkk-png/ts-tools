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

(defun ts-dk-chung (muc)         ; gia tri chung dang dung, "" neu chua co
  (let ((sh (sd-am-inq-curr-sheet)))
    (or (ts-kt-tay "*" muc)
        (cond ((null sh) nil)
              ((equal muc "MAY") (ts-kt-may2))
              ((equal muc "REV") "R0")
              ((equal muc "DES") (ts-kt-app-o sh 9))
              ((equal muc "CHK") (ts-kt-app-o sh 10))
              ((equal muc "APP") (ts-kt-app-o sh 11)))
        "")))
(defun ts-dk-chung-dat (muc v)
  (remhash (list (ts-kt-bv) "*" muc) *ts-kt-tay*)
  (ts-dk-dat "*" muc v (ts-dk-chung muc)))

(defun ts-dk-xem (so i) (let ((sh (ts-dk-to so))) (or (if sh (ts-kt-gia sh i) nil) "")))
(defun ts-dk-o (so i) (let ((v (ts-dk-xem so i))) (if (equal v "") "-" v)))
(defun ts-dk-sua (so i v)        ; tra ve gia tri that su se dung
  (let ((sh (ts-dk-to so)) (s (if (and (member i '(3 7 8)) (equal v "-")) "" v)))
    (when sh
      (remhash (list (ts-kt-bv) (ts-kt-to-khoa sh) (nth i *ts-kt-muc*)) *ts-kt-tay*)
      (ts-dk-dat (ts-kt-to-khoa sh) (nth i *ts-kt-muc*) s (ts-kt-gia sh i))))
  (if (member i '(3 7 8)) (ts-dk-o so i) (ts-dk-xem so i)))

(defun ts-dk-ct (so)
  (let* ((sh (ts-dk-to so)) (o (if sh (ts-kt-owner sh) nil)))
    (if o (sd-inq-obj-basename o) (ts-vn "(chưa nạp 3D của tờ này)"))))

(defun ts-dk-kq (so)             ; muc nao cua to dang la dien tay
  (let ((sh (ts-dk-to so)) (l nil))
    (when sh
      (dolist (x (list (list "TEN" "Part name") (list "DNO" "Draw No") (list "SL" "Qty")
                       (list "VL" "Material") (list "TRE" "Treatment") (list "FIN" "Finish")))
        (when (ts-kt-tay (ts-kt-to-khoa sh) (first x)) (push (second x) l))))
    (if l (format nil "~A ~{~A~^, ~}" (ts-vn "Điền tay:") (nreverse l)) (ts-vn "Tất cả tự động"))))

(defun ts-dk-ds (loai so i)
  (ts-tt-ds (if (equal loai "V") (ts-vl-ten) (cddr (ts-xl-ds loai))) (ts-dk-xem so i)))

;; Vat lieu, xu ly chon o day: chi tiet da nap 3D thi ghi vao model de BOM va ban ve giong nhau
(defun ts-dk-model ()
  (let ((n 0) (o nil) (v nil) (k nil))
    (dolist (sh (sd-am-inq-all-sheets))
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

(defun ts-dk-ok (so het)
  (let ((n 0) (ds nil))
    (when (ts-dk-to so)
      (setq n (ts-dk-model))
      (ts-kt-tay-ghi)
      (ts-kt-san)
      (setq ds (if het (ts-dk-cac-to) (list so)))
      (ts-kt-cap ds so)
      (ts-bao (format nil "~A ~D ~A~A" (ts-vn "Đã điền khung tên cho") (length ds) (ts-vn "tờ.")
                      (if (> n 0) (ts-vn " Vật liệu, xử lý đã ghi vào 3D, hãy lưu cả model.") ""))))))

(sd-defdialog 'ts_dien_khung
  :dialog-title (ts-vn "TKC Điền khung tên")
  :toolbox-button nil
  :variables
  `((H_CHUNG :value-type :display-only :initial-value ,(ts-vn "áp dụng cho mọi tờ") :title ,(ts-vn "PHẦN CHUNG"))
    (C_MAY :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên máy")
           :after-input (progn (ts-dk-chung-dat "MAY" c_may) (setq c_may (ts-dk-chung "MAY"))))
    (C_CUM :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên cụm")
           :after-input (progn (ts-dk-chung-dat "TENCUM" c_cum) (setq t_ten (ts-dk-xem to_ve 1))))
    (C_MA :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Mã dự án - mã cụm")
          :after-input (progn (ts-dk-chung-dat "MACHUNG" c_ma) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_REV :value-type :string :initial-value "R0" :initial-optional t :title "Revision"
           :after-input (progn (ts-dk-chung-dat "REV" c_rev) (setq c_rev (ts-dk-chung "REV"))
                               (setq t_dno (ts-dk-xem to_ve 6))))
    (C_DES :value-type :string :initial-value "" :initial-optional t :title "Designer"
           :after-input (progn (ts-dk-chung-dat "DES" c_des) (setq c_des (ts-dk-chung "DES"))))
    (C_CHK :value-type :string :initial-value "" :initial-optional t :title "Check"
           :after-input (progn (ts-dk-chung-dat "CHK" c_chk) (setq c_chk (ts-dk-chung "CHK"))))
    (C_APP :value-type :string :initial-value "" :initial-optional t :title "Approved"
           :after-input (progn (ts-dk-chung-dat "APP" c_app) (setq c_app (ts-dk-chung "APP"))))
    ("-")
    (H_RIENG :value-type :display-only :initial-value ,(ts-vn "để trống = tự động") :title ,(ts-vn "RIÊNG TỪNG TỜ"))
    (TO_VE :range ,(ts-dk-cac-to) :title ,(ts-vn "Tờ")
           :initial-value ,(first (ts-dk-cac-to))
           :after-input (progn (setq t_ct (ts-dk-ct to_ve))
      (setq t_ten (ts-dk-xem to_ve 1))
      (setq t_dno (ts-dk-xem to_ve 6))
      (setq t_sl (ts-dk-xem to_ve 4))
      (sd-set-range 't_vl (ts-dk-ds "V" to_ve 3))
      (sd-set-range 't_tre (ts-dk-ds "N" to_ve 7))
      (sd-set-range 't_fin (ts-dk-ds "B" to_ve 8))
      (setq t_vl (ts-dk-o to_ve 3))
      (setq t_tre (ts-dk-o to_ve 7))
      (setq t_fin (ts-dk-o to_ve 8))
      (setq t_kq (ts-dk-kq to_ve))))
    (T_CT :value-type :display-only :initial-value "" :title ,(ts-vn "Chi tiết 3D"))
    (T_TEN :value-type :string :initial-value "" :initial-optional t :title "Part name"
           :after-input (progn (setq t_ten (ts-dk-sua to_ve 1 t_ten)) (setq t_kq (ts-dk-kq to_ve))))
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
    (T_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Tờ này"))
    ("-")
    (CAP_HET :value-type :boolean :initial-value t :title ,(ts-vn "Cập nhật mọi tờ")))
  :after-initialization
  '(progn
     (ts-kt-read)
     (sd-set-range 'to_ve (ts-dk-cac-to))
     (setq to_ve (if (sd-am-inq-curr-sheet) (format nil "~A" (sd-am-inq-name (sd-am-inq-curr-sheet))) "-"))
     (setq c_may (ts-dk-chung "MAY"))
     (setq c_cum (ts-dk-chung "TENCUM"))
     (setq c_ma (ts-dk-chung "MACHUNG"))
     (setq c_rev (ts-dk-chung "REV"))
     (setq c_des (ts-dk-chung "DES"))
     (setq c_chk (ts-dk-chung "CHK"))
     (setq c_app (ts-dk-chung "APP"))
     (progn (setq t_ct (ts-dk-ct to_ve))
      (setq t_ten (ts-dk-xem to_ve 1))
      (setq t_dno (ts-dk-xem to_ve 6))
      (setq t_sl (ts-dk-xem to_ve 4))
      (sd-set-range 't_vl (ts-dk-ds "V" to_ve 3))
      (sd-set-range 't_tre (ts-dk-ds "N" to_ve 7))
      (sd-set-range 't_fin (ts-dk-ds "B" to_ve 8))
      (setq t_vl (ts-dk-o to_ve 3))
      (setq t_tre (ts-dk-o to_ve 7))
      (setq t_fin (ts-dk-o to_ve 8))
      (setq t_kq (ts-dk-kq to_ve))))
  :ok-action
  '(ts-dk-ok to_ve cap_het))

(push :dien *ts-them*)
