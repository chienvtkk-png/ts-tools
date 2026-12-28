;; ts_dien.lsp - bang dien khung ten ngay trong Creo 2D. Nap tu ts_tab.lsp, sau ts_them.lsp.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors.

(in-package :ts-tools)
(use-package :oli)

;; Phan 2D nap luc Creo dang bat Annotation, co the truoc khi cac ham nay co than ham.
;; Truoc khi dung thi noi lai theo ten, phong khi luc nap Creo chua cong khai chung.
(defun ts-2d-noi ()
  (dolist (n '("SD-AM-INQ-CURR-SHEET" "SD-AM-INQ-ALL-SHEETS" "SD-AM-INQ-SHEET" "SD-AM-INQ-NAME" "SD-AM-INQ-DRAWING-NO"
               "SD-AM-INQ-VIEW" "SD-AM-INQ-VIEW-SET" "SD-AM-SHEET-STRUCT-VIEWS" "SD-AM-SHEET-STRUCT-FLATS"
               "SD-AM-VIEW-STRUCT-VIEW-SET" "SD-AM-VIEW-STRUCT-PARTS-3D" "SD-AM-VIEW-SET-STRUCT-OWNER"))
    (let ((a (find-symbol n "TS-TOOLS")) (b (find-symbol n "OLI")))
      (when (and a b (not (eq a b)) (fboundp b) (not (fboundp a)))
        (setf (symbol-function a) (symbol-function b))))))
(defun ts-2d-co () (let ((f (find-symbol "SD-AM-INQ-CURR-SHEET" "OLI"))) (and f (fboundp f) (progn (ts-2d-noi) t))))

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
  (with-open-file (s "@DIR@/nhat_ky_khung.txt" :direction :output :if-exists :append :if-does-not-exist :create)
    (format s "~{~A ~}~%" a)))

(defun ts-k2-so (p) (if (gpnt2d-p p) (format nil "(~,2F ~,2F)" (gpnt2d_x p) (gpnt2d_y p)) (format nil "~A" p)))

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

(defun ts-k2-loi () (let ((e (ts-goi "SD-AM-ERRORS" :get_last))) (if (stringp e) e nil)))

;; Creo xoa khung cu, nap khung moi roi tu dat vao giua cac hinh con lai. Sau do doi ve tam khung cu,
;; tru khi khung cu von nam ngoai cac hinh.
(defun ts-k2-mot (sh ten)        ; nil: xong; chuoi: vi sao khong duoc
  (let* ((so (sd-am-inq-name sh)) (c (ts-k2-goc sh))
         (cu (if c (ts-k2-cu c nil) nil)) (duoi (first cu)) (tam (second cu))
         (moi (if c (ts-k2-chon ten duoi) nil)) (sai nil) (goi nil) (d nil) (kq nil) (c2 nil) (h nil) (e nil))
    (ts-k2-ghi "@BAN@ to" so "cu" (if c (ts-k2-so (first c)) nil) (if c (ts-k2-so (second c)) nil) "co" duoi "tam" (ts-k2-so tam) "moi" moi)
    (cond ((null c) (ts-vn "không có khung"))
          ((null moi) (ts-vn "không có khung cùng cỡ"))
          (t
           (setq goi (or (ts-k2-san moi tam so) moi))
           (sd-call-cmds (am_current_sheet so) :failure nil)
           (ts-goi "SD-AM-ERRORS" :clear)
           (setq kq (sd-call-cmds (am_sheet_resize :sheet so :frame-type goi) :success t :failure nil))
           (unless kq
             (setq kq (sd-call-cmds (am_sheet_prop :the_sheet sh :frame-type goi) :success t :failure nil)))
           (setq e (ts-k2-loi) c2 (ts-k2-goc sh))
           (when c2
             (setq h (ts-k2-tam c2))
             (setq cu (ts-k2-cu c h) tam (second cu))
             (setq sai (ts-k2-ngoai-p h tam duoi)))
           (setq d (if sai 0 (ts-k2-lech sh tam)))
           (ts-k2-ghi "  goi" goi "kq" kq "Creo dat o" (ts-k2-so h) "can o" (ts-k2-so tam) "sai" sai "loi" e)
           (when (and kq (null e) d (> d 3.0))
             (sd-call-cmds (am_frame_move tam) :failure nil)
             (setq d (ts-k2-lech sh tam))
             (ts-k2-ghi "  doi: lech" d (ts-k2-loi)))
           (cond ((null kq) (ts-vn "Creo không đổi được khung"))
                 (e (ts-vn "Creo báo lỗi, có thể còn khung cũ. Hãy Undo hoặc mở lại bản vẽ chưa lưu"))
                 ((null d) (ts-vn "mất khung, hãy Undo"))
                 ((> d 3.0) (ts-vn "đã thay nhưng lệch vị trí"))
                 (sai (ts-vn "đã thay, đặt vào giữa các hình vì khung cũ nằm sai chỗ, hãy xem lại vị trí"))
                 (t nil))))))

(defun ts-k2-mot-ten (so ten)    ; tim lai to theo ten, vi co the vua tam dung
  (let ((sh (find-if #'(lambda (s) (equal (sd-am-inq-name s) so)) (sd-am-inq-all-sheets))))
    (if sh (ts-k2-mot sh ten) (ts-vn "không còn tờ này"))))

(defun ts-k2-bao (kq)
  (let ((loi (remove-if #'(lambda (x) (null (second x))) kq)))
    (ts-bao (format nil "~A ~D ~A~{~%~A~}" (ts-vn "Đã thay khung") (- (length kq) (length loi)) (ts-vn "tờ.")
                    (mapcar #'(lambda (x) (format nil "~A ~A: ~A" (ts-vn "Tờ") (first x) (second x))) loi)))))

(defun ts-k2-chay (ten het)
  (let ((cu (if (ts-2d-co) (sd-am-inq-curr-sheet) nil)) (ve nil))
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

;; ---------------------------------------------------------------- bang dien khung ten
(defun ts-dk-to (so) (find-if #'(lambda (s) (equal (sd-am-inq-name s) so)) (sd-am-inq-all-sheets)))
(defun ts-dk-so (s) (or (parse-integer s :junk-allowed t) 0))
(defun ts-dk-cac-to ()
  (let ((l (mapcar #'(lambda (s) (format nil "~A" (sd-am-inq-name s)))
                   (if (and (ts-2d-co) (sd-am-inq-curr-sheet)) (sd-am-inq-all-sheets) nil))))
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

;; nguoi ky chon tu thu vien; "-" la khong chon
(defun ts-dk-tr (v) (if (equal v "-") "" v))
(defun ts-dk-ky (so muc) (let ((v (ts-dk-chung so muc))) (if (equal v "") "-" v)))
(defun ts-dk-ky-ds (so muc)
  (let ((ds (cddr (ts-xl-ds "K"))) (cu (ts-dk-chung so muc)))
    (cons (list "-" :label (if ds (ts-vn "(không chọn)") (ts-vn "(thêm tên ở nút Thư viện)")))
          (if (or (equal cu "") (member cu ds :test #'equal)) ds (cons cu ds)))))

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
  (ts-2d-noi)
  (setq *ts-kt-nho* (ts-kt-bang))
  (unless *ts-dk-giu*
    (ts-kt-read)
    (setq *ts-dk-sua* nil)
    (ts-dk-nho)))

(sd-defdialog 'ts_dien_khung
  :dialog-title (ts-vn "TKC Điền khung tên")
  :toolbox-button nil
  :variables
  `((TO_VE :range (("-" :label "-")) :title ,(ts-vn "Tờ")
           :initial-value "-"
           :after-input (progn
             (unless (equal pham_vi "HET") (ts-dk-nho) (progn (setq c_may (ts-dk-chung to_ve "MAY"))
      (setq c_cum (ts-dk-chung to_ve "TENCUM"))
      (setq c_ma (ts-dk-chung to_ve "MACHUNG"))
      (progn (sd-set-range 'c_des (ts-dk-ky-ds to_ve "DES")) (setq c_des (ts-dk-ky to_ve "DES")))
      (progn (sd-set-range 'c_chk (ts-dk-ky-ds to_ve "CHK")) (setq c_chk (ts-dk-ky to_ve "CHK")))
      (progn (sd-set-range 'c_app (ts-dk-ky-ds to_ve "APP")) (setq c_app (ts-dk-ky to_ve "APP")))))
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
             :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))))
    (C_MAY :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên máy")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (setq c_may (ts-dk-chung to_ve "MAY"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_CUM :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Tên cụm")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (setq c_cum (ts-dk-chung to_ve "TENCUM"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_MA :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Mã dự án - mã cụm")
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (setq c_ma (ts-dk-chung to_ve "MACHUNG"))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_DES :range (("-" :label "-")) :initial-value "-" :title "Designer"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (progn (sd-set-range 'c_des (ts-dk-ky-ds to_ve "DES")) (setq c_des (ts-dk-ky to_ve "DES")))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_CHK :range (("-" :label "-")) :initial-value "-" :title "Check"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (progn (sd-set-range 'c_chk (ts-dk-ky-ds to_ve "CHK")) (setq c_chk (ts-dk-ky to_ve "CHK")))
                               (setq t_ten (ts-dk-xem to_ve 1)) (setq t_dno (ts-dk-xem to_ve 6))))
    (C_APP :range (("-" :label "-")) :initial-value "-" :title "Approved"
           :after-input (progn (ts-dk-ghi-sua to_ve) (ts-dk-nap pham_vi to_ve (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app)))
                               (progn (sd-set-range 'c_app (ts-dk-ky-ds to_ve "APP")) (setq c_app (ts-dk-ky to_ve "APP")))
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
      (progn (sd-set-range 'c_des (ts-dk-ky-ds to_ve "DES")) (setq c_des (ts-dk-ky to_ve "DES")))
      (progn (sd-set-range 'c_chk (ts-dk-ky-ds to_ve "CHK")) (setq c_chk (ts-dk-ky to_ve "CHK")))
      (progn (sd-set-range 'c_app (ts-dk-ky-ds to_ve "APP")) (setq c_app (ts-dk-ky to_ve "APP"))))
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
  '(ts-dk-ok to_ve pham_vi (list c_may c_cum c_ma (ts-dk-tr c_des) (ts-dk-tr c_chk) (ts-dk-tr c_app))))

(push :dien *ts-them*)

;; ---------------------------------------------------------------- 2D: in PDF
;; Phan mem ghi in_viec.txt (to va file tam), Creo in tung to bang lenh Print (am_plot_ex), phan mem ghep lai
(defvar *ts-in-ma* nil)          ; ma cua lan bam nut trong Creo nay
(defvar *ts-in-id* nil)
(defvar *ts-in-kieu* :pdf)
(defvar *ts-in-cach* nil)        ; cach goi lenh in da ra file: 1 hoac 2
(defvar *ts-in-hong* nil)        ; to dau khong ra file bang cach nao

;; to ve nhieu chi tiet: hinh trich cua chi tiet nam trong cum chinh cua to thi khong tinh
(defvar *ts-in-cac* nil)         ; (to vat vat...) cua lan bam nut nay
(defun ts-in-trong (id o)        ; o co chua noi dung id khong
  (some #'(lambda (k) (or (equal (sd-inq-obj-contents-sysid k) id)
                          (and (not (sd-inq-part-p k)) (ts-in-trong id k))))
        (sd-inq-obj-children o)))
(defun ts-in-nhieu (s)           ; W to ma-3D ten P/A cho tung vat them ngoai vat chinh. Toi da 6 giay
  (let ((tab (code-char 9)) (t0 (get-universal-time)) (l nil) (ra nil))
    (setq *ts-in-cac* nil)
    (dolist (sh (sd-am-inq-all-sheets))
      (if (> (- (get-universal-time) t0) 6)
          (setq l (if (ts-kt-owner sh) (list (ts-kt-owner sh)) nil) ra t)
        (setq l (ts-kt-cac sh)))
      (when (and (cdr l) (not (sd-inq-part-p (first l))))
        (setq l (cons (first l)
                      (remove-if #'(lambda (x) (ts-in-trong (sd-inq-obj-contents-sysid x) (first l))) (rest l)))))
      (push (cons (sd-am-inq-name sh) l) *ts-in-cac*)
      (dolist (x (rest l))
        (format s "W~A~A~A~A~A~A~A~A~%" tab (sd-am-inq-name sh) tab (sd-inq-obj-contents-sysid x) tab
                (sd-inq-obj-basename x) tab (if (sd-inq-part-p x) "P" "A"))))
    (when ra (format s "WQUA~%"))))

;; Q ma-cum ten bac cac-ma: cac chi tiet, cum co ban ve nam trong cum do, ke ca ban ve o file 2D khac
(defvar *ts-in-q* nil)
(defvar *ts-in-stt* 0)
(defun ts-in-quet (o bac co nho)
  (let* ((id (sd-inq-obj-contents-sysid o)) (cu (gethash id nho :chua)) (l nil) (n 0))
    (cond ((not (eq cu :chua)) cu)
          ((sd-inq-part-p o) (setf (gethash id nho) (if (gethash id co) (list id) nil)))
          (t
           (setq *ts-in-stt* (+ *ts-in-stt* 1) n *ts-in-stt*)
           (when (gethash id co) (push id l))
           (dolist (k (sd-inq-obj-children o))
             (when (or (sd-inq-part-p k) (sd-inq-assembly-p k) (sd-inq-container-p k))
               (dolist (x (ts-in-quet k (+ bac 1) co nho)) (pushnew x l :test #'equal))))
           (when (and l (sd-inq-assembly-p o))
             (push (list n id (sd-inq-obj-basename o) bac l) *ts-in-q*))
           (setf (gethash id nho) l)))))
(defun ts-in-cum (s)
  (let ((co (make-hash-table :test #'equal)) (nho (make-hash-table :test #'equal)) (tab (code-char 9)))
    (dolist (x *ts-in-cac*) (dolist (o (rest x)) (setf (gethash (sd-inq-obj-contents-sysid o) co) t)))
    (when (fboundp 'ts-bv-nap)
      (ts-bv-nap)
      (maphash #'(lambda (k v) (setf (gethash k co) t)) (symbol-value '*ts-bv-bang*)))
    (setq *ts-in-q* nil *ts-in-stt* 0)
    (dolist (k (sd-inq-obj-children (sd-pathname-to-obj "/")))
      (when (or (sd-inq-assembly-p k) (sd-inq-container-p k)) (ts-in-quet k 0 co nho)))
    (dolist (x (sort *ts-in-q* #'(lambda (a b) (< (first a) (first b)))))
      (format s "Q~A~A~A~A~A~D~A~{~A~^|~}~%" tab (second x) tab (third x) tab (fourth x) tab (fifth x)))))

;; dong them cho yeu_cau.txt: H ma ban-ve to-dang-mo may; K to rong cao
(defun ts-in-tin (s)
  (when (ts-2d-co)
    (let ((tab (code-char 9)) (cu (sd-am-inq-curr-sheet)) (may nil) (c nil))
      (setq *ts-in-ma* (format nil "~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
      (dolist (o (sd-inq-obj-children (sd-pathname-to-obj "/")))
        (when (and (null may) (sd-inq-assembly-p o)) (setq may (sd-inq-obj-basename o))))
      (format s "H~A~A~A~A~A~A~A~A~%" tab *ts-in-ma* tab (or (sd-am-inq-drawing-no) "") tab
              (if cu (sd-am-inq-name cu) "") tab (or may ""))
      (dolist (sh (sd-am-inq-all-sheets))
        (setq c (ts-k2-goc sh))
        (when (and c (gpnt2d-p (first c)) (gpnt2d-p (second c)))
          (format s "K~A~A~A~,2F~A~,2F~%" tab (sd-am-inq-name sh)
                  tab (abs (- (gpnt2d_x (second c)) (gpnt2d_x (first c))))
                  tab (abs (- (gpnt2d_y (second c)) (gpnt2d_y (first c)))))))
      (ts-in-nhieu s))))

(defun ts-in-ghi (&rest a)       ; nhat ky de tim loi
  (with-open-file (s "@DIR@/nhat_ky_in.txt" :direction :output :if-exists :append :if-does-not-exist :create)
    (format s "~{~A ~}~%" a)))

(defun ts-in-co (f) (or (probe-file f) (probe-file (concatenate 'string f ".pdf"))))
(defun ts-in-cho (f giay)
  (let ((n (* giay 10)) (i 0))
    (loop (when (or (ts-in-co f) (>= i n)) (return)) (sleep 0.1) (setq i (+ i 1)))
    (if (ts-in-co f) t nil)))

;; Goi qua eval: lenh in chi co ten khi Annotation da bat
(defun ts-in-lenh (cach f)
  (let ((l (find-symbol "AM_PLOT_EX" "OLI")))
    (if l (eval (list 'sd-call-cmds
                      (append (list l :plot_style *ts-in-kieu* :destination f) (if (= cach 1) (list :done :plot) (list :plot)))
                      :success t :failure nil))
      nil)))

(defun ts-in-mot (d)             ; d: (to file)
  (let* ((so (first d)) (f (second d)) (sh (ts-dk-to2 so)) (ten (if sh (sd-am-inq-name sh) nil)) (kq nil) (ra nil))
    (cond ((null sh) (ts-vn "không còn tờ này"))
          (t
           (unless (equal ten (sd-am-inq-name (sd-am-inq-curr-sheet)))
             (sd-call-cmds (am_current_sheet ten) :failure nil))
           (if (not (equal ten (sd-am-inq-name (sd-am-inq-curr-sheet))))
               (ts-vn "không mở được tờ này")
             (progn
               (dolist (c (cond (*ts-in-cach* (list *ts-in-cach*)) (*ts-in-hong* (list 1)) (t (list 1 2))))
                 (unless ra
                   (setq kq (ts-in-lenh c f))
                   (setq ra (ts-in-cho f (cond (*ts-in-hong* 1) (kq 6) (t 1))))
                   (ts-in-ghi "to" so "kieu" *ts-in-kieu* "cach" c "lenh" kq "file" ra)
                   (when ra (setq *ts-in-cach* c))))
               (unless (or ra *ts-in-cach*) (setq *ts-in-hong* t))
               (if ra nil (ts-vn "Creo chưa ghi ra file"))))))))
(defun ts-dk-to2 (so) (find-if #'(lambda (s) (equal (format nil "~A" (sd-am-inq-name s)) so)) (sd-am-inq-all-sheets)))

(defun ts-in-tach (l)
  (let ((p (position (code-char 9) l))) (if p (list (subseq l 0 p) (subseq l (+ p 1))) (list l ""))))

(defun ts-in-doc ()              ; (ma id mau) roi cac (to file); nil neu khong phai viec cua Creo nay
  (let ((out nil) (l nil) (f "@DIR@/in_viec.txt"))
    (when (and *ts-in-ma* (probe-file f))
      (with-open-file (s f :direction :input :external-format :utf-8)
        (loop (setq l (read-line s nil nil)) (when (or (null l) (equal l "HET")) (return)) (push (ts-in-tach l) out)))
      (setq out (nreverse out))
      (if (and l out (equal (first (first out)) *ts-in-ma*))
          (cons (ts-in-tach (second (first out))) (rest out))
        nil))))

(defun ts-in-mau-p () (equal (string-upcase (format nil "~A" (ts-goi "SD-GET-SETTING-VALUE" "Annotation/Plot/PenTrafo"))) "TKC_MAU"))

(defun ts-in-bat ()
  (let* ((v (if (ts-2d-co) (ts-in-doc) nil)) (mau (if v (equal (second (first v)) "MAU") nil)) (co t) (ve nil))
    (when v
      (delete-file "@DIR@/in_viec.txt")
      (setq *ts-in-id* (first (first v)) *ts-in-cach* nil *ts-in-hong* nil *ts-in-kieu* :pdf)
      (when mau
        (unless (and (ts-in-mau-p) (equal (get :tkc_mau 'ts-ban) "@BAN@"))
          (load "@DIR@/ts_mau_in.lsp")
          (setf (get :tkc_mau 'ts-ban) "@BAN@"))
        (if (ts-in-mau-p) (setq *ts-in-kieu* :tkc_mau) (setq co nil)))
      (setq ve (if (sd-am-inq-curr-sheet) (sd-am-inq-name (sd-am-inq-curr-sheet)) nil))
      (unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))
      (ts-viec-dat "INPDF" (mapcar #'(lambda (d) (cons (first d) d)) (rest v)) #'ts-in-mot
                   #'(lambda (kq huy cua)
                       (unless (or (null ve) (null (sd-am-inq-curr-sheet)) (equal ve (sd-am-inq-name (sd-am-inq-curr-sheet))))
                         (sd-call-cmds (am_current_sheet ve) :failure nil))
                       (let ((tab (code-char 9)))
                         (with-open-file (s "@DIR@/in_kq.txt" :direction :output :if-exists :supersede
                                            :if-does-not-exist :create :external-format :utf-8)
                           (format s "~A~A~A~A~A~%" *ts-in-id* tab (if huy "HUY" "XONG") tab (if co 1 0))
                           (dolist (x kq) (format s "~A~A~A~%" (first x) tab (or (second x) "OK")))
                           (format s "HET~%"))))))))
(push :inpdf *ts-them*)

;; ---------------------------------------------------------------- 2D: danh so to dang cha con
(defvar *ts-so-id* nil)
(defvar *ts-so-ve* nil)          ; ten to dang mo luc bat dau (doi theo khi doi so)
(defvar *ts-so-cach* nil)        ; cach doi so Creo chap nhan: 1 hoac 2
(defvar *ts-so-hong* nil)
(defvar *ts-so-kh* nil)          ; t: thay khung cong ty cho to chua co
(defun ts-so-khung (so)          ; nil: xong hoac khong can; chuoi: vi sao khong thay duoc
  (let ((k (format nil "to ~A" so)) (e nil))
    (if (or (null *ts-so-kh*) (null *ts-khung-da*) (member (ts-kt-tay k "KH") '("2" "3") :test #'equal)) nil
      (progn
        (setq e (ts-k2-mot-ten so "TU"))
        (when (or (null e) (eql (search (ts-vn "đã thay") e) 0)) (ts-dk-dat k "KH" "3" ""))
        e))))
(defvar *ts-so-cum-hong* nil)    ; cac cum khong ghi duoc loai

;; dong them cho yeu_cau.txt: G ma-cum ten-cum
;; N ma-3D cac cum cha co ban ve (cha gan nhat dung cuoi); C ma-3D loai goi-y; M ma-3D ten chi tiet con chua co ban ve
;; U ma-3D ten-cum so-luong: chi tiet dung o tung cum
(defvar *ts-so-u* nil)
(defun ts-so-tin (s)
  (ts-in-tin s)
  (when (ts-2d-co)
    (ts-kt-tay-doc)
    (let ((tab (code-char 9)) (co (make-hash-table :test #'equal)) (o nil)
          (bang (if (fboundp 'ts-mua-ngoai) (ts-mua-ngoai) (make-hash-table :test #'equal))))
      (setq *ts-so-u* (make-hash-table :test #'equal))
      (format s "G~A~A~A~A~%" tab (or (ts-kt-tay "*" "MACHUNG") "") tab (or (ts-kt-tay "*" "TENCUM") ""))
      (dolist (sh (sd-am-inq-all-sheets))
        (setq o (ts-kt-owner sh))
        (when o (setf (gethash (sd-inq-obj-contents-sysid o) co) :chua)))
      (dolist (x *ts-in-cac*) (dolist (o (rest x)) (setf (gethash (sd-inq-obj-contents-sysid o) co) :chua)))
      (when (> (hash-table-count co) 0)
        (dolist (k (sd-inq-obj-children (sd-pathname-to-obj "/"))) (ts-so-di k nil co s bang))
        (maphash #'(lambda (id l)
                     (dolist (x (reverse l)) (format s "U~A~A~A~A~A~D~%" tab id tab (second x) tab (third x))))
                 *ts-so-u*)))))
(defun ts-so-nhom (cha)          ; cum de ghi "dung o cum nao": cha gan nhat co ban ve, khong thi cum chinh
  (let ((l (butlast cha)))
    (or (find-if #'second l) (first (last l)) (first cha))))
(defun ts-so-di (o cha co s bang) ; cha: (ma co-ban-ve ten), gan nhat dung dau
  (let* ((id (sd-inq-obj-contents-sysid o)) (v (gethash id co)) (tab (code-char 9)) (g nil) (x nil) (l nil))
    (when v
      (setq g (ts-so-nhom cha))
      (when g
        (setq x (assoc (first g) (gethash id *ts-so-u*) :test #'equal))
        (if x (setf (third x) (+ 1 (third x))) (push (list (first g) (third g) 1) (gethash id *ts-so-u*)))))
    (when (eq v :chua)
      (setf (gethash id co) :roi)
      (format s "N~A~A~A~{~A|~}~%" tab id tab (mapcar #'first (reverse (remove-if-not #'second cha))))
      (when (and (sd-inq-assembly-p o) (fboundp 'ts-cum-goi))
        (format s "C~A~A~A~A~A~A~%" tab id tab (ts-cum-loai o) tab (ts-cum-goi o bang))
        (dolist (k (sd-inq-obj-children o))
          (when (and (sd-inq-part-p k) (null (gethash (sd-inq-obj-contents-sysid k) co))
                     (not (equal (first (gethash (sd-inq-obj-contents-sysid k) bang)) "1"))
                     (not (member (sd-inq-obj-contents-sysid k) l :key #'first :test #'equal)))
            (push (list (sd-inq-obj-contents-sysid k) (sd-inq-obj-basename k)) l)))
        ;; con truc tiep co ban ve, ke ca ban ve nam o cum khac
        (setq g nil)
        (dolist (k (sd-inq-obj-children o))
          (when (and (gethash (sd-inq-obj-contents-sysid k) co) (not (member (sd-inq-obj-contents-sysid k) g :test #'equal)))
            (push (sd-inq-obj-contents-sysid k) g)))
        (when g (format s "O~A~A~A~{~A~^|~}~%" tab id tab (reverse g)))
        (when l (format s "M~A~A~A~{~A~^, ~}~%" tab id tab (mapcar #'second (reverse l))))))
    (unless (sd-inq-part-p o)
      (dolist (k (sd-inq-obj-children o))
        (when (or (sd-inq-part-p k) (sd-inq-assembly-p k) (sd-inq-container-p k))
          (ts-so-di k (if (sd-inq-assembly-p o) (cons (list id (if v t nil) (sd-inq-obj-basename o)) cha) cha) co s bang))))))

;; ghi loai cum vao 3D; tra ve cac ma khong ghi duoc
(defun ts-so-cum (o viec)        ; viec: bang ma -> loai
  (let ((id (sd-inq-obj-contents-sysid o)))
    (when (and (sd-inq-assembly-p o) (gethash id viec))
      (when (or (equal (ts-cum-loai o) (gethash id viec)) (ts-set-cum o (gethash id viec)))
        (remhash id viec)))
    (unless (or (sd-inq-part-p o) (= (hash-table-count viec) 0))
      (dolist (k (sd-inq-obj-children o))
        (when (or (sd-inq-assembly-p k) (sd-inq-container-p k)) (ts-so-cum k viec))))))

(defun ts-so-dat-to (so l)       ; 3 dong Buoc va ghi chu dung chung cua 1 to
  (dolist (m '("B1" "B2" "B3" "DC"))
    (ts-dk-dat (format nil "to ~A" so) m (or (first l) "") "")
    (setq l (rest l))))

(defun ts-so-ghi (&rest a)       ; nhat ky de tim loi
  (with-open-file (s "@DIR@/nhat_ky_so.txt" :direction :output :if-exists :append :if-does-not-exist :create)
    (format s "~{~A ~}~%" a)))

(defun ts-so-lenh (cach sh cu moi)
  (if (= cach 1)
      (sd-call-cmds (am_sheet_prop :the_sheet sh :name moi) :success t :failure nil)
    (let ((l (find-symbol "AM_SHEET_RENAME" "OLI")))
      (if l (eval (list 'sd-call-cmds (list l :sheet cu :new-name moi) :success t :failure nil)) nil))))

(defun ts-so-chuyen-tay (cu moi) ; gia tri dien tay cua to chua nap 3D nho theo so to
  (let ((l nil) (a (format nil "to ~A" cu)) (b (format nil "to ~A" moi)))
    (maphash #'(lambda (k v) (when (and (equal (first k) (ts-kt-bv)) (equal (second k) a)) (push (cons k v) l))) *ts-kt-tay*)
    (dolist (x l)
      (remhash (car x) *ts-kt-tay*)
      (setf (gethash (list (first (car x)) b (third (car x))) *ts-kt-tay*) (cdr x)))
    (when l (ts-kt-tay-ghi))))

(defun ts-so-mot (d)             ; d: (cu moi co). co: "0" so tam, "1" so cuoi, "2" chi dien lai khung ten
  (let* ((cu (first d)) (moi (second d)) (co (third d)) (sh (ts-dk-to2 cu)) (kq nil))
    (cond ((null sh) (ts-vn "không còn tờ này"))
          ((equal co "2") (ts-so-dat-to cu (nthcdr 3 d)) (setq kq (ts-so-khung (sd-am-inq-name sh))) (ts-kt-cap1 (sd-am-inq-name sh)) kq)
          ((ts-dk-to2 moi) (ts-vn "số mới đang có tờ khác dùng"))
          (*ts-so-hong* (ts-vn "Creo không cho đổi số"))
          (t
           (dolist (c (if *ts-so-cach* (list *ts-so-cach*) (list 1 2)))
             (unless (ts-dk-to2 moi)
               (setq kq (ts-so-lenh c sh cu moi))
               (ts-so-ghi "to" cu "->" moi "cach" c "lenh" kq "co" (if (ts-dk-to2 moi) t nil))
               (when (ts-dk-to2 moi) (setq *ts-so-cach* c))))
           (cond ((null (ts-dk-to2 moi))
                  (unless *ts-so-cach* (setq *ts-so-hong* t))
                  (ts-vn "Creo không cho đổi số"))
                 (t
                  (when (equal *ts-so-ve* cu) (setq *ts-so-ve* moi))
                  (ts-so-chuyen-tay cu moi)
                  (setq kq nil)
                  (when (equal co "1")
                    (ts-so-dat-to moi (nthcdr 3 d))
                    (setq kq (ts-so-khung (sd-am-inq-name (ts-dk-to2 moi))))
                    (ts-kt-cap1 (sd-am-inq-name (ts-dk-to2 moi))))
                  kq))))))

(defun ts-so-doc ()              ; danh sach dong, nil neu khong phai viec cua Creo nay
  (let ((out nil) (l nil) (f "@DIR@/so_viec.txt"))
    (when (and *ts-in-ma* (probe-file f))
      (with-open-file (s f :direction :input :external-format :utf-8)
        (loop (setq l (read-line s nil nil)) (when (or (null l) (equal l "HET")) (return)) (push (ts-kt-split l) out)))
      (setq out (nreverse out))
      (if (and l (equal (first (first out)) *ts-in-ma*)) out nil))))

(defun ts-so-xong (kq huy)
  (let ((sh (if *ts-so-ve* (ts-dk-to2 *ts-so-ve*) nil)) (tab (code-char 9)))
    (ts-kt-tay-ghi)
    (unless huy (ts-bom-lam-moi))
    (when (and sh (not (equal (sd-am-inq-name sh) (sd-am-inq-name (sd-am-inq-curr-sheet)))))
      (sd-call-cmds (am_current_sheet (sd-am-inq-name sh)) :failure nil))
    (with-open-file (s "@DIR@/so_kq.txt" :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "~A~A~A~%" *ts-so-id* tab (if huy "HUY" "XONG"))
      (dolist (x (sd-am-inq-all-sheets)) (format s "T~A~A~%" tab (sd-am-inq-name x)))
      (dolist (x *ts-so-cum-hong*) (format s "W~A~A~%" tab x))
      (dolist (x kq) (format s "L~A~A~A~A~%" tab (first x) tab (or (second x) "OK")))
      (format s "HET~%"))))

(defun ts-so-bat ()
  (let ((v (if (ts-2d-co) (ts-so-doc) nil)))
    (when v
      (delete-file "@DIR@/so_viec.txt")
      (setq *ts-so-id* (second (first v)) *ts-so-cach* nil *ts-so-hong* nil *ts-in-ma* nil)
      (ts-kt-read)
;; o de trong thi giu ma, ten da dien truoc do
      (unless (member (second (second v)) '(nil "") :test #'equal) (ts-dk-dat "*" "MACHUNG" (second (second v)) ""))
      (unless (member (third (second v)) '(nil "") :test #'equal) (ts-dk-dat "*" "TENCUM" (third (second v)) ""))
      (ts-kt-tay-ghi)
      (ts-kt-san)
      (let ((h (make-hash-table :test #'equal)))
        (dolist (x v) (when (equal (first x) "C") (setf (gethash (second x) h) (third x))))
        (when (> (hash-table-count h) 0) (ts-so-cum (sd-pathname-to-obj "/") h))
        (setq *ts-so-cum-hong* nil)
        (maphash #'(lambda (k x) (push k *ts-so-cum-hong*)) h))
      ;; lam theo 3D: ghi so, ma cum vao model va thay khung
      (setq *ts-so-kh* (equal (second (assoc "KH" v :test #'equal)) "1"))
      (when (and (assoc "R3" v :test #'equal) (fboundp 'ts-cay-ghi))
        (setq *ts-so-cum-hong* (funcall 'ts-cay-ghi v)))
      (setq *ts-so-ve* (if (sd-am-inq-curr-sheet) (format nil "~A" (sd-am-inq-name (sd-am-inq-curr-sheet))) nil))
      (unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))
      (ts-viec-dat "DANHSO"
                   (mapcar #'(lambda (d) (cons (if (equal (third d) "2") (first d) (format nil "~A > ~A" (first d) (second d))) d))
                           (mapcar #'rest (remove-if-not #'(lambda (x) (equal (first x) "T")) v)))
                   #'ts-so-mot
                   #'(lambda (kq huy cua) (ts-so-xong kq huy))))))
(push :danhso *ts-them*)

;; Phai co :part, neu khong Creo chi do chi tiet dang active
;; ---------------------------------------------------------------- 2D: the tich, dien tich de tim ban ve trung
(defvar *ts-hinh-o* nil)
(defun ts-hinh-do (muc)          ; muc: :volume hoac :area cua *ts-hinh-o*
  (let ((l (find-symbol "GET_VOL_PROP" "OLI")) (v nil))
    (when l
      (setq v (eval (list 'sd-call-cmds (list l :for_part :part '*ts-hinh-o* muc) :failure nil))))
    (if (numberp v) (format nil "~,3F" (coerce v 'double-float)) nil)))

(defun ts-hinh-tinh (id)         ; toi da 8 giay, phan con lai de lan sau
  (let ((tab (code-char 9)) (roi (make-hash-table :test #'equal)) (t0 (get-universal-time)) (k nil) (v nil) (a nil))
    (with-open-file (s "@DIR@/hinh_kq.txt" :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "~A~A~%" id tab)
      (dolist (sh *ts-in-cac*)
        (dolist (o (rest sh))
          (when (and (sd-inq-part-p o) (< (- (get-universal-time) t0) 8))
            (setq k (sd-inq-obj-contents-sysid o))
            (unless (gethash k roi)
              (setf (gethash k roi) t)
              (setq *ts-hinh-o* o)
              (setq v (ts-hinh-do :volume))
              (setq a (if v (ts-hinh-do :area) nil))
              (when (and v a) (format s "V~A~A~A~A~A~A~%" tab k tab v tab a))))))
      (setq *ts-hinh-o* nil)
      (format s "HET~%"))
    nil))

(defun ts-hinh-bat ()
  (let ((l nil) (f "@DIR@/hinh_viec.txt"))
    (when (and (ts-2d-co) *ts-in-ma* (probe-file f))
      (with-open-file (s f :direction :input :external-format :utf-8) (setq l (ts-in-tach (read-line s nil ""))))
      (when (equal (first l) *ts-in-ma*)
        (delete-file f)
        (unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))
        ;; co viec khac dang tam dung thi khong chen vao
        (unless *ts-vc-id*
          (ts-viec-dat "HINH" (list (cons "hinh" (second l))) #'ts-hinh-tinh nil))))))

;; ---------------------------------------------------------------- 2D: BOM va so vi tri cho to tong cum, tong han
;; Dung BOM co san cua Creo (am_bom_scan3d, am_bom_numbers, am_bom_draw, am_pos_create), cot va mau bang la cua TKC
(defvar *ts-bom-cua* nil)        ; (ma-3D kieu) cua BOM dang nap
(defvar *ts-bom-o* nil)          ; doi tuong truyen vao lenh
(defvar *ts-bom-p* nil)
(defvar *ts-bom-mua* nil)
(defvar *ts-bom-ma* nil)         ; ma du an, ten cum cua to dang mo
(defvar *ts-bom-ten* nil)
(defvar *ts-bom-goc* nil)        ; bang: ma-3D cum tong -> (ma ten)

(defun ts-bom-ghi (&rest a)
  (with-open-file (s "@DIR@/nhat_ky_bom.txt" :direction :output :if-exists :append
                     :if-does-not-exist :create :external-format :utf-8)
    (format s "@BAN@ ~{~A ~}~%" a)))

(defvar *ts-bom-r* nil)          ; lenh Creo vua goi co chay xong khong
;; goi lenh BOM cua Creo theo ten; ds: cac cach viet tham so, thu lan luot
(defun ts-bom-lenh (ten xong &rest ds)
  (let ((l (or (find-symbol ten "OLI") (find-if #'fboundp (find-all-symbols ten)))) (kq nil) (n 0))
    (setq *ts-bom-r* nil)
    (if (null l) (ts-bom-ghi ten "khong co")
      (dolist (d ds)
        (unless kq
          (setq n (+ n 1))
          (ts-goi "SD-AM-ERRORS" :clear)
          (setq *ts-bom-r* (eval (list 'sd-call-cmds (cons l d) :success t :failure nil)))
          (setq kq (funcall xong))
          (ts-bom-ghi ten "cach" n (if kq "duoc" "khong") (if *ts-bom-r* "T" "NIL") (or (ts-k2-loi) "")))))
    kq))

(defun ts-bom-dong ()            ; so dong cua BOM dang nap. Chua quet lan nao thi chua co bang, hoi thang la Creo bao loi
  (let* ((d "AM-BOM-DATA-DTAB") (l (or (if (ts-goi "SD-DISPLAY-TABLE-P" d) (ts-goi "SD-GET-DISPLAY-TABLE-LOGICAL-TABLE" d) nil) "AM-BOM-DATA-LTAB"))
         (n (if (ts-goi "SD-LOGICAL-TABLE-P" l) (ts-goi "SD-GET-LOGICAL-TABLE-NUMBER-OF-ROWS" l) nil)))
    (if (numberp n) n 0)))
(defun ts-bom-an () (when (ts-goi "SD-DISPLAY-TABLE-P" "AM-BOM-DATA-DTAB") (ts-goi "SD-HIDE-DISPLAY-TABLE" "AM-BOM-DATA-DTAB")))

;; ---- gia tri cac cot
(defun ts-bom-chuoi (s n)        ; cat cho vua o
  (if (> (length s) n) (concatenate 'string (string-right-trim " " (subseq s 0 (- n 2))) "..") s))
(defun ts-bom-bo-duoi (s)        ; bo .prt .stp .asm va phan sau no
  (let ((u (string-upcase s)) (p nil) (q nil))
    (dolist (x '(".PRT" ".STP" ".STEP" ".ASM" ".SLDPRT" ".SLDASM" ".IGS" ".X_T"))
      (setq q (search x u))
      (when (and q (> q 0) (or (null p) (< q p))) (setq p q)))
    (if p (subseq s 0 p) s)))
(defun ts-bom-duoi-so (o)        ; duoi so theo so da luu trong 3D: "-01-02", nil neu chua danh so
  (let* ((s (ts-tkc-doc o "TKC_SO" :SO)) (n (ts-dk-so s)))
    (cond ((and (= (length s) 7) (>= n 1000000) (< n 1900000))
           (let ((a (mod (floor n 10000) 100)) (b (mod (floor n 100) 100)) (c (mod n 100)))
             (format nil "-~2,'0D~A~A" a (if (= (+ b c) 0) "" (format nil "-~2,'0D" b)) (if (= c 0) "" (format nil "-~2,'0D" c)))))
          (t nil))))
;; Ma cua mot dong. Uu tien so da luu trong 3D; khong co thi tim ban ve da mo truoc day (so_ban_ve.txt)
(defvar *ts-bom-day* nil)        ; ma-3D cum tong cua ban ve nay
(defvar *ts-bom-so* "")          ; so ban ve cua cum dang lap BOM
(defvar *ts-bom-cu* nil)         ; bang: ma-3D -> (ban-ve to) da ve o ban ve khac
(defvar *ts-bom-sl* nil)         ; bang: ma-3D -> so luong
(defvar *ts-bom-dem* 0)          ; so lan Creo hoi ten khi quet: biet chac vua quet that, khong lay nham BOM cu
(defun ts-bom-duoi (s)           ; "1010200" -> "-01-02", nil neu khong phai so ban ve
  (let ((n (ts-dk-so s)))
    (if (and (= (length s) 7) (>= n 1000000) (< n 1900000))
        (let ((a (mod (floor n 10000) 100)) (b (mod (floor n 100) 100)) (c (mod n 100)))
          (cond ((and (= b 0) (= c 0)) (format nil "-~2,'0D" a)) ((= b 0) (format nil "-~2,'0D(BTH)" a))
                ((= c 0) (format nil "-~2,'0D-~2,'0D" a b)) (t (format nil "-~2,'0D-~2,'0D-~2,'0D" a b c))))
      nil)))
(defun ts-bom-co (v) (if (and (stringp v) (not (equal v ""))) v nil))
(defun ts-bom-rieng-p (s)        ; so nay thuoc dung cum dang lap BOM
  (let ((c *ts-bom-so*))
    (cond ((not (= (length c) 7)) (or (equal (cadr *ts-bom-cua0*) :het) (equal (subseq s 3) "0000")))
          ((equal (subseq c 3) "0000") (and (equal (subseq s 0 3) (subseq c 0 3)) (or (equal (cadr *ts-bom-cua0*) :het) (equal (subseq s 5) "00"))))
          (t (equal (subseq s 0 5) (subseq c 0 5))))))
(defvar *ts-bom-cua0* nil)       ; (ma-3D kieu) dang quet
(defun ts-bom-tin (o)            ; (duoi ma ten dung-chung to), duoi nil: chua co ban ve
  (let* ((s (ts-tkc-doc o "TKC_SO" :SO)) (gid (ts-tkc-doc o "TKC_SO" :GOC)) (d (ts-bom-duoi s))
         (g (gethash gid *ts-bom-goc*)) (minh (or (equal gid *ts-bom-day*) (equal gid ""))) (cu nil))
    (cond ((and d minh) (list d *ts-bom-ma* *ts-bom-ten*
                              (if (ts-bom-rieng-p s) nil
                                (if (= (length d) 3) (ts-vn "Cụm tổng")
                                  (format nil "~A ~A" (ts-vn "Cụm") (subseq d 1 (or (position #\- d :from-end t) 3)))))
                              s))
          ((and d g) (list d (ts-bom-co (first g)) (ts-bom-co (second g)) (or (ts-bom-co (second g)) (ts-bom-co (first g)) (ts-vn "Cụm khác")) nil))
          ((setq cu (gethash (sd-inq-obj-contents-sysid o) *ts-bom-cu*))
           (let ((ma (ts-kt-co (gethash (list (first cu) "*" "MACHUNG") *ts-kt-tay*))) (ten (ts-kt-co (gethash (list (first cu) "*" "TENCUM") *ts-kt-tay*))))
             (list (or (ts-bom-duoi (second cu)) (if (equal (second cu) "1") "" (concatenate 'string "-" (second cu)))) ma ten (or ten (first cu)) nil)))
          (t (list nil nil nil nil nil)))))
(defun ts-bom-c-ten (o)
  (setq *ts-bom-dem* (+ 1 *ts-bom-dem*))
  (let ((x (ts-bom-tin o)))
    (ts-bom-chuoi (if (and (first x) (third x)) (concatenate 'string (third x) (ts-kt-duoi-ten (first x)))
                    (ts-bom-bo-duoi (sd-inq-obj-basename o)))
                  30)))
(defun ts-bom-c-so (o)
  (let* ((x (ts-bom-tin o)) (sh (if (fifth x) (ts-dk-to2 (fifth x)) nil)) (r (if sh (ts-kt-gia sh 5) nil)))
    (if (and (first x) (second x))
        (ts-bom-chuoi (concatenate 'string (second x) (first x) (if (or (null (ts-bom-co r)) (equal r "R0") (equal r "-")) "" (concatenate 'string "-" r))) 26)
      "")))
;; ---- mot muc cua BOM: #(khoa ma-3D doi-tuong loai so-luong cac-cum cac-ban-dat ten). loai: :gc gia cong, :cum cum han, :mua hang mua, :la chua phan loai
(defvar *ts-bom-muc* nil)        ; muc dang tinh, de cac cot lay so luong, dung chung
(defvar *ts-bom-la-tong* t)
(defun ts-bom-c-sl (o) (if *ts-bom-muc* (format nil "~2,'0D" (aref *ts-bom-muc* 4)) ""))
(defun ts-bom-c-vl (o) (if (and (sd-inq-part-p o) (not (and *ts-bom-muc* (eq (aref *ts-bom-muc* 3) :mua)))) (ts-bom-chuoi (or (ts-bom-co (ts-mat o)) "") 13) ""))
(defun ts-bom-noi (l)            ; ("01" "03") -> "Cum 01, 03"
  (let ((r "") (d nil)) (dolist (x (sort (copy-list l) #'string<)) (setq r (if d (concatenate 'string r ", " x) x) d t)) (concatenate 'string (ts-vn "Cụm") " " r)))
(defun ts-bom-c-chung (o)        ; bang tong: cac cum cung dung chi tiet nay. Bang cum con: cum da co ma
  (let ((x (ts-bom-tin o)) (m *ts-bom-muc*))
    (ts-bom-chuoi (cond ((or (null m) (not (member (aref m 3) '(:gc :cum)))) "")
                        ((and (fourth x) (null (fifth x))) (fourth x))
                        ((not *ts-bom-la-tong*) (or (fourth x) ""))
                        ((cdr (aref m 5)) (ts-bom-noi (aref m 5)))
                        (t ""))
                  19)))
(defun ts-bom-c-note (o)
  (let ((k (if *ts-bom-muc* (aref *ts-bom-muc* 3) nil)) (a nil) (b nil))
    (ts-bom-chuoi (cond ((eq k :mua) (ts-vn "Mua ngoài"))
                        ((eq k :cum) (ts-vn "Cụm hàn"))
                        ((not (sd-inq-part-p o)) "")
                        (t (setq a (ts-bom-co (ts-xl o :NHIET)) b (ts-bom-co (ts-xl o :BEMAT)))
                           (cond ((and a b) (concatenate 'string a ", " b)) (a a) (b b) ((eq k :la) (ts-vn "Chưa phân loại")) (t ""))))
                  14)))

;; ---- lay danh sach thang tu 3D
(defun ts-bom-file-p (ten) (not (equal (ts-bom-bo-duoi ten) ten)))
(defun ts-bom-goc-ten (ten)      ; ten hang mua: bo .stp .prt va .1 .2 o cuoi
  (let* ((s (ts-bom-bo-duoi ten)) (n (length s)))
    (loop
      (when (or (< n 3) (not (digit-char-p (char s (- n 1))))) (return))
      (setq n (- n 1))
      (loop (when (or (< n 2) (not (digit-char-p (char s (- n 1))))) (return)) (setq n (- n 1)))
      (if (and (> n 2) (eql (char s (- n 1)) #\.)) (setq n (- n 1) s (subseq s 0 n)) (return)))
    s))
(defvar *ts-bom-coso* nil)       ; nho: ma-3D cum -> co chi tiet da danh so ben trong khong
(defun ts-bom-coso-p (o)
  (if (sd-inq-part-p o) (if (ts-bom-duoi-so o) t nil)
    (let* ((id (sd-inq-obj-contents-sysid o)) (v (gethash id *ts-bom-coso*)))
      (if v (eq v :co)
        (let ((c (or (ts-bom-duoi-so o) (some #'ts-bom-coso-p (ts-con o))))) (setf (gethash id *ts-bom-coso*) (if c :co :khong)) (if c t nil))))))
(defun ts-bom-xep (o)            ; loai mot chi tiet
  (let ((m (gethash (sd-inq-obj-contents-sysid o) *ts-bom-mua*)))
    (cond ((ts-bom-duoi-so o) :gc)
          ((null m) (if (ts-bom-file-p (sd-inq-obj-basename o)) :mua :la))
          ((equal (second m) "GC") :gc)
          ((equal (first m) "1") :mua)
          (t :gc))))
(defvar *ts-bom-le* 0)           ; so chi tiet dung thanh dong
(defvar *ts-bom-nuot* 0)         ; so chi tiet nam ben trong hang mua, khong tach dong
(defun ts-bom-dem-ct (o) (if (sd-inq-part-p o) 1 (let ((n 0)) (dolist (k (ts-con o)) (setq n (+ n (ts-bom-dem-ct k)))) n)))
(defun ts-bom-gom (tu)           ; cac muc trong cum tu, chua xep thu tu
  (let ((h (make-hash-table :test #'equal)) (l nil))
    (labels ((them (o loai cum)
               (let* ((id (sd-inq-obj-contents-sysid o)) (ten (ts-bom-goc-ten (sd-inq-obj-basename o)))
                      (k (if (eq loai :mua) (concatenate 'string "M|" (string-upcase ten)) id)) (m (gethash k h)))
                 (unless m
                   (setq m (vector k id o loai 0 nil nil ten))
                   (setf (gethash k h) m)
                   (push m l))
                 (setf (aref m 4) (+ 1 (aref m 4)))
                 (setf (aref m 5) (adjoin cum (aref m 5) :test #'equal))
                 (setf (aref m 6) (adjoin (or (ts-goi "SD-INQ-OBJ-SYSID" o) "") (aref m 6) :test #'equal))))
             (di (o cum)
               (dolist (k (ts-con o))
                 (cond ((sd-inq-part-p k) (setq *ts-bom-le* (+ 1 *ts-bom-le*)) (them k (ts-bom-xep k) cum))
                       ((not (sd-inq-assembly-p k)) (di k cum))
                       ((and (or (ts-bom-file-p (sd-inq-obj-basename k)) (null (ts-con k))) (not (ts-bom-coso-p k))) (setq *ts-bom-nuot* (+ *ts-bom-nuot* (ts-bom-dem-ct k))) (them k :mua cum))
                       (t
                        (when (member (ts-cum-loai k) '("H" "G") :test #'equal) (them k :cum cum))
                        (di k (let ((d (ts-bom-duoi-so k))) (if d (subseq d 1) cum))))))))
      (di tu (let ((d (ts-bom-duoi-so tu))) (if d (subseq d 1) (ts-vn "tổng")))))
    l))
(defun ts-bom-truoc-p (a b)      ; thu tu dong: theo so ban ve, roi chi tiet chua co so, cuoi la hang mua xep theo ten
  (flet ((hang (m) (let* ((o (aref m 2)) (s (if (ts-bom-duoi-so o) (ts-dk-so (ts-tkc-doc o "TKC_SO" :SO)) nil)) (g (ts-tkc-doc o "TKC_SO" :GOC)))
                     (cond ((eq (aref m 3) :mua) 9000000) ((null s) 8000000) ((or (equal g "") (equal g *ts-bom-day*)) s) (t (+ s 3000000))))))
    (let ((x (hang a)) (y (hang b)))
      (or (< x y) (and (= x y) (if (string< (string-upcase (aref a 7)) (string-upcase (aref b 7))) t nil))))))

(defun ts-bom-doc-cu ()          ; cac chi tiet da co ban ve o ban ve khac tren may nay
  (setq *ts-bom-cu* (make-hash-table :test #'equal))
  (when (probe-file "@DIR@/so_ban_ve.txt")
    (with-open-file (s "@DIR@/so_ban_ve.txt" :direction :input :external-format :utf-8)
      (let ((l nil) (v nil) (bv (ts-kt-bv)))
        (loop
          (setq l (read-line s nil nil))
          (when (null l) (return))
          (setq v (ts-kt-split l))
          (when (and (> (length v) 3) (not (equal (first v) bv)) (not (equal (third v) "")) (null (gethash (third v) *ts-bom-cu*)))
            (setf (gethash (third v) *ts-bom-cu*) (list (first v) (second v)))))))))

(defvar *ts-bom-cot* '(("TKC_B_TEN" "Part Name" ts-bom-c-ten) ("TKC_B_SL" "Q.ty" ts-bom-c-sl) ("TKC_B_MA" "Draw No" ts-bom-c-so)
                       ("TKC_B_VL" "Material" ts-bom-c-vl) ("TKC_B_CHUNG" "Dung chung" ts-bom-c-chung) ("TKC_B_NOTE" "Note" ts-bom-c-note)))
(defun ts-bom-san ()             ; dang ky cot, mau bang, mau so vi tri; mot lan moi phien
  (unless (equal (get 'ts-bom-san 'done) 2)
    (dolist (x *ts-bom-cot*)
      (let ((f (third x)))
        (ts-kt-docu "DOCU-REGISTER-BOM-ATTR" :attr-type (first x) :attr-title (format nil "TKC ~A" (second x)) :attr-display t
                    :attr-value-fnc #'(lambda (o) (funcall f o)))))
    (ts-kt-docu "DOCU-LOAD-BOM-HEAD-LAYOUT" :ui-name "TKC PART LIST" :file "@DIR@/bom_dau.mi")
    (ts-kt-docu "DOCU-LOAD-BOM-COMP-LAYOUT" :ui-name "TKC PART LIST" :file "@DIR@/bom_dong.mi")
    (ts-kt-docu "DOCU-LOAD-BOM-FLAG-LAYOUT" :ui-name "TKC SO" :file "@DIR@/bom_so.mi")
    (setf (get 'ts-bom-san 'done) 2)))

;; ---- cum 3D cua to dang mo
(defun ts-bom-tim (so o)         ; cum da luu so ban ve nay
  (cond ((sd-inq-part-p o) nil)
        ((and (sd-inq-assembly-p o) (equal (ts-tkc-doc o "TKC_SO" :SO) so)) o)
        (t (some #'(lambda (k) (ts-bom-tim so k)) (ts-con o)))))
(defun ts-bom-to-cum (sh)        ; (cum co-lien-ket)
  (let* ((o (ts-kt-owner sh)) (s (format nil "~A" (sd-am-inq-name sh))) (n (length s)))
    (cond ((and o (not (sd-inq-part-p o))) (list o t))
          (o (list nil t))
          (t (list (ts-bom-tim (if (and (= n 7) (equal (subseq s 3) "0001")) (concatenate 'string (subseq s 0 3) "0000") s)
                               (sd-pathname-to-obj "/")) nil)))))
(defun ts-bom-gom-goc (o)        ; ma, ten cum tong da luu trong 3D
  (unless (sd-inq-part-p o)
    (when (and (sd-inq-assembly-p o) (sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents))
      (setf (gethash (sd-inq-obj-contents-sysid o) *ts-bom-goc*)
            (list (ts-tkc-doc o "TKC_GOC" :MA) (ts-tkc-doc o "TKC_GOC" :TEN))))
    (dolist (k (ts-con o)) (ts-bom-gom-goc k))))

;; ---- nap danh sach cua minh vao bang BOM cua Creo, bang chinh cac macro BOM co san cua Creo (am_bomif.m, sdam_bom.m)
(defvar *ts-bom-ds* nil)         ; cac muc cua BOM tong, dung thu tu so vi tri
(defvar *ts-bom-vt* nil)         ; bang: khoa muc -> so vi tri
(defvar *ts-bom-r-id* nil)       ; ma-3D cum tong da quet
(defvar *ts-bom-n* 0)            ; so dong dang nap
(defvar *ts-bom-im* nil)         ; t: khong hien thong bao
(defun ts-bom-q (s) (concatenate 'string "\"" (remove #\" (remove (code-char 9) s)) "\""))
(defun ts-bom-gui (&rest l) (ts-goi "SD-EXECUTE-ANNOTATOR-COMMAND" :cmd (format nil "~{~A~^ ~}" l)))
(defun ts-bom-hoi (f) (ts-goi "SD-EXECUTE-ANNOTATOR-FUNCTION" :fnc f))

(defun ts-bom-goc-cua (o)        ; cum tong ma cum nay thuoc ve
  (let ((g (ts-tkc-doc o "TKC_SO" :GOC)) (r nil))
    (cond ((sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents) o)
          ((equal g "") o)
          (t (labels ((tim (k) (cond ((sd-inq-part-p k) nil)
                                     ((and (sd-inq-assembly-p k) (equal (sd-inq-obj-contents-sysid k) g)) k)
                                     (t (some #'tim (ts-con k))))))
               (setq r (tim (sd-pathname-to-obj "/"))))
             (or r o)))))

(defun ts-bom-chuan (r sh)       ; chuan bi so lieu de tinh cac cot cua cum tong r
  (setq *ts-bom-mua* (ts-mua-ngoai) *ts-bom-goc* (make-hash-table :test #'equal)
        *ts-bom-coso* (make-hash-table :test #'equal) *ts-bom-day* (sd-inq-obj-contents-sysid r) *ts-bom-so* "" *ts-bom-cua0* (list nil :het)
        *ts-bom-ma* (ts-kt-chung sh "MACHUNG") *ts-bom-ten* (ts-kt-chung sh "TENCUM") *ts-bom-muc* nil *ts-bom-nuot* 0 *ts-bom-le* 0)
  (ts-bom-gom-goc (sd-pathname-to-obj "/"))
  (let ((g (gethash *ts-bom-day* *ts-bom-goc*))) ; khung ten chua dien ma, ten thi lay cai da luu trong 3D
    (setq *ts-bom-ma* (or *ts-bom-ma* (ts-bom-co (first g))) *ts-bom-ten* (or *ts-bom-ten* (ts-bom-co (second g)))))
  (ts-bom-doc-cu))
(defun ts-bom-quet (r sh)        ; quet cum tong va lap danh sach. nil neu duoc, chuoi neu loi
  (ts-kt-read)
  (ts-bom-san)
  (setq *ts-bom-r-id* nil *ts-bom-cua* nil *ts-bom-o* r *ts-bom-dem* 0)
  (ts-bom-chuan r sh)
  (ts-bom-lenh "AM_BOM_SCAN3D" #'(lambda () (and (> (ts-bom-dong) 0) (> *ts-bom-dem* 0))) '(:assy *ts-bom-o* :all_levels :complete) '(:assy *ts-bom-o* :all_levels))
  (ts-bom-an)
  (if (or (= (ts-bom-dong) 0) (= *ts-bom-dem* 0)) (ts-vn "Creo không quét được cụm này. Hãy bấm Tôi gặp lỗi trong Cài đặt.")
    (let ((n 0))
      (setq *ts-bom-ds* (sort (ts-bom-gom r) #'ts-bom-truoc-p) *ts-bom-vt* (make-hash-table :test #'equal) *ts-bom-r-id* *ts-bom-day*)
      (dolist (m *ts-bom-ds*) (setq n (+ n 1)) (setf (gethash (aref m 0) *ts-bom-vt*) n))
      (ts-bom-ghi "quet" (sd-inq-obj-basename r) "creo" (ts-bom-dong) "dong, danh sach" n "dong")
      (if (= n 0) (ts-vn "Cụm này chưa có chi tiết nào trong 3D.") nil))))

(defun ts-bom-nap-dong (ds tong) ; thay cac dong cua Creo bang ds. t neu Creo nhan du
  (let ((n 0) (dem 0) (id nil) (kq nil) (l nil))
    (setq *ts-bom-la-tong* tong *ts-bom-cua* nil)
    (ts-bom-gui "Docu_init_ic_sysids_ltab" "DELETE_LTAB_ROW Docu_am_bom_comp_ltab ALL"
                "Docu_add_bom_comp_ltab_key_val" (ts-bom-q *ts-bom-r-id*)
                "Docu_add_bom_comp_ltab_val" (ts-bom-q *ts-bom-r-id*) "\"PART_NAME\"" (ts-bom-q (or *ts-bom-ten* "")))
    (dolist (m ds)
      (setq *ts-bom-muc* m id (ts-bom-q (aref m 1)) n (+ n 1) l nil)
      (dolist (c *ts-bom-cot*)
        (push (format nil "Docu_add_bom_comp_ltab_val ~A \"~A\" ~A" id (first c)
                      (ts-bom-q (if (and (equal (first c) "TKC_B_TEN") (eq (aref m 3) :mua)) (ts-bom-chuoi (aref m 7) 30) (funcall (third c) (aref m 2))))) l))
      (push (format nil "Docu_add_bom_comp_ltab_val ~A \"PART_NAME\" ~A" id (ts-bom-q (aref m 7))) l)
      (apply #'ts-bom-gui "Docu_add_bom_comp_ltab_key_val" id (nreverse l))
      (dolist (i (aref m 6))
        (unless (equal i "") (ts-bom-gui "Docu_addto_ic_sysid_ltab" (ts-bom-q i) id (ts-bom-q (aref m 7))))))
    (setq *ts-bom-hang* (mapcar #'(lambda (m) (ts-bom-hang m (gethash (aref m 0) *ts-bom-vt* 0))) ds) *ts-bom-muc* nil)
    (ts-bom-gui "Docu_activate_new_sd_bom" (ts-bom-q *ts-bom-r-id*))
    (dolist (m ds)
      (ts-bom-gui "Docu_bom_chg_entry_pos_no" (ts-bom-q (aref m 1)) (format nil "\"~D\"" (gethash (aref m 0) *ts-bom-vt* 0))))
    (setq kq (ts-bom-hoi "Docu_inq_current_bom_rows_fnc") dem (cond ((numberp kq) kq) ((stringp kq) (ts-dk-so kq)) (t 0)))
    (setq *ts-bom-n* n)
    (ts-bom-ghi "nap" n "dong, Creo co" dem (or (ts-k2-loi) ""))
    (when (and tong (= dem n))
      (ts-bom-lenh "AM_BOM_NUMBERS" #'(lambda () t) '(:by_step :on :by_step_start 1 :by_step_incr 1))
      (ts-bom-an)
      ;; so da gan tren moi to doi theo bang nay
      (setq l nil)
      (dolist (m ds) (push (format nil "Docu_bom_upd_entry_pos_no ~A" (ts-bom-q (aref m 1))) l))
      (apply #'ts-bom-gui "INQ_PART NO_UNIQUE_LIST '.' LET Tkc_bom_pid (INQ 302)" (append (nreverse l) (list "EDIT_PART Tkc_bom_pid")))
      (setq *ts-bom-cua* *ts-bom-r-id*))
    (= dem n)))

;; lai = t: doc lai 3D. con = t: chi cac dong cua cum tren to dang mo, giu dung so vi tri cua BOM tong. Tra ve chuoi loi, nil neu duoc
(defun ts-bom-nap (con lai)
  (let* ((sh (sd-am-inq-curr-sheet)) (x (if sh (ts-bom-to-cum sh) nil)) (o (first x)) (r nil) (e nil) (rid nil) (ds nil))
    (cond ((null sh) (ts-vn "Chưa mở tờ bản vẽ nào."))
          ((and (null o) (second x)) (ts-vn "Tờ này vẽ một chi tiết, không phải cụm nên không có BOM."))
          ((null o) (ts-vn "Không tìm thấy cụm 3D của tờ này. Hãy nạp 3D của cụm rồi bấm Cập nhật từ 3D trước."))
          (t
           (setq r (ts-bom-goc-cua o) rid (sd-inq-obj-contents-sysid r))
           (when (or lai (not (equal rid *ts-bom-r-id*))) (setq e (ts-bom-quet r sh)))
           (cond (e e)
                 ((and con (not (equal rid (sd-inq-obj-contents-sysid o))))
                  (unless (or (ts-bom-nap-dong *ts-bom-ds* t)) (setq e t))
                  (setq *ts-bom-so* (ts-tkc-doc o "TKC_SO" :SO)
                        ds (sort (ts-bom-gom o) #'(lambda (a b) (< (gethash (aref a 0) *ts-bom-vt* 99999) (gethash (aref b 0) *ts-bom-vt* 99999)))))
                  ;; hang mua trung ten: dung ma cua muc trong BOM tong
                  (dolist (m ds) (let ((g (find (aref m 0) *ts-bom-ds* :key #'(lambda (z) (aref z 0)) :test #'equal))) (when g (setf (aref m 1) (aref g 1)))))
                  (cond (e (ts-vn "Creo không nạp được danh sách BOM. Hãy bấm Tôi gặp lỗi trong Cài đặt."))
                        ((null ds) (ts-vn "Cụm này chưa có chi tiết nào trong 3D."))
                        ((ts-bom-nap-dong ds nil) nil)
                        (t (ts-vn "Creo không nạp được danh sách BOM. Hãy bấm Tôi gặp lỗi trong Cài đặt."))))
                 ((and (not lai) (equal *ts-bom-cua* rid)) (ts-bom-an) nil)
                 ((ts-bom-nap-dong *ts-bom-ds* t) nil)
                 (t (ts-vn "Creo không nạp được danh sách BOM. Hãy bấm Tôi gặp lỗi trong Cài đặt.")))))))

;; ---- bang tren to
(defun ts-bom-cac-bang (sh)      ; cac bang BOM dang co tren to
  (remove-if-not #'(lambda (k) (search "BOM_SKETCH" (string-upcase (format nil "~A" (sd-am-inq-name k)))))
                 (ts-goi "SD-AM-INQ-ALL-SKETCHES" sh)))
(defun ts-bom-xoa (sh)           ; t neu khong con bang cu
  (dolist (k (ts-bom-cac-bang sh))
    (setq *ts-bom-o* k)
    (let ((n (length (ts-bom-cac-bang sh))))
      (ts-bom-lenh "AM_SKETCH_DELETE" #'(lambda () (< (length (ts-bom-cac-bang sh)) n)) '(:sketch *ts-bom-o* :yes) '(:sketch *ts-bom-o* :yes :complete))))
  (null (ts-bom-cac-bang sh)))

(defun ts-bom-mau (ten)
  (dolist (x '("DOCU-SET-CURRENT-BOM-HEAD-LAYOUT" "DOCU-SET-CURRENT-BOM-COMP-LAYOUT" "DOCU-SET-CURRENT-BOM-SKETCH-LAYOUT"))
    (let ((f (find-symbol x "DOCU"))) (when (and f (fboundp f)) (funcall f ten))))
  (ts-kt-docu "DOCU-SET-CURRENT-BOM-ATTACH-MODE" "LOWER_RIGHT")
  (ts-kt-docu "DOCU-SET-CURRENT-BOM-GROWTH-DIR" :grow-upward))

;; Bang nam ngay tren khung ten, rong bang khung ten. Khung A3 cu ve san dau bang PART LIST 5 cot nen phai doi sang khung moi.
;; KH: "2" to da thay khung cong ty, "3" khung khong con dau bang ve san
(defun ts-bom-khung (sh)         ; ("A3"/"A4" goc) neu to dung khung cong ty, da doi khung neu can; nil neu khong
  (let* ((c (ts-k2-goc sh)) (so (format nil "~A" (sd-am-inq-name sh))) (k (format nil "to ~A" so)) (w 0) (h 0) (co nil) (kh (ts-kt-tay k "KH")) (e nil))
    (when c
      (setq w (- (gpnt2d_x (second c)) (gpnt2d_x (first c))) h (- (gpnt2d_y (second c)) (gpnt2d_y (first c))))
      (setq co (cond ((and (< (abs (- w 420)) 3) (< (abs (- h 297)) 3)) "A3") ((and (< (abs (- w 297)) 3) (< (abs (- h 210)) 3)) "A4") (t nil))))
    (cond ((null co) nil)
          ((or (equal kh "3") (and (equal kh "2") (equal co "A4"))) (list co c))
          ((null (ts-k2-chon "TU" co)) nil)
          (t
           (setq e (ts-k2-mot-ten (sd-am-inq-name sh) "TU"))
           (ts-bom-ghi "doi khung to" so co (or e "duoc"))
           (cond ((or (null e) (eql (search (ts-vn "đã thay") e) 0))
                  (ts-dk-dat k "KH" "3" "")
                  (ts-kt-tay-ghi)
                  (ts-kt-cap1 (sd-am-inq-name sh))
                  (setq c (ts-k2-goc sh))
                  (if c (list co c) nil))
                 (t nil))))))
(defun ts-bom-cho (sh)           ; diem dat goc duoi phai cua bang, nil: de nguoi dung bam
  (let ((k (ts-bom-khung sh)))
    (if k (make-gpnt2d :x (- (gpnt2d_x (second (second k))) 5) :y (+ (gpnt2d_y (first (second k))) 37.0147)) nil)))

(defun ts-bom-ve (tay)           ; tay = t: de nguoi dung bam cho dat bang
  (let* ((sh (sd-am-inq-curr-sheet)) (sach (ts-bom-xoa sh)) (cho (if (or tay (not sach)) nil (ts-bom-cho sh))) (n 0) (w (not (second (ts-bom-to-cum sh)))))
    (setq sh (sd-am-inq-curr-sheet))
    (ts-bom-mau "TKC PART LIST")
    (cond ((not sach) (ts-bao (ts-vn "Trên tờ đang có bảng BOM cũ. Hãy xoá bảng đó rồi bấm lại.")))
          ((and cho
                (progn (setq *ts-bom-p* cho n (length (ts-bom-cac-bang sh)))
                       (ts-bom-lenh "AM_BOM_DRAW" #'(lambda () (or *ts-bom-r* (> (length (ts-bom-cac-bang sh)) n)))
                                    '(:bom_layout "TKC PART LIST" :draw_bom *ts-bom-p*) '(:update_buttons :bom_layout "TKC PART LIST" :draw_bom *ts-bom-p*))))
           (ts-bom-luu sh)
           (ts-bom-ghi "ve tai" (ts-k2-so cho) "bang" (mapcar #'(lambda (k) (format nil "~A" (sd-am-inq-name k))) (ts-goi "SD-AM-INQ-ALL-SKETCHES" sh)))
           (unless *ts-bom-im*
             (let ((g 0) (q 0) (la 0) (tran (> (* 4 *ts-bom-n*) (- (gpnt2d_y (second (ts-k2-goc sh))) (gpnt2d_y cho) 43))))
               (dolist (m *ts-bom-ds*) (case (aref m 3) (:mua (setq q (+ q 1))) (:la (setq la (+ la 1))) (t (setq g (+ g 1)))))
               (ts-bao (format nil "~A ~D ~A~A~A~A" (ts-vn "Đã lập BOM") *ts-bom-n* (ts-vn "dòng")
                               (if *ts-bom-la-tong* (format nil ": ~D ~A, ~D ~A." g (ts-vn "gia công") q (ts-vn "mua ngoài")) (ts-vn ", số vị trí theo BOM tổng."))
                               (if (> la 0) (format nil "~%~D ~A" la (ts-vn "chi tiết chưa phân loại gia công hay mua ngoài.")) "")
                               (cond (tran (format nil "~%~A" (ts-vn "Bảng dài quá khung, hãy dùng Đặt bảng chỗ khác hoặc khung lớn hơn.")))
                                     (w (format nil "~%~A" (ts-vn "Hình trên tờ này đã mất liên kết 3D nên chưa gắn được số vị trí.")))
                                     (t "")))))))
          (t (ts-bom-ghi "de nguoi dung dat bang") (ts-bom-luu sh) (ts-goi "SD-PUT-BUFFER" "am_bom_draw :draw_bom")))
    (ts-bom-an)))

;; ---- nho lai bang da ve, de sau nay so voi 3D
(defvar *ts-bom-hang* nil)       ; cac dong vua nap: (so-vi-tri khoa ten sl ma vl chung ghi-chu)
(defun ts-bom-hang (m vt)
  (setq *ts-bom-muc* m)
  (let* ((o (aref m 2)) (l (list vt (aref m 0) (if (eq (aref m 3) :mua) (ts-bom-chuoi (aref m 7) 30) (ts-bom-c-ten o))
                                 (ts-bom-c-sl o) (ts-bom-c-so o) (ts-bom-c-vl o) (ts-bom-c-chung o) (ts-bom-c-note o))))
    (setq *ts-bom-muc* nil)
    l))
(defun ts-bom-luu-doc ()         ; cac dong trong bom_luu.txt
  (let ((r nil) (l nil))
    (when (probe-file "@DIR@/bom_luu.txt")
      (with-open-file (s "@DIR@/bom_luu.txt" :direction :input :external-format :utf-8)
        (loop (setq l (read-line s nil nil)) (when (null l) (return)) (push (ts-kt-split l) r))))
    (nreverse r)))
(defun ts-bom-luu (sh)
  (let* ((bv (ts-kt-bv)) (so (format nil "~A" (sd-am-inq-name sh))) (tab (string (code-char 9)))
         (cu (remove-if #'(lambda (x) (and (equal (first x) bv) (equal (second x) so))) (ts-bom-luu-doc))))
    (with-open-file (s "@DIR@/bom_luu.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
      (dolist (x (append cu (mapcar #'(lambda (h) (append (list bv so) h)) *ts-bom-hang*)))
        (let ((d nil)) (dolist (c x) (when d (princ tab s)) (format s "~A" c) (setq d t)))
        (terpri s)))))

;; ---- so lieu cho cua so Kiem tra BOM: bang da ve, 3D luc nay, khung ten cac to. Khong doi gi trong ban ve
(defun ts-bom-kiem (s)
  (let* ((tab (code-char 9)) (nay (sd-am-inq-curr-sheet)) (sh (or (ts-dk-to2 "1") nay)) (o (if sh (first (ts-bom-to-cum sh)) nil))
         (r nil) (bv (ts-kt-bv)) (ds nil) (n 0) (nuot 0) (so nil) (*ts-kt-nho* (ts-kt-bang)))
    (when (null o) (setq sh nay o (if nay (first (ts-bom-to-cum nay)) nil)))
    (when o
      (setq r (ts-bom-goc-cua o) so (format nil "~A" (sd-am-inq-name sh)))
      (ts-kt-read)
      (ts-bom-chuan r sh)
      (setq *ts-bom-la-tong* t ds (sort (ts-bom-gom r) #'ts-bom-truoc-p) nuot *ts-bom-nuot*)
      (format s "BK~A~A~A~A~A~A~A~D~A~D~A~D~%" tab so tab (sd-inq-obj-basename r) tab (if (ts-bom-cac-bang sh) 1 0) tab (ts-bom-dem-ct r) tab nuot tab *ts-bom-le*)
      (dolist (m ds)
        (setq n (+ n 1))
        (format s "BM~{~A~A~}~A~A~A~A~%" (mapcan #'(lambda (c) (list tab c)) (ts-bom-hang m n)) tab (aref m 3) tab (or (ts-goi "SD-INQ-OBJ-PATHNAME" (aref m 2)) "")))
      (dolist (x (ts-bom-luu-doc))
        (when (and (equal (first x) bv) (equal (second x) so)) (format s "BL~{~A~A~}~%" (mapcan #'(lambda (c) (list tab c)) (cddr x)))))
      (dolist (x (sd-am-inq-all-sheets))
        (let ((w (ts-kt-owner x)))
          (format s "BS~{~A~A~}~%" (mapcan #'(lambda (c) (list tab (or c "")))
                                           (list (sd-am-inq-name x) (if w (sd-inq-obj-contents-sysid w) "") (ts-kt-gia x 1) (ts-kt-gia x 4) (ts-kt-gia x 6) (ts-kt-gia x 3)))))))))

(defun ts-bom-lam (viec)
  (let ((e nil))
    (if (not (ts-2d-co)) (ts-bao (ts-vn "Hãy mở bản vẽ trong Annotation trước."))
      (progn
        (setq e (ts-bom-nap (if (member viec '(:lap :dat)) t nil) (if (eq viec :lap) t nil)))
        (cond (e (ts-bom-ghi viec e) (unless *ts-bom-im* (ts-bao e)))
              ((eq viec :lap) (ts-bom-ve nil))
              ((eq viec :dat) (ts-bom-ve t))
              ((and (eq viec :gan) (null (second (ts-bom-to-cum (sd-am-inq-curr-sheet)))))
               (ts-bao (ts-vn "Hình trên tờ này đã mất liên kết 3D nên Creo không gắn được số vị trí. BOM vẫn lập được.")))
              (t (when (eq viec :gan) (ts-kt-docu "DOCU-SET-CURRENT-BOM-FLAG-LAYOUT" "TKC SO"))
                 (ts-goi "SD-PUT-BUFFER" (if (eq viec :gan) "am_pos_create" "am_pos_move"))))))))

(defun ts-bom-lam-moi ()         ; sau khi Cap nhat tu 3D: lam moi bang BOM tren moi to dang co bang
  (let ((*ts-bom-im* t))
    (dolist (so (mapcar #'(lambda (k) (format nil "~A" (sd-am-inq-name k))) (remove-if-not #'ts-bom-cac-bang (sd-am-inq-all-sheets))))
      (let ((sh (ts-dk-to2 so)))
        (when sh
          (sd-call-cmds (am_current_sheet (sd-am-inq-name sh)) :failure nil)
          (when (equal so (format nil "~A" (sd-am-inq-name (sd-am-inq-curr-sheet)))) (ts-bom-lam :lap)))))))

(sd-defdialog 'ts_bom_lap :dialog-title (ts-vn "TKC Lập BOM") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để lập BOM"))) :ok-action '(ts-bom-lam :lap))
(sd-defdialog 'ts_bom_dat :dialog-title (ts-vn "TKC Đặt lại bảng BOM") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK rồi chọn chỗ đặt"))) :ok-action '(ts-bom-lam :dat))
(sd-defdialog 'ts_bom_gan :dialog-title (ts-vn "TKC Gắn số") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để gắn số"))) :ok-action '(ts-bom-lam :gan))
(sd-defdialog 'ts_bom_doi :dialog-title (ts-vn "TKC Dời số") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để dời số"))) :ok-action '(ts-bom-lam :doi))
(push :bom2 *ts-them*)
