;; ts_so.lsp - TKC gan so vi tri BOM: tu dong, mui ten nam ngang, moi dong chi mot so. Nap sau ts_dien.lsp
(in-package :ts-tools)
(use-package :oli)

(defvar *ts-sv-cach* 8.5)        ; khoang cach nho nhat giua hai so, mm tren giay
(defvar *ts-sv-xa* 12.0)         ; so dat ngoai hinh chieu bao xa
(defvar *ts-sv-r* 3.2)           ; ban kinh vong tron
(defvar *ts-sv-n* nil)           ; ((so ma)...) theo thu tu BOM
(defvar *ts-sv-f* nil)           ; ((pid ma x1 y1 x2 y2)...) so da gan
(defvar *ts-sv-b* nil)           ; cac hop khong duoc de len: bang BOM
(defvar *ts-sv-v* nil)           ; ((view x1 y1 x2 y2)...)
(defvar *ts-sv-p* nil)           ; ((pid view ma)...)
(defvar *ts-sv-l* nil)           ; bang pid -> ((x1 y1 x2 y2)...)
(defvar *ts-sv-k* nil)           ; khung to (x1 y1 x2 y2) hoac nil

(defun ts-sv-tach (s c)          ; tach chuoi theo ky tu c
  (let ((r nil) (d 0) (p nil))
    (loop (setq p (position c s :start d)) (push (subseq s d p) r) (when (null p) (return)) (setq d (+ p 1)))
    (nreverse r)))
(defun ts-sv-so (s)              ; "-12.5e-3" -> so. Khong dung read de khoi phu thuoc kieu so cua Creo
  (let* ((s (string-trim " " s)) (e (position-if #'(lambda (c) (member c '(#\e #\E #\d #\D))) s)) (a (subseq s 0 e)) (m (if e (parse-integer (string-left-trim "+" (subseq s (+ e 1))) :junk-allowed t) 0))
         (am (and (> (length a) 0) (char= (char a 0) #\-))) (a (string-left-trim "+-" a)) (p (position #\. a)) (q (if p (subseq a (+ p 1)) ""))
         (n (+ (or (parse-integer (subseq a 0 p) :junk-allowed t) 0) (if (equal q "") 0 (/ (float (or (parse-integer q :junk-allowed t) 0) 1.0d0) (expt 10.0d0 (length q)))))))
    (* (if am -1 1) n (expt 10.0d0 (or m 0)))))
(defun ts-sv-diem (s) (mapcar #'ts-sv-so (subseq (ts-sv-tach (string-trim "() " s) #\,) 0 2)))
(defun ts-sv-hop (a b) (append (ts-sv-diem a) (ts-sv-diem b)))
(defun ts-sv-doc (file)          ; t neu doc du
  (setq *ts-sv-n* nil *ts-sv-f* nil *ts-sv-b* nil *ts-sv-v* nil *ts-sv-p* nil *ts-sv-l* (make-hash-table :test #'equal))
  (let ((het nil) (l nil) (a nil))
    (when (probe-file file)
      (with-open-file (s file :direction :input)
        (loop
          (setq l (read-line s nil nil))
          (when (null l) (return))
          (setq a (ts-sv-tach (string-right-trim (list (code-char 13)) l) #\|))
          (let ((k (string-trim (list (code-char 65279) (code-char 239) (code-char 187) (code-char 191)) (first a))))
            (cond ((equal k "N") (push (list (second a) (third a)) *ts-sv-n*))
                  ((equal k "F") (push (list* (second a) (third a) (ts-sv-hop (fourth a) (fifth a))) *ts-sv-f*))
                  ((equal k "B") (push (ts-sv-hop (second a) (third a)) *ts-sv-b*))
                  ((equal k "V") (push (cons (second a) (ts-sv-hop (third a) (fourth a))) *ts-sv-v*))
                  ((equal k "P") (push (list (second a) (third a) (fourth a)) *ts-sv-p*))
                  ((equal k "L") (push (ts-sv-hop (third a) (fourth a)) (gethash (second a) *ts-sv-l*)))
                  ((equal k "HET") (setq het t)))))))
    (setq *ts-sv-n* (nreverse *ts-sv-n*))
    ;; khung hinh chieu tinh lai theo net ve, vi hop cua view co the gom ca so va kich thuoc
    (setq *ts-sv-v* (mapcar #'(lambda (v) (or (ts-sv-bao (first v)) v)) *ts-sv-v*))
    het))
(defun ts-sv-bao (view)
  (let ((x1 nil) (y1 0) (x2 0) (y2 0))
    (dolist (p *ts-sv-p*)
      (when (equal (second p) view)
        (dolist (l (gethash (first p) *ts-sv-l*))
          (let ((a (min (first l) (third l))) (b (min (second l) (fourth l))) (c (max (first l) (third l))) (d (max (second l) (fourth l))))
            (if x1 (setq x1 (min x1 a) y1 (min y1 b) x2 (max x2 c) y2 (max y2 d)) (setq x1 a y1 b x2 c y2 d))))))
    (if x1 (list view x1 y1 x2 y2) nil)))
(defun ts-sv-co-so-p (ma) (find ma *ts-sv-f* :key #'second :test #'equal))

;; ---- tim cho cho tung so
(defun ts-sv-cham-p (x1 y1 x2 y2 h) (and (< x1 (third h)) (> x2 (first h)) (< y1 (fourth h)) (> y2 (second h))))
(defun ts-sv-trong-p (x y tx view dat)  ; tam so (x y), mui ten toi (tx y): co vuong gi khong
  (let ((r (+ *ts-sv-r* 0.8)) (a (min x tx)) (b (max x tx)))
    (and (or (null *ts-sv-k*) (and (> (- x r) (first *ts-sv-k*)) (> (- y r) (second *ts-sv-k*)) (< (+ x r) (third *ts-sv-k*)) (< (+ y r) (fourth *ts-sv-k*))))
         (notany #'(lambda (h) (or (ts-sv-cham-p (- x r) (- y r) (+ x r) (+ y r) h) (ts-sv-cham-p a (- y 0.3) b (+ y 0.3) h))) *ts-sv-b*)
         (notany #'(lambda (f) (or (ts-sv-cham-p (- x r) (- y r) (+ x r) (+ y r) (cddr f)) (ts-sv-cham-p a (- y 0.5) b (+ y 0.5) (cddr f)))) *ts-sv-f*)
         (notany #'(lambda (v) (and (not (equal (first v) view)) (or (ts-sv-cham-p (- x r) (- y r) (+ x r) (+ y r) (rest v)) (ts-sv-cham-p a (- y 0.3) b (+ y 0.3) (rest v))))) *ts-sv-v*)
         ;; khong gan so khac, va mui ten khong di xuyen vong tron khac
         (notany #'(lambda (d) (let ((dx (first d)) (dy (second d)) (dt (third d)))
                                 (or (and (< (abs (- x dx)) *ts-sv-cach*) (< (abs (- y dy)) *ts-sv-cach*))
                                     (and (< (abs (- y dy)) (+ *ts-sv-r* 0.5)) (or (and (< a dx) (> b dx)) (and (< (min dx dt) x) (> (max dx dt) x)))))))
                 dat))))
;; moi net dung cua chi tiet cho mot doan y ma mui ten nam ngang cham dung net do. Net khac: dung hai dau net
;; chi tiet chi lo ra mot chut o hinh nay (nhin qua lo): tranh, neu hinh khac thay ro hon
(defun ts-sv-nho-p (pid)
  (let ((x1 nil) (y1 0) (x2 0) (y2 0))
    (dolist (l (gethash pid *ts-sv-l*))
      (unless x1 (setq x1 (first l) x2 x1 y1 (second l) y2 y1))
      (setq x1 (min x1 (first l) (third l)) x2 (max x2 (first l) (third l)) y1 (min y1 (second l) (fourth l)) y2 (max y2 (second l) (fourth l))))
    (and x1 (< (max (- x2 x1) (- y2 y1)) 2.5))))
(defun ts-sv-doan (ma)           ; ((pid view phia x y1 y2 phat)...). Moi 1 mm chieu cao chi giu net re nhat, de cum hang nghin net van nhanh
  (let ((r nil))
    (dolist (p *ts-sv-p*)
      (when (equal (third p) ma)
        (let ((h (make-hash-table)) (nho (if (ts-sv-nho-p (first p)) 60 0)) (vt (ts-sv-cot (second p) :trai 0)) (vp (ts-sv-cot (second p) :phai 0)))
          (flet ((them (x y1 y2 f)
                   (let* ((f (+ f nho)) (k (+ (* 4 (round (/ (+ y1 y2) 2))) (if (> (- y2 y1) 3) 2 0))) (a (gethash k h)) (b (gethash (+ k 1) h)))
                     (when (or (null a) (< (+ (abs (- vt x)) f) (car a))) (setf (gethash k h) (list (+ (abs (- vt x)) f) x y1 y2 f)))
                     (when (or (null b) (< (+ (abs (- vp x)) f) (car b))) (setf (gethash (+ k 1) h) (list (+ (abs (- vp x)) f) x y1 y2 f))))))
            (dolist (l (gethash (first p) *ts-sv-l*))
              (let ((dx (abs (- (first l) (third l)))) (dy (abs (- (second l) (fourth l)))))
                (if (and (< dx 0.02) (> dy 0.6))
                    (them (first l) (min (second l) (fourth l)) (max (second l) (fourth l)) (if (< dy 2) 3 0))
                  (progn (them (first l) (second l) (second l) 9) (them (third l) (fourth l) (fourth l) 9))))))
          (maphash #'(lambda (k z) (push (list* (first p) (second p) (if (evenp k) :trai :phai) (cdr z)) r)) h))))
    r))
(defun ts-sv-cot (view phia lan) ; hoanh do cot dat so
  (let ((v (find view *ts-sv-v* :key #'first :test #'equal)) (d (+ *ts-sv-xa* (* lan (+ *ts-sv-cach* 1.0)))))
    (if (eq phia :phai) (+ (fourth v) d) (- (second v) d))))
(defun ts-sv-gia (z x)           ; gia: do dai mui ten nam trong hinh + phat
  (+ (abs (- x (fourth z))) (seventh z)))
(defun ts-sv-tim (ds dat gioi)   ; (gia x y tx pid) tot nhat. Cot thu hai, thu ba xa hon nen dat hon
  (let ((tot nil))
    (dolist (lan '(0 1 2))
      (dolist (z ds)
        (let* ((x (ts-sv-cot (second z) (third z) lan)) (g (ts-sv-gia z x)))
          (when (and (or (null tot) (< g (first tot))) (or (null gioi) (< g gioi)))
            (let* ((y1 (fifth z)) (y2 (sixth z)) (m (/ (+ y1 y2) 2)) (n (floor (max 0 (- (/ (- y2 y1) 2) 0.3)) 1)) (xong nil))
              (do ((i 0 (+ i 1))) ((or xong (> i n)))
                (dolist (y (if (= i 0) (list m) (list (+ m i) (- m i))))
                  (when (and (not xong) (ts-sv-trong-p x y (fourth z) (second z) dat))
                    (setq xong t tot (list g x y (fourth z) (first z)))))))))))
    tot))
(defun ts-sv-tinh ()             ; ((ma x y tx pid)...) va danh sach so khong dat duoc
  (let ((viec nil) (dat nil) (kq nil) (sot nil))
    (dolist (n *ts-sv-n*)
      (unless (ts-sv-co-so-p (second n))
        (let ((ds (ts-sv-doan (second n))))
          ;; chi giu cac doan re nhat cua tung hinh, tung phia cho nhanh
          (setq ds (sort ds #'(lambda (a b) (< (ts-sv-gia a (ts-sv-cot (second a) (third a) 0)) (ts-sv-gia b (ts-sv-cot (second b) (third b) 0))))))
          (when (> (length ds) 160) (setq ds (subseq ds 0 160)))
          (push (list (second n) (first n) ds) viec))))
    ;; con it cho thi dat truoc, roi thu them: so nao mui ten dai thi cho chon truoc. Giu cach tong ngan nhat
    (setq viec (sort viec #'(lambda (a b) (< (ts-sv-rong (third a)) (ts-sv-rong (third b))))))
    (let ((tot nil) (gia 0) (ket nil))
      (dotimes (k 6)
        (setq dat nil kq nil sot nil gia 0 ket nil)
        (dolist (v viec)
          (let ((c (ts-sv-tim (third v) dat nil)))
            (if c (progn (push (list (second c) (third c) (fourth c)) dat) (push (cons (first v) (rest c)) kq)
                         (push (list (- (first c) (ts-sv-re v)) v) ket) (setq gia (+ gia (first c))))
              (progn (push (second v) sot) (push (list 1000 v) ket) (setq gia (+ gia 1000))))))
        (when (or (null tot) (< gia (- (first tot) 0.01))) (setq tot (list gia (reverse kq) (reverse sot))))
        ;; dua so thiet nhat len truoc
        (let ((x (first (sort (copy-list ket) #'(lambda (a b) (> (first a) (first b)))))))
          (if (or (null x) (< (first x) 0.5)) (return)
            (setq viec (cons (second x) (remove (second x) viec :test #'eq))))))
      (list (second tot) (third tot)))))
(defun ts-sv-re (v)              ; gia re nhat neu khong ai tranh cho
  (let ((z (first (third v)))) (if z (ts-sv-gia z (ts-sv-cot (second z) (third z) 0)) 0)))
(defun ts-sv-rong (ds) (let ((n 0)) (dolist (z ds) (setq n (+ n 1 (- (sixth z) (fifth z))))) n))

;; ---- noi voi Creo
(defun ts-sv-nap-macro () (ts-bom-gui "INPUT '@DIR@/ts_so.m'"))
(defun ts-sv-q (s) (concatenate 'string "\"" s "\""))
(defun ts-sv-tin ()              ; doc hinh, so da gan. nil neu duoc, chuoi neu loi
  (when (probe-file "@DIR@/so_hinh.txt") (delete-file "@DIR@/so_hinh.txt"))
  (ts-sv-nap-macro)
  (ts-bom-gui "Tkc_so_tin" (ts-sv-q "@DIR@/so_hinh.txt"))
  (let ((c (ts-k2-goc (sd-am-inq-curr-sheet))) (ok (ts-sv-doc "@DIR@/so_hinh.txt")))
    (setq *ts-sv-k* (if c (list (gpnt2d_x (first c)) (gpnt2d_y (first c)) (gpnt2d_x (second c)) (gpnt2d_y (second c))) nil))
    (ts-bom-ghi "so: hinh" (length *ts-sv-v*) "chi tiet" (length *ts-sv-p*) "da gan" (length *ts-sv-f*) "khung" *ts-sv-k* (if ok "" "HONG") (or (ts-k2-loi) ""))
    (cond ((not ok) (ts-vn "Creo không đọc được hình trên tờ này. Hãy bấm Tôi gặp lỗi."))
          ((null *ts-sv-p*) (ts-vn "Trên tờ này không có hình chiếu nào của các chi tiết trong BOM."))
          (t nil))))
(defun ts-sv-dat (ma x y tx pid) ; tao mot so. t neu duoc
  (let ((f nil))
    (ts-kt-docu "DOCU-SET-CURRENT-BOM-FLAG-LAYOUT" "TKC SO")
    (setq f (ts-bom-hoi (format nil "Docu_make_curr_bom_flag_fnc ~A" (ts-sv-q pid))))
    (if (not (and (stringp f) (> (length f) 1))) (progn (ts-bom-ghi "so: khong tao duoc" ma f (or (ts-k2-loi) "")) nil)
      (progn
        (ts-bom-gui "Docu_add_bom_entry_info" (ts-sv-q ma) (ts-sv-q f))
        (ts-bom-gui "Tkc_so_dat" (ts-sv-q f) (ts-sv-q pid) (format nil "(~,3F) (~,3F) (~,3F) (~,3F)" x y tx y))
        t))))
(defun ts-sv-chuoi (l) (let ((r "") (d nil)) (dolist (x l) (setq r (if d (concatenate 'string r ", " x) x) d t)) r))
(defun ts-sv-san ()              ; BOM da nap, to dung. nil neu duoc
  (cond ((not (ts-2d-co)) (ts-vn "Hãy mở bản vẽ trong Annotation trước."))
        ((ts-bom-nap nil))
        ((null (second (ts-bom-to-cum (sd-am-inq-curr-sheet)))) (ts-vn "Hình trên tờ này đã mất liên kết 3D nên không gắn được số vị trí."))
        (t (ts-sv-tin))))
(defun ts-sv-tu-dong (cach)      ; cach "GIU": chi them so con thieu, "LAI": xoa het roi danh lai
  (let ((e (ts-sv-san)) (r nil) (n 0))
    (when (and (null e) (equal cach "LAI"))
      (dolist (f *ts-sv-f*) (ts-bom-gui "Tkc_so_xoa" (ts-sv-q (first f))))
      (setq *ts-sv-f* nil))
    (if e (ts-bao e)
      (progn
        (setq r (ts-sv-tinh))
        (dolist (x (first r)) (when (apply #'ts-sv-dat x) (setq n (+ n 1))))
        (ts-bom-gui "REDRAW")
        (ts-bom-ghi "so: tu dong" cach "dat" n "/" (length (first r)) "sot" (second r) (or (ts-k2-loi) ""))
        (ts-bao (cond ((and (= n 0) (null (second r))) (ts-vn "Mọi dòng trong BOM đã có số."))
                      (t (format nil "~A ~D ~A~A" (ts-vn "Đã đánh") n (ts-vn "số.")
                                 (if (second r) (format nil "~%~A ~A.~%~A" (ts-vn "Chưa đánh được số") (ts-sv-chuoi (second r)) (ts-vn "Chi tiết bị che khuất trên các hình của tờ này, hoặc không còn chỗ trống. Hãy thêm hình chiếu hoặc hình cắt thấy được nó, rồi bấm lại.")) "")))))))))

;; ---- gan tay: bam chi tiet, bam cho dat. So luon nam ngang voi dau mui ten
(defvar *ts-sv-chon* nil)        ; (ma x y pid) diem dang chon
(defun ts-sv-toa (p c)           ; diem nguoi dung bam: kieu GPNTDOCU, ham doc nam o goi FRAME2 (tim tren Creo that)
  (if (gpnt2d-p p) (if (equal c "X") (gpnt2d_x p) (gpnt2d_y p))
    (funcall (find-symbol (concatenate 'string "GPNTDOCU_" c) "FRAME2") p)))
(defun ts-sv-kc (x y l)          ; (khoang-cach px py) tu diem den net
  (let* ((x1 (first l)) (y1 (second l)) (dx (- (third l) x1)) (dy (- (fourth l) y1)) (d (+ (* dx dx) (* dy dy)))
         (u (if (= d 0) 0 (max 0 (min 1 (/ (+ (* (- x x1) dx) (* (- y y1) dy)) d))))) (px (+ x1 (* u dx))) (py (+ y1 (* u dy))))
    (list (sqrt (+ (* (- x px) (- x px)) (* (- y py) (- y py)))) px py)))
(defun ts-sv-gan-nhat (x y)      ; (kc px py pid ma)
  (let ((tot nil))
    (dolist (p *ts-sv-p*)
      (dolist (l (gethash (first p) *ts-sv-l*))
        (let ((k (ts-sv-kc x y l)))
          ;; hai chi tiet chung net: uu tien cai chua co so
          (when (or (null tot) (< (first k) (- (first tot) 0.05)) (and (< (abs (- (first k) (first tot))) 0.05) (ts-sv-co-so-p (fifth tot)) (not (ts-sv-co-so-p (third p)))))
            (setq tot (append k (list (first p) (third p))))))))
    tot))
(defun ts-sv-bam (x y)           ; bam lan 1. Tra ve chuoi hien tren hop thoai
  (let* ((g (ts-sv-gan-nhat x y)) (so (if g (first (find (fifth g) *ts-sv-n* :key #'second :test #'equal)) nil)))
    (setq *ts-sv-chon* nil)
    (cond ((or (null g) (> (first g) 3)) (ts-vn "Chưa trúng nét"))
          ((ts-sv-co-so-p (fifth g)) (format nil "~A ~A ~A" (ts-vn "Số") so (ts-vn "đã có rồi")))
          (t (setq *ts-sv-chon* (list (fifth g) (second g) (third g) (fourth g))) (format nil "~A ~A: ~A" (ts-vn "Số") so (ts-vn "bấm chỗ đặt"))))))
(defun ts-sv-thu (x)             ; bam lan 2: chi lay hoanh do, tung do theo dau mui ten
  (let* ((c *ts-sv-chon*) (tx (second c)) (r (+ *ts-sv-r* 2)) (x (if (< (abs (- x tx)) r) (if (< x tx) (- tx r) (+ tx r)) x)))
    (setq *ts-sv-chon* nil)
    (if (ts-sv-dat (first c) x (third c) tx (fourth c))
        (progn (push (list "" (first c) (- x *ts-sv-r*) (- (third c) *ts-sv-r*) (+ x *ts-sv-r*) (+ (third c) *ts-sv-r*)) *ts-sv-f*) (ts-bom-gui "REDRAW") (ts-sv-con))
      (ts-vn "Không tạo được"))))
(defun ts-sv-con ()
  (let ((l (mapcar #'first (remove-if #'(lambda (n) (ts-sv-co-so-p (second n))) *ts-sv-n*))))
    (if l (format nil "~A ~A" (ts-vn "Thiếu") (ts-sv-chuoi l)) (ts-vn "Đủ số"))))

(sd-defdialog 'ts_so_tu_dong :dialog-title (ts-vn "TKC Đánh số tự động") :toolbox-button nil
  :variables `((CACH :range (("GIU" :label ,(ts-vn "Giữ, chỉ thêm số còn thiếu")) ("LAI" :label ,(ts-vn "Xoá hết, đánh lại từ đầu")))
                     :initial-value "GIU" :title ,(ts-vn "Số đã có")))
  :ok-action '(ts-sv-tu-dong cach))
(sd-defdialog 'ts_so_gan :dialog-title (ts-vn "TKC Gắn số") :toolbox-button nil
  :variables `((DIEM :value-type :docupntcnp :title ,(ts-vn "Chi tiết") :prompt-text ,(ts-vn "Bấm vào nét của chi tiết chưa có số")
                     :after-input (setq nhac (ts-sv-bam (ts-sv-toa diem "X") (ts-sv-toa diem "Y")))
                     :next-variable (if *ts-sv-chon* 'cho 'diem))
               (CHO :value-type :docupntcnp :title ,(ts-vn "Chỗ đặt") :prompt-text ,(ts-vn "Bấm chỗ đặt số, bên trái hoặc bên phải chi tiết. Số tự nằm ngang với mũi tên")
                    :after-input (when *ts-sv-chon* (setq nhac (ts-sv-thu (ts-sv-toa cho "X"))))
                    :next-variable 'diem)
               (NHAC :value-type :display-only :initial-value "" :title ,(ts-vn "Tình trạng")))
  :after-initialization '(let ((e (ts-sv-san))) (setq *ts-sv-chon* nil) (setq nhac (or e (ts-sv-con))))
  :prompt-variable 'diem
  :ok-action '(ts-bom-gui "REDRAW"))
;; Creo dang mo tu ban cu: nut Gan so con goi lenh cu, chuyen sang lenh moi
(sd-defdialog 'ts_bom_gan :dialog-title (ts-vn "TKC Gắn số") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để gắn số"))) :ok-action '(ts-goi "SD-PUT-BUFFER" "ts_so_gan"))
