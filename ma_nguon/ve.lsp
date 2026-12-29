;; ts_ve.lsp - tao ban ve chi tiet ngay tu ban tong: to moi, hinh chieu, khung ten, kich thuoc co ban. Nap tu ts_tab.lsp, sau ts_so.lsp.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors, loop for.
;; Moi lenh cua Creo o day chi chay duoc trong ok-action cua hop thoai.
(in-package :ts-tools)
(use-package :oli)

(defvar *ts-ve-c* nil)           ; vong tron: (x y r)
(defvar *ts-ve-a* nil)           ; cung: (x y r x1 y1 x2 y2)
(defvar *ts-ve-l* nil)           ; net thang: (x1 y1 x2 y2)
(defvar *ts-ve-chon* nil)        ; (ma so) chi tiet da bam
(defvar *ts-ve-dong* nil)        ; cac net da co tren giay ma chu nen tranh: (x1 y1 x2 y2)
(defvar *ts-ve-chu* nil)         ; cac o chu da dat: (x1 y1 x2 y2), khong duoc de len
(defvar *ts-ve-cam* nil)         ; cac vung khac tren to: hinh khac, khung ten, bang dung sai
(defvar *ts-ve-iso-h* nil)
(defvar *ts-ve-giay* nil)
(defvar *ts-ve-dem* 0)           ; so kich thuoc da ghi
(defvar *ts-ve-hong* 0)          ; so kich thuoc Creo khong nhan
(defvar *ts-ve-bo* 0)            ; so co lo khong con cho ghi
(defvar *ts-ve-lech* 0)          ; so kich thuoc ghi ra khac gia tri tinh duoc

(defun ts-ve-loi () (ts-goi "SD-AM-ERRORS" :clear))
(defun ts-ve-p (x y) (funcall (find-symbol "MAKE-GPNTDOCU" "FRAME2") :x x :y y)) ; diem bam tren giay
(defun ts-ve-d2 (x y) (make-gpnt2d :x x :y y))

;; ---- huong nhin
(defun ts-ve-huong-g (o v)       ; vec to rieng cua chi tiet -> toan may
  (let ((a (sd-vec-xform v :source-space o :dest-space :global)) (b (sd-vec-xform (make-gpnt3d :x 0 :y 0 :z 0) :source-space o :dest-space :global)))
    (sd-vec-normalize (sd-vec-subtract a b))))
(defun ts-ve-chon-loai (o loai) (let ((l (sd-call-cmds (get_selection :focus_type loai :select :in_part o) :failure nil))) (if (listp l) l (list l))))
(defun ts-ve-cong (l n s)        ; cong dien tich vao nhom huong n (hai chieu nguoc nhau la mot nhom)
  (let ((c (find-if #'(lambda (x) (> (abs (sd-vec-scalar-product (first x) n)) 0.9998)) l)))
    (if c (progn (setf (second c) (+ (second c) s)) l) (cons (list n s) l))))
(defun ts-ve-dai (pts n) (let ((a nil) (b 0)) (dolist (p pts) (let ((t1 (sd-vec-scalar-product p n))) (if a (setq a (min a t1) b (max b t1)) (setq a t1 b t1)))) (if a (- b a) 0)))
(defun ts-ve-vuong (n)           ; mot huong bat ky vuong goc voi n
  (let* ((x (abs (gpnt3d_x n))) (v (if (< x 0.8) (make-gpnt3d :x 1 :y 0 :z 0) (make-gpnt3d :x 0 :y 1 :z 0))))
    (sd-vec-normalize (sd-vec-cross-product n v))))
(defun ts-ve-hop8 (o)            ; 8 goc hop bao, dung cho cum
  (let* ((b (sd-inq-obj-box o)) (a (first b)) (c (second b)) (l nil))
    (dolist (x (list (gpnt3d_x a) (gpnt3d_x c))) (dolist (y (list (gpnt3d_y a) (gpnt3d_y c))) (dolist (z (list (gpnt3d_z a) (gpnt3d_z c))) (push (make-gpnt3d :x x :y y :z z) l))))
    l))
(defvar *ts-ve-non* nil)         ; mat con cua chi tiet vua xet: ((giua duong-cheo)...)
(defun ts-ve-mui-p (c n)         ; duoi lo c = (r duoi tren tam) co con mui khoan
  (find-if #'(lambda (m) (let ((k (sd-vec-scalar-product (first m) n))) (and (< (sd-vec-length (sd-vec-subtract (fourth c) (sd-vec-subtract (first m) (sd-vec-scale n k)))) 0.05) (< (- (second c) (* 1.2 (first c))) k (+ (second c) 0.02)) (< (second m) (+ 0.8 (* 2.93 (first c))))))) *ts-ve-non*))
;; do sau lo theo huong nhin n: ((ban-kinh chu)...). Chi ghi khi chac chan la lo: lo thong suot, hoac lo bac (phan to o mat truoc)
(defun ts-ve-sau (tru n pts dem mat) ; mat: ((phap-tuyen goc)...) cac mat phang
  (let ((b0 nil) (b1 0) (l nil) (r nil))
    (dolist (p pts) (let ((k (sd-vec-scalar-product p n))) (if b0 (setq b0 (min b0 k) b1 (max b1 k)) (setq b0 k b1 k))))
    (flet ((o-mat (k dau) (or (< (abs (- k (if (> dau 0) b1 b0))) 0.05) (find-if #'(lambda (m) (and (> (* dau (sd-vec-scalar-product (first m) n)) 0.9999) (< (abs (- k (sd-vec-scalar-product (second m) n))) 0.05))) mat))))
    (dolist (a tru)
      (when (and (fourth a) (> (abs (sd-vec-scalar-product (sd-cylinder-axis-dir (first a)) n)) 0.9999))
        (let ((x (sd-vec-scalar-product (fourth a) n)) (y (sd-vec-scalar-product (fifth a) n)) (q (second a)))
          (push (list (third a) (+ (min x y) dem) (- (max x y) dem) (sd-vec-subtract q (sd-vec-scale n (sd-vec-scalar-product q n)))) l))))
    (dolist (c l)
      (let* ((tren (o-mat (third c) 1)) (day (o-mat (second c) -1))
             (to-hon (find-if #'(lambda (d) (and (> (first d) (+ (first c) 0.2)) (>= (third d) (- (third c) 0.01)) (o-mat (third d) 1) (< (sd-vec-length (sd-vec-subtract (fourth c) (fourth d))) 0.01))) l))
             (nho-hon (find-if #'(lambda (d) (and (< (first d) (- (first c) 0.2)) (< (sd-vec-length (sd-vec-subtract (fourth c) (fourth d))) 0.01))) l))
             (chu (cond ((and tren day) (ts-vn " Thông")) ((and to-hon day) (ts-vn " Thông")) ((and tren (not day) (or nho-hon (ts-ve-mui-p c n) (find-if #'(lambda (m) (and (third m) (> (sd-vec-scalar-product (first m) n) 0.9999) (< (abs (- (sd-vec-scalar-product (second m) n) (second c))) 0.05) (< (third m) (+ 0.1 (* 4 dem) (* 2.9 (first c))))
                                                                                                 (< (sd-vec-length (sd-vec-subtract (fourth c) (sd-vec-subtract (fourth m) (sd-vec-scale n (sd-vec-scalar-product (fourth m) n))))) 0.05))) mat))) (format nil "~A~A" (ts-vn " Sâu ") (ts-ve-tron (- (third c) (second c))))) (t "")))
             (g (find-if #'(lambda (x) (< (abs (- (first x) (first c))) 0.01)) r)))
        (cond ((null g) (push (list (first c) chu) r)) ((not (equal (second g) chu)) (setf (second g) ""))))))
    r))
(defvar *ts-ve-3d* nil)          ; (tru pts dem mat) cua chi tiet vua xet
;; tra ve (huong-ra-ngoai huong-len rong cao day (lo o canh ben, lo o tren duoi) do-sau), hai huong dau theo toan may. Mat lon nhat la mat chinh, canh dai nam ngang
(defun ts-ve-xet (o)
  (if (not (sd-inq-part-p o))
      (let* ((p (ts-ve-hop8 o)) (x (make-gpnt3d :x 1 :y 0 :z 0)) (y (make-gpnt3d :x 0 :y 1 :z 0)) (z (make-gpnt3d :x 0 :y 0 :z 1)) (a (ts-ve-dai p x)) (b (ts-ve-dai p y)))
        (if (>= a b) (list (sd-vec-scale y -1) z a (ts-ve-dai p z) b '(nil nil) nil) (list x z b (ts-ve-dai p z) a '(nil nil) nil)))
    (let ((l nil) (tru nil) (pts nil) (mat nil) (dem 9) (n nil) (u nil) (v nil) (tr 0) (phieu 0) (ket nil))
      (dolist (e (ts-ve-chon-loai o *sd-edge-3d-seltype*))
        (let ((g (sd-inq-edge-geo e))) (when g (push (sd-edge-start-pnt g) pts) (push (sd-edge-end-pnt g) pts))))
      (dolist (f (ts-ve-chon-loai o *sd-plane-seltype*))
        (let ((g (sd-inq-face-geo f)) (h (sd-inq-geo-props f)))
          (when (and g (sd-plane-p h))
            ;; hop bao cua mat rong hon mat that mot chut, do phan thua do
            (when (> (max (abs (gpnt3d_x (sd-plane-normal h))) (abs (gpnt3d_y (sd-plane-normal h))) (abs (gpnt3d_z (sd-plane-normal h)))) 0.99999) (setq dem (min dem (/ (abs (sd-vec-scalar-product (sd-vec-subtract (sd-face-ur-pnt g) (sd-face-ll-pnt g)) (sd-plane-normal h))) 2))))
            (push (list (sd-plane-normal h) (sd-plane-origin h) (sd-vec-length (sd-vec-subtract (sd-face-ur-pnt g) (sd-face-ll-pnt g))) (sd-vec-scale (sd-vec-add (sd-face-ll-pnt g) (sd-face-ur-pnt g)) 0.5)) mat)
            (setq l (ts-ve-cong l (sd-plane-normal h) (abs (* (- (sd-face-u-end g) (sd-face-u-start g)) (- (sd-face-v-end g) (sd-face-v-start g)))))))))
      (setq *ts-ve-non* nil)
      (dolist (f (ts-ve-chon-loai o *sd-cone-seltype*))
        (let ((g (sd-inq-face-geo f))) (when g (push (list (sd-vec-scale (sd-vec-add (sd-face-ll-pnt g) (sd-face-ur-pnt g)) 0.5) (sd-vec-length (sd-vec-subtract (sd-face-ur-pnt g) (sd-face-ll-pnt g)))) *ts-ve-non*))))
      (dolist (f (ts-ve-chon-loai o *sd-cylinder-seltype*))
        (let ((g (sd-inq-face-geo f)) (h (sd-inq-geo-props f)))
          (when (and g (sd-cylinder-p h))
            (let* ((r (sd-cylinder-radius h)) (a (sd-cylinder-axis-dir h)) (q (sd-vec-scale (sd-vec-add (sd-face-ll-pnt g) (sd-face-ur-pnt g)) 0.5)))
              (push (if (> (- (sd-face-u-end g) (sd-face-u-start g)) 6.28) (list h q r (sd-face-ll-pnt g) (sd-face-ur-pnt g) f) (list h q r)) tru)
              (when (> (- (sd-face-u-end g) (sd-face-u-start g)) 6.28) (let ((w (ts-ve-vuong a)))
                (dolist (k (list r (- r))) (push (sd-vec-add q (sd-vec-scale w k)) pts) (push (sd-vec-add q (sd-vec-scale (sd-vec-cross-product a w) k)) pts))))
              (let ((s (* (abs (- (sd-face-u-end g) (sd-face-u-start g))) r (abs (- (sd-face-v-end g) (sd-face-v-start g))))))
                (when (> s tr) (setq tr s ket (list a r))))))))
      ;; mat co lo dang gia hon mat tron cung co: nguoi gia cong can nhin thay lo truoc
      (setq l (mapcar #'(lambda (x) (if (find-if #'(lambda (a) (and (fourth a) (> (abs (sd-vec-scalar-product (sd-cylinder-axis-dir (first a)) (first x))) 0.9998))) tru) (list (first x) (* 2.5 (second x)) (second x)) (list (first x) (second x) (second x)))) l))
      (setq l (sort l #'(lambda (a b) (> (second a) (second b)))))
      (cond
       ;; hinh tron xoay: mat tru lon hon moi mat phang. Truc nam ngang
       ((and ket (or (null l) (> tr (third (first l)))))
        (setq v (first ket) n (find-if #'(lambda (x) (< (abs (sd-vec-scalar-product (first x) v)) 0.0175)) l) n (if n (first n) (ts-ve-vuong v)) u (sd-vec-normalize (sd-vec-cross-product v n))))
       ((and (setq ket nil) nil) nil)
       ((null l) (setq n (make-gpnt3d :x 0 :y 0 :z 1) u (make-gpnt3d :x 0 :y 1 :z 0)))
       (t
        (setq n (first (first l)))
        (setq u (find-if #'(lambda (x) (< (abs (sd-vec-scalar-product (first x) n)) 0.0175)) l) u (if u (first u) (ts-ve-vuong n)))
        ;; lo bac: nhin tu phia co lo lon
        (dolist (a tru)
          (dolist (b tru)
            (when (and (> (third a) (+ (third b) 0.3)) (> (abs (sd-vec-scalar-product (sd-cylinder-axis-dir (first a)) n)) 0.999))
              (let* ((d (sd-vec-subtract (second a) (second b))) (k (sd-vec-scalar-product d n)))
                (when (and (< (sd-vec-length (sd-vec-subtract d (sd-vec-scale n k))) 0.01) (> (abs k) 0.05)) (setq phieu (+ phieu (if (> k 0) 1 -1))))))))
        (when (< phieu 0) (setq n (sd-vec-scale n -1)))))
      (let* ((r (sd-vec-normalize (sd-vec-cross-product u n))) (w (ts-ve-dai pts r)) (h (ts-ve-dai pts u)))
        (when (> h (+ w 0.01)) (let ((k u)) (setq u (sd-vec-scale r -1) r k) (let ((k2 w)) (setq w h h k2))))
        (setq r (sd-vec-normalize (sd-vec-cross-product u n)))
        (flet ((co (v) (find-if #'(lambda (a) (and (fourth a) (> (abs (sd-vec-scalar-product (sd-cylinder-axis-dir (first a)) v)) 0.999))) tru)))
          (setq *ts-ve-3d* (list tru pts dem mat))
          (list (ts-ve-huong-g o n) (ts-ve-huong-g o u) w h (ts-ve-dai pts n) (if ket (list nil nil) (list (co r) (co u)))
                (if (and (null ket) (< dem 1)) (ts-ve-sau tru n pts dem mat) nil)
                (if (< dem 1) (ts-ve-sau tru (sd-vec-scale r -1) pts dem mat) nil) (if (< dem 1) (ts-ve-sau tru u pts dem mat) nil)))))))

;; ---- chon ti le va kho giay. Khung cong ty: A3 420x297, A4 297x210, khung ten goc duoi phai 145x37
(defvar *ts-ve-tl* nil) (setq *ts-ve-tl* '((2 "2:1") (1 "1:1") (1/2 "1:2") (1/3 "1:3") (1/4 "1:4") (1/5 "1:5") (1/6 "1:6") (1/8 "1:8") (1/10 "1:10") (1/15 "1:15") (1/20 "1:20") (1/30 "1:30") (1/50 "1:50")))
(defvar *ts-ve-lt* nil) (setq *ts-ve-lt* 20)           ; cho kich thuoc ben trai: hai hang
(defvar *ts-ve-lu* nil) (setq *ts-ve-lu* 14)           ; cho kich thuoc ben tren: mot hang
(defvar *ts-ve-ld* nil) (setq *ts-ve-ld* 26)           ; giua hinh dung va hinh bang o duoi: hai hang
(defvar *ts-ve-kh* nil) (setq *ts-ve-kh* 22)           ; khoang giua hinh dung va hinh canh ben phai
(defvar *ts-ve-lo* nil) (setq *ts-ve-lo* 20)           ; cho them khi hinh canh, hinh bang co lo phai ghi kich thuoc
(defun ts-ve-vua-p (w h d s kho co)
  (let ((rong (if (equal kho "A3") 420 297)) (cao (if (equal kho "A3") 297 210)))
    (and (<= (+ *ts-ve-lt* (* s w) *ts-ve-kh* (* s d) 6 (if (first co) *ts-ve-lo* 0)) (- rong 16)) (<= (+ *ts-ve-lu* (* s h) *ts-ve-ld* (* s d) 4 (if (second co) *ts-ve-lo* 0)) (- cao 48)))))
(defun ts-ve-tinh-kho (w h d kho co) ; ((s chu) kho). Uu tien A4 toi ti le 1:3, nho hon nua thi dung A3
  (let ((r nil) (l (remove-if #'(lambda (s) (and (> (first s) 1) (> (max w h d) 45))) *ts-ve-tl*)))
    (flet ((tim (k) (let ((x (find-if #'(lambda (s) (ts-ve-vua-p w h d (first s) k co)) l))) (if x (list x k) nil))))
      (cond ((not (equal kho "TU")) (setq r (tim kho)))
            (t (setq r (tim "A4")) (when (or (null r) (< (first (first r)) 1/3)) (setq r (or (tim "A3") r))))))
    (or r (list (first (last *ts-ve-tl*)) (if (equal kho "TU") "A3" kho)))))

;; ---- so to
(defun ts-ve-so-to (o vt loai)   ; so da dat ben 3D, khong co thi tinh tu so vi tri "6.1"
  (let* ((s (ts-tkc-doc o "TKC_SO" :SO)) (p (position #\. vt)) (a (ts-dk-so (subseq vt 0 p))) (b (if p (ts-dk-so (subseq vt (+ p 1))) 0)))
    (cond ((and (stringp s) (= (length s) 7) (> (ts-dk-so s) 1000000)) s)
          ((eq loai :mua) (format nil "~D" (+ 1900000 (* 100 a) b)))
          (t (format nil "~D" (+ 1000000 (* 10000 a) (* 100 b)))))))
(defun ts-ve-to-cua (o)          ; ten to da ve chi tiet nay
  (let ((id (sd-inq-obj-contents-sysid o)) (r nil))
    (dolist (s (sd-am-inq-all-sheets)) (let ((x (ts-kt-owner0 s))) (when (and (null r) x (equal (sd-inq-obj-contents-sysid x) id)) (setq r (sd-am-inq-name s)))))
    r))

;; ---- doc net tren to
(defun ts-ve-net ()              ; t neu doc duoc
  (setq *ts-ve-c* nil *ts-ve-a* nil *ts-ve-l* nil)
  (when (probe-file "@DIR@/ve_hinh.txt") (delete-file "@DIR@/ve_hinh.txt"))
  (ts-bom-gui "INPUT '@DIR@/ts_ve.m'")
  (ts-bom-gui "Tkc_ve_net" (ts-sv-q "@DIR@/ve_hinh.txt"))
  (ts-ve-doc "@DIR@/ve_hinh.txt"))
(defun ts-ve-doc (file)
  (let ((het nil) (l nil) (a nil) (k ""))
    (when (probe-file file)
      (with-open-file (s file :direction :input)
        (loop
          (setq l (read-line s nil nil))
          (when (null l) (return))
          (setq a (ts-sv-tach (string-right-trim (list (code-char 13)) l) #\|) k (first a) k (cond ((search "HET" k) "HET") ((> (length k) 1) (subseq k (- (length k) 1))) (t k)))
          (cond ((equal k "C") (push (append (ts-sv-diem (second a)) (list (ts-sv-so (third a)))) *ts-ve-c*))
                ((equal k "A") (push (append (ts-sv-diem (second a)) (list (ts-sv-so (third a))) (ts-sv-diem (fourth a)) (ts-sv-diem (fifth a))) *ts-ve-a*))
                ((equal k "L") (push (ts-sv-hop (second a) (third a)) *ts-ve-l*))
                ((equal k "HET") (setq het t))))))
    het))
(defun ts-ve-trong (l n h)       ; cac phan tu co tam (n = 1) hoac ca hai dau (n = 2) nam trong hop h
  (remove-if-not #'(lambda (x) (and (<= (first h) (first x) (third h)) (<= (second h) (second x) (fourth h))
                                    (or (= n 1) (and (<= (first h) (third x) (third h)) (<= (second h) (fourth x) (fourth h)))))) l))

;; ---- ghi kich thuoc
(defmacro ts-ve-ghi (&rest c)
  `(progn (ts-ve-loi)
          (if (sd-call-cmds ,c :success t :failure nil) (progn (setq *ts-ve-dem* (+ 1 *ts-ve-dem*)) t)
            (progn (setq *ts-ve-hong* (+ 1 *ts-ve-hong*)) (ts-bom-ghi "ve: kich thuoc hong" ',(first c) (or (ts-k2-loi) "")) nil))))
(defun ts-ve-mep (ls truc cho)   ; net thang dung (truc :x) hoac ngang (:y) nam o vi tri cho, dai nhat -> diem bam
  (let ((r nil) (k 0))
    (dolist (l ls)
      (let* ((a (if (eq truc :x) (first l) (second l))) (b (if (eq truc :x) (third l) (fourth l))) (c (if (eq truc :x) (second l) (first l))) (d (if (eq truc :x) (fourth l) (third l))))
        (when (and (< (abs (- a cho)) 0.02) (< (abs (- b cho)) 0.02) (> (abs (- c d)) k))
          (setq k (abs (- c d)) r (let ((m (+ (* 0.55 c) (* 0.45 d)))) (if (eq truc :x) (ts-ve-p a m) (ts-ve-p m a)))))))
    r))
(defun ts-ve-hai-dau (ls truc)   ; (nho lon) theo cac net thang
  (let ((a nil) (b 0))
    (dolist (l ls) (dolist (v (if (eq truc :x) (list (first l) (third l)) (list (second l) (fourth l)))) (if a (setq a (min a v) b (max b v)) (setq a v b v))))
    (if a (list a b) nil)))
(defun ts-ve-tron (v) (let ((k (round v))) (if (< (abs (- v k)) 0.02) (format nil "~D" k) (string-right-trim "0" (format nil "~,2F" v)))))
(defun ts-ve-tong (ls truc cho s) ; kich thuoc bao mot chieu cua hinh, dat o cho. t neu ghi duoc
  (let* ((d (ts-ve-hai-dau ls truc)) (p1 (if d (ts-ve-mep ls truc (first d)) nil)) (p2 (if d (ts-ve-mep ls truc (second d)) nil)) (h (if d (ts-ve-hai-dau ls (if (eq truc :x) :y :x)) nil)))
    (if (or (null p1) (null p2) (< (- (second d) (first d)) 0.1)) nil
      (ts-ve-don truc (first d) (second d) p1 p2 (if (> cho (first h)) (second h) (first h)) (if (> cho (first h)) (second h) (first h)) cho s 1))))
;; Creo bam vong tron thi lay diem dau cua vong tron chu khong lay tam (da thu tren Creo that). Vi vay bam vao dau net tam:
;; dau tren hoac duoi co dung hoanh do cua tam, dau trai hoac phai co dung tung do cua tam. Chua co net tam thi ke them
(defvar *ts-ve-tam* nil)         ; nho: ((x y diem...)...)
(defun ts-ve-net-tam (x y)
  (let* ((r (sd-call-cmds (get_selection :focus_type *sd-anno-center-line-seltype* :select (ts-ve-p x y)) :failure nil)) (r (if (listp r) (first r) r)) (c (if r (ts-goi "SD-AM-INQ-CENTER-LINE" r) nil)) (l nil))
    (when c
      (dolist (f '("START-PNT1" "END-PNT1" "START-PNT2" "END-PNT2"))
        (let ((p (ts-goi (concatenate 'string "SD-AM-CENTER-LINE-STRUCT-" f) c))) (when (gpnt2d-p p) (push (list (gpnt2d_x p) (gpnt2d_y p)) l)))))
    l))
(defun ts-ve-tam (c truc phia)   ; diem bam cho lo c; phia 1: dau tren/phai, -1: dau duoi/trai
  (let ((m (find-if #'(lambda (q) (and (< (abs (- (first q) (first c))) 0.01) (< (abs (- (second q) (second c))) 0.01))) *ts-ve-tam*)) (tot nil))
    (unless m
      (let ((l (ts-ve-net-tam (first c) (second c))))
        (unless (find-if #'(lambda (p) (< (abs (- (first p) (first c))) 0.01)) l)
          (sd-call-cmds (am_create_centerline :element (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c))))) :failure nil)
          (setq l (ts-ve-net-tam (first c) (second c))))
        (setq m (list* (first c) (second c) l))
        (push m *ts-ve-tam*)))
    (dolist (p (cddr m))
      (when (< (abs (if (eq truc :x) (- (first p) (first c)) (- (second p) (second c)))) 0.01)
        (when (or (null tot) (if (eq truc :x) (> (* phia (second p)) (* phia (second tot))) (> (* phia (first p)) (* phia (first tot))))) (setq tot p))))
    (if tot (ts-ve-p (first tot) (second tot)) (if (eq truc :x) (ts-ve-p (first c) (+ (second c) (* phia (third c)))) (ts-ve-p (+ (first c) (* phia (third c))) (second c))))))
(defun ts-ve-hang (l)            ; l: ((vi-tri diem)...) xep vao cac hang sao cho chu khong de nhau. ((hang vi-tri diem)...)
  (let ((cuoi nil) (r nil))
    (dolist (x (sort (copy-list l) #'(lambda (a b) (< (first a) (first b)))))
      (let ((i 0))
        (loop (when (or (null (nth i cuoi)) (>= (- (first x) (nth i cuoi)) 4.5)) (return)) (setq i (+ i 1)))
        (if (nth i cuoi) (setf (nth i cuoi) (first x)) (setq cuoi (append cuoi (list (first x)))))
        (push (cons i x) r)))
    (nreverse r)))
(defun ts-ve-dung-p (x y v)      ; kich thuoc vua ghi o (x y) co dung gia tri v khong. Khong bam trung thi coi nhu dung
  (let ((r (sd-call-cmds (get_selection :focus_type *sd-anno-dimension-seltype* :select (ts-ve-p x y)) :failure nil)))
    (when (listp r) (setq r (first r)))
    (let ((k (if r (ts-goi "SD-AM-INQ-DIM-VALUE" r) nil))) (or (not (numberp k)) (< (abs (- k v)) 0.02)))))
(defun ts-ve-rong-chu (c) (* 2.1 (length c)))
(defun ts-ve-o-chu (x y c dung)  ; o chua chu c tai (x y); dung = t: chu quay doc
  (let ((a (+ 1 (* 0.5 (ts-ve-rong-chu c)))) (b 2.3)) (if dung (list (- x b) (- y a) (+ x b) (+ y a)) (list (- x a) (- y b) (+ x a) (+ y b)))))
;; mot kich thuoc don giua hai vi tri a < b theo truc, dat o cho; p1 p2 la diem bam; m1 m2: vi tri kia cua hai diem (de biet duong giong)
;; chu khong vua khoang giua thi dat ra ngoai, phia ngoai: -1 truoc a, 1 sau b
(defun ts-ve-don (truc a b p1 p2 m1 m2 cho s ngoai)
  (let* ((c (ts-ve-tron (/ (- b a) s))) (rong (ts-ve-rong-chu c)) (vua (>= (- b a) (+ rong 1))) (g (cond (vua (/ (+ a b) 2)) ((< ngoai 0) (- a (* 0.5 rong) 3)) (t (+ b (* 0.5 rong) 3)))) (x (eq truc :x)))
    (when (and p1 p2 (if x (ts-ve-ghi am_create_dim_single :horizontal :pick1 p1 :pick2 p2 :pick3 (ts-ve-p g cho)) (ts-ve-ghi am_create_dim_single :vertical :pick1 p1 :pick2 p2 :pick3 (ts-ve-p cho g))))
      (push (if x (ts-ve-o-chu g (+ cho 2) c nil) (ts-ve-o-chu (- cho 2) g c t)) *ts-ve-chu*)
      (if x (setq *ts-ve-dong* (list* (list (min a g) cho (max b g) cho) (list a m1 a cho) (list b m2 b cho) *ts-ve-dong*))
        (setq *ts-ve-dong* (list* (list cho (min a g) cho (max b g)) (list m1 a cho a) (list m2 b cho b) *ts-ve-dong*)))
      (unless (if x (ts-ve-dung-p g cho (/ (- b a) s)) (ts-ve-dung-p cho g (/ (- b a) s)))
        (setq *ts-ve-lech* (+ 1 *ts-ve-lech*)) (ts-bom-ghi "ve: LECH don" truc a b (/ (- b a) s)))
      t)))
;; kieu toa do, dung cho tam nhieu lo. chieu: 1 la ra phia tren (ben phai), -1 la xuong duoi (ben trai). Tra ve so hang
(defun ts-ve-day (g d l truc goc chieu s)
  (let ((n 0))
    (dolist (x (ts-ve-hang l))
      (when (consp (third x)) (setq x (list (first x) (second x) (if (numberp (first (third x))) (ts-ve-tam (third x) truc chieu) (third x)) (fourth x))))
      (let* ((cho (+ goc (* chieu (+ 9 (* 11 (first x)))))) (v (second x)) (ok nil))
        (setq n (max n (+ 1 (first x))))
        (push (if (eq truc :x) (list v cho v (or (fourth x) goc)) (list cho v (or (fourth x) goc) v)) *ts-ve-dong*)
        (push (if (eq truc :x) (list (- v 2) (min (- cho 1) (+ cho (* chieu 10))) (+ v 2) (max (+ cho 1) (+ cho (* chieu 10)))) (list (min (- cho 1) (+ cho (* chieu 10))) (- v 2) (max (+ cho 1) (+ cho (* chieu 10))) (+ v 2))) *ts-ve-chu*)
        (setq ok (if (eq truc :x) (ts-ve-ghi am_create_dim_coord :horizontal :pick1 g :pick2 (third x) :pick3 (ts-ve-p v cho))
                   (ts-ve-ghi am_create_dim_coord :vertical :pick1 g :pick2 (third x) :pick3 (ts-ve-p cho v))))
        (when (and ok (not (if (eq truc :x) (ts-ve-dung-p v cho (/ (- v d) s)) (ts-ve-dung-p cho v (/ (- v d) s)))))
          (setq *ts-ve-lech* (+ 1 *ts-ve-lech*)) (ts-bom-ghi "ve: LECH" truc v (/ (- v d) s)))))
    n))
(defun ts-ve-them (l v x) (if (find-if #'(lambda (y) (< (abs (- (first y) v)) 0.02)) l) l (cons (cons v x) l)))
(defun ts-ve-toa-do (ls cs truc goc chieu hai goc2 s) ; lo va hai mep, chia hai phia khi hai = t
  (let* ((d (ts-ve-hai-dau ls truc)) (g (if d (ts-ve-mep ls truc (first d)) nil)) (dk (ts-ve-hai-dau ls (if (eq truc :x) :y :x))) (giua (if dk (/ (+ (first dk) (second dk)) 2) 0)) (l nil) (m nil))
    (when g
      (dolist (c (sort (copy-list cs) #'(lambda (a b) (let ((p (if (eq truc :x) (second a) (first a))) (q (if (eq truc :x) (second b) (first b)))) (if (> chieu 0) (> p q) (< p q))))))
        (let ((v (if (eq truc :x) (first c) (second c))) (k (if (eq truc :x) (second c) (first c))))
          (when (> (- v (first d)) 0.05) (setq l (ts-ve-them l v (list c k))))))
      (setq l (ts-ve-them l (second d) (list (ts-ve-mep ls truc (second d)))))
      (when hai (setq m (remove-if-not #'(lambda (x) (and (third x) (< (third x) giua))) l) l (remove-if #'(lambda (x) (and (third x) (< (third x) giua))) l)))
      (when m ; hang duoi: chon lo thap nhat cung vi tri de duong giong ngan
        (setq m (mapcar #'(lambda (x) (let ((c (first (sort (remove-if-not #'(lambda (c) (< (abs (- (first c) (first x))) 0.02)) cs) #'(lambda (a b) (< (second a) (second b))))))) (list (first x) c (second c)))) m))
        (ts-ve-day g (first d) m truc goc2 (- chieu) s))
      (ts-ve-day g (first d) l truc goc chieu s))))

;; ---- cach ghi vi tri nhu ban ve tay: moi loai lo mot phia, kich thuoc noi tiep, kich thuoc bao o hang ngoai
(defun ts-ve-loai-lo (cs)        ; ((ban-kinh-lon c...)...): gom theo tam roi theo co lon nhat tai tam do
  (let ((tam nil) (r nil))
    (dolist (c cs)
      (let ((g (find-if #'(lambda (q) (and (< (abs (- (first q) (first c))) 0.02) (< (abs (- (second q) (second c))) 0.02))) tam)))
        (cond ((null g) (push c tam)) ((> (third c) (third g)) (setq tam (cons c (remove g tam :test #'eq)))))))
    (dolist (c tam)
      (let ((g (find-if #'(lambda (q) (< (abs (- (first q) (third c))) 0.01)) r))) (if g (setf (cdr g) (cons c (cdr g))) (push (list (third c) c) r))))
    (sort r #'(lambda (a b) (> (length a) (length b))))))
(defun ts-ve-vi-tri (cs truc phia) ; ((vi-tri c)...) tang dan, moi vi tri lay lo gan phia ghi nhat
  (let ((r nil))
    (dolist (c (sort (copy-list cs) #'(lambda (a b) (let ((p (if (eq truc :x) (second a) (first a))) (q (if (eq truc :x) (second b) (first b)))) (if (> phia 0) (> p q) (< p q))))))
      (setq r (ts-ve-them r (if (eq truc :x) (first c) (second c)) (list c))))
    (sort r #'(lambda (a b) (< (first a) (first b))))))
(defun ts-ve-du-cho-p (a l s)    ; day noi tiep tu mep a qua cac vi tri l co du cho cho chu khong
  (let ((truoc a) (dau t) (ok t))
    (dolist (x l)
      (let ((k (- (first x) truoc)))
        (cond ((< k 0.05) nil)
              ((and (not dau) (< k (+ 1 (ts-ve-rong-chu (ts-ve-tron (/ k s)))))) (setq ok nil))
              ((< k 1.5) (setq ok nil)))
        (setq dau nil truoc (first x))))
    ok))
(defun ts-ve-chia (loai truc a s) ; (phia-chinh phia-phu) moi phia la danh sach vi tri, nil neu day qua khong ghi noi tiep duoc
  (let ((c1 nil) (c2 nil) (ok t) (p1 (if (eq truc :x) -1 -1)))
    (dolist (g loai)
      (let* ((l1 (ts-ve-vi-tri (append c1 (cdr g)) truc p1)) (l2 (ts-ve-vi-tri (append c2 (cdr g)) truc (- p1))))
        (cond ((null c1) (setq c1 (cdr g) ok (and ok (ts-ve-du-cho-p a l1 s))))
              ;; cung vi tri voi loai da ghi: khong ghi them
              ((= (length l1) (length (ts-ve-vi-tri c1 truc p1))) (setq c1 (append c1 (cdr g))))
              ((and c2 (= (length l2) (length (ts-ve-vi-tri c2 truc (- p1))))) (setq c2 (append c2 (cdr g))))
              ((ts-ve-du-cho-p a l2 s) (setq c2 (append c2 (cdr g))))
              ((ts-ve-du-cho-p a l1 s) (setq c1 (append c1 (cdr g))))
              (t (setq ok nil)))))
    (if ok (list (ts-ve-vi-tri c1 truc p1) (ts-ve-vi-tri c2 truc (- p1))) nil)))
(defun ts-ve-noi (ls truc a l goc chieu s) ; ghi noi tiep tu mep a
  (let* ((cho (+ goc (* chieu 9))) (truoc a) (p (ts-ve-mep ls truc a)) (m goc))
    (dolist (x l)
      (when (> (- (first x) truoc) 0.05)
        (let ((q (ts-ve-tam (second x) truc chieu)) (k (if (eq truc :x) (second (second x)) (first (second x)))))
          (ts-ve-don truc truoc (first x) p q m k cho s -1)
          (setq truoc (first x) p q m k))))))
(defun ts-ve-bac (ls truc d a2 s) ; vi tri bac: net dai it nhat 1/3 hinh, cach hai mep va cach nhau du xa. Qua hai bac thi thoi
  (let ((r nil))
    (dolist (l ls)
      (let* ((x (eq truc :x)) (v (if x (first l) (second l))) (w (if x (third l) (fourth l))) (dai (abs (if x (- (fourth l) (second l)) (- (third l) (first l))))))
        (when (and (< (abs (- v w)) 0.01) (> dai (* 0.33 a2)) (> (- v (first d)) 4) (> (- (second d) v) 1)) (setq r (ts-ve-them r v nil)))))
    (if (< (length r) 3) (sort r #'(lambda (a b) (< (first a) (first b)))) nil)))
;; ghi vi tri va kich thuoc bao cho mot hinh. bao: (:x :y) chieu nao can ghi kich thuoc bao; phia-x phia-y: phia chinh cua hinh do
(defun ts-ve-hinh-ghi (ls cs h s bao)
  (let* ((loai (ts-ve-loai-lo cs)) (dx (ts-ve-hai-dau ls :x)) (dy (ts-ve-hai-dau ls :y)))
    (when (and dx dy)
      (dolist (truc '(:x :y))
        (let* ((x (eq truc :x)) (d (if x dx dy)) (duoi (if x (second h) (first h))) (tren (if x (fourth h) (third h))) (chia (if loai (ts-ve-chia loai truc (first d) s) (list nil nil))) (hang 0) (p1 (ts-ve-mep ls truc (first d))) (p2 (ts-ve-mep ls truc (second d))))
          (cond
           ((null p1) nil)
           ((null chia) (if x (ts-ve-toa-do ls cs :x tren 1 t duoi s) (ts-ve-toa-do ls cs :y duoi -1 nil 0 s)) (setq bao (remove truc bao)))
           (t
            (when (first chia) (setq hang 1) (ts-ve-noi ls truc (first d) (first chia) duoi -1 s))
            (if (second chia) (ts-ve-noi ls truc (first d) (second chia) tren 1 s)
              ;; phia kia con trong: ghi bac neu co
              (dolist (b (ts-ve-bac ls truc d (if x (- (second dy) (first dy)) (- (second dx) (first dx))) s))
                (ts-ve-don truc (first d) (first b) p1 (ts-ve-mep ls truc (first b)) tren tren (+ tren 9) s 1)
                (return)))))
          (when (and p2 (member truc bao)) (ts-ve-don truc (first d) (second d) p1 p2 duoi duoi (- duoi 9 (* 8 hang)) s -1)))))))

;; ---- ghi co lo: chu nam ngang, net gap, dat ra cho trong
(defun ts-ve-de-p (a b k) (and (< (- (first a) k) (third b)) (> (+ (third a) k) (first b)) (< (- (second a) k) (fourth b)) (> (+ (fourth a) k) (second b))))
(defun ts-ve-qua-o-p (x1 y1 x2 y2 o) ; doan thang co di qua o khong
  (or (and (< (first o) x1 (third o)) (< (second o) y1 (fourth o)))
      (ts-sv-cat x1 y1 x2 y2 (first o) (second o) (third o) (fourth o)) (ts-sv-cat x1 y1 x2 y2 (first o) (fourth o) (third o) (second o))))
(defun ts-ve-gia-cho (o x1 y1 x2 y2 c cs ls h) ; gia dat chu vao o, net dan (x1 y1)-(x2 y2), c: lo dang ghi. Cang nho cang gon
  (let* ((dx (abs (- x2 x1))) (dy (abs (- y2 y1))) (dai (sqrt (+ (* dx dx) (* dy dy)))) (gia (* 0.25 dai)))
    (when (or (< (first o) (first *ts-ve-giay*)) (> (third o) (third *ts-ve-giay*)) (< (second o) (second *ts-ve-giay*)) (> (fourth o) (fourth *ts-ve-giay*))) (setq gia 999))
    (when (< gia 900)
      (when (< dy (* 0.35 dx)) (setq gia (+ gia 6))) (when (< dx (* 0.2 dy)) (setq gia (+ gia 4)))
      (dolist (q *ts-ve-cam*) (when (ts-ve-de-p o q 2) (setq gia (+ gia 300))))
      (dolist (q *ts-ve-chu*) (when (ts-ve-de-p o q 1.5) (setq gia (+ gia 200))) (when (ts-ve-qua-o-p x1 y1 x2 y2 q) (setq gia (+ gia 60)))))
    (when (< gia 200)
      (dolist (q *ts-ve-dong*)
        (when (ts-ve-qua-o-p (first q) (second q) (third q) (fourth q) (list (- (first o) 1) (- (second o) 2) (+ (third o) 1) (+ (fourth o) 2))) (setq gia (+ gia 60)))
        (when (ts-sv-cat x1 y1 x2 y2 (first q) (second q) (third q) (fourth q)) (setq gia (+ gia 5))))
      (dolist (q ls) (when (ts-ve-qua-o-p (first q) (second q) (third q) (fourth q) o) (setq gia (+ gia 60))))
      (dolist (q cs)
        (when (ts-ve-de-p o (list (- (first q) (third q)) (- (second q) (third q)) (+ (first q) (third q)) (+ (second q) (third q))) 1.5) (setq gia (+ gia 60)))
        (unless (and (< (abs (- (first q) (first c))) 0.02) (< (abs (- (second q) (second c))) 0.02))
          (when (< (first (ts-sv-kc (first q) (second q) (list x1 y1 x2 y2))) (+ (third q) 0.7)) (setq gia (+ gia 12)))))
      (when (and h (ts-ve-de-p o h 0)) (setq gia (+ gia 4))))
    gia))
(defun ts-ve-tim-cho (ds chu h cs ls &optional (them 0)) ; ds: cac lo cung co ((c a)...). Tra ve (lo x y) tam chu
  (let ((tot nil) (w (+ 1 (* 0.5 (ts-ve-rong-chu chu)))) (x (- (first h) 30)))
    (loop
      (when (> x (+ (third h) 34)) (return))
      (let ((y (- (second h) 34)))
        (loop
          (when (> y (+ (fourth h) 30)) (return))
          ;; lo gan cho nay nhat
          (let ((z nil) (k 0))
            (dolist (q ds) (let ((d (+ (abs (- (first (first q)) x)) (abs (- (second (first q)) y))))) (when (or (null z) (< d k)) (setq z q k d))))
            (let* ((c (first z)) (gx (if (> x (first c)) (- x w) (+ x w))) (gy (- y 2.3)))
              (unless (or (< (* (- x (first c)) (- gx (first c))) 0) (> k 95) (and tot (> (* 0.25 (max (abs (- gx (first c))) (abs (- gy (second c))))) (first tot))))
                (let ((g (ts-ve-gia-cho (list (- x w) (- y 2.6 them) (+ x w) (+ y 2.6)) (first c) (second c) gx gy c cs ls h)))
                  (when (or (null tot) (< g (first tot))) (setq tot (list g z x y (list (first c) (second c) gx gy))))))))
          (setq y (+ y 4))))
      (setq x (+ x 5)))
    (if (or (null tot) (> (first tot) 150)) nil
      (progn (push (list (- (third tot) w) (- (fourth tot) 2.6 them) (+ (third tot) w) (+ (fourth tot) 2.6)) *ts-ve-chu*) (push (fifth tot) *ts-ve-dong*) (list (second tot) (third tot) (fourth tot))))))
(defvar *ts-ve-huong-chu* nil) (setq *ts-ve-huong-chu* "Annotation/Dimension/Text/Common/Orientation")
(defun ts-ve-chu-ngang (v) (ts-goi "SD-SET-SETTING-VALUE" *ts-ve-huong-chu* :value v) (ts-goi "SD-UPDATE-CURRENT-SETTING-VALUES"))
;; mot nhom lo: ((:ren|:tron chu-so) (c a)...). c: vong tron nho nhat tai tam do, a: cung ren neu co
(defun ts-ve-chu-lo (g s sau)    ; duoi chu: " Thong", " Sau 5.5"; lo ren Creo tu ghi
  (if (eq (first (first g)) :ren) "" (ts-ve-chu-r (third (first (second g))) s sau)))
(defun ts-ve-chu-r (r s sau) (or (second (find-if #'(lambda (x) (< (abs (- (first x) (/ r s))) 0.01)) sau)) ""))
;; gom lo theo tam: moi tam la mot lo, cac lo co cung cac duong kinh la mot loai. Tra ve ((nhom dong-chu-thu-hai)...), lo to truoc
(defun ts-ve-gop (cs as s sau)
  (let ((tam nil) (r nil))
    (dolist (c cs)
      (let ((g (find-if #'(lambda (q) (and (< (abs (- (first (first q)) (first c))) 0.02) (< (abs (- (second (first q)) (second c))) 0.02))) tam)))
        (if g (unless (find-if #'(lambda (x) (< (abs (- (third x) (third c))) 0.01)) g) (setf (cdr g) (cons c (cdr g)))) (push (list c) tam))))
    (dolist (q (nreverse tam))
      (let* ((l (sort q #'(lambda (a b) (< (third a) (third b))))) (c (first l))
             (a (find-if #'(lambda (a) (and (< (abs (- (first a) (first c))) 0.02) (< (abs (- (second a) (second c))) 0.02) (> (third a) (* 1.05 (third c))) (< (third a) (* 1.4 (third c))))) as))
             ;; vat mieng lo ren: khong phai lo bac
             (kia (if a (remove-if #'(lambda (x) (< (third x) (* 1.3 (third a)))) (rest l)) (rest l)))
             (k (list (if a :ren :tron) (ts-ve-tron (/ (* 2 (third (or a c))) s)))) (d nil))
        (dolist (x kia) (setq d (concatenate 'string (if d (concatenate 'string d ", ") "") (ts-vn "Ø ") (ts-ve-tron (/ (* 2 (third x)) s)) (ts-ve-chu-r (third x) s sau))))
        (let ((g (find-if #'(lambda (x) (and (equal (first (first x)) k) (equal (second x) d))) r)))
          (if g (setf (cdr (first g)) (append (cdr (first g)) (list (list c a)))) (push (list (list k (list c a)) d) r)))))
    (sort r #'(lambda (x y) (> (third (first (second (first x)))) (third (first (second (first y)))))))))
(defun ts-ve-lo-ghi (g d s sau c a qx qy) ; ghi mot nhom, bam vao lo c, chu dat o (qx qy)
  (let* ((n (length (cdr g))) (ren (eq (first (first g)) :ren)) (dau (if (> n 1) (format nil "~D-" n) "")) (ds (ts-ve-chu-lo g s sau)) (tien (if ren dau (concatenate 'string dau (ts-vn "Ø")))) (q (ts-ve-p qx qy))
         (p (if a (ts-ve-p (- (first a) (* 0.70710678 (third a))) (- (second a) (* 0.70710678 (third a)))) (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c)))))))
    (cond ((and (equal tien "") (null d)) (ts-ve-ghi am_create_dim_diamtr :pick1 p :pick2 q))
          ((equal tien "") (ts-ve-ghi am_create_dim_diamtr :subfix d :pick1 p :pick2 q))
          ((and d (equal ds "")) (ts-ve-ghi am_create_dim_diamtr :prefix tien :subfix d :pick1 p :pick2 q))
          (d (ts-ve-ghi am_create_dim_diamtr :prefix tien :postfix ds :subfix d :pick1 p :pick2 q))
          ((equal ds "") (ts-ve-ghi am_create_dim_diamtr :prefix tien :pick1 p :pick2 q))
          (t (ts-ve-ghi am_create_dim_diamtr :prefix tien :postfix ds :pick1 p :pick2 q)))))
(defvar *ts-ve-dong2* nil) (setq *ts-ve-dong2* 6) ; dong chu thu hai cao them bao nhieu mm
(defun ts-ve-lo (cs as s h sau ls) ; duong kinh va so luong, moi co ghi mot lan; lo ren Creo tu ghi "M 8 sau 12"
  (let* ((cu (ts-goi "SD-GET-SETTING-VALUE" *ts-ve-huong-chu*)) (nhom (ts-ve-gop cs as s sau)))
    (when cu (ts-ve-chu-ngang :horizontal))
    (dolist (gd nhom)
      (let* ((g (first gd)) (d (second gd)) (chu (concatenate 'string (format nil "~D-O " (length (cdr g))) (second (first g)) (if (eq (first (first g)) :ren) " sau 12" (ts-ve-chu-lo g s sau))))
             (o (ts-ve-tim-cho (cdr g) (if (and d (> (length d) (length chu))) d chu) h cs ls (if d *ts-ve-dong2* 0))))
        (if (null o) (progn (setq *ts-ve-bo* (+ 1 *ts-ve-bo*)) (ts-bom-ghi "ve: khong con cho ghi" chu))
          (ts-ve-lo-ghi g d s sau (first (first o)) (second (first o)) (second o) (third o)))))
    (when cu (ts-ve-chu-ngang cu))
    (length nhom)))
(defun ts-ve-cheo (ds h cs ls)   ; cho cho chu nghieng 45 o goc hinh. ds: ((x y ux uy phan-tu)...) huong ra ngoai. Tra ve (phan-tu qx qy)
  (let ((tot nil))
    (dolist (z ds)
      (let* ((x (first z)) (y (second z)) (qx (+ x (* 8 (third z)))) (qy (+ y (* 8 (fourth z)))) (o (list (- (min x qx) 0.5) (- (min y qy) 0.5) (+ (max x qx) 1) (+ (max y qy) 1))) (g 0))
        (dolist (q *ts-ve-chu*) (when (ts-ve-de-p o q 1) (setq g (+ g 50))))
        (dolist (q *ts-ve-cam*) (when (ts-ve-de-p o q 0) (setq g (+ g 50))))
        (dolist (q *ts-ve-dong*) (when (ts-ve-qua-o-p (first q) (second q) (third q) (fourth q) o) (setq g (+ g 8))))
        (when (< (fourth z) 0) (setq g (+ g 1)))
        (when (or (null tot) (< g (first tot))) (setq tot (list g (fifth z) qx qy o)))))
    (when (and tot (< (first tot) 50)) (push (fifth tot) *ts-ve-chu*) (list (second tot) (third tot) (fourth tot)))))
(defun ts-ve-goc (ls as cs s h)  ; vat mep 45 va bo goc R, moi co ghi mot lan
  (let ((nv nil) (nr nil) (mx (/ (+ (first h) (third h)) 2)) (my (/ (+ (second h) (fourth h)) 2)))
    (dolist (l ls)
      (let ((dx (abs (- (first l) (third l)))) (dy (abs (- (second l) (fourth l)))))
        (when (and (> dx 0.05) (< (abs (- dx dy)) 0.01) (< (/ dx s) 30))
          (let* ((k (ts-ve-tron (/ dx s))) (g (assoc k nv :test #'equal))) (if g (setf (cdr g) (cons l (cdr g))) (push (list k l) nv))))))
    (dolist (a as)
      (unless (find-if #'(lambda (c) (and (< (abs (- (first a) (first c))) 0.02) (< (abs (- (second a) (second c))) 0.02))) cs)
        (let* ((k (ts-ve-tron (/ (third a) s))) (g (assoc k nr :test #'equal))) (if g (setf (cdr g) (cons a (cdr g))) (push (list k a) nr)))))
    (when (< (length nv) 4)
      (dolist (g nv)
        (let* ((n (length (cdr g))) (o (ts-ve-cheo (mapcar #'(lambda (l) (let ((x (/ (+ (first l) (third l)) 2)) (y (/ (+ (second l) (fourth l)) 2))) (list x y (if (> x mx) 1 -1) (if (> y my) 1 -1) l))) (cdr g)) h cs ls)) (l (first o)))
          (when o (ts-ve-ghi am_create_dim_chamfer :prefix (if (> n 1) (format nil "~D-C" n) "C") :pick1 (ts-ve-p (/ (+ (first l) (third l)) 2) (/ (+ (second l) (fourth l)) 2)) :pick2 (ts-ve-p (second o) (third o)))))))
    (when (< (length nr) 4)
      (dolist (g nr)
        (let* ((n (length (cdr g)))
               (o (ts-ve-cheo (mapcar #'(lambda (a)
                                          (let ((g1 (atan (- (fifth a) (second a)) (- (fourth a) (first a)))) (g2 (atan (- (seventh a) (second a)) (- (sixth a) (first a)))) (gm 0))
                                            (when (< g2 g1) (setq g2 (+ g2 6.2831853)))
                                            (setq gm (/ (+ g1 g2) 2))
                                            (list (+ (first a) (* (third a) (cos gm))) (+ (second a) (* (third a) (sin gm))) (cos gm) (sin gm) a))) (cdr g)) h cs ls)) (a (first o)))
          (when o
            (let* ((x (second o)) (y (third o)) (d (sqrt (+ (* (- x (first a)) (- x (first a))) (* (- y (second a)) (- y (second a)))))) (p (ts-ve-p (+ (first a) (* (third a) (/ (- x (first a)) d))) (+ (second a) (* (third a) (/ (- y (second a)) d))))) (q (ts-ve-p x y)))
              (if (> n 1) (ts-ve-ghi am_create_dim_radius :prefix (format nil "~D-R" n) :pick1 p :pick2 q) (ts-ve-ghi am_create_dim_radius :pick1 p :pick2 q)))))))))
(defun ts-ve-nong (h k) (list (- (first h) k) (- (second h) k) (+ (third h) k) (+ (fourth h) k)))
(defun ts-ve-kich (hf ht hc s x ct) ; hop hinh dung, bang, canh; ct = t: chi tiet, nil: cum chi ghi kich thuoc bao
  (setq *ts-ve-dong* nil *ts-ve-chu* nil *ts-ve-tam* nil *ts-ve-lech* 0 *ts-ve-bo* 0)
  (when (ts-ve-net)
    (flet ((net (h) (ts-ve-trong *ts-ve-l* 2 (ts-ve-nong h 0.3))) (tron (h) (ts-ve-trong *ts-ve-c* 1 (ts-ve-nong h 0.3))) (cung (h) (ts-ve-trong *ts-ve-a* 1 (ts-ve-nong h 0.3))))
      (let ((ls (net hf)) (cs (if ct (tron hf) nil)) (as (if ct (cung hf) nil)) (lc (net hc)) (cc (if ct (tron hc) nil)) (lt (net ht)) (ct2 (if ct (tron ht) nil)))
        (ts-bom-ghi "ve: net" (length ls) "tron" (length cs) "cung" (length as) "canh" (length lc) (length cc) "bang" (length lt) (length ct2) "sau" (seventh x))
        ;; moi kich thuoc chi ghi mot lan: dai, cao o hinh dung; day o hinh canh; hinh bang chi ghi lo cua rieng no
        (ts-ve-hinh-ghi ls cs hf s '(:x :y))
        (if cc (ts-ve-hinh-ghi lc cc hc s '(:x)) (or (ts-ve-tong lc :x (+ (fourth hc) 9) s) (ts-ve-tong lt :y (- (first ht) 9) s)))
        (when ct2 (ts-ve-hinh-ghi lt ct2 ht s nil))
        (when ct
          (ts-ve-lo cs as s hf (seventh x) ls)
          (when cc (ts-ve-lo cc (cung hc) s hc (eighth x) lc))
          (when ct2 (ts-ve-lo ct2 (cung ht) s ht (ninth x) lt))
          (ts-ve-goc ls as cs s hf))))))

;; ---- dat hinh
(defun ts-ve-hinh (loai x y)     ; tra ve hinh vua dat (doi tuong), nil neu khong duoc
  (let ((cu (sd-am-sheet-struct-views (sd-am-inq-sheet (sd-am-inq-curr-sheet)))) (m nil))
    (ts-goi "SD-AM-CREATE-STANDARD-VIEW" loai (ts-ve-d2 x y))
    (setq m (sd-am-sheet-struct-views (sd-am-inq-sheet (sd-am-inq-curr-sheet))))
    (find-if #'(lambda (v) (not (member v cu :test #'equalp))) m)))
(defun ts-ve-hop-v (v) (let ((c (sd-am-view-struct-corners (sd-am-inq-view v)))) (list (- (gpnt2d_x (second c)) (gpnt2d_x (first c))) (- (gpnt2d_y (second c)) (gpnt2d_y (first c))))))
(defun ts-ve-iso (cho s w h d)   ; cho: cac o trong ((x1 y1 x2 y2)...). Hinh 3D dat vao o cho no lon nhat
  (let ((tot nil) (v nil) (k (list (* 0.87 (+ w d)) (+ (* 0.433 (+ w d)) (* 0.53 h)))) (c nil))
    (flet ((vua (c) (min (/ (- (third c) (first c) 6) (first k)) (/ (- (fourth c) (second c) 6) (second k)))))
      (dolist (x cho) (when (or (null tot) (> (vua x) (vua tot))) (setq tot x)))
      (setq c tot v (ts-ve-hinh "FRONT_TOP_RIGHT" (/ (+ (first c) (third c)) 2) (/ (+ (second c) (fourth c)) 2)))
      (when v
        (setq k (ts-ve-hop-v v))
        (let* ((f (* s (min 1 (vua c)))) (t1 (or (find-if #'(lambda (x) (<= (first x) (+ f 0.0001))) *ts-ve-tl*) (first (last *ts-ve-tl*)))))
          (unless (= (first t1) s) (sd-call-cmds (am_view_scale :view_to_scale v :scale_factor (second t1)) :failure nil))
          (let ((x (/ (+ (first c) (third c)) 2)) (y (/ (+ (second c) (fourth c)) 2)) (a (* 0.5 (first k) (/ (first t1) s))) (b (* 0.5 (second k) (/ (first t1) s)))) (setq *ts-ve-iso-h* (list (- x a) (- y b 14) (+ x a) (+ y b))))
          (ts-bom-ghi "ve: hinh 3D" (second t1) "o" c (or (ts-k2-loi) "")))))
    v))
;; ---- tao mot to. Tra ve chuoi loi, nil neu xong
(defun ts-ve-tao (o vt loai kho kich)
  (let* ((t0 0) (co (ts-ve-to-cua o)) (so (ts-ve-so-to o vt loai)) (x nil) (tk nil) (s 1) (g nil) (vs nil) (e nil))
    (setq *ts-ve-dem* 0 *ts-ve-hong* 0 t0 (get-internal-real-time))
    (cond
     (co (sd-call-cmds (am_current_sheet co) :failure nil) (format nil "~A ~A." (ts-vn "đã có ở tờ") co))
     (t
      (loop (when (null (ts-dk-to2 so)) (return)) (setq so (format nil "~D" (+ 1 (ts-dk-so so)))))
      (setq x (ts-ve-xet o) tk (ts-ve-tinh-kho (third x) (fourth x) (fifth x) kho (sixth x)) s (first (first tk)) g (or (first (find-if #'(lambda (f) (search (second tk) (first f))) *ts-khung-file*)) (second tk)))
      (ts-bom-ghi "ve: to" so "chi tiet" (sd-inq-obj-basename o) "co" (third x) (fourth x) (fifth x) "ti le" (second (first tk)) "khung" g)
      (ts-ve-loi)
      (sd-call-cmds (am_sheet_create :sheet-name so :scale (second (first tk)) :frame-type g) :failure nil)
      (if (not (equal (format nil "~A" (sd-am-inq-curr-sheet-name)) so)) (progn (ts-bom-ghi "ve: khong tao duoc to" (or (ts-k2-loi) "")) (ts-vn "Creo không tạo được tờ mới."))
        (progn
          (setq vs (sd-call-cmds (am_create_vset :owner o :fr_dir (sd-vec-scale (first x) -1) :up_dir (second x)) :success t :failure nil))
          (if (null vs) (progn (ts-bom-ghi "ve: khong tao duoc bo hinh" (or (ts-k2-loi) "")) (ts-vn "đã tạo tờ nhưng Creo không tạo được hình chiếu."))
            (let* ((c (ts-k2-goc (sd-am-inq-curr-sheet))) (x1 (+ (gpnt2d_x (first c)) 8)) (y1 (gpnt2d_y (first c))) (x2 (- (gpnt2d_x (second c)) 8)) (y2 (- (gpnt2d_y (second c)) 8))
                   (w (* s (third x))) (h (* s (fourth x))) (d (* s (fifth x))) (lo1 (if (first (sixth x)) *ts-ve-lo* 0)) (lo2 (if (second (sixth x)) *ts-ve-lo* 0))
                   (du (max 0 (- x2 x1 *ts-ve-lt* w *ts-ve-kh* d lo1))) (fx (+ x1 *ts-ve-lt* (min 22 (* 0.35 du)))) (day (+ y1 40)) (cx (+ fx w *ts-ve-kh* (min 26 (* 0.45 du))))
                   ;; bang dung sai chung o goc tren phai
                   (tren (- y2 (if (> (+ cx d 10) (- x2 62)) 20 0))) (dy (max 0 (- tren day *ts-ve-lu* h *ts-ve-ld* d lo2)))
                   (fy (- tren *ts-ve-lu* h (min 24 (* 0.4 dy)))) (ty (- fy *ts-ve-ld* (min 12 (* 0.2 dy)) d))
                   (hf (list fx fy (+ fx w) (+ fy h))) (ht (list fx ty (+ fx w) (+ ty d))) (hc (list cx fy (+ cx d) (+ fy h))))
              ;; goc chieu thu nhat: hinh bang o duoi, hinh nhin tu trai o ben phai
              (setq e (not (and (ts-ve-hinh "FRONT" (+ fx (/ w 2)) (+ fy (/ h 2))) (ts-ve-hinh "TOP" (+ fx (/ w 2)) (+ ty (/ d 2))) (ts-ve-hinh "LEFT_SIDE" (+ cx (/ d 2)) (+ fy (/ h 2))))))
              ;; chua 12 mm ben duoi cho chu ti le Creo tu ghi duoi hinh 3D
              (ts-ve-iso (list (list (+ fx w 10) (+ day 12) x2 (- fy 6)) (list (+ cx d lo1 10) (+ day 12) x2 tren) (list x1 (+ y1 20) (- x2 142) (- ty lo2 6))) s w h d)
              (setq *ts-ve-cam* (append (if *ts-ve-iso-h* (list *ts-ve-iso-h*) nil) (list ht hc (list (- x2 142) (- y1 5) (+ x2 10) (+ y1 38)) (list (- x2 62) (- y2 18) (+ x2 10) (+ y2 10)))) *ts-ve-giay* (list x1 y1 x2 y2))
              (sd-call-cmds (am_view_update :update_one_sheet (sd-am-inq-curr-sheet)) :failure nil)
              (ts-bom-ghi "ve: hinh" (if e "THIEU" "du") (or (ts-k2-loi) "") "giay" (ts-kt-giay t0))
              (when kich (ts-ve-kich hf ht hc s x (sd-inq-part-p o)))
              (ts-kt-read)
              (ts-kt-cap1 (sd-am-inq-name (sd-am-inq-curr-sheet)))
              (ts-bom-ghi "ve: xong, kich thuoc" *ts-ve-dem* "hong" *ts-ve-hong* "lech" *ts-ve-lech* "giay" (ts-kt-giay t0))
              (if e (ts-vn "đã tạo tờ nhưng thiếu hình chiếu, hãy xem lại.") nil)))))))))

;; ---- chon chi tiet tren ban tong
(defvar *ts-ve-san* nil)         ; :duoc neu da doc hinh cua to nay, hoac chuoi loi
(defun ts-ve-muc (ma) (find ma *ts-bom-ds* :key #'(lambda (m) (aref m 10)) :test #'equal))
(defun ts-ve-ten (m) (format nil "~A: ~A" (aref m 9) (let ((*ts-bom-muc* m)) (if (eq (aref m 3) :mua) (ts-bom-ten-mua m) (ts-bom-c-ten (aref m 2))))))
(defun ts-ve-bam (x y)           ; bam vao so hoac vao net chi tiet. Tra ve chuoi hien tren hop thoai
  (unless *ts-ve-san* (setq *ts-ve-san* (or (ts-sv-san) :duoc)))
  (setq *ts-ve-chon* nil)
  (if (stringp *ts-ve-san*) *ts-ve-san*
    (let* ((f (find-if #'(lambda (f) (and (<= (- (third f) 0.5) x (+ (fifth f) 0.5)) (<= (- (fourth f) 0.5) y (+ (sixth f) 0.5)))) *ts-sv-f*))
           (g (if f nil (ts-sv-gan-nhat x y))) (ma (cond (f (second f)) ((and g (< (first g) 3)) (fifth g)) (t nil))) (m (if ma (ts-ve-muc ma) nil)))
      (cond ((null m) (ts-vn "Chưa trúng, bấm lại"))
            (t (setq *ts-ve-chon* m) (let ((co (ts-ve-to-cua (aref m 2)))) (if co (format nil "~A ~A ~A" (aref m 9) (ts-vn "có tờ") co) (format nil "~A ~A" (ts-vn "Số") (aref m 9)))))))))
(defun ts-ve-con ()              ; cac muc tu lam chua co to
  (remove-if #'(lambda (m) (or (eq (aref m 3) :mua) (ts-ve-to-cua (aref m 2)))) *ts-bom-ds*))
(defun ts-ve-lam (pham kho kich)
  (if (equal pham "MOT")
      (if (null *ts-ve-chon*) (ts-bao (ts-vn "Hãy bấm vào số vị trí hoặc chi tiết trên bản tổng."))
        (let* ((m *ts-ve-chon*) (e (ts-ve-tao (aref m 2) (aref m 9) (aref m 3) kho kich)))
          (ts-bom-gui "REDRAW")
          (cond (e (ts-bao (format nil "~A ~A" (ts-ve-ten m) e)))
                ((> *ts-ve-lech* 0) (ts-bao (format nil "~A ~D ~A" (ts-vn "Đã tạo tờ, nhưng có") *ts-ve-lech* (ts-vn "kích thước ra khác với 3D. Hãy kiểm tra lại các kích thước toạ độ và bấm Tôi gặp lỗi."))))
                ((> *ts-ve-hong* 0) (ts-bao (format nil "~A ~D ~A ~D ~A" (ts-vn "Đã tạo tờ, ghi được") *ts-ve-dem* (ts-vn "kích thước, còn") *ts-ve-hong* (ts-vn "kích thước Creo không nhận. Hãy ghi thêm bằng tay."))))
                ((> *ts-ve-bo* 0) (ts-bao (format nil "~A ~D ~A" (ts-vn "Đã tạo tờ. Còn") *ts-ve-bo* (ts-vn "cỡ lỗ chưa ghi vì hết chỗ trống. Hãy ghi thêm bằng tay.")))))))
    (let* ((e (ts-bom-nap nil)) (l (if e nil (ts-ve-con))) (ve (sd-am-inq-name (sd-am-inq-curr-sheet))))
      (cond (e (ts-bao e))
            ((null l) (ts-bao (ts-vn "Mọi chi tiết gia công trong BOM đã có tờ.")))
            ((not (eq :yes (ts-goi "SD-DISPLAY-QUESTION" (format nil "~A ~D ~A" (ts-vn "Tạo") (length l) (ts-vn "tờ mới cho các chi tiết chưa có bản vẽ?"))))) nil)
            (t
             (ts-viec-dat "VE" (mapcar #'(lambda (m) (cons (ts-ve-ten m) m)) l)
                          #'(lambda (m) (ts-ve-tao (aref m 2) (aref m 9) (aref m 3) kho kich))
                          #'(lambda (kq huy cua)
                              (unless huy (sd-call-cmds (am_current_sheet ve) :failure nil))
                              (let ((loi (remove-if #'(lambda (x) (null (second x))) kq)))
                                (unless (and cua (null loi))
                                  (ts-bao (format nil "~A ~D ~A~{~%~A~}" (ts-vn "Đã tạo") (- (length kq) (length loi)) (ts-vn "tờ.") (mapcar #'(lambda (x) (format nil "~A ~A" (first x) (second x))) loi)))))))
             (ts-viec-chay))))))

(sd-defdialog 'ts_tao_ve :dialog-title (ts-vn "TKC Tạo bản vẽ") :toolbox-button nil
  :variables `((PHAM :range (("MOT" :label ,(ts-vn "Chi tiết tôi bấm")) ("HET" :label ,(ts-vn "Mọi chi tiết chưa có tờ")))
                     :initial-value "MOT" :title ,(ts-vn "Tạo cho") :next-variable (if (equal pham "MOT") 'diem nil))
               (DIEM :value-type :docupntcnp :initial-optional t :title ,(ts-vn "Bấm chọn") :prompt-text ,(ts-vn "Bấm vào số vị trí hoặc chi tiết trên bản tổng")
                     :after-input (when diem (setq ten (ts-ve-bam (ts-sv-toa diem "X") (ts-sv-toa diem "Y")) pham "MOT")))
               (TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Đã chọn")) 
               (KHO :range (("TU" :label ,(ts-vn "Tự chọn")) ("A3" :label "A3") ("A4" :label "A4")) :initial-value "TU" :title ,(ts-vn "Khổ giấy"))
               (KICH :value-type :boolean :initial-value t :title ,(ts-vn "Kích thước")))
  :after-initialization '(setq *ts-ve-san* nil *ts-ve-chon* nil)
  :prompt-variable 'diem
  ;; lam viec o hop thoai thu hai: o do khong con cho bam diem nen Creo ghi kich thuoc nhanh hon
  :ok-action '(progn (setq *ts-ve-viec* (list pham kho kich)) (ts-goi "SD-PUT-BUFFER" "ts_ve_chay complete")))
(defvar *ts-ve-viec* nil)
(sd-defdialog 'ts_ve_chay :dialog-title (ts-vn "TKC Tạo bản vẽ") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để tạo"))) :ok-action '(when *ts-ve-viec* (let ((v *ts-ve-viec*)) (setq *ts-ve-viec* nil) (apply #'ts-ve-lam v))))
;; ---- nut Ghi lo: bam vao lo, bam cho dat chu. Dung duoc tren to bat ky co hinh chieu lien ket 3D
(defvar *ts-gl-v* nil)           ; ((hop ti-le chi-tiet)...) cac hinh cua to
(defvar *ts-gl-chon* nil)        ; (nhom dong-2 ti-le sau c a)
(defvar *ts-gl-nho* nil)         ; ((ma-chi-tiet . sau)...)
(defun ts-gl-tile (st)           ; ti le hinh tren giay
  (let ((v (ts-goi "SD-AM-VIEW-STRUCT-SCALE" st)))
    (cond ((numberp v) v) ((stringp v) (let ((p (position #\: v))) (if p (/ (ts-nh-so (subseq v 0 p)) (max 0.0001 (ts-nh-so (subseq v (+ p 1))))) (ts-nh-so v)))) (t nil))))
(defun ts-gl-chu-hinh (v st)
  (let* ((vs (sd-am-view-struct-view-set st)) (o (or (if vs (ts-kt-first (sd-am-view-set-struct-owner (sd-am-inq-view-set vs))) nil) (ts-kt-first (sd-am-view-struct-parts-3d st))))) (if (stringp o) nil o)))
(defun ts-gl-san ()
  (setq *ts-gl-v* nil *ts-gl-chon* nil *ts-gl-nho* nil)
  (if (null (sd-am-inq-curr-sheet)) (ts-vn "Hãy mở một tờ bản vẽ trước")
    (progn
      (dolist (v (sd-am-sheet-struct-views (sd-am-inq-sheet (sd-am-inq-curr-sheet))))
        (let* ((st (sd-am-inq-view v)) (c (if st (sd-am-view-struct-corners st) nil)))
          (when c (push (list (list (gpnt2d_x (first c)) (gpnt2d_y (first c)) (gpnt2d_x (second c)) (gpnt2d_y (second c))) (or (ts-gl-tile st) 1) (ts-gl-chu-hinh v st) (ts-goi "SD-AM-VIEW-STRUCT-DIR" st)) *ts-gl-v*))))
      (cond ((null *ts-gl-v*) (ts-vn "Tờ này chưa có hình chiếu")) ((not (ts-ve-net)) (ts-vn "Creo không đọc được hình trên tờ này")) (t nil)))))
(defun ts-gl-sau (o)             ; do sau moi lo cua chi tiet, nhin tu moi huong
  (if (or (null o) (not (sd-inq-part-p o))) nil
    (let ((co (assoc (sd-inq-obj-contents-sysid o) *ts-gl-nho* :test #'equal)))
      (if co (cdr co)
        (let ((r nil) (huong nil))
          (ts-ve-xet o)
          (dolist (a (first *ts-ve-3d*))
            (let ((h (sd-cylinder-axis-dir (first a)))) (when (and (fourth a) (not (find-if #'(lambda (x) (> (abs (sd-vec-scalar-product x h)) 0.9999)) huong))) (push h huong))))
          (when (< (third *ts-ve-3d*) 1) (dolist (h huong)
            (dolist (k '(1 -1))
              (dolist (x (ts-ve-sau (first *ts-ve-3d*) (sd-vec-scale h k) (second *ts-ve-3d*) (third *ts-ve-3d*) (fourth *ts-ve-3d*)))
                (let ((g (find-if #'(lambda (y) (< (abs (- (first y) (first x))) 0.01)) r)))
                  (cond ((equal (second x) "") nil) ((null g) (push (list (first x) (second x)) r)) ((not (equal (second g) (second x))) (setf (second g) ""))))))))
          (push (cons (sd-inq-obj-contents-sysid o) r) *ts-gl-nho*)
          r)))))
(defun ts-gl-hinh-o (x y)        ; hinh nho nhat chua diem
  (let ((r nil) (k 0))
    (dolist (v *ts-gl-v*) (let* ((h (first v)) (d (* (- (third h) (first h)) (- (fourth h) (second h))))) (when (and (<= (- (first h) 0.5) x (+ (third h) 0.5)) (<= (- (second h) 0.5) y (+ (fourth h) 0.5)) (or (null r) (< d k))) (setq r v k d))))
    r))
(defun ts-gl-mo-ta (g d s sau)   ; "8 x M5" hoac "8 x O 5.5 Thong, O 10 Sau 5.5"
  (format nil "~A~A~A~A" (if (eq (first (first g)) :ren) "M " (ts-vn "Ø ")) (second (first g)) (ts-ve-chu-lo g s sau) (if d (concatenate 'string ", " d) "")))
(defun ts-gl-bam (x y)           ; chon lo gan cho bam nhat; tra ve chuoi hien tren hop thoai
  (let ((c nil) (k 0))
    (setq *ts-gl-chon* nil)
    (dolist (q (remove-if-not #'(lambda (q) (ts-gl-hinh-o (first q) (second q))) *ts-ve-c*)) (let ((d (sqrt (+ (expt (- (first q) x) 2) (expt (- (second q) y) 2))))) (when (and (<= d (+ 1.5 (third q))) (or (null c) (< d k))) (setq c q k d))))
    (let ((v (if c (ts-gl-hinh-o (first c) (second c)) nil)))
      (if (null v) (ts-vn "Chưa trúng lỗ, bấm lại")
        (let* ((h (ts-ve-nong (first v) 0.3)) (s (second v)) (sau (ts-gl-sau (third v))) (t1 nil))
          (dolist (gd (ts-ve-gop (ts-ve-trong *ts-ve-c* 1 h) (ts-ve-trong *ts-ve-a* 1 h) s sau))
            (dolist (z (cdr (first gd))) (when (and (< (abs (- (first (first z)) (first c))) 0.02) (< (abs (- (second (first z)) (second c))) 0.02)) (setq t1 (list (first gd) (second gd) s sau (first z) (second z))))))
          (setq *ts-gl-chon* t1)
          (if t1 (format nil "~D ~A ~A" (length (cdr (first t1))) (ts-vn "lỗ") (ts-gl-mo-ta (first t1) (second t1) s sau)) (ts-vn "Chưa trúng lỗ, bấm lại")))))))
(defun ts-gl-dat (x y)
  (if (null *ts-gl-chon*) (ts-vn "Hãy bấm vào lỗ trước")
    (let ((l *ts-gl-chon*) (cu (ts-goi "SD-GET-SETTING-VALUE" *ts-ve-huong-chu*)) (ok nil))
      (when cu (ts-ve-chu-ngang :horizontal))
      (setq ok (ts-ve-lo-ghi (first l) (second l) (third l) (fourth l) (fifth l) (sixth l) x y))
      (when cu (ts-ve-chu-ngang cu))
      (setq *ts-gl-chon* nil)
      (if ok (ts-vn "Đã ghi. Bấm lỗ tiếp theo") (format nil "~A ~A" (ts-vn "Creo không ghi được.") (or (ts-k2-loi) ""))))))
(sd-defdialog 'ts_ghi_lo :dialog-title (ts-vn "TKC Ghi lỗ") :toolbox-button nil
  :variables `((LO_1 :value-type :docupntcnp :title ,(ts-vn "Lỗ") :prompt-text ,(ts-vn "Bấm vào lỗ cần ghi. Lỗ hạ bậc được ghi chung một cụm")
                     :after-input (setq gl_tt (ts-gl-bam (ts-sv-toa lo_1 "X") (ts-sv-toa lo_1 "Y"))) :next-variable (if *ts-gl-chon* 'cho_1 'lo_1))
               (CHO_1 :value-type :docupntcnp :title ,(ts-vn "Chỗ đặt chữ") :prompt-text ,(ts-vn "Bấm chỗ đặt chữ")
                      :after-input (setq gl_tt (ts-gl-dat (ts-sv-toa cho_1 "X") (ts-sv-toa cho_1 "Y"))) :next-variable 'lo_1)
               (GL_TT :value-type :display-only :initial-value "" :title ,(ts-vn "Tình trạng")))
  :after-initialization '(let ((e (ts-gl-san))) (when e (setq gl_tt e)))
  :prompt-variable 'lo_1
  :ok-action '(ts-bom-gui "REDRAW"))
;; ---- Bang lo: moi loai lo mot dong, ky hieu A B C ghi canh lo. Ve trong mot sketch rieng de xoa, doi cho de dang
(defvar *ts-bl-r* nil) (setq *ts-bl-r* 6) ; cao mot dong
(defun ts-bl-hat (as h s)        ; lo hat dau: hai nua vong tron cung co quay lung vao nhau: ((rong dai x y)...)
  (let ((l (remove-if-not #'(lambda (a) (< (abs (- (sqrt (+ (expt (- (sixth a) (fourth a)) 2) (expt (- (seventh a) (fifth a)) 2))) (* 2 (third a)))) 0.03)) as)) (r nil))
    (loop
      (when (null l) (return))
      (let* ((a (first l)) (dx (- (sixth a) (fourth a))) (dy (- (seventh a) (fifth a))) (b nil) (k 0))
        (setq l (rest l))
        (dolist (q l)
          (let* ((x (- (first q) (first a))) (y (- (second q) (second a))) (d (sqrt (+ (* x x) (* y y)))))
            (when (and (> d 0.02) (< (abs (- (third q) (third a))) 0.01) (< (abs (/ (+ (* x dx) (* y dy)) (* d 2 (third a)))) 0.01) (or (null b) (< d k))) (setq b q k d))))
        (when b
          (setq l (remove b l :test #'eq))
          (when (< (+ k (* 2 (third a))) (* 0.9 (max (- (third h) (first h)) (- (fourth h) (second h)))))
            (push (list (/ (* 2 (third a)) s) (/ (+ k (* 2 (third a))) s) (/ (+ (first a) (first b)) 2) (/ (+ (second a) (second b)) 2)) r)))))
    r))
(defun ts-bl-them (l loai chu q) ; them mot lo q = (x y s goc-x goc-y r) vao bang
  (let ((g (find-if #'(lambda (x) (and (equal (first x) loai) (equal (second x) chu))) l)))
    (if g (progn (setf (cddr g) (append (cddr g) (list q))) l) (append l (list (list loai chu q))))))
(defun ts-bl-gom ()              ; ((loai kich-thuoc lo...)...)
  (let ((l nil) (huong nil))
    ;; hinh nhieu lo xet truoc; hai hinh nhin nguoc chieu nhau thi chi lay mot
    (dolist (v (sort (copy-list *ts-gl-v*) #'(lambda (a b) (> (length (ts-ve-trong *ts-ve-c* 1 (ts-ve-nong (first a) 0.3))) (length (ts-ve-trong *ts-ve-c* 1 (ts-ve-nong (first b) 0.3)))))))
      (let* ((h (ts-ve-nong (first v) 0.3)) (s (second v)) (cs (ts-ve-trong *ts-ve-c* 1 h)) (as (ts-ve-trong *ts-ve-a* 1 h)) (ls (ts-ve-trong *ts-ve-l* 2 h)) (sau (ts-gl-sau (third v))) (d (fourth v)) (gx nil) (gy nil))
        (unless (or (null ls) (and d (find-if #'(lambda (x) (> (abs (sd-vec-scalar-product x d)) 0.999)) huong)))
          (dolist (q ls) (setq gx (if gx (min gx (first q) (third q)) (min (first q) (third q))) gy (if gy (min gy (second q) (fourth q)) (min (second q) (fourth q)))))
          (when (and d cs) (push d huong))
          (dolist (gd (ts-ve-gop cs as s sau))
            (let* ((g (first gd)) (ren (eq (first (first g)) :ren)) (r (third (first (second g)))) (loai (cond (ren (ts-vn "Ren")) ((second gd) (ts-vn "Hạ bậc")) (t (ts-vn "Lỗ trơn"))))
                   (chu (format nil "~A~A~A~A" (if ren "M" (ts-vn "Ø ")) (second (first g)) (ts-ve-chu-r r s sau) (if (second gd) (concatenate 'string ", " (second gd)) ""))))
              (dolist (z (cdr g)) (setq l (ts-bl-them l loai chu (list (first (first z)) (second (first z)) s gx gy (third (or (second z) (first z)))))))))
          (dolist (z (ts-bl-hat as h s)) (setq l (ts-bl-them l (ts-vn "Hạt đậu") (format nil "~A x ~A" (ts-ve-tron (first z)) (ts-ve-tron (second z))) (list (third z) (fourth z) s gx gy (/ (* s (first z)) 2))))))))
    l))
(defvar *ts-bl-o* nil)           ; duong dan sketch cua bang tren to nay
(defun ts-bl-net (l) (ts-goi "SD-AM-CREATE-GEO-STRAIGHT" :2pos (mapcar #'(lambda (p) (ts-ve-d2 (first p) (second p))) l) :owner_type :sketch :owner *ts-bl-o*))
(defun ts-bl-chu (x y c) (ts-goi "SD-AM-CREATE-TEXT" :text c :position (ts-ve-d2 x y) :owner_type :sketch :owner *ts-bl-o*))
(defun ts-bl-bang (x y cot dong) ; ve mot bang, goc tren trai (x y); cot: be rong; dong: ds cac dong, moi dong la ds chu
  (let* ((n (length dong)) (w (apply #'+ cot)) (h *ts-bl-r*) (p nil) (k x))
    (dotimes (i (+ n 1)) (setq p (list* (list x (- y (* i h))) (list (+ x w) (- y (* i h))) p)))
    (dolist (c (cons 0 cot)) (setq k (+ k c) p (list* (list k y) (list k (- y (* n h))) p)))
    (ts-bl-net p)
    (let ((ty (- y (* 0.72 h))))
      (dolist (d dong)
        (let ((tx x)) (mapc #'(lambda (c w) (unless (equal c "") (ts-bl-chu (+ tx 1.5) ty c)) (setq tx (+ tx w))) d cot))
        (setq ty (- ty h))))))
(defun ts-bl-ky (i) (if (< i 26) (string (code-char (+ 65 i))) (format nil "~A~A" (string (code-char (+ 64 (floor i 26)))) (string (code-char (+ 65 (mod i 26)))))))
(defvar *ts-bl-s* nil)
(defun ts-bl-xoa (ten)           ; bang cu tren to nay
  (dolist (k (ts-goi "SD-AM-SHEET-STRUCT-SKETCHES" (sd-am-inq-sheet (sd-am-inq-curr-sheet))))
    (when (equal (format nil "~A" (sd-am-inq-name k)) ten) (setq *ts-bl-s* k) (let ((c (find-symbol "AM_MULTI_SKETCH_DELETE" "DOCU"))) (when c (eval (list 'sd-call-cmds (list c '*ts-bl-s*) :failure nil)))))))
(defun ts-bl-ten (toado) (if toado "TKC_BANG_LO_XY" "TKC_BANG_LO"))
(defun ts-bl-tim (toado) (find-if #'(lambda (k) (equal (format nil "~A" (sd-am-inq-name k)) (ts-bl-ten toado))) (ts-goi "SD-AM-SHEET-STRUCT-SKETCHES" (sd-am-inq-sheet (sd-am-inq-curr-sheet)))))
(defun ts-bl-goc (k)            ; goc tren trai cua bang dang co, ke ca khi da doi cho
  (let* ((st (ts-goi "SD-AM-INQ-SHEET" k)) (c (if st (sd-am-sheet-struct-corners st) nil))) (if c (list (+ (min (gpnt2d_x (first c)) (gpnt2d_x (second c))) 0.125) (- (max (gpnt2d_y (first c)) (gpnt2d_y (second c))) 0.125)) nil)))
(defun ts-bl-mo (ten x y)       ; tao sketch moi, cac net sau do nam trong no
  (setq *ts-bl-o* (format nil "~A/~A" (sd-am-inq-curr-sheet-name) ten))
  (ts-goi "SD-AM-CREATE-SKETCH" :name ten :position (ts-ve-d2 x y) :owner_type :current-sheet))
(defun ts-bl-ve (x y toado)      ; tra ve chuoi bao
  (let ((e (ts-gl-san)) (l nil) (i -1) (dong nil) (diem nil) (ten (ts-bl-ten toado)) (w 0) (rong 0))
    (if e e
      (progn
        (setq l (ts-bl-gom))
        (if (null l) (ts-vn "Không thấy lỗ nào trên các hình của tờ này.")
          (progn
            (ts-bl-xoa (ts-bl-ten t)) (ts-bl-xoa (ts-bl-ten nil)) (ts-bl-xoa "TKC_BANG_LO_KH")
            (ts-bl-mo "TKC_BANG_LO_KH" x y)
            (dolist (g l)
              (setq i (+ i 1) w (max w (length (second g))))
              (push (list (ts-bl-ky i) (first g) (second g) (format nil "~D" (length (cddr g)))) dong)
              (let ((k 0))
                (dolist (q (sort (copy-list (cddr g)) #'(lambda (a b) (if (< (abs (- (first a) (first b))) 0.02) (< (second a) (second b)) (< (first a) (first b))))))
                  (setq k (+ k 1))
                  (let ((ky (if (and toado (> (length (cddr g)) 1)) (format nil "~A~D" (ts-bl-ky i) k) (ts-bl-ky i))))
                    (ts-bl-chu (+ (first q) (* 0.75 (sixth q)) 0.4) (+ (second q) (* 0.75 (sixth q)) 0.4) ky)
                    (push (list ky (ts-ve-tron (/ (- (first q) (fourth q)) (third q))) (ts-ve-tron (/ (- (second q) (fifth q)) (third q)))) diem)))))
            (ts-bl-mo ten x y)
            (setq rong (max 34 (* 2.1 w)))
            (ts-bl-bang x y (list 12 20 rong 10) (cons (list (ts-vn "KH") (ts-vn "Loại lỗ") (ts-vn "Kích thước") "SL") (nreverse dong)))
            (when toado
              (let ((b nil) (n 0) (tx x) (ty (- y (* *ts-bl-r* (+ 2 (length l))))) (so (max (+ 1 (length l)) (ceiling (length diem) 4))))
                (dolist (d (nreverse diem))
                  (push d b) (setq n (+ n 1))
                  (when (>= n so) (ts-bl-bang tx ty '(12 14 14) (cons (list (ts-vn "KH") "X" "Y") (reverse b))) (setq b nil n 0 tx (+ tx 42))))
                (when b (ts-bl-bang tx ty '(12 14 14) (cons (list (ts-vn "KH") "X" "Y") (reverse b))))))
            (ts-bom-gui "REDRAW")
            (ts-bom-ghi "ve: bang lo" (length l) "loai" (length diem) (or (ts-k2-loi) ""))
            nil))))))
(sd-defdialog 'ts_bang_lo :dialog-title (ts-vn "TKC Bảng lỗ") :toolbox-button nil
  :variables `((BL_TD :value-type :boolean :initial-value nil :title ,(ts-vn "Thêm bảng toạ độ X,Y"))
               (BL_CHO :value-type :docupntcnp :title ,(ts-vn "Chỗ đặt") :prompt-text ,(ts-vn "Bấm góc trên bên trái của bảng")))
  :prompt-variable 'bl_cho
  :ok-action '(let ((e (ts-bl-ve (ts-sv-toa bl_cho "X") (ts-sv-toa bl_cho "Y") bl_td))) (when e (ts-bao e))))
(push :banglo *ts-them*)
;; ---- Cap nhat ghi lo: sau khi sua lo ben 3D, ghi lai so luong, Thong / Sau, dong lo bac cho moi chu ghi lo da co tren to, giu nguyen cho dat
(defvar *ts-cn-d* nil) (defvar *ts-cn-q* nil)
(defun ts-cn-doc (f)             ; ((chu-x chu-y tam-x tam-y gia-tri)...)
  (let ((l nil) (r nil) (a nil))
    (when (probe-file f)
      (with-open-file (s f :direction :input)
        (loop (setq l (read-line s nil nil)) (when (null l) (return))
              (setq a (ts-sv-tach (string-right-trim (list (code-char 13)) l) #\|))
              (when (and (>= (length a) 5) (search "G" (first a)))
                (let ((c (ts-sv-diem (second a))) (p (ts-sv-diem (third a))) (q (ts-sv-diem (fourth a))))
                  (push (list (first c) (second c) (/ (+ (first p) (first q)) 2) (/ (+ (second p) (second q)) 2) (ts-sv-so (fifth a))) r))))))
    (nreverse r)))
(defun ts-cn-dung-p (d v) (and d (search "DIAM" (format nil "~A" (ts-goi "SD-AM-INQ-DIM-TYPE" d))) (let ((k (ts-goi "SD-AM-INQ-DIM-VALUE" d))) (and (numberp k) (< (abs (- k v)) 0.02)))))
(defun ts-cn-chon (x y tx ty v)  ; kich thuoc lo co chu tai (x y), tam lo (tx ty), dang ghi v. Chu nam sat kich thuoc khac thi do quanh
  (let ((l (list (list x y))) (d nil))
    (dolist (k '((0 1.5) (0 -1.5) (3 0) (-3 0) (3 1.5) (-3 1.5) (3 -1.5) (-3 -1.5) (0 3) (0 -3) (6 0) (-6 0) (6 1.5) (-6 1.5) (6 -1.5) (-6 -1.5))) (push (list (+ x (first k)) (+ y (second k))) l))
    (dolist (k '(0.5 0.7 0.35 0.85)) (push (list (+ tx (* k (- x tx))) (+ ty (* k (- y ty)))) l))
    (dolist (p (nreverse l) nil)
      (setq *ts-cn-q* (ts-ve-p (first p) (second p)))
      (let ((r (sd-call-cmds (get_selection :focus_type *sd-anno-dimension-seltype* :select *ts-cn-q*) :failure nil)))
        (setq d (if (listp r) (first r) r))
        (when (ts-cn-dung-p d v) (return d))))))
(defun ts-cn-cat (c) (let ((k (position-if-not #'(lambda (x) (or (digit-char-p x) (member x '(#\- #\Space)))) c))) (string-trim " " (if k (subseq c k) "")))) ; "4-M" -> "M"
(defun ts-cn-chu (l)             ; (dau sau dong-duoi) phai ghi cho nhom l
  (let* ((g (first l)) (n (length (cdr g)))) (list (if (> n 1) (format nil "~D-" n) "") (ts-ve-chu-r (third (first (second g))) (third l) (fourth l)) (or (second l) ""))))
(defvar *ts-cn-a* nil) (defvar *ts-cn-b* nil) (defvar *ts-cn-c* nil)
(defun ts-cn-xoa (d) (let ((c (find-symbol "AM_DELETE" "DOCU"))) (setq *ts-cn-d* d) (when c (eval (list 'sd-call-cmds (list c '*ts-cn-d*) :failure nil)))))
(defvar *ts-cn-t* nil) (defvar *ts-cn-i* 0)
(defun ts-cn-tru (o)             ; moi lo tru cua chi tiet: (r huong tam)
  (if (or (null o) (not (sd-inq-part-p o))) nil
    (let ((co (assoc (sd-inq-obj-contents-sysid o) *ts-cn-t* :test #'equal)))
      (if co (cdr co)
        (progn (ts-ve-xet o)
          (let ((l nil)) (dolist (a (first *ts-ve-3d*)) (when (fourth a) (push (list (sd-cylinder-radius (first a)) (sd-cylinder-axis-dir (first a)) (sd-cylinder-center (first a))) l)))
            (push (cons (sd-inq-obj-contents-sysid o) l) *ts-cn-t*) l))))))
(defun ts-cn-truc-p (a b)        ; hai tru cung truc
  (let* ((h (sd-vec-subtract (third b) (third a))) (k (sd-vec-scalar-product h (second a))))
    (and (> (abs (sd-vec-scalar-product (second a) (second b))) 0.9999) (< (sd-vec-length (sd-vec-subtract h (sd-vec-scale (second a) k))) 0.02))))
(defun ts-cn-cu-p (l)            ; vong tron duoc ghi la vet cua lo cu: ben 3D khong con du lo co cac duong kinh nay cung truc
  (let* ((c (fifth l)) (s (third l)) (v (ts-gl-hinh-o (first c) (second c))) (t3 (if v (ts-cn-tru (third v)) nil)) (n (length (cdr (first l)))) (ngoai nil) (dem 0))
    (if (null t3) nil
      (progn
        (dolist (q *ts-ve-c*)
          (when (and (< (abs (- (first q) (first c))) 0.02) (< (abs (- (second q) (second c))) 0.02) (> (third q) (* 1.02 (third c))) (find-if #'(lambda (x) (< (abs (- (first x) (/ (third q) s))) 0.02)) t3))
            (push (/ (third q) s) ngoai)))
        (dolist (x t3)
          (when (and (< (abs (- (first x) (/ (third c) s))) 0.02)
                     (every #'(lambda (r) (find-if #'(lambda (y) (and (< (abs (- (first y) r)) 0.02) (ts-cn-truc-p x y))) t3)) ngoai))
            (setq dem (+ dem 1))))
        (and ngoai (< dem n))))))
(defun ts-cn-mot (g l)           ; g: chu dang co, l: nhom lo that. Tra ve :giu :sua :bo (da xoa, phai ghi lai) hoac nil
  (let* ((d (ts-cn-chon (first g) (second g) (third g) (fourth g) (fifth g))) (c (ts-cn-chu l)) (f (if d (ts-goi "SD-AM-INQ-DIM-FIX-TEXTS" d) nil))
         (ren (eq (first (first (first l))) :ren)) (k (* 2 (/ (third (or (sixth l) (fifth l))) (third l)))))
    (if (null f) nil
      (let* ((a (or (ts-goi "SD-AM-DIM-FIX-TEXTS-STRUCT-PREFIX" f) "")) (b (or (ts-goi "SD-AM-DIM-FIX-TEXTS-STRUCT-POSTFIX" f) "")) (e (or (ts-goi "SD-AM-DIM-FIX-TEXTS-STRUCT-SUBFIX" f) "")) (kieu (ts-cn-cat a)) (cu-ren (if (search "M" kieu) t nil)))
        (setq *ts-cn-d* d *ts-cn-a* (concatenate 'string (first c) kieu) *ts-cn-b* (second c) *ts-cn-c* (third c))
        (cond ((or (not (eq ren cu-ren)) (> (abs (- k (fifth g))) 0.02) (/= (count (code-char 216) e) (count (code-char 216) *ts-cn-c*)) (and (= *ts-cn-i* 0) (ts-cn-cu-p l))) (ts-cn-xoa d) :bo)
              ((and (equal (string-trim " " a) *ts-cn-a*) (or (string-equal (string-trim " " b) (string-trim " " *ts-cn-b*)) (and ren (equal *ts-cn-b* ""))) (equal (string-trim " " e) (string-trim " " *ts-cn-c*))) :giu)
              ((sd-call-cmds (am_dim_props :dim_list *ts-cn-d* :dim_prefix *ts-cn-a* :dim_postfix *ts-cn-b* :dim_subfix *ts-cn-c*) :success t :failure nil) :sua)
              (t nil))))))
(defun ts-cn-trung (x y)         ; nhom lo co tam (x y), nil neu khong con lo o do
  (ts-gl-bam x y)
  (let* ((l *ts-gl-chon*) (c (if l (fifth l) nil))) (if (and c (< (+ (abs (- (first c) x)) (abs (- (second c) y))) 0.3)) l nil)))
(defun ts-cn-moi () (setq *ts-cn-t* nil) (sd-call-cmds (am_view_update :update_one_sheet (sd-am-inq-curr-sheet)) :failure nil) (ts-gl-san))
(defun ts-cn-luot ()             ; mot luot: (sua giu khong-khop da-xoa tam-co-chu)
  (let ((sua 0) (giu 0) (mat 0) (bo nil) (co nil))
    (when (probe-file "@DIR@/ve_ghi.txt") (delete-file "@DIR@/ve_ghi.txt"))
    (ts-bom-gui "Tkc_ve_ghi" (ts-sv-q "@DIR@/ve_ghi.txt"))
    (dolist (g (ts-cn-doc "@DIR@/ve_ghi.txt"))
      (let* ((l (ts-cn-trung (third g) (fourth g))) (r (if l (ts-cn-mot g l) nil)))
        (when l (push (list (third g) (fourth g)) co))
        (case r (:giu (setq giu (+ giu 1))) (:sua (setq sua (+ sua 1))) (:bo (push g bo)) (t (setq mat (+ mat 1))))))
    (list sua giu mat bo co)))
(defun ts-cn-lam ()              ; tra ve (sua giu khong-khop nhom-chua-ghi) hoac cau bao
  (let ((e (ts-cn-moi)) (sua 0) (tong 0) (thieu 0) (r nil) (cu (ts-goi "SD-GET-SETTING-VALUE" *ts-ve-huong-chu*)))
    (if e e
      (progn
        (when cu (ts-ve-chu-ngang :horizontal))
        ;; xoa chu cu lam mat vong tron cu con sot, nen phai doc lai; toi da 4 luot
        (dotimes (i 4)
          (setq *ts-cn-i* i r (ts-cn-luot))
          (when (= i 0) (setq tong (+ (first r) (second r) (length (fourth r)))))
          (setq sua (+ sua (first r) (length (fourth r))))
          (when (fourth r)
            (ts-cn-moi)
            (dolist (g (reverse (fourth r)))
              (let ((l (ts-cn-trung (third g) (fourth g))))
                (when l (ts-ve-lo-ghi (first l) (second l) (third l) (fourth l) (fifth l) (sixth l) (first g) (second g))))))
          (when (and (= 0 (first r)) (null (fourth r))) (return)))
        (when cu (ts-ve-chu-ngang cu))
        (setq *ts-gl-chon* nil)
        ;; hinh da co chu ghi ma con nhom lo chua ghi
        (dolist (v *ts-gl-v*)
          (let ((h (ts-ve-nong (first v) 0.3)))
            (when (find-if #'(lambda (c) (eq (ts-gl-hinh-o (first c) (second c)) v)) (fifth r))
              (dolist (gd (ts-ve-gop (ts-ve-trong *ts-ve-c* 1 h) (ts-ve-trong *ts-ve-a* 1 h) (second v) (ts-gl-sau (third v))))
                (unless (find-if #'(lambda (z) (find-if #'(lambda (c) (< (+ (abs (- (first c) (first (first z)))) (abs (- (second c) (second (first z))))) 0.05)) (fifth r))) (cdr (first gd))) (setq thieu (+ thieu 1)))))))
        (setq sua (min sua tong))
        (list sua (- tong sua) (third r) thieu)))))
(defun ts-cn-bang () (dolist (x '(t nil)) (let ((k (ts-bl-tim x))) (when k (let ((g (ts-bl-goc k))) (when g (ts-bl-ve (first g) (second g) x) (return t)))))))
(defun ts-cn-bao ()              ; nut "Cap nhat lo"
  (if (null (sd-am-inq-curr-sheet)) (ts-bao (ts-vn "Hãy mở một tờ bản vẽ trước"))
    (let* ((r (ts-cn-lam)) (b (if (listp r) (ts-cn-bang) nil)))
      (ts-bom-gui "REDRAW")
      (ts-bom-ghi "ve: cap nhat lo" r b)
      (if (not (listp r)) (ts-bao r)
        (ts-bao (concatenate 'string
          (if (= 0 (+ (first r) (second r) (third r))) (ts-vn "Tờ này chưa có chữ ghi lỗ nào.") (format nil "~A ~D, ~A ~D." (ts-vn "Chữ ghi lỗ đã sửa:") (first r) (ts-vn "vốn đã đúng:") (second r)))
          (if b (ts-vn " Bảng lỗ đã vẽ lại.") "")
          (if (> (third r) 0) (format nil " ~D ~A" (third r) (ts-vn "chữ không khớp lỗ nào, hãy tự xem lại.")) "")
          (if (> (fourth r) 0) (format nil " ~A ~D ~A" (ts-vn "Còn") (fourth r) (ts-vn "loại lỗ chưa ghi, bấm Ghi lỗ để thêm.")) "")))))))
(sd-defdialog 'ts_cap_lo :dialog-title (ts-vn "TKC Cập nhật lỗ") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để cập nhật"))) :ok-action '(ts-cn-bao))
(push :cn *ts-them*)
(push :ve *ts-them*)
