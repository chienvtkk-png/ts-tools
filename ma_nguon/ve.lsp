;; ts_ve.lsp - tao ban ve chi tiet ngay tu ban tong: to moi, hinh chieu, khung ten, kich thuoc co ban. Nap tu ts_tab.lsp, sau ts_so.lsp.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors, loop for.
;; Moi lenh cua Creo o day chi chay duoc trong ok-action cua hop thoai.
(in-package :ts-tools)
(use-package :oli)

(defvar *ts-ve-c* nil)           ; vong tron: (x y r)
(defvar *ts-ve-a* nil)           ; cung: (x y r x1 y1 x2 y2)
(defvar *ts-ve-l* nil)           ; net thang: (x1 y1 x2 y2)
(defvar *ts-ve-chon* nil)        ; (ma so) chi tiet da bam
(defvar *ts-ve-dong* nil)        ; cac duong giong toa do da ve: (x1 y1 x2 y2)
(defvar *ts-ve-chu* nil)         ; cac chu duong kinh da dat: (x1 y1 x2 y2)
(defvar *ts-ve-dem* 0)           ; so kich thuoc da ghi
(defvar *ts-ve-hong* 0)          ; so kich thuoc Creo khong nhan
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
;; do sau lo theo huong nhin n: ((ban-kinh chu)...). Chi ghi khi chac chan la lo: lo thong suot, hoac lo bac (phan to o mat truoc)
(defun ts-ve-sau (tru n pts dem)
  (let ((b0 nil) (b1 0) (l nil) (r nil))
    (dolist (p pts) (let ((k (sd-vec-scalar-product p n))) (if b0 (setq b0 (min b0 k) b1 (max b1 k)) (setq b0 k b1 k))))
    (dolist (a tru)
      (when (and (fourth a) (> (abs (sd-vec-scalar-product (sd-cylinder-axis-dir (first a)) n)) 0.9999))
        (let ((x (sd-vec-scalar-product (fourth a) n)) (y (sd-vec-scalar-product (fifth a) n)) (q (second a)))
          (push (list (third a) (+ (min x y) dem) (- (max x y) dem) (sd-vec-subtract q (sd-vec-scale n (sd-vec-scalar-product q n)))) l))))
    (dolist (c l)
      (let* ((tren (< (- b1 (third c)) 0.05)) (day (< (- (second c) b0) 0.05))
             (to-hon (find-if #'(lambda (d) (and (> (first d) (+ (first c) 0.2)) (< (- b1 (third d)) 0.05) (< (sd-vec-length (sd-vec-subtract (fourth c) (fourth d))) 0.01))) l))
             (nho-hon (find-if #'(lambda (d) (and (< (first d) (- (first c) 0.2)) (< (sd-vec-length (sd-vec-subtract (fourth c) (fourth d))) 0.01))) l))
             (chu (cond ((and tren day) (ts-vn " Thông")) ((and to-hon day) (ts-vn " Thông")) ((and tren (not day) nho-hon) (format nil "~A~A" (ts-vn " Sâu ") (ts-ve-tron (- b1 (second c))))) (t "")))
             (g (find-if #'(lambda (x) (< (abs (- (first x) (first c))) 0.01)) r)))
        (cond ((null g) (push (list (first c) chu) r)) ((not (equal (second g) chu)) (setf (second g) "")))))
    r))
;; tra ve (huong-ra-ngoai huong-len rong cao day (lo o canh ben, lo o tren duoi) do-sau), hai huong dau theo toan may. Mat lon nhat la mat chinh, canh dai nam ngang
(defun ts-ve-xet (o)
  (if (not (sd-inq-part-p o))
      (let* ((p (ts-ve-hop8 o)) (x (make-gpnt3d :x 1 :y 0 :z 0)) (y (make-gpnt3d :x 0 :y 1 :z 0)) (z (make-gpnt3d :x 0 :y 0 :z 1)) (a (ts-ve-dai p x)) (b (ts-ve-dai p y)))
        (if (>= a b) (list (sd-vec-scale y -1) z a (ts-ve-dai p z) b '(nil nil) nil) (list x z b (ts-ve-dai p z) a '(nil nil) nil)))
    (let ((l nil) (tru nil) (pts nil) (dem 9) (n nil) (u nil) (v nil) (tr 0) (phieu 0) (ket nil))
      (dolist (e (ts-ve-chon-loai o *sd-edge-3d-seltype*))
        (let ((g (sd-inq-edge-geo e))) (when g (push (sd-edge-start-pnt g) pts) (push (sd-edge-end-pnt g) pts))))
      (dolist (f (ts-ve-chon-loai o *sd-plane-seltype*))
        (let ((g (sd-inq-face-geo f)) (h (sd-inq-geo-props f)))
          (when (and g (sd-plane-p h))
            ;; hop bao cua mat rong hon mat that mot chut, do phan thua do
            (when (> (max (abs (gpnt3d_x (sd-plane-normal h))) (abs (gpnt3d_y (sd-plane-normal h))) (abs (gpnt3d_z (sd-plane-normal h)))) 0.99999) (setq dem (min dem (/ (abs (sd-vec-scalar-product (sd-vec-subtract (sd-face-ur-pnt g) (sd-face-ll-pnt g)) (sd-plane-normal h))) 2))))
            (setq l (ts-ve-cong l (sd-plane-normal h) (abs (* (- (sd-face-u-end g) (sd-face-u-start g)) (- (sd-face-v-end g) (sd-face-v-start g)))))))))
      (dolist (f (ts-ve-chon-loai o *sd-cylinder-seltype*))
        (let ((g (sd-inq-face-geo f)) (h (sd-inq-geo-props f)))
          (when (and g (sd-cylinder-p h))
            (let* ((r (sd-cylinder-radius h)) (a (sd-cylinder-axis-dir h)) (q (sd-vec-scale (sd-vec-add (sd-face-ll-pnt g) (sd-face-ur-pnt g)) 0.5)))
              (push (if (> (- (sd-face-u-end g) (sd-face-u-start g)) 6.28) (list h q r (sd-face-ll-pnt g) (sd-face-ur-pnt g)) (list h q r)) tru)
              (when (> (- (sd-face-u-end g) (sd-face-u-start g)) 6.28) (let ((w (ts-ve-vuong a)))
                (dolist (k (list r (- r))) (push (sd-vec-add q (sd-vec-scale w k)) pts) (push (sd-vec-add q (sd-vec-scale (sd-vec-cross-product a w) k)) pts))))
              (let ((s (* (abs (- (sd-face-u-end g) (sd-face-u-start g))) r (abs (- (sd-face-v-end g) (sd-face-v-start g))))))
                (when (> s tr) (setq tr s ket (list a r))))))))
      (setq l (sort l #'(lambda (a b) (> (second a) (second b)))))
      (cond
       ;; hinh tron xoay: mat tru lon hon moi mat phang. Truc nam ngang
       ((and ket (or (null l) (> tr (second (first l)))))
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
          (list (ts-ve-huong-g o n) (ts-ve-huong-g o u) w h (ts-ve-dai pts n) (if ket (list nil nil) (list (co r) (co u)))
                (if (and (null ket) (< dem 1)) (ts-ve-sau tru n pts dem) nil)))))))

;; ---- chon ti le va kho giay. Khung cong ty: A3 420x297, A4 297x210, khung ten goc duoi phai 145x37
(defvar *ts-ve-tl* '((2 "2:1") (1 "1:1") (1/2 "1:2") (1/3 "1:3") (1/4 "1:4") (1/5 "1:5") (1/6 "1:6") (1/8 "1:8") (1/10 "1:10") (1/15 "1:15") (1/20 "1:20") (1/30 "1:30") (1/50 "1:50")))
(defvar *ts-ve-lt* 30)           ; cho kich thuoc ben trai
(defvar *ts-ve-lu* 30)           ; cho kich thuoc ben tren
(defvar *ts-ve-ld* 22)           ; cho kich thuoc giua hinh dung va hinh bang o duoi
(defvar *ts-ve-kh* 24)           ; khoang giua hinh dung va hinh canh ben phai
(defvar *ts-ve-lo* 20)           ; cho them khi hinh canh, hinh bang co lo phai ghi kich thuoc
(defun ts-ve-vua-p (w h d s kho co)
  (let ((rong (if (equal kho "A3") 420 297)) (cao (if (equal kho "A3") 297 210)))
    (and (<= (+ *ts-ve-lt* (* s w) *ts-ve-kh* (* s d) 8 (if (first co) *ts-ve-lo* 0)) (- rong 18)) (<= (+ *ts-ve-lu* (* s h) *ts-ve-ld* (* s d) 4 (if (second co) *ts-ve-lo* 0)) (- cao 48)))))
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
(defun ts-ve-tong (ls truc cho)  ; kich thuoc bao mot chieu cua hinh, dat o cho. t neu ghi duoc
  (let* ((d (ts-ve-hai-dau ls truc)) (p1 (if d (ts-ve-mep ls truc (first d)) nil)) (p2 (if d (ts-ve-mep ls truc (second d)) nil)) (g (if d (/ (+ (first d) (second d)) 2) 0)))
    (cond ((or (null p1) (null p2) (< (- (second d) (first d)) 0.1)) nil)
          ((eq truc :x) (ts-ve-ghi am_create_dim_single :horizontal :pick1 p1 :pick2 p2 :pick3 (ts-ve-p g cho)))
          (t (ts-ve-ghi am_create_dim_single :vertical :pick1 p1 :pick2 p2 :pick3 (ts-ve-p cho g))))))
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
;; ghi toa do tu mep nho nhat. goc: vi tri hang dau, chieu: 1 la ra phia tren (ben phai), -1 la xuong duoi (ben trai)
;; diem: ((vi-tri diem-bam vi-tri-kia)...). Tra ve so hang da dung
(defun ts-ve-day (g d l truc goc chieu s)
  (let ((n 0))
    (dolist (x (ts-ve-hang l))
      (when (consp (third x)) (setq x (list (first x) (second x) (if (numberp (first (third x))) (ts-ve-tam (third x) truc chieu) (third x)) (fourth x))))
      (let* ((cho (+ goc (* chieu (+ 9 (* 11 (first x)))))) (v (second x)) (ok nil))
        (setq n (max n (+ 1 (first x))))
        (when (fourth x) (push (if (eq truc :x) (list v cho v (fourth x)) (list cho v (fourth x) v)) *ts-ve-dong*))
        (setq ok (if (eq truc :x) (ts-ve-ghi am_create_dim_coord :horizontal :pick1 g :pick2 (third x) :pick3 (ts-ve-p v cho))
                   (ts-ve-ghi am_create_dim_coord :vertical :pick1 g :pick2 (third x) :pick3 (ts-ve-p cho v))))
        (when (and ok (not (if (eq truc :x) (ts-ve-dung-p v cho (/ (- v d) s)) (ts-ve-dung-p cho v (/ (- v d) s)))))
          (setq *ts-ve-lech* (+ 1 *ts-ve-lech*)) (ts-bom-ghi "ve: LECH" truc v (/ (- v d) s)))))
    n))
;; gom cac vi tri can ghi theo mot truc: lo (tai tam), bac, ranh va mep cuoi. Chia hai phia theo giua hinh khi hai = t
(defun ts-ve-toa-do (ls cs truc goc chieu hai goc2 s)
  (let* ((d (ts-ve-hai-dau ls truc)) (g (if d (ts-ve-mep ls truc (first d)) nil)) (dk (ts-ve-hai-dau ls (if (eq truc :x) :y :x))) (giua (if dk (/ (+ (first dk) (second dk)) 2) 0)) (l nil) (m nil) (n 0))
    (when g
      ;; lo gan phia ghi kich thuoc nhat duoc chon truoc. Bam dinh vong tron (truc x) hoac mep phai (truc y): Creo lay dung tam
      (dolist (c (sort (copy-list cs) #'(lambda (a b) (let ((p (if (eq truc :x) (second a) (first a))) (q (if (eq truc :x) (second b) (first b)))) (if (> chieu 0) (> p q) (< p q))))))
        (let ((v (if (eq truc :x) (first c) (second c))) (k (if (eq truc :x) (second c) (first c))))
          (unless (or (find-if #'(lambda (x) (< (abs (- (first x) v)) 0.02)) l) (< (- v (first d)) 0.05))
            (push (list v c k) l))))
      (dolist (x ls)
        (let ((v (if (eq truc :x) (first x) (second x))) (w (if (eq truc :x) (third x) (fourth x))))
          (when (and (< (abs (- v w)) 0.01) (> (- v (first d)) 0.05) (null (find-if #'(lambda (y) (< (abs (- (first y) v)) 0.02)) l)))
            (push (list v (ts-ve-mep ls truc v)) l))))
      (when (> (length l) 60) (setq l (remove-if-not #'(lambda (x) (< (abs (- (first x) (second d))) 0.05)) l)))
      (when hai (setq m (remove-if-not #'(lambda (x) (and (third x) (< (third x) giua))) l) l (remove-if #'(lambda (x) (and (third x) (< (third x) giua))) l)))
      (when m ; cot duoi: chon lo thap nhat cung vi tri de duong giong ngan
        (setq m (mapcar #'(lambda (x) (let ((c (first (sort (remove-if-not #'(lambda (c) (< (abs (- (first c) (first x))) 0.02)) cs) #'(lambda (a b) (< (second a) (second b))))))) (if c (list (first x) c (second c)) x))) m))
        (ts-ve-day g (first d) m truc goc2 (- chieu) s))
      (setq n (ts-ve-day g (first d) l truc goc chieu s)))
    n))
(defun ts-ve-tron (v) (let ((k (round v))) (if (< (abs (- v k)) 0.02) (format nil "~D" k) (string-right-trim "0" (format nil "~,2F" v)))))
(defun ts-ve-tim-cho (ds dai h ct) ; ds: cac lo cung co ((c a)...), dai: chieu dai chu, h: hop hinh, ct: moi vong tron. Tra ve (lo x y)
  (let ((tot nil) (dem 0))
    (dolist (z ds)
      (setq dem (+ dem 1))
      (when (< dem 25)
        (let* ((c (first z)) (rc (third (or (second z) c))))
          (dolist (g '(0.785 2.356 -0.785 -2.356 0.524 2.618 -0.524 -2.618 1.047 2.094 -1.047 -2.094))
            (dolist (them '(0 8))
              (let* ((l (+ rc dai 4 them)) (x (+ (first c) (* l (cos g)))) (y (+ (second c) (* l (sin g)))) (x0 (+ (first c) (* (+ rc 1) (cos g)))) (y0 (+ (second c) (* (+ rc 1) (sin g)))) (gia (+ (* 0.2 them) (* 0.05 dem))) (seg (list x0 y0 x y)))
                (when (or (null tot) (< gia (first tot)))
                  ;; khong de len vong tron khac
                  (dolist (q ct)
                    (unless (and (< (abs (- (first q) (first c))) 0.02) (< (abs (- (second q) (second c))) 0.02))
                      (when (< (first (ts-sv-kc (first q) (second q) seg)) (+ (third q) 2.5)) (setq gia (+ gia 10)))))
                  (dolist (q *ts-ve-chu*)
                    (when (or (ts-sv-cat x0 y0 x y (first q) (second q) (third q) (fourth q)) (< (min (first (ts-sv-kc x y q)) (first (ts-sv-kc (/ (+ x x0) 2) (/ (+ y y0) 2) q)) (first (ts-sv-kc (third q) (fourth q) seg))) 6)) (setq gia (+ gia 30))))
                  (dolist (q *ts-ve-dong*) (when (ts-sv-cat x0 y0 x y (first q) (second q) (third q) (fourth q)) (setq gia (+ gia 4))))
                  ;; ra ngoai hinh: phia tren va phai con cho trong, trai va duoi la cho cua kich thuoc toa do
                  (when (or (< x (first h)) (< y (second h)) (> y (fourth h))) (setq gia (+ gia 25)))
                  (when (or (> x (third h)) (> y (fourth h))) (setq gia (+ gia 2)) (when (or (> x (+ (third h) 18)) (> y (+ (fourth h) 18))) (setq gia (+ gia 25))))
                  (when (or (null tot) (< gia (first tot))) (setq tot (list gia z x y seg))))))))))
    (when tot (push (fifth tot) *ts-ve-chu*) (list (second tot) (third tot) (fourth tot)))))
(defun ts-ve-lo (cs as s h sau)      ; duong kinh va so luong, moi co ghi mot lan; lo ren ghi M
  (let ((nhom nil))
    (dolist (c cs)
      (let* ((a (find-if #'(lambda (a) (and (< (abs (- (first a) (first c))) 0.02) (< (abs (- (second a) (second c))) 0.02) (> (third a) (* 1.05 (third c))) (< (third a) (* 1.4 (third c))))) as))
             (k (if a (list :ren (ts-ve-tron (/ (* 2 (third a)) s))) (list :tron (ts-ve-tron (/ (* 2 (third c)) s))))) (g (assoc k nhom :test #'equal)))
        (if g (setf (cdr g) (append (cdr g) (list (list c a)))) (setq nhom (append nhom (list (list k (list c a))))))))
    ;; co lon ghi truoc
    (setq nhom (sort nhom #'(lambda (x y) (> (third (first (second x))) (third (first (second y)))))))
    (dolist (g nhom)
      (let* ((n (length (cdr g))) (dau (if (> n 1) (format nil "~D-" n) "")) (ds (if (eq (first (first g)) :ren) "" (or (second (find-if #'(lambda (x) (< (abs (- (first x) (/ (third (first (second g))) s))) 0.01)) sau)) ""))) (o (ts-ve-tim-cho (cdr g) (* 2.4 (+ (if (eq (first (first g)) :ren) 9 1) (length dau) (length ds) (length (second (first g))))) h cs)) (c (first (first o))) (a (second (first o))) (q (ts-ve-p (second o) (third o))))
        ;; lo ren: Creo tu ghi "M8 sau 12" theo ren khai bao trong 3D, chi them so luong
        (cond ((and a (> n 1)) (ts-ve-ghi am_create_dim_diamtr :prefix dau :pick1 (ts-ve-p (- (first a) (* 0.70710678 (third a))) (- (second a) (* 0.70710678 (third a)))) :pick2 q))
              (a (ts-ve-ghi am_create_dim_diamtr :pick1 (ts-ve-p (- (first a) (* 0.70710678 (third a))) (- (second a) (* 0.70710678 (third a)))) :pick2 q))
              ((and (> n 1) (not (equal ds ""))) (ts-ve-ghi am_create_dim_diamtr :prefix (concatenate 'string dau (ts-vn "Ø")) :postfix ds :pick1 (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c)))) :pick2 q))
              ((not (equal ds "")) (ts-ve-ghi am_create_dim_diamtr :postfix ds :pick1 (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c)))) :pick2 q))
              ((> n 1) (ts-ve-ghi am_create_dim_diamtr :prefix (concatenate 'string dau (ts-vn "Ø")) :pick1 (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c)))) :pick2 q))
              (t (ts-ve-ghi am_create_dim_diamtr :pick1 (ts-ve-p (+ (first c) (* 0.70710678 (third c))) (+ (second c) (* 0.70710678 (third c)))) :pick2 q)))))
    (length nhom)))
(defun ts-ve-goc (ls as cs s h)       ; vat mep 45 va bo goc R, moi co ghi mot lan
  (let ((nv nil) (nr nil))
    (dolist (l ls)
      (let ((dx (abs (- (first l) (third l)))) (dy (abs (- (second l) (fourth l)))))
        (when (and (> dx 0.05) (< (abs (- dx dy)) 0.01) (< (/ dx s) 30))
          (let* ((k (ts-ve-tron (/ dx s))) (g (assoc k nv :test #'equal))) (if g (setf (cdr g) (cons l (cdr g))) (push (list k l) nv))))))
    (dolist (a as)
      (unless (find-if #'(lambda (c) (and (< (abs (- (first a) (first c))) 0.02) (< (abs (- (second a) (second c))) 0.02))) cs)
        (let* ((k (ts-ve-tron (/ (third a) s))) (g (assoc k nr :test #'equal))) (if g (setf (cdr g) (cons a (cdr g))) (push (list k a) nr)))))
    (dolist (g nv)
      (let* ((l (first (sort (copy-list (cdr g)) #'(lambda (a b) (> (- (first a) (second a)) (- (first b) (second b))))))) (x (/ (+ (first l) (third l)) 2)) (y (/ (+ (second l) (fourth l)) 2)) (n (length (cdr g))))
        (ts-ve-ghi am_create_dim_chamfer :prefix (if (> n 1) (format nil "~D-C" n) "C") :pick1 (ts-ve-p x y) :pick2 (ts-ve-p (+ x (if (> x (/ (+ (first h) (third h)) 2)) 8 -8)) (+ y (if (> y (/ (+ (second h) (fourth h)) 2)) 8 -8))))))
    (when (< (length nr) 7)
      (dolist (g nr)
        (let* ((a (second g)) (n (length (cdr g))) (g1 (atan (- (fifth a) (second a)) (- (fourth a) (first a)))) (g2 (atan (- (seventh a) (second a)) (- (sixth a) (first a)))) (gm 0))
          (when (< g2 g1) (setq g2 (+ g2 6.2831853)))
          (setq gm (/ (+ g1 g2) 2))
          (let ((p (ts-ve-p (+ (first a) (* (third a) (cos gm))) (+ (second a) (* (third a) (sin gm))))) (q (ts-ve-p (+ (first a) (* (+ 9 (third a)) (cos gm))) (+ (second a) (* (+ 9 (third a)) (sin gm))))))
            (if (> n 1) (ts-ve-ghi am_create_dim_radius :prefix (format nil "~D-R" n) :pick1 p :pick2 q) (ts-ve-ghi am_create_dim_radius :pick1 p :pick2 q))))))))
(defun ts-ve-nong (h k) (list (- (first h) k) (- (second h) k) (+ (third h) k) (+ (fourth h) k)))
(defun ts-ve-kich (hf ht hc s x ct) ; hop hinh dung, bang, canh; ct = t: chi tiet, nil: cum chi ghi kich thuoc bao
  (setq *ts-ve-dong* nil *ts-ve-chu* nil *ts-ve-tam* nil *ts-ve-lech* 0)
  (when (ts-ve-net)
    (flet ((net (h) (ts-ve-trong *ts-ve-l* 2 (ts-ve-nong h 0.3))) (tron (h) (ts-ve-trong *ts-ve-c* 1 (ts-ve-nong h 0.3))) (cung (h) (ts-ve-trong *ts-ve-a* 1 (ts-ve-nong h 0.3))))
      (let ((ls (net hf)) (cs (tron hf)) (as (cung hf)) (lc (net hc)) (cc (tron hc)) (lt (net ht)) (ct2 (tron ht)))
        (ts-bom-ghi "ve: net" (length ls) "tron" (length cs) "cung" (length as) "canh" (length lc) (length cc) "bang" (length lt) (length ct2) "sau" (seventh x))
        (if (null ct)
            (progn (ts-ve-tong ls :x (+ (fourth hf) 10)) (ts-ve-tong ls :y (- (first hf) 10)))
          (progn
            (ts-ve-toa-do ls cs :x (fourth hf) 1 t (second hf) s)
            (ts-ve-toa-do ls cs :y (first hf) -1 nil 0 s)
            (ts-ve-lo cs as s hf (seventh x))
            (ts-ve-goc ls as cs s hf)))
        (if (and ct cc) (progn (ts-ve-toa-do lc cc :x (fourth hc) 1 nil 0 s) (ts-ve-toa-do lc cc :y (third hc) 1 nil 0 s) (ts-ve-lo cc (cung hc) s hc nil))
          (or (ts-ve-tong lc :x (+ (fourth hc) 10)) (ts-ve-tong lt :y (- (first ht) 10))))
        (when (and ct ct2) (ts-ve-toa-do lt ct2 :x (second ht) -1 nil 0 s) (ts-ve-toa-do lt ct2 :y (first ht) -1 nil 0 s) (ts-ve-lo ct2 (cung ht) s ht nil))))))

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
                   (du (max 0 (- x2 x1 *ts-ve-lt* w *ts-ve-kh* d lo1))) (fx (+ x1 *ts-ve-lt* (min 20 (* 0.3 du)))) (day (+ y1 40)) (cx (+ fx w *ts-ve-kh*))
                   ;; bang dung sai chung o goc tren phai
                   (tren (- y2 (if (> (+ cx d 10) (- x2 62)) 20 0))) (dy (max 0 (- tren day *ts-ve-lu* h *ts-ve-ld* d lo2)))
                   (fy (- tren *ts-ve-lu* h (* 0.1 dy))) (ty (- fy *ts-ve-ld* d))
                   (hf (list fx fy (+ fx w) (+ fy h))) (ht (list fx ty (+ fx w) (+ ty d))) (hc (list cx fy (+ cx d) (+ fy h))))
              ;; goc chieu thu nhat: hinh bang o duoi, hinh nhin tu trai o ben phai
              (setq e (not (and (ts-ve-hinh "FRONT" (+ fx (/ w 2)) (+ fy (/ h 2))) (ts-ve-hinh "TOP" (+ fx (/ w 2)) (+ ty (/ d 2))) (ts-ve-hinh "LEFT_SIDE" (+ cx (/ d 2)) (+ fy (/ h 2))))))
              ;; chua 12 mm ben duoi cho chu ti le Creo tu ghi duoi hinh 3D
              (ts-ve-iso (list (list (+ fx w 10) (+ day 12) x2 (- fy 6)) (list (+ cx d lo1 10) (+ day 12) x2 tren) (list x1 (+ y1 20) (- x2 142) (- ty lo2 6))) s w h d)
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
                ((> *ts-ve-hong* 0) (ts-bao (format nil "~A ~D ~A ~D ~A" (ts-vn "Đã tạo tờ, ghi được") *ts-ve-dem* (ts-vn "kích thước, còn") *ts-ve-hong* (ts-vn "kích thước Creo không nhận. Hãy ghi thêm bằng tay.")))))))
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
(push :ve *ts-them*)
