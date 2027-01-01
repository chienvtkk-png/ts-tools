;; ts_td.lsp - truyen dong: bam hai truc, chon loai va so rang, dung ca bo nhong xich hoac puly day dai roi chay thu. Can ts_nhom, ts_dl, ts_bl, ts_khai
(in-package :ts-tools)

;; ---- bang kich thuoc
;; (ma nhom buoc ...). XICH: con-lan rong-trong day-rang cao-ma day-hai-ma bang-nhong((z Do lo-min lo-max BD BL)...) - catalog KANA NK35B, NK40B
;; DAI: lech-duong-chia-hai-ben cao-rang day-toan-bo vanh-cong ban-rong
(defvar *ts-td-loai* nil)
(setq *ts-td-loai* (list
  (list "35B" :xich 9.525d0 5.08 4.78 4.3 9.0 2.5 '((8 29 9 10 18.5 20) (9 32 9 11 21.5 20) (10 35 9 12 24.5 20) (11 38 9 14 27 20) (12 41 10 16 30.5 20) (13 44 10 18 32 20) (14 47 10 18 32 20) (15 51 10 20 35 20) (16 54 10 20 37 20) (17 57 12 25 41 20) (18 60 12 25 44 20) (19 63 12 28 47 20) (20 66 12 30 50 20) (21 69 12 32 53 20) (22 72 12 35 56 20) (23 75 12 38 60 20) (24 78 12 32 53 22) (25 81 12 32 53 22) (26 84 12 32 53 22) (27 87 12 32 53 22) (28 90 12 32 53 22) (29 93 12 32 53 22) (30 96 12 32 53 22) (31 99 12 32 53 22) (32 102 12 32 53 22) (33 105 12 32 53 22) (34 109 12 32 53 22) (35 112 12 32 53 22) (36 115 13 32 53 22) (37 118 13 42 63 25) (38 121 13 42 63 25) (39 124 13 42 63 25) (40 127 13 42 63 25) (41 130 15 42 63 25) (42 133 15 42 63 25) (43 136 15 42 63 25) (44 139 15 42 63 25) (45 142 15 42 63 25) (46 145 15 42 63 25) (47 148 15 42 63 25) (48 151 15 42 63 25) (50 157 15 42 63 25) (53 166 15 42 63 25) (54 169 15 42 63 25) (55 172 15 42 63 25) (60 187 15 42 63 25) (64 200 17 42 63 25) (65 203 17 45 68 25) (70 218 17 45 68 25) (75 233 17 45 68 25) (80 248 17 45 68 25)))
  (list "40B" :xich 12.7d0 7.92 7.95 7.2 12.0 3.0 '((8 39 10 14 24 22) (9 43 10 16 28 22) (10 47 10 18 32 22) (11 51 11 20 36 22) (12 55 11 22 40 22) (13 59 13 20 37 22) (14 63 13 25 42 22) (15 67 13 28 46 22) (16 71 14 30 50 22) (17 76 14 32 54 22) (18 80 14 35 57 22) (19 84 15 40 62 22) (20 88 15 45 67 25) (21 92 15 48 71 25) (22 96 15 51 75 25) (23 100 15 51 77 25) (24 104 15 42 63 25) (25 108 15 42 63 25) (26 112 15 42 63 25) (27 116 15 42 63 25) (28 120 15 42 63 25) (29 124 15 42 63 25) (30 128 15 42 63 25) (31 133 15 45 68 28) (32 137 15 45 68 28) (33 141 15 45 68 28) (34 145 15 45 68 28) (35 149 15 45 68 28) (36 153 17 45 68 28) (37 157 17 45 68 28) (38 161 17 45 68 28) (39 165 17 45 68 28) (40 169 17 45 68 28) (41 173 17 48 73 32) (42 177 17 48 73 32) (43 181 17 48 73 32) (44 185 17 48 73 32) (45 189 17 48 73 32) (46 193 17 48 73 32) (47 197 17 48 73 32) (48 201 17 48 73 32) (49 205 17 48 73 32) (50 209 17 48 73 32) (51 214 17 48 73 32) (52 218 17 48 73 32) (53 222 17 48 73 32) (54 226 17 48 73 32) (55 230 17 48 73 32) (56 234 17 48 73 32) (60 250 17 48 73 32) (64 266 17 48 73 32) (65 270 17 55 83 32) (68 282 17 55 83 32) (70 290 17 55 83 32) (72 299 21 55 83 32) (75 311 21 55 83 32) (80 331 21 60 88 35) (85 351 21 60 88 35) (90 371 21 60 88 35)))
  (list "T5" :dai 5.0d0 0.85 1.2 2.2 5 '(10 16 25 32 50))
  (list "T10" :dai 10.0d0 1.85 2.5 4.5 9 '(16 25 32 50))
  (list "S3M" :dai 3.0d0 0.76 1.14 1.9 4 '(6 10 15))
  (list "S5M" :dai 5.0d0 0.96 1.91 3.4 5 '(10 15 25))
  (list "S8M" :dai 8.0d0 1.37 3.05 5.3 10 '(15 25 30 40 60))))
(defun ts-td-l (ma) (find ma *ts-td-loai* :key #'first :test #'equal))
(defun ts-td-xich-p (ma) (eq (second (ts-td-l ma)) :xich))
(defun ts-td-ban (ma) (if (ts-td-xich-p ma) '("-") (mapcar #'(lambda (x) (format nil "~D" x)) (eighth (ts-td-l ma)))))
(defun ts-td-ban-goc (ma) (let ((l (ts-td-ban ma))) (or (second l) (first l))))
(defun ts-td-banh (ma z b)       ; so do mot banh: (r-chia D-dinh day-phan-rang D-moay dai-tong lo-min lo-max co-trong-bang)
  (let* ((l (ts-td-l ma)) (p (third l)))
    (if (eq (second l) :xich)
        (let* ((g (ninth l)) (x (assoc z g)) (m (or x (let ((tot (first g))) (dolist (y g) (when (< (abs (- (first y) z)) (abs (- (first tot) z))) (setq tot y))) tot)))
               (r (/ p 2 (sin (/ pi z)))))
          (list r (if x (second x) (* p (+ 0.6 (/ 1 (tan (/ pi z)))))) (sixth l)
                (min (fifth m) (- (* 2 r) (seventh l) 0.6)) (sixth m) (third m) (fourth m) (if x t nil)))
      (let* ((r (/ (* p z) 2 pi)) (d (- (* 2 r) (fourth l))))
        (list r d (+ b 5) (* 0.78 d) (+ b 5 (if (>= p 8) 12 8)) 0 (- (* 0.78 d) 6) t)))))

;; ---- doc truc: bam vao mat tron cua truc hoac thanh lo
(defvar *ts-td-1* nil) (defvar *ts-td-2* nil) ; (chi-tiet duong-kinh huong tam v0 v1 vi-tri-bam)
(defun ts-td-cham (f)            ; cho chuot bam tren mat f, nil neu Creo khong nho
  (let ((h (find-symbol "SD-RETRIEVE-PICK-POINT" "ELAN")))
    (setq *ts-sl-q* nil *ts-sl-qf* f)
    (when (and h (fboundp h)) (ts-nh-do (list 'setq '*ts-sl-q* (list h '*ts-sl-qf*))))
    (if (and *ts-sl-q* (gpnt3d-p *ts-sl-q*)) *ts-sl-q* nil)))
(defun ts-td-mat-tron (f q)      ; bam mat dau truc hoac vai truc: tim mat tron nho nhat om cho bam, tren cung chi tiet
  (let ((g (ts-dl-geo f)) (b (sd-inq-face-geo f :dest-space :global)) (tot nil) (r0 0))
    (when (and g b q (sd-plane-p g))
      (setq *ts-dl-p* (sd-inq-parent-obj f))
      (dolist (m (ts-nh-chon '(get_selection :focus_type *sd-cylinder-seltype* :select :in_part *ts-dl-p*)))
        (let* ((h (ts-dl-geo m)) (r (sd-cylinder-radius h)))
          (when (and (> (abs (ts-dl-d (ts-nh-huong (sd-cylinder-axis-dir h)) (ts-nh-huong (sd-plane-normal g)))) 0.9999) (<= (first (ts-sl-lech q (sd-cylinder-center h) (ts-nh-huong (sd-cylinder-axis-dir h)))) (+ r 0.05)) (or (null tot) (< r r0)))
            (setq tot m r0 r)))))
    tot))
(defun ts-td-doc (f)             ; nil neu khong phai mat tron hay mat dau truc
  (let* ((q (if f (ts-td-cham f) nil)) (f (if (and f (sd-cylinder-p (ts-dl-geo f))) f (if f (ts-td-mat-tron f q) nil))) (g (if f (ts-dl-geo f) nil)) (b (if f (sd-inq-face-geo f :dest-space :global) nil)))
    (when (and g b)
      (let* ((a (ts-nh-huong (sd-cylinder-axis-dir g))) (c (sd-cylinder-center g)) (v0 (min (sd-face-v-start b) (sd-face-v-end b))) (v1 (max (sd-face-v-start b) (sd-face-v-end b))) (k (if q (second (ts-sl-lech q c a)) v1)))
        (list (sd-inq-parent-obj f) (ts-dl-tron2 (* 2 (sd-cylinder-radius g))) a c v0 v1 (max v0 (min v1 k)))))))
(defun ts-td-dau (x)             ; dau truc gan cho bam: (diem-dau huong-ra khoang-cach-tu-dau-toi-cho-bam)
  (let* ((v0 (fifth x)) (v1 (sixth x)) (q (seventh x)) (tren (<= (- v1 q) (- q v0))))
    (list (sd-vec-add (fourth x) (sd-vec-scale (third x) (if tren v1 v0))) (if tren (third x) (sd-vec-scale (third x) -1)) (if tren (- v1 q) (- q v0)))))

;; ---- tinh: chieu dai day theo khoang cach truc va nguoc lai
(defun ts-td-dai (c r1 r2 l1 l2) ; l1 l2: chieu dai mot vong tren moi banh
  (let* ((d (- r1 r2)) (be (asin (/ d c))))
    (+ (* 2 (sqrt (- (* c c) (* d d)))) (* l1 (/ (+ pi (* 2 be)) (* 2 pi))) (* l2 (/ (- pi (* 2 be)) (* 2 pi))))))
(defun ts-td-tim-c (dai r1 r2 l1 l2) ; khoang cach truc cho day dai nay, nil neu day ngan qua
  (let ((a (+ (abs (- r1 r2)) 0.001)) (b (+ dai 1.0d0)))
    (if (< dai (ts-td-dai a r1 r2 l1 l2)) nil
      (progn (dotimes (i 60) (let ((m (/ (+ a b) 2.0d0))) (if (< (ts-td-dai m r1 r2 l1 l2) dai) (setq a m) (setq b m)))) (/ (+ a b) 2.0d0)))))

(defvar *ts-td-bo* nil)          ; ket qua tinh gan nhat, nil neu chua dung duoc
(defvar *ts-td-g1* "") (defvar *ts-td-g2* "") (defvar *ts-td-g3* "") (defvar *ts-td-g4* "") (defvar *ts-td-g5* "") (defvar *ts-td-g6* "") (defvar *ts-td-loi* "") ; g5: cau ngan trong bang; loi: cau day du bao khi bam OK
(defun ts-td-so2 (a) (let ((b (/ (round (* a 100)) 100.0d0))) (if (< (abs (- b (round b))) 0.005) (format nil "~D" (round b)) (ts-nh-gon b))))
(defun ts-td-tinh (ma z1 z2 ban mat) ; mat: so mat xich, so rang day tu chon; 0 = tu tinh
  (setq *ts-td-bo* nil *ts-td-g1* "" *ts-td-g2* "" *ts-td-g3* "" *ts-td-g4* "" *ts-td-g5* "" *ts-td-g6* "" *ts-td-loi* "")
  (let* ((x *ts-td-1*) (y *ts-td-2*) (b (if (ts-td-xich-p ma) 0 (ts-nh-so ban))))
    (cond
      ((null x) (setq *ts-td-loi* (ts-vn "Hãy bấm vào trục chủ động.")))
      ((null y) (setq *ts-td-loi* (ts-vn "Hãy bấm vào trục bị động.")))
      ((< (abs (ts-dl-d (third x) (third y))) 0.99999) (setq *ts-td-g5* (ts-vn "Không song song") *ts-td-loi* (ts-vn "Hai trục không song song nên không lắp được.")))
      ((not (and (integerp z1) (integerp z2) (>= z1 8) (>= z2 8) (<= z1 200) (<= z2 200))) (setq *ts-td-g5* (ts-vn "Răng 8 đến 200") *ts-td-loi* (ts-vn "Số răng phải từ 8 đến 200.")))
      (t
       (let* ((l (ts-td-l ma)) (p (third l)) (e (ts-td-dau x)) (q (ts-sl-lech (fourth y) (first e) (second e)))
              (c (first q)) (o2 (sd-vec-add (first e) (sd-vec-subtract (sd-vec-subtract (fourth y) (first e)) (sd-vec-scale (second e) (second q)))))
              (m1 (ts-td-banh ma z1 b)) (m2 (ts-td-banh ma z2 b)) (r1 (first m1)) (r2 (first m2)) (l1 (* p z1)) (l2 (* p z2))
              (va (if (eq (second l) :xich) 2 (* 2 (seventh l)))) (loi nil) (lo nil))
         (cond
           ((< c 1) (setq *ts-td-g5* (ts-vn "Trùng một trục") *ts-td-loi* (ts-vn "Hai lần bấm trúng cùng một trục, hãy bấm hai trục khác nhau.")))
           ((<= c (+ (/ (+ (second m1) (second m2) va) 2.0) 0.5)) (setq *ts-td-g5* (ts-vn "Hai bánh chạm nhau") *ts-td-g3* (format nil "~A mm" (ts-td-so2 c)) *ts-td-loi* (format nil "~A ~A mm. ~A" (ts-vn "Hai bánh chạm nhau vì trục chỉ cách") (ts-td-so2 c) (ts-vn "Hãy giảm số răng."))))
           (t
            (let* ((dai (ts-td-dai c r1 r2 l1 l2)) (n0 (/ dai p)) (n (if (and (integerp mat) (> mat 0)) mat (if (eq (second l) :xich) (* 2 (round (/ n0 2))) (round n0))))
                   (c2 (ts-td-tim-c (* n p) r1 r2 l1 l2)) (om (* 2 (acos (/ (abs (- r1 r2)) c)))))
              (setq *ts-td-g1* (format nil "1 : ~A" (ts-td-so2 (/ z2 (float z1)))))
              (setq *ts-td-g2* (if (eq (second l) :xich) (format nil "~D ~A" n (ts-vn "mắt")) (format nil "~A (~D ~A)" (ts-td-so2 (* n p)) n (ts-vn "răng"))))
              (setq *ts-td-g3* (format nil "~A mm" (ts-td-so2 c))
                    *ts-td-g4* (cond ((null c2) (ts-vn "Dây ngắn quá")) ((< (abs (- c2 c)) 0.05) (ts-vn "Vừa đúng"))
                                     (t (format nil "~A mm" (ts-td-so2 c2))))
                    *ts-td-g6* (cond ((or (null c2) (< (abs (- c2 c)) 0.05)) "") (t (format nil "~A ~A mm" (if (> c2 c) (ts-vn "Ra") (ts-vn "Vào")) (ts-td-so2 (abs (- c2 c)))))))
              ;; nhac nhung cho de sai
              (dolist (v (list (list m1 x z1) (list m2 y z2)))
                (let ((m (first v)) (d (second (second v))))
                  (cond ((> d (+ (seventh m) 0.01)) (setq lo (list (format nil "~A Ø~A" (ts-vn "Lỗ tối đa") (ts-td-so2 (seventh m))) (format nil "~A ~D ~A Ø~A, ~A Ø~A." (ts-vn "Bánh") (third v) (ts-vn "răng chỉ khoét lỗ được tới") (ts-td-so2 (seventh m)) (ts-vn "trong khi trục là") (ts-td-so2 d)))))
                        ((null (eighth m)) (setq lo (list (format nil "~A ~DT" (ts-vn "Không sẵn") (third v)) (format nil "~A ~D ~A" (ts-vn "Bảng KANA không có sẵn nhông") (third v) (ts-vn "răng, phải đặt làm."))))))
                  (when (>= d (- (* 2 (first m)) (if (eq (second l) :xich) (fourth l) (* 2 (fifth l))) 2)) (setq loi t))))
              (cond (loi (setq *ts-td-g5* (ts-vn "Trục to hơn bánh") *ts-td-loi* (ts-vn "Trục to hơn bánh, hãy tăng số răng.")))
                    ((null c2) (setq *ts-td-loi* (ts-vn "Dây ngắn quá, không vòng được. Hãy để số mắt là 0 cho máy tự tính.")))
                    (t (when (and (null lo) (< om 2.0944)) (setq lo (list (format nil "~A ~D°" (ts-vn "Ôm ít") (round (/ (* om 180) pi))) (format nil "~A ~D°, ~A" (ts-vn "Dây chỉ ôm bánh nhỏ") (round (/ (* om 180) pi)) (ts-vn "nên từ 120° trở lên.")))))
                       (setq *ts-td-bo* (list ma z1 z2 b c n (first e) o2 (second e) m1 m2 (second x) (second y)))))
              (when (and lo *ts-td-bo*) (setq *ts-td-g5* (first lo) *ts-td-loi* (second lo))))))))))
  *ts-td-bo*)

;; ---- ve. Goc: tam banh tai mat ngoai phan rang, Z huong ra dau truc; banh nam ve phia -Z, moay-o ve phia -Z
(defun ts-td-noi (l)             ; noi cac diem thanh vong kin
  (let ((ok t) (d (first (last l)))) (dolist (x l) (unless (ts-dl-thang (first d) (second d) (first x) (second x)) (setq ok nil)) (setq d x)) ok))
(defun ts-td-cuc (r a) (list (* r (cos a)) (* r (sin a))))
(defun ts-td-rang-xich (ma z m)  ; bien dang nhong: ranh tron om con lan, hai suon thang len dinh
  (let* ((l (ts-td-l ma)) (r (first m)) (k (/ (* 1.02 (fourth l)) 2.0d0)) (rd (/ (second m) 2.0d0)) (bu (/ (* 2 pi) z)) (ok t) (ft (* 0.06 (third l))) (at1 (/ ft rd)))
    (dotimes (i z)
      (let* ((a (* i bu)) (ca (cos a)) (sa (sin a)))
        (flet ((g (x y) (list (- (* ca x) (* sa y)) (+ (* sa x) (* ca y)))))
          (let* ((w (* pi 0.36)) (p1 (g (- r (* k (cos w))) (* -1 k (sin w)))) (pm (g (- r k) 0)) (p2 (g (- r (* k (cos w))) (* k (sin w))))
                 (t1 (ts-td-cuc rd (+ a (- (/ bu 2) at1)))) (t2 (ts-td-cuc rd (+ a (/ bu 2) at1))) (s (let ((b (+ a bu))) (list (+ (* (cos b) (- r (* k (cos w)))) (* (sin b) k (sin w))) (- (* (sin b) (- r (* k (cos w)))) (* (cos b) k (sin w)))))))
            (unless (and (ts-dl-cung (first p1) (second p1) (first p2) (second p2) (first pm) (second pm))
                         (ts-dl-thang (first p2) (second p2) (first t1) (second t1)) (ts-dl-thang (first t1) (second t1) (first t2) (second t2)) (ts-dl-thang (first t2) (second t2) (first s) (second s)))
              (setq ok nil))))))
    ok))
(defun ts-td-rang-dai (ma z m)   ; bien dang puly: ranh hinh thang
  (let* ((l (ts-td-l ma)) (rd (/ (second m) 2.0d0)) (rc (- rd (fifth l))) (bu (/ (* 2 pi) z)) (q nil))
    (dotimes (i z) (let ((a (* i bu))) (dolist (k (list (list rd -0.27) (list rc -0.2) (list rc 0.2) (list rd 0.27))) (push (ts-td-cuc (first k) (+ a (* bu (second k)))) q))))
    (ts-td-noi (nreverse q))))
(defun ts-td-hinh-banh (ma z m d moay) ; vao *ts-bl-p*
  (let* ((l (ts-td-l ma)) (xich (eq (second l) :xich)) (day (third m)) (f 1.5))
    (and (if xich (ts-bl-khoi #'(lambda () (and (ts-td-rang-xich ma z m) (ts-dl-tron 0 0 d))) 0 (- day))
           (and (ts-bl-khoi #'(lambda () (ts-bl-vanh d (+ (second m) (seventh l)))) 0 (- f))
                (ts-bl-khoi #'(lambda () (and (ts-td-rang-dai ma z m) (ts-dl-tron 0 0 d))) (- f) (- (* 2 f) day))
                (ts-bl-khoi #'(lambda () (ts-bl-vanh d (+ (second m) (seventh l)))) (- f day) (- f))))
         (or (not moay) (<= (fourth m) (+ d 3)) (ts-bl-khoi #'(lambda () (ts-bl-vanh d (fourth m))) (- day) (- day (fifth m)))))))
(defun ts-td-vong (c r1 r2)      ; mot vong kin om hai dia r1 (tai goc) va r2 (tai c,0)
  (let* ((s (/ (- r1 r2) c)) (k (sqrt (- 1 (* s s)))))
    (and (ts-dl-thang (* r1 s) (* r1 k) (+ c (* r2 s)) (* r2 k))
         (ts-dl-cung (+ c (* r2 s)) (* r2 k) (+ c (* r2 s)) (- (* r2 k)) (+ c r2) 0)
         (ts-dl-thang (+ c (* r2 s)) (- (* r2 k)) (* r1 s) (- (* r1 k)))
         (ts-dl-cung (* r1 s) (- (* r1 k)) (* r1 s) (* r1 k) (- r1) 0))))
(defun ts-td-con-lan (ma c m1 m2) ; tam cac con lan o hai nhanh thang, tranh cho rang an vao
  (let* ((l (ts-td-l ma)) (p (third l)) (r1 (first m1)) (r2 (first m2)) (s (/ (- r1 r2) c)) (k (sqrt (- 1 (* s s)))) (dai (* c k)) (kq nil))
    (flet ((tranh (m) (let ((h (/ (+ (second m) (fourth l)) 2.0d0))) (+ 0.3 (sqrt (max 0 (- (* h h) (* (first m) (first m)))))))))
      (let* ((a (tranh m1)) (b (- dai (tranh m2))) (n (if (> b a) (floor (/ (- b a) p)) 0)) (buoc (* p (max 1 (ceiling (/ (+ n 1) 150.0))))) (n (if (> b a) (floor (/ (- b a) buoc)) 0)) (d0 (/ (- (+ a b) (* n buoc)) 2.0d0)))
        (dotimes (i (+ n 1)) (let ((u (+ d0 (* i buoc)))) (dolist (g '(1 -1)) (push (list (+ (* r1 s) (* u k)) (* g (- (* r1 k) (* u s)))) kq))))))
    kq))
(defun ts-td-hinh-day (ma c b m1 m2)
  (let* ((l (ts-td-l ma)) (r1 (first m1)) (r2 (first m2)) (giua (/ (third m1) -2.0d0)))
    (if (eq (second l) :xich)
        (let* ((h (/ (seventh l) 2.0d0)) (w (/ (fifth l) 2.0d0)) (k (eighth l)) (tam (ts-td-con-lan ma c m1 m2)))
          (flet ((ma-xich () (and (ts-td-vong c (+ r1 h) (+ r2 h)) (ts-td-vong c (- r1 h) (- r2 h)))))
            (and (ts-bl-khoi #'ma-xich (+ giua w) k)
                 (ts-bl-khoi #'(lambda () (let ((ok t)) (dolist (x tam) (unless (ts-dl-tron (first x) (second x) (fourth l)) (setq ok nil))) ok)) (+ giua w (* 0.5 k)) (- (+ (* 2 w) k)))
                 (ts-bl-khoi #'ma-xich (- giua w) (- k)))))
      (let ((t1 (/ (second m1) 2.0d0)) (t2 (/ (second m2) 2.0d0)) (k (- (sixth l) (fifth l))))
        (ts-bl-khoi #'(lambda () (and (ts-td-vong c (+ t1 k) (+ t2 k)) (ts-td-vong c t1 t2))) (+ giua (/ b 2.0d0)) (- b))))))

;; ---- dat vao cum
(defun ts-td-duoi (cha) (let ((d (if cha (sd-inq-obj-pathname cha) "/"))) (if (equal d "/") "" d)))
(defun ts-td-dat (ten ve cho cha) ; cho: ((goc z x)...); dung mot lan, cac con sau dung chung. Tra ve ds chi tiet moi
  (let ((tam nil) (kq nil))
    (setq *ts-bl-n* (ts-nh-ten-moi nil "TKC_MAU"))
    (when (ts-nh-do '(create_part :name *ts-bl-n* :owner "/"))
      (setq *ts-bl-p* (sd-pathname-to-obj (concatenate 'string "/" *ts-bl-n*)) tam *ts-bl-p*)
      (when (and tam (funcall ve))
        (setq *ts-bl-p* tam *ts-cay-im* t) (ts-kb-ghi tam :LOAI "MN") (setq *ts-cay-im* nil *ts-kb-luc* nil)
        (setq *ts-bl-cha* cha *ts-bl-t* tam *ts-bl-a* (ts-bl-toan tam 0 0 0) *ts-bl-b* (ts-bl-toan tam 0 0 20) *ts-bl-c* (ts-bl-toan tam 20 0 0))
        (dolist (x cho)
          (setq *ts-bl-a2* (first x) *ts-bl-b2* (sd-vec-add (first x) (sd-vec-scale (second x) 20)) *ts-bl-c2* (sd-vec-add (first x) (sd-vec-scale (third x) 20)) *ts-bl-n* (ts-nh-ten-moi cha ten))
          (when (ts-nh-do '(create_multiple_pa :share :owner *ts-bl-cha* :name *ts-bl-n* :source *ts-bl-t* :keep_attr :on :match_three_pts *ts-bl-a* *ts-bl-a2* *ts-bl-b* *ts-bl-b2* *ts-bl-c* *ts-bl-c2*))
            (push (sd-pathname-to-obj (concatenate 'string (ts-td-duoi cha) "/" *ts-bl-n*)) kq))))
      (setq *ts-bl-t* tam) (ts-nh-do '(delete_3d *ts-bl-t*)))
    (nreverse kq)))
(defvar *ts-td-dau* nil)
(setq *ts-td-dau* '("NHONG XICH " "PULY " "CON LAN " "BANH RANG " "DAY XICH " "DAY DAI "))
(defun ts-td-cua (o)             ; :banh, :day hoac nil
  (let ((i (position-if #'(lambda (d) (eql 0 (search d (sd-inq-obj-basename o)))) *ts-td-dau*))) (cond ((null i) nil) ((< i 4) :banh) (t :day))))
(defun ts-td-doc-ten (b)         ; (ma z) tu ten banh; con lan: (ma nil); banh rang: ("M" nil)
  (let* ((n (sd-inq-obj-basename b)) (x (eql 0 (search "NHONG XICH " n))) (l (if x (subseq n 11) (subseq n 5))))
    (cond ((ts-td-rang-p b) (list "M" nil))
          ((ts-td-lan-p b) (list (nth 3 (ts-td-tu n)) nil))
          (x (list (concatenate 'string (subseq l 0 2) "B") (ts-nh-so (subseq l 3 (position #\Space l)))))
          (t (let* ((i (position #\T l)) (k (+ i 2)) (j (position #\Space l :start k))) (list (subseq l k j) (ts-nh-so (subseq l 0 i))))))))
(defun ts-td-ban-banh (b) (let* ((n (sd-inq-obj-basename b)) (i (if (eql 0 (search "PULY " n)) (search " B" n :start2 5) nil))) (if i (ts-nh-so (subseq n (+ i 2) (position #\Space n :start (+ i 2)))) nil)))
(defun ts-td-ma-day (d)          ; loai cua day xich, day dai tu ten
  (let ((n (sd-inq-obj-basename d))) (if (eql 0 (search "DAY XICH " n)) (concatenate 'string (subseq n 9 11) "B") (subseq n 8 (position #\Space n :start 8)))))
(defun ts-td-hop-p (b d) (and (equal (first (ts-td-doc-ten b)) (ts-td-ma-day d)) (ts-td-cung-mp b d))) ; banh b an voi day d
(defun ts-td-cung-mp (b d)       ; banh b co nam dung mat phang day d: mat ngoai phan rang trung goc day, hoac banh lat nguoc
  (let* ((g (ts-bl-toan d 0 0 0)) (n (sd-vec-subtract (ts-bl-toan d 0 0 1) g)) (h (ts-bl-toan b 0 0 0)) (w (sd-vec-subtract (ts-bl-toan b 0 0 1) h)) (v (ts-dl-d (sd-vec-subtract h g) n)))
    (if (> (ts-dl-d w n) 0) (< (abs v) 0.05) (and (< v 0) (> v -70)))))
(defun ts-td-chung (a b)         ; cum nho nhat chua ca hai chi tiet
  (let ((l nil) (c (ts-bl-chu a)))
    (loop (when (null c) (return)) (push c l) (setq c (sd-inq-parent-obj c)))
    (setq l (nreverse l) c (ts-bl-chu b))
    (loop (when (null c) (return (sd-pathname-to-obj "/"))) (let ((x (find c l :test #'equalp))) (when x (return x))) (setq c (sd-inq-parent-obj c)))))
(defun ts-td-bo-moay-p (p)       ; banh khong co moay-o
  (let ((n (sd-inq-obj-basename p))) (or (search " PHANG" n) (eql 0 (search "NHONG XICH 35A" n)) (eql 0 (search "NHONG XICH 40A" n)))))
(defun ts-td-vuong (o n a b cu)  ; phan mem da dat banh khac trong doan a..b (theo n, tinh tu o) cua truc nay: tra ve doan phai lui them vao trong, nil neu trong
  (let ((tot nil))
    (dolist (p (ts-bl-duyet (sd-pathname-to-obj "/")))
      (when (and (eq (ts-td-cua p) :banh) (not (find p cu :test #'equalp)))
        (let* ((h (ts-bl-toan p 0 0 0)) (w (sd-vec-subtract (ts-bl-toan p 0 0 1) h)) (q (ts-sl-lech h o n)))
          (when (and (< (first q) 0.5) (> (abs (ts-dl-d w n)) 0.999))
            (let* ((k (- (third (ts-td-so-p p)))) (e (if (> (ts-dl-d w n) 0) (+ (second q) k) (- (second q) k))) (c0 (min e (second q))) (c1 (max e (second q))))
              (when (and (> (- c1 a) 0.1) (> (- b c0) 0.1)) (setq tot (max (or tot 0) (+ (- b c0) 3)))))))))
    tot))
(defvar *ts-td-moi* nil)         ; bo vua dung: (day banh1 banh2)
(defun ts-td-lam (cach moay thay) ; tra ve cau bao loi, nil neu xong
  (if (null *ts-td-bo*) *ts-td-loi*
    (let* ((v *ts-td-bo*) (ma (nth 0 v)) (z1 (nth 1 v)) (z2 (nth 2 v)) (b (nth 3 v)) (c (nth 4 v)) (so (nth 5 v)) (n (nth 8 v)) (m1 (nth 9 v)) (m2 (nth 10 v)) (d1 (nth 11 v)) (d2 (nth 12 v))
           (lui (sd-vec-scale n (- cach))) (o1 (sd-vec-add (nth 6 v) lui)) (o2 (sd-vec-add (nth 7 v) lui)) (u (ts-nh-huong (sd-vec-subtract o2 o1))) (u2 (sd-vec-scale u -1))
           (cha (ts-td-chung (first *ts-td-1*) (first *ts-td-2*))) (cu (if (equal thay "THAY") (ts-td-cu-nhieu (list o1 o2) n ma o1) nil)) (wp (ts-goi "SD-INQ-CURR-WP")) (cp (ts-goi "SD-INQ-CURR-PART")) (xich (ts-td-xich-p ma))
           (vao (equal moay "VAO")) (co (not (equal moay "KHONG"))) (day (third m1)) (kq nil) (can 3)
           (lui2 (flet ((v (o m) (if (or vao (not co)) (ts-td-vuong o n (- (if co (fifth m) day)) 0 cu) (ts-td-vuong o n (- day) (- (fifth m) day) cu)))) (let ((a (v o1 m1)) (b2 (v o2 m2))) (if (or a b2) (max (or a 0) (or b2 0)) nil)))))
      (if lui2 (format nil "~A ~D ~A" (ts-vn "Chỗ này trên trục đã có bánh khác. Hãy để Cách đầu trục từ") (ceiling (+ cach lui2)) (ts-vn "trở lên, hoặc bấm đầu trục bên kia."))
      (progn
      (setq *ts-nh-loi* "")
      (when (and cp (find cp cu :test #'equalp)) (setq cp nil))
      (flet ((ten (z d) (if xich (format nil "NHONG XICH ~A~D LO ~A" (if co ma (concatenate 'string (subseq ma 0 2) "A")) z (ts-td-so2 d)) (format nil "PULY ~DT ~A B~D LO ~A~A" z ma b (ts-td-so2 d) (if co "" " PHANG"))))
             (cho (o x) (if (or vao (not co)) (list o n x) (list (sd-vec-add o (sd-vec-scale n (- day))) (sd-vec-scale n -1) x))))
        (if (and (= z1 z2) (< (abs (- d1 d2)) 0.001))
            (setq kq (ts-td-dat (ten z1 d1) #'(lambda () (ts-td-hinh-banh ma z1 m1 d1 co)) (list (cho o1 u) (cho o2 u2)) cha))
          (setq kq (append (ts-td-dat (ten z1 d1) #'(lambda () (ts-td-hinh-banh ma z1 m1 d1 co)) (list (cho o1 u)) cha)
                           (ts-td-dat (ten z2 d2) #'(lambda () (ts-td-hinh-banh ma z2 m2 d2 co)) (list (cho o2 u2)) cha))))
        (when (= (length kq) 2)
          (setq kq (append (ts-td-dat (if xich (format nil "DAY XICH ~A ~D MAT" (subseq ma 0 2) so) (format nil "DAY DAI ~A ~A B~D" ma (ts-td-so2 (* so (third (ts-td-l ma)))) b))
                                      #'(lambda () (ts-td-hinh-day ma c b m1 m2)) (list (list o1 n u)) cha) kq))))
      (setq kq (remove nil kq))
      ;; du ba mon moi bo bo cu; hong giua chung thi don sach phan moi, de nguyen bo cu
      (dolist (x (if (= (length kq) can) cu kq)) (setq *ts-bl-t* x) (ts-nh-do '(delete_3d *ts-bl-t*)))
      (when (= (length kq) can) (setq *ts-td-moi* kq))
      (setq *ts-bl-t* (or cp (first *ts-td-1*))) (let ((e *ts-nh-loi*)) (ts-nh-do '(current_part *ts-bl-t*)) (setq *ts-nh-loi* e))
      (when wp (setq *ts-nh-cu* wp) (ts-nh-do '(current_wp *ts-nh-cu*)))
      (ts-cay-moi)
      (if (= (length kq) can) (let ((g (if (equal *ts-td-loi* "") nil (list *ts-td-loi*))) (i 0))
                                  ;; banh nam ngoai doan truc da bam
                                  (dolist (z (list (list *ts-td-1* o1) (list *ts-td-2* o2)))
                                    (setq i (+ i 1))
                                    (let* ((tr (first z)) (v (second (ts-sl-lech (sd-vec-subtract (second z) (sd-vec-scale n (/ day 2.0d0))) (fourth tr) (third tr)))))
                                      (when (or (< v (fifth tr)) (> v (sixth tr))) (setq g (append g (list (format nil "~A ~A" (if (= i 1) (ts-vn "Trục chủ động") (ts-vn "Trục bị động")) (ts-vn "không dài tới chỗ lắp bánh.")))))))) 
                                  (if g (format nil "~A~{ ~A~}" (ts-vn "Đã dựng xong. Lưu ý:") g) nil)) (format nil "~A ~A" (ts-vn "Không dựng được bộ truyền động.") *ts-nh-loi*)))))))

;; ---- chay thu: chi ve hinh tam tren man hinh, khong doi gi trong mo hinh
(defvar *ts-td-hd* nil)          ; moi hinh tam dang hien, de don khi xong hoac khi hong giua chung
(defun ts-td-ban-day (d) (let* ((n (sd-inq-obj-basename d)) (i (search " B" n :start2 9))) (if (and (eql 0 (search "DAY DAI" n)) i) (let ((k (position-if-not #'digit-char-p n :start (+ i 2)))) (ts-nh-so (subseq n (+ i 2) k))) 0)))
(defun ts-td-cac-bo ()           ; moi bo truyen dong trong may: (ma z1 z2 ban c o1 x n banh1 banh2)
  (let* ((l (remove-if-not #'ts-td-cua (ts-bl-duyet (sd-pathname-to-obj "/")))) (kq nil))
    (dolist (d l)
      (when (eq (ts-td-cua d) :day)
        (let* ((g (ts-bl-toan d 0 0 0)) (x (sd-vec-subtract (ts-bl-toan d 1 0 0) g)) (n (sd-vec-subtract (ts-bl-toan d 0 0 1) g)) (b1 nil) (b2 nil) (c 0))
          (dolist (b l)
            (when (and (eq (ts-td-cua b) :banh) (ts-td-hop-p b d))
              (let* ((v (sd-vec-subtract (ts-bl-toan b 0 0 0) g)) (u (ts-dl-d v x)) (q (sd-vec-length (sd-vec-subtract (sd-vec-subtract v (sd-vec-scale n (ts-dl-d v n))) (sd-vec-scale x u)))))
                (when (< q 0.5) (cond ((< (abs u) 0.5) (setq b1 b)) ((and (> u 5) (or (null b2) (< u c))) (setq b2 b c u)))))))
          (when (and b1 b2) (let ((p (ts-td-doc-ten b1)) (q (ts-td-doc-ten b2))) (push (list (first p) (second p) (second q) (ts-td-ban-day d) c g x n b1 b2) kq))))))
    (nreverse kq)))
(defun ts-td-mau (r g b) (ts-nh-diem r g b))
(defun ts-td-que (e i a b day mau) ; que dac tu a toi b
  (sd-create-feedback-elem-cut-pyramid a b day day e i :facets 4 :color mau))
(defun ts-td-don () (dolist (e *ts-td-hd*) (sd-delete-feedback-elem e)) (setq *ts-td-hd* nil))

;; ==== mot day qua nhieu banh, banh rang an khop, chay thu chung ====
;; ---- doc ten, kich thuoc chung cho moi loai banh phan mem dung
(defun ts-td-tu (s)              ; cat chuoi theo dau cach
  (let ((l nil) (a nil)) (dotimes (i (length s)) (let ((c (char s i))) (if (char= c #\Space) (progn (when a (push (coerce (nreverse a) 'string) l)) (setq a nil)) (push c a)))) (when a (push (coerce (nreverse a) 'string) l)) (nreverse l)))
(defun ts-td-sau (s) (ts-nh-so (subseq s 1))) ; "B25" -> 25
(defun ts-td-rang-p (o) (eql 0 (search "BANH RANG " (sd-inq-obj-basename o))))
(defun ts-td-lan-p (o) (eql 0 (search "CON LAN " (sd-inq-obj-basename o))))
(defun ts-br-doc (p) (let ((l (ts-td-tu (sd-inq-obj-basename p)))) (list (ts-td-sau (nth 2 l)) (ts-td-sau (nth 3 l)) (ts-td-sau (nth 4 l))))) ; (m z b)
(defun ts-br-so (m z b)          ; (r-chia D-dinh day D-moay dai-tong)
  (let* ((d (* m z 1.0d0)) (h (max 8 (* 0.5 b)))) (list (/ d 2) (+ d (* 2 m)) b (max 0 (- d (* 4.5 m))) (+ b h))))
(defun ts-td-so-p (p)            ; (r-chia day-phan-rang dai-tong) cua mot banh da dung
  (cond ((ts-td-rang-p p) (let* ((x (ts-br-doc p)) (m (ts-br-so (first x) (second x) (third x)))) (list (first m) (third m) (if (search " PHANG" (sd-inq-obj-basename p)) (third m) (fifth m)))))
        ((ts-td-lan-p p) (let* ((l (ts-td-tu (sd-inq-obj-basename p))) (d (ts-td-sau (nth 4 l))) (b (+ 5 (ts-td-sau (nth 5 l))))) (list (/ d 2.0d0) b b)))
        (t (let* ((x (ts-td-doc-ten p)) (m (ts-td-banh (first x) (second x) (or (ts-td-ban-banh p) 0)))) (list (first m) (third m) (if (ts-td-bo-moay-p p) (third m) (fifth m)))))))
(defun ts-td-goc-p (p) (ts-bl-toan p 0 0 0))
(defun ts-td-z-p (p) (sd-vec-subtract (ts-bl-toan p 0 0 1) (ts-bl-toan p 0 0 0)))
(defun ts-td-mat-rang (p n)      ; cao do hai mat phan rang theo huong n: (duoi tren) tinh tu goc toa do
  (let* ((a (ts-dl-d (sd-vec-subtract (ts-td-goc-p p) (ts-nh-diem 0 0 0)) n)) (d (second (ts-td-so-p p)))) (if (> (ts-dl-d (ts-td-z-p p) n) 0) (list (- a d) a) (list a (+ a d)))))

;; ---- hinh hoc duong day. Banh: (x y ben so-rang): ben 1 day om phia trong (banh nam ben trai), -1 day om lung. Duong di nguoc chieu kim dong ho
(defun ts-nb-d-lan (ma z) (round (/ (* (third (ts-td-l ma)) z) pi))) ; duong kinh con lan lung dai
(defun ts-nb-r (ma z ben)        ; ban kinh duong chia cua day tai banh
  (let* ((l (ts-td-l ma)) (p (third l)))
    (cond ((eq (second l) :xich) (/ p 2 (sin (/ pi z)))) ((> ben 0) (/ (* p z) 2 pi))
          (t (+ (/ (ts-nb-d-lan ma z) 2.0d0) (- (sixth l) (fifth l) (/ (fourth l) 2.0d0)))))))
(defun ts-nb-cung (ma z ben) (let ((l (ts-td-l ma))) (if (eq (second l) :xich) (/ (* (third l) z) 2 pi) (ts-nb-r ma z ben)))) ; dai day tren moi radian
(defun ts-nb-mod (a) (mod a (* 2 pi)))
(defun ts-nb-duong (ds)          ; ds: ((x y R-co-dau)...). Tra ve (nhip...) moi banh: (x y R goc-vao goc-ra om dai-nhip-sau), hoac (:loi so-thu-tu) / (:cheo)
  (let* ((n (length ds)) (th nil) (kq nil) (tong 0) (loi nil))
    (dotimes (i n)
      (let* ((a (nth i ds)) (b (nth (mod (+ i 1) n) ds)) (dx (- (first b) (first a))) (dy (- (second b) (second a))) (d (sqrt (+ (* dx dx) (* dy dy)))) (q (if (> d 0.001) (/ (- (third b) (third a)) d) 2)))
        (if (>= (abs q) 0.999) (progn (setq loi (or loi (list :cham (+ i 1)))) (push (list 0 0) th))
          (push (list (- (atan dy dx) (asin q)) (* d (sqrt (- 1 (* q q))))) th))))
    (setq th (nreverse th))
    (if loi loi
      (progn
        (dotimes (i n)
          (let* ((a (nth i ds)) (v (first (nth (mod (+ i n -1) n) th))) (r (first (nth i th))) (s (if (> (third a) 0) 1 -1)) (om (ts-nb-mod (* s (- r v)))))
            (when (and (null loi) (> om 5.6)) (setq loi (list :loi (+ i 1))))
            (setq tong (+ tong (* s om)))
            (push (list (first a) (second a) (third a) v r om (second (nth i th))) kq)))
        (cond (loi loi) ((> (abs (- tong (* 2 pi))) 0.01) (list :cheo)) (t (nreverse kq)))))))
(defun ts-nb-tt (k e g)          ; diem tiep xuc cua nhip k tai goc huong g, doi ra ngoai e
  (let ((r (+ (third k) e))) (list (+ (first k) (* r (sin g))) (- (second k) (* r (cos g))))))
(defun ts-nb-giua (k) (+ (fourth k) (* (if (> (third k) 0) 0.5 -0.5) (sixth k)))) ; goc huong o giua cung om
(defun ts-nb-ve (d e)            ; ve mot vong kin cach duong chia e
  (let ((ok t) (n (length d)))
    (dotimes (i n)
      (let* ((k (nth i d)) (q (nth (mod (+ i 1) n) d)) (a (ts-nb-tt k e (fourth k))) (m (ts-nb-tt k e (ts-nb-giua k))) (b (ts-nb-tt k e (fifth k))) (c (ts-nb-tt q e (fourth q))))
        (when (> (* (abs (+ (third k) e)) (sixth k)) 0.002) (unless (ts-dl-cung (first a) (second a) (first b) (second b) (first m) (second m)) (setq ok nil)))
        (unless (ts-dl-thang (first b) (second b) (first c) (second c)) (setq ok nil))))
    ok))
(defun ts-nb-dai (ma ds d)       ; chieu dai day; ds: banh, d: ket qua ts-nb-duong
  (let ((s 0)) (do ((a ds (rest a)) (k d (rest k))) ((null a)) (setq s (+ s (seventh (first k)) (* (sixth (first k)) (ts-nb-cung ma (fourth (first a)) (third (first a))))))) s))
(defun ts-nb-rs (ma ds) (mapcar #'(lambda (b) (list (first b) (second b) (* (third b) (ts-nb-r ma (fourth b) (third b))))) ds))
(defun ts-nb-huong-cang (k)      ; huong day banh de day cang them
  (let* ((a (ts-nb-giua k)) (s (if (> (third k) 0) 1 -1))) (list (* s (sin a)) (- (* s (cos a))))))
(defun ts-nb-doi (ma ds j dai)   ; can doi banh thu j bao nhieu (duong = cang them) de day dai dung bang dai, nil neu khong duoc
  (let* ((d (ts-nb-duong (ts-nb-rs ma ds))) (h (ts-nb-huong-cang (nth j d))) (a -40.0d0) (b 40.0d0))
    (flet ((f (x) (let* ((m (copy-list ds)) (w (nth j ds)) (v nil)) (setf (nth j m) (list (+ (first w) (* x (first h))) (+ (second w) (* x (second h))) (third w) (fourth w))) (setq v (ts-nb-duong (ts-nb-rs ma m))) (if (keywordp (first v)) nil (ts-nb-dai ma m v)))))
      ;; thu hep vao doan con lap duoc
      (loop (when (or (f a) (> a -0.1)) (return)) (setq a (* a 0.8)))
      (loop (when (or (f b) (< b 0.1)) (return)) (setq b (* b 0.8)))
      (let ((fa (f a)) (fb (f b)))
        (if (or (null fa) (null fb) (> fa dai) (< fb dai)) nil
          (progn (dotimes (i 50) (let* ((m (/ (+ a b) 2)) (v (f m))) (if (or (null v) (< v dai)) (setq a m) (setq b m)))) (/ (+ a b) 2)))))))

;; ---- danh sach banh dang bam
(defvar *ts-nb-ds* nil)          ; ((truc z ben-chon)...) theo thu tu bam; ben-chon "AUTO" "TRONG" "NGOAI"
(defvar *ts-nb-bo* nil) (defvar *ts-nb-g1* "") (defvar *ts-nb-g2* "") (defvar *ts-nb-g3* "") (defvar *ts-nb-g4* "") (defvar *ts-nb-loi* "")
(defvar *ts-nb-giu* nil) (defvar *ts-nb-moi* nil) ; giu: o nhap lan truoc khi chua dung duoc; moi: lan nay co dung duoc khong
(defvar *ts-nb-xh* nil)          ; hinh xem truoc
(defun ts-nb-xoa-xem () (when *ts-nb-xh* (sd-delete-feedback-elem *ts-nb-xh*) (setq *ts-nb-xh* nil) (sd-redraw-vp (sd-inq-current-vp))))
(defun ts-nb-cung-truc-p (x y) (and (> (abs (ts-dl-d (third x) (third y))) 0.9999) (< (first (ts-sl-lech (fourth y) (fourth x) (third x))) 0.5)))
(defun ts-nb-he ()               ; (goc x y n): he truc theo banh dau, x ve banh hai
  (let* ((a (first (first *ts-nb-ds*))) (e (ts-td-dau a)) (n (second e)) (b (first (second *ts-nb-ds*))) (v (sd-vec-subtract (fourth b) (first e))) (v (sd-vec-subtract v (sd-vec-scale n (ts-dl-d v n)))) (x (ts-nh-huong v)))
    (list (first e) x (sd-vec-cross-product n x) n)))
(defun ts-nb-xep (he)            ; ((x y ben z thu-tu-bam)...) nguoc chieu kim dong ho, banh dau van dung dau
  (let* ((l nil) (i 0) (s 0) (n (length *ts-nb-ds*)))
    (dolist (w *ts-nb-ds*) (setq i (+ i 1)) (let ((v (sd-vec-subtract (fourth (first w)) (first he)))) (push (list (* 1.0d0 (ts-dl-d v (second he))) (* 1.0d0 (ts-dl-d v (third he))) (third w) (second w) i) l)))
    (setq l (nreverse l))
    (dotimes (k n) (let ((a (nth k l)) (b (nth (mod (+ k 1) n) l))) (setq s (+ s (- (* (first a) (second b)) (* (first b) (second a)))))))
    (when (< s -0.001) (setq l (cons (first l) (reverse (rest l)))))
    (let ((kq nil))
      (dotimes (k n)
        (let* ((p (nth (mod (+ k n -1) n) l)) (a (nth k l)) (q (nth (mod (+ k 1) n) l)) (c (- (* (- (first a) (first p)) (- (second q) (second a))) (* (- (second a) (second p)) (- (first q) (first a))))))
          (push (list (first a) (second a) (cond ((equal (third a) "TRONG") 1) ((equal (third a) "NGOAI") -1) ((< c -0.001) -1) (t 1)) (fourth a) (fifth a)) kq)))
      (nreverse kq))))
(defun ts-nb-m (ma w b)          ; so do ve cua banh w: nhu ts-td-banh, con lan thi r la ban kinh that
  (let ((l (ts-td-l ma)))
    (if (or (eq (second l) :xich) (> (third w) 0)) (ts-td-banh ma (fourth w) b)
      (let ((d (ts-nb-d-lan ma (fourth w)))) (list (/ d 2.0d0) d (+ b 5) 0 (+ b 5) 0 (- d 6) t)))))
(defun ts-nb-tinh (ma ban mat)
  (setq *ts-nb-bo* nil *ts-nb-g1* (format nil "~D" (length *ts-nb-ds*)) *ts-nb-g2* "" *ts-nb-g3* "" *ts-nb-g4* "" *ts-nb-loi* "")
  (let ((b (if (ts-td-xich-p ma) 0 (ts-nh-so ban))) (tr (first (first *ts-nb-ds*))))
    (cond
      ((< (length *ts-nb-ds*) 2) (setq *ts-nb-loi* (ts-vn "Hãy bấm ít nhất hai trục, theo đúng thứ tự dây đi qua.")))
      ((find-if #'(lambda (w) (< (abs (ts-dl-d (third (first w)) (third tr))) 0.99999)) *ts-nb-ds*) (setq *ts-nb-g4* (ts-vn "Không song song") *ts-nb-loi* (ts-vn "Các trục không song song nên không lắp được.")))
      ((find-if #'(lambda (w) (or (not (integerp (second w))) (< (second w) 8) (> (second w) 200))) *ts-nb-ds*) (setq *ts-nb-g4* (ts-vn "Răng 8 đến 200") *ts-nb-loi* (ts-vn "Số răng phải từ 8 đến 200.")))
      (t
       (let* ((he (ts-nb-he)) (ds (ts-nb-xep he)) (d (ts-nb-duong (ts-nb-rs ma ds))) (l (ts-td-l ma)) (p (third l)) (va (if (eq (second l) :xich) 2 (* 2 (seventh l)))) (lo nil))
         ;; banh cham nhau
         (let ((m ds)) (loop (when (null m) (return)) (let ((w (first m))) (dolist (v (rest m)) (let ((c (sqrt (+ (expt (- (first w) (first v)) 2) (expt (- (second w) (second v)) 2))))) (when (<= c (+ 0.5 (/ (+ (second (ts-nb-m ma w b)) (second (ts-nb-m ma v b)) va) 2.0))) (setq d (list :cham2 (fifth w) (fifth v))))))) (setq m (rest m))))
         (cond
           ((eq (first d) :cham2) (setq *ts-nb-g4* (format nil "B~D ~A B~D" (second d) (ts-vn "chạm") (third d)) *ts-nb-loi* (format nil "~A ~D ~A ~D ~A" (ts-vn "Bánh") (second d) (ts-vn "và bánh") (third d) (ts-vn "chạm nhau. Hãy giảm số răng."))))
           ((member (first d) '(:loi :cham)) (let ((i (fifth (nth (- (second d) 1) ds)))) (setq *ts-nb-g4* (format nil "~A ~D" (ts-vn "Dây hụt bánh") i) *ts-nb-loi* (format nil "~A ~D. ~A" (ts-vn "Dây không chạm tới bánh") i (ts-vn "Hãy đổi Dây ôm của bánh đó, hoặc tăng số răng.")))))
           ((eq (first d) :cheo) (setq *ts-nb-g4* (ts-vn "Dây bị chéo") *ts-nb-loi* (ts-vn "Dây tự cắt nhau. Hãy bấm lại các trục theo đúng thứ tự dây đi qua.")))
           (t
            (let* ((dai (ts-nb-dai ma ds d)) (n (if (and (integerp mat) (> mat 0)) mat (if (eq (second l) :xich) (* 2 (round (/ dai p 2))) (round (/ dai p)))))
                   ;; banh de chinh: banh om lung cuoi cung, khong co thi banh bam sau cung
                   (j (let ((k nil) (c 0)) (dotimes (i (length ds)) (when (and (< (third (nth i ds)) 0) (> (fifth (nth i ds)) c)) (setq k i c (fifth (nth i ds))))) (or k (position (length ds) ds :key #'fifth))))
                   (x (ts-nb-doi ma ds j (* n p))))
              (setq *ts-nb-g2* (if (eq (second l) :xich) (format nil "~D ~A" n (ts-vn "mắt")) (format nil "~A (~D ~A)" (ts-td-so2 (* n p)) n (ts-vn "răng"))))
              (setq *ts-nb-g3* (cond ((null x) (ts-vn "Không chỉnh được")) ((< (abs x) 0.05) (ts-vn "Vừa đúng")) (t (format nil "B~D ~A ~A" (fifth (nth j ds)) (if (> x 0) (ts-vn "căng") (ts-vn "nới")) (ts-td-so2 (abs x))))))
              (do ((w ds (rest w)) (k d (rest k))) ((null w))
                (let* ((v (first w)) (i (fifth v)) (m (ts-nb-m ma v b)) (dk (second (first (nth (- i 1) *ts-nb-ds*)))) (lan (and (< (third v) 0) (eq (second l) :dai))) (an (/ (* (sixth (first k)) (fourth v)) 2 pi)))
                  (cond ((>= dk (- (second m) (if lan 2 (+ 4 (* 2 (fourth l)))))) (setq *ts-nb-g4* (format nil "B~D: ~A" i (ts-vn "trục to")) *ts-nb-loi* (format nil "~A ~D. ~A" (ts-vn "Trục to hơn bánh") i (ts-vn "Hãy tăng số răng.")) lo :hong))
                        ((eq lo :hong) nil)
                        ((> dk (+ (seventh m) 0.01)) (push (format nil "~A ~D ~A Ø~A, ~A Ø~A." (ts-vn "Bánh") i (ts-vn "chỉ khoét lỗ được tới") (ts-td-so2 (seventh m)) (ts-vn "trong khi trục là") (ts-td-so2 dk)) lo))
                        ((null (eighth m)) (push (format nil "~A ~D ~A" (ts-vn "Bảng KANA không có sẵn nhông") (fourth v) (ts-vn "răng, phải đặt làm.")) lo))
                        ((and (> (third v) 0) (< an 5)) (push (format nil "~A ~D ~A ~D ~A" (ts-vn "Bánh") i (ts-vn "chỉ ăn khớp") (floor an) (ts-vn "răng, dễ nhảy răng khi tải nặng.")) lo)))))
              (unless (eq lo :hong)
                (when lo (setq *ts-nb-g4* (ts-vn "Có, bấm OK")))
                (setq *ts-nb-loi* (format nil "~{~A~^ ~}" (reverse lo)) *ts-nb-bo* (list ma b he ds d n))))))))))
  *ts-nb-bo*)
(defun ts-nb-xem (cach)          ; ve tam duong day va tam banh ngay tren man hinh
  (ts-nb-xoa-xem)
  (when *ts-nb-bo*
    (let* ((v *ts-nb-bo*) (he (third v)) (d (fifth v)) (ds (fourth v)) (m (ts-nb-m (first v) (first ds) (second v))) (z (- (+ cach (/ (third m) 2.0d0)))) (e (sd-create-feedback-elem :color (ts-td-mau 1 0.5 0))) (i 0) (n (length d)))
      (setq *ts-nb-xh* e)
      (labels ((d3 (p) (sd-vec-add (first he) (sd-vec-add (sd-vec-scale (second he) (first p)) (sd-vec-add (sd-vec-scale (third he) (second p)) (sd-vec-scale (fourth he) z)))))
               (q (a b mau) (setq i (+ i 1)) (sd-create-feedback-elem-cut-pyramid (d3 a) (d3 b) 3 3 e i :facets 4 :color mau)))
        (dotimes (k n)
          (let* ((a (nth k d)) (b (nth (mod (+ k 1) n) d)) (s (max 1 (ceiling (/ (sixth a) 0.3)))) (g (if (> (third a) 0) 1 -1)) (t0 (ts-nb-tt a 0 (fourth a))))
            (dotimes (u s) (let ((t1 (ts-nb-tt a 0 (+ (fourth a) (* g (sixth a) (/ (+ u 1.0d0) s)))))) (q t0 t1 (ts-td-mau 1 0.5 0)) (setq t0 t1)))
            (q t0 (ts-nb-tt b 0 (fourth b)) (ts-td-mau 1 0.5 0)))))
      (sd-show-feedback-elem e) (sd-redraw-vp (sd-inq-current-vp)))))

;; ---- dung hinh
(defun ts-nb-con-lan (ma ds d b) ; tam con lan xich tren cac nhip thang
  (let* ((l (ts-td-l ma)) (p (third l)) (n (length d)) (kq nil))
    (dotimes (i n)
      (let* ((a (nth i d)) (c (nth (mod (+ i 1) n) d)) (dai (seventh a)) (p0 (ts-nb-tt a 0 (fifth a))) (p1 (ts-nb-tt c 0 (fourth c))))
        (flet ((tranh (w k) (let ((h (/ (+ (second (ts-nb-m ma w b)) (fourth l)) 2.0d0))) (+ 0.3 (sqrt (max 0 (- (* h h) (* (third k) (third k)))))))))
          (let* ((u (tranh (nth i ds) a)) (v (- dai (tranh (nth (mod (+ i 1) n) ds) c))) (m (if (> v u) (floor (/ (- v u) p)) -1)) (d0 (/ (- (+ u v) (* (max m 0) p)) 2)))
            (dotimes (j (+ m 1)) (let ((k (/ (+ d0 (* j p)) dai))) (push (list (+ (first p0) (* k (- (first p1) (first p0)))) (+ (second p0) (* k (- (second p1) (second p0))))) kq)))))))
    ;; khong nhip nao du cho: dat mot con o giua nhip dai nhat de hai ma xich dinh vao nhau
    (when (null kq) (let* ((i (position (apply #'max (mapcar #'seventh d)) d :key #'seventh)) (a (nth i d)) (c (nth (mod (+ i 1) n) d)) (p0 (ts-nb-tt a 0 (fifth a))) (p1 (ts-nb-tt c 0 (fourth c)))) (push (list (/ (+ (first p0) (first p1)) 2) (/ (+ (second p0) (second p1)) 2)) kq)))
    kq))
;; luon dun theo chieu +Z: dun nguoc thi mat ve bi lat guong
(defun ts-nb-hinh-day (ma b ds d)
  (let* ((l (ts-td-l ma)) (giua (/ (third (ts-nb-m ma (first ds) b)) -2.0d0)))
    (if (eq (second l) :xich)
        (let* ((h (/ (seventh l) 2.0d0)) (w (/ (fifth l) 2.0d0)) (k (eighth l)) (tam (ts-nb-con-lan ma ds d b)))
          (flet ((ma-xich () (and (ts-nb-ve d h) (ts-nb-ve d (- h)))))
            (and (ts-bl-khoi #'ma-xich (+ giua w) k)
                 (ts-bl-khoi #'(lambda () (let ((ok t)) (dolist (x tam) (unless (ts-dl-tron (first x) (second x) (fourth l)) (setq ok nil))) ok)) (- giua w (* 0.5 k)) (+ (* 2 w) k))
                 (ts-bl-khoi #'ma-xich (- giua w k) k))))
      (let* ((trong (/ (fourth l) -2.0d0)) (ngoai (+ trong (- (sixth l) (fifth l)))))
        (ts-bl-khoi #'(lambda () (and (ts-nb-ve d ngoai) (ts-nb-ve d trong))) (- giua (/ b 2.0d0)) b)))))
(defun ts-nb-ghi-chuoi (ma b ds) (format nil "~A ~D~{ ~A~}" ma b (mapcar #'(lambda (w) (format nil "~,4F ~,4F ~D ~D" (first w) (second w) (third w) (fourth w))) ds)))
(defun ts-nb-trong-p (w) (or (> (third w) 0)))
(defun ts-td-dung-lui (ds-cho)   ; ds-cho: ((diem day tong vao?)...) kiem cho trong tren truc, tra ve doan phai lui them hoac nil
  (let ((t0 nil)) (dolist (c ds-cho) (let ((x (if (fifth c) (ts-td-vuong (first c) (sixth c) (- (third c)) 0 (fourth c)) (ts-td-vuong (first c) (sixth c) (- (second c)) (- (third c) (second c)) (fourth c))))) (when x (setq t0 (max (or t0 0) x))))) t0))
(defun ts-td-cau-vuong (cach lui) (format nil "~A ~D ~A" (ts-vn "Chỗ này trên trục đã có bánh khác. Hãy để Cách đầu trục từ") (ceiling (+ cach lui)) (ts-vn "trở lên, hoặc bấm đầu trục bên kia.")))
(defun ts-nb-hut (tr diem n day ten) ; truc co dai toi cho lap khong
  (let ((v (second (ts-sl-lech (sd-vec-subtract diem (sd-vec-scale n (/ day 2.0d0))) (fourth tr) (third tr))))) (if (or (< v (fifth tr)) (> v (sixth tr))) (format nil "~A ~A" ten (ts-vn "không dài tới chỗ lắp bánh.")) nil)))
(defun ts-td-xong (moi can cu tr wp cp) ; don dep chung: du thi bo bo cu, thieu thi bo phan moi. t neu du
  (let ((du (= (length moi) can)))
    (when (and cp (find cp cu :test #'equalp)) (setq cp nil))
    (dolist (x (if du cu moi)) (setq *ts-bl-t* x) (ts-nh-do '(delete_3d *ts-bl-t*)))
    (when du (setq *ts-td-moi* moi))
    ;; manh tam con sot o goc cay
    (dolist (x (sd-inq-obj-children (sd-pathname-to-obj "/"))) (when (and (sd-inq-part-p x) (eql 0 (search "TKC_MAU" (sd-inq-obj-basename x)))) (setq *ts-bl-t* x) (ts-nh-do '(delete_3d *ts-bl-t*))))
    (setq *ts-bl-t* (or cp tr)) (let ((e *ts-nh-loi*)) (ts-nh-do '(current_part *ts-bl-t*)) (setq *ts-nh-loi* e))
    (when wp (setq *ts-nh-cu* wp) (ts-nh-do '(current_wp *ts-nh-cu*)))
    (ts-cay-moi) du))
(defun ts-nb-chung (l)           ; cum chung nho nhat cua nhieu chi tiet
  (let ((c (ts-td-chung (first l) (second l)))) (dolist (p (cddr l)) (loop (when (or (equal (sd-inq-obj-pathname c) "/") (ts-nb-trong-cum-p p c)) (return)) (setq c (or (sd-inq-parent-obj c) (sd-pathname-to-obj "/"))))) c))
(defun ts-nb-trong-cum-p (p c) (let ((k (sd-inq-parent-obj p))) (loop (cond ((null k) (return nil)) ((equalp k c) (return t))) (setq k (sd-inq-parent-obj k)))))
(defun ts-nb-lam (cach moay thay)
  (if (null *ts-nb-bo*) *ts-nb-loi*
    (let* ((v *ts-nb-bo*) (ma (first v)) (b (second v)) (he (third v)) (ds (fourth v)) (d (fifth v)) (so (sixth v)) (n (fourth he)) (o (sd-vec-add (first he) (sd-vec-scale n (- cach)))) (xich (ts-td-xich-p ma))
           (vao (equal moay "VAO")) (co (not (equal moay "KHONG"))) (pts nil) (cu nil) (nhom nil) (luu *ts-nb-loi*) (lui nil)
           (cha (ts-nb-chung (mapcar #'(lambda (w) (first (first w))) *ts-nb-ds*))) (wp (ts-goi "SD-INQ-CURR-WP")) (cp (ts-goi "SD-INQ-CURR-PART")) (moi nil) (tr (first (first (first *ts-nb-ds*)))))
      (dolist (w ds) (push (sd-vec-add o (sd-vec-add (sd-vec-scale (second he) (first w)) (sd-vec-scale (third he) (second w)))) pts)) (setq pts (nreverse pts))
      (when (equal thay "THAY") (setq cu (ts-td-cu-nhieu pts n ma o)))
      (setq lui (ts-td-dung-lui (mapcar #'(lambda (w p) (let ((m (ts-nb-m ma w b))) (list p (third m) (if (and co (or xich (> (third w) 0))) (fifth m) (third m)) cu (or vao (not co)) n))) ds pts)))
      (if lui (ts-td-cau-vuong cach lui)
        (progn
          (setq *ts-nh-loi* "")
          ;; gom banh giong nhau de dung mot lan
          (do ((w ds (rest w)) (p pts (rest p))) ((null w))
            (let* ((x (first w)) (m (ts-nb-m ma x b)) (dk (second (first (nth (- (fifth x) 1) *ts-nb-ds*)))) (lan (and (not xich) (< (third x) 0))) (z (fourth x)) (mo (and co (not lan)))
                   (ten (cond (xich (format nil "NHONG XICH ~A~D LO ~A" (if co ma (concatenate 'string (subseq ma 0 2) "A")) z (ts-td-so2 dk))) (lan (format nil "CON LAN DAI ~A D~D B~D LO ~A" ma (second m) b (ts-td-so2 dk))) (t (format nil "PULY ~DT ~A B~D LO ~A~A" z ma b (ts-td-so2 dk) (if co "" " PHANG")))))
                   (cho (if (or vao (not mo)) (list (first p) n (second he)) (list (sd-vec-add (first p) (sd-vec-scale n (- (third m)))) (sd-vec-scale n -1) (second he)))) (g (assoc ten nhom :test #'equal)))
              (if g (setf (third g) (cons cho (third g)))
                (push (list ten (if lan #'(lambda () (ts-bl-khoi #'(lambda () (ts-bl-vanh dk (second m))) 0 (- (third m)))) #'(lambda () (ts-td-hinh-banh ma z m dk co))) (list cho)) nhom))))
          (dolist (g (reverse nhom)) (setq moi (append moi (remove nil (ts-td-dat (first g) (second g) (third g) cha)))))
          (when (= (length moi) (length ds))
            (setq moi (append (remove nil (ts-td-dat (if xich (format nil "DAY XICH ~A ~D MAT" (subseq ma 0 2) so) (format nil "DAY DAI ~A ~A B~D" ma (ts-td-so2 (* so (third (ts-td-l ma)))) b))
                                                     #'(lambda () (and (ts-nb-hinh-day ma b ds d) (progn (ts-tkc-ghi *ts-bl-p* "TKC_TD" :D (ts-nb-ghi-chuoi ma b ds) :V "1") t))) (list (list o n (second he))) cha)) moi)))
          (if (setq *ts-nb-moi* (ts-td-xong moi (+ 1 (length ds)) cu tr wp cp))
              (let ((g (if (equal luu "") nil (list luu))))
                (do ((w ds (rest w)) (p pts (rest p))) ((null w)) (let ((h (ts-nb-hut (first (nth (- (fifth (first w)) 1) *ts-nb-ds*)) (first p) n (third (ts-nb-m ma (first w) b)) (format nil "~A ~D" (ts-vn "Trục của bánh") (fifth (first w)))))) (when h (setq g (append g (list h))))))
                (if g (format nil "~A~{ ~A~}" (ts-vn "Đã dựng xong. Lưu ý:") g) nil))
            (format nil "~A ~A" (ts-vn "Không dựng được bộ truyền động.") *ts-nh-loi*)))))))

;; ---- cac bo day trong may, dang chung: (ma ban goc x y n ds(x y ben z) d cac-chi-tiet-banh day)
(defun ts-nb-doc-so (s) (let ((v (ts-nh-so s))) (if v (* 1.0d0 v) 0.0d0)))
(defun ts-nb-cac-day ()
  (let* ((tat (remove-if-not #'ts-td-cua (ts-bl-duyet (sd-pathname-to-obj "/")))) (banh (remove-if-not #'(lambda (p) (eq (ts-td-cua p) :banh)) tat)) (cu (ts-td-cac-bo)) (kq nil))
    (dolist (p tat)
      (when (eq (ts-td-cua p) :day)
        (let* ((g (ts-bl-toan p 0 0 0)) (x (sd-vec-subtract (ts-bl-toan p 1 0 0) g)) (n (sd-vec-subtract (ts-bl-toan p 0 0 1) g)) (y (sd-vec-cross-product n x)) (c (ts-tkc-doc p "TKC_TD" :D)) (ma nil) (b 0) (ds nil))
          (if (equal c "")
              (let ((q (find-if #'(lambda (k) (and (< (sd-vec-length (sd-vec-subtract (sixth k) g)) 0.01) (> (ts-dl-d (seventh k) x) 0.9999))) cu)))
                (when q (setq ma (first q) b (fourth q) ds (list (list 0.0d0 0.0d0 1 (second q)) (list (* 1.0d0 (fifth q)) 0.0d0 1 (third q))))))
            (let ((l (ts-td-tu c)))
              (setq ma (first l) b (ts-nh-so (second l)) l (cddr l))
              (loop (when (null (fourth l)) (return)) (push (list (ts-nb-doc-so (first l)) (ts-nb-doc-so (second l)) (ts-nh-so (third l)) (ts-nh-so (fourth l))) ds) (setq l (nthcdr 4 l)))
              (setq ds (nreverse ds))))
          (when (and ma (ts-td-l ma) (> (length ds) 1))
            (let ((d (ts-nb-duong (ts-nb-rs ma ds))))
              (unless (keywordp (first d))
                (push (list ma b g x y n ds d
                            (mapcar #'(lambda (w) (let ((o (sd-vec-add g (sd-vec-add (sd-vec-scale x (first w)) (sd-vec-scale y (second w))))))
                                                    (find-if #'(lambda (q) (and (not (ts-td-rang-p q)) (ts-td-hop-p q p) (< (first (ts-sl-lech (ts-td-goc-p q) o n)) 0.5))) banh))) ds) p) kq)))))))
    (nreverse kq)))
(defun ts-td-cu-nhieu (pts n ma o) ; bo day cu chay tren cac truc nay: cung dung cac truc do, hoac chung tu hai truc va cung mat phang
  (let ((kq nil))
    (dolist (k (ts-nb-cac-day))
      (when (> (abs (ts-dl-d (sixth k) n)) 0.9999)
        (let* ((tam (mapcar #'(lambda (w) (sd-vec-add (third k) (sd-vec-add (sd-vec-scale (fourth k) (first w)) (sd-vec-scale (fifth k) (second w))))) (seventh k)))
               (trung (count-if #'(lambda (a) (find-if #'(lambda (b) (< (first (ts-sl-lech a b n)) 0.5)) pts)) tam)) (lech (abs (ts-dl-d (sd-vec-subtract (third k) o) n))))
          (when (or (= trung (length tam) (length pts)) (and (>= trung 2) (equal (first k) ma) (< lech 20))) (push (tenth k) kq) (dolist (b (ninth k)) (when b (push b kq)))))))
    (remove-duplicates kq :test #'equalp)))

;; ---- banh rang thang, goc ap luc 20 do
(defun ts-br-inv (ro rb) (let ((a (acos (min 1.0d0 (/ rb ro))))) (- (tan a) a)))
(defun ts-br-ve (m z)            ; bien dang than khai, rang thu nhat nam tren truc x
  (let* ((r (/ (* m z 1.0d0) 2)) (ra (+ r m)) (rf (- r (* 1.25 m))) (a0 (/ pi 9)) (rb (* r (cos a0))) (r0 (max rb rf)) (bu (/ (* 2 pi) z)) (ps (+ (- (/ pi 2 z) (/ (* 0.02 m) r)) (- (tan a0) a0))) (rm (/ (+ r0 ra) 2)) (g0 (- ps (ts-br-inv r0 rb))) (gm (- ps (ts-br-inv rm rb))) (ga (max 0.0005 (- ps (ts-br-inv ra rb)))) (ok t))
    (flet ((ln (p q) (unless (ts-dl-thang (first p) (second p) (first q) (second q)) (setq ok nil))) (ar (p q k) (unless (ts-dl-cung (first p) (second p) (first q) (second q) (first k) (second k)) (setq ok nil))))
      (dotimes (i z)
        (let ((a (* i bu)))
          (when (> (- r0 rf) 0.001) (ln (ts-td-cuc rf (- a g0)) (ts-td-cuc r0 (- a g0))))
          (ar (ts-td-cuc r0 (- a g0)) (ts-td-cuc ra (- a ga)) (ts-td-cuc rm (- a gm)))
          (ar (ts-td-cuc ra (- a ga)) (ts-td-cuc ra (+ a ga)) (ts-td-cuc ra a))
          (ar (ts-td-cuc ra (+ a ga)) (ts-td-cuc r0 (+ a g0)) (ts-td-cuc rm (+ a gm)))
          (when (> (- r0 rf) 0.001) (ln (ts-td-cuc r0 (+ a g0)) (ts-td-cuc rf (+ a g0))))
          (ar (ts-td-cuc rf (+ a g0)) (ts-td-cuc rf (- (+ a bu) g0)) (ts-td-cuc rf (+ a (/ bu 2)))))))
    ok))
(defun ts-br-hinh (m z b d moay)
  (let ((x (ts-br-so m z b)))
    (and (ts-bl-khoi #'(lambda () (and (ts-br-ve m z) (ts-dl-tron 0 0 d))) 0 (- b))
         (or (not moay) (<= (fourth x) (+ d 3)) (ts-bl-khoi #'(lambda () (ts-bl-vanh d (min (fourth x) (max (* 1.8 d) (+ d 12))))) (- b) (- b (fifth x)))))))
(defun ts-br-cac () (remove-if-not #'ts-td-rang-p (ts-bl-duyet (sd-pathname-to-obj "/"))))
(defun ts-br-khop-p (a b)        ; hai banh rang dang an khop: cung module, khoang cach truc gan dung, be day gap nhau
  (let* ((x (ts-br-doc a)) (y (ts-br-doc b)) (n (ts-td-z-p a)) (c (/ (* (first x) (+ (second x) (second y))) 2.0d0)))
    (and (= (first x) (first y)) (> (abs (ts-dl-d n (ts-td-z-p b))) 0.9999) (< (abs (- (first (ts-sl-lech (ts-td-goc-p b) (ts-td-goc-p a) n)) c)) (* 0.8 (first x)))
         (let ((u (ts-td-mat-rang a n)) (v (ts-td-mat-rang b n))) (> (- (min (second u) (second v)) (max (first u) (first v))) 0.1)))))
(defun ts-br-tren (tr ds) (remove-if-not #'(lambda (p) (and (> (abs (ts-dl-d (ts-td-z-p p) (third tr))) 0.9999) (< (first (ts-sl-lech (ts-td-goc-p p) (fourth tr) (third tr))) 0.5))) ds))

(defvar *ts-br-1* nil) (defvar *ts-br-2* nil) (defvar *ts-br-bo* nil) (defvar *ts-br-loi* "") (defvar *ts-br-g* nil)
(defun ts-br-xem (thay)          ; ((banh-cu-can-bo) dung-lai-1 dung-lai-2): banh rang da co tren hai truc
  (let* ((tat (ts-br-cac)) (l1 (ts-br-tren *ts-br-1* tat)) (l2 (ts-br-tren *ts-br-2* tat)) (cu nil))
    (when (equal thay "THAY") (dolist (a l1) (dolist (b l2) (when (ts-br-khop-p a b) (pushnew a cu :test #'equalp) (pushnew b cu :test #'equalp)))))
    ;; banh con an voi truc khac thi giu, dung lai
    (let* ((ngoai (remove-if #'(lambda (p) (or (find p l1 :test #'equalp) (find p l2 :test #'equalp))) tat)) (ban (remove-if-not #'(lambda (p) (find-if #'(lambda (q) (ts-br-khop-p p q)) ngoai)) (append l1 l2))))
      (setq cu (remove-if #'(lambda (p) (find p ban :test #'equalp)) cu))
      (list cu (first (remove-if #'(lambda (p) (find p cu :test #'equalp)) l1)) (first (remove-if #'(lambda (p) (find p cu :test #'equalp)) l2))))))
(defun ts-br-tinh (m i z1 z2 b thay moi) ; moi: :bo qua banh da co. *ts-br-g*: (rang ti-so dang can doi luu-y)
  (setq *ts-br-bo* nil *ts-br-loi* "" *ts-br-g* (list "" "" "" "" "" ""))
  (flet ((g (k s) (setf (nth k *ts-br-g*) s)))
    (cond
      ((null *ts-br-1*) (setq *ts-br-loi* (ts-vn "Hãy bấm vào trục chủ động.")))
      ((null *ts-br-2*) (setq *ts-br-loi* (ts-vn "Hãy bấm vào trục bị động.")))
      ((< (abs (ts-dl-d (third *ts-br-1*) (third *ts-br-2*))) 0.99999) (g 5 (ts-vn "Không song song")) (setq *ts-br-loi* (ts-vn "Hai trục không song song. Nút này chỉ làm bánh răng thẳng.")))
      ((not (and (numberp b) (> b 0) (numberp i) (> i 0))) (g 5 (ts-vn "Xem lại số gõ")) (setq *ts-br-loi* (ts-vn "Bề dày và tỉ số phải lớn hơn 0.")))
      (t
       (let* ((e (ts-td-dau *ts-br-1*)) (n (second e)) (c (first (ts-sl-lech (fourth *ts-br-2*) (first e) n))) (co (if (eq moi :moi) (list nil nil nil) (ts-br-xem thay))) (p1 (second co)) (p2 (third co)) (tong (round (/ (* 2 c) m))) (luu nil))
         (when p1 (let ((x (ts-br-doc p1))) (if (= (first x) m) (setq z1 (second x) luu (list (format nil "~A ~D ~A" (ts-vn "Trục chủ động đã có bánh") z1 (ts-vn "răng, máy dùng lại bánh đó.")))) (setq p1 nil))))
         (when p2 (let ((x (ts-br-doc p2))) (if (= (first x) m) (setq z2 (second x) luu (append luu (list (format nil "~A ~D ~A" (ts-vn "Trục bị động đã có bánh") z2 (ts-vn "răng, máy dùng lại bánh đó."))))) (setq p2 nil))))
         (cond ((and (> z1 0) (> z2 0)) nil) ((> z1 0) (setq z2 (- tong z1))) ((> z2 0) (setq z1 (- tong z2))) (t (setq z1 (round (/ tong (+ 1 i))) z2 (- tong z1))))
         (g 2 (format nil "~A mm" (ts-td-so2 c)))
         (cond
           ((< c 1) (g 5 (ts-vn "Trùng một trục")) (setq *ts-br-loi* (ts-vn "Hai lần bấm trúng cùng một trục, hãy bấm hai trục khác nhau.")))
           ((or (< z1 8) (< z2 8)) (g 0 (format nil "~D / ~D" z1 z2)) (g 5 (ts-vn "Ít răng quá")) (setq *ts-br-loi* (ts-vn "Bánh nhỏ dưới 8 răng. Hãy chọn module nhỏ hơn hoặc giảm tỉ số.")))
           ((or (> z1 300) (> z2 300)) (g 5 (ts-vn "Nhiều răng quá")) (setq *ts-br-loi* (ts-vn "Quá 300 răng. Hãy chọn module lớn hơn.")))
           (t
            (let* ((c2 (/ (* m (+ z1 z2)) 2.0d0)) (x (- c2 c)) (d1 (second *ts-br-1*)) (d2 (second *ts-br-2*)) (hong nil))
              (g 0 (format nil "~D / ~D" z1 z2)) (g 1 (format nil "1 : ~A" (ts-td-so2 (/ z2 (float z1))))) (g 3 (format nil "~A mm" (ts-td-so2 c2)))
              (g 4 (if (< (abs x) 0.005) (ts-vn "Vừa đúng") (format nil "~A ~A mm" (if (> x 0) (ts-vn "Ra") (ts-vn "Vào")) (ts-td-so2 (abs x)))))
              (when (> (abs x) (* 0.8 m)) (setq hong t) (g 5 (ts-vn "Không khớp")) (setq *ts-br-loi* (format nil "~A ~A mm, ~A ~A mm. ~A" (ts-vn "Với số răng này trục phải cách") (ts-td-so2 c2) (ts-vn "đang cách") (ts-td-so2 c) (ts-vn "Hãy để một trong hai ô răng là 0 cho máy tự tính."))))
              (dolist (w (list (list d1 z1 p1) (list d2 z2 p2)))
                (when (and (null hong) (null (third w)) (>= (first w) (- (* m (second w)) (* 4 m)))) (setq hong t) (g 5 (ts-vn "Trục to hơn bánh")) (setq *ts-br-loi* (ts-vn "Trục to hơn bánh. Hãy tăng số răng hoặc module."))))
              (unless hong
                (when (< (min z1 z2) 17) (setq luu (append luu (list (ts-vn "Bánh dưới 17 răng nên chân răng dễ bị cắt lẹm, hỏi lại nơi gia công.")))))
                (when (> (abs x) 0.02) (setq luu (append luu (list (format nil "~A ~A mm ~A" (ts-vn "Cần dời trục") (ts-td-so2 (abs x)) (if (> x 0) (ts-vn "ra xa nhau để răng không cấn.") (ts-vn "lại gần nhau để hết rơ.")))))))
                (when luu (g 5 (ts-vn "Có, bấm OK")))
                (setq *ts-br-loi* (format nil "~{~A~^ ~}" luu) *ts-br-bo* (list m z1 z2 b c e (first co) p1 p2))))))))))
  *ts-br-bo*)
(defun ts-br-quay (u v a) (sd-vec-add (sd-vec-scale u (cos a)) (sd-vec-scale v (sin a))))
(defun ts-br-pha (p u n zb)      ; huong x cua banh moi (zb rang, nam ve phia u cua banh p) de rang cai vao ke rang cua p
  (let* ((za (second (ts-br-doc p))) (x (sd-vec-subtract (ts-bl-toan p 1 0 0) (ts-td-goc-p p))) (v (sd-vec-cross-product n u)) (al (atan (ts-dl-d x v) (ts-dl-d x u))) (bu (/ (* 2 pi) za)) (al (- al (* bu (round (/ al bu))))) (w (sd-vec-scale u -1)))
    (ts-br-quay w (sd-vec-cross-product n w) (+ (- (/ (* al za) zb)) (/ pi zb)))))
(defun ts-br-lam (cach moay)
  (if (null *ts-br-bo*) *ts-br-loi*
    (let* ((v *ts-br-bo*) (m (nth 0 v)) (z1 (nth 1 v)) (z2 (nth 2 v)) (b (nth 3 v)) (e (nth 5 v)) (cu (nth 6 v)) (p1 (nth 7 v)) (p2 (nth 8 v)) (n (second e)) (luu *ts-br-loi*) (vao (equal moay "VAO")) (co (not (equal moay "KHONG")))
           (p0 (or p1 p2)) (mat (if p0 (second (ts-td-mat-rang p0 n)) nil)) (o1 (sd-vec-add (first e) (sd-vec-scale n (- cach)))) (o1 (if mat (sd-vec-add o1 (sd-vec-scale n (- mat (ts-dl-d (sd-vec-subtract o1 (ts-nh-diem 0 0 0)) n)))) o1))
           (w (sd-vec-subtract (fourth *ts-br-2*) o1)) (w (sd-vec-subtract w (sd-vec-scale n (ts-dl-d w n)))) (o2 (sd-vec-add o1 w)) (u (ts-nh-huong w)) (tong (fifth (ts-br-so m z1 b))) (cha (ts-td-chung (first *ts-br-1*) (first *ts-br-2*))) (wp (ts-goi "SD-INQ-CURR-WP")) (cp (ts-goi "SD-INQ-CURR-PART")) (moi nil) (lui nil))
      (flet ((cho (o x) (if (or vao (not co)) (list o n x) (list (sd-vec-add o (sd-vec-scale n (- b))) (sd-vec-scale n -1) x)))
             (ten (z d) (format nil "BANH RANG M~A Z~D B~A LO ~A~A" (ts-td-so2 m) z (ts-td-so2 b) (ts-td-so2 d) (if co "" " PHANG"))))
        (if (and p1 p2) (ts-vn "Hai trục này đã có bánh răng đang dùng cho chỗ khác, không có gì để dựng.")
          (progn
            (setq lui (ts-td-dung-lui (append (if p1 nil (list (list o1 b (if co tong b) cu (or vao (not co)) n))) (if p2 nil (list (list o2 b (if co tong b) cu (or vao (not co)) n))))))
            (if lui (if p0 (ts-vn "Chỗ cần lắp trên trục đã có bánh khác.") (ts-td-cau-vuong cach lui))
              (let* ((d1 (second *ts-br-1*)) (d2 (second *ts-br-2*)) (ur (sd-vec-scale u -1))
                     (x1 (if p2 (ts-br-pha p2 ur n z1) u)) (x2 (if p1 (ts-br-pha p1 u n z2) (ts-br-quay ur (sd-vec-cross-product n ur) (/ pi z2)))))
                (setq *ts-nh-loi* "")
                (if (and (null p1) (null p2) (= z1 z2) (< (abs (- d1 d2)) 0.001))
                    (setq moi (ts-td-dat (ten z1 d1) #'(lambda () (ts-br-hinh m z1 b d1 co)) (list (cho o1 x1) (cho o2 x2)) cha))
                  (progn (unless p1 (setq moi (ts-td-dat (ten z1 d1) #'(lambda () (ts-br-hinh m z1 b d1 co)) (list (cho o1 x1)) cha)))
                         (unless p2 (setq moi (append moi (ts-td-dat (ten z2 d2) #'(lambda () (ts-br-hinh m z2 b d2 co)) (list (cho o2 x2)) cha))))))
                (if (ts-td-xong (remove nil moi) (- 2 (if p1 1 0) (if p2 1 0)) cu (first *ts-br-1*) wp cp)
                    (let ((g (if (equal luu "") nil (list luu))) (h1 (ts-nb-hut *ts-br-1* o1 n b (ts-vn "Trục chủ động"))) (h2 (ts-nb-hut *ts-br-2* o2 n b (ts-vn "Trục bị động"))))
                      (when h1 (setq g (append g (list h1)))) (when h2 (setq g (append g (list h2))))
                      (if g (format nil "~A~{ ~A~}" (ts-vn "Đã dựng xong. Lưu ý:") g) nil))
                  (format nil "~A ~A" (ts-vn "Không dựng được bánh răng.") *ts-nh-loi*))))))))))

;; ---- chay thu chung. Truc: (diem huong toc-do); toc do tinh theo radian khi truc dau quay 1 radian
(defvar *ts-ch-truc* nil) (defvar *ts-ch-ket* nil)
(defun ts-ch-tim (p n) (dolist (s *ts-ch-truc* nil) (when (and (> (abs (ts-dl-d (second s) n)) 0.999) (< (first (ts-sl-lech p (first s) (second s))) 0.5)) (return (* (third s) (if (> (ts-dl-d (second s) n) 0) 1 -1))))))
(defun ts-ch-dat (p n w) (let ((c (ts-ch-tim p n))) (if c (when (> (abs (- c w)) (* 0.01 (max (abs c) (abs w)))) (setq *ts-ch-ket* t)) (push (list p n w) *ts-ch-truc*))))
(defun ts-ch-tam (k w) (sd-vec-add (third k) (sd-vec-add (sd-vec-scale (fourth k) (first w)) (sd-vec-scale (fifth k) (second w)))))
(defun ts-ch-ty (k w) (* (third w) (ts-nb-cung (first k) (fourth w) (third w)))) ; toc do day = toc do banh x so nay
(defun ts-ch-giai (day rang)     ; toc do moi truc; tra ve toc do day cua tung bo
  (setq *ts-ch-truc* nil *ts-ch-ket* nil)
  (let ((cap nil) (tu day) (con t))
    (let ((l rang)) (loop (when (null l) (return)) (dolist (b (rest l)) (when (ts-br-khop-p (first l) b) (push (list (first l) b) cap))) (setq l (rest l))))
    (loop
      (setq con nil)
      (dolist (k day)
        (let ((v (dolist (w (seventh k) nil) (let ((t0 (ts-ch-tim (ts-ch-tam k w) (sixth k)))) (when t0 (return (* t0 (ts-ch-ty k w))))))))
          (when v (dolist (w (seventh k)) (unless (ts-ch-tim (ts-ch-tam k w) (sixth k)) (setq con t)) (ts-ch-dat (ts-ch-tam k w) (sixth k) (/ v (ts-ch-ty k w)))))))
      (dolist (c cap)
        (let* ((a (first c)) (b (second c)) (n (ts-td-z-p a)) (wa (ts-ch-tim (ts-td-goc-p a) n)) (wb (ts-ch-tim (ts-td-goc-p b) n)) (ty (- (/ (second (ts-br-doc a)) (float (second (ts-br-doc b)))))))
          (cond ((and wa wb) (ts-ch-dat (ts-td-goc-p b) n (* wa ty))) (wa (setq con t) (ts-ch-dat (ts-td-goc-p b) n (* wa ty))) (wb (setq con t) (ts-ch-dat (ts-td-goc-p a) n (/ wb ty))))))
      (unless con
        ;; cum roi nhau: moi cum lay mot truc lam goc
        (let ((k (find-if #'(lambda (k) (null (ts-ch-tim (ts-ch-tam k (first (seventh k))) (sixth k)))) tu)) (c (find-if #'(lambda (c) (null (ts-ch-tim (ts-td-goc-p (first c)) (ts-td-z-p (first c))))) (reverse cap))))
          (cond (k (ts-ch-dat (ts-ch-tam k (first (seventh k))) (sixth k) 1.0d0) (setq con t)) (c (ts-ch-dat (ts-td-goc-p (first c)) (ts-td-z-p (first c)) 1.0d0) (setq con t)) (t (return))))))
    (values (mapcar #'(lambda (k) (let ((w (first (seventh k)))) (* (ts-ch-tim (ts-ch-tam k w) (sixth k)) (ts-ch-ty k w)))) day) cap)))
(defun ts-nb-tai (d ma ds s)     ; diem tren duong day cach diem dau mot doan s
  (let ((q nil) (n (length d)))
    (dotimes (i n)
      (let* ((k (nth i d)) (w (nth i ds)) (c (* (sixth k) (abs (third k)))) (g (if (> (third k) 0) 1 -1)))
        (when w nil)
        (cond (q nil) ((< s c) (setq q (ts-nb-tt k 0 (+ (fourth k) (* g (/ s (abs (third k)))))))) (t (setq s (- s c))
              (if (< s (seventh k)) (let ((a (ts-nb-tt k 0 (fifth k))) (u (/ s (seventh k))) (e (nth (mod (+ i 1) n) d))) (let ((b (ts-nb-tt e 0 (fourth e)))) (setq q (list (+ (first a) (* u (- (first b) (first a)))) (+ (second a) (* u (- (second b) (second a)))))))) (setq s (- s (seventh k))))))))
    (when ma nil)
    (or q (ts-nb-tt (first d) 0 (fourth (first d))))))
(defun ts-ch-thanh (p r day tong goc n dau) ; ba thanh quay ben ngoai hai mat banh p. Tra ve hinh tam
  (let* ((e (sd-create-feedback-elem :color dau)) (w (max 2 (* 0.09 r))) (x (sd-vec-subtract (ts-bl-toan p 1 0 0) (ts-td-goc-p p))) (y (sd-vec-cross-product n x)) (i 0)
         (nguoc (< (ts-dl-d (ts-td-z-p p) n) 0)) (o (ts-td-goc-p p)) (tren (if nguoc tong 0)) (duoi (if nguoc 0 (- tong))))
    (when (and day goc) (setq tren (max tren (+ (if nguoc (/ day 2.0) (/ day -2.0)) goc)) duoi (min duoi (- (if nguoc (/ day 2.0) (/ day -2.0)) goc))))
    (push e *ts-td-hd*)
    (dolist (a (list 0 (/ (* 2 pi) 3) (/ (* 4 pi) 3)))
      (let* ((k (if (= a 0) (* r 1.0d0) (* 0.55d0 r))) (h (sd-vec-scale (ts-br-quay x y a) k)))
        (dolist (z (list (+ tren (/ w 2)) (- duoi (/ w 2)))) (let ((c (sd-vec-add o (sd-vec-scale n z)))) (setq i (+ i 1)) (ts-td-que e i c (sd-vec-add c h) w dau)))))
    (sd-show-feedback-elem e)
    (let ((cu 0)) #'(lambda (g) (let ((da (- g cu))) (setq cu g) (sd-rotate-feedback-elem e x (ts-br-quay x y da) o))))))
(defun ts-ch-hat (k v)           ; cac hat chay doc day. Tra ve ham theo goc truc dau
  (let* ((ma (first k)) (l (ts-td-l ma)) (b (second k)) (d (eighth k)) (ds (seventh k)) (xich (eq (second l) :xich)) (day (third (ts-nb-m ma (first ds) b))) (giua (/ day -2.0d0)) (nua (if xich (+ (/ (fifth l) 2.0d0) (eighth l)) (/ day 2.0d0))) (vong 0) (hs nil) (hat (max 5 (* 0.7 (if xich (seventh l) (* 2 (sixth l)))))))
    (dolist (q d) (setq vong (+ vong (seventh q) (* (sixth q) (abs (third q))))))
    (let ((sl (max 6 (min 36 (round (/ vong (max 24 (* 3 (third l)))))))))
      (flet ((d3 (q z) (sd-vec-add (third k) (sd-vec-add (sd-vec-scale (fourth k) (first q)) (sd-vec-add (sd-vec-scale (fifth k) (second q)) (sd-vec-scale (sixth k) z))))))
        (dotimes (i sl)
          (let* ((s (/ (* i vong) sl)) (q (ts-nb-tai d ma ds s)) (mau (if (= i 0) (ts-td-mau 1 1 1) (ts-td-mau 1 0.5 0))) (e (sd-create-feedback-elem :color mau)))
            (push e *ts-td-hd*) (sd-create-feedback-elem-cut-pyramid (d3 q (- giua nua 1)) (d3 q (+ giua nua 1)) hat hat e 1 :facets 10 :color mau)
            (sd-show-feedback-elem e) (push (list e s q) hs)))))
    #'(lambda (g)
        (dolist (h hs)
          (let ((q (ts-nb-tai d ma ds (mod (+ (second h) (* v g)) vong))) (c (third h)))
            (sd-move-feedback-elem (first h) (sd-vec-add (sd-vec-scale (fourth k) (- (first q) (first c))) (sd-vec-scale (fifth k) (- (second q) (second c)))))
            (setf (third h) q))))))
(defun ts-td-chay ()             ; tra ve cau bao, nil neu chay xong
  (let* ((day (ts-nb-cac-day)) (rang (ts-br-cac)) (vp (sd-inq-current-vp)) (f nil) (n 0) (da nil) (goc nil) (mx 1))
    (multiple-value-bind (tv cap) (ts-ch-giai day rang)
      (if (and (null day) (null cap)) (ts-vn "Trong máy chưa có bộ truyền động nào. Hãy dựng bằng nút Truyền động, Nhiều bánh hoặc Bánh răng trước.")
        (progn
          (when *ts-td-hd* (ts-td-don))
          (setq goc (first (last *ts-ch-truc*)))
          (dolist (s *ts-ch-truc*) (setq mx (max mx (abs (third s)))))
          (unwind-protect
              (progn
                (flet ((them (p nua) (when (and p (not (find p da :test #'equalp)))
                         (push p da)
                         (let* ((m (ts-td-so-p p)) (nn (ts-td-z-p p)) (w (ts-ch-tim (ts-td-goc-p p) nn)))
                           (when w (let ((h (ts-ch-thanh p (first m) (second m) (third m) nua nn (if (< (first (ts-sl-lech (ts-td-goc-p p) (first goc) (second goc))) 0.5) (ts-td-mau 1 0.85 0) (ts-td-mau 0 0.9 1))))) (push #'(lambda (g) (funcall h (* w g))) f)))))))
                  (do ((k day (rest k)) (v tv (rest v))) ((null k))
                    (let* ((l (ts-td-l (first (first k)))) (nua (if (eq (second l) :xich) (+ (/ (fifth l) 2.0d0) (eighth l)) nil)))
                      (push (ts-ch-hat (first k) (first v)) f) (dolist (p (ninth (first k))) (them p nua))))
                  (dolist (c cap) (them (first c) nil) (them (second c) nil)))
                ;; truc nhanh nhat khong qua 10 do moi hinh de mat con theo kip
                (let ((t0 (get-universal-time)) (bu (min (/ pi 120) (/ pi 18 mx))))
                  (loop (when (or (>= n 720) (> (- (get-universal-time) t0) 9)) (return))
                        (setq n (+ n 1)) (dolist (h f) (funcall h (* n bu))) (sd-redraw-vp vp) (sleep 0.01))))
            (ts-td-don) (sd-redraw-vp vp))
          (if *ts-ch-ket* (ts-vn "Bộ truyền bị kẹt: có trục bị kéo bởi hai đường với tốc độ khác nhau. Hãy xem lại số răng.") nil))))))

(sd-defdialog 'ts_td_chay :dialog-title (ts-vn "TKC Chạy thử") :toolbox-button nil
  :variables '((INFO :title "OK")) :ok-action '(let ((e (ts-td-chay))) (when e (ts-bao e))))

;; ---- hop thoai
(defun ts-td-nho (khoa goc) (let ((x (find khoa (ts-dl-doc-file "@DIR@/td_nho.txt") :key #'first :test #'equal))) (if x (second x) goc)))
(defun ts-td-ghi-nho (l)
  (with-open-file (s "@DIR@/td_nho.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
    (dolist (x l) (format s "~A~A~A~%" (first x) (code-char 9) (second x)))))
(defvar *ts-td-tt* nil)
(setq *ts-td-tt* '(progn (ts-td-tinh v_loai v_z1 v_z2 v_ban v_mat) (setq v_g1 *ts-td-g1* v_g2 *ts-td-g2* v_g3 *ts-td-g3* v_g4 *ts-td-g4* v_g5 *ts-td-g5* v_g6 *ts-td-g6*)))
(defun ts-td-khong (f) (if (ts-td-doc f) t (values :error (ts-vn "Hãy bấm vào mặt tròn hoặc mặt đầu của trục"))))
(sd-defdialog 'ts_truyen_dong
  :dialog-title (ts-vn "TKC Truyền động")
  :toolbox-button nil
  :variables
  `((V_T1 :value-type :face :store-pick-point t :modifies nil :title ,(ts-vn "Trục chủ động") :prompt-text ,(ts-vn "Bấm vào trục chủ động, gần đầu sẽ lắp bánh")
          :check-function #'ts-td-khong :next-variable 'v_t2
          :after-input (progn (setq *ts-td-1* (ts-td-doc v_t1)) (when *ts-td-1* (setq v_cach (round (third (ts-td-dau *ts-td-1*))))) ,*ts-td-tt*))
    (V_T2 :value-type :face :store-pick-point t :modifies nil :title ,(ts-vn "Trục bị động") :prompt-text ,(ts-vn "Bấm vào trục bị động")
          :check-function #'ts-td-khong :next-variable nil
          :after-input (progn (setq *ts-td-2* (ts-td-doc v_t2)) ,*ts-td-tt*))
    ("-")
    (V_LOAI :range (("35B" :label ,(ts-vn "Xích 35B")) ("40B" :label ,(ts-vn "Xích 40B")) ("T5" :label ,(ts-vn "Đai T5")) ("T10" :label ,(ts-vn "Đai T10")) ("S3M" :label ,(ts-vn "Đai S3M")) ("S5M" :label ,(ts-vn "Đai S5M")) ("S8M" :label ,(ts-vn "Đai S8M")))
            :initial-value "40B" :title ,(ts-vn "Loại")
            :after-input (progn (sd-set-range 'v_ban (ts-td-ban v_loai)) (setq v_ban (ts-td-ban-goc v_loai) v_mat 0) ,*ts-td-tt*))
    (V_Z1 :value-type :integer :initial-value 20 :title ,(ts-vn "Răng chủ động") :after-input ,*ts-td-tt*)
    (V_Z2 :value-type :integer :initial-value 20 :title ,(ts-vn "Răng bị động") :after-input ,*ts-td-tt*)
    (V_BAN :range ("-" "6" "10" "15" "16" "25" "30" "32" "40" "50" "60") :initial-value "-" :title ,(ts-vn "Bản rộng đai") :after-input ,*ts-td-tt*)
    ("-")
    (V_CACH :value-type :number :initial-value 0 :title ,(ts-vn "Cách đầu trục"))
    (V_MOAY :range (("VAO" :label ,(ts-vn "Quay vào")) ("RA" :label ,(ts-vn "Quay ra")) ("KHONG" :label ,(ts-vn "Không có"))) :initial-value "VAO" :title ,(ts-vn "Moay-ơ"))
    (V_MAT :value-type :integer :initial-value 0 :title ,(ts-vn "Số mắt (0=tự)") :after-input ,*ts-td-tt*)
    (V_CU :range (("THAY" :label ,(ts-vn "Thay mới")) ("GIU" :label ,(ts-vn "Giữ lại"))) :initial-value "THAY" :title ,(ts-vn "Bộ cũ"))
    ("-")
    (V_G1 :value-type :display-only :initial-value "" :title ,(ts-vn "Tỉ số"))
    (V_G2 :value-type :display-only :initial-value "" :title ,(ts-vn "Dài dây"))
    (V_G3 :value-type :display-only :initial-value "" :title ,(ts-vn "Trục đang cách"))
    (V_G4 :value-type :display-only :initial-value "" :title ,(ts-vn "Trục cần cách"))
    (V_G6 :value-type :display-only :initial-value "" :title ,(ts-vn "Dời trục"))
    (V_G5 :value-type :display-only :initial-value "" :title ,(ts-vn "Lưu ý")))
  :prompt-variable 'v_t1
  :after-initialization
  '(progn
     (setq *ts-td-1* nil *ts-td-2* nil *ts-td-bo* nil)
     (let ((a (ts-td-nho "LOAI" "40B"))) (when (ts-td-l a) (setq v_loai a)))
     (let ((a (ts-nh-so (ts-td-nho "Z1" "20"))) (b (ts-nh-so (ts-td-nho "Z2" "20")))) (when (integerp a) (setq v_z1 a)) (when (integerp b) (setq v_z2 b)))
     (sd-set-range 'v_ban (ts-td-ban v_loai))
     (setq v_ban (let ((a (ts-td-nho "BAN" ""))) (if (member a (ts-td-ban v_loai) :test #'equal) a (ts-td-ban-goc v_loai)))))
  :ok-action '(let ((e (progn (ts-td-tinh v_loai v_z1 v_z2 v_ban v_mat) (ts-td-ghi-nho (list (list "LOAI" v_loai) (list "Z1" v_z1) (list "Z2" v_z2) (list "BAN" v_ban))) (ts-td-lam v_cach v_moay v_cu)))) (when e (ts-bao e))))
(push :td *ts-them*)

;; ---- hop thoai Nhieu banh
(defun ts-nb-chon (s) (let ((i (ts-nh-so s))) (if (and (integerp i) (<= 1 i (length *ts-nb-ds*))) (- i 1) nil)))
(defun ts-nb-sua (s k v) (let ((i (ts-nb-chon s))) (when i (setf (nth i *ts-nb-ds*) (let ((w (copy-list (nth i *ts-nb-ds*)))) (setf (nth k w) v) w)))))
(defun ts-nb-range () (if *ts-nb-ds* (let ((l nil)) (dotimes (i (length *ts-nb-ds*)) (push (format nil "~D" (+ i 1)) l)) (nreverse l)) '("-")))
(defun ts-nb-them (f z)          ; bam mot truc: them banh moi, truc da co thi chon lai banh do. Tra ve so thu tu
  (let* ((x (ts-td-doc f)) (i (if x (position-if #'(lambda (w) (ts-nb-cung-truc-p (first w) x)) *ts-nb-ds*) nil)))
    (cond ((null x) nil) (i (format nil "~D" (+ i 1))) (t (setq *ts-nb-ds* (append *ts-nb-ds* (list (list x z "AUTO")))) (format nil "~D" (length *ts-nb-ds*))))))
(defvar *ts-nb-tt* nil) (defvar *ts-nb-lay* nil)
(setq *ts-nb-tt* '(progn (ts-nb-tinh n_loai n_ban n_mat) (ts-nb-xem n_cach) (setq n_g1 *ts-nb-g1* n_g2 *ts-nb-g2* n_g3 *ts-nb-g3* n_g4 *ts-nb-g4*)))
(setq *ts-nb-lay* '(let ((w (let ((i (ts-nb-chon n_stt))) (if i (nth i *ts-nb-ds*) nil)))) (when w (setq n_z (second w) n_ben (third w)))))
(sd-defdialog 'ts_nhieu_banh
  :dialog-title (ts-vn "TKC Nhiều bánh")
  :toolbox-button nil
  :variables
  `((N_TRUC :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Bấm các trục") :prompt-text ,(ts-vn "Bấm lần lượt các trục theo đường dây đi. Bấm lại trục cũ để sửa bánh đó")
            :check-function #'ts-td-khong :next-variable 'n_truc
            :after-input (let ((s (ts-nb-them n_truc n_z)))
                           (when s (when (= (length *ts-nb-ds*) 1) (setq n_cach (round (third (ts-td-dau (first (first *ts-nb-ds*))))))) (sd-set-range 'n_stt (ts-nb-range)) (setq n_stt s) ,*ts-nb-lay*)
                           (setq n_truc nil) ,*ts-nb-tt*))
    ("-")
    (N_LOAI :range (("35B" :label ,(ts-vn "Xích 35B")) ("40B" :label ,(ts-vn "Xích 40B")) ("T5" :label ,(ts-vn "Đai T5")) ("T10" :label ,(ts-vn "Đai T10")) ("S3M" :label ,(ts-vn "Đai S3M")) ("S5M" :label ,(ts-vn "Đai S5M")) ("S8M" :label ,(ts-vn "Đai S8M")))
            :initial-value "40B" :title ,(ts-vn "Loại")
            :after-input (progn (sd-set-range 'n_ban (ts-td-ban n_loai)) (setq n_ban (ts-td-ban-goc n_loai) n_mat 0) ,*ts-nb-tt*))
    (N_BAN :range ("-" "6" "10" "15" "16" "25" "30" "32" "40" "50" "60") :initial-value "-" :title ,(ts-vn "Bản rộng đai") :after-input ,*ts-nb-tt*)
    ("-")
    (N_STT :range ("-") :initial-value "-" :title ,(ts-vn "Đang sửa bánh") :after-input ,*ts-nb-lay*)
    (N_Z :value-type :integer :initial-value 20 :title ,(ts-vn "Số răng") :after-input (progn (ts-nb-sua n_stt 1 n_z) ,*ts-nb-tt*))
    (N_BEN :range (("AUTO" :label ,(ts-vn "Tự nhận")) ("TRONG" :label ,(ts-vn "Phía trong")) ("NGOAI" :label ,(ts-vn "Lưng dây"))) :initial-value "AUTO" :title ,(ts-vn "Dây ôm") :after-input (progn (ts-nb-sua n_stt 2 n_ben) ,*ts-nb-tt*))
    (N_BO :push-action (let ((i (ts-nb-chon n_stt))) (when i (setq *ts-nb-ds* (append (subseq *ts-nb-ds* 0 i) (nthcdr (+ i 1) *ts-nb-ds*))) (sd-set-range 'n_stt (ts-nb-range)) (setq n_stt (first (last (ts-nb-range)))) ,*ts-nb-lay* ,*ts-nb-tt*)) :title ,(ts-vn "Bỏ bánh này"))
    ("-")
    (N_CACH :value-type :number :initial-value 0 :title ,(ts-vn "Cách đầu trục") :after-input (ts-nb-xem n_cach))
    (N_MOAY :range (("VAO" :label ,(ts-vn "Quay vào")) ("RA" :label ,(ts-vn "Quay ra")) ("KHONG" :label ,(ts-vn "Không có"))) :initial-value "VAO" :title ,(ts-vn "Moay-ơ"))
    (N_MAT :value-type :integer :initial-value 0 :title ,(ts-vn "Số mắt (0=tự)") :after-input ,*ts-nb-tt*)
    (N_CU :range (("THAY" :label ,(ts-vn "Thay mới")) ("GIU" :label ,(ts-vn "Giữ lại"))) :initial-value "THAY" :title ,(ts-vn "Bộ cũ"))
    ("-")
    (N_G1 :value-type :display-only :initial-value "0" :title ,(ts-vn "Số bánh"))
    (N_G2 :value-type :display-only :initial-value "" :title ,(ts-vn "Dài dây"))
    (N_G3 :value-type :display-only :initial-value "" :title ,(ts-vn "Chỉnh căng"))
    (N_G4 :value-type :display-only :initial-value "" :title ,(ts-vn "Lưu ý")))
  :prompt-variable 'n_truc
  :after-initialization
  `(progn
     (setq *ts-nb-bo* nil *ts-nb-xh* nil)
     (if *ts-nb-giu* nil (setq *ts-nb-ds* nil))
     (let ((a (ts-td-nho "LOAI" "40B"))) (when (ts-td-l a) (setq n_loai a)))
     (let ((a (ts-nh-so (ts-td-nho "Z1" "20")))) (when (integerp a) (setq n_z a)))
     (sd-set-range 'n_ban (ts-td-ban n_loai))
     (setq n_ban (let ((a (ts-td-nho "BAN" ""))) (if (member a (ts-td-ban n_loai) :test #'equal) a (ts-td-ban-goc n_loai))))
     ;; lan truoc bam OK ma chua dung duoc: giu nguyen cac truc da bam
     (when *ts-nb-giu*
       (setq n_loai (first *ts-nb-giu*)) (sd-set-range 'n_ban (ts-td-ban n_loai)) (setq n_ban (second *ts-nb-giu*) n_mat (third *ts-nb-giu*) n_cach (fourth *ts-nb-giu*) n_moay (fifth *ts-nb-giu*) *ts-nb-giu* nil)
       (sd-set-range 'n_stt (ts-nb-range)) (setq n_stt (first (last (ts-nb-range)))) ,*ts-nb-lay* ,*ts-nb-tt*))
  :cleanup-action '(ts-nb-xoa-xem)
  :ok-action '(let ((e (progn (ts-nb-tinh n_loai n_ban n_mat) (ts-nb-xoa-xem) (setq *ts-nb-moi* nil) (ts-nb-lam n_cach n_moay n_cu)))) (when e (ts-bao e) (when (and (null *ts-nb-moi*) *ts-nb-ds*) (setq *ts-nb-giu* (list n_loai n_ban n_mat n_cach n_moay)) (ts-goi "SD-PUT-BUFFER" "ts_nhieu_banh")))))

;; ---- hop thoai Banh rang
(defvar *ts-br-tt* nil)
(setq *ts-br-tt* '(progn (ts-br-tinh (ts-nh-so r_m) r_i r_z1 r_z2 r_b r_cu nil) (setq r_g1 (nth 0 *ts-br-g*) r_g2 (nth 1 *ts-br-g*) r_g3 (nth 2 *ts-br-g*) r_g4 (nth 3 *ts-br-g*) r_g5 (nth 4 *ts-br-g*) r_g6 (nth 5 *ts-br-g*))))
(sd-defdialog 'ts_banh_rang
  :dialog-title (ts-vn "TKC Bánh răng")
  :toolbox-button nil
  :variables
  `((R_T1 :value-type :face :store-pick-point t :modifies nil :title ,(ts-vn "Trục chủ động") :prompt-text ,(ts-vn "Bấm vào trục chủ động, gần đầu sẽ lắp bánh")
          :check-function #'ts-td-khong :next-variable 'r_t2
          :after-input (progn (setq *ts-br-1* (ts-td-doc r_t1)) (when *ts-br-1* (setq r_cach (round (third (ts-td-dau *ts-br-1*))))) ,*ts-br-tt*))
    (R_T2 :value-type :face :store-pick-point t :modifies nil :title ,(ts-vn "Trục bị động") :prompt-text ,(ts-vn "Bấm vào trục bị động")
          :check-function #'ts-td-khong :next-variable nil
          :after-input (progn (setq *ts-br-2* (ts-td-doc r_t2)) ,*ts-br-tt*))
    ("-")
    (R_M :range ("1" "1.5" "2" "2.5" "3" "4" "5" "6") :initial-value "2" :title "Module" :after-input (progn (setq r_b (* 10 (ts-nh-so r_m))) ,*ts-br-tt*))
    (R_I :value-type :number :initial-value 1 :title ,(ts-vn "Giảm tốc (lần)") :after-input (progn (setq r_z1 0 r_z2 0) ,*ts-br-tt*))
    (R_Z1 :value-type :integer :initial-value 0 :title ,(ts-vn "Răng 1 (0=tự)") :after-input ,*ts-br-tt*)
    (R_Z2 :value-type :integer :initial-value 0 :title ,(ts-vn "Răng 2 (0=tự)") :after-input ,*ts-br-tt*)
    (R_B :value-type :number :initial-value 20 :title ,(ts-vn "Bề dày răng") :after-input ,*ts-br-tt*)
    ("-")
    (R_CACH :value-type :number :initial-value 0 :title ,(ts-vn "Cách đầu trục"))
    (R_MOAY :range (("VAO" :label ,(ts-vn "Quay vào")) ("RA" :label ,(ts-vn "Quay ra")) ("KHONG" :label ,(ts-vn "Không có"))) :initial-value "KHONG" :title ,(ts-vn "Moay-ơ"))
    (R_CU :range (("THAY" :label ,(ts-vn "Thay mới")) ("GIU" :label ,(ts-vn "Giữ lại"))) :initial-value "THAY" :title ,(ts-vn "Bộ cũ") :after-input ,*ts-br-tt*)
    ("-")
    (R_G1 :value-type :display-only :initial-value "" :title ,(ts-vn "Số răng"))
    (R_G2 :value-type :display-only :initial-value "" :title ,(ts-vn "Tỉ số"))
    (R_G3 :value-type :display-only :initial-value "" :title ,(ts-vn "Trục đang cách"))
    (R_G4 :value-type :display-only :initial-value "" :title ,(ts-vn "Trục cần cách"))
    (R_G5 :value-type :display-only :initial-value "" :title ,(ts-vn "Dời trục"))
    (R_G6 :value-type :display-only :initial-value "" :title ,(ts-vn "Lưu ý")))
  :prompt-variable 'r_t1
  :after-initialization '(setq *ts-br-1* nil *ts-br-2* nil *ts-br-bo* nil)
  :ok-action '(let ((e (progn (ts-br-tinh (ts-nh-so r_m) r_i r_z1 r_z2 r_b r_cu nil) (ts-br-lam r_cach r_moay)))) (when e (ts-bao e))))
(push :nb *ts-them*)
