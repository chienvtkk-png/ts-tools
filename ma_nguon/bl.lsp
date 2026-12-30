;; ts_bl.lsp - lap bulong nhanh: bam mot lo, lap ca loat. Tu do chieu day de chon chieu dai, kem vong dem, dai oc.
;; Moi co chi dung hinh mot lan, cac con sau dung chung (share) nen nhe may va BOM gom thanh mot dong. Can ts_nhom.lsp, ts_dl.lsp
(in-package :ts-tools)

;; ---- thu vien: (ma nhom ten-trong-cay nhan ((M ...kich thuoc...[dai-nho-nhat dai-lon-nhat])...))
;; nhom: B dau tua tren mat, C dau con chim bang mat, T vit tri nam trong lo ren, O dai oc, D vong dem
;; LGC LGT DT: dk k s sau | DTV: them duong kinh vanh, day vanh | DC: dk k s sau | LGN: s k | LGV: s k vanh day | PKT PKC: dk k sau rong-ranh | VT*: s sau
;; OC OCM: s m | OCK: s m cao | OCV: s m vanh day | OCD: s m cao dk-mu | PH PHL VE: d1 d2 day
;; ISO 4762, DIN 7984, ISO 7380-1, ISO 7380-2, ISO 10642, ISO 4017, DIN 6921, ISO 7045, ISO 7046, ISO 4026, 4027, 4029, ISO 4032, 4035, DIN 985, EN 1661, DIN 1587, ISO 7089, DIN 9021, DIN 127B
(defvar *ts-bl-loai* nil)
(setq *ts-bl-loai* (list
  (list "LGC" "B" "BULONG LGC" (ts-vn "Lục giác chìm") '((3 5.5 3 2.5 1.3 5 30) (4 7 4 3 2 6 40) (5 8.5 5 4 2.5 8 50) (6 10 6 5 3 10 60) (8 13 8 6 4 12 80) (10 16 10 8 5 16 100) (12 18 12 10 6 20 120) (16 24 16 14 8 25 160) (20 30 20 17 10 30 200)))
  (list "LGT" "B" "BULONG LGC DAU THAP" (ts-vn "Lục giác chìm, đầu thấp") '((3 5.5 2 2 1.5 5 20) (4 7 2.8 2.5 2.3 6 25) (5 8.5 3.5 3 2.7 8 30) (6 10 4 4 3 10 40) (8 13 5 5 3.8 12 80) (10 16 6 7 4.5 16 100) (12 18 7 8 5 20 80) (16 24 9 12 5.5 30 80) (20 30 11 14 7.5 40 100)))
  (list "DT" "B" "BULONG DAU TRON" (ts-vn "Đầu tròn") '((3 5.7 1.6 2 1.04 6 30) (4 7.6 2.1 2.5 1.3 6 40) (5 9.5 2.7 3 1.56 8 50) (6 10.5 3.2 4 2.08 10 60) (8 14 4.3 5 2.6 12 80) (10 17.5 5.3 6 3.12 16 90) (12 21 6.5 8 4.16 20 90) (16 28 8.5 10 5.2 25 90)))
  (list "DTV" "B" "BULONG DAU TRON VANH" (ts-vn "Đầu tròn có vành") '((3 5.2 1.6 2 1.04 6.9 0.7 6 30) (4 7.2 2.1 2.5 1.3 9.4 0.8 6 40) (5 8.8 2.7 3 1.56 11.8 1 8 50) (6 10 3.2 4 2.08 13.6 1.2 10 60) (8 13.2 4.3 5 2.6 17.8 1.5 12 80) (10 16.5 5.3 6 3.12 21.9 2 16 90) (12 19.4 6.5 8 4.16 26 2.4 20 90) (16 26 8.5 10 5.2 34 2.8 25 90)))
  (list "DC" "C" "BULONG DAU CON" (ts-vn "Đầu côn") '((3 5.54 1.86 2 1.1 8 30) (4 7.53 2.48 2.5 1.5 8 40) (5 9.43 3.1 3 1.9 8 50) (6 11.34 3.72 4 2.2 8 60) (8 15.24 4.96 5 3 10 80) (10 19.22 6.2 6 3.6 12 100) (12 23.12 7.44 8 4.3 20 100) (16 29.01 8.8 10 4.8 30 100) (20 36.05 10.16 12 5.6 35 100)))
  (list "LGN" "B" "BULONG LGN" (ts-vn "Lục giác ngoài") '((3 5.5 2 6 30) (4 7 2.8 8 40) (5 8 3.5 10 50) (6 10 4 12 60) (8 13 5.3 16 80) (10 16 6.4 20 100) (12 18 7.5 25 120) (16 24 10 30 200) (20 30 12.5 40 200)))
  (list "LGV" "B" "BULONG LGN VANH" (ts-vn "Lục giác ngoài có vành") '((5 8 5.4 11.8 1 10 50) (6 10 6.6 14.2 1.1 12 60) (8 13 8.1 18 1.2 16 80) (10 15 9.2 22.3 1.5 20 100) (12 16 11.5 26.6 1.8 25 120) (16 21 14.4 35 2.4 35 160) (20 27 17.1 43 3 40 200)))
  (list "PKT" "B" "VIT PAKE DAU TRON" (ts-vn "Vít pake đầu tròn") '((3 5.6 2.4 1.8 0.51 4 30) (4 8 3.1 2.4 0.66 5 40) (5 9.5 3.7 2.9 0.66 6 45) (6 12 4.6 3.6 0.79 8 60) (8 16 6 4.6 1.19 10 60) (10 20 7.5 5.8 1.19 12 60)))
  (list "PKC" "C" "VIT PAKE DAU CON" (ts-vn "Vít pake đầu côn") '((3 5.5 1.65 2.1 0.51 4 30) (4 8.4 2.7 2.6 0.66 5 40) (5 9.3 2.7 3.2 0.66 6 50) (6 11.3 3.3 3.5 0.79 8 60) (8 15.8 4.65 4.6 1.19 10 60) (10 18.3 5 5.7 1.19 12 60)))
  (list "VTB" "T" "VIT TRI DAU BANG" (ts-vn "Vít trí đầu bằng") '((3 1.5 1.2 3 16) (4 2 1.5 4 20) (5 2.5 2 5 25) (6 3 2 6 30) (8 4 3 8 40) (10 5 4 12 50) (12 6 4.8 12 60) (16 8 6.4 16 60) (20 10 8 20 60)))
  (list "VTN" "T" "VIT TRI DAU NHON" (ts-vn "Vít trí đầu nhọn") '((3 1.5 1.2 3 16) (4 2 1.5 4 20) (5 2.5 2 5 25) (6 3 2 6 30) (8 4 3 8 40) (10 5 4 10 50) (12 6 4.8 12 60) (16 8 6.4 16 60) (20 10 8 20 60)))
  (list "VTL" "T" "VIT TRI DAU LOM" (ts-vn "Vít trí đầu lõm") '((3 1.5 1.2 3 16) (4 2 1.5 4 20) (5 2.5 2 5 25) (6 3 2 6 30) (8 4 3 8 40) (10 5 4 10 50) (12 6 4.8 12 60) (16 8 6.4 16 60) (20 10 8 20 60)))
  (list "OC" "O" "DAI OC" (ts-vn "Đai ốc thường") '((3 5.5 2.4) (4 7 3.2) (5 8 4.7) (6 10 5.2) (8 13 6.8) (10 16 8.4) (12 18 10.8) (16 24 14.8) (20 30 18)))
  (list "OCM" "O" "DAI OC MONG" (ts-vn "Đai ốc mỏng") '((3 5.5 1.8) (4 7 2.2) (5 8 2.7) (6 10 3.2) (8 13 4) (10 16 5) (12 18 6) (16 24 8) (20 30 10)))
  (list "OCK" "O" "DAI OC KHOA NHUA" (ts-vn "Đai ốc khoá nhựa") '((3 5.5 2.4 4) (4 7 3.2 5) (5 8 4 5) (6 10 5 6) (8 13 6.5 8) (10 17 8 10) (12 19 10 12) (16 24 13 16) (20 30 16 20)))
  (list "OCV" "O" "DAI OC VANH" (ts-vn "Đai ốc có vành") '((5 8 5 11.8 1) (6 10 6 14.2 1.1) (8 13 8 17.9 1.2) (10 16 10 21.8 1.5) (12 18 12 26 1.8) (16 24 16 34.5 2.4) (20 30 20 42.8 3)))
  (list "OCD" "O" "DAI OC MU" (ts-vn "Đai ốc mũ") '((4 7 3.2 8 6.5) (5 8 4 10 7.5) (6 10 5 12 9.5) (8 13 6.5 15 12.5) (10 16 8 18 15) (12 18 10 22 17) (16 24 13 28 23) (20 30 16 34 28)))
  (list "PH" "D" "VONG DEM PHANG" (ts-vn "Đệm phẳng") '((3 3.2 7 0.5) (4 4.3 9 0.8) (5 5.3 10 1) (6 6.4 12 1.6) (8 8.4 16 1.6) (10 10.5 20 2) (12 13 24 2.5) (16 17 30 3) (20 21 37 3)))
  (list "PHL" "D" "VONG DEM PHANG LON" (ts-vn "Đệm phẳng lớn") '((3 3.2 9 0.8) (4 4.3 12 1) (5 5.3 15 1.2) (6 6.4 18 1.6) (8 8.4 24 2) (10 10.5 30 2.5) (12 13 37 3) (16 17 50 3) (20 22 60 4)))
  (list "VE" "D" "VONG DEM VENH" (ts-vn "Đệm vênh") '((3 3.4 6.2 0.8) (4 4.4 7.6 0.9) (5 5.4 9.2 1.2) (6 6.5 11.8 1.6) (8 8.5 14.8 2) (10 10.7 18.1 2.2) (12 12.7 21.1 2.5) (16 17 27.4 3.5) (20 21.2 33.6 4)))))
(defvar *ts-bl-dai* nil)
(setq *ts-bl-dai* '(3 4 5 6 8 10 12 16 20 25 30 35 40 45 50 55 60 65 70 75 80 90 100 110 120 130 140 150 160 180 200))
(defun ts-bl-l (ma) (find ma *ts-bl-loai* :key #'first :test #'equal))
(defun ts-bl-nhom (ma) (second (ts-bl-l ma)))
(defun ts-bl-so (ma m) (rest (assoc m (fifth (ts-bl-l ma)) :test #'(lambda (a b) (< (abs (- a b)) 0.01))))) ; kich thuoc cua mot co, nil neu tieu chuan khong co co nay
(defun ts-bl-cao (ma m)          ; chieu cao dai oc, day vong dem; 0 neu khong co
  (let ((x (ts-bl-so ma m))) (cond ((null x) 0) ((member ma '("OCK" "OCD") :test #'equal) (third x)) ((equal (ts-bl-nhom ma) "D") (third x)) (t (second x)))))
(defun ts-bl-chon (nh dau) (append dau (mapcar #'(lambda (x) (list (first x) :label (fourth x))) (remove-if-not #'(lambda (x) (find (char (second x) 0) nh)) *ts-bl-loai*))))
;; lan truoc da chon gi (cua so chon hinh cung ghi vao day)
(defun ts-bl-nho (khoa goc hop)  ; hop: cac gia tri con dung duoc
  (let ((x (find khoa (ts-dl-doc-file "@DIR@/bl_nho.txt") :key #'first :test #'equal))) (if (and x (member (second x) hop :test #'equal)) (second x) goc)))
(defun ts-bl-ghi-nho (kieu dem oc chieu)
  (let ((tab (code-char 9)))
    (with-open-file (s "@DIR@/bl_nho.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
      (dolist (x (list (list "KIEU" kieu) (list "DEM" dem) (list "OC" oc) (list "CHIEU" chieu))) (format s "~A~A~A~%" (first x) tab (second x))))))
(defun ts-bl-cac (nh) (mapcar #'first (remove-if-not #'(lambda (x) (find (char (second x) 0) nh)) *ts-bl-loai*)))

;; ---- cac chi tiet quanh truc lo
(defvar *ts-bl-nho* nil)         ; ((ma-instance . ds-tru)...) , tru = (r huong tam v0 v1 ren-danh-nghia)
(defvar *ts-bl-ct* nil)          ; moi chi tiet trong phien: (ct hop-duoi hop-tren)
(defun ts-bl-hop (p)
  (let ((b (ts-goi "SD-INQ-OBJ-BOX" p)))
    (cond ((and b (listp b) (second b)) (list (first b) (second b))) (t nil))))
(defun ts-bl-duyet (o)           ; moi chi tiet duoi o
  (let ((l nil))
    (labels ((di (k) (cond ((sd-inq-part-p k) (push k l)) (t (dolist (c (sd-inq-obj-children k)) (when (or (sd-inq-part-p c) (sd-inq-assembly-p c)) (di c)))))))
      (di o))
    (nreverse l)))
(defun ts-bl-ten-goc (o) (ts-bom-goc-ten (sd-inq-obj-basename o)))
(defun ts-bl-chuan-p (o)         ; bulong, dem, dai oc cua phan mem dung: tra ve nhom cua no
  (let ((n (sd-inq-obj-basename o))) (second (find-if #'(lambda (x) (eql 0 (search (concatenate 'string (third x) " M") n))) *ts-bl-loai*))))
(defun ts-bl-tru (p)             ; mat tru tron du cua chi tiet
  (let ((c (assoc p *ts-bl-nho* :test #'equalp)))
    (if c (cdr c)
      (let ((l nil))
        (ts-sl-quet p)
        (dolist (x *ts-sl-tru*) (let ((z (sd-inq-thread (first x)))) (push (append (rest x) (list (if z (getf z :nominal-diameter) nil))) l)))
        (push (cons p l) *ts-bl-nho*)
        l))))
(defun ts-bl-gan (s d xa)        ; chi tiet co hop bao gap doan tu s di xa theo d
  (let ((e (sd-vec-add s (sd-vec-scale d xa))) (l nil))
    (dolist (c *ts-bl-ct*)
      (when (and (not (ts-bl-chuan-p (first c))) (flet ((cat (f) (and (<= (min (funcall f s) (funcall f e)) (+ (funcall f (third c)) 0.5)) (>= (max (funcall f s) (funcall f e)) (- (funcall f (second c)) 0.5)))))
              (and (cat #'gpnt3d_x) (cat #'gpnt3d_y) (cat #'gpnt3d_z))))
        (push (first c) l)))
    l))
(defun ts-bl-doan (s d)          ; cac doan tru dong truc: ((t0 t1 r ren)...) tinh tu s theo d
  (let ((l nil))
    (dolist (p (ts-bl-gan s d 300))
      (dolist (x (ts-bl-tru p))
        (when (> (abs (ts-dl-d (second x) d)) 0.9999)
          (let ((q (ts-sl-lech (third x) s d)) (k (if (> (ts-dl-d (second x) d) 0) 1 -1)))
            (when (< (first q) 0.3)
              (let ((a (+ (second q) (* k (fourth x)))) (b (+ (second q) (* k (fifth x))))) (push (list (min a b) (max a b) (first x) (sixth x)) l)))))))
    (sort l #'(lambda (a b) (< (first a) (first b))))))
(defun ts-bl-do (s d m)          ; (:ren t0 t1) gap lo ren dung co ngay sau phan lo suot, hoac (:suot g) het phan lo suot
  (let ((l (ts-bl-doan s d)) (ren nil) (g 0) (moi t) (kr (/ (fourth (ts-dl-co (format nil "M~D" (round m)))) 2.0)))
    (flet ((ren-p (x) (or (and (fourth x) (< (abs (- (fourth x) m)) 0.05)) (and (null (fourth x)) (< (abs (- (third x) kr)) 0.06)))))
      (loop (when (null moi) (return)) (setq moi nil)
            (dolist (x l) (when (and (not (ren-p x)) (>= (third x) (- (/ m 2.0) 0.01)) (<= (first x) (+ g 0.6)) (> (second x) (+ g 0.01))) (setq g (second x) moi t))))
      ;; lo ren phai bat dau trong hoac ngay sau phan lo suot, khong lay lo ren cua chi tiet o xa
      (dolist (x l) (when (and (null ren) (ren-p x) (> (second x) 0.5) (> (first x) -0.5) (<= (first x) (+ g 1.5))) (setq ren x))))
    (if ren (list :ren (max 0 (first ren)) (second ren)) (list :suot g))))
(defun ts-bl-chon-dai (k m w oc toi lm lx) ; k: ket qua do; w: day dem duoi dau; oc: phan can cho dai oc; toi: dai toi da (dai oc mu) hoac nil; lm lx: khoang dai cua tieu chuan. Tra ve (dai tot?)
  (let* ((tot nil) (it 0) (nhieu 0) (dich 0) (sai 0) (ds (remove-if-not #'(lambda (l) (<= lm l lx)) *ts-bl-dai*)))
    (if (eq (first k) :ren) (setq it (+ (second k) w (* 0.8 m)) nhieu (+ (third k) w) dich (+ (second k) w (* 1.5 m)))
      (setq it (+ (second k) w oc) nhieu (or toi 1000) dich it))
    (dolist (l ds) (when (and (>= l (- it 0.05)) (<= l (+ nhieu 0.05)) (or (null tot) (< (abs (- l dich)) sai))) (setq tot l sai (abs (- l dich)))))
    (if tot (list tot t) (list (or (find-if #'(lambda (l) (>= l (- it 0.05))) ds) (first (last ds))) nil))))
(defun ts-bl-dai-tri (sau m lm lx) ; vit tri: dai nhat gan 1.5 lan duong kinh, khong dai hon lo ren
  (let ((tot nil))
    (dolist (l *ts-bl-dai*) (when (and (<= lm l lx) (<= l (+ sau 0.05)) (or (null tot) (< (abs (- l (* 1.5 m))) (abs (- tot (* 1.5 m)))))) (setq tot l)))
    (if tot (list tot t) (list lm nil))))

;; ---- dung hinh mau tai goc toa do: goc = mat tua duoi dau, Z huong ra ngoai
(defvar *ts-bl-p* nil) (defvar *ts-bl-r* nil)
(defun ts-bl-khoi (ve z n)       ; dun bien dang ve (ham) tu cao do z, day |n| ve phia dau cua n
  (let ((ok nil))
    (when (ts-nh-mp (ts-nh-diem 0 0 z) (ts-nh-diem 0 0 (if (> n 0) 1 -1)) (ts-nh-diem 1 0 0))
      (setq *ts-bl-r* (abs n))
      (when (funcall ve) (setq ok (ts-nh-do '(extrude :sel_part *ts-bl-p* :wp *ts-nh-w* :distance *ts-bl-r*)))))
    (ts-nh-bo-mp) ok))
(defun ts-bl-khoet (ve z sau)    ; khoet xuong tu cao do z
  (let ((ok nil))
    (when (ts-nh-mp (ts-nh-diem 0 0 z) (ts-nh-diem 0 0 1) (ts-nh-diem 1 0 0))
      (setq *ts-bl-r* sau)
      (when (funcall ve) (setq ok (ts-nh-do '(mill :parts *ts-bl-p* :wp *ts-nh-w* :distance *ts-bl-r*)))))
    (ts-nh-bo-mp) ok))
(defun ts-bl-sau-canh (s)        ; luc giac, s la khoang cach hai canh
  (let ((r (/ s (sqrt 3.0d0))) (ok t))
    (dotimes (i 6) (let ((a (/ (* pi i) 3)) (b (/ (* pi (+ i 1)) 3))) (unless (ts-dl-thang (* r (cos a)) (* r (sin a)) (* r (cos b)) (* r (sin b))) (setq ok nil))))
    ok))
(defun ts-bl-vanh (d1 d2) (and (ts-dl-tron 0 0 d2) (ts-dl-tron 0 0 d1)))
(defun ts-bl-quay (net)          ; quay mot vong kin quanh truc Z. net: ((r z) ...) hoac (r z giua-r giua-z) la cung di toi (r z)
  (let ((ok t) (d (first net)) (a nil))
    (if (ts-nh-mp (ts-nh-diem 0 0 0) (ts-nh-diem 0 -1 0) (ts-nh-diem 1 0 0))
        (progn
          (setq *ts-dl-q1* (ts-nh-diem 0 0 0) *ts-dl-q2* (ts-nh-diem 0 0 1) a d)
          (dolist (x (append (rest net) (list (list (first d) (second d)))))
            (unless (and (< (abs (- (first x) (first a))) 1.0d-4) (< (abs (- (second x) (second a))) 1.0d-4))
              (unless (if (third x) (ts-dl-cung (first a) (second a) (first x) (second x) (third x) (fourth x)) (ts-dl-thang (first a) (second a) (first x) (second x))) (setq ok nil)))
            (setq a x))
          (when ok (setq ok (ts-nh-do '(turn :sel_part *ts-bl-p* :wp *ts-nh-w* :axis :two_pta *ts-dl-q1* *ts-dl-q2*)))))
      (setq ok nil))
    (ts-nh-bo-mp) ok))
(defun ts-bl-chom (dk k e)       ; dau tron: day e thang dung roi cong vao
  (let ((r (/ dk 2.0d0))) (ts-bl-quay (list (list 0 0) (list r 0) (list r e) (list (* 0.45 r) k (* 0.8 r) (+ e (* 0.66 (- k e)))) (list 0 k)))))
(defun ts-bl-chu-thap (a w)      ; ranh pake: hai nhanh dai 2a, rong w
  (let ((h (/ w 2.0d0)) (ok t) (d nil) (l nil))
    (setq l (list (list a (- h)) (list a h) (list h h) (list h a) (list (- h) a) (list (- h) h) (list (- a) h) (list (- a) (- h)) (list (- h) (- h)) (list (- h) (- a)) (list h (- a)) (list h (- h))) d (first (last l)))
    (dolist (x l) (unless (ts-dl-thang (first d) (second d) (first x) (second x)) (setq ok nil)) (setq d x))
    ok))
(defun ts-bl-o-vuong (x0 y0 x1 y1) (and (ts-dl-thang x0 y0 x1 y0) (ts-dl-thang x1 y0 x1 y1) (ts-dl-thang x1 y1 x0 y1) (ts-dl-thang x0 y1 x0 y0)))
(defun ts-bl-hinh (loai m dai)   ; dung hinh vao *ts-bl-p*. Bulong: than ve phia -Z, mat tua z = 0. Dai oc nam duoi z = 0, vong dem nam tren
  (let* ((x (ts-bl-so loai m)) (a (first x)) (b (second x)) (c (third x)) (e (fourth x)) (r (/ m 2.0d0)))
    (flet ((tru (d z n) (ts-bl-khoi #'(lambda () (ts-dl-tron 0 0 d)) z n))
           (sau (s z n) (ts-bl-khoi #'(lambda () (ts-bl-sau-canh s)) z n))
           (hoc (s z n) (ts-bl-khoet #'(lambda () (ts-bl-sau-canh s)) z n))
           (con () (ts-bl-quay (list (list 0 0) (list (/ a 2.0d0) 0) (list r (- (/ (- a m) 2.0d0))) (list r (- dai)) (list 0 (- dai))))))
      (cond ((null x) nil)
            ((member loai '("LGC" "LGT") :test #'equal) (and (tru a 0 b) (tru m 0 (- dai)) (hoc c b e)))
            ((equal loai "DT") (and (ts-bl-chom a b (* 0.2 b)) (tru m 0 (- dai)) (hoc c b (min e (* 0.6 b)))))
            ((equal loai "DTV") (and (ts-bl-chom a b (sixth x)) (tru (fifth x) 0 (sixth x)) (tru m 0 (- dai)) (hoc c b (min e (* 0.6 b)))))
            ((equal loai "DC") (and (con) (hoc c 0 e)))
            ((equal loai "LGN") (and (sau a 0 b) (tru m 0 (- dai))))
            ((equal loai "LGV") (and (sau a 0 b) (tru c 0 e) (tru m 0 (- dai))))
            ((equal loai "PKT") (and (ts-bl-chom a b (* 0.35 b)) (tru m 0 (- dai)) (ts-bl-khoet #'(lambda () (ts-bl-chu-thap (* 0.27 a) e)) b (min c (* 0.6 b)))))
            ((equal loai "PKC") (and (con) (ts-bl-khoet #'(lambda () (ts-bl-chu-thap (* 0.27 a) e)) 0 (min c (* 0.6 b)))))
            ((equal (ts-bl-nhom loai) "T")
             (let* ((v (* 0.1 m)) (g (cond ((equal loai "VTN") (min r (* 0.4 dai))) (t v))) (rl (* 0.31 m)))
               (and (ts-bl-quay (append (list (list 0 0) (list (- r v) 0) (list r (- v)) (list r (- g dai)))
                                        (cond ((equal loai "VTN") (list (list 0 (- dai)))) ((equal loai "VTL") (list (list (- r v) (- dai)) (list rl (- dai)) (list 0 (- (* 0.5 rl) dai)))) (t (list (list (- r v) (- dai)) (list 0 (- dai)))))))
                    (hoc a 0 (min b (* 0.55 dai))))))
            ((member loai '("OC" "OCM") :test #'equal) (ts-bl-khoi #'(lambda () (and (ts-bl-sau-canh a) (ts-dl-tron 0 0 m))) 0 (- b)))
            ((equal loai "OCK") (and (ts-bl-khoi #'(lambda () (and (ts-bl-sau-canh a) (ts-dl-tron 0 0 m))) 0 (- b)) (ts-bl-khoi #'(lambda () (ts-bl-vanh m (* 0.84 a))) (- b) (- b c))))
            ((equal loai "OCV") (and (ts-bl-khoi #'(lambda () (and (ts-bl-sau-canh a) (ts-dl-tron 0 0 m))) 0 (- b)) (ts-bl-khoi #'(lambda () (ts-bl-vanh m c)) 0 (- e))))
            ((equal loai "OCD") (let ((q (/ e 2.0d0))) (and (sau a 0 (- b)) (ts-bl-quay (list (list 0 0) (list q 0) (list q (- q c)) (list 0 (- c) (* q 0.70710678d0) (- (- q c) (* q 0.70710678d0))))) (ts-bl-khoet #'(lambda () (ts-dl-tron 0 0 m)) 0 (ts-bl-sau-mu m)))))
            ((member loai '("PH" "PHL") :test #'equal) (ts-bl-khoi #'(lambda () (ts-bl-vanh a b)) 0 c))
            ((equal loai "VE") (and (ts-bl-khoi #'(lambda () (ts-bl-vanh a b)) 0 c) (ts-bl-khoet #'(lambda () (ts-bl-o-vuong (- (/ a 2.0d0) 0.3) (* -0.06 b) (+ (/ b 2.0d0) 0.3) (* 0.06 b))) c c)))
            (t nil)))))
(defun ts-bl-sau-mu (m) (let ((x (ts-bl-so "OCD" m))) (if x (- (third x) (* 0.32 (fourth x))) 0))) ; lo ren trong dai oc mu sau bao nhieu
(defun ts-bl-ten (loai m dai)
  (if (find (char (ts-bl-nhom loai) 0) "OD") (format nil "~A M~D" (third (ts-bl-l loai)) (round m)) (format nil "~A M~Dx~D" (third (ts-bl-l loai)) (round m) (round dai))))

;; ---- dat hang loat
(defvar *ts-bl-cha* nil) (defvar *ts-bl-t* nil) (defvar *ts-bl-n* nil)
(defvar *ts-bl-a* nil) (defvar *ts-bl-b* nil) (defvar *ts-bl-c* nil) (defvar *ts-bl-a2* nil) (defvar *ts-bl-b2* nil) (defvar *ts-bl-c2* nil)
(defun ts-bl-toan (p x y z) (sd-vec-xform (ts-nh-diem x y z) :source-space p :dest-space :global))
(defun ts-bl-co-san (ten)        ; mot con cung ten da co trong phien de dung chung
  (find-if #'(lambda (c) (equal (ts-bl-ten-goc (first c)) ten)) *ts-bl-ct*))
(defun ts-bl-xep (loai m dai cho cha) ; cho: ((goc huong-ra)...). Tra ve so con lap duoc
  (let* ((ten (ts-bl-ten loai m dai)) (co (ts-bl-co-san ten)) (mau (if co (first co) nil)) (n 0) (tam nil))
    (unless mau
      (setq *ts-bl-n* (ts-nh-ten-moi nil "TKC_MAU"))
      (when (ts-nh-do '(create_part :name *ts-bl-n* :owner "/"))
        (setq *ts-bl-p* (sd-pathname-to-obj (concatenate 'string "/" *ts-bl-n*)) tam *ts-bl-p*)
        (if (and *ts-bl-p* (ts-bl-hinh loai m dai)) (progn (setq mau *ts-bl-p* *ts-cay-im* t) (ts-kb-ghi *ts-bl-p* :LOAI "MN") (setq *ts-cay-im* nil *ts-kb-luc* nil)) (when *ts-bl-p* (ts-nh-do '(delete_3d *ts-bl-p*)) (setq tam nil)))))
    (when mau
      (setq *ts-bl-cha* cha *ts-bl-t* mau *ts-bl-a* (ts-bl-toan mau 0 0 0) *ts-bl-b* (ts-bl-toan mau 0 0 20) *ts-bl-c* (ts-bl-toan mau 20 0 0))
      (dolist (x cho)
        (let* ((w (ts-nh-huong (second x))) (u (if (< (abs (gpnt3d_x w)) 0.9) (ts-nh-diem 1 0 0) (ts-nh-diem 0 1 0))) (u (ts-nh-huong (sd-vec-subtract u (sd-vec-scale w (ts-dl-d u w))))))
          (setq *ts-bl-a2* (first x) *ts-bl-b2* (sd-vec-add (first x) (sd-vec-scale w 20)) *ts-bl-c2* (sd-vec-add (first x) (sd-vec-scale u 20)) *ts-bl-n* (ts-nh-ten-moi cha ten))
          (when (ts-nh-do '(create_multiple_pa :share :owner *ts-bl-cha* :name *ts-bl-n* :source *ts-bl-t* :keep_attr :on :match_three_pts *ts-bl-a* *ts-bl-a2* *ts-bl-b* *ts-bl-b2* *ts-bl-c* *ts-bl-c2*))
            (setq n (+ n 1))
            (let ((k (sd-pathname-to-obj (concatenate 'string (if (equal (sd-inq-obj-pathname cha) "/") "" (sd-inq-obj-pathname cha)) "/" *ts-bl-n*))))
              (when k (let ((h (ts-bl-hop k))) (push (list k (or (first h) (first x)) (or (second h) (first x))) *ts-bl-ct*)))))))
      (when tam (setq *ts-bl-t* tam) (ts-nh-do '(delete_3d *ts-bl-t*))))
    n))
(defun ts-bl-da-lap-p (s)        ; cho nay da co bulong cua phan mem
  (find-if #'(lambda (c) (let ((k (ts-bl-chuan-p (first c)))) (and k (find (char k 0) "BCT") (< (sd-vec-length (sd-vec-subtract (ts-bl-toan (first c) 0 0 0) s)) 6)))) *ts-bl-ct*))
(defun ts-bl-cu (s n xa)         ; bulong, dem, dai oc cua phan mem nam tren truc lo nay, tu s ra ngoai 30 va vao trong xa
  (let ((l nil))
    (dolist (c *ts-bl-ct*)
      (when (ts-bl-chuan-p (first c))
        (let ((q (ts-sl-lech (ts-bl-toan (first c) 0 0 0) s n))) (when (and (< (first q) 0.3) (< (- xa) (second q) 30)) (push (first c) l)))))
    l))

;; ---- tinh toan cho hop thoai
(defvar *ts-bl-gh* "")          ; dong ghi chu duoi ket qua
(defvar *ts-bl-viec* nil)        ; ((ma m dai goc huong)...) moi con mot dong
(defvar *ts-bl-xoa* nil)         ; con cu se bo khi thay moi
(defvar *ts-bl-can* 0)
(defun ts-bl-nap ()
  (setq *ts-bl-nho* nil *ts-bl-ct* nil)
  (dolist (p (ts-bl-duyet (sd-pathname-to-obj "/"))) (let ((h (ts-bl-hop p))) (when h (push (list p (first h) (second h)) *ts-bl-ct*)))))
(defun ts-bl-bam (f)             ; (cau co) : co bulong cua lo, nil neu khong lap duoc
  (let* ((x (ts-sl-bam f)) (loai (second x)))
    (ts-bl-nap)
    (cond ((null loai) (list (first x))) ((equal loai "MUI") (setq *ts-sl-o* nil *ts-bl-viec* nil) (list (ts-vn "Lỗ khoan có mũi không ren, không lắp bulong được"))) (t (list "" (third x))))))
(defun ts-bl-lo (pham)           ; cac lo se lap: (lo co)
  (let ((o *ts-sl-o*))
    (cond ((null o) nil)
          ((equal pham "MOI") (let ((l nil)) (dolist (x (ts-sl-tat *ts-sl-p*)) (when (equal (ts-sl-loai x) "BAC") (push (list x (ts-sl-co-gan x)) l))) l))
          (t (mapcar #'(lambda (x) (list x nil)) (ts-sl-chon-ds pham))))))
(defun ts-bl-vat (o)             ; (cao-con duong-kinh-mieng) cua mieng lo co vat hoac con, (0 0) neu mieng thang
  (let* ((f (sixth o)) (x (if f (find f *ts-sl-con* :key #'first :test #'equalp) nil)) (d (* 2 (second (first (third o))))))
    (if (null x) (list 0 0)
      ;; hop bao cua con: hai canh D va cao h. h = truc giua mieng lo va tam con nhan doi
      (let* ((h (* 2 (abs (ts-dl-d (sd-vec-subtract (second x) (second o)) (first o))))) (dd (sqrt (max 0 (/ (- (* (third x) (third x)) (* h h)) 2.0d0)))))
        (if (and (> h 0) (> dd d)) (list h dd) (list 0 0))))))
(defun ts-bl-co-khoan (o)        ; lo khoan san de taro: co ren theo duong kinh khoan
  (let ((r (second (first (last (third o)))))) (find-if #'(lambda (c) (< (abs (- (/ (fourth c) 2.0) r)) 0.06)) (ts-dl-tv))))
(defun ts-bl-tinh (pham kieu co dai dem oc chieu cu) ; lap *ts-bl-viec*; tra ve cau hien
  (setq *ts-bl-viec* nil *ts-bl-gh* "" *ts-bl-xoa* nil *ts-bl-can* 0)
  (when *ts-sl-p* (ts-sl-quet *ts-sl-p*))
  (let* ((l0 (ts-bl-lo pham)) (l (mapcar #'(lambda (y) (list (first y) (second y) (ts-bl-vat (first y)))) l0)) (nh (ts-bl-nhom kieu)) (da 0) (kem 0) (thieu 0) (soren 0) (sooc 0) (sotro 0) (saukhong 0) (kq nil) (tri 0))
    (if (null l) (if *ts-sl-o* (ts-vn "Chi tiết này không có lỗ hạ bậc") (ts-vn "Bấm vào lỗ"))
      (progn
        (dolist (y l)
          (let* ((o (first y)) (m (second (or (and (equal nh "T") (null (seventh o)) (ts-bl-co-khoan o)) (ts-dl-co (or (second y) co))))) (tc (ts-bl-so kieu m)) (n (first o)) (d (sd-vec-scale n -1)) (bac (equal (ts-sl-loai o) "BAC")) (vat (third y))
                 (g0 (if bac (sd-vec-add (second o) (sd-vec-scale d (fourth (first (third o))))) (second o))) ; cho bat dau than bulong
                 (s (cond (bac g0) ((equal nh "C") (sd-vec-add g0 (sd-vec-scale n (if (> (second vat) (* 1.4 m)) (+ (first vat) (/ (- (first tc) (second vat)) 2.0d0)) (first vat))))) (t (sd-vec-add g0 (sd-vec-scale n (first vat))))))
                 (k (ts-bl-do g0 d m)) (them (ts-dl-d (sd-vec-subtract s g0) n)) (cuol nil))
            (setq k (if (eq (first k) :ren) (list :ren (+ (second k) them) (+ (third k) them)) (list :suot (+ (second k) them))))
            (when (equal chieu "SAU")
              (if (and (eq (first k) :suot) (not (equal nh "T"))) (setq s (sd-vec-add s (sd-vec-scale d (second k))) n d d (sd-vec-scale n -1)) (setq saukhong (+ saukhong 1))))
            (cond
              ((null tc) (setq thieu (+ thieu 1)))
              ((and (equal cu "BO") (ts-bl-da-lap-p s)) (setq da (+ da 1)))
              ((and (equal nh "T") (eq (first k) :suot)) (setq tri (+ tri 1)))
              (t
               (when (equal cu "THAY") (setq cuol (ts-bl-cu s n (+ 60 (second k)))) (dolist (x cuol) (push x *ts-bl-xoa*)))
               (let* ((ds (cond ((not (equal nh "B")) nil) ((equal dem "PHVE") (list "PH" "VE")) ((equal dem "KHONG") nil) (t (list dem)))) (ds (remove-if-not #'(lambda (x) (ts-bl-so x m)) ds))
                      (w 0) (o2 (cond ((or (equal nh "T") (not (eq (first k) :suot)) (equal oc "KHONG")) nil) ((equal oc "AUTO") "OC") (t oc))) (o2 (if (and o2 (ts-bl-so o2 m)) o2 nil))
                      (d2 (if o2 (find-if #'(lambda (x) (member x '("PH" "PHL") :test #'equal)) (cond ((equal dem "PHVE") '("PH")) (t (list dem)))) nil)) (e (if d2 (ts-bl-cao d2 m) 0)) (q nil) (a nil))
                 (dolist (x ds) (push (list x m 0 (sd-vec-add s (sd-vec-scale n w)) n) *ts-bl-viec*) (setq w (+ w (ts-bl-cao x m))))
                 (let ((lm (- (length tc) 2)))
                   (setq a (cond ((> dai 0) (list dai t)) ((equal nh "T") (ts-bl-dai-tri (third k) m (nth lm tc) (nth (+ lm 1) tc)))
                                 (t (ts-bl-chon-dai k m w (cond ((null o2) 0) ((equal o2 "OCD") (+ e (* 0.8 m))) (t (+ e (ts-bl-cao o2 m) (* 0.3 m))))
                                                    (if (equal o2 "OCD") (+ (second k) w e (ts-bl-sau-mu m)) nil) (nth lm tc) (nth (+ lm 1) tc))))))
                 (unless (second a) (setq kem (+ kem 1)))
                 (setq *ts-bl-can* (+ *ts-bl-can* 1))
                 (push (list kieu m (first a) (sd-vec-add s (sd-vec-scale n w)) n) *ts-bl-viec*)
                 (cond ((eq (first k) :ren) (setq soren (+ soren 1))) (o2 (setq sooc (+ sooc 1))) (t (setq sotro (+ sotro 1))))
                 (when o2
                   (setq q (sd-vec-subtract s (sd-vec-scale n (+ (second k) e))))
                   (when d2 (push (list d2 m 0 q n) *ts-bl-viec*))
                   (push (list o2 m 0 q n) *ts-bl-viec*))
                 (let* ((ten (format nil "M~Dx~D" (round m) (round (first a)))) (z (assoc ten kq :test #'equal))) (if z (incf (cdr z)) (push (cons ten 1) kq))))))))
        (setq *ts-bl-gh* (let ((r ""))
          (flet ((cau (x) (setq r (if (equal r "") x (concatenate 'string r ", " x)))))
            (when (> kem 0) (cau (ts-vn "Xem lại dài!")))
            (when (> thieu 0) (cau (ts-vn "Loại này không có cỡ đó")))
            (when (> tri 0) (cau (ts-vn "Vít trí cần lỗ ren")))
            (when (> soren 0) (cau (if (> (+ sooc sotro) 0) (format nil "~D ~A" soren (ts-vn "vào ren")) (ts-vn "Vào ren"))))
            (when (> sooc 0) (cau (if (> (+ soren sotro) 0) (format nil "~D ~A" sooc (ts-vn "đai ốc")) (ts-vn "Đai ốc"))))
            (when (> sotro 0) (cau (if (> (+ soren sooc) 0) (format nil "~D ~A" sotro (ts-vn "không ren")) (ts-vn "Không ren"))))
            (when (and (> saukhong 0) kq) (cau (ts-vn "lỗ ren không lắp từ phía sau được")))
            (when *ts-bl-xoa* (cau (format nil "~A ~D ~A" (ts-vn "thay") (length *ts-bl-xoa*) (ts-vn "con cũ"))))
            (when (and kq (> da 0)) (cau (format nil "~D ~A" da (ts-vn "đã có"))))
            (when (and kq (member kieu '("LGN" "LGV") :test #'equal) (equal (ts-sl-loai (first (first l))) "BAC")) (cau (ts-vn "lỗ bậc nên dùng lục giác chìm"))))
          r))
        (if kq (let ((r "")) (dolist (z (reverse kq)) (setq r (format nil "~A~A~D x ~A" r (if (equal r "") "" ", ") (cdr z) (car z)))) r) (if (> da 0) (ts-vn "Đã có bulong") (ts-vn "Không lắp được")))))))
(defun ts-bl-chu (p) (or (ts-bl-chu2 p) (sd-pathname-to-obj "/")))
(defun ts-bl-chu2 (p)             ; cum se chua bulong: bo qua cum mua ngoai, cum nhap tu file, keo BOM khong dem duoc
  (let ((c (sd-inq-parent-obj p)))
    (loop
      (when (or (null c) (equal (sd-inq-obj-pathname c) "/") (null (sd-inq-parent-obj c))) (return c))
      (let ((n (string-downcase (sd-inq-obj-basename c))))
        (if (or (ts-bom-cum-mua-p c) (find-if #'(lambda (d) (search d n)) '(".stp" ".step" ".asm" ".igs" ".x_t" ".sldasm"))) (setq c (sd-inq-parent-obj c)) (return c))))))
(defun ts-bl-lam () (cond ((or (null *ts-sl-o*) (null *ts-sl-p*)) (ts-vn "Hãy bấm vào thành trong của lỗ trước.")) ((null *ts-bl-viec*) (if (equal *ts-bl-gh* "") (ts-vn "Không có lỗ nào cần lắp, các lỗ này đã có bulong. Muốn đổi loại thì chọn Thay mới ở ô Đã có.") *ts-bl-gh*)) (t (ts-bl-lam2))))
(defun ts-bl-lam2 ()             ; tra ve cau bao
  (let* ((cha (ts-bl-chu *ts-sl-p*)) (cu (ts-goi "SD-INQ-CURR-WP")) (cp (ts-goi "SD-INQ-CURR-PART")) (g nil) (n 0))
    (setq *ts-nh-loi* "")
    (when (and cp (find cp *ts-bl-xoa* :test #'equalp)) (setq cp nil))
    ;; dung con moi truoc, bo con cu sau: dung khong duoc thi cum van con nguyen bulong cu
    (dolist (v *ts-bl-viec*)
      (let* ((kh (list (first v) (second v) (third v))) (z (assoc kh g :test #'equal))) (if z (setf (cdr z) (cons (list (fourth v) (fifth v)) (cdr z))) (push (list kh (list (fourth v) (fifth v))) g))))
    (dolist (x g)
      (let ((k (ts-bl-xep (first (first x)) (second (first x)) (third (first x)) (rest x) cha))) (when (find (char (ts-bl-nhom (first (first x))) 0) "BCT") (setq n (+ n k)))))
    (when (and *ts-bl-xoa* (>= n *ts-bl-can*))
      (dolist (x (remove-duplicates *ts-bl-xoa* :test #'equalp)) (setq *ts-bl-t* x) (ts-nh-do '(delete_3d *ts-bl-t*)))
      (setq *ts-bl-xoa* nil))
    ;; khong de bulong thanh chi tiet dang kich hoat
    (setq *ts-bl-t* (or cp *ts-sl-p*)) (let ((e *ts-nh-loi*)) (ts-nh-do '(current_part *ts-bl-t*)) (setq *ts-nh-loi* e))
    (when cu (setq *ts-nh-cu* cu) (ts-nh-do '(current_wp *ts-nh-cu*)))
    (ts-cay-moi)
    (cond ((= *ts-bl-can* 0) (ts-vn "Không có lỗ nào cần lắp.")) ((< n *ts-bl-can*) (format nil "~A ~D/~D. ~A" (ts-vn "Mới lắp được") n *ts-bl-can* *ts-nh-loi*)) (t nil))))

;; ---- cua so chon bang hinh cua phan mem, va thu vien day du cua Creo (Part Library, neu may co cai)
(defvar *ts-bl-mat* nil)         ; lo dang bam do khi mo cua so chon hinh, de lap tiep khong phai bam lai
(defun ts-bl-mo-hinh () (ts-tab-mo "BULONG" nil))
(defun ts-bl-kho ()
  (let ((f (if (find-package "STARTUP") (find-symbol "ACTIVATE-PART-LIBRARY" "STARTUP") nil)))
    (when (and (null (find-package "TS-CATALOG-LADEN")) f (fboundp f)) (funcall f))
    (if (find-package "TS-CATALOG-LADEN") (ts-goi "SD-PUT-BUFFER" "ts-catalog-laden-dialog :neu :on")
      (ts-bao (ts-vn "Máy này chưa cài hoặc chưa có bản quyền Part Library của Creo.")))))

;; ---- hop thoai
(defvar *ts-bl-tt* nil)
(setq *ts-bl-tt* '(if b_lo (setq b_kq (ts-bl-tinh b_pham b_kieu b_co b_dai b_dem b_oc b_chieu b_cu) b_gh *ts-bl-gh*) nil))
(defvar *ts-bl-bam* nil)
(setq *ts-bl-bam* `(let ((x (ts-bl-bam b_lo))) (if (rest x) (progn (setq b_co (second x)) ,*ts-bl-tt*) (setq b_kq "" b_gh (first x)))))
(sd-defdialog 'ts_lap_bl
  :dialog-title (ts-vn "TKC Lắp bulong")
  :toolbox-button nil
  :variables
  `((B_HINH :push-action (progn (setq *ts-bl-mat* b_lo) (ts-bl-ghi-nho b_kieu b_dem b_oc b_chieu) (ts-goi "SD-PUT-BUFFER" "cancel (ts-tools::ts-bl-mo-hinh)")) :title ,(ts-vn "Chọn bằng hình"))
    ("-")
    (B_LO :value-type :face :store-pick-point t :modifies nil :title ,(ts-vn "Lỗ") :prompt-text ,(ts-vn "Bấm vào lỗ hoặc sát mép lỗ. Các lỗ giống nó được lắp cùng lúc")
          :after-input ,*ts-bl-bam*)
    (B_PHAM :range (("MAT" :label ,(ts-vn "Cùng mặt")) ("HET" :label ,(ts-vn "Cả chi tiết")) ("MOI" :label ,(ts-vn "Mọi lỗ bậc")) ("MOT" :label ,(ts-vn "Lỗ này"))) :initial-value "MAT" :title ,(ts-vn "Lắp cho") :after-input ,*ts-bl-tt*)
    ("-")
    (B_KIEU :range ,(ts-bl-chon "BCT" nil) :initial-value "LGC" :title ,(ts-vn "Bulong") :after-input ,*ts-bl-tt*)
    (B_CO :range ,(mapcar #'first *ts-dl-goc*) :initial-value "M6" :title ,(ts-vn "Cỡ") :after-input ,*ts-bl-tt*)
    (B_DAI :value-type :number :initial-value 0 :title ,(ts-vn "Dài (0=tự tính)") :after-input ,*ts-bl-tt*)
    (B_DEM :range ,(append (ts-bl-chon "D" (list (list "KHONG" :label (ts-vn "Không")))) (list (list "PHVE" :label (ts-vn "Phẳng + vênh")))) :initial-value "KHONG" :title ,(ts-vn "Vòng đệm") :after-input ,*ts-bl-tt*)
    (B_OC :range ,(ts-bl-chon "O" (list (list "AUTO" :label (ts-vn "Tự động")) (list "KHONG" :label (ts-vn "Không")))) :initial-value "AUTO" :title ,(ts-vn "Đai ốc") :after-input ,*ts-bl-tt*)
    ("-")
    (B_CHIEU :range (("BAM" :label ,(ts-vn "Phía bấm")) ("SAU" :label ,(ts-vn "Phía sau"))) :initial-value "BAM" :title ,(ts-vn "Lắp từ") :after-input ,*ts-bl-tt*)
    (B_CU :range (("BO" :label ,(ts-vn "Giữ nguyên")) ("THAY" :label ,(ts-vn "Thay mới"))) :initial-value "BO" :title ,(ts-vn "Lỗ đã có") :after-input ,*ts-bl-tt*)
    ("-")
    (B_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả"))
    (B_GH :value-type :display-only :initial-value "" :title ,(ts-vn "Bắt vào")))
  :prompt-variable 'b_lo
  :after-initialization
  `(progn
     (setq b_kieu (ts-bl-nho "KIEU" "LGC" (ts-bl-cac "BCT")) b_dem (ts-bl-nho "DEM" "KHONG" (append '("KHONG" "PHVE") (ts-bl-cac "D")))
           b_oc (ts-bl-nho "OC" "AUTO" (append '("AUTO" "KHONG") (ts-bl-cac "O"))) b_chieu (ts-bl-nho "CHIEU" "BAM" '("BAM" "SAU")))
     (when *ts-bl-mat*
       (let ((f *ts-bl-mat*)) (setq *ts-bl-mat* nil) (when (and (sd-inq-parent-obj f) (sd-inq-obj-pathname (sd-inq-parent-obj f))) (setq b_lo f) ,*ts-bl-bam*))))
  :ok-action '(let ((e (progn (ts-bl-tinh b_pham b_kieu b_co b_dai b_dem b_oc b_chieu b_cu) (ts-bl-ghi-nho b_kieu b_dem b_oc b_chieu) (ts-bl-lam)))) (when e (ts-bao e))))
(push :bl *ts-them*)
