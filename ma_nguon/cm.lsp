;; ts_cm.lsp - chay may: khai co cau (cum chay, huong, hanh trinh), cho may chay theo trinh tu lap trong cua so Chay may. Can ts_nhom, ts_dl, ts_bl, ts_td
;; Creo chi lo hinh hoc va chuyen dong. Trinh tu, cycle time tinh o phan mem; hai ben noi nhau bang file cm_*.txt trong @DIR@
;; co cau: (id ten kieu px py pz dx dy dz hanh-trinh dan-dong v1 v2 a gan duong-dan|duong-dan), toa do theo cum may. kieu T chay thang, X quay
(in-package :ts-tools)

(defvar *ts-cm-ma* nil)          ; ma phien cua so Chay may dang noi voi Creo nay
(defvar *ts-cm-may* nil)         ; cum may
(defvar *ts-cm-nha* nil)         ; vi tri goc cac cum chay: ((duong-dan doi-tuong a b c)...); nil la may dang o goc
(defvar *ts-cm-loi* "")
(defvar *ts-cm-nhip* 50.0d0)     ; so hinh moi giay lan chay truoc

;; ---- may va du lieu luu theo model
(defun ts-cm-goc (o)             ; cum ngoai cung chua o
  (let ((c o) (k nil)) (loop (setq k (sd-inq-parent-obj c)) (when (or (null k) (equal (sd-inq-obj-pathname k) "/")) (return c)) (setq c k))))
(defvar *ts-cm-uu* nil)          ; vi du vua dung: uu tien mo cai nay
(defun ts-cm-tim-may ()          ; cum da co trinh tu, khong thi cum nhieu chi tiet nhat
  (let* ((l (remove-if-not #'sd-inq-assembly-p (sd-inq-obj-children (sd-pathname-to-obj "/")))) (co (find-if #'(lambda (o) (not (equal (ts-tkc-doc o "TKC_CM" :CC) ""))) l)) (tot nil) (n -1))
    (or (find *ts-cm-uu* l :test #'equalp) co (dolist (o l tot) (let ((k (length (ts-bl-duyet o)))) (when (> k n) (setq n k tot o)))))))
(defun ts-cm-gop (s) (substitute #\^ (code-char 9) (let ((kq "") (dau t)) (dolist (x s) (setq kq (concatenate 'string kq (if dau "" "&&") x) dau nil)) kq))) ; cac dong -> mot chuoi
(defun ts-cm-tach (s)            ; nguoc lai
  (let ((l nil) (i 0)) (if (equal s "") nil (loop (let ((k (search "&&" s :start2 i))) (push (substitute (code-char 9) #\^ (subseq s i k)) l) (if k (setq i (+ k 2)) (return (nreverse l))))))))
(defun ts-cm-dong (f)            ; doc file thanh cac dong
  (let ((l nil)) (when (probe-file f) (with-open-file (s f :external-format :utf-8) (loop (let ((x (read-line s nil nil))) (when (null x) (return)) (setq x (string-right-trim (list (code-char 13)) x)) (unless (equal x "") (push x l)))))) (nreverse l)))
(defun ts-cm-viet (f l) (with-open-file (s f :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8) (dolist (x l) (format s "~A~%" x))))
(defun ts-cm-bao-moi () (ts-cm-viet "@DIR@/cm_dem.txt" (list (format nil "~D-~D" (get-universal-time) (random 100000))))) ; cua so thay so nay doi thi doc lai
(defun ts-cm-luu ()              ; cat file vao model. Goi trong lenh Creo
  (when *ts-cm-may*
    (let ((c (ts-cm-gop (ts-cm-dong "@DIR@/cm_cc.txt"))) (d (ts-cm-gop (ts-cm-dong "@DIR@/cm_tt.txt"))))
      (unless (and (equal c (ts-tkc-doc *ts-cm-may* "TKC_CM" :CC)) (equal d (ts-tkc-doc *ts-cm-may* "TKC_CM" :TT))) (ts-tkc-ghi *ts-cm-may* "TKC_CM" :CC c :TT d)))))
(defun ts-cm-tu (s)              ; cat theo tab
  (let ((l nil) (i 0) (tab (code-char 9))) (loop (let ((k (position tab s :start i))) (push (subseq s i k) l) (if k (setq i (+ k 1)) (return (nreverse l)))))))
(defun ts-cm-cat (s c) (let ((l nil) (i 0)) (loop (let ((k (position c s :start i))) (push (subseq s i k) l) (if k (setq i (+ k 1)) (return (nreverse l)))))))
(defun ts-cm-so (s) (let ((v (ts-nh-so s))) (if v (* 1.0d0 v) 0.0d0)))

;; ---- co cau
(defun ts-cm-cc ()               ; doc cm_cc.txt: moi co cau la ds truong
  (remove-if #'(lambda (x) (< (length x) 16)) (mapcar #'ts-cm-tu (ts-cm-dong "@DIR@/cm_cc.txt"))))
(defun ts-cm-vat (x) (remove "" (ts-cm-cat (nth 15 x) #\|) :test #'equal)) ; duong dan cac cum chay, tinh tu cum may
(defun ts-cm-ob (d) (let ((m (sd-inq-obj-pathname *ts-cm-may*))) (sd-pathname-to-obj (if (equal d ".") m (concatenate 'string m "/" d)))))
(defun ts-cm-dd (o)              ; duong dan cua o tinh tu cum may, nil neu nam ngoai
  (let ((m (sd-inq-obj-pathname *ts-cm-may*)) (p (sd-inq-obj-pathname o))) (cond ((equal m p) ".") ((eql 0 (search (concatenate 'string m "/") p)) (subseq p (+ 1 (length m)))) (t nil))))
(defun ts-cm-duoi-p (a b) (or (equal a b) (equal b ".") (eql 0 (search (concatenate 'string b "/") a)))) ; a la b hoac nam trong b
(defun ts-cm-cha (x ds)          ; co cau ma x gan tren: chi ro, hoac tu nhan theo cay (cum chua no), hoac cung mot cum thi co cau khai truoc
  (let ((g (nth 14 x)))
    (cond ((equal g "-") nil) ((not (or (equal g "AUTO") (equal g ""))) (find g ds :key #'first :test #'equal))
          (t (let ((tot nil) (dai -1) (truoc t))
               (dolist (y ds tot)
                 (if (equal (first y) (first x)) (setq truoc nil)
                   (dolist (a (ts-cm-vat x)) (dolist (b (ts-cm-vat y))
                     (when (and (ts-cm-duoi-p a b) (or (not (equal a b)) truoc) (or (> (length b) dai) (and (= (length b) dai) (equal a b)))) (setq tot y dai (length b))))))))))))

;; ---- chuyen dong
(defun ts-cm-bam (u r)           ; u 0..1 -> quang duong 0..1: tang toc trong doan r, deu, roi giam toc
  (cond ((<= u 0) 0.0d0) ((>= u 1) 1.0d0) ((< r 0.001) u)
        (t (let ((v (/ 1.0d0 (- 1 r)))) (cond ((< u r) (/ (* v u u) 2 r)) ((> u (- 1 r)) (- 1 (/ (* v (- 1 u) (- 1 u)) 2 r))) (t (* v (- u (/ r 2)))))))))
(defun ts-cm-vi (id tg doan)     ; vi tri co cau luc tg. doan: ((id t0 t1 tu den r)...) theo thu tu thoi gian
  (let ((q 0.0d0)) (dolist (d doan q) (when (and (equal (first d) id) (>= tg (second d))) (setq q (if (or (>= tg (third d)) (<= (- (third d) (second d)) 1.0d-6)) (fifth d) (+ (fourth d) (* (- (fifth d) (fourth d)) (ts-cm-bam (/ (- tg (second d)) (- (third d) (second d))) (sixth d))))))))))
(defun ts-cm-doi (m q p)         ; diem p sau khi co cau m di q. m: (id kieu goc huong cha)
  (if (equal (second m) "X")
      (let* ((a (/ (* q pi) 180)) (v (sd-vec-subtract p (third m))) (k (fourth m)) (c (cos a)))
        (sd-vec-add (third m) (sd-vec-add (sd-vec-scale v c) (sd-vec-add (sd-vec-scale (sd-vec-cross-product k v) (sin a)) (sd-vec-scale k (* (ts-dl-d k v) (- 1 c)))))))
    (sd-vec-add p (sd-vec-scale (fourth m) q))))
(defvar *ts-cm-m* nil)           ; co cau da doi ra toa do chung: (id kieu goc huong id-cha)
(defvar *ts-cm-o* nil)           ; doi tuong chay: (duong-dan doi-tuong a b c id-co-cau), cha truoc con sau
(defun ts-cm-3 (o) (list (ts-bl-toan o 0 0 0) (ts-bl-toan o 0 0 100) (ts-bl-toan o 100 0 0)))
(defun ts-cm-nap ()              ; doc co cau, nho vi tri goc. May phai dang o goc hoac da nho tu truoc
  (let ((ds (ts-cm-cc)) (l nil) (thieu nil))
    (setq *ts-cm-m* nil *ts-cm-o* nil)
    (flet ((g (x y z) (sd-vec-xform (ts-nh-diem x y z) :source-space *ts-cm-may* :dest-space :global)))
      (let ((o0 (g 0 0 0)))
        (dolist (x ds)
          (let ((s (mapcar #'ts-cm-so (subseq x 3 10))))
            (push (list (first x) (third x) (g (nth 0 s) (nth 1 s) (nth 2 s)) (ts-nh-huong (sd-vec-subtract (g (nth 3 s) (nth 4 s) (nth 5 s)) o0)) (first (ts-cm-cha x ds))) *ts-cm-m*))
          (dolist (d (ts-cm-vat x))
            (let ((o (ts-cm-ob d)) (cu (assoc d l :test #'equal)))
              (cond ((null o) (push (second x) thieu))
                    (cu (setf (second cu) (first x))) ; cung cum: lay co cau khai sau, no tu gan tren co cau truoc
                    (t (push (list d (first x) o) l))))))))
    (dolist (k (sort l #'(lambda (a b) (< (length (first a)) (length (first b))))))
      (let ((n (assoc (first k) *ts-cm-nha* :test #'equal)))
        (unless n (setq n (append (list (first k) (third k)) (ts-cm-3 (third k)))) (push n *ts-cm-nha*))
        (push (list (first k) (third k) (third n) (fourth n) (fifth n) (second k)) *ts-cm-o*)))
    (setq *ts-cm-o* (nreverse *ts-cm-o*))
    (remove-duplicates thieu :test #'equal)))
(defun ts-cm-dich (p id tg doan) ; diem p o goc -> luc tg, di het chuoi co cau mang no
  (let ((k 0)) (loop (let ((m (assoc id *ts-cm-m* :test #'equal))) (when (or (null m) (> k 20)) (return p)) (setq p (ts-cm-doi m (ts-cm-vi id tg doan) p) id (fifth m) k (+ k 1))))))
(defvar *ts-cm-p* nil) (defvar *ts-cm-a* nil) (defvar *ts-cm-b* nil) (defvar *ts-cm-c* nil) (defvar *ts-cm-a2* nil) (defvar *ts-cm-b2* nil) (defvar *ts-cm-c2* nil)
(defun ts-cm-toi (o a b c)       ; dua doi tuong toi dung vi tri, bo qua neu da o do. nil neu Creo khong cho
  (let ((h (ts-cm-3 o)))
    (if (and (< (sd-vec-length (sd-vec-subtract (first h) a)) 1.0d-5) (< (sd-vec-length (sd-vec-subtract (second h) b)) 1.0d-5) (< (sd-vec-length (sd-vec-subtract (third h) c)) 1.0d-5)) t
      (progn (setq *ts-cm-p* o *ts-cm-a* (first h) *ts-cm-b* (second h) *ts-cm-c* (third h) *ts-cm-a2* a *ts-cm-b2* b *ts-cm-c2* c)
             (ts-nh-do '(position_pa *ts-cm-p* :match_three_pts *ts-cm-a* *ts-cm-a2* *ts-cm-b* *ts-cm-b2* *ts-cm-c* *ts-cm-c2*))))))
(defun ts-cm-dat (tg doan)       ; dua ca may toi luc tg
  (let ((ok t)) (dolist (x *ts-cm-o* ok) (let ((i (sixth x))) (unless (ts-cm-toi (second x) (ts-cm-dich (third x) i tg doan) (ts-cm-dich (fourth x) i tg doan) (ts-cm-dich (fifth x) i tg doan)) (setq ok nil))))))
(defun ts-cm-ve-nha ()           ; tra moi cum ve dung vi tri goc
  (let ((ok t))
    (dolist (n (sort (copy-list *ts-cm-nha*) #'(lambda (a b) (< (length (first a)) (length (first b))))))
      (when (sd-inq-obj-pathname (second n)) (unless (ts-cm-toi (second n) (third n) (fourth n) (fifth n)) (setq ok nil))))
    (when ok (setq *ts-cm-nha* nil)) ok))

;; ---- chay theo cm_chay.txt. Dong dau: CHAY|VE|NHAY t0 t1 he-so-toc-do GIU|VE lap ; cac dong sau: D id t0 t1 tu den r
(defun ts-cm-kq (kieu tg nhip loi) (ts-cm-viet "@DIR@/cm_kq.txt" (list (format nil "~A~A~,3F~A~,1F~A~A" kieu (code-char 9) tg (code-char 9) nhip (code-char 9) loi))))
(defun ts-cm-dung-p () (when (probe-file "@DIR@/cm_dung.txt") (delete-file "@DIR@/cm_dung.txt") t))
(defun ts-cm-lam ()
  (let* ((l (mapcar #'ts-cm-tu (ts-cm-dong "@DIR@/cm_chay.txt"))) (d (first l)) (vp (sd-inq-current-vp)) (thieu nil) (loi "") (viec (first d)))
    (setq *ts-nh-loi* "")
    (cond
      ((null d) nil)
      ((or (null *ts-cm-may*) (null (sd-inq-obj-pathname *ts-cm-may*))) (ts-cm-kq "LOI" 0 0 (ts-vn "Model của máy đã đóng. Hãy bấm lại nút Chạy máy trong Creo.")))
      ((equal viec "VE") (let ((ok (ts-cm-ve-nha))) (sd-redraw-vp vp) (ts-cm-kq (if ok "VE" "LOI") 0 0 (if ok "" *ts-nh-loi*))))
      (t
       (ts-cm-luu)
       (setq thieu (ts-cm-nap))
       (let* ((doan (mapcar #'(lambda (x) (cons (nth 1 x) (mapcar #'ts-cm-so (subseq x 2 7)))) (rest l))) (t0 (ts-cm-so (nth 1 d))) (t1 (ts-cm-so (nth 2 d))) (hs (ts-cm-so (nth 3 d))) (giu (equal (nth 4 d) "GIU")) (lap (equal (nth 5 d) "1"))
              (tg t0) (ok t) (dung nil) (u (get-universal-time)) (u0 nil) (tg0 0) (k 0) (tong 0) (bu (/ 1.0d0 (max 5 *ts-cm-nhip*))))
         (cond
           (thieu (ts-cm-kq "LOI" 0 0 (format nil "~A ~{~A~^, ~}. ~A" (ts-vn "Không thấy cụm chạy của cơ cấu:") thieu (ts-vn "Có thể cụm đã đổi tên hoặc đã xoá, hãy khai lại cơ cấu đó."))))
           ((null *ts-cm-o*) (ts-cm-kq "LOI" 0 0 (ts-vn "Chưa khai cơ cấu nào.")))
           (t
            (ts-cm-dung-p) (ts-cm-kq "BAT" t0 *ts-cm-nhip* "")
            (unwind-protect
                (progn
                  (loop
                    (unless (ts-cm-dat (min tg t1) doan) (setq ok nil) (return))
                    (sd-redraw-vp vp)
                    (setq k (+ k 1) tong (+ tong 1))
                    (when (ts-cm-dung-p) (setq dung t) (return))
                    (when (>= tg t1) (if lap (progn (setq tg (- t0 bu)) (setq tg0 (- tg0 (- t1 t0)))) (return)))
                    (setq tg (+ tg (* bu hs)))
                    ;; dong ho Creo chi nhay tung giay: moi lan nhay thi chinh lai buoc cho khop thoi gian that
                    (let ((v (get-universal-time)))
                      (when (/= v u)
                        (if u0 (let* ((that (* hs (- v u0))) (da (- tg tg0)) (nhip (max 2 (/ k (- v u))))) (setq *ts-cm-nhip* (+ (* 0.3 *ts-cm-nhip*) (* 0.7 nhip)) bu (/ (+ 1.0d0 (max -0.3 (min 0.3 (/ (- that da) (max hs 0.1))))) *ts-cm-nhip*)))
                          (setq u0 v tg0 tg))
                        (setq k 0 u v)))))
              (unless (or giu dung) (ts-cm-ve-nha) (sd-redraw-vp vp)))
            (ts-cm-kq (cond ((null ok) "LOI") (dung "DUNG") (giu "TOI") (t "XONG")) (min tg t1) *ts-cm-nhip*
                      (if ok "" (format nil "~A ~A" (ts-vn "Creo không cho di chuyển cụm này.") *ts-nh-loi*))))))))
    nil))
(sd-defdialog 'ts_cm_chay :dialog-title (ts-vn "TKC Chạy máy") :toolbox-button nil :variables '((INFO :title "OK")) :ok-action '(ts-cm-lam))
(sd-defdialog 'ts_cm_ghi :dialog-title (ts-vn "TKC Chạy máy") :toolbox-button nil :variables '((INFO :title "OK")) :ok-action '(progn (ts-cm-luu) (ts-cm-ve-nha)))
;; phan mem goi vao
(defun ts-cm-g-chay () (ts-goi "SD-PUT-BUFFER" "ts_cm_chay complete"))
(defun ts-cm-g-ghi () (ts-goi "SD-PUT-BUFFER" "ts_cm_ghi complete"))
(defun ts-cm-g-khai () (ts-goi "SD-PUT-BUFFER" "ts_cm_ghi complete ts_co_cau"))

;; ---- nut Chay may
(defun ts-cm-mo ()
  (let ((exe (ts-doc-dong "@DIR@/tkc_exe.txt")) (m nil))
    (when (and *ts-cm-nha* *ts-cm-may*) (ts-cm-ve-nha))
    (setq m (ts-cm-tim-may) *ts-cm-nha* nil)
    (cond ((null m) (ts-bao (ts-vn "Chưa có cụm máy nào. Hãy mở model của máy trước.")))
          ((or (null exe) (equal exe "") (null (probe-file exe))) (ts-bao (ts-vn "Không tìm thấy TKC Design Tools. Hãy mở phần mềm một lần rồi bấm lại.")))
          (t (setq *ts-cm-may* m *ts-cm-ma* (format nil "~D-~D" (get-universal-time) (random 100000)))
             (ts-cm-viet "@DIR@/cm_cc.txt" (ts-cm-tach (ts-tkc-doc m "TKC_CM" :CC))) (ts-cm-viet "@DIR@/cm_tt.txt" (ts-cm-tach (ts-tkc-doc m "TKC_CM" :TT)))
             (ts-cm-viet "@DIR@/cm_phien.txt" (list *ts-cm-ma* (sd-inq-obj-basename m) (if (sd-inq-obj-contents-read-only-p m) "DOC" "")))
             (ts-cm-bao-moi)
             (ts-goi "SD-SHELL-EXECUTE" "open" exe "chay_may" nil 5)))))
(sd-defdialog 'ts_chay_may :dialog-title (ts-vn "TKC Chạy máy") :toolbox-button nil :variables `((INFO :title ,(ts-vn "Bấm OK để mở"))) :ok-action '(ts-cm-mo))

;; ---- hop thoai khai co cau: chi bam, so lieu toc do go trong cua so Chay may
(defvar *ts-cm-xh* nil) (defvar *ts-cm-h* nil) ; hinh xem truoc; (goc huong kieu-goi-y) toa do chung
(defun ts-cm-xoa-xem () (when *ts-cm-xh* (sd-delete-feedback-elem *ts-cm-xh*) (setq *ts-cm-xh* nil) (sd-redraw-vp (sd-inq-current-vp))))
(defun ts-cm-doc-huong (f)       ; mat phang: vuong goc voi mat; mat tron: theo truc
  (let* ((q (ts-td-cham f)) (g (ts-dl-geo f)))
    (cond ((null g) nil)
          ((sd-cylinder-p g) (let* ((a (ts-nh-huong (sd-cylinder-axis-dir g))) (c (sd-cylinder-center g))) (list (if q (sd-vec-add c (sd-vec-scale a (ts-dl-d (sd-vec-subtract q c) a))) c) a t)))
          ((sd-plane-p g) (list (or q (sd-plane-origin g)) (ts-nh-huong (sd-plane-normal g)) nil)) (t nil))))
(defun ts-cm-xem (kieu dao ht)   ; mui ten dai bang hanh trinh, hoac cung tron bang goc quay
  (ts-cm-xoa-xem)
  (when (and *ts-cm-h* (numberp ht) (> (abs ht) 0.01))
    (let* ((o (first *ts-cm-h*)) (n (if dao (sd-vec-scale (second *ts-cm-h*) -1) (second *ts-cm-h*))) (mau (ts-td-mau 1 0.5 0)) (e (sd-create-feedback-elem :color mau)) (i 0))
      (setq *ts-cm-xh* e)
      (flet ((q (a b w1 w2) (setq i (+ i 1)) (sd-create-feedback-elem-cut-pyramid a b w1 w2 e i :facets 12 :color mau)))
        (if (equal kieu "X")
            (let* ((u (if (< (abs (gpnt3d_x n)) 0.9) (ts-nh-diem 1 0 0) (ts-nh-diem 0 1 0))) (u (ts-nh-huong (sd-vec-subtract u (sd-vec-scale n (ts-dl-d u n))))) (v (sd-vec-cross-product n u)) (r 80) (a (/ (* (min 350 (abs ht)) pi) 180)) (s (max 2 (ceiling (/ a 0.2)))))
              (flet ((d (k) (sd-vec-add o (sd-vec-scale (ts-br-quay u v (/ (* a k) s)) r)))) (dotimes (k (- s 1)) (q (d k) (d (+ k 1)) 5 5)) (q (d (- s 1)) (d s) 16 1))
              (q (sd-vec-add o (sd-vec-scale n -60)) (sd-vec-add o (sd-vec-scale n 60)) 3 3))
          (let* ((w (max 3 (min 8 (* 0.04 (abs ht))))) (k (- ht (* 3 w)))) (when (> k 0) (q o (sd-vec-add o (sd-vec-scale n k)) w w)) (q (sd-vec-add o (sd-vec-scale n (max k 0))) (sd-vec-add o (sd-vec-scale n ht)) (* 2.4 w) 1))))
      (sd-show-feedback-elem e) (sd-redraw-vp (sd-inq-current-vp)))))
(defvar *ts-cm-ten* "")
(defun ts-cm-cap (o k)           ; len k cap cum, khong vuot qua cum con cua may
  (dotimes (i k o) (let ((c (sd-inq-parent-obj o))) (if (or (null c) (equal (sd-inq-obj-pathname c) "/") (and *ts-cm-may* (equalp c *ts-cm-may*))) (return o) (setq o c)))))
(defun ts-cm-cac-cum (cum cap)   ; cum se chay: bo trung, bo cai nam trong cai khac
  (let* ((l (if (listp cum) cum (list cum))) (k (ts-nh-so cap)) (l (remove-duplicates (mapcar #'(lambda (o) (ts-cm-cap o k)) (remove nil l)) :test #'equalp)))
    (remove-if #'(lambda (o) (find-if #'(lambda (p) (and (not (equalp p o)) (ts-nb-trong-cum-p o p))) l)) l)))
(defun ts-cm-ten-cum (cum cap) ; ten hien trong bang
  (let ((l (ts-cm-cac-cum cum cap))) (cond ((null l) "") ((null (rest l)) (sd-inq-obj-basename (first l))) (t (format nil "~A +~D" (sd-inq-obj-basename (first l)) (- (length l) 1))))))
(defun ts-cm-range () (append (list (list "MOI" :label (ts-vn "Cơ cấu mới"))) (mapcar #'(lambda (x) (list (first x) :label (second x))) (ts-cm-cc))))
(defun ts-cm-ma-moi (ds) (let ((i 1)) (loop (unless (find (format nil "C~D" i) ds :key #'first :test #'equal) (return (format nil "C~D" i))) (setq i (+ i 1)))))
(defun ts-cm-them (sua cum ten kieu dao ht) ; tra ve cau bao loi, nil neu xong
  (let* ((ds (ts-cm-cc)) (x (find sua ds :key #'first :test #'equal)) (cum (if (listp cum) cum (list cum))) (dd (mapcar #'ts-cm-dd (remove nil cum))) (tab (code-char 9)) (moi nil))
    (cond
      ((or (null *ts-cm-may*) (null (sd-inq-obj-pathname *ts-cm-may*))) (ts-vn "Hãy bấm nút Chạy máy trước."))
      ((and (null x) (null dd)) (ts-vn "Chưa bấm cụm chạy."))
      ((member nil dd) (format nil "~A ~A." (ts-vn "Cụm vừa bấm không nằm trong máy") (sd-inq-obj-basename *ts-cm-may*)))
      ((and (null x) (null *ts-cm-h*)) (ts-vn "Chưa bấm hướng chạy."))
      ((not (and (numberp ht) (> ht 0))) (ts-vn "Hành trình phải lớn hơn 0."))
      (t
       (let* ((loc #'(lambda (p) (sd-vec-xform p :source-space :global :dest-space *ts-cm-may*))) (g (if *ts-cm-h* (funcall loc (first *ts-cm-h*)) nil)) (h (if *ts-cm-h* (sd-vec-subtract (funcall loc (sd-vec-add (first *ts-cm-h*) (sd-vec-scale (second *ts-cm-h*) (if dao -1 1)))) g) nil))
              (ten (string-trim " " (substitute #\Space tab ten))) (ten (if (equal ten "") (if cum (sd-inq-obj-basename (first cum)) (second x)) ten)) (n (if x (copy-list x) (list (ts-cm-ma-moi ds) ten kieu "0" "0" "0" "0" "0" "1" "0" "XL" "0.5" "0.5" "3000" "AUTO" ""))))
         (setf (nth 1 n) (remove #\^ (substitute #\+ #\& ten)) (nth 2 n) kieu (nth 9 n) (format nil "~,3F" ht))
         (cond (g (let ((i 3)) (dolist (v (list g h)) (dolist (s (list (gpnt3d_x v) (gpnt3d_y v) (gpnt3d_z v))) (setf (nth i n) (format nil "~,6F" s)) (setq i (+ i 1))))))
               (dao (dolist (i '(6 7 8)) (setf (nth i n) (format nil "~,6F" (- (ts-cm-so (nth i n))))))))
         (when dd (setf (nth 15 n) (format nil "~{~A~^|~}" dd)))
         (setq moi (if x (substitute n x ds :test #'eq) (append ds (list n))))
         (ts-cm-viet "@DIR@/cm_cc.txt" (mapcar #'(lambda (y) (let ((s "") (dau t)) (dolist (z y s) (setq s (if dau z (concatenate 'string s (string tab) z)) dau nil)))) moi))
         (ts-cm-viet "@DIR@/cm_chon.txt" (list (first n)))
         (ts-cm-luu) (ts-cm-bao-moi) nil)))))
(defvar *ts-cm-tt* nil) (setq *ts-cm-tt* '(ts-cm-xem c_kieu c_dao c_ht))
(defvar *ts-cm-giu* nil) (setq *ts-cm-giu* nil)
(sd-defdialog 'ts_co_cau
  :dialog-title (ts-vn "TKC Khai cơ cấu")
  :toolbox-button nil
  :variables
  `((C_SUA :range ,(list (list "MOI" :label (ts-vn "Cơ cấu mới"))) :initial-value "MOI" :title ,(ts-vn "Khai cho")
           :after-input (let ((x (find c_sua (ts-cm-cc) :key #'first :test #'equal))) (when x (setq c_ten (second x) c_kieu (third x) c_ht (ts-cm-so (nth 9 x)) c_dao nil))))
    ("-")
    (C_CUM :value-type :part-assembly :multiple-items t :modifies nil :initial-optional t :title ,(ts-vn "Cụm chạy") :prompt-text ,(ts-vn "Bấm cụm hoặc chi tiết sẽ chuyển động. Chọn trên cây cũng được") :next-variable 'c_mat
           :after-input (let ((cu (ts-cm-ten-cum c_cum c_cap))) (when (and c_cum (or (equal c_ten "") (equal c_ten *ts-cm-ten*))) (setq c_ten cu)) (setq *ts-cm-ten* cu c_lay cu)))
    (C_CAP :range (("0" :label ,(ts-vn "Đúng cái bấm")) ("1" :label ,(ts-vn "Cụm chứa nó")) ("2" :label ,(ts-vn "Cụm lớn hơn")) ("3" :label ,(ts-vn "Lớn hơn nữa"))) :initial-value "0" :next-variable (cond ((null c_cum) 'c_cum) ((null c_mat) 'c_mat) (t nil)) :title ,(ts-vn "Lấy")
           :after-input (let ((cu (ts-cm-ten-cum c_cum c_cap))) (when (and c_cum (or (equal c_ten "") (equal c_ten *ts-cm-ten*))) (setq c_ten cu)) (setq *ts-cm-ten* cu c_lay cu)))
    (C_LAY :value-type :display-only :initial-value "" :title ,(ts-vn "Sẽ chạy"))
    (C_MAT :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Hướng chạy") :prompt-text ,(ts-vn "Bấm một mặt: mặt phẳng thì chạy vuông góc với mặt, mặt tròn thì chạy dọc trục hoặc quay quanh trục") :next-variable nil
           :after-input (progn (setq *ts-cm-h* (ts-cm-doc-huong c_mat)) ,*ts-cm-tt*))
    (C_KIEU :range (("T" :label ,(ts-vn "Chạy thẳng")) ("X" :label ,(ts-vn "Quay"))) :initial-value "T" :next-variable (cond ((null c_cum) 'c_cum) ((null c_mat) 'c_mat) (t nil)) :title ,(ts-vn "Chuyển động") :after-input (progn (if (and (equal c_kieu "X") (= c_ht 100)) (setq c_ht 90) nil) ,*ts-cm-tt*))
    (C_HT :value-type :number :initial-value 100 :next-variable (cond ((null c_cum) 'c_cum) ((null c_mat) 'c_mat) (t nil)) :title ,(ts-vn "Hành trình") :after-input ,*ts-cm-tt*)
    (C_DAO :value-type :boolean :initial-value nil :next-variable (cond ((null c_cum) 'c_cum) ((null c_mat) 'c_mat) (t nil)) :title ,(ts-vn "Đảo chiều") :after-input ,*ts-cm-tt*)
    ("-")
    (C_TEN :value-type :string :initial-value "" :initial-optional t :next-variable (cond ((null c_cum) 'c_cum) ((null c_mat) 'c_mat) (t nil)) :title ,(ts-vn "Đặt tên")))
  :prompt-variable 'c_cum
  :after-initialization '(let ((a (ts-doc-dong "@DIR@/cm_sua.txt")))
     (setq *ts-cm-h* nil *ts-cm-xh* nil *ts-cm-ten* "") (sd-set-range 'c_sua (ts-cm-range))
     (let ((x (find a (ts-cm-cc) :key #'first :test #'equal))) (when x (setq c_sua a c_ten (second x) c_kieu (third x) c_ht (ts-cm-so (nth 9 x)))))
     (when *ts-cm-giu* (let ((g *ts-cm-giu*)) (setq *ts-cm-giu* nil c_sua (nth 0 g) c_cum (nth 1 g) c_cap (nth 2 g) c_ten (nth 3 g) c_kieu (nth 4 g) c_dao (nth 5 g) c_ht (nth 6 g) c_lay (nth 7 g) *ts-cm-h* (nth 8 g) *ts-cm-ten* (nth 9 g)))))
  :cleanup-action '(ts-cm-xoa-xem)
  :cancel-action '(ts-cm-bao-moi)
  ;; thieu gi thi bao roi mo lai bang, giu nguyen nhung gi da chon
  :ok-action '(let ((e (progn (ts-cm-xoa-xem) (when *ts-cm-nha* (ts-cm-ve-nha)) (ts-cm-them c_sua (ts-cm-cac-cum c_cum c_cap) c_ten c_kieu c_dao c_ht))))
     (cond ((null e) (ts-cm-bao-moi))
           ((null *ts-cm-may*) (ts-bao e))
           (t (setq *ts-cm-giu* (list c_sua c_cum c_cap c_ten c_kieu c_dao c_ht c_lay *ts-cm-h* *ts-cm-ten*)) (ts-bao e)
              (ts-goi "SD-PUT-BUFFER" (if (and c_cum (null *ts-cm-h*)) "ts_co_cau :c_mat" "ts_co_cau"))))))
;; ---- quay phim. vd_hinh.txt: dong dau "PHIM rong cao giu|ve", roi moi hinh mot dong: luc va 13 so cua may quay (diem dat, diem nhin, huong len, cat sau, cat truoc, phoi canh, truong nhin)
;; moi hinh Creo chup ra @DIR@/vd/f00000.png nen trong suot. Hinh giong het hinh truoc thi bo qua, ben phim tu dung lai hinh cu. "CAM": chi ghi may quay dang nhin va tam may
(defvar *ts-vd-v* nil) (defvar *ts-vd-f* "") (defvar *ts-vd-x* 1920) (defvar *ts-vd-y* 800)
(defun ts-vd-kq (kieu n loi) (ts-cm-viet "@DIR@/vd_kq.txt" (list (format nil "~A~A~D~A~A" kieu (code-char 9) n (code-char 9) loi))))
(defun ts-vd-3s (p) (format nil "~,5F ~,5F ~,5F" (gpnt3d_x p) (gpnt3d_y p) (gpnt3d_z p)))
(defun ts-vd-cam-chu (c)        ; may quay -> chuoi
  (format nil "~A ~A ~A ~,5F ~,5F ~,5F ~,7F" (ts-vd-3s (sd-vp-camera-struct-from-pt c)) (ts-vd-3s (sd-vp-camera-struct-to-pt c)) (ts-vd-3s (sd-vp-camera-struct-up-dir c))
          (sd-vp-camera-struct-back-clip c) (sd-vp-camera-struct-front-clip c) (sd-vp-camera-struct-projection c) (sd-vp-camera-struct-view-field c)))
(defun ts-vd-cam-dat (c s)      ; chuoi -> dat vao may quay c
  (let ((v (mapcar #'ts-cm-so (ts-cm-cat s #\Space))))
    (setf (sd-vp-camera-struct-from-pt c) (ts-nh-diem (nth 0 v) (nth 1 v) (nth 2 v)) (sd-vp-camera-struct-to-pt c) (ts-nh-diem (nth 3 v) (nth 4 v) (nth 5 v)) (sd-vp-camera-struct-up-dir c) (ts-nh-diem (nth 6 v) (nth 7 v) (nth 8 v))
          (sd-vp-camera-struct-view-field c) (nth 12 v))
    (sd-set-vp-camera *ts-vd-v* c :smooth nil) (ts-vd-den-xoay c)))
;; den cua Creo dung yen khi dat may quay bang lenh: mat may quay di thi toi. Tu xoay den theo may quay
(defvar *ts-vd-den* nil) (defvar *ts-vd-i* 1) (defvar *ts-vd-h* nil)
(defun ts-vd-khung (c) (let* ((b (ts-nh-huong (sd-vec-subtract (sd-vp-camera-struct-from-pt c) (sd-vp-camera-struct-to-pt c)))) (r (ts-nh-huong (sd-vec-cross-product (sd-vp-camera-struct-up-dir c) b)))) (list r (sd-vec-cross-product b r) b)))
(defun ts-vd-den-nho () (setq *ts-vd-den* nil) ; Creo doc huong den theo mat nhin (phai, len, lui) nhung lenh dat lai nhan theo toa do chung
  (dotimes (i 15) (let* ((n (+ i 1)) (h (and (equal (ts-goi "SD-INQ-VP-LIGHT-SWITCH" *ts-vd-v* n) :on) (equal (ts-goi "SD-INQ-VP-LIGHT-FOLLOW" *ts-vd-v* n) :viewer) (ts-goi "SD-INQ-VP-LIGHT-DIRECTION" *ts-vd-v* n)))) (when h (push (list n h) *ts-vd-den*)))))
(defun ts-vd-den-xoay (c) (let ((k (ts-vd-khung c)))
  (dolist (d *ts-vd-den*) (setq *ts-vd-i* (first d) *ts-vd-h* (sd-vec-add (sd-vec-scale (first k) (gpnt3d_x (second d))) (sd-vec-add (sd-vec-scale (second k) (gpnt3d_y (second d))) (sd-vec-scale (third k) (gpnt3d_z (second d)))))) (ts-nh-do '(set_light_direction *ts-vd-v* *ts-vd-i* *ts-vd-h*)))))
(defun ts-vd-chup (f) (let ((tam "@DIR@/vd/tam.png")) (setq *ts-vd-f* tam) (when (probe-file tam) (delete-file tam))
  (ts-nh-do '(create_thumbnail :vport *ts-vd-v* :size :user :size_x *ts-vd-x* :size_y *ts-vd-y* :transparent :on :filename *ts-vd-f*)) (when (probe-file tam) (rename-file tam f) t)))
;; hop bao tung chi tiet theo toa do chung, moi dong 6 so: de phan mem can khung hinh cho vua may
(defun ts-vd-hop (o) (let ((l nil)) (dolist (p (ts-bl-duyet o) l) (let ((h (ts-bl-hop p))) (when h (push (concatenate 'string (ts-vd-3s (first h)) " " (ts-vd-3s (second h))) l))))))
;; hop bao cac cum chay thang khi da di het hanh trinh, them so 1 o cuoi dong
(defun ts-vd-hop-chay () (let ((l nil) (ds (ts-cm-cc))) (ts-cm-nap)
  (dolist (x *ts-cm-o*) (let ((m (assoc (sixth x) *ts-cm-m* :test #'equal)) (c (find (sixth x) ds :key #'first :test #'equal)))
    (when (and m c (equal (second m) "T")) (let ((v (sd-vec-scale (fourth m) (ts-cm-so (nth 9 c))))) (dolist (p (ts-bl-duyet (second x))) (let ((h (ts-bl-hop p))) (when h (push (concatenate 'string (ts-vd-3s (sd-vec-add (first h) v)) " " (ts-vd-3s (sd-vec-add (second h) v)) " 1") l))))))))
  (ts-cm-ve-nha) l))
(defun ts-vd-lam ()
  (let* ((l (ts-cm-dong "@DIR@/vd_hinh.txt")) (d (ts-cm-cat (first l) #\Space)) (viec (first d)))
    (setq *ts-nh-loi* "" *ts-vd-v* (sd-inq-current-vp))
    (cond
      ((or (null *ts-cm-may*) (null (sd-inq-obj-pathname *ts-cm-may*))) (ts-vd-kq "LOI" 0 (ts-vn "Model của máy đã đóng. Hãy bấm lại nút Chạy máy trong Creo.")))
      ((null *ts-vd-v*) (ts-vd-kq "LOI" 0 (ts-vn "Creo không có cửa sổ 3D nào đang mở.")))
      ((equal viec "CAM")
       (let ((h (ts-bl-hop *ts-cm-may*)) (c (sd-inq-vp-camera *ts-vd-v*)))
         (ts-cm-viet "@DIR@/vd_cam.txt" (append (list (ts-vd-cam-chu c) (if h (ts-vd-3s (sd-vec-scale (sd-vec-add (first h) (second h)) 0.5)) (ts-vd-3s (sd-vp-camera-struct-to-pt c)))) (if h (append (ts-vd-hop *ts-cm-may*) (ts-vd-hop-chay)) nil)))
         (ts-vd-kq "CAM" 0 "")))
      (t
       (ts-cm-luu)
       (let* ((thieu (ts-cm-nap)) (doan (mapcar #'(lambda (x) (cons (nth 1 x) (mapcar #'ts-cm-so (subseq x 2 7)))) (rest (mapcar #'ts-cm-tu (ts-cm-dong "@DIR@/cm_chay.txt"))))) (c0 (sd-inq-vp-camera *ts-vd-v*)) (c (sd-inq-vp-camera *ts-vd-v*)) (i 0) (cu "") (tcu "") (ccu "") (loi nil) (dung nil))
         (setq *ts-vd-x* (round (ts-cm-so (nth 1 d))) *ts-vd-y* (round (ts-cm-so (nth 2 d))))
         (if thieu (ts-vd-kq "LOI" 0 (format nil "~A ~{~A~^, ~}." (ts-vn "Không thấy cụm chạy của cơ cấu:") thieu))
           (progn
             (ts-cm-dung-p) (ts-vd-den-nho) (ts-vd-kq "BAT" 0 "")
             (unwind-protect
                 (dolist (x (rest l))
                   (when (ts-cm-dung-p) (setq dung t) (return))
                   (unless (equal x cu)
                     (let* ((k (position #\Space x)) (tg (subseq x 0 k)) (cam (subseq x (+ k 1))))
                       (unless (equal tg tcu) (unless (ts-cm-dat (ts-cm-so tg) doan) (setq loi (format nil "~A ~A" (ts-vn "Creo không cho di chuyển cụm này.") *ts-nh-loi*)) (return)))
                       (unless (equal cam ccu) (ts-vd-cam-dat c cam))
                       (unless (ts-vd-chup (format nil "@DIR@/vd/f~5,'0D.png" i)) (setq loi (format nil "~A ~A" (ts-vn "Creo không chụp được hình.") *ts-nh-loi*)) (return))
                       (setq tcu tg ccu cam cu x)))
                   (setq i (+ i 1)))
               (ts-cm-ve-nha) (sd-set-vp-camera *ts-vd-v* c0 :smooth nil) (ts-vd-den-xoay c0) (sd-redraw-vp *ts-vd-v*))
             (ts-vd-kq (cond (loi "LOI") (dung "DUNG") (t "XONG")) i (or loi "")))))))
    nil))
(sd-defdialog 'ts_cm_phim :dialog-title (ts-vn "TKC Quay phim") :toolbox-button nil :variables '((INFO :title "OK")) :ok-action '(ts-vd-lam))
(defun ts-cm-g-phim () (ts-goi "SD-PUT-BUFFER" "ts_cm_phim complete"))
(push :cm *ts-them*)
