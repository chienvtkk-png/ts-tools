;; ts_tv.lsp - Thu vien 3D cua nguoi dung: lap mot file co san vao cum, cat mot chi tiet vao thu vien, chup hinh nho.
;; Phan mem lo thu muc va ten tieng Viet; Creo chi doc ghi trong @DIR@/tv voi ten khong dau. Can ts_tab, ts_nhom, ts_dl, ts_bl, ts_luu, ts_khai
(in-package :ts-tools)

(defvar *ts-tv-o* nil) (defvar *ts-tv-a* nil) (defvar *ts-tv-n* nil) (defvar *ts-tv-f* nil) (defvar *ts-tv-v* nil) (defvar *ts-tv-w* nil)
(defvar *ts-tv-1* nil) (defvar *ts-tv-2* nil) (defvar *ts-tv-3* nil) (defvar *ts-tv-4* nil) (defvar *ts-tv-5* nil) (defvar *ts-tv-6* nil)
(defvar *ts-tv-viec* nil)        ; dong viec dang lam
(defvar *ts-tv-ten* "")          ; ten chi tiet se lap
(defvar *ts-tv-m* nil)           ; mat lap cua chi tiet: (goc huong-ra ngang) theo toa do rieng cua no
(defvar *ts-tv-c* nil)           ; cho dat: (goc huong-ra ngang chi-tiet)
(defvar *ts-tv-giu* nil)         ; chi tiet dang cam, chua bam OK
(defvar *ts-tv-luu* nil)         ; t khi mat lap vua duoc chi, can ghi nho
(defvar *ts-tv-loi* "") (defvar *ts-tv-kq* nil) ; kq: t khi da dat vao cho

(defun ts-tv-goc () (sd-pathname-to-obj "/"))
(defun ts-tv-con ()              ; chi tiet, cum o cap cao nhat
  (mapcar #'sd-inq-obj-pathname (ts-lu-tren)))
(defun ts-tv-xoa (o) (when o (setq *ts-tv-o* o) (ts-nh-do '(delete_3d *ts-tv-o*))))
(defun ts-tv-noi (cha ten) (sd-pathname-to-obj (concatenate 'string (if (equal (sd-inq-obj-pathname cha) "/") "" (sd-inq-obj-pathname cha)) "/" ten)))
(defun ts-tv-duoi (f) (let ((i (position #\. f :from-end t))) (if i (string-downcase (subseq f (+ i 1))) "")))
(defun ts-tv-doc-file (f)        ; mo file, tra ve cac chi tiet, cum moi hien ra o cap cao nhat
  (let ((truoc (ts-tv-con)) (d (ts-tv-duoi f)))
    (setq *ts-tv-f* f *ts-nh-loi* "")
    (cond ((equal d "pkg") (ts-nh-do '(load_package *ts-tv-f*)))
          (t (ts-nh-do '(step_import :filename *ts-tv-f*))))
    (remove-if #'(lambda (o) (member (sd-inq-obj-pathname o) truoc :test #'equal)) (ts-lu-tren))))

;; ---- dua ve dung mot cum hoac chi tiet mang ten muon dat, nam trong cha
(defun ts-tv-chep (o cha ten)    ; ban chung noi dung cua o, giu nguyen cho
  (setq *ts-tv-o* o *ts-tv-a* cha *ts-tv-n* (ts-nh-ten-moi cha ten)
        *ts-tv-1* (ts-nh-diem 0 0 0) *ts-tv-3* (ts-nh-diem 0 0 20) *ts-tv-5* (ts-nh-diem 20 0 0))
  (if (ts-nh-do '(create_multiple_pa :share :owner *ts-tv-a* :name *ts-tv-n* :source *ts-tv-o* :keep_attr :on :match_three_pts *ts-tv-1* *ts-tv-1* *ts-tv-3* *ts-tv-3* *ts-tv-5* *ts-tv-5*))
      (ts-tv-noi cha *ts-tv-n*) nil))
(defun ts-tv-gom (l cha ten)
  (let ((r nil))
    (if (rest l)
        (progn (setq *ts-tv-a* cha *ts-tv-n* (ts-nh-ten-moi cha ten))
               (when (ts-nh-do '(create_assembly :name *ts-tv-n* :owner *ts-tv-a*))
                 (setq r (ts-tv-noi cha *ts-tv-n*))
                 (dolist (x l) (ts-tv-chep x r (ts-bom-goc-ten (sd-inq-obj-basename x))))))
      (setq r (ts-tv-chep (first l) cha ten)))
    (when r (dolist (x l) (ts-tv-xoa x)))
    r))
(defun ts-tv-tim (khoa ngay)     ; mot con da lay tu dung file nay, de dung chung
  (labels ((di (o) (dolist (k (sd-inq-obj-children o))
                     (when (or (sd-inq-part-p k) (sd-inq-assembly-p k))
                       (when (and (equal (ts-tkc-doc k "TKC_TV" :FILE) khoa) (equal (ts-tkc-doc k "TKC_TV" :NGAY) ngay)) (return-from ts-tv-tim k))
                       (when (sd-inq-assembly-p k) (di k))))))
    (di (ts-tv-goc)) nil))

;; ---- doc mat bam: (goc huong-ra ngang chi-tiet)
(defun ts-tv-bam (f)
  (let ((c (find-symbol "SD-RETRIEVE-PICK-POINT" "ELAN")))
    (setq *ts-sl-q* nil *ts-sl-qf* f)
    (when (and c (fboundp c)) (ts-nh-do (list 'setq '*ts-sl-q* (list c '*ts-sl-qf*))))
    (if (and *ts-sl-q* (gpnt3d-p *ts-sl-q*)) *ts-sl-q* nil)))
(defun ts-tv-khoang (b goc n)    ; hop bao mat chieu len huong n, tinh tu goc: (nho lon)
  (let ((l nil) (a (sd-face-ll-pnt b)) (c (sd-face-ur-pnt b)))
    (dolist (x (list (gpnt3d_x a) (gpnt3d_x c))) (dolist (y (list (gpnt3d_y a) (gpnt3d_y c))) (dolist (z (list (gpnt3d_z a) (gpnt3d_z c)))
      (push (ts-dl-d (sd-vec-subtract (ts-nh-diem x y z) goc) n) l))))
    (list (apply #'min l) (apply #'max l))))
(defun ts-tv-mat-cua (p) (setq *ts-dl-p* p) (ts-nh-chon '(get_selection :focus_type *sd-face-seltype* :select :in_part *ts-dl-p*)))
(defun ts-tv-tron-gan (p goc n q) ; tam mieng tron gan cho bam q nhat tren mat phang (goc n)
  (let ((tot nil) (k 0))
    (dolist (f (ts-tv-mat-cua p))
      (let ((g (ts-dl-geo f)) (b (sd-inq-face-geo f :dest-space :global)))
        (when (and g b (sd-cylinder-p g) (> (- (sd-face-u-end b) (sd-face-u-start b)) 3.0) (> (abs (ts-dl-d (sd-cylinder-axis-dir g) n)) 0.9999))
          (let ((h (ts-tv-khoang b goc n)))
            (when (and (< (first h) 0.05) (> (second h) -0.05))
              (let* ((a (sd-cylinder-center g)) (c (sd-vec-subtract a (sd-vec-scale n (ts-dl-d (sd-vec-subtract a goc) n)))) (r (sd-cylinder-radius g))
                     (e (abs (- (sd-vec-length (sd-vec-subtract q c)) r))))
                (when (and (<= e (max 15 r)) (or (null tot) (< e k))) (setq tot c k e))))))))
    tot))
(defun ts-tv-doc-mat (f kieu)    ; kieu: TU, GIUA, DUNG
  (let* ((g (ts-dl-geo f)) (b (sd-inq-face-geo f :dest-space :global)) (p (sd-inq-parent-obj f)) (q (ts-tv-bam f)))
    (cond ((or (null g) (null p)) nil)
          ((sd-plane-p g)
           (let* ((m (ts-dl-mat f)) (n (fifth m)) (giua (sd-vec-add (second m) (sd-vec-add (sd-vec-scale (third m) (/ (sixth m) 2)) (sd-vec-scale (fourth m) (/ (seventh m) 2))))))
             (when q (setq q (sd-vec-subtract q (sd-vec-scale n (ts-dl-d (sd-vec-subtract q (second m)) n)))))
             (list (cond ((or (null q) (equal kieu "GIUA")) giua) ((equal kieu "DUNG") q) (t (or (ts-tv-tron-gan p (second m) n q) giua))) n (third m) p)))
          ((and b (sd-cylinder-p g))
           (let* ((n (ts-nh-huong (sd-cylinder-axis-dir g))) (a (sd-cylinder-center g)) (h (ts-tv-khoang b a n)) (m (/ (+ (first h) (second h)) 2)) (tq (if q (ts-dl-d (sd-vec-subtract q a) n) (second h)))
                  (x (if (>= tq m) (second h) (first h))) (n (if (>= tq m) n (sd-vec-scale n -1))) (goc (sd-vec-add a (sd-vec-scale (ts-nh-huong (sd-cylinder-axis-dir g)) x))) (u nil))
             (dolist (y (ts-tv-mat-cua p))
               (when (null u)
                 (let ((z (ts-dl-geo y)))
                   (when (and z (sd-plane-p z) (> (ts-dl-d (sd-plane-normal z) n) 0.9999) (< (abs (ts-dl-d (sd-vec-subtract (sd-plane-origin z) goc) n)) 0.05))
                     (setq u (third (ts-dl-mat y)))))))
             (unless u (setq u (if (< (abs (gpnt3d_x n)) 0.9) (ts-nh-diem 1 0 0) (ts-nh-diem 0 1 0)) u (ts-nh-huong (sd-vec-subtract u (sd-vec-scale n (ts-dl-d u n))))))
             (list goc n u p)))
          (t nil))))
(defun ts-tv-rieng (o m)         ; (goc n u) chung -> toa do rieng cua o, dang ba diem
  (mapcar #'(lambda (x) (sd-vec-xform x :source-space :global :dest-space o)) (list (first m) (sd-vec-add (first m) (sd-vec-scale (second m) 20)) (sd-vec-add (first m) (sd-vec-scale (third m) 20)))))
(defun ts-tv-trong-p (p o)       ; p nam trong o
  (loop (when (null p) (return nil)) (when (ts-lu-bang p o) (return t)) (setq p (sd-inq-parent-obj p))))

;; ---- ghi nho mat lap: 9 so tren mot dong
(defun ts-tv-ghi-mat (f m)
  (with-open-file (s f :direction :output :if-exists :supersede :if-does-not-exist :create)
    (format s "~{~A~^ ~}~%" (mapcan #'(lambda (p) (mapcar #'(lambda (x) (format nil "~,5F" x)) (list (gpnt3d_x p) (gpnt3d_y p) (gpnt3d_z p)))) m))))
(defun ts-tv-doc-mat-nho (f)
  (let ((l nil))
    (when (probe-file f)
      (with-open-file (s f :direction :input) (dotimes (i 9) (let ((x (read s nil nil))) (when (numberp x) (push x l)))))
      (setq l (nreverse l)))
    (if (= (length l) 9) (list (ts-nh-diem (nth 0 l) (nth 1 l) (nth 2 l)) (ts-nh-diem (nth 3 l) (nth 4 l) (nth 5 l)) (ts-nh-diem (nth 6 l) (nth 7 l) (nth 8 l))) nil)))

;; ---- hinh nho: chup trong mot khung nhin rieng roi dong lai, khong dung toi khung nhin dang lam
(defun ts-tv-chup (o f)
  (let* ((cu (ts-goi "SD-INQ-CURRENT-VP")) (to (and cu (ts-goi "SD-INQ-VP-MAXIMIZED-P" cu))) (ok nil))
    (setq *ts-tv-o* o *ts-tv-f* f *ts-tv-w* cu)
    (when (probe-file f) (delete-file f))
    (when (ts-nh-do '(create_vp))
      (setq *ts-tv-v* (ts-goi "SD-INQ-CURRENT-VP"))
      (when (and *ts-tv-v* (not (equal *ts-tv-v* cu)))
        (ts-nh-do '(set_vp_drawlist *ts-tv-v* *ts-tv-o*))
        (setq *ts-tv-1* (ts-nh-diem -1 1 -1)) (ts-nh-do '(set_vp_direction *ts-tv-v* *ts-tv-1*))
        (ts-nh-do '(fit_vp *ts-tv-v*))
        (ts-nh-do '(create_thumbnail :vport *ts-tv-v* :transparent :on :filename *ts-tv-f*))
        (setq ok (if (probe-file f) t nil))
        (ts-nh-do '(delete_vp *ts-tv-v*)))
      (when to (ts-goi "SD-MAXIMIZE-VP" cu)))
    ok))

;; mo file, tao cum lam doi chi tiet dang lam: nho lai roi tra ve
(defun ts-tv-nho-cp () (let ((c (ts-goi "SD-INQ-CURR-PART"))) (if (and c (sd-inq-obj-pathname c)) c nil)))
(defun ts-tv-tra-cp (c) (when (and c (sd-inq-obj-pathname c)) (setq *ts-tv-w* c) (let ((e *ts-nh-loi*)) (ts-nh-do '(current_part *ts-tv-w*)) (setq *ts-nh-loi* e))))

;; chep chung noi dung thi ban moi chua hien tren khung nhin
(defun ts-tv-hien (o) (setq *ts-tv-o* o *ts-tv-w* (ts-goi "SD-INQ-CURRENT-VP")) (when *ts-tv-w* (let ((e *ts-nh-loi*)) (ts-nh-do '(add_to_vp_drawlist *ts-tv-w* *ts-tv-o*)) (setq *ts-nh-loi* e))))

;; ---- lap vao cum
(defun ts-tv-cum ()              ; cum dang lam
  (let ((c (ts-goi "SD-INQ-CURR-PART")) (l (ts-lu-cum)))
    (cond ((and c (sd-inq-obj-pathname c)) (ts-bl-chu c)) ((and l (sd-inq-assembly-p l)) l) (t (ts-tv-goc)))))
(defun ts-tv-doi (o a b)         ; tinh tien tu a den b
  (setq *ts-tv-o* o *ts-tv-1* a *ts-tv-2* b *ts-tv-3* (sd-vec-add a (ts-nh-diem 0 0 20)) *ts-tv-4* (sd-vec-add b (ts-nh-diem 0 0 20)) *ts-tv-5* (sd-vec-add a (ts-nh-diem 20 0 0)) *ts-tv-6* (sd-vec-add b (ts-nh-diem 20 0 0)))
  (ts-nh-do '(position_pa *ts-tv-o* :match_three_pts *ts-tv-1* *ts-tv-2* *ts-tv-3* *ts-tv-4* *ts-tv-5* *ts-tv-6*)))
(defun ts-tv-hop (l)             ; hop bao chung cua nhieu vat
  (let ((a nil) (b nil))
    (dolist (o l) (let ((h (ts-bl-hop o)))
      (when h (let ((p (first h)) (q (second h)))
        (setq a (if a (ts-nh-diem (min (gpnt3d_x a) (gpnt3d_x p)) (min (gpnt3d_y a) (gpnt3d_y p)) (min (gpnt3d_z a) (gpnt3d_z p))) p)
              b (if b (ts-nh-diem (max (gpnt3d_x b) (gpnt3d_x q)) (max (gpnt3d_y b) (gpnt3d_y q)) (max (gpnt3d_z b) (gpnt3d_z q))) q))))))
    (if a (list a b) nil)))
(defun ts-tv-dang-dung-p (o)     ; noi dung cua o con ban khac trong phien
  (let ((id (sd-inq-obj-contents-sysid o)))
    (labels ((di (k) (dolist (c (sd-inq-obj-children k))
                       (when (or (sd-inq-part-p c) (sd-inq-assembly-p c) (sd-inq-container-p c))
                         (when (and (equal (sd-inq-obj-contents-sysid c) id) (not (ts-lu-bang c o))) (return-from ts-tv-dang-dung-p t))
                         (unless (sd-inq-part-p c) (di c))))))
      (di (ts-tv-goc)) nil)))
(defun ts-tv-nap ()              ; viec.txt: LAP ten-file ten khoa ngay
  (let* ((v (first (ts-lu-dong "@DIR@/tv/viec.txt"))) (f (concatenate 'string "@DIR@/tv/" (or (second v) ""))) (cp (ts-tv-nho-cp)) (cha (ts-tv-cum)) (hc (ts-tv-hop (if (equal (sd-inq-obj-pathname cha) "/") (ts-lu-tren) (list cha)))) (co nil) (o nil))
    (setq *ts-tv-viec* v *ts-tv-ten* (or (third v) "") *ts-tv-m* nil *ts-tv-c* nil *ts-tv-giu* nil *ts-tv-luu* nil *ts-tv-kq* nil *ts-tv-loi* "" *ts-nh-loi* "")
    (cond ((not (and (equal (first v) "LAP") (>= (length v) 5))) (ts-bao (ts-vn "Hãy chọn chi tiết trong Thư viện 3D trước.")))
          (t (setq co (ts-tv-tim (fourth v) (fifth v)))
             (setq o (if co (ts-tv-chep co cha *ts-tv-ten*) (if (probe-file f) (let ((l (ts-tv-doc-file f))) (if l (ts-tv-gom l cha *ts-tv-ten*) nil)) nil)))
             (ts-tv-tra-cp cp)
             (cond ((null o) (ts-bao (format nil "~A ~A. ~A" (ts-vn "Creo không mở được") *ts-tv-ten* *ts-nh-loi*)))
                   (t (unless co
                        ;; chi tiet nay von dang nam trong may (vua cat tu day ra) thi Creo dung chung noi dung: khong doi loai, so ban ve cua no
                        (unless (ts-tv-dang-dung-p o)
                          (ts-tkc-ghi o "TKC_TV" :FILE (fourth v) :NGAY (fifth v))
                          (unless (equal (ts-tkc-doc o "TKC_SO" :SO) "") (ts-tkc-ghi o "TKC_SO" :SO "" :GOC ""))
                          (setq *ts-cay-im* t) (ts-kb-ghi o :LOAI "MN") (setq *ts-cay-im* nil *ts-kb-luc* nil))
                        (unless (equal (sixth v) "CO") (ts-tv-chup o "@DIR@/tv/lap.png")))
                      (ts-tv-hien o)
                      (setq *ts-tv-giu* o *ts-tv-m* (ts-tv-doc-mat-nho "@DIR@/tv/lap.txt"))
                      (let ((h (ts-bl-hop o))) ; de ben canh cum cho de thay
                        (when (and h hc) (ts-tv-doi o (first h) (ts-nh-diem (+ (gpnt3d_x (second hc)) 30) (gpnt3d_y (first hc)) (gpnt3d_z (first hc))))))
                      (when (null *ts-tv-m*) (setq *ts-tv-v* (ts-goi "SD-INQ-CURRENT-VP")) (ts-nh-do '(fit_vp *ts-tv-v*)))
                      (ts-goi "SD-PUT-BUFFER" (if *ts-tv-m* "ts_tv_lap :v_cho" "ts_tv_lap :v_mat"))))))))
(defun ts-tv-dat (goc lat)       ; dua chi tiet vao cho; tra ve cau bao
  (cond ((null *ts-tv-giu*) "")
        ((null *ts-tv-m*) (ts-vn "Chỉ mặt lắp"))
        ((null *ts-tv-c*) (ts-vn "Chỉ chỗ đặt"))
        (t (let* ((o *ts-tv-giu*) (m (mapcar #'(lambda (x) (sd-vec-xform x :source-space o :dest-space :global)) *ts-tv-m*))
                  (n (if lat (second *ts-tv-c*) (sd-vec-scale (second *ts-tv-c*) -1))) (u (third *ts-tv-c*)) (w (sd-vec-cross-product (second *ts-tv-c*) u))
                  (h (cond ((equal goc "90") w) ((equal goc "180") (sd-vec-scale u -1)) ((equal goc "270") (sd-vec-scale w -1)) (t u))) (d (first *ts-tv-c*)) (cha (ts-bl-chu (fourth *ts-tv-c*))) (ok nil))
             (setq *ts-tv-o* o *ts-tv-1* (first m) *ts-tv-3* (second m) *ts-tv-5* (third m) *ts-tv-2* d *ts-tv-4* (sd-vec-add d (sd-vec-scale n 20)) *ts-tv-6* (sd-vec-add d (sd-vec-scale h 20)))
             (if (ts-lu-bang cha (or (sd-inq-parent-obj o) (ts-tv-goc)))
                 (setq ok (ts-nh-do '(position_pa *ts-tv-o* :match_three_pts *ts-tv-1* *ts-tv-2* *ts-tv-3* *ts-tv-4* *ts-tv-5* *ts-tv-6*)))
               (progn (setq *ts-tv-a* cha *ts-tv-n* (ts-nh-ten-moi cha *ts-tv-ten*))
                      (when (ts-nh-do '(create_multiple_pa :share :owner *ts-tv-a* :name *ts-tv-n* :source *ts-tv-o* :keep_attr :on :match_three_pts *ts-tv-1* *ts-tv-2* *ts-tv-3* *ts-tv-4* *ts-tv-5* *ts-tv-6*))
                        (let ((k (ts-tv-noi cha *ts-tv-n*))) (when k (setq ok t *ts-tv-giu* k) (ts-tv-hien k) (ts-tv-xoa o))))))
             (setq *ts-tv-kq* ok)
             (if ok (ts-vn "Đã đặt") (format nil "~A ~A" (ts-vn "Không đặt được.") *ts-nh-loi*))))))
(defun ts-tv-chi-mat (f kieu)    ; bam mat lap
  (let ((m (if (ts-tv-trong-p (sd-inq-parent-obj f) *ts-tv-giu*) (ts-tv-doc-mat f kieu) :ngoai)))
    (cond ((eq m :ngoai) (setq *ts-tv-loi* (ts-vn "Bấm sai chỗ")) nil)
          ((null m) (setq *ts-tv-loi* (ts-vn "Bấm mặt phẳng")) nil)
          (t (setq *ts-tv-loi* "" *ts-tv-m* (ts-tv-rieng *ts-tv-giu* m) *ts-tv-luu* t) t))))
(defun ts-tv-chi-cho (f kieu)
  (let ((m (if (ts-tv-trong-p (sd-inq-parent-obj f) *ts-tv-giu*) :trong (ts-tv-doc-mat f kieu))))
    (cond ((eq m :trong) (setq *ts-tv-loi* (ts-vn "Bấm sai chỗ")) nil)
          ((null m) (setq *ts-tv-loi* (ts-vn "Bấm mặt phẳng")) nil)
          (t (setq *ts-tv-loi* "" *ts-tv-c* m) t))))
(defun ts-tv-cau (goc lat) (let ((e *ts-tv-loi*)) (if (equal e "") (ts-tv-dat goc lat) e)))
(defun ts-tv-dat-duoc () (if *ts-tv-kq* "" (ts-vn "Chi tiết còn nằm cạnh cụm vì chưa chỉ đủ mặt lắp và chỗ đặt.")))
(defun ts-tv-xong ()
  (unless (equal (ts-tv-dat-duoc) "") (ts-bao (ts-tv-dat-duoc)))
  (when (and *ts-tv-luu* *ts-tv-m*) (ts-tv-ghi-mat "@DIR@/tv/lap_moi.txt" *ts-tv-m*))
  (setq *ts-tv-giu* nil) (ts-cay-moi))
(defun ts-tv-bo () (when *ts-tv-giu* (let ((o *ts-tv-giu*)) (setq *ts-tv-giu* nil) (ts-tv-xoa o) (ts-cay-moi))))

(sd-defdialog 'ts_tv_nap :dialog-title (ts-vn "TKC Thư viện 3D") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để lấy chi tiết"))) :ok-action '(ts-tv-nap))
(sd-defdialog 'ts_tv_lap
  :dialog-title (ts-vn "TKC Lắp từ thư viện")
  :toolbox-button nil
  :variables
  `((V_MAT :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Mặt lắp") :prompt-text ,(ts-vn "Bấm mặt lắp trên chi tiết vừa lấy, sát mép tròn thì lấy tâm vòng tròn đó. Phần mềm nhớ cho lần sau")
           :after-input (progn (ts-tv-chi-mat v_mat v_tam) (setq v_kq (ts-tv-cau v_goc v_lat))) :next-variable (if (and *ts-tv-m* (null *ts-tv-c*)) 'v_cho nil))
    (V_CHO :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Chỗ đặt") :prompt-text ,(ts-vn "Bấm mặt trên cụm, sát lỗ nào thì lấy tâm lỗ đó")
           :after-input (progn (ts-tv-chi-cho v_cho v_tam) (setq v_kq (ts-tv-cau v_goc v_lat))))
    (V_TAM :range (("TU" :label ,(ts-vn "Tâm lỗ gần")) ("GIUA" :label ,(ts-vn "Giữa mặt")) ("DUNG" :label ,(ts-vn "Đúng chỗ bấm"))) :initial-value "TU" :title ,(ts-vn "Lấy tâm")
           :after-input (progn (when v_cho (ts-tv-chi-cho v_cho v_tam)) (setq v_kq (ts-tv-cau v_goc v_lat))))
    ("-")
    (V_GOC :range (("0" :label ,(ts-vn "0°")) ("90" :label ,(ts-vn "90°")) ("180" :label ,(ts-vn "180°")) ("270" :label ,(ts-vn "270°"))) :initial-value "0" :title ,(ts-vn "Xoay") :after-input (setq v_kq (ts-tv-cau v_goc v_lat)))
    (V_LAT :value-type :boolean :initial-value nil :title ,(ts-vn "Lật ngược") :after-input (setq v_kq (ts-tv-cau v_goc v_lat)))
    ("-")
    (V_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả")))
  :after-initialization '(setq v_kq (ts-tv-cau "0" nil))
  :ok-action '(ts-tv-xong)
  :cancel-action '(ts-tv-bo)
  :cleanup-action '(ts-cay-xa))

;; ---- cat mot chi tiet vao thu vien
(defun ts-tv-mo (viec) (ts-tab-mo viec nil))
(defun ts-tv-cat (o ten mat kieu)
  (let ((m (if mat (ts-tv-doc-mat mat kieu) nil)) (f "@DIR@/tv/cat.pkg"))
    (cond ((null o) (ts-vn "Hãy bấm chi tiết cần cất."))
          ((or (equal ten "") (find-if #'(lambda (c) (find c "\\/:*?\"<>|")) ten)) (ts-vn "Tên trống hoặc có ký tự \\ / : * ? < > |"))
          ((and mat (not (ts-tv-trong-p (sd-inq-parent-obj mat) o))) (ts-vn "Mặt lắp phải nằm trên chi tiết cần cất."))
          (t (dolist (x '("cat.pkg" "cat.png" "cat.txt" "cat_ten.txt")) (let ((g (concatenate 'string "@DIR@/tv/" x))) (when (probe-file g) (delete-file g))))
             (setq *ts-tv-o* o *ts-tv-f* f *ts-nh-loi* "")
             (ts-nh-do '(save_package :objects *ts-tv-o* :filename *ts-tv-f* :overwrite))
             (cond ((not (probe-file f)) (format nil "~A ~A" (ts-vn "Creo không lưu được.") *ts-nh-loi*))
                   (t (ts-tv-chup o "@DIR@/tv/cat.png")
                      (when m (ts-tv-ghi-mat "@DIR@/tv/cat.txt" (ts-tv-rieng o m)))
                      (with-open-file (s "@DIR@/tv/cat_ten.txt" :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8) (format s "~A~%" ten))
                      (ts-goi "SD-PUT-BUFFER" "(ts-tools::ts-tv-mo \"TVCAT\")")
                      nil))))))
(sd-defdialog 'ts_tv_cat
  :dialog-title (ts-vn "TKC Cất vào thư viện")
  :toolbox-button nil
  :variables
  `((T_MUC :value-type :display-only :initial-value "" :title ,(ts-vn "Vào mục"))
    ("-")
    (T_O :value-type :part-assembly :modifies nil :title ,(ts-vn "Chi tiết") :prompt-text ,(ts-vn "Bấm chi tiết hoặc cụm cần cất")
         :after-input (setq t_ten (ts-bom-goc-ten (sd-inq-obj-basename t_o))))
    (T_TEN :value-type :string :initial-value "" :title ,(ts-vn "Tên"))
    ("-")
    (T_MAT :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Mặt lắp") :prompt-text ,(ts-vn "Bấm mặt sẽ áp vào máy, sát mép tròn thì lấy tâm vòng tròn đó. Có thể bỏ trống"))
    (T_TAM :range (("TU" :label ,(ts-vn "Tâm lỗ gần")) ("GIUA" :label ,(ts-vn "Giữa mặt")) ("DUNG" :label ,(ts-vn "Đúng chỗ bấm"))) :initial-value "TU" :title ,(ts-vn "Lấy tâm")))
  :prompt-variable 't_o
  :after-initialization '(setq t_muc (or (second (first (ts-lu-dong "@DIR@/tv/viec.txt"))) ""))
  :ok-action '(let ((e (ts-tv-cat t_o t_ten t_mat t_tam))) (when e (ts-bao e))))

;; ---- chup hinh cho cac file nguoi dung tu chep vao: viec.txt moi dong HINH ten-file ten-hinh
(defun ts-tv-hinh () (let ((cp (ts-tv-nho-cp))) (ts-tv-hinh2) (ts-tv-tra-cp cp)) (ts-goi "SD-PUT-BUFFER" "(ts-tools::ts-tv-mo \"TVHINH\")"))
(defun ts-tv-hinh2 ()
  (dolist (v (ts-lu-dong "@DIR@/tv/viec.txt"))
    (when (and (equal (first v) "HINH") (>= (length v) 3))
      (let ((l (ts-tv-doc-file (concatenate 'string "@DIR@/tv/" (second v)))))
        (when l
          (let ((o (if (rest l) (ts-tv-gom l (ts-tv-goc) "TKC_TV") (first l))))
            (when o (ts-tv-chup o (concatenate 'string "@DIR@/tv/" (third v))) (ts-tv-xoa o))))))))
(sd-defdialog 'ts_tv_hinh :dialog-title (ts-vn "TKC Tạo hình thư viện") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để tạo hình"))) :ok-action '(ts-tv-hinh))
(push :tv *ts-them*)
