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
(defun ts-tv-mat-chu (m)         ; 3 diem -> chuoi, luu cung model de sau nay thay thiet bi khong phai chi lai
  (format nil "~{~A~^ ~}" (mapcan #'(lambda (p) (mapcar #'(lambda (x) (format nil "~,5F" x)) (list (gpnt3d_x p) (gpnt3d_y p) (gpnt3d_z p)))) m)))
(defun ts-tv-chu-mat (s)
  (let ((l (if (equal s "") nil (mapcar #'ts-cm-so (ts-cm-cat s #\Space)))))
    (if (= (length l) 9) (list (ts-nh-diem (nth 0 l) (nth 1 l) (nth 2 l)) (ts-nh-diem (nth 3 l) (nth 4 l) (nth 5 l)) (ts-nh-diem (nth 6 l) (nth 7 l) (nth 8 l))) nil)))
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
(defun ts-tv-lay (v cha)         ; mo file hoac dung lai ban da co; tra ve cai moi nam trong cha, nil neu hong
  (let* ((f (concatenate 'string "@DIR@/tv/" (or (second v) ""))) (co (ts-tv-tim (fourth v) (fifth v)))
         (o (if co (ts-tv-chep co cha *ts-tv-ten*) (if (probe-file f) (let ((l (ts-tv-doc-file f))) (if l (ts-tv-gom l cha *ts-tv-ten*) nil)) nil))))
    (when (and o (null co))
      ;; chi tiet nay von dang nam trong may (vua cat tu day ra) thi Creo dung chung noi dung: khong doi loai, so ban ve cua no
      (unless (ts-tv-dang-dung-p o)
        (ts-tkc-ghi o "TKC_TV" :FILE (fourth v) :NGAY (fifth v))
        (unless (equal (ts-tkc-doc o "TKC_SO" :SO) "") (ts-tkc-ghi o "TKC_SO" :SO "" :GOC ""))
        (setq *ts-cay-im* t) (ts-kb-ghi o :LOAI "MN") (setq *ts-cay-im* nil *ts-kb-luc* nil))
      (unless (equal (sixth v) "CO") (ts-tv-chup o "@DIR@/tv/lap.png")))
    o))
(defun ts-tv-nap ()              ; viec.txt: LAP ten-file ten khoa ngay
  (let* ((v (first (ts-lu-dong "@DIR@/tv/viec.txt"))) (cp (ts-tv-nho-cp)) (cha (ts-tv-cum)) (hc (ts-tv-hop (if (equal (sd-inq-obj-pathname cha) "/") (ts-lu-tren) (list cha)))) (o nil))
    (setq *ts-tv-viec* v *ts-tv-ten* (or (third v) "") *ts-tv-m* nil *ts-tv-c* nil *ts-tv-giu* nil *ts-tv-luu* nil *ts-tv-kq* nil *ts-tv-loi* "" *ts-nh-loi* "")
    (cond ((not (and (equal (first v) "LAP") (>= (length v) 5))) (ts-bao (ts-vn "Hãy chọn chi tiết trong Thư viện 3D trước.")))
          (t (setq o (ts-tv-lay v cha))
             (ts-tv-tra-cp cp)
             (cond ((null o) (ts-bao (format nil "~A ~A. ~A" (ts-vn "Creo không mở được") *ts-tv-ten* *ts-nh-loi*)))
                   (t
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
  (when (and *ts-tv-giu* *ts-tv-kq* *ts-tv-m* (sd-inq-obj-pathname *ts-tv-giu*)) (ts-tkc-ghi *ts-tv-giu* "TKC_LAP" :M (ts-tv-mat-chu *ts-tv-m*) :V "1"))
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
                      (when m (ts-tv-ghi-mat "@DIR@/tv/cat.txt" (ts-tv-rieng o m)) (ts-tkc-ghi o "TKC_LAP" :M (ts-tv-mat-chu (ts-tv-rieng o m)) :V "1"))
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

;; ---- thay thiet bi: bam cai cu, chon cai moi trong thu vien. Cai moi vao dung cho, giu loai va ghi chu, doi ten trong co cau Chay may, so lo bat
(defvar *ts-tt-cu* nil)          ; cac ban se bi thay, cai dau la cai da bam
(defvar *ts-tt-f* nil)           ; mat lap cua cai cu: 3 diem theo toa do rieng cua no
(defvar *ts-tt-an* nil)          ; da giau cai cu
(defvar *ts-tt-lo* nil)          ; ket qua so lo: (so-cu so-moi so-khop so-khop-cho cau)
(defun ts-tt-tren-p (c) (or (null c) (null (sd-inq-obj-pathname c)) (equal (sd-inq-obj-pathname c) "/")))
(defvar *ts-tt-bo* nil)          ; cai moi vua dat trong cum cu: khong ke khi doc cum cu
(defun ts-tt-con (o) (remove-if-not #'(lambda (k) (and (or (sd-inq-part-p k) (sd-inq-assembly-p k)) (not (and *ts-tt-bo* (ts-lu-bang k *ts-tt-bo*))))) (sd-inq-obj-children o)))
(defun ts-tt-nhap-p (o)          ; chi tiet tu file STEP cua hang: ten con duoi .prt, .stp
  (let ((n (sd-inq-obj-basename o))) (and (not (equal (ts-bom-bo-duoi n) n)) (or (sd-inq-assembly-p o) (equal (ts-tkc-doc o "TKC_SO" :SO) "")))))
(defun ts-tt-ca (o)              ; len toi cum con toan chi tiet cua hang, khong len toi cum may ngoai cung
  (let ((kq o)) (when (every #'ts-tt-nhap-p (ts-bl-duyet o))
    (loop (let ((c (sd-inq-parent-obj kq))) (if (or (ts-tt-tren-p c) (ts-tt-tren-p (sd-inq-parent-obj c)) (not (or (ts-tt-nhap-p c) (let ((l (ts-tt-con c))) (and (rest l) (every #'sd-inq-part-p l) (every #'ts-tt-nhap-p l)))))) (return) (setq kq c)))))
    kq))
(defun ts-tt-cap (o cap)         ; TU: ca thiet bi lay tu thu vien hoac khai la hang mua; khong co thi chinh cai bam
  (cond ((ts-tt-tren-p o) nil)
        ((equal cap "TU") (let ((c o) (kq nil) (tv nil)) (loop (when (ts-tt-tren-p c) (return (or tv (ts-tt-ca (or kq o))))) (cond ((not (equal (ts-tkc-doc c "TKC_TV" :FILE) "")) (setq tv c)) ((ts-kb-mua-p c) (setq kq c))) (setq c (sd-inq-parent-obj c)))))
        (t (dotimes (i (ts-nh-so cap) o) (let ((c (sd-inq-parent-obj o))) (if (ts-tt-tren-p c) (return o) (setq o c)))))))
(defun ts-tt-khoa (o) (let ((c (sd-inq-parent-obj o))) (list (if (ts-tt-tren-p c) "/" (sd-inq-obj-contents-sysid c)) (sd-inq-obj-basename o))))
(defun ts-tt-giong (o)           ; moi ban giong o trong phien. Cum cha dung chung thi chi lay mot, sua mot la sua het
  (let ((id (sd-inq-obj-contents-sysid o)) (f (ts-tkc-doc o "TKC_TV" :FILE)) (l (list o)) (da (list (ts-tt-khoa o))))
    (labels ((di (k) (dolist (c (ts-tt-con k))
                       (if (or (equal (sd-inq-obj-contents-sysid c) id) (and (not (equal f "")) (equal (ts-tkc-doc c "TKC_TV" :FILE) f)))
                           (let ((h (ts-tt-khoa c))) (unless (member h da :test #'equal) (push h da) (push c l)))
                         (when (sd-inq-assembly-p c) (di c))))))
      (di (ts-tv-goc)))
    (nreverse l)))
(defun ts-tt-so-ban (o)          ; so ban nhin thay trong may
  (let ((id (sd-inq-obj-contents-sysid o)) (n 0)) (labels ((di (k) (dolist (c (ts-tt-con k)) (if (equal (sd-inq-obj-contents-sysid c) id) (setq n (+ n 1)) (when (sd-inq-assembly-p c) (di c)))))) (di (ts-tv-goc))) n))
(defun ts-tt-chon (o cap het)    ; nho cai cu, mo thu vien de chon cai moi
  (let ((c (ts-tt-cap o cap)))
    (if (null c) (ts-bao (ts-vn "Hãy bấm thiết bị cần thay."))
      (progn
        (when (and *ts-cm-nha* *ts-cm-may*) (ts-cm-ve-nha))
        (setq *ts-tt-cu* (if het (ts-tt-giong c) (list c)))
        (ts-cm-viet "@DIR@/tt_cu.txt" (list (ts-bom-goc-ten (sd-inq-obj-basename c))))
        (ts-goi "SD-PUT-BUFFER" "(ts-tools::ts-tv-mo \"TVTHAY\")")))))
(sd-defdialog 'ts_tt_chon
  :dialog-title (ts-vn "TKC Thay thiết bị")
  :toolbox-button nil
  :variables
  `((Y_O :value-type :part-assembly :modifies nil :title ,(ts-vn "Thiết bị cũ") :prompt-text ,(ts-vn "Bấm thiết bị cần thay, trên 3D hoặc trên cây")
         :after-input (let ((c (ts-tt-cap y_o y_cap))) (setq y_ten (if c (sd-inq-obj-basename c) "") y_so (if c (format nil "~D" (ts-tt-so-ban c)) ""))))
    (Y_CAP :range (("TU" :label ,(ts-vn "Cả thiết bị")) ("0" :label ,(ts-vn "Đúng cái bấm")) ("1" :label ,(ts-vn "Cụm chứa nó")) ("2" :label ,(ts-vn "Cụm lớn hơn")) ("3" :label ,(ts-vn "Lớn hơn nữa"))) :initial-value "TU" :title ,(ts-vn "Lấy")
         :after-input (let ((c (ts-tt-cap y_o y_cap))) (setq y_ten (if c (sd-inq-obj-basename c) "") y_so (if c (format nil "~D" (ts-tt-so-ban c)) ""))))
    (Y_TEN :value-type :display-only :initial-value "" :title ,(ts-vn "Sẽ thay"))
    (Y_SO :value-type :display-only :initial-value "" :title ,(ts-vn "Trong máy có"))
    ("-")
    (Y_HET :range ((:het :label ,(ts-vn "Mọi cái giống nó")) (:mot :label ,(ts-vn "Chỉ cái này"))) :initial-value :het :title ,(ts-vn "Thay")))
  :prompt-variable 'y_o
  :ok-action '(ts-tt-chon y_o y_cap (eq y_het :het)))

;; ---- dua cai moi vao cho cai cu
(defun ts-tt-chung (o m) (mapcar #'(lambda (x) (sd-vec-xform x :source-space o :dest-space :global)) m))
(defun ts-tt-3 (o) (ts-tt-chung o (list (ts-nh-diem 0 0 0) (ts-nh-diem 0 0 100) (ts-nh-diem 100 0 0))))
(defun ts-tt-toi (o a b)         ; dua 3 diem a tren o toi 3 diem b
  (if (every #'(lambda (x y) (< (sd-vec-length (sd-vec-subtract x y)) 1.0d-5)) a b) t
    (progn (setq *ts-tv-o* o *ts-tv-1* (first a) *ts-tv-2* (first b) *ts-tv-3* (second a) *ts-tv-4* (second b) *ts-tv-5* (third a) *ts-tv-6* (third b))
           (ts-nh-do '(position_pa *ts-tv-o* :match_three_pts *ts-tv-1* *ts-tv-2* *ts-tv-3* *ts-tv-4* *ts-tv-5* *ts-tv-6*)))))
(defun ts-tt-giau (co)           ; giau hoac hien lai cai cu de nhin ro cai moi
  (let ((vp (ts-goi "SD-INQ-CURRENT-VP")) (e *ts-nh-loi*))
    (when (and vp (not (eq co *ts-tt-an*)))
      (setq *ts-tv-w* vp)
      (dolist (o *ts-tt-cu*) (setq *ts-tv-o* o) (if (eq co t) (ts-nh-do '(remove_from_vp_drawlist *ts-tv-w* *ts-tv-o*)) (ts-nh-do '(add_to_vp_drawlist *ts-tv-w* *ts-tv-o*))))
      (setq *ts-tt-an* co *ts-nh-loi* e))))
(defun ts-tt-co-mat (p g n)      ; chi tiet p co mat phang quay ra huong n nam dung mat lap: can xi lanh, truc thi khong
  (setq *ts-dl-p* p)
  (some #'(lambda (f) (let ((c (ts-dl-geo f))) (and c (sd-plane-p c) (> (ts-dl-d (ts-nh-huong (sd-plane-normal c)) n) 0.9999) (< (abs (ts-dl-d (sd-vec-subtract (sd-plane-origin c) g) n)) 0.05))))
        (ts-nh-chon '(get_selection :focus_type *sd-plane-seltype* :select :in_part *ts-dl-p*))))
(defun ts-tt-lo-mat (o g n u)    ; lo, go tron cham mat lap: ((x y d)...)
  (let ((l nil) (w (sd-vec-cross-product n u)))
    (dolist (p (remove-if-not #'(lambda (q) (ts-tt-co-mat q g n)) (ts-bl-duyet o)))
      (setq *ts-dl-p* p)
      (dolist (f (ts-nh-chon '(get_selection :focus_type *sd-cylinder-seltype* :select :in_part *ts-dl-p*)))
        (let ((c (ts-dl-geo f)) (b (sd-inq-face-geo f :dest-space :global)))
          (when (and c b (sd-cylinder-p c) (<= (sd-cylinder-radius c) 30) (> (abs (ts-dl-d (sd-cylinder-axis-dir c) n)) 0.9999))
            (let ((h (ts-tv-khoang b g n)) (v (sd-vec-subtract (sd-cylinder-center c) g)))
              (when (or (< (abs (first h)) 0.05) (< (abs (second h)) 0.05)) ; bat dau tu mat lap. Can xi lanh xuyen qua mat thi khong tinh
                (pushnew (list (ts-dl-d v u) (ts-dl-d v w) (* 2 (sd-cylinder-radius c))) l :test #'(lambda (a b) (every #'(lambda (i j) (< (abs (- i j)) 0.05)) a b)))))))))
    l))
(defun ts-tt-cac-d (l) (let ((d nil)) (dolist (x l) (pushnew (ts-td-so2 (third x)) d :test #'equal)) (let ((kq "")) (dolist (x (sort d #'string<) kq) (setq kq (concatenate 'string kq (if (equal kq "") "" ", ") (ts-vn "Ø") x))))))
(defun ts-tt-so-lo (moi)         ; so lo tren mat lap cu va moi, cai moi da nam dung cho
  (let* ((cu (first *ts-tt-cu*)) (m (ts-tt-chung cu *ts-tt-f*)) (g (first m)) (n (ts-nh-huong (sd-vec-subtract (second m) g))) (u (ts-nh-huong (sd-vec-subtract (third m) g)))
         (a (ts-tt-lo-mat cu g n u)) (b (ts-tt-lo-mat moi g n u)) (k 0) (c 0))
    (dolist (x a) (let ((cho (remove-if-not #'(lambda (y) (and (< (abs (- (first x) (first y))) 0.1) (< (abs (- (second x) (second y))) 0.1))) b)))
                    (when cho (setq c (+ c 1)) (when (find-if #'(lambda (y) (< (abs (- (third x) (third y))) 0.05)) cho) (setq k (+ k 1))))))
    (setq *ts-tt-lo*
          (list (length a) (length b) k c
                (cond ((null a) (ts-vn "Mặt lắp cũ không có lỗ để so."))
                      ((and (= k (length a)) (= (length a) (length b))) (format nil "~A (~D)." (ts-vn "Lỗ bắt khớp hết") k))
                      ((= k (length a)) (format nil "~A (~D), ~A ~D ~A" (ts-vn "Lỗ cũ khớp hết") k (ts-vn "thiết bị mới có thêm") (- (length b) k) (ts-vn "lỗ.")))
                      ((= c (length a)) (format nil "~A ~A, ~A ~A." (ts-vn "Vị trí lỗ khớp nhưng đường kính khác: cũ") (ts-tt-cac-d a) (ts-vn "mới") (ts-tt-cac-d b)))
                      (t (format nil "~A ~D ~A ~A, ~A ~D ~A ~A, ~A ~D. ~A" (ts-vn "LỖ BẮT KHÁC: cũ") (length a) (ts-vn "lỗ") (ts-tt-cac-d a) (ts-vn "mới") (length b) (ts-vn "lỗ") (ts-tt-cac-d b) (ts-vn "trùng chỗ") c (ts-vn "Phải sửa lỗ trên tấm lắp."))))))))
(defun ts-tt-lo-ngan () (if *ts-tt-lo* (cond ((= 0 (first *ts-tt-lo*)) (ts-vn "Không có")) ((= (third *ts-tt-lo*) (first *ts-tt-lo*)) (format nil "~A ~D/~D" (ts-vn "Khớp") (third *ts-tt-lo*) (first *ts-tt-lo*))) ((= (fourth *ts-tt-lo*) (first *ts-tt-lo*)) (ts-vn "Khác Ø")) (t (format nil "~A ~D/~D" (ts-vn "KHÁC") (fourth *ts-tt-lo*) (first *ts-tt-lo*)))) ""))
(defun ts-tt-dat (kieu goc lat)  ; tra ve cau bao ngan
  (setq *ts-tt-lo* nil)
  (let ((o *ts-tv-giu*) (cu (first *ts-tt-cu*)) (ok nil))
    (cond ((or (null o) (null cu)) "")
          ((equal kieu "GOC") (setq *ts-nh-loi* "" ok (ts-tt-toi o (ts-tt-3 o) (ts-tt-3 cu))))
          ((null *ts-tt-f*) (setq ok :thieu))
          ((null *ts-tv-m*) (setq ok :thieu))
          (t (let* ((f (ts-tt-chung cu *ts-tt-f*)) (d (first f)) (n (ts-nh-huong (sd-vec-subtract (second f) d))) (u (ts-nh-huong (sd-vec-subtract (third f) d))) (w (sd-vec-cross-product n u))
                    (h (cond ((equal goc "90") w) ((equal goc "180") (sd-vec-scale u -1)) ((equal goc "270") (sd-vec-scale w -1)) (t u))))
               (setq *ts-nh-loi* "" ok (ts-tt-toi o (ts-tt-chung o *ts-tv-m*) (list d (sd-vec-add d (sd-vec-scale (if lat (sd-vec-scale n -1) n) 20)) (sd-vec-add d (sd-vec-scale h 20))))))))
    (setq *ts-tv-kq* (eq ok t))
    (when (eq ok t) (unless (eq *ts-tt-an* :hien) (ts-tt-giau t)) (when *ts-tt-f* (ts-tt-so-lo o)))
    (cond ((eq ok t) (ts-vn "Đúng chỗ")) ((equal ok "") "") ((eq ok :thieu) (if *ts-tt-f* (ts-vn "Bấm mặt mới") (ts-vn "Bấm mặt cũ"))) (ok "") (t (format nil "~A ~A" (ts-vn "Không đặt được.") *ts-nh-loi*)))))
(defun ts-tt-mep (cu o)          ; mep phai (x) cua ca may chua cu, khong ke cai moi o
  (let ((x (gpnt3d_x (second (ts-tv-hop (list cu))))))
    (labels ((di (k) (unless (ts-lu-bang k o) (if (ts-tv-trong-p o k) (dolist (c (ts-tt-con k)) (di c)) (let ((h (ts-tv-hop (list k)))) (when h (setq x (max x (gpnt3d_x (second h))))))))))
      (di (ts-cm-goc cu)))
    x))
(defun ts-tt-nap ()              ; viec.txt giong luc lap
  (let* ((v (first (ts-lu-dong "@DIR@/tv/viec.txt"))) (l (remove-if-not #'sd-inq-obj-pathname *ts-tt-cu*)) (cu (first l)) (cp (ts-tv-nho-cp)) (o nil))
    (setq *ts-tt-cu* l *ts-tt-an* nil *ts-tt-lo* nil *ts-tv-viec* v *ts-tv-ten* (or (third v) "") *ts-tv-m* nil *ts-tv-c* nil *ts-tv-giu* nil *ts-tv-luu* nil *ts-tv-kq* nil *ts-tv-loi* "" *ts-nh-loi* "")
    (cond ((null cu) (ts-bao (ts-vn "Hãy bấm Thay thiết bị rồi chọn lại cái cần thay.")))
          ((not (and (equal (first v) "LAP") (>= (length v) 5))) (ts-bao (ts-vn "Hãy chọn chi tiết trong Thư viện 3D trước.")))
          ((and (not (equal (ts-tkc-doc cu "TKC_TV" :FILE) "")) (equal (ts-tkc-doc cu "TKC_TV" :FILE) (fourth v)) (equal (ts-tkc-doc cu "TKC_TV" :NGAY) (fifth v))) (ts-bao (ts-vn "Cái vừa chọn chính là cái đang lắp trong máy.")))
          (t (setq o (ts-tv-lay v (let ((c (sd-inq-parent-obj cu))) (if (ts-tt-tren-p c) (ts-tv-goc) c))))
             (ts-tv-tra-cp cp)
             (if (null o) (ts-bao (format nil "~A ~A. ~A" (ts-vn "Creo không mở được") *ts-tv-ten* *ts-nh-loi*))
               (progn
                 (ts-tv-hien o)
                 (setq *ts-tv-giu* o *ts-tv-m* (ts-tv-doc-mat-nho "@DIR@/tv/lap.txt") *ts-tt-f* (ts-tv-chu-mat (ts-tkc-doc cu "TKC_LAP" :M)))
                 (unless (and *ts-tv-m* *ts-tt-f*) ; con phai bam mat: de cai moi ben canh cai cu
                   (let ((h (ts-tv-hop (list o))) (k (ts-tv-hop (list cu))) (c (ts-tt-mep cu o))) ; canh phai ca may, khong lan vao chi tiet khac
                     (when (and h k) (ts-tv-doi o (first h) (ts-nh-diem (+ c 30) (gpnt3d_y (first k)) (gpnt3d_z (first k))))))
                   (setq *ts-tv-v* (ts-goi "SD-INQ-CURRENT-VP")) (ts-nh-do '(fit_vp *ts-tv-v*)))
                 (ts-goi "SD-PUT-BUFFER" (cond ((null *ts-tt-f*) "ts_tt_lap :z_cu") ((null *ts-tv-m*) "ts_tt_lap :z_moi") (t "ts_tt_lap")))))))))
(defun ts-tt-chi (f kieu cu)     ; bam mat lap tren cai cu hoac cai moi
  (let* ((o (if cu (first *ts-tt-cu*) *ts-tv-giu*)) (m (if (ts-tv-trong-p (sd-inq-parent-obj f) o) (ts-tv-doc-mat f kieu) :ngoai)))
    (cond ((eq m :ngoai) (setq *ts-tv-loi* (if cu (ts-vn "Bấm lên cái cũ") (ts-vn "Bấm lên cái mới"))))
          ((null m) (setq *ts-tv-loi* (ts-vn "Bấm mặt phẳng")))
          (cu (setq *ts-tv-loi* "" *ts-tt-f* (ts-tv-rieng o m)))
          (t (setq *ts-tv-loi* "" *ts-tv-m* (ts-tv-rieng o m) *ts-tv-luu* t)))))
(defun ts-tt-cau (kieu goc lat) (let ((e *ts-tv-loi*)) (if (equal e "") (ts-tt-dat kieu goc lat) e)))

;; ---- doi duong dan trong co cau Chay may. doi: ((khoa-cu cai-cu cai-moi)...)
(defun ts-tt-tu-ten (s)          ; cac chu trong ten, bo so va duoi file: "CDQ2B40-ROD.PRT" -> ("CDQ" "ROD")
  (let ((l nil) (w "")) (dotimes (i (+ 1 (length s))) (let ((c (if (< i (length s)) (char-upcase (char s i)) #\.))) (if (alpha-char-p c) (setq w (concatenate 'string w (string c))) (progn (when (and (> (length w) 1) (not (member w '("PRT" "STP" "STEP" "ASM" "SLDPRT" "SLDASM") :test #'equal))) (pushnew w l :test #'equal)) (setq w ""))))) l))
(defun ts-tt-rieng-ten (o l)     ; chu rieng cua o so voi cac anh em l
  (let ((t1 (ts-tt-tu-ten (sd-inq-obj-basename o))) (kh (remove-if #'(lambda (x) (ts-lu-bang x o)) l)))
    (if kh (remove-if #'(lambda (w) (every #'(lambda (x) (member w (ts-tt-tu-ten (sd-inq-obj-basename x)) :test #'equal)) kh)) t1) t1)))
(defun ts-tt-cung (x ca cb)      ; con cua cai moi ung voi x: cung ten, chung mot chu rieng (ROD, BODY...), hoac cung thu tu khi so con bang nhau
  (or (find (sd-inq-obj-basename x) cb :key #'sd-inq-obj-basename :test #'equal)
      (let* ((w (ts-tt-rieng-ten x ca)) (g (if w (remove-if-not #'(lambda (c) (intersection w (ts-tt-rieng-ten c cb) :test #'equal)) cb) nil))) (if (and g (null (rest g))) (first g) nil))
      (if (= (length ca) (length cb)) (nth (position x ca :test #'equalp) cb) nil)))
(defun ts-tt-vo (o)              ; file STEP hay boc them mot hai cum rong: (cac ten di qua, cum co nhieu con)
  (let ((d nil)) (loop (let ((c (if (sd-inq-part-p o) nil (ts-tt-con o)))) (if (and c (null (rest c)) (sd-inq-assembly-p (first c))) (setq o (first c) d (cons (sd-inq-obj-basename o) d)) (return (list (reverse d) o)))))))
(defun ts-tt-con-moi (a b l)     ; l: ten cac cap ben trong cai cu a. Tra ve cac ten tuong ung trong cai moi b, :mat neu khong tim ra
  (let* ((va (ts-tt-vo a)) (vb (ts-tt-vo b)))
    (loop (when (or (null l) (null (first va)) (not (equal (first l) (first (first va))))) (return)) (pop l) (setq va (list (rest (first va)) (second va))))
    (cond ((null l) nil)
          ((sd-inq-part-p (second vb)) :mat)
          (t (let* ((a (second va)) (b (second vb)) (ca (ts-tt-con a)) (x (find (first l) ca :key #'sd-inq-obj-basename :test #'equal)) (y (if x (ts-tt-cung x ca (ts-tt-con b)) nil)) (r (if y (ts-tt-con-moi x y (rest l)) :mat)))
               (if (eq r :mat) :mat (append (first vb) (list (sd-inq-obj-basename y)) r)))))))
(defun ts-tt-dd (m dd doi)       ; duong dan moi; nguyen nhu cu neu khong dinh toi; :mat neu mat dau. doi: ((khoa-cu cu moi ten-cum-giu-lai chi-tiet-tu-lam)...)
  (let ((c m) (l (ts-cm-cat dd #\/)) (ra nil))
    (if (equal dd ".") dd
      (loop
        (when (or (null l) (null c)) (return (format nil "~{~A~^/~}" (append (reverse ra) l))))
        (let ((d (find (list (sd-inq-obj-contents-sysid c) (first l)) doi :key #'first :test #'equal)))
          (when d
            (let* ((trong (format nil "~{~A~^/~}" (rest l))) (giu (fourth d)) (tu (and giu (or (null (rest l)) (find-if #'(lambda (x) (ts-cm-duoi-p trong x)) (fifth d))))) (r (if tu (rest l) (let ((*ts-tt-bo* (if giu (third d) nil))) (ts-tt-con-moi (second d) (third d) (rest l))))))
              (return (if (eq r :mat) :mat (format nil "~{~A~^/~}" (append (reverse ra) (if giu (list giu) nil) (if tu nil (list (sd-inq-obj-basename (third d)))) r))))))
          (setq c (find (first l) (ts-tt-con c) :key #'sd-inq-obj-basename :test #'equal))
          (push (pop l) ra))))))
(defun ts-tt-may (doi)           ; sua moi may dang mo. Tra ve (co-cau-da-chuyen . co-cau-mat-dau)
  (let ((duoc nil) (mat nil) (tab (code-char 9)) (mo nil))
    (setq mo (and *ts-cm-may* *ts-cm-ma* (sd-inq-obj-pathname *ts-cm-may*) (equal (first (ts-cm-dong "@DIR@/cm_phien.txt")) *ts-cm-ma*)))
    (when mo (ts-cm-luu))
    (dolist (m (remove-if-not #'sd-inq-assembly-p (ts-lu-tren)))
      (let ((l (ts-cm-tach (ts-tkc-doc m "TKC_CM" :CC))) (khac nil) (ra nil))
        (dolist (s l)
          (let ((x (ts-cm-tu s)))
            (when (>= (length x) 16)
              (let* ((cu (remove "" (ts-cm-cat (nth 15 x) #\|) :test #'equal)) (moi (mapcar #'(lambda (d) (ts-tt-dd m d doi)) cu)))
                (when (member :mat moi) (pushnew (second x) mat :test #'equal) (setq moi (or (remove :mat moi) cu)))
                (cond ((equal cu moi) nil)
                      (t (unless (member (second x) mat :test #'equal) (pushnew (second x) duoc :test #'equal)) (setq khac t x (copy-list x)) (setf (nth 15 x) (format nil "~{~A~^|~}" moi))))))
            (push (format nil (concatenate 'string "~{~A~^" (string tab) "~}") x) ra)))
        (when khac
          (setq ra (nreverse ra))
          (ts-tkc-ghi m "TKC_CM" :CC (ts-cm-gop ra) :TT (ts-tkc-doc m "TKC_CM" :TT))
          (when (and mo (ts-lu-bang m *ts-cm-may*)) (ts-cm-viet "@DIR@/cm_cc.txt" ra) (ts-cm-bao-moi)))))
    (cons (nreverse duoc) (nreverse mat))))

;; chi tiet tu lam nam lan trong cum cua hang (dau noi, ke...): giu nguyen cum do de khong doi so ban ve, chi thay phan cua hang ben trong
(defun ts-tt-tu-lam-p (c) (or (not (equal (ts-tkc-doc c "TKC_SO" :SO) "")) (member (ts-bom-kb c :LOAI) '("GC" "KC") :test #'equal) (and (sd-inq-assembly-p c) (member (ts-cum-loai c) '("H" "G") :test #'equal))))
(defun ts-tt-tu-lam (o)
  (let ((l nil))
    (labels ((di (k) (dolist (c (ts-tt-con k)) (if (ts-tt-tu-lam-p c) (push c l) (when (sd-inq-assembly-p c) (di c))))))
      (when (sd-inq-assembly-p o) (di o)))
    (nreverse l)))
(defun ts-tt-rel (o k) (subseq (sd-inq-obj-pathname k) (+ 1 (length (sd-inq-obj-pathname o)))))
(defun ts-tt-chep-toi (o cha ten b) ; ban chung cua o trong cha, ba diem goc nam tai b
  (let ((a (ts-tt-3 o)))
    (setq *ts-tv-o* o *ts-tv-a* cha *ts-tv-n* (ts-nh-ten-moi cha ten) *ts-tv-1* (first a) *ts-tv-2* (first b) *ts-tv-3* (second a) *ts-tv-4* (second b) *ts-tv-5* (third a) *ts-tv-6* (third b))
    (let ((k (if (ts-nh-do '(create_multiple_pa :share :owner *ts-tv-a* :name *ts-tv-n* :source *ts-tv-o* :keep_attr :on :match_three_pts *ts-tv-1* *ts-tv-2* *ts-tv-3* *ts-tv-4* *ts-tv-5* *ts-tv-6*)) (ts-tv-noi cha *ts-tv-n*) nil)))
      (when k (ts-tv-hien k)) k)))
(defun ts-tt-xoa-hang (c k)      ; xoa phan cua hang trong cum c, giu k va chi tiet tu lam
  (dolist (x (ts-tt-con c))
    (cond ((or (ts-lu-bang x k) (ts-tt-tu-lam-p x)) nil)
          ((ts-tt-tu-lam x) (ts-tt-xoa-hang x k))
          (t (ts-tv-xoa x)))))
(defun ts-tt-doi-ten (c ten)
  (let* ((h (sd-inq-parent-obj c)) (m (ts-nh-ten-moi (if (ts-tt-tren-p h) nil h) ten)))
    (setq *ts-tv-o* c *ts-tv-n* m)
    (let ((e *ts-nh-loi*)) (ts-nh-do '(change_name_pa :part_asmb *ts-tv-o* :name *ts-tv-n*)) (setq *ts-nh-loi* e)) (sd-inq-obj-basename c)))
(defun ts-tt-xong ()
  (let ((o *ts-tv-giu*) (l *ts-tt-cu*) (cu (first *ts-tt-cu*)))
    (cond
      ((or (null o) (null cu)) nil)
      ((not *ts-tv-kq*) (ts-bao (ts-vn "Cái mới chưa vào chỗ. Hãy bấm đủ mặt lắp, hoặc chọn Đặt theo: Trùng gốc file.")) (ts-goi "SD-PUT-BUFFER" (if *ts-tt-f* "ts_tt_lap :z_moi" "ts_tt_lap :z_cu")))
      (t
       (let* ((p (mapcar #'(lambda (x) (sd-vec-xform x :source-space :global :dest-space cu)) (ts-tt-3 o))) (ten (sd-inq-obj-basename cu)) (hong 0) (doi nil) (r nil) (n 0) (rieng (mapcar #'(lambda (x) (ts-bom-goc-ten (sd-inq-obj-basename x))) (ts-tt-tu-lam cu))) (loai (ts-bom-kb cu :LOAI)) (bo (ts-bom-kb cu :BO)) (ghi (ts-bom-kb cu :NOTE)))
         (ts-tt-giau nil)
         (setq *ts-nh-loi* "")
         ;; loai, ghi chu theo cai cu; ten va ma la cua cai moi. Cai moi con dung cho khac trong may thi khong dong toi
         (unless (ts-tv-dang-dung-p o)
           (when (member loai '("MN" "SP") :test #'equal) (ts-tkc-ghi o "TKC_BOM" :LOAI loai :BO bo))
           (when (not (equal ghi "")) (ts-tkc-ghi o "TKC_BOMG" :NOTE ghi :TEN (ts-bom-kb o :TEN))))
         (when *ts-tv-m* (ts-tkc-ghi o "TKC_LAP" :M (ts-tv-mat-chu *ts-tv-m*) :V "1"))
         (if rieng
             (let ((da nil)) ; thay phan cua hang ngay trong cum cu
               (dolist (c l)
                 (let* ((id (sd-inq-obj-contents-sysid c)) (x (assoc id da :test #'equal)) (kh (ts-tt-khoa c)) (tu (mapcar #'(lambda (y) (ts-tt-rel c y)) (ts-tt-tu-lam c))) (k (if x (ts-tv-noi c (second x)) (ts-tt-chep-toi o c *ts-tv-ten* (ts-tt-chung c p)))))
                   (if k (progn (unless x (push (list id (sd-inq-obj-basename k)) da)) (push (list kh c k nil tu) doi)) (setq hong (+ hong 1)))))
               (setq doi (mapcar #'(lambda (d) (list (first d) (second d) (third d) (ts-tt-doi-ten (second d) *ts-tv-ten*) (fifth d))) (reverse doi)))
               (setq n (length doi) r (ts-tt-may doi))
               (dolist (d doi) (when (find (sd-inq-obj-contents-sysid (second d)) da :key #'first :test #'equal) (setq da (remove (sd-inq-obj-contents-sysid (second d)) da :key #'first :test #'equal)) (ts-tt-xoa-hang (second d) (third d)) (unless (equal (ts-tkc-doc (second d) "TKC_TV" :FILE) "") (ts-tkc-ghi (second d) "TKC_TV" :FILE "" :NGAY ""))))
               (when (> n 0) (ts-tv-xoa o)))
           (progn
             (push (list (ts-tt-khoa cu) cu o) doi)
             (dolist (c (rest l))
               (let* ((cc (sd-inq-parent-obj c)) (k (ts-tt-chep-toi o (if (ts-tt-tren-p cc) (ts-tv-goc) cc) *ts-tv-ten* (ts-tt-chung c p))))
                 (if k (push (list (ts-tt-khoa c) c k) doi) (setq hong (+ hong 1)))))
             (setq n (length doi) r (ts-tt-may doi))
             (dolist (d doi) (unless (ts-tv-xoa (second d)) (setq hong (+ hong 1))))))
         (when (and *ts-tv-luu* *ts-tv-m*) (ts-tv-ghi-mat "@DIR@/tv/lap_moi.txt" *ts-tv-m*))
         (setq *ts-tv-giu* nil *ts-tt-cu* nil *ts-tt-an* nil *ts-tv-m* nil)
         (ts-cay-moi)
         (ts-bao (format nil "~A ~D ~A ~A ~A ~A.~%~A~A~A~A~A~%~A" (ts-vn "Đã thay") n (ts-vn "chỗ:") ten (ts-vn "bằng") *ts-tv-ten*
                         (if *ts-tt-lo* (fifth *ts-tt-lo*) "")
                         (if (first r) (format nil "~%~A ~{~A~^, ~}. ~A" (ts-vn "Chạy máy: đã chuyển cơ cấu") (car r) (ts-vn "Hành trình giữ như cũ, khác thì sửa trong cửa sổ Chạy máy.")) "")
                         (if (cdr r) (format nil "~%~A ~{~A~^, ~}. ~A" (ts-vn "Chạy máy: thiết bị mới không rõ phần nào chuyển động, cơ cấu") (cdr r) (ts-vn "Hãy bấm Khai lại và chỉ cụm chạy.")) "")
                         (if (> hong 0) (format nil "~%~D ~A ~A" hong (ts-vn "chỗ chưa thay được, cái cũ vẫn còn.") *ts-nh-loi*) "")
                         (if rieng (format nil "~%~A ~{~A~^, ~}. ~A" (ts-vn "Chi tiết tự làm nằm trong thiết bị cũ được giữ lại:") (remove-duplicates rieng :test #'equal) (ts-vn "Hãy xem lại vị trí của chúng.")) "")
                         (ts-vn "Bản vẽ đã có thì bấm Cập nhật từ 3D bên 2D."))))))))
(defun ts-tt-bo () (ts-tt-giau nil) (setq *ts-tt-cu* nil) (ts-tv-bo))
(sd-defdialog 'ts_tt_nap :dialog-title (ts-vn "TKC Thay thiết bị") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để lấy thiết bị mới"))) :ok-action '(ts-tt-nap))
(sd-defdialog 'ts_tt_lap
  :dialog-title (ts-vn "TKC Thay thiết bị")
  :toolbox-button nil
  :variables
  `((Z_KIEU :range (("MAT" :label ,(ts-vn "Mặt lắp")) ("GOC" :label ,(ts-vn "Trùng gốc file"))) :initial-value "MAT" :title ,(ts-vn "Đặt theo") :after-input (progn (setq *ts-tv-loi* "" z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan))))
    (Z_CU :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Mặt lắp cũ") :prompt-text ,(ts-vn "Bấm mặt lắp trên cái cũ, sát mép lỗ nào thì lấy tâm lỗ đó")
          :after-input (progn (ts-tt-chi z_cu z_tam t) (setq z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan))) :next-variable (if (and *ts-tt-f* (null *ts-tv-m*)) 'z_moi nil))
    (Z_MOI :value-type :face :store-pick-point t :modifies nil :initial-optional t :title ,(ts-vn "Mặt lắp mới") :prompt-text ,(ts-vn "Bấm mặt lắp trên cái mới, sát mép lỗ tương ứng. Phần mềm nhớ cho lần sau")
          :after-input (progn (ts-tt-chi z_moi z_tam nil) (setq z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan))) :next-variable nil)
    (Z_TAM :range (("TU" :label ,(ts-vn "Tâm lỗ gần")) ("GIUA" :label ,(ts-vn "Giữa mặt")) ("DUNG" :label ,(ts-vn "Đúng chỗ bấm"))) :initial-value "TU" :title ,(ts-vn "Lấy tâm")
          :after-input (progn (when z_cu (ts-tt-chi z_cu z_tam t)) (when z_moi (ts-tt-chi z_moi z_tam nil)) (setq z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan))))
    ("-")
    (Z_GOC :range (("0" :label ,(ts-vn "0°")) ("90" :label ,(ts-vn "90°")) ("180" :label ,(ts-vn "180°")) ("270" :label ,(ts-vn "270°"))) :initial-value "0" :title ,(ts-vn "Xoay") :after-input (setq z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan)))
    (Z_LAT :value-type :boolean :initial-value nil :title ,(ts-vn "Lật ngược") :after-input (setq z_kq (ts-tt-cau z_kieu z_goc z_lat) z_lo (ts-tt-lo-ngan)))
    (Z_HIEN :value-type :boolean :initial-value nil :title ,(ts-vn "Hiện cái cũ") :after-input (progn (ts-tt-giau (if z_hien :hien t))))
    ("-")
    (Z_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả"))
    (Z_LO :value-type :display-only :initial-value "" :title ,(ts-vn "Lỗ bắt")))
  :after-initialization '(setq z_kq (ts-tt-cau "MAT" "0" nil) z_lo (ts-tt-lo-ngan))
  :ok-action '(ts-tt-xong)
  :cancel-action '(ts-tt-bo)
  :cleanup-action '(ts-cay-xa))
(push :tt *ts-them*)
