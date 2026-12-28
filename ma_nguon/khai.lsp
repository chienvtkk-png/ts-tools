;; ts_khai.lsp - Buoc 1: khai bao ngay tren cay cau truc cua Creo. Cot tren cay tu nhan biet, sua duoc trong o hoac bang hop thoai Khai bao.
;; Moi thu ghi vao model, ban ve 2D lay tu do.
(in-package :ts-tools)

;; ---- so lieu chung de hien cot: dem lai khi cu
(defvar *ts-kb-mua* nil)         ; phan loai cua phan mem
(defvar *ts-kb-goc* nil)         ; ma, ten cac cum tong
(defvar *ts-kb-tong* nil)        ; (dinh ma-3D) -> so luong trong ca may
(defvar *ts-kb-cha* nil)         ; (cha ma-3D) -> so luong ngay trong cum cha
(defvar *ts-kb-noi* nil)         ; (dinh ma-3D) -> so cum cha khac nhau co dung
(defvar *ts-kb-lam* nil)         ; ma-3D -> t neu co cho nam ngoai cum mua
(defvar *ts-kb-coso* nil)
(defvar *ts-kb-luc* nil)         ; luc dem xong
(defvar *ts-kb-lau* 0)           ; dem mat bao lau
(defvar *ts-kb-san* nil)         ; dang dem
(defun ts-kb-gio () (/ (get-internal-real-time) (* 1.0 internal-time-units-per-second)))
(defmacro ts-kb-voi (&rest l)    ; tinh bang so lieu rieng, khong dung cham BOM dang mo
  `(let ((*ts-bom-2d* nil) (*ts-bom-mua* *ts-kb-mua*) (*ts-bom-goc* *ts-kb-goc*) (*ts-bom-cu* (make-hash-table :test #'equal)) (*ts-bom-coso* *ts-kb-coso*)
         (*ts-bom-day* "-") (*ts-bom-ma* nil) (*ts-bom-ten* nil) (*ts-bom-so* "") (*ts-bom-muc* nil) (*ts-bom-la-tong* t) (*ts-bom-dem* 0))
     ,@l))
(defvar *ts-kb-khoa* nil)        ; ma-3D -> khoa dem: hang mua cong theo ten nhu BOM, con lai theo ma-3D
(defun ts-kb-kh (o)
  (let ((id (sd-inq-obj-contents-sysid o)))
    (or (gethash id *ts-kb-khoa*)
        (setf (gethash id *ts-kb-khoa*)
              (if (if (sd-inq-part-p o) (eq (ts-bom-xep o) :mua) (and (sd-inq-assembly-p o) (ts-bom-cum-mua-p o)))
                  (concatenate 'string "M|" (string-upcase (ts-bom-goc-ten (sd-inq-obj-basename o)))) id)))))
(defun ts-kb-dem1 (o dinh mua)
  (dolist (k (ts-con o))
    (let* ((id (ts-kb-kh k)) (ck (list (sd-inq-obj-contents-sysid o) id)) (dk (list dinh id)))
      ;; cung noi dung cha dem mot lan la du, vi cac ban dung chung giong het nhau
      (unless (gethash ck *ts-kb-cha*) (setf (gethash dk *ts-kb-noi*) (+ 1 (gethash dk *ts-kb-noi* 0))))
      (setf (gethash dk *ts-kb-tong*) (+ 1 (gethash dk *ts-kb-tong* 0)))
      (unless (gethash (list :xong (sd-inq-obj-contents-sysid o)) *ts-kb-cha*) (setf (gethash ck *ts-kb-cha*) (+ 1 (gethash ck *ts-kb-cha* 0))))
      (unless mua (setf (gethash (sd-inq-obj-contents-sysid k) *ts-kb-lam*) t))
      (unless (sd-inq-part-p k) (ts-kb-dem1 k dinh (or mua (and (sd-inq-assembly-p k) (ts-bom-cum-mua-p k)))))))
  (setf (gethash (list :xong (sd-inq-obj-contents-sysid o)) *ts-kb-cha*) t))
(defun ts-kb-dem ()
  (let ((t0 (ts-kb-gio)))
    (setq *ts-kb-san* t *ts-kb-mua* (ts-mua-ngoai) *ts-kb-goc* (make-hash-table :test #'equal) *ts-kb-tong* (make-hash-table :test #'equal)
          *ts-kb-cha* (make-hash-table :test #'equal) *ts-kb-khoa* (make-hash-table :test #'equal) *ts-kb-noi* (make-hash-table :test #'equal) *ts-kb-lam* (make-hash-table :test #'equal)
          *ts-kb-coso* (make-hash-table :test #'equal))
    (ts-kb-voi
      (ts-bom-gom-goc (sd-pathname-to-obj "/"))
      (dolist (d (ts-con (sd-pathname-to-obj "/")))
        (let ((id (sd-inq-obj-contents-sysid d)))
          (setf (gethash (list id id) *ts-kb-tong*) 1 (gethash id *ts-kb-lam*) t)
          (unless (sd-inq-part-p d) (ts-kb-dem1 d id nil)))))
    (setq *ts-kb-luc* (ts-kb-gio) *ts-kb-lau* (- *ts-kb-luc* t0) *ts-kb-san* nil)))
(defun ts-kb-moi ()              ; dem lai neu so lieu cu hon 3 giay (model lon thi thua hon)
  (when (or (null *ts-kb-luc*) (> (- (ts-kb-gio) *ts-kb-luc*) (max 3 (* 20 *ts-kb-lau*)))) (ts-kb-dem)))

;; ---- gia tri cac cot cua mot chi tiet, cum
(defun ts-kb-loai (o)            ; ma loai dang hieu luc, va t neu la tu nhan biet
  (ts-kb-voi
    (let ((kb (ts-bom-kb o :LOAI)))
      (cond ((sd-inq-part-p o)
             (let ((x (ts-bom-xep o)))
               (list (cond ((and (eq x :mua) (ts-bom-sp-p (vector nil nil o :mua))) "SP") ((eq x :mua) "MN") ((eq x :la) "") ((ts-bom-kc-ct o) "KC") (t "GC")) (equal kb ""))))
            ((not (sd-inq-assembly-p o)) (list "" nil))
            ((ts-bom-cum-mua-p o) (list (if (equal kb "SP") "SP" "MN") (equal kb "")))
            ((not (equal (ts-cum-loai o) "")) (list (ts-cum-loai o) nil))
            ;; goi y: ben trong co cum con hoac hang mua thi la lap rap; con lai xet vat lieu co han duoc voi nhau khong
            ((some #'(lambda (k) (or (not (sd-inq-part-p k)) (eq (ts-bom-xep k) :mua))) (ts-con o)) (list "L" t))
            (t (list (ts-cum-goi o *ts-kb-mua*) t))))))
(defun ts-kb-ten-loai (m)
  (second (assoc m (list (list "GC" (ts-vn "Gia công")) (list "KC" (ts-vn "Kết cấu")) (list "MN" (ts-vn "Mua ngoài")) (list "SP" (ts-vn "Sản phẩm"))
                         (list "L" (ts-vn "Cụm lắp ráp")) (list "H" (ts-vn "Cụm hàn")) (list "G" (ts-vn "Cụm hàn + gia công")) (list "" (ts-vn "Chưa rõ"))) :test #'equal)))
(defun ts-kb-o-loai (o)          ; dau ? : tool doan, chua ai xac nhan
  (let ((l (ts-kb-loai o))) (format nil "~A~A" (ts-kb-ten-loai (first l)) (if (and (second l) (member (first l) '("L" "H" "G") :test #'equal)) " ?" ""))))
(defun ts-kb-mua-p (o) (member (first (ts-kb-loai o)) '("MN" "SP") :test #'equal))
(defun ts-kb-goc-p (o) (and (sd-inq-assembly-p o) (sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents) t))
(defun ts-kb-o-ten (o)
  (cond ((ts-kb-goc-p o) (ts-tkc-doc o "TKC_GOC" :TEN)) ((ts-kb-mua-p o) (or (ts-bom-co (ts-bom-kb o :TEN)) (ts-bom-goc-ten (sd-inq-obj-basename o)))) (t (ts-kb-voi (ts-bom-c-ten o)))))
(defun ts-kb-o-so (o) (cond ((ts-kb-goc-p o) (ts-tkc-doc o "TKC_GOC" :MA)) ((ts-kb-mua-p o) "") (t (ts-kb-voi (ts-bom-c-so o)))))
(defun ts-kb-so-luong (o cha dinh) ; (trong-cum-cha ca-may so-cum-cha)
  (let ((id (ts-kb-voi (ts-kb-kh o))))
    (list (if cha (gethash (list cha id) *ts-kb-cha* 0) 1) (gethash (list dinh id) *ts-kb-tong* 0) (gethash (list dinh id) *ts-kb-noi* 1))))
(defun ts-kb-o-sl (o cha dinh)   ; "05" : chi nam o cum nay. "02 / 06" : cum nay 2, ca may 6
  (let ((l (ts-kb-so-luong o cha dinh)))
    (cond ((= (second l) 0) "") ((= (first l) (second l)) (format nil "~2,'0D" (first l))) (t (format nil "~2,'0D / ~2,'0D" (first l) (second l))))))
(defun ts-kb-o-note (o)
  (let ((n (ts-bom-kb o :NOTE)) (b (equal (ts-bom-kb o :BO) "1")))
    (format nil "~A~A~A" (if b (ts-vn "Không đưa vào BOM") "") (if (and b (not (equal n ""))) ", " "") n)))

;; ---- noi voi cay cua Creo
(defun ts-kb-duong (node) (ts-goi "BROWSERNODE-OBJPATH" node))
(defun ts-kb-cat (d)             ; "/a/b/c" -> "/a/b", nil neu o ngoai cung
  (let ((p (if (stringp d) (position #\/ d :from-end t) nil))) (if (and p (> p 0)) (subseq d 0 p) nil)))
(defun ts-kb-dau (d) (let ((p (if (> (length d) 1) (position #\/ d :start 1) nil))) (if p (subseq d 0 p) d)))
(defun ts-kb-vat (node)          ; doi tuong cua dong tren cay; nil neu khong phai chi tiet, cum, hoac nam trong hang mua
  (let* ((d (ts-kb-duong node)) (o (if (stringp d) (sd-pathname-to-obj d) d)))
    (if (and o (not *ts-kb-san*) (or (sd-inq-part-p o) (sd-inq-assembly-p o)))
        (progn (ts-kb-moi) (if (gethash (sd-inq-obj-contents-sysid o) *ts-kb-lam*) o nil))
      nil)))
(defun ts-kb-cot (node f) (let ((o (ts-kb-vat node))) (or (if o (funcall f o) nil) "")))
(defun ts-kb-c-loai (node) (ts-kb-cot node #'ts-kb-o-loai))
(defun ts-kb-c-ten (node) (ts-kb-cot node #'ts-kb-o-ten))
(defun ts-kb-c-so (node) (ts-kb-cot node #'ts-kb-o-so))
(defun ts-kb-c-vl (node) (ts-kb-cot node #'(lambda (o) (if (sd-inq-part-p o) (ts-mat o) ""))))
(defun ts-kb-c-nhiet (node) (ts-kb-cot node #'(lambda (o) (if (sd-inq-part-p o) (ts-xl o :NHIET) ""))))
(defun ts-kb-c-be (node) (ts-kb-cot node #'(lambda (o) (if (sd-inq-part-p o) (ts-xl o :BEMAT) ""))))
(defun ts-kb-c-note (node) (ts-kb-cot node #'ts-kb-o-note))
(defun ts-kb-c-sl (node)
  (ts-kb-cot node #'(lambda (o)
    (let* ((d (ts-kb-duong node)) (c (ts-kb-cat d)) (co (if c (sd-pathname-to-obj c) nil)) (t0 (if (stringp d) (sd-pathname-to-obj (ts-kb-dau d)) nil)))
      (if t0 (ts-kb-o-sl o (if co (sd-inq-obj-contents-sysid co) nil) (sd-inq-obj-contents-sysid t0)) "")))))

;; ---- sua: ghi mot muc cho mot doi tuong. Tra ve (t/nil cau-bao). Goi trong lenh cua Creo
(defun ts-kb-ghi (o muc v)
  (let ((ok nil))
    (cond ((sd-inq-obj-contents-read-only-p o) (list nil (ts-vn "chỉ đọc")))
          ((eq muc :LOAI)
           (cond ((sd-inq-part-p o) (setq ok (ts-loai-model o v)) (ts-tt-ghi o :loai (if (equal v "") "TU" v) nil))
                 ((member v '("L" "H" "G") :test #'equal)
                  (when (ts-kb-mua-p o) (ts-loai-model o "GC"))
                  (setq ok (ts-set-cum o v)))
                 (t (setq ok (ts-loai-model o v)) (when (equal v "") (ts-set-cum o ""))))
           (list ok ""))
          ((and (eq muc :TEN) (ts-kb-goc-p o)) (list (ts-tkc-ghi o "TKC_GOC" :MA (ts-tkc-doc o "TKC_GOC" :MA) :TEN v) ""))
          ((eq muc :MA) (list (ts-tkc-ghi o "TKC_GOC" :MA v :TEN (ts-tkc-doc o "TKC_GOC" :TEN)) ""))
          ((eq muc :TEN) (list (ts-tkc-ghi o "TKC_BOMG" :NOTE (ts-bom-kb o :NOTE) :TEN v) ""))
          ((eq muc :NOTE) (list (ts-tkc-ghi o "TKC_BOMG" :NOTE v :TEN (ts-bom-kb o :TEN)) ""))
          ((eq muc :BO) (list (ts-tkc-ghi o "TKC_BOM" :LOAI (ts-bom-kb o :LOAI) :BO v) ""))
          ((sd-inq-part-p o)
           (ts-tt-ghi o muc v t)
           (list (equal (ts-tt-gt v) (cond ((eq muc :vl) (ts-mat o)) ((eq muc :nhiet) (ts-xl o :NHIET)) (t (ts-xl o :BEMAT)))) ""))
          (t (list nil (ts-vn "cụm không gán vật liệu"))))))
(defun ts-kb-ghi-nhieu (l muc v) ; tra ve cau bao
  (let ((ok 0) (hong nil) (r nil))
    (setq *ts-cay-im* t)
    (dolist (o l) (setq r (ts-kb-ghi o muc v)) (if (first r) (setq ok (+ ok 1)) (push (format nil "~A ~A" (sd-inq-obj-basename o) (second r)) hong)))
    (setq *ts-cay-im* nil *ts-kb-luc* nil)
    (when (boundp '*ts-bom-r-id*) (set '*ts-bom-r-id* nil))
    (ts-cay-moi)
    (format nil "~A ~D~A" (ts-vn "Đã ghi") ok (if hong (format nil ". ~A ~{~A~^; ~}" (ts-vn "KHÔNG ghi được:") (nreverse hong)) ""))))

;; ---- sua thang trong o tren cay: go vai chu dau la du, tool tim trong thu vien
(defun ts-kb-tim (s ds)          ; (gia-tri) hoac (nil cac-goi-y)
  (let* ((n (length s)) (g (find s ds :test #'string-equal))
         (l (if g (list g) (remove-if-not #'(lambda (x) (and (>= (length x) n) (string-equal s (subseq x 0 n)))) ds)))
         (l (or l (remove-if-not #'(lambda (x) (search s x :test #'char-equal)) ds))))
    (if (= (length l) 1) l (list nil l))))
(defun ts-kb-loai-go (o s)       ; chu go vao -> ma loai, :sai neu khong hieu
  (let ((u (string-upcase s)))
    (flet ((dau (x) (and (>= (length u) (length x)) (string= x (subseq u 0 (length x))))))
      (cond ((or (equal u "") (dau "T")) "") ((dau "M") "MN") ((or (dau "SP") (dau "S")) "SP")
            ((sd-inq-part-p o) (cond ((dau "G") "GC") ((dau "K") "KC") (t :sai)))
            ((dau "L") "L") ((or (dau "HG") (dau "G") (search "+" u)) "G") ((dau "H") "H") (t :sai)))))
(defvar *ts-kb-cho* nil)         ; (doi-tuong muc gia-tri) dang cho ghi
(defvar *ts-kb-mo* nil)          ; hop thoai Khai bao dang mo
(defun ts-kb-go (node muc gia)
  (let* ((o (ts-kb-vat node)) (s (if (stringp gia) (string-trim " " gia) "")) (ds nil) (r nil) (bao nil) (v s))
    (when o
      (cond ((eq muc :LOAI) (setq v (ts-kb-loai-go o s))
             (when (eq v :sai) (setq bao (if (sd-inq-part-p o) (ts-vn "Gõ chữ đầu: G gia công, K kết cấu, M mua ngoài, S sản phẩm, để trống là tự động") (ts-vn "Gõ chữ đầu: L lắp ráp, H hàn, HG hàn rồi gia công, M mua ngoài, S sản phẩm, để trống là tự động")))))
            ((and (eq muc :MA) (not (ts-kb-goc-p o))) (setq bao (ts-vn "Draw No tự sinh theo mã cụm tổng và số trong Đánh số 3D. Chỉ sửa được ở dòng cụm tổng")))
            ((and (member muc '(:vl :nhiet :bemat)) (not (sd-inq-part-p o))) (setq bao (ts-vn "Cụm không gán vật liệu. Muốn gán cho mọi chi tiết trong cụm thì dùng hộp thoại Khai báo")))
            ((and (member muc '(:vl :nhiet :bemat)) (not (equal s "")))
             (setq ds (if (eq muc :vl) (ts-vl-ten) (cddr (ts-xl-ds (if (eq muc :nhiet) "N" "B")))) r (ts-kb-tim s ds) v (first r))
             (unless v (setq bao (format nil "~A \"~A\". ~A ~{~A~^, ~}" (ts-vn "Trong thư viện không có đúng một mục khớp với") s (ts-vn "Có thể là:") (or (second r) ds))))))
      (if bao (ts-bao bao)
        ;; ghi trong mot lenh cua Creo: hop thoai dang mo thi nho no, khong thi goi lenh ngam
        (progn (setq *ts-kb-cho* (list o muc v))
               (ts-goi "SD-PUT-BUFFER" (if *ts-kb-mo* ":nhan_k \"1\"" "ts_khai_ghi complete")))))))
(defun ts-kb-ghi-cho ()
  (let ((x *ts-kb-cho*)) (setq *ts-kb-cho* nil) (if x (ts-kb-ghi-nhieu (list (first x)) (second x) (third x)) "")))
(defun ts-kb-s-loai (node v) (ts-kb-go node :LOAI v))
(defun ts-kb-s-ten (node v) (ts-kb-go node :TEN v))
(defun ts-kb-s-so (node v) (ts-kb-go node :MA v))
(defun ts-kb-s-vl (node v) (ts-kb-go node :vl v))
(defun ts-kb-s-nhiet (node v) (ts-kb-go node :nhiet v))
(defun ts-kb-s-be (node v) (ts-kb-go node :bemat v))
(defun ts-kb-s-note (node v) (ts-kb-go node :NOTE v))
(sd-defdialog 'ts_khai_ghi
  :dialog-title (ts-vn "TKC Ghi khai báo")
  :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để ghi")))
  :ok-action '(let ((s (ts-kb-ghi-cho))) (when (search (ts-vn "KHÔNG") s) (ts-bao s))))

;; ---- kieu hien cua cay. Ten cot, kieu theo ban: cap nhat khi Creo dang mo van dung cot moi
(defun ts-kb-khoa (s) (intern (format nil "TKC-~A-@BAN@" s) "KEYWORD"))
(defun ts-cay-khai ()
  (unless (equal *ts-cay-co* "TKC @BAN@")
    (dolist (x (list (list "LOAI" (ts-vn "Loại") 'ts-kb-c-loai 'ts-kb-s-loai 130) (list "TEN" "Part Name" 'ts-kb-c-ten 'ts-kb-s-ten 170)
                     (list "SO" "Draw No" 'ts-kb-c-so 'ts-kb-s-so 130) (list "SL" "Q.ty" 'ts-kb-c-sl nil 60)
                     (list "VL" "Material" 'ts-kb-c-vl 'ts-kb-s-vl 80) (list "TRE" "Treatment" 'ts-kb-c-nhiet 'ts-kb-s-nhiet 100)
                     (list "FIN" "Finish" 'ts-kb-c-be 'ts-kb-s-be 100) (list "NOTE" "Note" 'ts-kb-c-note 'ts-kb-s-note 120)))
      (apply #'ts-goi "SD-CREATE-COLUMN-DEFINITION" (ts-kb-khoa (first x)) :title (second x) :initial-width (fifth x) :display-fnc (third x)
             (if (fourth x) (list :edit-fnc (fourth x)) nil)))
    (when (ts-goi "SD-CREATE-BROWSER-VIEW" "TKC @BAN@" :title (ts-vn "TKC Khai báo") :tree-config '(:instance-name)
                  :detail-config (mapcar #'ts-kb-khoa '("LOAI" "TEN" "SO" "SL" "VL" "TRE" "FIN" "NOTE"))
                  :activate-detail-configuration t)
      (setq *ts-cay-co* "TKC @BAN@")))
  (equal *ts-cay-co* "TKC @BAN@"))
(defun ts-cay-hien ()
  (and (ts-cay-khai) (ts-goi "SD-SET-CURRENT-BROWSER-VIEW" "TKC @BAN@")
       (progn (ts-goi "SD-ACTIVATE-DETAIL-CONFIGURATION" t) t)))

;; ---- hop thoai Khai bao: bam dong tren cay hoac tren 3D (nhieu cai, ca cum), chon tu danh sach
(defvar *ts-kb-ds* nil)          ; cac thu dang chon
(defvar *ts-kb-v* nil)
(defun ts-kb-cum-chon () (remove-if #'sd-inq-part-p *ts-kb-ds*))
(defun ts-kb-ct-chon () (if *ts-kb-ds* (ts-mo-cum *ts-kb-ds*) nil))
(defun ts-kb-ds-loai (cum l)
  (let ((r (append (list (list "" :label (ts-vn "Tự động")))
                   (if cum (list (list "L" :label (ts-vn "Cụm lắp ráp")) (list "H" :label (ts-vn "Cụm hàn")) (list "G" :label (ts-vn "Cụm hàn + gia công")))
                     (list (list "GC" :label (ts-vn "Gia công")) (list "KC" :label (ts-vn "Kết cấu (kim loại tấm)"))))
                   (list (list "MN" :label (if cum (ts-vn "Mua ngoài cả cụm") (ts-vn "Mua ngoài"))) (list "SP" :label (ts-vn "Sản phẩm (có sẵn)"))))))
    (cond ((null l) (list (list "-" :label "-"))) ((equal (ts-b3-chung l) "*") (cons (list "*" :label (ts-vn "(đang khác nhau)")) r)) (t r))))
(defun ts-kb-lay ()              ; (ten-3D ten so sl loai-cum loai-ct vl nhiet be note trong-bom ds-loai-cum ds-loai-ct cau)
  (when (null *ts-kb-luc*) (ts-kb-dem))
  (let* ((ds *ts-kb-ds*) (o (if (rest ds) nil (first ds))) (cu (ts-kb-cum-chon)) (ct (ts-kb-ct-chon))
         (lc (mapcar #'(lambda (x) (first (ts-kb-loai x))) cu)) (lt (mapcar #'(lambda (x) (first (ts-kb-loai x))) ct)))
    (setq *ts-kb-v*
          (list (cond ((null ds) "") (o (sd-inq-obj-basename o)) (t (format nil "~D ~A, ~D ~A" (length cu) (ts-vn "cụm") (- (length ds) (length cu)) (ts-vn "chi tiết"))))
                (if o (ts-kb-o-ten o) "") (if o (ts-kb-o-so o) "")
                (if o (let ((n 0)) (maphash #'(lambda (k v) (when (equal (second k) (ts-kb-voi (ts-kb-kh o))) (setq n (max n v)))) *ts-kb-tong*)
                        (format nil "~D ~A" n (ts-vn "cả máy"))) "")
                (ts-b3-chung lc) (ts-b3-chung lt)
                (ts-b3-chung (mapcar #'(lambda (x) (ts-tt-tr (ts-mat x))) ct)) (ts-b3-chung (mapcar #'(lambda (x) (ts-tt-tr (ts-xl x :NHIET))) ct))
                (ts-b3-chung (mapcar #'(lambda (x) (ts-tt-tr (ts-xl x :BEMAT))) ct))
                (ts-b3-tron (ts-b3-chung (or (mapcar #'(lambda (x) (ts-bom-kb x :NOTE)) ds) (list ""))))
                (notany #'(lambda (x) (equal (ts-bom-kb x :BO) "1")) ds)
                (ts-kb-ds-loai t lc) (ts-kb-ds-loai nil lt)
                (cond ((null ds) (ts-vn "Bấm chi tiết hoặc cụm trên cây")) (cu (format nil "~D ~A~A" (length ct) (ts-vn "chi tiết tự làm bên trong") (if (> *ts-mo-bo* 0) (format nil ", ~A ~D ~A" (ts-vn "bỏ qua") *ts-mo-bo* (ts-vn "hàng mua")) "")))
                      (t (ts-vn "Sửa ô nào ghi ngay ô đó")))))))
(defvar *ts-kb-dat* nil)
(setq *ts-kb-dat*
      '((ts-kb-lay)
        (let ((c (ts-kb-ct-chon)))
          (sd-set-range 'k_lc (nth 11 *ts-kb-v*)) (sd-set-range 'k_lt (nth 12 *ts-kb-v*))
          (sd-set-range 'k_vl (ts-b3-ds-chon (ts-tt-vl-ds nil) (mapcar #'(lambda (o) (ts-mat o)) c)))
          (sd-set-range 'k_nh (ts-b3-ds-chon (ts-tt-xl-ds "N" :NHIET nil) (mapcar #'(lambda (o) (ts-xl o :NHIET)) c)))
          (sd-set-range 'k_be (ts-b3-ds-chon (ts-tt-xl-ds "B" :BEMAT nil) (mapcar #'(lambda (o) (ts-xl o :BEMAT)) c))))
        (setq k_3d (nth 0 *ts-kb-v*)) (setq k_ten (nth 1 *ts-kb-v*)) (setq k_so (nth 2 *ts-kb-v*)) (setq k_sl (nth 3 *ts-kb-v*))
        (setq k_lc (nth 4 *ts-kb-v*)) (setq k_lt (nth 5 *ts-kb-v*)) (setq k_vl (nth 6 *ts-kb-v*)) (setq k_nh (nth 7 *ts-kb-v*)) (setq k_be (nth 8 *ts-kb-v*))
        (setq k_note (nth 9 *ts-kb-v*)) (setq k_bom (nth 10 *ts-kb-v*)) (setq k_tt (nth 13 *ts-kb-v*))))
(defun ts-kb-doi (l muc v)       ; tu hop thoai
  (cond ((null *ts-kb-ds*) (ts-vn "Hãy bấm chọn trên cây trước"))
        ((null l) (ts-vn "Phần đang chọn không có mục này"))
        ((or (equal v "*") (and (eq muc :LOAI) (equal v "-"))) "")
        ((and (member muc '(:TEN :MA)) (rest *ts-kb-ds*)) (ts-vn "Tên, mã chỉ sửa cho từng cái một"))
        ((and (eq muc :MA) (not (ts-kb-goc-p (first l)))) (ts-vn "Draw No tự sinh. Chỉ sửa mã ở dòng cụm tổng, số thì dùng Đánh số 3D"))
        ((and (member muc '(:LOAI :BO)) (member v '("MN" "SP" "1") :test #'equal) (some #'ts-kb-goc-p l)) (ts-vn "Đây là cụm tổng, không đổi như vậy được"))
        (t (ts-kb-ghi-nhieu l muc v))))
(defun ts-kb-nhan-goi ()         ; ghi loai cum theo goi y cho moi cum chua khai bao
  (let ((l nil) (n 0) (con 0) (roi nil))
    (labels ((di (o) (dolist (k (ts-con o))
                       (when (and (sd-inq-assembly-p k) (not (ts-kb-mua-p k)))
                         (unless (member (sd-inq-obj-contents-sysid k) roi :test #'equal)
                           (push (sd-inq-obj-contents-sysid k) roi)
                           (let ((x (ts-kb-loai k))) (when (second x) (if (equal (first x) "") (setq con (+ con 1)) (push (cons k (first x)) l)))))
                         (di k))
                       (when (and (not (sd-inq-part-p k)) (not (sd-inq-assembly-p k))) (di k)))))
      (ts-kb-dem)
      (di (sd-pathname-to-obj "/")))
    (dolist (x l) (when (ts-set-cum (car x) (cdr x)) (setq n (+ n 1))))
    (setq *ts-kb-luc* nil) (ts-cay-moi)
    (format nil "~A ~D ~A~A" (ts-vn "Đã nhận") n (ts-vn "cụm") (if (> con 0) (format nil ", ~A ~D ~A" (ts-vn "còn") con (ts-vn "cụm chưa đoán được (thiếu vật liệu)")) ""))))

(sd-defdialog 'ts_khai_bao
  :dialog-title (ts-vn "TKC 1. Khai báo")
  :toolbox-button nil
  :variables
  `((CT_K :value-type :part-assembly :multiple-items t :modifies nil :initial-value nil :initial-optional t :title ,(ts-vn "Chi tiết, cụm")
          :prompt-text ,(ts-vn "Bấm chi tiết hoặc cụm trên cây hay trên 3D, chọn được nhiều cái. Sửa xong bấm luôn cái kế tiếp")
          :after-input (when ct_k (setq *ts-kb-ds* (ts-gop (if (listp ct_k) ct_k (list ct_k)))) ,@*ts-kb-dat* (setq k_kq "")))
    (K_3D :value-type :display-only :initial-value "" :title ,(ts-vn "Tên 3D"))
    (K_SL :value-type :display-only :initial-value "" :title "Q.ty")
    (K_TT :value-type :display-only :initial-value "" :title ,(ts-vn "Đang chọn"))
    ("-")
    (K_LC :range (("-" :label "-")) :initial-value "-" :title ,(ts-vn "Loại cụm")
          :after-input (let ((s (ts-kb-doi (ts-kb-cum-chon) :LOAI k_lc))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_LT :range (("-" :label "-")) :initial-value "-" :title ,(ts-vn "Loại chi tiết")
          :after-input (let ((s (ts-kb-doi (ts-kb-ct-chon) :LOAI k_lt))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_TEN :value-type :string :initial-value "" :initial-optional t :title "Part Name"
           :after-input (let ((s (ts-kb-doi *ts-kb-ds* :TEN k_ten))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_SO :value-type :string :initial-value "" :initial-optional t :title "Draw No"
          :after-input (let ((s (ts-kb-doi *ts-kb-ds* :MA k_so))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_VL :range ,(ts-tt-vl-ds nil) :initial-value "-" :title "Material"
          :after-input (let ((s (ts-kb-doi (ts-kb-ct-chon) :vl k_vl))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_NH :range ,(ts-tt-xl-ds "N" :NHIET nil) :initial-value "-" :title "Treatment"
          :after-input (let ((s (ts-kb-doi (ts-kb-ct-chon) :nhiet k_nh))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_BE :range ,(ts-tt-xl-ds "B" :BEMAT nil) :initial-value "-" :title "Finish"
          :after-input (let ((s (ts-kb-doi (ts-kb-ct-chon) :bemat k_be))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_NOTE :value-type :string :initial-value "" :initial-optional t :title "Note"
            :after-input (let ((s (ts-kb-doi *ts-kb-ds* :NOTE k_note))) ,@*ts-kb-dat* (setq k_kq s)))
    (K_BOM :value-type :boolean :initial-value t :title ,(ts-vn "Có trong BOM")
           :after-input (let ((s (ts-kb-doi *ts-kb-ds* :BO (if k_bom "" "1")))) ,@*ts-kb-dat* (setq k_kq s)))
    ("-")
    (GOI_K :push-action (let ((s (ts-kb-nhan-goi))) ,@*ts-kb-dat* (setq k_kq s)) :title ,(ts-vn "Nhận mọi loại cụm có dấu ?"))
    (NHAN_K :value-type :string :initial-value "" :initial-optional t :title ,(ts-vn "Sửa trên cây")
            :after-input (let ((s (ts-kb-ghi-cho))) ,@*ts-kb-dat* (setq nhan_k "") (setq k_kq s)))
    (K_KQ :value-type :display-only :initial-value "" :title ,(ts-vn "Kết quả")))
  :after-initialization
  `(progn
     (setq *ts-kb-mo* t *ts-kb-ds* nil *ts-kb-luc* nil *ts-cay-im* nil)
     (setq *ts-cay-bat* (ts-cay-hien))
     ,@*ts-kb-dat*
     (setq k_kq (if *ts-cay-bat* "" (ts-vn "Creo này không cho thêm cột vào cây, vẫn khai báo được ở đây"))))
  :prompt-variable 'ct_k
  :cleanup-action '(setq *ts-kb-mo* nil *ts-kb-ds* nil)
  :ok-action '(progn t))
(push :khai *ts-them*)
