;; ts_bom.lsp - tinh BOM tu 3D, dung chung cho bang ben 3D va bang ben 2D. Khong goi truc tiep ham cua Annotation.
(in-package :ts-tools)
(defvar *ts-bom-2d* nil)         ; t: dang tinh cho ban ve (co revision tung to)
(defvar *ts-bom-tay* (make-hash-table :test #'equal)) ; o dien tay cua khung ten (2D)
(defvar *ts-bom-mua* nil)        ; bang phan loai cua phan mem
(defvar *ts-bom-goc* nil)        ; bang: cum tong -> (ma ten)
(defvar *ts-bom-ma* nil) (defvar *ts-bom-ten* nil) (defvar *ts-bom-cua0* nil)
(defun ts-bom-nguyen (s) (let ((n (parse-integer (string s) :junk-allowed t))) (or n 0)))
(defun ts-bom-duoi-ten (d)        ; "-01-02" -> " 01 02", "-02(BTH)" -> " 02 (BTH)"
  (let ((p (position #\( d)) (s (substitute #\Space #\- d)))
    (if p (concatenate 'string (subseq s 0 p) " " (subseq s p)) s)))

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
  (let* ((s (ts-tkc-doc o "TKC_SO" :SO)) (n (ts-bom-nguyen s)))
    (cond ((and (= (length s) 7) (>= n 1000000) (< n 1900000))
           (let ((a (mod (floor n 10000) 100)) (b (mod (floor n 100) 100)) (c (mod n 100)))
             (format nil "-~2,'0D~A~A" a (if (= (+ b c) 0) "" (format nil "-~2,'0D" b)) (if (= c 0) "" (format nil "-~2,'0D" c)))))
          (t nil))))
;; Ten hien cua hang mua: ten rieng da khai bao, khong thi ten file bo duoi
(defun ts-bom-ten-mua (m) (ts-bom-chuoi (or (ts-bom-co (ts-bom-kb (aref m 2) :TEN)) (aref m 7)) 30))
;; Ma cua mot dong. Uu tien so da luu trong 3D; khong co thi tim ban ve da mo truoc day (so_ban_ve.txt)
(defvar *ts-bom-day* nil)        ; ma-3D cum tong cua ban ve nay
(defvar *ts-bom-so* "")          ; so ban ve cua cum dang lap BOM
(defvar *ts-bom-cu* nil)         ; bang: ma-3D -> (ban-ve to) da ve o ban ve khac
(defvar *ts-bom-sl* nil)         ; bang: ma-3D -> so luong
(defvar *ts-bom-dem* 0)          ; so lan Creo hoi ten khi quet: biet chac vua quet that, khong lay nham BOM cu
(defun ts-bom-duoi (s)           ; "1010200" -> "-01-02", nil neu khong phai so ban ve
  (let ((n (ts-bom-nguyen s)))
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
           (let ((ma (ts-bom-co (gethash (list (first cu) "*" "MACHUNG") *ts-bom-tay*))) (ten (ts-bom-co (gethash (list (first cu) "*" "TENCUM") *ts-bom-tay*))))
             (list (or (ts-bom-duoi (second cu)) (if (equal (second cu) "1") "" (concatenate 'string "-" (second cu)))) ma ten (or ten (first cu)) nil)))
          (t (list nil nil nil nil nil)))))
(defun ts-bom-c-ten (o)
  (setq *ts-bom-dem* (+ 1 *ts-bom-dem*))
  (let ((x (ts-bom-tin o)))
    (ts-bom-chuoi (cond ((ts-bom-co (ts-bom-kb o :TEN))) ; ten rieng da khai bao thi luon dung
                        ((and (first x) (third x)) (concatenate 'string (third x) (ts-bom-duoi-ten (first x))))
                        (t (ts-bom-bo-duoi (sd-inq-obj-basename o))))
                  30)))
(defun ts-bom-c-so (o)
  (let* ((x (ts-bom-tin o)) (sh (if (and (fifth x) *ts-bom-2d*) (funcall 'ts-dk-to2 (fifth x)) nil)) (r (if sh (funcall 'ts-kt-gia sh 5) nil)))
    (if (and (first x) (second x) (not (and *ts-bom-muc* (eq (aref *ts-bom-muc* 3) :mua))))
        (ts-bom-chuoi (concatenate 'string (second x) (first x) (if (or (null (ts-bom-co r)) (equal r "R0") (equal r "-")) "" (concatenate 'string "-" r))) 26)
      "")))
;; ---- mot muc cua BOM: #(khoa ma-3D doi-tuong loai so-luong cac-cum cac-ban-dat ten). loai: :gc gia cong, :cum cum han, :mua hang mua, :la chua phan loai
(defvar *ts-bom-muc* nil)        ; muc dang tinh, de cac cot lay so luong, dung chung
(defvar *ts-bom-la-tong* t)
(defun ts-bom-c-sl (o) (if *ts-bom-muc* (format nil "~2,'0D" (aref *ts-bom-muc* 4)) ""))
;; Cum han xong la mot chi tiet hoan thien: vat lieu, xu ly cua no gop tu cac chi tiet tu lam ben trong. muc: :vl :NHIET :BEMAT
(defun ts-han-p (o) (if (and o (sd-inq-assembly-p o) (member (ts-bom-kieu o) '("H" "G") :test #'equal)) t nil))
(defun ts-han-gop (o muc)
  (let ((l nil) (*ts-bom-mua* (or *ts-bom-mua* (ts-mua-ngoai))) (*ts-bom-coso* (or *ts-bom-coso* (make-hash-table :test #'equal))))
    (labels ((di (k) (cond ((not (sd-inq-part-p k)) (unless (and (sd-inq-assembly-p k) (ts-bom-cum-mua-p k)) (dolist (x (ts-con k)) (di x))))
                           ((eq (ts-bom-xep k) :mua) nil)
                           (t (let ((v (ts-bom-co (if (eq muc :vl) (ts-mat k) (ts-xl k muc))))) (when v (pushnew v l :test #'equal)))))))
      (dolist (x (ts-con o)) (di x)))
    (format nil "~{~A~^, ~}" (nreverse l))))
;; chi tiet nam trong cum han: chi la phoi, ban ve va BOM chi ghi vat lieu, chua ghi xu ly
(defun ts-han-trong-p (o)
  (let ((a (sd-inq-parent-obj o)) (r nil))
    (loop (when (or r (null a) (null (sd-inq-parent-obj a))) (return)) (when (ts-han-p a) (setq r t)) (setq a (sd-inq-parent-obj a)))
    r))
(defun ts-bom-c-vl (o)
  (cond ((and *ts-bom-muc* (eq (aref *ts-bom-muc* 3) :mua)) "") ((sd-inq-part-p o) (ts-bom-chuoi (or (ts-bom-co (ts-mat o)) "") 13))
        ((ts-han-p o) (ts-bom-chuoi (ts-han-gop o :vl) 13)) (t "")))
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
    (ts-bom-chuoi (cond ((ts-bom-co (ts-bom-kb o :NOTE)))
                        ((and *ts-bom-muc* (ts-bom-sp-p *ts-bom-muc*)) (ts-vn "Sản phẩm"))
                        ((eq k :mua) (ts-vn "Mua ngoài"))
                        ((and (eq k :cum) (member (ts-cum-loai o) '("H" "G") :test #'equal)) (ts-vn "Cụm hàn"))
                        ((not (sd-inq-part-p o)) "")
                        (t (unless (ts-han-trong-p o) (setq a (ts-bom-co (ts-xl o :NHIET)) b (ts-bom-co (ts-xl o :BEMAT))))
                           (cond ((and a b) (concatenate 'string a ", " b)) (a a) (b b) ((and *ts-bom-muc* (ts-bom-kc-p *ts-bom-muc*)) (ts-vn "Kết cấu")) ((eq k :la) (ts-vn "Chưa phân loại")) (t ""))))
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
;; khai bao rieng cho BOM, luu trong model: TKC_BOM :LOAI (GC/MN) :BO (1 = khong dua vao BOM); TKC_BOMG :NOTE :TEN
(defun ts-bom-kb (o muc) (ts-tkc-doc o (if (member muc '(:LOAI :BO)) "TKC_BOM" "TKC_BOMG") muc))
(defun ts-bom-xep (o)            ; loai mot chi tiet
  (let ((m (gethash (sd-inq-obj-contents-sysid o) *ts-bom-mua*)) (kb (ts-bom-kb o :LOAI)))
    (cond ((member kb '("GC" "KC") :test #'equal) :gc)
          ((member kb '("MN" "SP") :test #'equal) :mua)
          ((ts-bom-duoi-so o) :gc)
          ((null m) (if (ts-bom-file-p (sd-inq-obj-basename o)) :mua :la))
          ((equal (second m) "GC") :gc)
          ((equal (first m) "1") :mua)
          (t :gc))))
;; ket cau (kim loai tam): van la hang tu lam, co ban ve, chi khac noi gui. Cum han: moi chi tiet tu lam ben trong deu la ket cau
(defun ts-bom-kc-ct (o)
  (let ((kb (ts-bom-kb o :LOAI)))
    (if (ts-bom-co kb) (equal kb "KC") (equal (second (gethash (sd-inq-obj-contents-sysid o) *ts-bom-mua*)) "KC"))))
(defun ts-bom-kc-p (m)
  (let ((o (aref m 2)) (co nil) (khac nil))
    (cond ((eq (aref m 3) :mua) nil)
          ((sd-inq-part-p o) (ts-bom-kc-ct o))
          ((not (member (ts-bom-kieu o) '("H" "G") :test #'equal)) nil)
          (t (labels ((di (k) (cond ((not (sd-inq-part-p k)) (dolist (x (ts-con k)) (di x)))
                                    ((eq (ts-bom-xep k) :mua) nil)
                                    ((ts-bom-kc-ct k) (setq co t))
                                    (t (setq khac t)))))
               (di o))
             (and co (not khac))))))
;; san pham co san (khay, hang chay tren may): khong mua, khong gia cong, khong can vat lieu hay ban ve. Xep cuoi BOM
(defun ts-bom-sp-p (m)
  (let* ((o (aref m 2)) (kb (ts-bom-kb o :LOAI)))
    (and (eq (aref m 3) :mua) (if (ts-bom-co kb) (equal kb "SP") (equal (second (gethash (sd-inq-obj-contents-sysid o) *ts-bom-mua*)) "SP")) t)))
;; cum mua ngoai nguyen cum: khai bao MN, SP; hoac ten file nhap vao, cum rong, ma ben trong khong co gi da danh so
(defun ts-bom-cum-mua-p (k)
  (let ((kb (ts-bom-kb k :LOAI)))
    (cond ((member kb '("MN" "SP") :test #'equal) t)
          ((member kb '("GC" "KC") :test #'equal) nil)
          (t (and (or (ts-bom-file-p (sd-inq-obj-basename k)) (null (ts-con k))) (not (ts-bom-coso-p k)))))))
(defvar *ts-bom-bo* nil)         ; cac muc da khai bao bo khoi BOM
(defvar *ts-bom-le* 0)           ; so chi tiet dung thanh dong
(defvar *ts-bom-nuot* 0)         ; so chi tiet nam ben trong hang mua, khong tach dong
(defun ts-bom-dem-ct (o) (if (sd-inq-part-p o) 1 (let ((n 0)) (dolist (k (ts-con o)) (setq n (+ n (ts-bom-dem-ct k)))) n)))
(defun ts-bom-gom (tu)           ; cac muc trong cum tu, chua xep thu tu
  (let ((h (make-hash-table :test #'equal)) (l nil))
    (setq *ts-bom-bo* nil)
    (labels ((them (o loai cum)
               (let* ((id (sd-inq-obj-contents-sysid o)) (ten (ts-bom-goc-ten (sd-inq-obj-basename o)))
                      (bo (equal (ts-bom-kb o :BO) "1"))
                      (k (concatenate 'string (if bo "B|" "") (if (eq loai :mua) (concatenate 'string (if (ts-bom-sp-p (vector nil nil o :mua)) "P|" "M|") (string-upcase ten)) id))) (m (gethash k h)))
                 (unless m
                   (setq m (vector k id o loai 0 nil nil ten nil))
                   (setf (gethash k h) m)
                   (if bo (push m *ts-bom-bo*) (push m l)))
                 (push o (aref m 8))
                 (setf (aref m 4) (+ 1 (aref m 4)))
                 (setf (aref m 5) (adjoin cum (aref m 5) :test #'equal))
                 (setf (aref m 6) (adjoin (or (ts-goi "SD-INQ-OBJ-SYSID" o) "") (aref m 6) :test #'equal))))
             (di (o cum)
               (dolist (k (ts-con o))
                 (cond ((sd-inq-part-p k) (setq *ts-bom-le* (+ 1 *ts-bom-le*)) (them k (ts-bom-xep k) cum))
                       ((not (sd-inq-assembly-p k)) (di k cum))
                       ;; bo ca cum khoi BOM: khong dem gi ben trong
                       ((equal (ts-bom-kb k :BO) "1") (setq *ts-bom-nuot* (+ *ts-bom-nuot* (ts-bom-dem-ct k))) (them k :cum cum))
                       ((ts-bom-cum-mua-p k) (setq *ts-bom-nuot* (+ *ts-bom-nuot* (ts-bom-dem-ct k))) (them k :mua cum))
                       (t
                        (when (member (ts-cum-loai k) '("H" "G") :test #'equal) (them k :cum cum))
                        (di k (let ((d (ts-bom-duoi-so k))) (if d (subseq d 1) cum))))))))
      (di tu (let ((d (ts-bom-duoi-so tu))) (if d (subseq d 1) (ts-vn "tổng")))))
    l))
(defun ts-bom-truoc-p (a b)      ; thu tu dong: theo so ban ve, roi chi tiet chua co so, cuoi la hang mua xep theo ten
  (flet ((hang (m) (let* ((o (aref m 2)) (s (if (ts-bom-duoi-so o) (ts-bom-nguyen (ts-tkc-doc o "TKC_SO" :SO)) nil)) (g (ts-tkc-doc o "TKC_SO" :GOC)))
                     (cond ((ts-bom-sp-p m) 9500000) ((eq (aref m 3) :mua) 9000000) ((null s) 8000000) ((or (equal g "") (equal g *ts-bom-day*)) s) (t (+ s 3000000))))))
    (let ((x (hang a)) (y (hang b)))
      (or (< x y) (and (= x y) (if (string< (string-upcase (aref a 7)) (string-upcase (aref b 7))) t nil))))))

(defun ts-bom-gom-goc (o)        ; ma, ten cum tong da luu trong 3D
  (unless (sd-inq-part-p o)
    (when (and (sd-inq-assembly-p o) (sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents))
      (setf (gethash (sd-inq-obj-contents-sysid o) *ts-bom-goc*)
            (list (ts-tkc-doc o "TKC_GOC" :MA) (ts-tkc-doc o "TKC_GOC" :TEN))))
    (dolist (k (ts-con o)) (ts-bom-gom-goc k))))


;; ---- BOM nhieu cap. Cum con trong bang cua cum cha: gon (mot dong) hoac xo ra (mot dong, ben duoi la chi tiet cua no, so 6.1, 6.2)
;; Lua chon luu trong model o chinh cum con: TKC_XO :XO "1" la xo ra. Hang mua khong bao gio xo ruot. Nhom (K) khong phai cum that nen luon mo
;; Moi muc them: 9 so thu tu, 10 ma dong rieng trong bang cua Creo, 11 cac muc con
(defun ts-bom-xo-p (o) (if (equal (ts-tkc-doc o "TKC_XO" :XO) "1") t nil))
(defun ts-bom-xo-ghi (o xo) (ts-tkc-ghi o "TKC_XO" :XO (if xo "1" "0") :V "1"))
(defun ts-bom-kieu (o)           ; loai cum dang hieu luc: L H G K, giong cot Loai tren cay
  (if (fboundp 'ts-kb-kieu) (funcall 'ts-kb-kieu o) (let ((s (ts-cum-loai o))) (if (equal s "") (if (ts-bom-duoi-so o) "L" "K") s))))
;; cum khong ra ban ve rieng: nhom K, hoac cum lap chua co so ma chi tiet ben trong da danh so theo cum cha. Chi tiet cua no hien thang o cap tren
(defun ts-bom-trong-suot-p (k)
  (let ((l (ts-bom-kieu k))) (or (equal l "K") (and (equal l "L") (null (ts-bom-duoi-so k)) (ts-bom-coso-p k)))))
(defun ts-bom-cum-con-p (k)      ; cum con that: co dong rieng trong BOM va mo duoc bang rieng
  (and (sd-inq-assembly-p k) (not (equal (ts-bom-kb k :BO) "1")) (not (ts-bom-cum-mua-p k)) (not (ts-bom-trong-suot-p k))))
(defvar *ts-bom-phang* nil)      ; danh sach phang cua lan tinh cuoi: moi chi tiet trong cum, khong ke cap
(defun ts-bom-cap (cha dau chung) ; mot cap cua cac ban giong nhau cha. Tra ve (muc bo so-chi-tiet-thanh-dong so-nam-trong)
  (let ((h (make-hash-table :test #'equal)) (l nil) (bo nil) (le 0) (nuot 0) (mot t))
    (labels ((them (o loai)
               (let* ((id (sd-inq-obj-contents-sysid o)) (ten (ts-bom-goc-ten (sd-inq-obj-basename o))) (b (equal (ts-bom-kb o :BO) "1"))
                      (k (concatenate 'string (if b "B|" "") (if (eq loai :mua) (concatenate 'string (if (ts-bom-sp-p (vector nil nil o :mua)) "P|" "M|") (string-upcase ten)) id))) (m (gethash k h)))
                 (unless m
                   (setq m (vector (concatenate 'string dau k) id o loai 0 (gethash k chung) nil ten nil "" id nil))
                   (setf (gethash k h) m)
                   (if b (push m bo) (push m l)))
                 (push o (aref m 8))
                 (when mot (setf (aref m 4) (+ 1 (aref m 4))))
                 (setf (aref m 6) (adjoin (or (ts-goi "SD-INQ-OBJ-SYSID" o) "") (aref m 6) :test #'equal))))
             (trong (k) (when mot (setq nuot (+ nuot (ts-bom-dem-ct k)))))
             (di (o)
               (dolist (k (ts-con o))
                 (cond ((sd-inq-part-p k) (when mot (setq le (+ le 1))) (them k (ts-bom-xep k)))
                       ((not (sd-inq-assembly-p k)) (di k))
                       ((equal (ts-bom-kb k :BO) "1") (trong k) (them k :cum))
                       ((ts-bom-cum-mua-p k) (trong k) (them k :mua))
                       ((ts-bom-trong-suot-p k) (di k))
                       (t (them k :cum))))))
      (dolist (c cha) (di c) (setq mot nil)))
    (setq l (sort l #'ts-bom-truoc-p) bo (sort bo #'ts-bom-truoc-p))
    (dolist (m l)
      (when (eq (aref m 3) :cum)
        (if (ts-bom-xo-p (aref m 2))
            (let ((x (ts-bom-cap (reverse (aref m 8)) (concatenate 'string (aref m 0) ">") chung)))
              (setf (aref m 11) (first x))
              (setq bo (append bo (second x)) le (+ le (* (aref m 4) (third x))) nuot (+ nuot (* (aref m 4) (fourth x)))))
          (setq nuot (+ nuot (* (aref m 4) (ts-bom-dem-ct (aref m 2))))))))
    (list l bo le nuot)))
(defun ts-bom-cay (tu)           ; cac dong cua bang cum tu, dung thu tu, da co so
  (let ((chung (make-hash-table :test #'equal)) (dung (make-hash-table :test #'equal)) (x nil) (ra nil) (n 0))
    (when (fboundp 'ts-kb-dem) (funcall 'ts-kb-dem))
    (setq *ts-bom-phang* (sort (ts-bom-gom tu) #'ts-bom-truoc-p))
    (dolist (m *ts-bom-phang*) (setf (gethash (aref m 0) chung) (aref m 5)))
    (setq x (ts-bom-cap (list tu) "" chung))
    (setq *ts-bom-bo* (second x) *ts-bom-le* (third x) *ts-bom-nuot* (fourth x))
    (labels ((so (l dau)
               (let ((i 0))
                 (dolist (m l)
                   (setq i (+ i 1) n (+ n 1))
                   (setf (aref m 9) (format nil "~A~D" dau i))
                   ;; cung mot chi tiet o hai cap: moi dong mot ma rieng
                   (when (gethash (aref m 10) dung) (setf (aref m 10) (format nil "K~D_~A" n (aref m 10))))
                   (setf (gethash (aref m 10) dung) t)
                   (push m ra)
                   (when (aref m 11) (so (aref m 11) (concatenate 'string (aref m 9) ".")))))))
      (so (first x) ""))
    (nreverse ra)))
(defun ts-bom-goc-cua (o)        ; cum tong ma cum nay thuoc ve
  (let ((g (ts-tkc-doc o "TKC_SO" :GOC)) (r nil))
    (cond ((sd-inq-item-attribute o "TKC_GOC" :values :attachment :contents) o)
          ((equal g "") o)
          (t (labels ((tim (k) (cond ((sd-inq-part-p k) nil)
                                     ((and (sd-inq-assembly-p k) (equal (sd-inq-obj-contents-sysid k) g)) k)
                                     (t (some #'tim (ts-con k))))))
               (setq r (tim (sd-pathname-to-obj "/"))))
             (or r o)))))
(defun ts-bom-cac-cum (tu)       ; moi cum con that ben trong tu, moi noi dung mot lan, dung thu tu tren cay. Nhom K cung duoc di qua
  (let ((l nil) (roi nil))
    (labels ((di (o) (dolist (k (ts-con o))
                       (cond ((sd-inq-part-p k) nil)
                             ((not (sd-inq-assembly-p k)) (di k))
                             ((or (equal (ts-bom-kb k :BO) "1") (ts-bom-cum-mua-p k)) nil)
                             ((member (sd-inq-obj-contents-sysid k) roi :test #'equal) nil)
                             (t (push (sd-inq-obj-contents-sysid k) roi) (unless (ts-bom-trong-suot-p k) (push k l)) (di k))))))
      (di tu))
    (nreverse l)))
