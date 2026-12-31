;; ts_khung_ten.lsp - Creo Elements/Direct Annotation 20.x
;; Dang ky nhom text reference "TKC" cho khung ten (MACHINE_NAME, PART_NAME,
;; DRAW_NO, QTY, MATERIAL, TREATMENT, FINISH...). Gia tri lay tu TKC Design Tools
;; theo chi tiet 3D cua to ban ve dang mo.
;; Khong sua model 3D. Chi cap nhat chu cua cac text reference nhom TKC.

(in-package :ts-tools)
(use-package :oli)

(defparameter *ts-dir* "@DIR@")
(defvar *ts-id* nil)
(defvar *ts-lib* nil)            ; t: chi nap ham (ts_xuat.lsp dung)
(defvar *ts-kt* (make-hash-table :test #'equal))

(defun ts-kt-split (line)
  (let ((out nil) (start 0) (pos nil) (tab (code-char 9)))
    (loop
      (setq pos (position tab line :start start))
      (push (subseq line start pos) out)
      (when (null pos) (return (nreverse out)))
      (setq start (+ pos 1)))))

;; K, ma noi dung, roi 15 cot: 0 may, 1 ten, 2 ma, 3 vat lieu, 4 sl, 5 rev,
;; 6 draw no, 7 treatment, 8 finish, 9 designer, 10 check, 11 approved,
;; 12-14 dong cong doan han
(defvar *ts-kt-tay* (make-hash-table :test #'equal))

;; Gia tri dien tay trong Creo: ban ve, to (* = chung ca ban ve), muc, gia tri
(defun ts-kt-tay-file () (format nil "~A/dien_tay.txt" *ts-dir*))
(defun ts-kt-tay-doc ()
  (let ((line nil) (f nil))
    (clrhash *ts-kt-tay*)
    (when (probe-file (ts-kt-tay-file))
      (with-open-file (s (ts-kt-tay-file) :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-kt-split (string-right-trim (list (code-char 13)) line)))
          (when (= (length f) 4)
            (setf (gethash (list (first f) (second f) (third f)) *ts-kt-tay*) (fourth f))))))))
(defun ts-kt-tay-ghi ()
  (let ((tab (string (code-char 9))))
    (with-open-file (s (ts-kt-tay-file) :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (maphash #'(lambda (k v) (format s "~A~A~A~A~A~A~A~%" (first k) tab (second k) tab (third k) tab v))
               *ts-kt-tay*))))

(defun ts-kt-read ()
  (ts-kt-tay-doc)
  (let ((file (format nil "~A/khung_~A.txt" *ts-dir* *ts-id*)) (line nil) (f nil) (n 0))
    (clrhash *ts-kt*)
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-kt-split (string-right-trim (list (code-char 13)) line)))
          (when (and (equal (first f) "K") (= (length f) 17))
            (setq n (+ n 1))
            (setf (gethash (second f) *ts-kt*) (cddr f))))))
    n))

(defun ts-kt-first (x) (if (listp x) (first x) x))

;; Hoi Creo ve mot to rat cham, nen trong mot lan lam viec chi hoi moi thu 1 lan.
;; *ts-kt-nho*: nil = khong nho (Creo tu goi le); bang = dang mo bang dien hoac dang cap nhat
(defvar *ts-kt-nho* nil)
(defvar *ts-kt-san-co* nil)      ; cac gia tri da tinh cua to dang cap nhat
(defun ts-kt-1lan (khoa f)
  (if (null *ts-kt-nho*) (funcall f)
    (let ((v (gethash khoa *ts-kt-nho* :chua)))
      (when (eq v :chua)
        (setq v (funcall f))
        (setf (gethash khoa *ts-kt-nho*) v))
      v)))
(defun ts-kt-bang () (make-hash-table :test #'equal))

(defun ts-kt-owner (sheet)
  (if sheet (ts-kt-1lan (list :o (sd-am-inq-name sheet)) #'(lambda () (ts-kt-owner0 sheet))) nil))

;; so luong moi noi dung trong ca phien, dem 1 lan
(defun ts-kt-dem1 (o h)
  (when (or (sd-inq-part-p o) (sd-inq-assembly-p o))
    (setf (gethash (sd-inq-obj-contents-sysid o) h) (+ 1 (gethash (sd-inq-obj-contents-sysid o) h 0))))
  (unless (sd-inq-part-p o)
    (dolist (c (sd-inq-obj-children o))
      (when (or (sd-inq-part-p c) (sd-inq-assembly-p c) (sd-inq-container-p c)) (ts-kt-dem1 c h)))))
(defun ts-kt-day (o)             ; ma-3D cum tong cua chi tiet nay, nil neu chua danh so
  (let ((g (if (fboundp 'ts-tkc-doc) (ts-tkc-doc o "TKC_SO" :GOC) ""))) (if (equal g "") nil g)))
(defun ts-kt-tim (id o)
  (cond ((sd-inq-part-p o) nil)
        ((and (sd-inq-assembly-p o) (equal (sd-inq-obj-contents-sysid o) id)) o)
        (t (some #'(lambda (c) (if (or (sd-inq-assembly-p c) (sd-inq-container-p c)) (ts-kt-tim id c) nil)) (sd-inq-obj-children o)))))
;; so luong trong cum tong (giong bang BOM); chua danh so thi dem ca phien
(defun ts-kt-dem (id goc)
  (gethash id (ts-kt-1lan (list :dem goc)
                          #'(lambda () (let ((h (ts-kt-bang))) (ts-kt-dem1 (or (if goc (ts-kt-tim goc (sd-pathname-to-obj "/")) nil) (sd-pathname-to-obj "/")) h) h))) 0))

;; Chi tiet hoac cum 3D cua mot to: lay tu hinh chieu dau tien co lien ket
(defun ts-kt-owner0 (sheet)
  (let ((st nil) (owner nil) (vs nil) (vst nil))
    (when sheet
      (setq st (sd-am-inq-sheet sheet))
      (when st
        (dolist (v (sd-am-sheet-struct-views st))
          (unless owner
            (setq vst (sd-am-inq-view v))
            (setq vs (if vst (sd-am-view-struct-view-set vst) nil))
            (when vs
              (setq owner (ts-kt-first (sd-am-view-set-struct-owner
                                         (sd-am-inq-view-set vs)))))))
        (dolist (v (sd-am-sheet-struct-flats st))
          (unless owner
            (setq vst (sd-am-inq-view v))
            (when vst (setq owner (ts-kt-first (sd-am-view-struct-parts-3d vst))))))))
    ;; chua nap 3D thi Creo tra ve chuoi, khong phai doi tuong
    (if (or (null owner) (stringp owner)) nil owner)))

;; moi chi tiet, cum khac nhau co hinh chieu tren mot to; cai dau tien la ts-kt-owner
(defun ts-kt-cac (sheet)
  (let ((st nil) (l nil) (da nil) (vs nil) (vst nil) (o nil))
    (flet ((them (x) (when (and x (not (stringp x))
                                (not (member (sd-inq-obj-contents-sysid x) l :key #'sd-inq-obj-contents-sysid :test #'equal)))
                       (push x l))))
      (them (ts-kt-owner sheet))
      (setq st (if sheet (sd-am-inq-sheet sheet) nil))
      (when st
        (dolist (v (sd-am-sheet-struct-views st))
          (setq vst (sd-am-inq-view v))
          (setq vs (if vst (sd-am-view-struct-view-set vst) nil))
          (when (and vs (not (member vs da :test #'equal)))
            (push vs da)
            (setq o (sd-am-view-set-struct-owner (sd-am-inq-view-set vs)))
            (dolist (x (if (listp o) o (list o))) (them x))))
        (dolist (v (sd-am-sheet-struct-flats st))
          (setq vst (sd-am-inq-view v))
          (setq o (if vst (sd-am-view-struct-parts-3d vst) nil))
          (dolist (x (if (listp o) o (list o))) (them x)))))
    (nreverse l)))

(defun ts-kt-num (sheet)
  (or (parse-integer (format nil "~A" (sd-am-inq-name sheet)) :junk-allowed t) 0))

(defun ts-kt-bth-name-p (sheet)
  (search "BTH" (string-upcase (format nil "~A" (sd-am-inq-name sheet)))))

;; Khoa du lieu cua mot to. Cum han co gia cong lai co 2 ban ve: ban gia cong
;; (khoa goc) va ban tong han (khoa "...#BTH"). To co chu BTH trong ten la ban
;; tong han; neu khong to nao co chu BTH thi to so nho nhat la ban gia cong
;; (1010000), cac to con lai la ban tong han (1010001).
(defun ts-kt-key (sheet)
  (if sheet (ts-kt-1lan (list :k (sd-am-inq-name sheet)) #'(lambda () (ts-kt-key0 sheet))) nil))
(defun ts-kt-key0 (sheet)
  (let* ((owner (ts-kt-owner sheet)) (o nil) (bth nil) (same nil) (low nil)
         (id (if owner (sd-inq-obj-contents-sysid owner) nil)))
    (when id
      (setq bth (concatenate 'string id "#BTH"))
      (if (null (gethash bth *ts-kt*))
          id
        (progn
          (dolist (sh (sd-am-inq-all-sheets))
            (setq o (ts-kt-owner sh))
            (when (and o (equal (sd-inq-obj-contents-sysid o) id))
              (push sh same)))
          (setq same (nreverse same))
          (if (some #'ts-kt-bth-name-p same)
              (if (ts-kt-bth-name-p sheet) bth id)
            (progn
              (dolist (sh same)
                (when (or (null low) (< (ts-kt-num sh) (ts-kt-num low)))
                  (setq low sh)))
              (if (or (null low)
                      (equal (sd-am-inq-name sheet) (sd-am-inq-name low)))
                  id
                bth))))))))

;; ---- gia tri mot o: dien tay cho to > dien tay chung > tu dong
(defvar *ts-kt-muc* '("MAY" "TEN" "MA" "VL" "SL" "REV" "DNO" "TRE" "FIN" "DES" "CHK" "APP"))
(defun ts-kt-bv () (let ((d (sd-am-inq-drawing-no))) (if (stringp d) d "")))
(defun ts-kt-to-khoa (sheet) (or (ts-kt-key sheet) (format nil "to ~A" (sd-am-inq-name sheet))))
(defun ts-kt-co (v) (if (and (stringp v) (> (length v) 0)) v nil))
(defun ts-kt-tay (khoa muc) (ts-kt-co (gethash (list (ts-kt-bv) khoa muc) *ts-kt-tay*)))
;; muc chung (ten may, ten cum, ma, nguoi ky): rieng cua to neu co, khong thi cua ca ban ve
(defun ts-kt-chung (sheet muc)
  (or (if sheet (ts-kt-tay (ts-kt-to-khoa sheet) muc) nil) (ts-kt-tay "*" muc) (ts-kt-goc3 sheet muc)))
;; cum moi, chua ai dien khung ten: lay ma, ten cum da luu trong 3D luc Danh so 3D
(defun ts-kt-goc3 (sheet muc)
  (let ((m (cond ((equal muc "MACHUNG") :MA) ((equal muc "TENCUM") :TEN) (t nil))))
    (if (and m sheet (fboundp 'ts-bom-goc-cua))
        (let* ((o (ts-kt-owner sheet)) (g (if o (funcall 'ts-bom-goc-cua o) nil)))
          (if g (ts-kt-co (ts-tkc-doc g "TKC_GOC" m)) nil))
      nil)))
(defun ts-kt-app-o (sheet i)
  (let* ((key (ts-kt-key sheet)) (row (if key (gethash key *ts-kt*) nil))) (ts-kt-co (if row (nth i row) nil))))

;; duoi so theo so to: 1 -> "", 200 -> "-02", 1010200 -> "-01-02", 1010001 -> "-01(BTH)"
(defun ts-kt-duoi (sheet)
  (let* ((s (format nil "~A" (sd-am-inq-name sheet))) (n (ts-kt-num sheet)) (a 0) (b 0) (c 0))
    (cond ((<= n 1) "")
          ((and (= (length s) 7) (>= n 1000000) (< n 2000000))
           (setq a (mod (floor n 10000) 100) b (mod (floor n 100) 100) c (mod n 100))
           (cond ((and (= a 0) (= b 0) (= c 0)) "")
                 ((and (= b 0) (= c 1)) (format nil "-~2,'0D(BTH)" a))
                 ((= b 0) (format nil "-~2,'0D" a))
                 ((= c 0) (format nil "-~2,'0D-~2,'0D" a b))
                 (t (format nil "-~2,'0D-~2,'0D-~2,'0D" a b c))))
          ((and (< n 10000) (= (mod n 100) 0)) (format nil "-~2,'0D" (floor n 100)))
          (t (format nil "-~2,'0D" n)))))

(defun ts-kt-duoi-ten (d)        ; "-01-02" -> " 01 02", "-02(BTH)" -> " 02 (BTH)"
  (let ((p (position #\( d)) (s (substitute #\Space #\- d)))
    (if p (concatenate 'string (subseq s 0 p) " " (subseq s p)) s)))
(defun ts-kt-bo-r0 (v)           ; khung ten chi ghi ban sua tu R1 tro di
  (let ((n (length v)))
    (if (and (stringp v) (> n 3) (equal (subseq v (- n 3)) "-R0")) (subseq v 0 (- n 3)) v)))

(defun ts-kt-3d (owner i)        ; vat lieu, xu ly doc thang tu model
  (if (and owner (fboundp 'ts-mat) (sd-inq-part-p owner))
      (ts-kt-co (cond ((= i 3) (ts-mat owner)) ((= i 7) (ts-xl owner :NHIET)) (t (ts-xl owner :BEMAT))))
    ;; ban tong han: cum han xong la mot chi tiet hoan thien, gop tu cac chi tiet ben trong
    (if (and owner (fboundp 'ts-han-p) (funcall 'ts-han-p owner))
        (ts-kt-co (funcall 'ts-han-gop owner (cond ((= i 3) :vl) ((= i 7) :NHIET) (t :BEMAT))))
      nil)))
;; to phoi: chi tiet gia cong truoc han (Buoc 1), hoac ban tong han cua cum han roi con gia cong tiep. Chi ghi vat lieu, chua ghi xu ly
(defun ts-kt-phoi-p (sheet)
  (or (if (search "(BTH)" (ts-kt-duoi sheet)) t nil) (if (fboundp 'ts-buoc-phoi-p) (funcall 'ts-buoc-phoi-p sheet) nil)))

(defun ts-kt-cuoi-p (sheet)      ; to 19xxxxx: hang mua, to de cuoi, khong nam trong day so ban ve
  (let ((n (ts-kt-num sheet))) (and (>= n 1900000) (< n 2000000))))
(defun ts-kt-auto (sheet i)      ; nil neu khong co
  (let ((owner (ts-kt-owner sheet)) (ma (ts-kt-chung sheet "MACHUNG")) (cum (ts-kt-chung sheet "TENCUM"))
        (rev (if (= i 5) nil (ts-kt-gia sheet 5))))
    (cond ((and (= i 1) owner (fboundp 'ts-bom-kb) (ts-kt-co (ts-bom-kb owner :TEN))) ; ten rieng khai bao trong 3D
           (concatenate 'string (ts-bom-kb owner :TEN) (if (search "(BTH)" (ts-kt-duoi sheet)) " (BTH)" "")))
          ((and (member i '(1 6)) owner (ts-kt-cuoi-p sheet)) ; hang mua: ten cua chinh no, khong co Draw No
           (if (= i 6) nil (if (fboundp 'ts-bom-bo-duoi) (funcall 'ts-bom-bo-duoi (sd-inq-obj-basename owner)) (sd-inq-obj-basename owner))))
          ((= i 1) (cond (cum (concatenate 'string cum (ts-kt-duoi-ten (ts-kt-duoi sheet))))
                         ((ts-kt-app-o sheet 1))
                         (owner (sd-inq-obj-basename owner))))
          ((= i 3) (or (ts-kt-3d owner 3) (ts-kt-app-o sheet 3)))
          ((= i 4) (or (ts-kt-app-o sheet 4)
                       (if (and owner (fboundp 'sd-pathname-to-obj))
                           (let ((n (ts-kt-dem (sd-inq-obj-contents-sysid owner) (ts-kt-day owner))))
                             (if (> n 0) (format nil "~2,'0D" n) nil))
                         nil)))
          ((= i 6) (cond (ma (concatenate 'string ma (ts-kt-duoi sheet) (if (or (null rev) (equal rev "R0")) "" (concatenate 'string "-" rev))))
                         ((and rev (not (equal rev "R0")) (ts-kt-app-o sheet 2)) (concatenate 'string (ts-kt-app-o sheet 2) "-" rev))
                         (t (ts-kt-bo-r0 (ts-kt-app-o sheet 6)))))
          ((or (= i 7) (= i 8)) (cond ((ts-kt-phoi-p sheet) nil) ((and owner (fboundp 'ts-han-p) (funcall 'ts-han-p owner)) (ts-kt-3d owner i)) (t (or (ts-kt-app-o sheet i) (ts-kt-3d owner i)))))
          (t (ts-kt-app-o sheet i)))))

;; dong Buoc han thu i: dem thang tu 3D; chua nap 3D thi lay cau da ghi lan truoc
(defun ts-kt-buoc (sheet i)
  (let ((b (if (fboundp 'ts-buoc) (ts-kt-1lan (list :buoc (sd-am-inq-name sheet)) #'(lambda () (funcall 'ts-buoc sheet))) :khong)))
    (if (eq b :khong) (ts-kt-tay (format nil "to ~A" (sd-am-inq-name sheet)) (nth i '("B1" "B2" "B3")))
      (or (nth i b) " "))))
(defun ts-kt-gia (sheet i)
  (let ((muc (nth i *ts-kt-muc*)))
    (or (if (>= i 12) (ts-kt-buoc sheet (- i 12)) nil)
        (if muc (ts-kt-tay (ts-kt-to-khoa sheet) muc) nil)
        (if (and muc (/= i 5)) (ts-kt-tay "*" muc) nil)
        (ts-kt-auto sheet i))))

(defun ts-kt-get (i)
  (if *ts-kt-san-co* (nth i *ts-kt-san-co*)
    (let ((sh (sd-am-inq-curr-sheet))) (or (if sh (ts-kt-gia sh i) nil) "-"))))

;; Ten may: dien tay > ten ban ve trong Creo > ten may trong phan mem
;; dat viec cap nhat khung ten cho cac to; bao: ham goi khi xong ma khong co cua so tien trinh
;; Creo chi cap nhat o cua to dang mo, nen phai di lan luot tung to
(defun ts-kt-giay (t0) (/ (- (get-internal-real-time) t0) (* 1.0 internal-time-units-per-second)))
(defun ts-kt-cap1 (so)           ; mot to
  (let ((t0 (get-internal-real-time)) (a 0) (b 0) (l nil)
        (*ts-kt-nho* (or *ts-kt-nho* (ts-kt-bang))) (*ts-kt-san-co* nil))
    (unless (equal so (sd-am-inq-name (sd-am-inq-curr-sheet)))
      (sd-call-cmds (am_current_sheet so) :failure nil))
    (when (equal so (sd-am-inq-name (sd-am-inq-curr-sheet)))
      ;; to dang mo san thi khong co lenh chuyen to: dua Annotation ve dung to, neu khong chu ghi vao cho khac
      (ts-goi "SD-EXECUTE-ANNOTATOR-COMMAND" :cmd "EDIT_PART (DOCU_SHEET_PART_ID Docu_current_sheet)")
      (setq a (ts-kt-giay t0))
      (dotimes (i 15) (push (ts-kt-get i) l))
      (push (ts-kt-may20) l)
      (push (ts-kt-dc0) l)
      (setq l (nreverse l))
      (setq *ts-kt-san-co* l)
      (setq b (ts-kt-giay t0))
      (ts-kt-docu "DOCU-UPDATE-TR-GROUP" "TKC")
      (with-open-file (s (format nil "~A/nhat_ky_khung.txt" *ts-dir*) :direction :output :if-exists :append
                         :if-does-not-exist :create)
        (format s "dien to ~A: chuyen to ~,1F, tinh ~,1F, ghi o ~,1F giay~%" so a (- b a) (- (ts-kt-giay t0) b))))))
(defun ts-kt-cap (ds ve)         ; ds: ten cac to; ve: to dung lai sau cung
  (dolist (so ds) (ts-kt-cap1 so))
  (unless (or (null ve) (equal ve (sd-am-inq-name (sd-am-inq-curr-sheet))))
    (sd-call-cmds (am_current_sheet ve) :failure nil)))

;; dat viec cap nhat khung ten cho cac to; bao: ham goi khi xong ma khong co cua so tien trinh
(defun ts-kt-viec (ds ve bao)
  (ts-viec-dat "KHUNG" (mapcar #'(lambda (so) (cons (format nil "~A" so) so)) ds)
               #'(lambda (so) (ts-kt-cap (list so) so) nil)
               #'(lambda (kq huy cua)
                   (unless huy (ts-kt-cap nil ve))
                   (when (and bao (not cua)) (funcall bao (length kq))))))

(defun ts-kt-may2 () (if *ts-kt-san-co* (nth 15 *ts-kt-san-co*) (ts-kt-may20)))
(defun ts-kt-may20 ()
  (or (ts-kt-chung (sd-am-inq-curr-sheet) "MAY") (ts-kt-co (ts-kt-bv)) (ts-kt-get 0)))

(defun ts-kt-may () (ts-kt-get 0))
(defun ts-kt-ten () (ts-kt-get 1))
(defun ts-kt-ma  () (ts-kt-get 2))
(defun ts-kt-vl  () (ts-kt-get 3))
(defun ts-kt-sl  () (ts-kt-get 4))
(defun ts-kt-rev () (ts-kt-get 5))
(defun ts-kt-dno () (ts-kt-get 6))
(defun ts-kt-tre () (ts-kt-get 7))
(defun ts-kt-fin () (ts-kt-get 8))
;; Dong cong doan o goc ban ve: khong co thi de trong, khong ghi dau -
(defun ts-kt-step (i)
  (let ((v (ts-kt-get i))) (if (equal v "-") " " v)))
;; Nguoi ve, kiem, duyet: chua nhap thi de trong
(defun ts-kt-des () (ts-kt-step 9))
(defun ts-kt-chk () (ts-kt-step 10))
(defun ts-kt-app () (ts-kt-step 11))
(defun ts-kt-dc0 ()              ; ghi chu ban ve dung chung cua to dang mo
  (let ((sh (sd-am-inq-curr-sheet))) (or (if sh (ts-kt-tay (format nil "to ~A" (sd-am-inq-name sh)) "DC") nil) " ")))
(defun ts-kt-dc () (if *ts-kt-san-co* (nth 16 *ts-kt-san-co*) (ts-kt-dc0)))
(defun ts-kt-b1 () (ts-kt-step 12))
(defun ts-kt-b2 () (ts-kt-step 13))
(defun ts-kt-b3 () (ts-kt-step 14))

;; Goi lenh cua Annotation qua ten, de file van nap duoc khi module chua bat
(defun ts-kt-docu (name &rest args)
  (eval (cons (intern name "DOCU")
              (mapcar #'(lambda (a) (list 'quote a)) args))))

(defun ts-kt-register ()
  (ts-kt-docu "DOCU-UNREGISTER-TR-GROUP" "TKC")
  (ts-kt-docu "DOCU-REGISTER-TR-GROUP" "TKC" "SHEET")
  (dolist (x '(("MACHINE_NAME" ts-kt-may) ("MACHINE" ts-kt-may2) ("PART_NAME" ts-kt-ten)
               ("DRAW_NO" ts-kt-dno) ("DRAW_NO_WITHOUT_REV" ts-kt-ma)
               ("REV" ts-kt-rev) ("QTY" ts-kt-sl) ("MATERIAL" ts-kt-vl)
               ("TREATMENT" ts-kt-tre) ("FINISH" ts-kt-fin)
               ("DESIGNER" ts-kt-des) ("CHECK" ts-kt-chk) ("APPROVED" ts-kt-app)
               ("SHARED" ts-kt-dc) ("STEP_1" ts-kt-b1) ("STEP_2" ts-kt-b2) ("STEP_3" ts-kt-b3)
               ;; ten cu cua ban 0.9, giu de khung da gan van chay
               ("TEN_MAY" ts-kt-may) ("TEN_CHI_TIET" ts-kt-ten)
               ("MA_CHI_TIET" ts-kt-ma) ("VAT_LIEU" ts-kt-vl)
               ("SO_LUONG" ts-kt-sl) ("REVISION" ts-kt-rev)))
    (ts-kt-docu "DOCU-REGISTER-TR-TYPE" "TKC" (first x) "???" (second x))))

;; Dang ky mot lan trong moi phien Creo
(defun ts-kt-san ()
  (unless (equal (get 'ts-kt-register 'done) 14)
    (ts-kt-register)
    (setf (get 'ts-kt-register 'done) 14)))

;; Bao lai cho phan mem: to nao ve chi tiet nao
(defun ts-kt-report (updated)
  (let ((tab (string (code-char 9))))
    (with-open-file (s (format nil "~A/banve_~A.txt" *ts-dir* *ts-id*)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "B~A~A~%" tab (or (sd-am-inq-drawing-no) ""))
      (dolist (sh (sd-am-inq-all-sheets))
        (format s "T~A~A~A~A~%" tab (sd-am-inq-name sh) tab
                (or (ts-kt-key sh) "")))
      (unless updated (format s "KHAC~%"))
      (format s "HET~%"))))

;; Ban ve dang mo co dung la cua cum da chon khong: da so to phai co trong du lieu
(defun ts-kt-match-p ()
  (let ((yes 0) (no 0) (owner nil))
    (dolist (sh (sd-am-inq-all-sheets))
      (setq owner (ts-kt-owner sh))
      (when owner
        (if (gethash (sd-inq-obj-contents-sysid owner) *ts-kt*)
            (setq yes (+ yes 1))
          (setq no (+ no 1)))))
    (>= yes no)))

(unless (fboundp 'ts-viec-dat) (load "@DIR@/ts_viec.lsp"))

(cond (*ts-lib* nil)
      ((null *ts-id*)
       (sd-display-message "Hay dan lenh Lay du lieu cua TKC Design Tools vao Creo nay truoc."))
      ((not (and (find-package "DOCU") (fboundp 'sd-am-inq-all-sheets)))
       (sd-display-message "Hay bat module Annotation va mo ban ve truoc, roi dan lai lenh."))
      ((= (ts-kt-read) 0)
       (sd-display-message "Chua co du lieu khung ten cho Creo nay. Hay bam Luu trong TKC Design Tools."))
      (t
       (ts-kt-san)
       (if (ts-kt-match-p)
           (progn (ts-kt-report t)
                  ;; phan mem gui kem lenh ts_viec_tiep de chay viec nay
                  (when (sd-am-inq-curr-sheet)
                    (ts-kt-viec (mapcar #'sd-am-inq-name (sd-am-inq-all-sheets))
                                (sd-am-inq-name (sd-am-inq-curr-sheet)) nil)))
         (progn (ts-kt-report nil)
                (sd-display-message "Chua cap nhat: ban ve nay khong phai cua cum dang chon trong TKC Design Tools.")))))
