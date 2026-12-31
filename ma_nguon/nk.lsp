;; ts_nk.lsp - Nhat ky thay doi: chup tinh trang model ra file, phan mem so voi lan chup truoc. Chi doc, khong sua model.
(in-package :ts-tools)
(defvar *ts-b3-o* nil)
(defvar *ts-nk-ma* nil)          ; ma cua lan bam nut
(defvar *ts-nk-do* nil)          ; bang: ma-3D -> (the-tich dien-tich lan-do)
(defvar *ts-nk-lan* 0)
(defvar *ts-nk-ds* nil)
(defvar *ts-nk-hop* nil)         ; hop Dang lam noi dang mo
(defvar *ts-nk-sang* nil)        ; cac vat can lam noi
(defun ts-nk-loi (c) (let ((v (eval (list 'sd-call-cmds c :failure nil)))) (when (consp v) (setq v (first v))) (if (numberp v) v nil)))
(defun ts-nk-gon (v) (if (stringp v) (substitute #\Space (code-char 9) (substitute #\Space (code-char 10) v)) ""))
;; do hinh trong toi da giay; cai lau chua do thi do truoc
(defun ts-nk-do-het (ps giay)
  (unless *ts-nk-do* (setq *ts-nk-do* (make-hash-table :test #'equal)))
  (setq *ts-nk-lan* (+ *ts-nk-lan* 1))
  (let ((t0 (get-universal-time)) (l nil) (moi (make-hash-table :test #'equal)) (v nil) (a nil))
    (dolist (o ps) (push (cons (or (third (gethash (sd-inq-obj-contents-sysid o) *ts-nk-do*)) 0) o) l))
    (dolist (x (sort l #'(lambda (p q) (< (car p) (car q)))))
      (when (>= (- (get-universal-time) t0) giay) (return))
      (setq *ts-b3-o* (cdr x) v (ts-nk-loi '(get_vol_prop :for_part :part *ts-b3-o* :volume)) a (if v (ts-nk-loi '(get_vol_prop :for_part :part *ts-b3-o* :area)) nil))
      (setf (gethash (sd-inq-obj-contents-sysid (cdr x)) *ts-nk-do*) (list v a *ts-nk-lan*))
      (when (and v a) (setf (gethash (sd-inq-obj-contents-sysid (cdr x)) moi) (list v a))))
    (setq *ts-b3-o* nil)
    moi))
;; H gio kieu ; M ma ten (cum tren cung) ; I ma P/A ten vl nhiet bemat loai ten-rieng so goc ma-cum the-tich dien-tich ; C cha con|con...
(defun ts-nk-chup (kieu giay)    ; tra ve so chi tiet, cum da ghi
  (let* ((tab (code-char 9)) (roi (make-hash-table :test #'equal)) (goc (ts-con (sd-pathname-to-obj "/"))) (tren (or (remove-if #'sd-inq-part-p goc) goc)) (ds nil) (do1 nil)
         (gio (get-universal-time)) (f (format nil "@DIR@/nk_cho_~D_~D.tam" gio (mod (get-internal-real-time) 100000))))
    (labels ((di (o) (let ((id (sd-inq-obj-contents-sysid o)))
                       (unless (gethash id roi) (setf (gethash id roi) t) (push o ds) (unless (sd-inq-part-p o) (dolist (k (ts-con o)) (di k)))))))
      (dolist (o tren) (di o)))
    (setq ds (nreverse ds))
    (if (null ds) 0
      (progn
        (setq do1 (ts-nk-do-het (if (> giay 0) (remove-if-not #'sd-inq-part-p ds) nil) giay))
        (with-open-file (s f :direction :output :if-exists :supersede :if-does-not-exist :create :external-format :utf-8)
          (format s "H~A~D~A~A~%" tab gio tab kieu)
          (dolist (o tren) (format s "M~A~A~A~A~%" tab (sd-inq-obj-contents-sysid o) tab (ts-nk-gon (sd-inq-obj-basename o))))
          (dolist (o ds)
            (let* ((id (sd-inq-obj-contents-sysid o)) (p (sd-inq-part-p o)) (v (gethash id do1)))
              (format s "I~{~A~A~}~%"
                      (mapcan #'(lambda (x) (list tab x))
                              (list id (if p "P" "A") (ts-nk-gon (sd-inq-obj-basename o)) (if p (ts-nk-gon (ts-mat o)) "") (if p (ts-nk-gon (ts-xl o :NHIET)) "") (if p (ts-nk-gon (ts-xl o :BEMAT)) "")
                                    (if p (ts-tkc-doc o "TKC_BOM" :LOAI) (ts-cum-loai o)) (ts-nk-gon (ts-tkc-doc o "TKC_BOMG" :TEN)) (ts-tkc-doc o "TKC_SO" :SO) (ts-tkc-doc o "TKC_SO" :GOC) (if p "" (ts-tkc-doc o "TKC_GOC" :MA))
                                    (if v (format nil "~,3F" (coerce (first v) 'double-float)) "") (if v (format nil "~,3F" (coerce (second v) 'double-float)) ""))))
              (unless p (format s "C~A~A~A~{~A~^|~}~%" tab id tab (mapcar #'sd-inq-obj-contents-sysid (ts-con o))))))
          (format s "HET~%"))
        ;; doi ten sau khi ghi xong, de phan mem khong doc phai file dang ghi
        (rename-file f (concatenate 'string (subseq f 0 (- (length f) 4)) ".txt"))
        (length ds)))))

(defun ts-nk-mo ()               ; nut bam: chup roi mo cua so
  (let ((exe (ts-doc-dong "@DIR@/tkc_exe.txt")))
    (setq *ts-nk-ma* (format nil "~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
    (with-open-file (s "@DIR@/nk_phien.txt" :direction :output :if-exists :supersede :if-does-not-exist :create) (format s "~A~%" *ts-nk-ma*))
    (ts-nk-chup "NUT" 15)
    (if (or (null exe) (equal exe "") (null (probe-file exe)))
        (ts-bao (ts-vn "Không tìm thấy TKC Design Tools. Hãy mở phần mềm một lần rồi bấm lại."))
      (ts-goi "SD-SHELL-EXECUTE" "open" exe "nhat_ky" nil 5))))
(sd-defdialog 'ts_nhat_ky :dialog-title (ts-vn "TKC Nhật ký thay đổi") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để mở nhật ký"))) :ok-action '(ts-nk-mo))
;; phan mem bam Cap nhat tu Creo
(defun ts-nk-lai () (ts-goi "SD-PUT-BUFFER" "ts_nk_lai"))
(sd-defdialog 'ts_nk_lai :dialog-title (ts-vn "TKC Nhật ký thay đổi") :toolbox-button nil
  :variables `((INFO :title ,(ts-vn "Bấm OK để chụp lại"))) :after-initialization '(ts-goi "SD-PUT-BUFFER" "complete") :ok-action '(ts-nk-chup "NUT" 15))

;; phan mem bam mot dong: lam noi moi ban cua chi tiet do tren 3D
(defun ts-nk-tim (id o)
  (append (if (equal (sd-inq-obj-contents-sysid o) id) (list o) nil) (if (sd-inq-part-p o) nil (mapcan #'(lambda (k) (ts-nk-tim id k)) (ts-con o)))))
(defun ts-nk-noi ()
  (let ((id (ts-doc-dong "@DIR@/nk_sang.txt")))
    (setq *ts-nk-sang* (if id (mapcan #'(lambda (k) (ts-nk-tim id k)) (ts-con (sd-pathname-to-obj "/"))) nil))
    (cond (*ts-nk-sang* (ts-goi "SD-PUT-BUFFER" "ts_nk_noi"))
      (t (when *ts-nk-hop* (ts-goi "SD-PUT-BUFFER" "cancel")) (unless (equal id "TAT") (ts-goi "SD-DISPLAY-MESSAGE" (ts-vn "Chi tiết này không có trong model đang mở.")))))))
(sd-defdialog 'ts_nk_noi :dialog-title (ts-vn "TKC Đang làm nổi") :toolbox-button nil
  :variables
  `((VAT :value-type :part-assembly :multiple-items t :modifies nil :initial-optional t :initial-value *ts-nk-sang*
         :persistent-highlight t :color 16711935 :title ,(ts-vn "Đang làm nổi"))
    (INFO :title ,(ts-vn "Bấm OK để tắt")))
  :after-initialization '(setq *ts-nk-hop* t) :cancel-action '(setq *ts-nk-hop* nil)
  :ok-action '(setq *ts-nk-sang* nil *ts-nk-hop* nil))
(push :nk *ts-them*)
