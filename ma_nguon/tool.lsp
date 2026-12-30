;; ts_doc_cum.lsp - Creo Elements/Direct Modeling 20.x
;; CHI DOC cay cau truc: khong sua, khong xoa, khong luu model.
;; Moi phien Creo ghi 1 file van ban rieng vao thu muc cong cu.
;; Dan lai lenh nay de cap nhat du lieu cua phien do.

(in-package :ts-tools)
(use-package :oli)

(defparameter *ts-dir* "@DIR@")
(defparameter *ts-tab* (string (code-char 9)))
(defvar *ts-id* nil)            ; ma rieng cua phien Creo nay

(defun ts-file (id) (format nil "~A/phien_~A.txt" *ts-dir* id))

(defun ts-new-id ()
  (let ((n 0) (id nil))
    (loop
      (setq id (format nil "~D_~D" (get-universal-time) n))
      (unless (probe-file (ts-file id)) (return id))
      (setq n (+ n 1)))))

(defun ts-keep-p (o)
  (or (sd-inq-part-p o) (sd-inq-assembly-p o) (sd-inq-container-p o)))

;; Cac doi tuong cap cao nhat trong phien
(defun ts-roots ()
  (let ((root (sd-pathname-to-obj "/")))
    (if root (remove-if-not #'ts-keep-p (sd-inq-obj-children root)) nil)))

;; Ten vat lieu dang gan (cung thuoc tinh ma Part Library dung), "" neu chua co
(defun ts-mat (p)
  (let ((m (sd-inq-item-attribute p "WERKSTOFF" :WERKSTOFF :attachment :contents)))
    (unless (stringp m)
      (setq m (sd-inq-item-attribute p "WERKSTOFF" :WERKSTOFF :attachment :instance)))
    (if (stringp m) m "")))

;; Ty trong goc, tinh theo 1e-9 g/mm3; 0 neu chua dat
(defun ts-dens (p)
  (let ((d (sd-inq-part-density p :contents)))
    (if (numberp d) (round (* d 1000000000)) 0)))

;; Loai chi tiet: F = chi co mat (surface), W = chi co day, E = rong, S = khoi dac
(defun ts-is (fn o) (and (fboundp fn) (funcall fn o)))
(defun ts-kind (p)
  (cond ((ts-is 'sd-inq-face-part-p p) "F")
        ((ts-is 'sd-inq-wire-part-p p) "W")
        ((ts-is 'sd-inq-empty-part-p p) "E")
        (t "S")))

;; Xu ly vat lieu, xu ly be mat (giong trong ts_chung.lsp)
(defun ts-xl (p i)
  (let ((m (sd-inq-item-attribute p "TKC_XULY" i :attachment :contents)))
    (if (stringp m) m "")))

;; "1" neu la hang tu lam: da danh so ban ve hoac da khai bao Gia cong, Ket cau. Nam trong cum .stp thi cum do khong duoc gom thanh hang mua
(defun ts-lam (p)
  (let ((s (sd-inq-item-attribute p "TKC_SO" :SO :attachment :contents)) (l (sd-inq-item-attribute p "TKC_BOM" :LOAI :attachment :contents)))
    (if (or (member l '("GC" "KC") :test #'equal) (and (stringp s) (> (length s) 0) (not (member l '("MN" "SP") :test #'equal)))) "1" "")))

;; So ban ve va ma, ten cum tong da danh so ben 3D
(defun ts-dmp-tt (o ten muc)
  (let ((m (sd-inq-item-attribute o ten muc :attachment :contents))) (if (stringp m) (substitute #\Space #\Tab m) "")))

;; Moi dong: A/P <tab> cap <tab> ten <tab> ma noi dung
;; [<tab> vat lieu <tab> ty trong <tab> loai <tab> xu ly vat lieu <tab> xu ly be mat <tab> tu lam]
(defun ts-dump (s obj depth)
  (if (sd-inq-part-p obj)
      (format s "P~A~D~A~A~A~A~A~A~A~D~A~A~A~A~A~A~A~A~A~A~%" *ts-tab* depth *ts-tab*
              (sd-inq-obj-basename obj) *ts-tab* (sd-inq-obj-contents-sysid obj)
              *ts-tab* (ts-mat obj) *ts-tab* (ts-dens obj)
              *ts-tab* (ts-kind obj)
              *ts-tab* (ts-xl obj :NHIET) *ts-tab* (ts-xl obj :BEMAT) *ts-tab* (ts-lam obj) *ts-tab* (ts-dmp-tt obj "TKC_SO" :SO))
    (progn
      (format s "A~A~D~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~%" *ts-tab* depth *ts-tab*
              (sd-inq-obj-basename obj) *ts-tab* (sd-inq-obj-contents-sysid obj)
              *ts-tab* *ts-tab* *ts-tab* *ts-tab* *ts-tab* *ts-tab* *ts-tab* (ts-dmp-tt obj "TKC_SO" :SO)
              *ts-tab* (ts-dmp-tt obj "TKC_GOC" :MA) *ts-tab* (ts-dmp-tt obj "TKC_GOC" :TEN))
      (dolist (child (sd-inq-obj-children obj))
        (when (ts-keep-p child)
          (ts-dump s child (+ depth 1)))))))

(defun ts-send ()
  (let ((objs (ts-roots)))
    (unless *ts-id* (setq *ts-id* (ts-new-id)))
    (with-open-file (s (ts-file *ts-id*)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create
                       :external-format :utf-8)   ; giu dung chu tieng Viet
      (dolist (o objs) (ts-dump s o 0))
      (format s "HET~%"))
    (length objs)))

(ts-send)

;; Phan mem vua cap nhat ma Creo van mo: nap ban moi, khong can tat Creo.
;; Tab chua tao duoc luc mo Creo thi tao lai.
(defvar *ts-ban* nil)
(when (fboundp 'ts-tab-tao)
  (if (and (not (equal *ts-ban* "@BAN@")) (probe-file "@DIR@/ts_tab.lsp"))
      (load "@DIR@/ts_tab.lsp")
    (ts-tab-tao)))
