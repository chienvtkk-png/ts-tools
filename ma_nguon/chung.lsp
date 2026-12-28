;; ts_chung.lsp - cac ham ghi vat lieu dung chung. Chi dinh nghia ham, khong tu chay gi.

(in-package :ts-tools)
(use-package :oli)

;; Ten vat lieu dang gan, "" neu chua co (giong trong ts_doc_cum.lsp)
(defun ts-mat (p)
  (let ((m (sd-inq-item-attribute p "WERKSTOFF" :WERKSTOFF :attachment :contents)))
    (unless (stringp m)
      (setq m (sd-inq-item-attribute p "WERKSTOFF" :WERKSTOFF :attachment :instance)))
    (if (stringp m) m "")))

;; Dat ty trong goc roi doc lai. Neu don vi cua phien khac g/mm thi tu bu ty le.
(defun ts-set-dens (p e9)
  (let* ((want (/ (coerce e9 'double-float) 1000000000)) (val want) (got nil) (ok nil))
    (dotimes (i 2)
      (unless ok
        (sd-call-cmds (set_part_base_density :parts p :dens val) :failure nil)
        (setq got (sd-inq-part-density p :contents))
        (cond ((and (numberp got) (< (abs (- got want)) (* want 0.001))) (setq ok t))
              ((and (numberp got) (> got 0)) (setq val (* val (/ want got)))))))
    ;; ty trong rieng cua ban the hien (neu co) se che ty trong goc
    (when (and ok (numberp (sd-inq-part-density p :instance)))
      (sd-call-cmds (set_part_inst_density :parts p :dens val) :failure nil))
    ok))

;; Go vat lieu khoi chi tiet. Ty trong giu nguyen.
(defun ts-del-mat (p)
  (dolist (at '(:contents :instance))
    (when (sd-inq-item-attribute p "WERKSTOFF" :values :attachment at)
      (sd-detach-item-attribute p "WERKSTOFF" :attachment at)))
  (equal (ts-mat p) ""))

(defun ts-set-mat (p mat)
  (if (sd-inq-item-attribute p "WERKSTOFF" :values :attachment :contents)
      (sd-mod-item-attribute p "WERKSTOFF" :attachment :contents
                             :values (list :WERKSTOFF mat))
    (sd-attach-item-attribute p "WERKSTOFF" :attachment :contents
                              :values (list :WERKSTOFF mat)))
  (equal (ts-mat p) mat))

;; Xu ly vat lieu (:NHIET) va xu ly be mat (:BEMAT), luu cung model. "" neu chua co
(defun ts-xl (p i)
  (let ((m (sd-inq-item-attribute p "TKC_XULY" i :attachment :contents)))
    (if (stringp m) m "")))

;; nil = giu nguyen, "" = xoa
(defun ts-set-xl (p nhiet bemat)
  (let ((a (or nhiet (ts-xl p :NHIET))) (b (or bemat (ts-xl p :BEMAT)))
        (co (sd-inq-item-attribute p "TKC_XULY" :values :attachment :contents)))
    (cond ((and (equal a "") (equal b ""))
           (when co (sd-detach-item-attribute p "TKC_XULY" :attachment :contents)))
          (co (sd-mod-item-attribute p "TKC_XULY" :attachment :contents
                                     :values (list :NHIET a :BEMAT b)))
          (t (sd-attach-item-attribute p "TKC_XULY" :attachment :contents
                                       :filing '(:sd-file)
                                       :values (list :NHIET a :BEMAT b))))
    (and (equal (ts-xl p :NHIET) a) (equal (ts-xl p :BEMAT) b))))

;; Loai cum, luu cung model tren cum: "L" lap rap, "H" chi han, "G" han roi gia cong, "" chua chon
(defun ts-cum-loai (o)
  (let ((m (sd-inq-item-attribute o "TKC_CUM" :LOAI :attachment :contents)))
    (if (stringp m) m "")))
(defun ts-set-cum (o loai)
  (let ((co (sd-inq-item-attribute o "TKC_CUM" :values :attachment :contents)))
    (cond ((sd-inq-obj-contents-read-only-p o) nil)
          ((equal loai "") (when co (sd-detach-item-attribute o "TKC_CUM" :attachment :contents)))
          (co (sd-mod-item-attribute o "TKC_CUM" :attachment :contents :values (list :LOAI loai)))
          (t (sd-attach-item-attribute o "TKC_CUM" :attachment :contents
                                       :filing '(:sd-file) :values (list :LOAI loai))))
    (equal (ts-cum-loai o) loai)))

;; Thuoc tinh nhieu o cua TKC, luu cung model. TKC_SO: so ban ve va cum tong da danh so; TKC_GOC: ma va ten cua cum tong
(defun ts-tkc-doc (o ten muc)
  (let ((m (sd-inq-item-attribute o ten muc :attachment :contents))) (if (stringp m) m "")))
;; loai GC, KC, MN luu cung model, giu nguyen dau "bo khoi BOM"
(defun ts-loai-model (o loai)
  (ts-tkc-ghi o "TKC_BOM" :LOAI (if (equal loai "TU") "" loai) :BO (ts-tkc-doc o "TKC_BOM" :BO)))
(defun ts-tkc-ghi (o ten a va b vb)
  (cond ((and (equal (ts-tkc-doc o ten a) va) (equal (ts-tkc-doc o ten b) vb)) t)
        ((sd-inq-obj-contents-read-only-p o) nil)
        (t
         (if (sd-inq-item-attribute o ten :values :attachment :contents)
             (sd-mod-item-attribute o ten :attachment :contents :values (list a va b vb))
           (sd-attach-item-attribute o ten :attachment :contents :filing '(:sd-file) :values (list a va b vb)))
         (and (equal (ts-tkc-doc o ten a) va) (equal (ts-tkc-doc o ten b) vb)))))
