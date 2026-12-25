;; ts_khung_ten.lsp - Creo Elements/Direct Annotation 20.x
;; Dang ky nhom text reference "TKC" cho khung ten: TEN_MAY, TEN_CHI_TIET,
;; MA_CHI_TIET, VAT_LIEU, SO_LUONG, REVISION. Gia tri lay tu TKC Design Tools
;; theo chi tiet 3D cua to ban ve dang mo.
;; Khong sua model 3D. Chi cap nhat chu cua cac text reference nhom TKC.

(in-package :ts-tools)
(use-package :oli)

(defparameter *ts-dir* "@DIR@")
(defvar *ts-id* nil)
(defvar *ts-kt* (make-hash-table :test #'equal))

(defun ts-kt-split (line)
  (let ((out nil) (start 0) (pos nil) (tab (code-char 9)))
    (loop
      (setq pos (position tab line :start start))
      (push (subseq line start pos) out)
      (when (null pos) (return (nreverse out)))
      (setq start (+ pos 1)))))

;; K <tab> ma noi dung <tab> may <tab> ten <tab> ma <tab> vat lieu <tab> sl <tab> rev
(defun ts-kt-read ()
  (let ((file (format nil "~A/khung_~A.txt" *ts-dir* *ts-id*)) (line nil) (f nil) (n 0))
    (clrhash *ts-kt*)
    (when (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-kt-split (string-right-trim (list (code-char 13)) line)))
          (when (and (equal (first f) "K") (= (length f) 8))
            (setq n (+ n 1))
            (setf (gethash (second f) *ts-kt*) (cddr f))))))
    n))

(defun ts-kt-first (x) (if (listp x) (first x) x))

;; Chi tiet hoac cum 3D cua mot to: lay tu hinh chieu dau tien co lien ket
(defun ts-kt-owner (sheet)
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

(defun ts-kt-get (i)
  (let* ((owner (ts-kt-owner (sd-am-inq-curr-sheet)))
         (row (if owner (gethash (sd-inq-obj-contents-sysid owner) *ts-kt*) nil))
         (val (if row (nth i row) nil)))
    (if (and (stringp val) (> (length val) 0)) val "-")))

(defun ts-kt-may () (ts-kt-get 0))
(defun ts-kt-ten () (ts-kt-get 1))
(defun ts-kt-ma  () (ts-kt-get 2))
(defun ts-kt-vl  () (ts-kt-get 3))
(defun ts-kt-sl  () (ts-kt-get 4))
(defun ts-kt-rev () (ts-kt-get 5))

;; Goi lenh cua Annotation qua ten, de file van nap duoc khi module chua bat
(defun ts-kt-docu (name &rest args)
  (eval (cons (intern name "DOCU")
              (mapcar #'(lambda (a) (list 'quote a)) args))))

(defun ts-kt-register ()
  (ts-kt-docu "DOCU-REGISTER-TR-GROUP" "TKC" "SHEET")
  (dolist (x '(("TEN_MAY" ts-kt-may) ("TEN_CHI_TIET" ts-kt-ten)
               ("MA_CHI_TIET" ts-kt-ma) ("VAT_LIEU" ts-kt-vl)
               ("SO_LUONG" ts-kt-sl) ("REVISION" ts-kt-rev)))
    (ts-kt-docu "DOCU-REGISTER-TR-TYPE" "TKC" (first x) "???" (second x))))

;; Bao lai cho phan mem: to nao ve chi tiet nao
(defun ts-kt-report ()
  (let ((tab (string (code-char 9))) (owner nil))
    (with-open-file (s (format nil "~A/banve_~A.txt" *ts-dir* *ts-id*)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "B~A~A~%" tab (or (sd-am-inq-drawing-no) ""))
      (dolist (sh (sd-am-inq-all-sheets))
        (setq owner (ts-kt-owner sh))
        (format s "T~A~A~A~A~%" tab (sd-am-inq-name sh) tab
                (if owner (sd-inq-obj-contents-sysid owner) "")))
      (format s "HET~%"))))

(cond ((null *ts-id*)
       (sd-display-message "Hay dan lenh Lay du lieu cua TKC Design Tools vao Creo nay truoc."))
      ((not (and (find-package "DOCU") (fboundp 'sd-am-inq-all-sheets)))
       (sd-display-message "Hay bat module Annotation va mo ban ve truoc, roi dan lai lenh."))
      ((= (ts-kt-read) 0)
       (sd-display-message "Chua co du lieu khung ten cho Creo nay. Hay bam Luu trong TKC Design Tools."))
      (t
       (unless (get 'ts-kt-register 'done)
         (ts-kt-register)
         (setf (get 'ts-kt-register 'done) t))
       (ts-kt-docu "DOCU-UPDATE-TR-GROUP" "TKC")
       (ts-kt-report)))
