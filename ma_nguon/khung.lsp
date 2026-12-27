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
(defun ts-kt-read ()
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

(defun ts-kt-num (sheet)
  (or (parse-integer (format nil "~A" (sd-am-inq-name sheet)) :junk-allowed t) 0))

(defun ts-kt-bth-name-p (sheet)
  (search "BTH" (string-upcase (format nil "~A" (sd-am-inq-name sheet)))))

;; Khoa du lieu cua mot to. Cum han co gia cong lai co 2 ban ve: ban gia cong
;; (khoa goc) va ban tong han (khoa "...#BTH"). To co chu BTH trong ten la ban
;; tong han; neu khong to nao co chu BTH thi to so nho nhat la ban gia cong
;; (1010000), cac to con lai la ban tong han (1010001).
(defun ts-kt-key (sheet)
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

(defun ts-kt-get (i)
  (let* ((key (ts-kt-key (sd-am-inq-curr-sheet)))
         (row (if key (gethash key *ts-kt*) nil))
         (val (if row (nth i row) nil)))
    (if (and (stringp val) (> (length val) 0)) val "-")))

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
  (dolist (x '(("MACHINE_NAME" ts-kt-may) ("PART_NAME" ts-kt-ten)
               ("DRAW_NO" ts-kt-dno) ("DRAW_NO_WITHOUT_REV" ts-kt-ma)
               ("REV" ts-kt-rev) ("QTY" ts-kt-sl) ("MATERIAL" ts-kt-vl)
               ("TREATMENT" ts-kt-tre) ("FINISH" ts-kt-fin)
               ("DESIGNER" ts-kt-des) ("CHECK" ts-kt-chk) ("APPROVED" ts-kt-app)
               ("STEP_1" ts-kt-b1) ("STEP_2" ts-kt-b2) ("STEP_3" ts-kt-b3)
               ;; ten cu cua ban 0.9, giu de khung da gan van chay
               ("TEN_MAY" ts-kt-may) ("TEN_CHI_TIET" ts-kt-ten)
               ("MA_CHI_TIET" ts-kt-ma) ("VAT_LIEU" ts-kt-vl)
               ("SO_LUONG" ts-kt-sl) ("REVISION" ts-kt-rev)))
    (ts-kt-docu "DOCU-REGISTER-TR-TYPE" "TKC" (first x) "???" (second x))))

;; Dang ky mot lan trong moi phien Creo
(defun ts-kt-san ()
  (unless (equal (get 'ts-kt-register 'done) 12)
    (ts-kt-register)
    (setf (get 'ts-kt-register 'done) 12)))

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
           (progn (ts-kt-docu "DOCU-UPDATE-TR-GROUP" "TKC")
                  (ts-kt-report t))
         (progn (ts-kt-report nil)
                (sd-display-message "Chua cap nhat: ban ve nay khong phai cua cum dang chon trong TKC Design Tools.")))))
