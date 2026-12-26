;; ts_xuat.lsp - Creo Elements/Direct Modeling + Annotation 20.x
;; Xuat STEP tung chi tiet va DXF tung to ban ve cua cum da chon trong
;; TKC Design Tools. KHONG sua, KHONG luu model hay ban ve.
;; File duoc ghi tam vao thu muc xuat_<phien>, phan mem se dat ten va chuyen di.

(in-package :ts-tools)
(use-package :oli)

(defparameter *ts-dir* "@DIR@")
(defvar *ts-id* nil)
(defvar *ts-lib* nil)
(defvar *ts-kt* (make-hash-table :test #'equal))
(defvar *ts-o* nil)
(defvar *ts-f* nil)

;; Muon cac ham tim chi tiet cua to ban ve, khong cap nhat khung ten
(let ((*ts-lib* t)) (load (format nil "~A/ts_khung_ten.lsp" *ts-dir*)))

;; S = STEP, D = DXF, K = khoa cua cum. Tra ve (step dxf khoa so-step so-dxf), nil neu chua du
(defun ts-xu-read ()
  (let ((file (format nil "~A/xuat_~A.txt" *ts-dir* *ts-id*)) (line nil) (f nil) (done nil)
        (st (make-hash-table :test #'equal)) (dx (make-hash-table :test #'equal))
        (ks (make-hash-table :test #'equal)))
    (when (and *ts-id* (probe-file file))
      (with-open-file (s file :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-kt-split (string-right-trim (list (code-char 13)) line)))
          (cond ((equal (first f) "HET") (setq done t))
                ((equal (first f) "K") (setf (gethash (second f) ks) t))
                ((equal (first f) "S") (setf (gethash (second f) st) (third f)))
                ((equal (first f) "D") (setf (gethash (second f) dx) (third f)))))))
    (if done (list st dx ks) nil)))

(defun ts-xu-path (name ext)
  (format nil "~A/xuat_~A/~A.~A" *ts-dir* *ts-id* name ext))

(defun ts-xu-collect (obj want seen)
  (let ((id (sd-inq-obj-contents-sysid obj)))
    (when (and (gethash id want) (null (gethash id seen)))
      (setf (gethash id seen) obj)))
  (unless (sd-inq-part-p obj)
    (dolist (c (sd-inq-obj-children obj))
      (when (ts-keep-p c) (ts-xu-collect c want seen)))))

(defun ts-xu-module ()
  (or (not (fboundp 'sd-module-active-p))
      (sd-module-active-p "STEP")
      (and (fboundp 'sd-module-activate) (sd-module-activate "STEP"))))

;; Tim ten lenh luc chay, sau khi module da bat, de khong tao ten trung voi lenh cua Creo
(defun ts-xu-call (name args)
  (eval (list 'sd-call-cmds (cons (intern name (find-package "TS-TOOLS")) args)
              :failure nil)))

(defun ts-xu-step ()
  (ts-xu-call "STEP_EXPORT" '(:select *ts-o* :filename *ts-f* :overwrite)))

(defun ts-xu-dxf ()
  (ts-xu-call "AM_SAVE_SHEET_DXF" '(:sheet *ts-o* :filename *ts-f* :overwrite :yes)))

(defun ts-xu-run (with-step with-dxf)
  (let ((job (ts-xu-read)) (seen (make-hash-table :test #'equal)) (n (make-hash-table :test #'equal))
        (res nil) (tab (string (code-char 9))) (key nil) (name nil) (k 0))
    (when job
      ;; --- STEP
      (when (and with-step (> (hash-table-count (first job)) 0))
        (if (not (ts-xu-module))
            (push (list "M" "STEP" "") res)
          (progn
            (dolist (o (ts-roots)) (ts-xu-collect o (first job) seen))
            (maphash #'(lambda (id o)
                         (setq name (gethash id (first job)))
                         (setq *ts-o* o)
                         (setq *ts-f* (ts-xu-path name "stp"))
                         (ts-xu-step)
                         (push (list "S" name (if (probe-file *ts-f*) "OK" "LOI")) res))
                     seen))))
      ;; --- DXF
      (when (and with-dxf (> (hash-table-count (second job)) 0))
        (if (not (and (find-package "DOCU") (fboundp 'sd-am-inq-all-sheets)
                      (sd-am-inq-all-sheets)))
            (push (list "M" "DXF" "") res)
          (let ((*ts-kt* (third job)))
            (dolist (sh (sd-am-inq-all-sheets))
              (setq key (ts-kt-key sh))
              (setq name (if key (gethash key (second job)) nil))
              (when name
                ;; mot chi tiet ve nhieu to: d001, d001_2, d001_3
                (setq k (+ 1 (or (gethash name n) 0)))
                (setf (gethash name n) k)
                (when (> k 1) (setq name (format nil "~A_~D" name k)))
                (setq *ts-o* sh)
                (setq *ts-f* (ts-xu-path name "dxf"))
                (ts-xu-dxf)
                (push (list "D" name (if (or (probe-file *ts-f*)
                                             (probe-file (concatenate 'string *ts-f* ".dxf")))
                                         "OK" "LOI")
                            (sd-am-inq-name sh))
                      res))))))
      (setq *ts-o* nil)
      (with-open-file (s (format nil "~A/kqxuat_~A.txt" *ts-dir* *ts-id*)
                         :direction :output :if-exists :supersede
                         :if-does-not-exist :create :external-format :utf-8)
        (dolist (x (reverse res))
          (format s "~A~A~A~A~A~A~A~%" (first x) tab (second x) tab (third x) tab (or (fourth x) "")))
        (format s "HET~%")))))

(defun ts-xu-title ()
  (let ((job (ts-xu-read)))
    (if job (format nil "STEP: ~D, DXF: ~D" (hash-table-count (first job))
                    (hash-table-count (second job)))
      "Khong co viec cho Creo nay")))

(sd-defdialog 'ts_xuat
  :dialog-title "TKC Xuat STEP DXF"
  :toolbox-button t
  :variables
  `((INFO :title ,(ts-xu-title))
    (XSTEP :value-type :boolean :title "Xuat STEP" :initial-value t)
    (XDXF :value-type :boolean :title "Xuat DXF" :initial-value t))
  :ok-action
  '(ts-xu-run xstep xdxf))
