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

;; --- Ren khai bao trong 3D. Chi doc.
;; Vai ham cua Creo khong duoc cong khai trong goi OLI, nen tim theo ten
(defun ts-xu-fn (name)
  (let ((y (find-symbol name "OLI"))) (if (and y (fboundp y)) y nil)))
(defun ts-xu-do (name &rest args)
  (let ((f (ts-xu-fn name))) (if f (apply f args) nil)))
(defun ts-xu-n (x) (if (numberp x) (format nil "~,5F" (coerce x 'double-float)) ""))
(defun ts-xu-pt (p)
  (let ((tab (string (code-char 9))))
    (if (and p (ts-xu-fn "GPNT3D_X"))
        (format nil "~A~A~A~A~A" (ts-xu-n (ts-xu-do "GPNT3D_X" p)) tab
                (ts-xu-n (ts-xu-do "GPNT3D_Y" p)) tab (ts-xu-n (ts-xu-do "GPNT3D_Z" p)))
      (format nil "~A~A" tab tab))))

(defun ts-xu-faces ()
  (let ((l (sd-call-cmds (get_selection :focus_type *sd-cylinder-seltype*
                                        :select :selected_part *ts-o* :all_3d)
                         :failure nil)))
    (if (listp l) l (list l))))

(defun ts-xu-ren (parts)
  (let ((tab (string (code-char 9))) (th nil) (lo nil) (gl nil))
    (with-open-file (s (format nil "~A/renxuat_~A.txt" *ts-dir* *ts-id*)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (dolist (x parts)
        (setq *ts-o* (second x))
        (dolist (f (ts-xu-faces))
          (setq th (ts-xu-do "SD-INQ-THREAD" f))
          (when th
            (setq lo (ts-xu-do "SD-INQ-GEO-PROPS" f :dest-space :local))
            (setq gl (ts-xu-do "SD-INQ-GEO-PROPS" f :dest-space :global))
            (when lo
              (format s "R~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~A~%" tab (first x)
                      tab (getf th :thread-type) tab (ts-xu-n (getf th :nominal-diameter))
                      tab (ts-xu-n (getf th :core-diameter)) tab (ts-xu-n (getf th :pitch))
                      tab (or (getf th :nominal-diameter-inch) (getf th :thread-name) "")
                      tab (ts-xu-n (ts-xu-do "SD-CYLINDER-RADIUS" lo))
                      tab (ts-xu-pt (ts-xu-do "SD-CYLINDER-CENTER" lo))
                      tab (ts-xu-pt (if gl (ts-xu-do "SD-CYLINDER-CENTER" gl) nil)))))))
      (format s "HET~%"))
    (setq *ts-o* nil)))

(defvar *ts-xu-res* nil)
(defvar *ts-xu-parts* nil)
(defvar *ts-xu-ren-p* nil)

;; muc: ("S" ten-file vat) hoac ("D" ten-file to)
(defun ts-xu-muc (m)
  (let ((name (second m)) (o (third m)) (ok nil))
    (setq *ts-o* o)
    (cond ((equal (first m) "S")
           (setq *ts-f* (ts-xu-path name "stp"))
           (ts-xu-step)
           (when (sd-inq-part-p o) (push (list name o) *ts-xu-parts*))
           (setq ok (probe-file *ts-f*))
           (push (list "S" name (if ok "OK" "LOI")) *ts-xu-res*))
          (t
           (setq *ts-f* (ts-xu-path name "dxf"))
           (ts-xu-dxf)
           (setq ok (or (probe-file *ts-f*) (probe-file (concatenate 'string *ts-f* ".dxf"))))
           (push (list "D" name (if ok "OK" "LOI") (sd-am-inq-name o)) *ts-xu-res*)))
    (if ok nil "LOI")))

(defun ts-xu-xong ()
  (let ((tab (string (code-char 9))))
    (setq *ts-o* nil)
    (with-open-file (s (format nil "~A/kqxuat_~A.txt" *ts-dir* *ts-id*)
                       :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (dolist (x (reverse *ts-xu-res*))
        (format s "~A~A~A~A~A~A~A~%" (first x) tab (second x) tab (third x) tab (or (fourth x) "")))
      (format s "HET~%"))
    ;; doc ren sau cung: neu loi o day thi cac file da xuat van dung duoc
    (when (and *ts-xu-parts* (ts-xu-fn "SD-INQ-THREAD")) (ts-xu-ren *ts-xu-parts*))))

(defun ts-xu-run (with-step with-dxf)
  (let ((job (ts-xu-read)) (seen (make-hash-table :test #'equal)) (n (make-hash-table :test #'equal))
        (ds nil) (key nil) (name nil) (k 0))
    (when job
      (setq *ts-xu-res* nil *ts-xu-parts* nil)
      ;; --- STEP
      (when (and with-step (> (hash-table-count (first job)) 0))
        (if (not (ts-xu-module))
            (push (list "M" "STEP" "") *ts-xu-res*)
          (progn
            (dolist (o (ts-roots)) (ts-xu-collect o (first job) seen))
            (maphash #'(lambda (id o)
                         (push (cons (format nil "STEP  ~A" (sd-inq-obj-basename o))
                                     (list "S" (gethash id (first job)) o)) ds))
                     seen))))
      ;; --- DXF
      (when (and with-dxf (> (hash-table-count (second job)) 0))
        (if (not (and (find-package "DOCU") (fboundp 'sd-am-inq-all-sheets)
                      (sd-am-inq-all-sheets)))
            (push (list "M" "DXF" "") *ts-xu-res*)
          (let ((*ts-kt* (third job)))
            (dolist (sh (sd-am-inq-all-sheets))
              (setq key (ts-kt-key sh))
              (setq name (if key (gethash key (second job)) nil))
              (when name
                ;; mot chi tiet ve nhieu to: d001, d001_2, d001_3
                (setq k (+ 1 (or (gethash name n) 0)))
                (setf (gethash name n) k)
                (when (> k 1) (setq name (format nil "~A_~D" name k)))
                (push (cons (format nil "DXF  ~A" (sd-am-inq-name sh)) (list "D" name sh)) ds))))))
      (ts-viec-dat "XUAT" (nreverse ds) #'ts-xu-muc #'(lambda (kq huy cua) (ts-xu-xong)))
      (ts-viec-chay))))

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
