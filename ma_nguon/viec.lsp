;; ts_viec.lsp - chay mot viec qua nhieu to (hoac nhieu file) co cua so tien trinh.
;; Cua so tien trinh la TKC Design Tools goi voi tham so "tien_trinh". Giua hai to, file
;; lenh_viec.txt cho biet nguoi dung muon tam dung hay huy. Tam dung thi tra Creo lai cho nguoi dung.
;; Lisp cua Creo la doi cu: KHONG co handler-case, ignore-errors.

(in-package :ts-tools)
(use-package :oli)

(defvar *ts-vc-id* nil)          ; ma cua viec dang lam, nil neu khong co
(defvar *ts-vc-ma* nil)          ; THAY, KHUNG, XUAT
(defvar *ts-vc-con* nil)         ; con lai: (nhan . du-lieu)
(defvar *ts-vc-kq* nil)          ; da xong: (nhan ket-qua), ket-qua nil la tot
(defvar *ts-vc-fn* nil)          ; ham lam 1 muc, tra ve nil hoac chuoi loi
(defvar *ts-vc-xong* nil)        ; ham goi khi het viec: (kq huy co-cua-so)
(defvar *ts-vc-bv* nil)          ; ban ve luc bat dau
(defvar *ts-vc-cua* nil)         ; :chua, t = co cua so, nil = khong co

(defun ts-vc-goi (name &rest args)
  (let ((f (find-symbol name "OLI"))) (if (and f (fboundp f)) (apply f args) nil)))
(defun ts-vc-vn (s) (if (fboundp 'ts-vn) (funcall 'ts-vn s) s))
(defun ts-vc-bv () (format nil "~A" (ts-vc-goi "SD-AM-INQ-DRAWING-NO")))

(defun ts-vc-dong (file)         ; dong dau cua file, nil neu khong co
  (if (probe-file file)
      (with-open-file (s file :direction :input :external-format :utf-8)
        (string-right-trim (list (code-char 13)) (read-line s nil "")))
    nil))

(defun ts-vc-lenh ()             ; lenh cua nguoi dung cho dung viec nay
  (let* ((l (ts-vc-dong "@DIR@/lenh_viec.txt")) (n (if *ts-vc-id* (length *ts-vc-id*) 0)))
    (if (and l (> n 0) (> (length l) (+ n 1)) (equal (subseq l 0 n) *ts-vc-id*)) (subseq l (+ n 1)) nil)))

(defun ts-vc-ghi (trang)
  (let ((tab (code-char 9)))
    (with-open-file (s "@DIR@/tien_trinh.txt" :direction :output :if-exists :supersede
                       :if-does-not-exist :create :external-format :utf-8)
      (format s "~A~A~A~A~A~%" *ts-vc-id* tab *ts-vc-ma* tab trang)
      (dolist (x (reverse *ts-vc-kq*)) (format s "D~A~A~A~A~%" tab (first x) tab (or (second x) "OK")))
      (dolist (x *ts-vc-con*) (format s "C~A~A~A~%" tab (car x) tab))
      (format s "HET~%"))))

(defun ts-vc-mo ()               ; mo cua so, cho no hien (toi da 6 giay)
  (let ((exe (ts-vc-dong "@DIR@/tkc_exe.txt")) (t0 (get-universal-time)))
    (when (and exe (not (equal exe "")) (probe-file exe))
      (ts-vc-goi "SD-SHELL-EXECUTE" "open" exe "tien_trinh" nil 5)
      (loop
        (when (or (ts-vc-lenh) (> (- (get-universal-time) t0) 6)) (return))
        (sleep 0.1)))
    (if (ts-vc-lenh) t nil)))

(defun ts-viec-dat (ma ds fn xong)
  (setq *ts-vc-id* (format nil "~D-~D" (get-universal-time) (mod (get-internal-real-time) 100000)))
  (setq *ts-vc-ma* ma *ts-vc-con* ds *ts-vc-kq* nil *ts-vc-fn* fn *ts-vc-xong* xong
        *ts-vc-bv* (ts-vc-bv) *ts-vc-cua* :chua))

(defun ts-vc-het (trang)
  (let ((f *ts-vc-xong*) (kq (reverse *ts-vc-kq*)) (cua *ts-vc-cua*))
    (when cua (ts-vc-ghi trang))
    (setq *ts-vc-id* nil *ts-vc-con* nil *ts-vc-xong* nil *ts-vc-fn* nil)
    (when f (funcall f kq (equal trang "HUY") cua))))

;; phai goi trong ok-action cua mot hop thoai, vi cac lenh cua Creo chi chay duoc o do
(defun ts-viec-chay ()
  (let ((x nil) (l nil))
    (when *ts-vc-id*
      (when (eq *ts-vc-cua* :chua)
        (setq *ts-vc-cua* nil)
        (when (cdr *ts-vc-con*) (ts-vc-ghi "CHAY") (setq *ts-vc-cua* (ts-vc-mo))))
      (loop
        (setq l (if *ts-vc-cua* (ts-vc-lenh) nil))
        (cond ((equal l "HUY") (ts-vc-het "HUY") (return))
              ((null *ts-vc-con*) (ts-vc-het "XONG") (return))
              ((equal l "DUNG") (ts-vc-ghi "DUNG") (return))
              ((not (equal *ts-vc-bv* (ts-vc-bv))) (ts-vc-ghi "KHACBV") (return)))
        (when *ts-vc-cua* (ts-vc-ghi "CHAY"))
        (setq x (first *ts-vc-con*))
        (setq *ts-vc-con* (rest *ts-vc-con*))
        (setq l (funcall *ts-vc-fn* (cdr x)))
        (push (list (car x) l) *ts-vc-kq*)))))

;; viec moi thi chay luon; viec dang dung thi chi chay tiep khi phan mem da cho phep
(defun ts-viec-tiep ()
  (cond ((null *ts-vc-id*) nil)
        ((or (eq *ts-vc-cua* :chua) (null *ts-vc-cua*) (member (ts-vc-lenh) '("CHAY" "HUY") :test #'equal))
         (ts-viec-chay))
        (t nil)))

;; bam nut Lam tiep trong Creo: chay tiep ca khi cua so tien trinh da dong
(defun ts-viec-lam-tiep ()
  (cond ((null *ts-vc-id*) (ts-vc-goi "SD-DISPLAY-MESSAGE" (ts-vc-vn "Không có việc nào đang dừng.")))
        ((equal (ts-vc-lenh) "HUY") (ts-viec-chay))
        (t
         (with-open-file (s "@DIR@/lenh_viec.txt" :direction :output :if-exists :supersede
                            :if-does-not-exist :create :external-format :utf-8)
           (format s "~A CHAY~%" *ts-vc-id*))
         (ts-vc-ghi "CHAY")
         (setq *ts-vc-cua* (ts-vc-mo))
         (ts-viec-chay))))

;; phan mem goi: "ts_viec_tiep complete"
(sd-defdialog 'ts_viec_tiep
  :dialog-title (ts-vc-vn "TKC Đang chạy")
  :toolbox-button nil
  :variables
  `((INFO :title ,(ts-vc-vn "Bấm OK để chạy")))
  :ok-action
  '(ts-viec-tiep))

;; phan mem goi: "ts_viec_tu". Chu "complete" chi gui khi hop thoai da mo that, neu khong Creo dang hoi Auto Save se nhan nham chu do (Error 69)
(sd-defdialog 'ts_viec_tu
  :dialog-title (ts-vc-vn "TKC Đang chạy")
  :toolbox-button nil
  :variables
  `((INFO :title ,(ts-vc-vn "Bấm OK để chạy")))
  :after-initialization '(ts-vc-goi "SD-PUT-BUFFER" "complete")
  :ok-action
  '(ts-viec-tiep))

(sd-defdialog 'ts_viec_lam_tiep
  :dialog-title (ts-vc-vn "TKC Làm tiếp việc đang dừng")
  :toolbox-button nil
  :variables
  `((INFO :title ,(ts-vc-vn "Bấm OK để làm tiếp")))
  :ok-action
  '(ts-viec-lam-tiep))
