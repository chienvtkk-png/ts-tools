;; ts_gan_vat_lieu.lsp - Creo Elements/Direct Modeling 20.x
;; CO SUA MODEL: ghi ten vat lieu va ty trong cho cac chi tiet
;; da chon trong TKC Design Tools. Chi chay khi bam OK trong hop thoai.
;; KHONG tu luu model.

(load "@DIR@/ts_doc_cum.lsp")
(in-package :ts-tools)
(use-package :oli)

(defun ts-gan-file () (format nil "~A/gan_~A.txt" *ts-dir* *ts-id*))
(defun ts-kq-file ()  (format nil "~A/kqgan_~A.txt" *ts-dir* *ts-id*))

(defun ts-split (line)
  (let ((out nil) (start 0) (pos nil) (tab (code-char 9)))
    (loop
      (setq pos (position tab line :start start))
      (push (subseq line start pos) out)
      (when (null pos) (return (nreverse out)))
      (setq start (+ pos 1)))))

;; Doc viec can lam: ma noi dung -> (ten-vat-lieu ty-trong-e9). nil neu file chua du
(defun ts-read-job ()
  (let ((job (make-hash-table :test #'equal)) (done nil) (line nil) (f nil))
    (when (probe-file (ts-gan-file))
      (with-open-file (s (ts-gan-file) :direction :input :external-format :utf-8)
        (loop
          (setq line (read-line s nil nil))
          (when (null line) (return))
          (setq f (ts-split (string-right-trim (list (code-char 13)) line)))
          (cond ((equal (first f) "HET") (setq done t))
                ((and (equal (first f) "G") (= (length f) 4))
                 (setf (gethash (second f) job)
                       (list (third f) (parse-integer (fourth f)))))))))
    (if done job nil)))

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

(defun ts-collect (obj job seen)
  (if (sd-inq-part-p obj)
      (let ((id (sd-inq-obj-contents-sysid obj)))
        (when (and (gethash id job) (null (gethash id seen)))
          (setf (gethash id seen) obj)))
    (dolist (c (sd-inq-obj-children obj))
      (when (ts-keep-p c) (ts-collect c job seen)))))

(defun ts-gan-run (with-dens)
  (let ((job (ts-read-job)) (seen (make-hash-table :test #'equal)) (res nil))
    (when job
      (dolist (o (ts-roots)) (ts-collect o job seen))
      (maphash
       #'(lambda (id p)
           (let ((w (gethash id job)))
             (push (cond ((sd-inq-obj-contents-read-only-p p) (list "CHIDOC" id))
                         ((not (if (equal (first w) "") (ts-del-mat p) (ts-set-mat p (first w)))) (list "LOI" id))
                         ((and with-dens (> (second w) 0)
                               (not (ts-set-dens p (second w)))) (list "TYTRONG" id))
                         (t (list "OK" id)))
                   res)))
       seen)
      (with-open-file (s (ts-kq-file) :direction :output :if-exists :supersede
                         :if-does-not-exist :create :external-format :utf-8)
        (dolist (x res) (format s "~A~A~A~%" (first x) *ts-tab* (second x)))
        (format s "HET~%"))
      (ts-send))))

(defun ts-gan-title ()
  (let ((job (ts-read-job)))
    (if job (format nil "Ghi vat lieu: ~D chi tiet" (hash-table-count job))
      "Khong co viec cho Creo nay")))

(sd-defdialog 'ts_gan_vat_lieu
  :dialog-title "TKC Gan vat lieu"
  :toolbox-button t
  :variables
  `((INFO :title ,(ts-gan-title))
    (TYTRONG :value-type :boolean
             :title "Ghi ca ty trong"
             :initial-value t))
  :ok-action
  '(ts-gan-run tytrong))
