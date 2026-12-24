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
  (let* ((root (sd-pathname-to-obj "/"))
         (objs (if root (remove-if-not #'ts-keep-p (sd-inq-obj-children root)) nil)))
    (or objs
        ;; cach du phong neu "/" khong dung duoc
        (append
         (sd-call-cmds (get_selection :focus_type *sd-assembly-seltype*
                                      :select :all_at_top))
         (sd-call-cmds (get_selection :focus_type *sd-part-seltype*
                                      :select :all_at_top))))))

;; Moi dong: A/P <tab> cap <tab> ten [<tab> ma noi dung]
(defun ts-dump (s obj depth)
  (if (sd-inq-part-p obj)
      (format s "P~A~D~A~A~A~A~%" *ts-tab* depth *ts-tab*
              (sd-inq-obj-basename obj) *ts-tab* (sd-inq-obj-contents-sysid obj))
    (progn
      (format s "A~A~D~A~A~%" *ts-tab* depth *ts-tab* (sd-inq-obj-basename obj))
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
