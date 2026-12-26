;; ts_khoi_dong.lsp - Creo tu nap khi khoi dong (qua sd_customize ca nhan).
;; Chi mo kenh nhan lenh (DDE) cua Creo de TKC Design Tools gui lenh thang.
;; Khong doc, khong sua model.

(let ((f (find-symbol "SD-DDE-ENABLE" "OLI")))
  (when (and f (fboundp f)) (funcall f :on)))
