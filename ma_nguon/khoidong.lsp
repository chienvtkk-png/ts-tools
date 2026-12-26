;; ts_khoi_dong.lsp - Creo tu nap khi khoi dong (qua sd_customize ca nhan).
;; Mo kenh nhan lenh (DDE) cho TKC Design Tools, va them tab TKC tren thanh cong cu.
;; Khong doc, khong sua model.

(let ((f (find-symbol "SD-DDE-ENABLE" "OLI")))
  (when (and f (fboundp f)) (funcall f :on)))

;; Tab TKC tren thanh cong cu cua Creo
(when (probe-file "@DIR@/ts_tab.lsp") (load "@DIR@/ts_tab.lsp"))
