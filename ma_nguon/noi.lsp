;; ts_noi_creo.lsp - dan MOT lan vao moi Creo khi TKC Design Tools chua gui thang duoc.
;; Doc cay cau truc, roi mo kenh nhan lenh (DDE) cua Creo cho cac lan sau.
;; Chi co tac dung trong phien Creo nay.

(load "@DIR@/ts_doc_cum.lsp")
(in-package :ts-tools)

(let ((f (find-symbol "SD-DDE-ENABLE" "OLI")))
  (when (and f (fboundp f)) (funcall f :on)))

;; Tab TKC tren thanh cong cu cua Creo
(when (probe-file "@DIR@/ts_tab.lsp") (load "@DIR@/ts_tab.lsp"))
