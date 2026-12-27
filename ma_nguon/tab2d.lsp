;; ts_tab_2d.lsp - tab TKC trong Annotation (2D). Nap qua am_customize ca nhan.

(load "@DIR@/ts_chung.lsp")
(in-package :ts-tools)
(defvar *ts-2d* nil)
(setq *ts-2d* t)
(load "@DIR@/ts_tab.lsp")

(ts-tab-tao-2d)
(ts-2d-san)
