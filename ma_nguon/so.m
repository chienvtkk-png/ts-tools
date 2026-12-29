{ TKC Design Tools: doc hinh va dat so vi tri BOM thang hang }
DEFINE Tkc_so_net
  PARAMETER P
  PARAMETER Ve
  LOCAL S
  LOCAL A
  LOCAL B
  EDIT_PART P
  INQ_PART NO_UNIQUE_LIST '.'
  LET S (INQ 4)
  INQ_SELECTED_ELEM SUBTREE LINES ALL
  WHILE ((INQ 14) > 0)
    LET A ((INQ 101) * S)
    LET B ((INQ 102) * S)
    WRITE_FILE 1 ("L|" + P + "|" + (STR A) + "|" + (STR B))
    INQ_NEXT_ELEM
  END_WHILE
  EDIT_PART Ve
END_DEFINE

DEFINE Tkc_so_tin
  PARAMETER Ten_file
  LOCAL C
  LOCAL R
  LOCAL P
  LOCAL V
  LOCAL Vc
  LOCAL Tn
  LOCAL Sh
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  Docu_make_current_bom_mepid_ltab
  LET Sh (DOCU_SHEET_PART_ID Docu_current_sheet)
  EDIT_PART Sh   { hop cua chi tiet tinh theo ti le cua noi dang dung: phai dung o to giay moi ra mm }
  OPEN_OUTFILE 1 DEL_OLD Ten_file
  LET R 1
  WHILE (R <= (LTAB_ROWS Docu_current_bom_posno_ltab))
    WRITE_FILE 1 ("N|" + (STR (READ_LTAB Docu_current_bom_posno_ltab R 2)) + "|" + (READ_LTAB Docu_current_bom_posno_ltab R 1))
    LET R (R + 1)
  END_WHILE
  DOCU_MAKE_BOM_FLAG_LTAB "Tkc_so_flag" Docu_current_bom_id
  LET R 1
  WHILE (R <= (LTAB_ROWS "Tkc_so_flag"))
    LET P (READ_LTAB "Tkc_so_flag" R 1)
    WRITE_FILE 1 ("F|" + P + "|" + (READ_LTAB "Tkc_so_flag" R 4) + "|" + (STR (DOCU_PART_BOX_LL P)) + "|" + (STR (DOCU_PART_BOX_UR P)))
    LET R (R + 1)
  END_WHILE
  DELETE_LTAB "Tkc_so_flag"
  DOCU_MAKE_BOM_SKETCH_LTAB "Tkc_so_bang" Docu_current_bom_id
  LET R 1
  WHILE (R <= (LTAB_ROWS "Tkc_so_bang"))
    LET P (READ_LTAB "Tkc_so_bang" R 1)
    WRITE_FILE 1 ("B|" + (STR (DOCU_PART_BOX_LL P)) + "|" + (STR (DOCU_PART_BOX_UR P)))
    LET R (R + 1)
  END_WHILE
  DELETE_LTAB "Tkc_so_bang"
  LET Vc '|'
  LET R 1
  WHILE (R <= (LTAB_ROWS Docu_current_bom_mepid_ltab))
    LET P (READ_LTAB Docu_current_bom_mepid_ltab R 2)
    LET V (DOCU_INQ_OWNER_VIEW P)
    IF ((DOCU_PARENT_PART_ID V) = Sh)
      IF ((POS Vc ("|" + V + "|")) = 0)
        LET Vc (Vc + V + "|")
        EDIT_PART V
        INQ_PART NO_UNIQUE_LIST '.'
        LET Tn (INQ 301)
        EDIT_PART Sh
        WRITE_FILE 1 ("V|" + V + "|" + (STR (DOCU_PART_BOX_LL V)) + "|" + (STR (DOCU_PART_BOX_UR V)) + "|" + (STR Tn))
      END_IF
      WRITE_FILE 1 ("P|" + P + "|" + V + "|" + (READ_LTAB Docu_current_bom_mepid_ltab R 6))
      Tkc_so_net P Sh
    END_IF
    LET R (R + 1)
  END_WHILE
  WRITE_FILE 1 "HET"
  CLOSE_FILE 1
  EDIT_PART C
END_DEFINE

{ dua so da tao toi tam moi roi ke mui ten thang toi chi tiet }
DEFINE Tkc_so_dat
  PARAMETER Flag
  PARAMETER Dich
  PARAMETER Px
  PARAMETER Py
  PARAMETER Tx
  PARAMETER Ty
  LOCAL C
  LOCAL S
  LOCAL Ll
  LOCAL Ur
  LOCAL Cx
  LOCAL Cy
  LOCAL R
  LOCAL D
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART (DOCU_SHEET_PART_ID Docu_current_sheet)
  LET Ll (DOCU_PART_BOX_LL Flag)
  LET Ur (DOCU_PART_BOX_UR Flag)
  LET Cx (0.5 * ((X_OF Ll) + (X_OF Ur)))
  LET Cy (0.5 * ((Y_OF Ll) + (Y_OF Ur)))
  LET R (0.5 * ((X_OF Ur) - (X_OF Ll)))
  EDIT_PART Flag
  EDIT_PART PARENT
  INQ_PART NO_UNIQUE_LIST '.'
  LET S (INQ 4)
  MODIFY MOVE TWO_PTS (PNT_XY (Cx / S) (Cy / S)) (PNT_XY (Px / S) (Py / S)) Flag END
  { net bat dau tu diem tren vong tron, nam tren duong noi tam voi dau mui ten }
  LET D (SQRT (((Px - Tx) * (Px - Tx)) + ((Py - Ty) * (Py - Ty))))
  Docu_delete_flag_attach_point Flag '*'
  REFLINE SELECT Flag (PNT_XY ((Px + (R * ((Tx - Px) / D))) / S) ((Py + (R * ((Ty - Py) / D))) / S)) SELECT Dich (PNT_XY (Tx / S) (Ty / S)) END
  EDIT_PART C
END_DEFINE

DEFINE Tkc_so_xoa
  PARAMETER Flag
  LOCAL C
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART Flag
  EDIT_PART PARENT
  DELETE PARTS Flag END
  EDIT_PART C
END_DEFINE
