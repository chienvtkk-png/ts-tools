{ TKC Design Tools: doc net cua to dang mo de ghi kich thuoc. Toa do theo mm tren giay }
DEFINE Tkc_ve_net
  PARAMETER Ten_file
  LOCAL C
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART (DOCU_SHEET_PART_ID Docu_current_sheet)
  OPEN_OUTFILE 1 DEL_OLD Ten_file
  INQ_SELECTED_ELEM SUBTREE CIRCLES ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("C|" + (STR (INQ 101)) + "|" + (STR (INQ 3)))
    INQ_NEXT_ELEM
  END_WHILE
  INQ_SELECTED_ELEM SUBTREE ARCS ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("A|" + (STR (INQ 101)) + "|" + (STR (INQ 3)) + "|" + (STR (INQ 102)) + "|" + (STR (INQ 103)))
    INQ_NEXT_ELEM
  END_WHILE
  INQ_SELECTED_ELEM SUBTREE FILLETS ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("A|" + (STR (INQ 101)) + "|" + (STR (INQ 3)) + "|" + (STR (INQ 102)) + "|" + (STR (INQ 103)))
    INQ_NEXT_ELEM
  END_WHILE
  INQ_SELECTED_ELEM SUBTREE LINES ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("L|" + (STR (INQ 101)) + "|" + (STR (INQ 102)))
    INQ_NEXT_ELEM
  END_WHILE
  WRITE_FILE 1 "HET"
  CLOSE_FILE 1
  EDIT_PART C
END_DEFINE

{ doc cac kich thuoc duong kinh: gia tri, cho dat chu, hai dau tren vong tron }
DEFINE Tkc_ve_ghi
  PARAMETER Ten_file
  LOCAL C
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART (DOCU_SHEET_PART_ID Docu_current_sheet)
  OPEN_OUTFILE 1 DEL_OLD Ten_file
  INQ_SELECTED_ELEM SUBTREE DIMENSIONS ALL
  WHILE ((INQ 14) > 0)
    IF ((INQ 403) = DIM_DIAMETER)
      WRITE_FILE 1 ("G|" + (STR (INQ 101)) + "|" + (STR (INQ 102)) + "|" + (STR (INQ 103)) + "|" + (STR (INQ 3)))
    END_IF
    INQ_NEXT_ELEM
  END_WHILE
  WRITE_FILE 1 "HET"
  CLOSE_FILE 1
  EDIT_PART C
END_DEFINE

{ Kiem tra 2D: moi kich thuoc va vong tron cua mot to bat ky, noi them vao file }
DEFINE Tkc_ve_kt2
  PARAMETER Ten_to
  PARAMETER Ten_file
  LOCAL C
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART (DOCU_SHEET_PART_ID Ten_to)
  OPEN_OUTFILE 1 APPEND Ten_file
  WRITE_FILE 1 ("TO|" + Ten_to)
  INQ_SELECTED_ELEM SUBTREE DIMENSIONS ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("D|" + (STR (INQ 403)) + "|" + (STR (INQ 101)) + "|" + (STR (INQ 102)) + "|" + (STR (INQ 103)) + "|" + (STR (INQ 3)))
    INQ_NEXT_ELEM
  END_WHILE
  INQ_SELECTED_ELEM SUBTREE CIRCLES ALL
  WHILE ((INQ 14) > 0)
    WRITE_FILE 1 ("C|" + (STR (INQ 101)) + "|" + (STR (INQ 3)))
    INQ_NEXT_ELEM
  END_WHILE
  CLOSE_FILE 1
  EDIT_PART C
END_DEFINE

{ Cap nhat tu 3D: chu dang in trong cac o khung ten TKC cua mot to, noi them vao file }
DEFINE Tkc_khung_chu
  PARAMETER Ten_to
  PARAMETER Ten_file
  LOCAL C
  LOCAL I
  LOCAL K
  LOCAL V
  INQ_PART NO_UNIQUE_LIST '.'
  LET C (INQ 302)
  EDIT_PART (DOCU_SHEET_PART_ID Ten_to)
  OPEN_OUTFILE 1 APPEND Ten_file
  WRITE_FILE 1 ("TO|" + Ten_to)
  INQ_SELECTED_ELEM SUBTREE TEXTS ALL
  WHILE ((INQ 14) > 0)
    LET K ''
    LET I (INQ 900)
    LOOP
      EXIT_IF ((I = 'END-OF-LIST') OR (K <> ''))
      IF (MATCH I 'TR:TKC:*')
        LET K I
      END_IF
      LET I (INQ 901)
    END_LOOP
    IF (K <> '')
      { 902: dong chu dau, 903: cac dong sau }
      LET V (INQ 902)
      LET I (INQ 903)
      WHILE (I <> 'END-OF-LIST')
        LET V (V + " " + I)
        LET I (INQ 903)
      END_WHILE
      WRITE_FILE 1 ("K|" + K + "|" + V)
    END_IF
    INQ_NEXT_ELEM
  END_WHILE
  CLOSE_FILE 1
  EDIT_PART C
END_DEFINE
