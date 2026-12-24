using System; using System.Collections.Generic; using System.IO; using System.IO.Compression; using System.Linq; using System.Text;
// Ghi danh sach chi tiet ra .xlsx co dinh dang san de in A4. Khong can cai Excel hay thu vien ngoai.
public static class Xlsx {
  static string X(string s){
    var b=new StringBuilder(); foreach(char c in s??"") if(c>=' '||c=='\t') b.Append(c=='&'?"&amp;":c=='<'?"&lt;":c=='>'?"&gt;":c=='"'?"&quot;":c.ToString()); return b.ToString();
  }
  static string S(string a,int st,string v){ return string.IsNullOrEmpty(v)?"<c r=\""+a+"\" s=\""+st+"\"/>":"<c r=\""+a+"\" s=\""+st+"\" t=\"inlineStr\"><is><t xml:space=\"preserve\">"+X(v)+"</t></is></c>"; }
  static string N(string a,int st,int v){ return "<c r=\""+a+"\" s=\""+st+"\"><v>"+v+"</v></c>"; }
  static string Cut(string s,int n){ return s.Length<=n?s:s.Substring(0,n-1)+"…"; }
  // So dong can de hien het chu trong cot rong w ky tu
  static int Lines(string s,double w){ return Math.Max(1,(int)Math.Ceiling(s.Length*1.12/w)); }
  // "Creo 1 · May A" -> "May A" neu khong co hai Creo cung mo may trung ten
  static Dictionary<string,string> Short(IEnumerable<Row> rows){
    var all=rows.SelectMany(r=>r.Machine.Split(new[]{"; "},StringSplitOptions.None)).Distinct().ToList();
    Func<string,string> cut=m=>{ int i=m.IndexOf(" · "); return i<0?m:m.Substring(i+3); };
    var dup=new HashSet<string>(all.GroupBy(cut).Where(g=>g.Count()>1).Select(g=>g.Key)); return all.ToDictionary(m=>m,m=>dup.Contains(cut(m))?m:cut(m));
  }
  public static string FileName(List<Row> rows,DateTime t){
    var n=Short(rows).Values.ToList(); string s=n.Count==1?n[0]:n.Count+" máy"; foreach(char c in "\\/:*?\"<>|") s=s.Replace(c,'-');
    s=new string(s.Where(c=>c>=' ').ToArray()); return "BOM "+(s.Length>60?s.Substring(0,60):s).Trim().TrimEnd('.')+" "+t.ToString("yyyyMMdd_HHmmss")+".xlsx";
  }
  public static void Write(string path,List<Row> rows,List<string> picked,bool merged,DateTime now){
    var nm=Short(rows); Func<Row,string> mac=r=>string.Join("; ",r.Machine.Split(new[]{"; "},StringSplitOptions.None).Select(m=>nm[m]).ToArray());
    bool one=nm.Count==1; int bad=rows.Count(r=>r.Bad), first=8, last=first+rows.Count-1, tot=last+1;
    // Cot: STT | (May) | Ten chi tiet | So luong | Vat lieu | Ghi chu
    var head=one?new[]{"STT","Tên chi tiết","Số lượng","Vật liệu","Ghi chú"}:new[]{"STT","Máy","Tên chi tiết","Số lượng","Vật liệu","Ghi chú"};
    var wid=one?new[]{7.0,46,12,20,18}:new[]{7.0,30,38,12,19,17};
    int nc=head.Length; Func<int,string> col=i=>((char)('A'+i)).ToString(); string end=col(nc-1), mt=col(nc-2), q=col(nc-3);
    var sb=new StringBuilder("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetPr><pageSetUpPr fitToPage=\"1\"/></sheetPr><dimension ref=\"A1:"+end+tot+"\"/><sheetViews><sheetView showGridLines=\"0\" workbookViewId=\"0\"><pane ySplit=\"7\" topLeftCell=\"A8\" activePane=\"bottomLeft\" state=\"frozen\"/><selection pane=\"bottomLeft\" activeCell=\"A8\" sqref=\"A8\"/></sheetView></sheetViews><sheetFormatPr defaultRowHeight=\"18\"/><cols>");
    for(int i=0;i<nc;i++) sb.Append("<col min=\""+(i+1)+"\" max=\""+(i+1)+"\" width=\""+wid[i].ToString(System.Globalization.CultureInfo.InvariantCulture)+"\" customWidth=\"1\"/>");
    sb.Append("</cols><sheetData>");
    Action<int,double,string> row=(r,h,x)=>sb.Append("<row r=\""+r+"\" ht=\""+h.ToString(System.Globalization.CultureInfo.InvariantCulture)+"\" customHeight=\"1\">"+x+"</row>");
    row(1,32,S("A1",1,"DANH SÁCH CHI TIẾT"));
    string pk=string.Join(", ",picked.Take(4).ToArray())+(picked.Count>4?" và "+(picked.Count-4)+" cụm khác":"");
    row(2,19,S("A2",2,"Máy:")+S("B2",3,Cut(one?nm.Values.First():nm.Count+" máy"+(merged?" (đã cộng gộp theo tên)":""),80)));
    row(3,19,S("A3",2,"Cụm:")+S("B3",3,Cut(pk,80)));
    row(4,19,S("A4",2,"Ngày:")+S("B4",3,now.ToString("dd'/'MM'/'yyyy HH:mm")));
    row(5,19,S("A5",2,"Tổng:")+S("B5",3,rows.Sum(r=>(long)r.Qty)+" chi tiết, "+rows.Count+" loại"+(bad>0?", "+bad+" loại chưa đặt tên (tô vàng)":"")+(rows.Any(r=>r.NoMat)?", "+rows.Count(r=>r.NoMat)+" loại chưa có vật liệu":"")));
    row(6,8,"");
    row(7,26,string.Concat(head.Select((h,i)=>S(col(i)+"7",4,h)).ToArray()));
    for(int k=0;k<rows.Count;k++){
      var r=rows[k]; int n=first+k, b=r.Bad?4:0; string m=mac(r), x=N("A"+n,5+b,k+1); int c=1, ln=1;
      if(!one){ x+=S("B"+n,6+b,m); ln=Lines(m,wid[1]); c=2; }
      ln=Math.Max(Math.Max(ln,Lines(r.Name,wid[c])),Lines(r.Mat,wid[nc-2])); x+=S(col(c)+n,6+b,r.Name)+N(q+n,7+b,r.Qty)+S(mt+n,6+b,r.Mat)+S(end+n,8+b,r.Size>0?"Gom "+r.Size+" mảnh":r.Bad?"Chưa đặt tên":r.Surf?"Chỉ có mặt":""); row(n,Math.Min(400,5+15*ln),x);
    }
    string tx=S("A"+tot,13,"Tổng cộng"); for(int i=1;i<nc-3;i++) tx+=S(col(i)+tot,13,""); 
    tx+="<c r=\""+q+tot+"\" s=\"14\"><f>SUBTOTAL(109,"+q+first+":"+q+last+")</f><v>"+rows.Sum(r=>(long)r.Qty)+"</v></c>"+S(mt+tot,13,"")+S(end+tot,13,""); row(tot,24,tx);
    sb.Append("</sheetData><autoFilter ref=\"A7:"+end+last+"\"/><mergeCells count=\"2\"><mergeCell ref=\"A1:"+end+"1\"/><mergeCell ref=\"A"+tot+":"+col(nc-4)+tot+"\"/></mergeCells><printOptions horizontalCentered=\"1\"/><pageMargins left=\"0.4\" right=\"0.4\" top=\"0.5\" bottom=\"0.6\" header=\"0.3\" footer=\"0.3\"/><pageSetup paperSize=\"9\" orientation=\"portrait\" fitToWidth=\"1\" fitToHeight=\"0\"/><headerFooter><oddFooter>&amp;L&amp;\"Tahoma\"&amp;9"+App.Full+"&amp;R&amp;\"Tahoma\"&amp;9Trang &amp;P / &amp;N</oddFooter></headerFooter></worksheet>");
    // --- kieu dang
    Func<int,int,int,string,string,string> xf=(f,fi,bo,h,extra)=>"<xf numFmtId=\"0\" fontId=\""+f+"\" fillId=\""+fi+"\" borderId=\""+bo+"\" xfId=\"0\" applyFont=\"1\" applyFill=\"1\" applyBorder=\"1\" applyAlignment=\"1\"><alignment horizontal=\""+h+"\" vertical=\"center\""+extra+"/></xf>";
    var xs=new List<string>{xf(0,0,0,"general",""),xf(1,0,0,"center",""),xf(2,0,0,"left",""),xf(0,0,0,"left",""),xf(3,2,1,"center"," wrapText=\"1\"")};
    foreach(int fi in new[]{0,3}) xs.AddRange(new[]{xf(0,fi,1,"center",""),xf(0,fi,1,"left"," wrapText=\"1\" indent=\"1\""),xf(0,fi,1,"center",""),xf(0,fi,1,"left"," indent=\"1\"")});
    xs.Add(xf(2,4,1,"right"," indent=\"1\"")); xs.Add(xf(2,4,1,"center",""));
    Func<string,string> fill=c=>"<fill><patternFill patternType=\"solid\"><fgColor rgb=\"FF"+c+"\"/><bgColor indexed=\"64\"/></patternFill></fill>", side=c=>"<"+c+" style=\"thin\"><color rgb=\"FF9AA5B1\"/></"+c+">";
    Func<string,string> font=ex=>"<font>"+ex+"<name val=\"Tahoma\"/><family val=\"2\"/></font>";
    string styles="<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><styleSheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><fonts count=\"4\">"
      +font("<sz val=\"10\"/><color rgb=\"FF1F2933\"/>")+font("<b/><sz val=\"18\"/><color rgb=\"FF005FAA\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF1F2933\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FFFFFFFF\"/>")
      +"</fonts><fills count=\"5\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill>"+fill("005FAA")+fill("FFF3CD")+fill("E8EEF4")
      +"</fills><borders count=\"2\"><border><left/><right/><top/><bottom/><diagonal/></border><border>"+side("left")+side("right")+side("top")+side("bottom")+"<diagonal/></border></borders><cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/></cellStyleXfs><cellXfs count=\""+xs.Count+"\">"+string.Concat(xs.ToArray())+"</cellXfs><cellStyles count=\"1\"><cellStyle name=\"Normal\" xfId=\"0\" builtinId=\"0\"/></cellStyles></styleSheet>";
    const string H="<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>", R="http://schemas.openxmlformats.org/officeDocument/2006/relationships", T="application/vnd.openxmlformats-officedocument.spreadsheetml.";
    using(var fs=new FileStream(path,FileMode.Create)) using(var z=new ZipArchive(fs,ZipArchiveMode.Create)){
      Action<string,string> add=(n,s)=>{ using(var w=new StreamWriter(z.CreateEntry(n).Open(),new UTF8Encoding(false))) w.Write(s); };
      add("[Content_Types].xml",H+"<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/xl/workbook.xml\" ContentType=\""+T+"sheet.main+xml\"/><Override PartName=\"/xl/worksheets/sheet1.xml\" ContentType=\""+T+"worksheet+xml\"/><Override PartName=\"/xl/styles.xml\" ContentType=\""+T+"styles+xml\"/></Types>");
      add("_rels/.rels",H+"<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\""+R+"/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>");
      add("xl/workbook.xml",H+"<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\""+R+"\"><sheets><sheet name=\"Danh sách chi tiết\" sheetId=\"1\" r:id=\"rId1\"/></sheets><definedNames><definedName name=\"_xlnm._FilterDatabase\" localSheetId=\"0\" hidden=\"1\">'Danh sách chi tiết'!$A$7:$"+end+"$"+last+"</definedName><definedName name=\"_xlnm.Print_Area\" localSheetId=\"0\">'Danh sách chi tiết'!$A$1:$"+end+"$"+tot+"</definedName><definedName name=\"_xlnm.Print_Titles\" localSheetId=\"0\">'Danh sách chi tiết'!$7:$7</definedName></definedNames></workbook>");
      add("xl/_rels/workbook.xml.rels",H+"<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\""+R+"/worksheet\" Target=\"worksheets/sheet1.xml\"/><Relationship Id=\"rId2\" Type=\""+R+"/styles\" Target=\"styles.xml\"/></Relationships>");
      add("xl/styles.xml",styles); add("xl/worksheets/sheet1.xml",sb.ToString());
    }
  }
}
