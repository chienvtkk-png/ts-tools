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
  // Mot sheet duy nhat: Gia cong, roi Mua ngoai, roi Chua phan loai; cot Trang thai to mau va loc duoc
  static readonly string[] Ma={"GC","KC","MN","SP",""}, Tt={"Gia công","Kết cấu","Mua ngoài","Sản phẩm","Chưa phân loại"};
  static int Hang(Row r){ return Math.Max(0,Array.IndexOf(Ma,r.Cls)); }
  public static void Write(string path,List<Row> all,List<string> picked,bool merged,DateTime now,bool cum=false){
    string end; int last; string xml=Sheet((cum?all.OrderBy(r=>r.Nhom).ThenBy(Hang):all.OrderBy(Hang)).ToList(),Short(all),"DANH SÁCH CHI TIẾT",picked,merged,now,out end,out last); Pack(path,new List<string[]>{new[]{"Danh sách",xml,end,last.ToString()}});
  }
  static string Sheet(List<Row> rows,Dictionary<string,string> nm,string title,List<string> picked,bool merged,DateTime now,out string endCol,out int lastRow){
    Func<Row,string> mac=r=>string.Join("; ",r.Machine.Split(new[]{"; "},StringSplitOptions.None).Select(m=>nm[m]).ToArray());
    bool one=nm.Count==1; int bad=rows.Count(r=>r.Bad), first=8, last=first+rows.Count-1, tot=last+1;
    // Cot: STT | (May) | Cum | Ten chi tiet | So luong | Trang thai | Vat lieu | Xu ly vat lieu | Xu ly be mat | Ghi chu
    var H0=new List<string>{"STT"}; var W0=new List<double>{9}; if(!one){ H0.Add("Máy"); W0.Add(30); } H0.Add("Cụm"); W0.Add(34); H0.Add("Tên chi tiết"); W0.Add(38); H0.AddRange(new[]{"Số lượng","Trạng thái","Vật liệu","Xử lý vật liệu","Xử lý bề mặt","Ghi chú"}); W0.AddRange(new[]{14.0,18,16,24,20,19});
    var head=H0.ToArray(); var wid=W0.ToArray(); int iq=one?3:4;
    int nc=head.Length; Func<int,string> col=i=>((char)('A'+i)).ToString(); string end=col(nc-1), mt=col(iq+2), q=col(iq), tt=col(iq+1);
    var sb=new StringBuilder("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetPr><pageSetUpPr fitToPage=\"1\"/></sheetPr><dimension ref=\"A1:"+end+tot+"\"/><sheetViews><sheetView tabSelected=\"1\" showGridLines=\"0\" workbookViewId=\"0\"><pane ySplit=\"7\" topLeftCell=\"A8\" activePane=\"bottomLeft\" state=\"frozen\"/><selection pane=\"bottomLeft\" activeCell=\"A8\" sqref=\"A8\"/></sheetView></sheetViews><sheetFormatPr defaultRowHeight=\"18\"/><cols>");
    for(int i=0;i<nc;i++) sb.Append("<col min=\""+(i+1)+"\" max=\""+(i+1)+"\" width=\""+wid[i].ToString(System.Globalization.CultureInfo.InvariantCulture)+"\" customWidth=\"1\"/>");
    sb.Append("</cols><sheetData>");
    Action<int,double,string> row=(r,h,x)=>sb.Append("<row r=\""+r+"\" ht=\""+h.ToString(System.Globalization.CultureInfo.InvariantCulture)+"\" customHeight=\"1\">"+x+"</row>");
    row(1,32,S("A1",1,title));
    string pk=string.Join(", ",picked.Take(4).ToArray())+(picked.Count>4?" và "+(picked.Count-4)+" cụm khác":"");
    row(2,19,S("A2",2,"Máy:")+S("B2",3,Cut(one?nm.Values.First():nm.Count+" máy"+(merged?" (đã cộng gộp theo tên)":""),80)));
    row(3,19,S("A3",2,"Cụm:")+S("B3",3,Cut(pk,80)));
    row(4,19,S("A4",2,"Ngày:")+S("B4",3,now.ToString("dd'/'MM'/'yyyy HH:mm")));
    row(5,19,S("A5",2,"Tổng:")+S("B5",3,rows.Sum(r=>(long)r.Qty)+" chi tiết, "+rows.Count+" loại   ("+string.Join(", ",Enumerable.Range(0,Ma.Length).Where(h=>rows.Any(r=>Hang(r)==h)).Select(h=>Tt[h]+" "+rows.Where(r=>Hang(r)==h).Sum(r=>(long)r.Qty)).ToArray())+")"+(bad>0?", "+bad+" loại chưa đặt tên (tô vàng)":"")+(rows.Any(r=>r.NoMat)?", "+rows.Count(r=>r.NoMat)+" loại chưa có vật liệu":"")));
    row(6,8,"");
    row(7,26,string.Concat(head.Select((h,i)=>S(col(i)+"7",4,h)).ToArray()));
    for(int k=0;k<rows.Count;k++){
      var r=rows[k]; int n=first+k, b=r.Bad?4:0; string m=mac(r), x=N("A"+n,5+b,k+1); int c=1, ln=1;
      if(!one){ x+=S("B"+n,6+b,m); ln=Lines(m,wid[1]); c=2; } x+=S(col(c)+n,6+b,r.Cum); ln=Math.Max(ln,Lines(r.Cum,wid[c]-2)); c++;
      ln=Math.Max(Math.Max(ln,Lines(r.Name,wid[c])),Math.Max(Lines(r.Mat,wid[iq+2]),Math.Max(Lines(r.Treat,wid[iq+3]),Lines(r.Fin,wid[iq+4])))); x+=S(col(c)+n,6+b,r.Name)+N(q+n,7+b,r.Qty)+S(tt+n,15+Hang(r),Tt[Hang(r)])+S(mt+n,6+b,r.Mat)+S(col(iq+3)+n,6+b,r.Treat)+S(col(iq+4)+n,6+b,r.Fin)+S(end+n,8+b,r.Size>0?"Gom "+r.Size+" mảnh":r.Bad?"Chưa đặt tên":r.Surf?"Chỉ có mặt":r.NoMat?"Chưa có vật liệu":""); row(n,Math.Min(400,5+15*ln),x);
    }
    string tx=S("A"+tot,13,"Tổng cộng"); for(int i=1;i<iq;i++) tx+=S(col(i)+tot,13,""); 
    tx+="<c r=\""+q+tot+"\" s=\"14\"><f>SUBTOTAL(109,"+q+first+":"+q+last+")</f><v>"+rows.Sum(r=>(long)r.Qty)+"</v></c>"+S(tt+tot,13,"")+S(mt+tot,13,"")+S(col(iq+3)+tot,13,"")+S(col(iq+4)+tot,13,"")+S(end+tot,13,""); row(tot,24,tx);
    sb.Append("</sheetData><autoFilter ref=\"A7:"+end+last+"\"/><mergeCells count=\"2\"><mergeCell ref=\"A1:"+end+"1\"/><mergeCell ref=\"A"+tot+":"+col(iq-1)+tot+"\"/></mergeCells><printOptions horizontalCentered=\"1\"/><pageMargins left=\"0.4\" right=\"0.4\" top=\"0.5\" bottom=\"0.6\" header=\"0.3\" footer=\"0.3\"/><pageSetup paperSize=\"9\" orientation=\"landscape\" fitToWidth=\"1\" fitToHeight=\"0\"/><headerFooter><oddFooter>&amp;L&amp;\"Tahoma\"&amp;9"+App.Full+"&amp;R&amp;\"Tahoma\"&amp;9Trang &amp;P / &amp;N</oddFooter></headerFooter></worksheet>");
    endCol=end; lastRow=last; return sb.ToString();
  }
  // Danh sach kem theo bo file STEP / DXF, in A4 ngang
  public static void List(string path,string title,string cum,List<XRow> rows,bool step,bool dxf,bool cat,DateTime now,List<RKq> ren){ Func<XRow,bool> thieu=x=>x.Step=="Thiếu"||x.Dxf=="Thiếu"||x.Warn;
    var H=new List<string>{"STT","Draw No","Tên chi tiết","Số lượng","Vật liệu","Treatment","Finish"}; var W=new List<double>{6,31,32,11,15,15,13}; if(step){ H.Add("File STEP"); W.Add(38); } if(dxf){ H.Add("File DXF bản vẽ"); W.Add(38); } if(cat){ H.Add("Dày"); W.Add(8); H.Add("Khổ trải (mm)"); W.Add(18); H.Add("Số góc uốn"); W.Add(12); H.Add("Lỗ tròn"); W.Add(34); H.Add("File DXF trải tấm"); W.Add(42); }
    Func<int,string> col=i=>((char)('A'+i)).ToString(); string end=col(H.Count-1); int first=8,last=first+rows.Count-1; var ci=System.Globalization.CultureInfo.InvariantCulture;
    var sb=new StringBuilder("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetPr><pageSetUpPr fitToPage=\"1\"/></sheetPr><dimension ref=\"A1:"+end+(last+1)+"\"/><sheetViews><sheetView tabSelected=\"1\" showGridLines=\"0\" workbookViewId=\"0\"><pane ySplit=\"7\" topLeftCell=\"A8\" activePane=\"bottomLeft\" state=\"frozen\"/><selection pane=\"bottomLeft\" activeCell=\"A8\" sqref=\"A8\"/></sheetView></sheetViews><sheetFormatPr defaultRowHeight=\"18\"/><cols>");
    for(int i=0;i<H.Count;i++) sb.Append("<col min=\""+(i+1)+"\" max=\""+(i+1)+"\" width=\""+W[i].ToString(ci)+"\" customWidth=\"1\"/>"); sb.Append("</cols><sheetData>"); Action<int,double,string> row=(r,h,x)=>sb.Append("<row r=\""+r+"\" ht=\""+h.ToString(ci)+"\" customHeight=\"1\">"+x+"</row>");
    row(1,32,S("A1",1,title)); row(2,19,S("A2",2,"Cụm:")+S("B2",3,Cut(cum,90))); row(3,19,S("A3",2,"Ngày:")+S("B3",3,now.ToString("dd'/'MM'/'yyyy HH:mm"))); int lack=rows.Count(thieu); row(4,19,S("A4",2,"Tổng:")+S("B4",3,rows.Count+" dòng"+(lack>0?", "+lack+" dòng thiếu file hoặc cần xem lại (tô vàng)":""))); row(5,8,""); row(6,8,""); row(7,26,string.Concat(H.Select((h,i)=>S(col(i)+"7",4,h)).ToArray()));
    for(int k=0;k<rows.Count;k++){ var x=rows[k]; int n=first+k,b=thieu(x)?4:0; string nm=x.Ten!=""?x.Ten:x.R.Creo, sf=x.SF.Count>0?string.Join("\n",x.SF.ToArray()):x.Step=="Thiếu"?"Thiếu":x.HasStep?"":"Dùng chung file của cụm hàn", df=x.DF.Count>0?string.Join("\n",x.DF.ToArray()):x.Dxf=="Thiếu"?"Thiếu":""; var v=new List<string>{Xuat.DrawNo(x),nm};
      int ln=Math.Max(Lines(nm,W[2]),Lines(v[0],W[1])); if(step) ln=Math.Max(ln,Lines(sf,W[7])); if(dxf) ln=Math.Max(ln,Math.Max(x.DF.Count,Lines(x.DF.Count>0?x.DF[0]:df,38)));
      string c=N("A"+n,5+b,k+1)+S("B"+n,6+b,v[0])+S("C"+n,6+b,nm)+N("D"+n,7+b,x.R.Qty)+S("E"+n,6+b,x.R.Mat)+S("F"+n,6+b,x.R.Treat)+S("G"+n,6+b,x.R.Fin); int q=7; if(step) c+=S(col(q++)+n,6+b,sf); if(dxf) c+=S(col(q++)+n,6+b,df); if(cat){ var h=x.H; var ic=System.Globalization.CultureInfo.InvariantCulture; string cf=x.CF==""?(x.Warn?x.Cut:""):x.CF+(h.Chu!=""?" ("+h.Chu+")":""); ln=Math.Max(ln,Math.Max(Lines(cf,42),h==null?1:Lines(h.Lo,34))); c+=S(col(q++)+n,7+b,h==null?"":HeSoK.Viet(h.Day))+S(col(q++)+n,7+b,h==null?"":h.Dai.ToString("0.0",ic)+" × "+h.Rong.ToString("0.0",ic))+S(col(q++)+n,7+b,h==null?"":h.Uon.ToString())+S(col(q++)+n,6+b,h==null?"":h.Lo)+S(col(q)+n,6+b,cf); } row(n,Math.Min(400,5+15*ln),c); }
    sb.Append("</sheetData><autoFilter ref=\"A7:"+end+last+"\"/><mergeCells count=\"1\"><mergeCell ref=\"A1:"+end+"1\"/></mergeCells><printOptions horizontalCentered=\"1\"/><pageMargins left=\"0.4\" right=\"0.4\" top=\"0.5\" bottom=\"0.6\" header=\"0.3\" footer=\"0.3\"/><pageSetup paperSize=\"9\" orientation=\"landscape\" fitToWidth=\"1\" fitToHeight=\"0\"/><headerFooter><oddFooter>&amp;L&amp;\"Tahoma\"&amp;9"+App.Full+"&amp;R&amp;\"Tahoma\"&amp;9Trang &amp;P / &amp;N</oddFooter></headerFooter></worksheet>");
    var ds=new List<string[]>{new[]{"Gửi gia công",sb.ToString(),end,last.ToString()}}; if(ren.Count>0) ds.Add(TrangRen(cum,ren,now)); Pack(path,ds);
  }
  static string[] TrangRen(string cum,List<RKq> l,DateTime now){
    var H=new[]{"STT","Draw No","Tên chi tiết","Ren","Số lỗ","ø trong 3D","ø tiêu chuẩn","Kết luận"}; var W=new[]{6.0,31,32,16,9,13,14,46}; var ci=System.Globalization.CultureInfo.InvariantCulture; int last=7+l.Count; Func<int,string> col=i=>((char)('A'+i)).ToString();
    var sb=new StringBuilder("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetPr><pageSetUpPr fitToPage=\"1\"/></sheetPr><dimension ref=\"A1:H"+last+"\"/><sheetViews><sheetView showGridLines=\"0\" workbookViewId=\"0\"><pane ySplit=\"7\" topLeftCell=\"A8\" activePane=\"bottomLeft\" state=\"frozen\"/><selection pane=\"bottomLeft\" activeCell=\"A8\" sqref=\"A8\"/></sheetView></sheetViews><sheetFormatPr defaultRowHeight=\"18\"/><cols>");
    for(int i=0;i<8;i++) sb.Append("<col min=\""+(i+1)+"\" max=\""+(i+1)+"\" width=\""+W[i].ToString(ci)+"\" customWidth=\"1\"/>"); sb.Append("</cols><sheetData>"); Action<int,double,string> row=(r,h,x)=>sb.Append("<row r=\""+r+"\" ht=\""+h.ToString(ci)+"\" customHeight=\"1\">"+x+"</row>");
    int w=l.Count(x=>x.Warn); row(1,32,S("A1",1,"KIỂM TRA REN TRONG 3D")); row(2,19,S("A2",2,"Cụm:")+S("B2",3,Cut(cum,90))); row(3,19,S("A3",2,"Ngày:")+S("B3",3,now.ToString("dd'/'MM'/'yyyy HH:mm"))); row(4,19,S("A4",2,"Tổng:")+S("B4",3,l.Count+" dòng"+(w>0?", "+w+" dòng cần xem lại (tô vàng)":""))); row(5,8,""); row(6,8,""); row(7,26,string.Concat(H.Select((h,i)=>S(col(i)+"7",4,h)).ToArray()));
    for(int k=0;k<l.Count;k++){ var x=l[k]; int n=8+k,b=x.Warn?4:0; string nm=x.X.Ten!=""?x.X.Ten:x.X.R.Creo; row(n,5+15*Math.Max(Lines(nm,32),Lines(x.Kl,46)),N("A"+n,5+b,k+1)+S("B"+n,6+b,Xuat.DrawNo(x.X))+S("C"+n,6+b,nm)+S("D"+n,7+b,x.Ren)+N("E"+n,7+b,x.So)+S("F"+n,7+b,x.D3.ToString("0.00",ci))+S("G"+n,7+b,x.Chuan>0?x.Chuan.ToString("0.00",ci):"")+S("H"+n,6+b,x.Kl)); }
    sb.Append("</sheetData><autoFilter ref=\"A7:H"+last+"\"/><mergeCells count=\"1\"><mergeCell ref=\"A1:H1\"/></mergeCells><printOptions horizontalCentered=\"1\"/><pageMargins left=\"0.4\" right=\"0.4\" top=\"0.5\" bottom=\"0.6\" header=\"0.3\" footer=\"0.3\"/><pageSetup paperSize=\"9\" orientation=\"landscape\" fitToWidth=\"1\" fitToHeight=\"0\"/><headerFooter><oddFooter>&amp;L&amp;\"Tahoma\"&amp;9"+App.Full+"&amp;R&amp;\"Tahoma\"&amp;9Trang &amp;P / &amp;N</oddFooter></headerFooter></worksheet>");
    return new[]{"Kiểm tra ren",sb.ToString(),"H",last.ToString()};
  }
  static void Pack(string path,List<string[]> sheets){
    // --- kieu dang
    Func<int,int,int,string,string,string> xf=(f,fi,bo,h,extra)=>"<xf numFmtId=\"0\" fontId=\""+f+"\" fillId=\""+fi+"\" borderId=\""+bo+"\" xfId=\"0\" applyFont=\"1\" applyFill=\"1\" applyBorder=\"1\" applyAlignment=\"1\"><alignment horizontal=\""+h+"\" vertical=\"center\""+extra+"/></xf>";
    var xs=new List<string>{xf(0,0,0,"general",""),xf(1,0,0,"center",""),xf(2,0,0,"left",""),xf(0,0,0,"left",""),xf(3,2,1,"center"," wrapText=\"1\"")};
    foreach(int fi in new[]{0,3}) xs.AddRange(new[]{xf(0,fi,1,"center",""),xf(0,fi,1,"left"," wrapText=\"1\" indent=\"1\""),xf(0,fi,1,"center",""),xf(0,fi,1,"left"," indent=\"1\"")});
    xs.Add(xf(2,4,1,"right"," indent=\"1\"")); xs.Add(xf(2,4,1,"center","")); foreach(int k in new[]{0,3,1,4,2}) xs.Add(xf(4+k,5+k,1,"center","")); // 15 gia cong, 16 ket cau, 17 mua ngoai, 18 san pham, 19 chua phan loai
    Func<string,string> fill=c=>"<fill><patternFill patternType=\"solid\"><fgColor rgb=\"FF"+c+"\"/><bgColor indexed=\"64\"/></patternFill></fill>", side=c=>"<"+c+" style=\"thin\"><color rgb=\"FF9AA5B1\"/></"+c+">";
    Func<string,string> font=ex=>"<font>"+ex+"<name val=\"Tahoma\"/><family val=\"2\"/></font>";
    string styles="<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><styleSheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><fonts count=\"9\">"
      +font("<sz val=\"10\"/><color rgb=\"FF1F2933\"/>")+font("<b/><sz val=\"18\"/><color rgb=\"FF005FAA\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF1F2933\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FFFFFFFF\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF1E6B3A\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF1F4E8C\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF9C4A00\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF5B2C83\"/>")+font("<b/><sz val=\"10\"/><color rgb=\"FF44525F\"/>")
      +"</fonts><fills count=\"10\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill>"+fill("005FAA")+fill("FFF3CD")+fill("E8EEF4")+fill("DDF3E4")+fill("DCE9F9")+fill("FFE3C2")+fill("EADDF5")+fill("E3E7EB")
      +"</fills><borders count=\"2\"><border><left/><right/><top/><bottom/><diagonal/></border><border>"+side("left")+side("right")+side("top")+side("bottom")+"<diagonal/></border></borders><cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/></cellStyleXfs><cellXfs count=\""+xs.Count+"\">"+string.Concat(xs.ToArray())+"</cellXfs><cellStyles count=\"1\"><cellStyle name=\"Normal\" xfId=\"0\" builtinId=\"0\"/></cellStyles></styleSheet>";
    const string H="<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>", R="http://schemas.openxmlformats.org/officeDocument/2006/relationships", T="application/vnd.openxmlformats-officedocument.spreadsheetml.";
    using(var fs=new FileStream(path,FileMode.Create)) using(var z=new ZipArchive(fs,ZipArchiveMode.Create)){
      Action<string,string> add=(n,s)=>{ using(var w=new StreamWriter(z.CreateEntry(n).Open(),new UTF8Encoding(false))) w.Write(s); };
      add("[Content_Types].xml",H+"<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/xl/workbook.xml\" ContentType=\""+T+"sheet.main+xml\"/>"+string.Concat(sheets.Select((s,i)=>"<Override PartName=\"/xl/worksheets/sheet"+(i+1)+".xml\" ContentType=\""+T+"worksheet+xml\"/>").ToArray())+"<Override PartName=\"/xl/styles.xml\" ContentType=\""+T+"styles+xml\"/></Types>");
      add("_rels/.rels",H+"<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\""+R+"/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>");
      Func<string,int,string,string> dn=(n,i,v)=>"<definedName name=\"_xlnm."+n+"\" localSheetId=\""+i+"\""+(n=="_FilterDatabase"?" hidden=\"1\"":"")+">'"+sheets[i][0]+"'!"+v+"</definedName>";
      add("xl/workbook.xml",H+"<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\""+R+"\"><sheets>"+string.Concat(sheets.Select((s,i)=>"<sheet name=\""+s[0]+"\" sheetId=\""+(i+1)+"\" r:id=\"rId"+(i+1)+"\"/>").ToArray())+"</sheets><definedNames>"
        +string.Concat(sheets.Select((s,i)=>dn("_FilterDatabase",i,"$A$7:$"+s[2]+"$"+s[3])).ToArray())+string.Concat(sheets.Select((s,i)=>dn("Print_Area",i,"$A$1:$"+s[2]+"$"+(int.Parse(s[3])+1))).ToArray())+string.Concat(sheets.Select((s,i)=>dn("Print_Titles",i,"$7:$7")).ToArray())+"</definedNames></workbook>");
      add("xl/_rels/workbook.xml.rels",H+"<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"+string.Concat(sheets.Select((s,i)=>"<Relationship Id=\"rId"+(i+1)+"\" Type=\""+R+"/worksheet\" Target=\"worksheets/sheet"+(i+1)+".xml\"/>").ToArray())+"<Relationship Id=\"rId"+(sheets.Count+1)+"\" Type=\""+R+"/styles\" Target=\"styles.xml\"/></Relationships>");
      add("xl/styles.xml",styles); for(int i=0;i<sheets.Count;i++) add("xl/worksheets/sheet"+(i+1)+".xml",sheets[i][1]);
    }
  }
}
