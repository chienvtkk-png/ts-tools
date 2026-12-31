using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions; using System.Windows.Forms;
// Khung ten ban ve. Quy uoc: Draw No = <ma du an>-<ma cum>-<so>-R0 ; Part name = <ten cum>-<so>
public class KRow { public string Sys="", Creo="", Ma="", Ten="", Mat="", Rev="", Treat="", Fin="", To="", MTreat="", MFin=""; public int Qty, All, Depth; public bool Asm, Flat, Bth; public string Loai="", So=""; public string[] Buoc={"","",""}; public KRow Par; public KRow Par0{ get{ return Bth?Par:null; } } } // Qty: trong 1 bo cum ; All: ca may
public class KCum { public Node N; public string Label; }
public class KMay { public string Id, Top, Label; public List<KCum> Cums=new List<KCum>(); public List<Node> Asm=new List<Node>(); public Dictionary<string,int> Count=new Dictionary<string,int>(); }
public class KhungStore {
  // Mot chi tiet dung o 2 cum co 2 ban ve rieng, nen Ct nho theo cap "ma cum|ma chi tiet".
  // Ct: ten Creo, ma, ten, rev, treatment, finish ; May: ten may, (bo trong), ma du an, designer, check, approved ; Cum: ten cum, ma cum, so bo
  // Loai cum con, khoa "ma cum|ma cum con": H = han, G = han roi gia cong lai, L = lap rap, K = khong ra ban ve rieng.
  // Quy uoc AMA TECH cho loai G: ban ve gia cong sau han giu so goc (-01), ban tong han la -01(BTH), khoa chi tiet = ma cum han + "#BTH"
  public Dictionary<string,string> Loai=new Dictionary<string,string>();
  public Dictionary<string,string[]> Old=new Dictionary<string,string[]>(); // ban 0.9 nho theo chi tiet
  public Dictionary<string,string[]> Ct=new Dictionary<string,string[]>(), May=new Dictionary<string,string[]>(), Cum=new Dictionary<string,string[]>();
  static string[] Pad(IEnumerable<string> v,int n){ return v.Concat(Enumerable.Repeat("",n)).Take(n).ToArray(); }
  public void Load(string f){ if(!File.Exists(f)) return; foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length<4) continue;
      if(a[0]=="F") Loai[a[1]]="K"; else if(a[0]=="G") Loai[a[1]]="G"; else if(a[0]=="T") Loai[a[1]]=a[2]; else if(a[1].EndsWith("#GC")) continue; else if(a[0]=="M") May[a[1]]=Pad(a.Skip(2),6); else if(a[0]=="A") Cum[a[1]]=Pad(a.Skip(2),3);
      else if(a[0]=="D") Ct[a[1]]=Pad(a.Skip(2),6); else if(a[0]=="C"&&!(a.Length==6&&Guess09(a))) Old[a[1]]=Pad(a.Skip(2),6); } }
  // Ban 0.9 tu doan ma/ten tu ten Creo roi luu lai; bo cac gia tri doan do, giu gia tri nguoi dung da sua
  static bool Guess09(string[] a){ string b=Gom.Base(a[2]), t=Regex.Replace(b,"[._]+"," ").Trim(); return (a[3]==""&&(a[4]==""||a[4]==t))||(a[3]==b&&a[4]==""); }
  public void Save(string f){ Directory.CreateDirectory(Path.GetDirectoryName(f)); Func<string,Dictionary<string,string[]>,string> w=(k,d)=>string.Concat(d.Select(m=>k+"\t"+m.Key+"\t"+string.Join("\t",m.Value)+"\r\n").ToArray()); File.WriteAllText(f,w("M",May)+w("A",Cum)+w("C",Old)+w("D",Ct)+string.Concat(Loai.Select(x=>"T\t"+x.Key+"\t"+x.Value+"\t1\r\n").ToArray()),new UTF8Encoding(false)); }
  void Fill0(string cum,KRow r){
    string[] v; if(!Ct.TryGetValue(cum+"|"+r.Sys,out v)){ // du lieu 0.9: chi nhan ve cum co cung ma
      string[] c; if(!Old.TryGetValue(r.Sys,out v)||!Cum.TryGetValue(cum,out c)||c[1]==""||v[1].IndexOf("-"+c[1]+"-",StringComparison.OrdinalIgnoreCase)<0) return; }
    r.Ma=v[1]; r.Ten=v[2]; r.Rev=v[3]; r.Treat=v[4]; r.Fin=v[5]; }
  // Treatment, Finish: lay theo model, tru khi da sua rieng trong khung ten
  public void Fill(string cum,KRow r){ Fill0(cum,r); if(r.Treat=="") r.Treat=r.MTreat; if(r.Fin=="") r.Fin=r.MFin; }
  public void Put(string cum,KRow r){ string k=cum+"|"+r.Sys, t=r.Treat==r.MTreat?"":r.Treat, f=r.Fin==r.MFin?"":r.Fin; if(r.Ma+r.Ten+r.Rev+t+f=="") Ct.Remove(k); else Ct[k]=new[]{r.Creo,r.Ma,r.Ten,r.Rev,t,f}; }
  public bool Drawn(string cum){ return Ct.Any(c=>c.Key.StartsWith(cum+"|")&&c.Value[1]!=""); } // cum da co ban ve rieng
  public string[] MayOf(string top){ string[] v; if(May.TryGetValue(top,out v)) return v; var last=May.Values.LastOrDefault(); return new[]{Clean(top),"","",last==null?"":last[3],last==null?"":last[4],last==null?"":last[5]}; } // nguoi ky lay theo may gan nhat
  public string[] CumOf(Node n){ string[] v; if(Cum.TryGetValue(n.Sys,out v)) return v; string t=Clean(n.Name); return new[]{t,Short(t),"1"}; }
  // "05. Cum_dap.1" -> "Cum dap"
  public static string Clean(string n){ n=Regex.Replace(Gom.BoDuoi(Gom.Base(n)),@"\.(stp|step|igs|iges|x_t|x_b)$","",RegexOptions.IgnoreCase); return Regex.Replace(Regex.Replace(n,@"^(\d+\s*\.\s*)+",""),"[._]+"," ").Trim(); }
  // "Cum uon ngang 2" -> UN2 : chu cai dau moi tu, bo tu "cum", giu so
  public static string Short(string t){ var b=new StringBuilder(); foreach(var raw in t.Split(' ','-')){ string w=Regex.Replace(raw.Replace('đ','d').Replace('Đ','D').Normalize(NormalizationForm.FormD),@"\p{Mn}",""); if(w==""||w.Equals("cum",StringComparison.OrdinalIgnoreCase)) continue; if(char.IsDigit(w[0])) b.Append(Regex.Match(w,@"^\d+").Value); else if(char.IsLetter(w[0])){ b.Append(char.ToUpperInvariant(w[0])); b.Append(Regex.Match(w,@"\d+$").Value); } } return b.ToString(); }
  public static string DrawNo(KRow r){ return r.Ma==""?"":r.Ma+(r.Rev==""?"":"-"+r.Rev); }
}
public class KhungForm : Form, IBan { DateTime tu=DateTime.MinValue; public bool Ban{ get{ return t.Enabled&&(DateTime.UtcNow-tu).TotalSeconds<120; } }
  class Item { public KMay M; public KCum C; public override string ToString(){ return C.Label; } }
  KhungStore st; Action<KMay,KCum,List<KRow>,int> save; Func<KMay,KCum,List<KRow>,string> state; Func<KMay,KCum,List<KRow>> load; DataGridView g=new DataGridView(); ComboBox cum=new ComboBox(); public ComboBox Qt=new ComboBox(); public Func<string,bool> Ask; public static Func<KMay,string> guiCmd; public ComboBox Lo=new ComboBox(); bool quiet; Label tip; Label info=new Label(); System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); Item cur; List<KRow> rows=new List<KRow>();
  public TextBox May=new TextBox(), So=new TextBox(), DuAn=new TextBox(), TenCum=new TextBox(), MaCum=new TextBox(), Rev=new TextBox(); public ComboBox Des=new ComboBox(), Chk=new ComboBox(), App_=new ComboBox(); public static List<string> Ky=new List<string>();
  static readonly Color Amber=Color.FromArgb(176,96,0);
  void F(string s,Control c,int x,int y,int lw,int w){ Controls.Add(new Label{Text=s,TextAlign=ContentAlignment.MiddleLeft,Bounds=new Rectangle(Wizard.Z(x),Wizard.Z(y),Wizard.Z(lw),Wizard.Z(28))}); c.Bounds=new Rectangle(Wizard.Z(x+lw),Wizard.Z(y+1),Wizard.Z(w),Wizard.Z(28)); Controls.Add(c); }
  public KhungForm(List<KMay> mays,KhungStore s,string cmd,Func<KMay,KCum,List<KRow>> ld,Action<KMay,KCum,List<KRow>,int> sv,Func<KMay,KCum,List<KRow>,string> stt){
    Func<int,int> Z=Wizard.Z; st=s; save=sv; state=stt; load=ld; Text="Khung tên bản vẽ 2D"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(1060),Z(650)); MinimumSize=new Size(Z(1070),Z(500)); StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false; MinimizeBox=false;
    cum.DropDownStyle=ComboBoxStyle.DropDownList; cum.MaxDropDownItems=24; foreach(var m in mays) foreach(var c in m.Cums) cum.Items.Add(new Item{M=m,C=c});
    F("Cụm:",cum,16,12,74,420); F("Mã dự án:",DuAn,530,12,76,150); F("Qty là:",Qt,780,12,62,150); F("Số bộ:",So,1006-66,80,52,40); Qt.DropDownStyle=ComboBoxStyle.DropDownList; Qt.Items.AddRange(new object[]{"Của 1 cụm","Cả máy"}); Qt.SelectedIndex=0; Ask=m=>MessageBox.Show(this,m,"Khung tên",MessageBoxButtons.YesNo,MessageBoxIcon.Question,MessageBoxDefaultButton.Button2)==DialogResult.Yes;
    foreach(var q in new[]{Des,Chk,App_}){ q.DropDownStyle=ComboBoxStyle.DropDown; foreach(var n in Ky) q.Items.Add(n); }
    F("Tên máy:",May,16,46,74,420); F("Designer:",Des,530,46,76,150); F("Check:",Chk,780,46,62,150);
    F("Tên cụm:",TenCum,16,80,74,240); F("Mã cụm:",MaCum,346,80,64,100); F("Approved:",App_,530,80,76,150); F("Revision:",Rev,780,80,62,50); Rev.Text="R0";
    var num=new Btn{Text="Đánh số bản vẽ",Kind=0,Bounds=new Rectangle(Z(90),Z(116),Z(150),Z(32))}; var re=new Btn{Text="Đánh lại từ đầu",Kind=1,Bounds=new Rectangle(Z(248),Z(116),Z(128),Z(32))}; Lo.DropDownStyle=ComboBoxStyle.DropDownList; Lo.Items.AddRange(LoName); Lo.Enabled=false; F("Cụm con là:",Lo,388,117,82,190); tip=new Label{ForeColor=Ui.Grey,TextAlign=ContentAlignment.MiddleLeft,Font=Wizard.Fnt("Segoe UI",9f),Bounds=new Rectangle(Z(674),Z(112),Z(376),Z(40))};
    Wizard.Setup(g,new[]{"Tên trong Creo","Draw No","Part name","Rev","Qty","Material","Treatment","Finish","Số tờ","Tờ 2D","Cả máy"},new[]{-36,-46,-42,42,42,84,84,68,74,74,64}); g.ReadOnly=false; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.ClipboardCopyMode=DataGridViewClipboardCopyMode.EnableWithoutHeaderText;
    foreach(int i in new[]{0,4,5,8,9,10}){ g.Columns[i].ReadOnly=true; g.Columns[i].DefaultCellStyle.ForeColor=Ui.Grey; } foreach(DataGridViewColumn c in g.Columns) c.SortMode=DataGridViewColumnSortMode.NotSortable;
    g.KeyDown+=(o,e)=>{ if(e.Control&&e.KeyCode==Keys.V){ try{ Paste(Clipboard.GetText()); }catch(Exception){ } e.Handled=true; } else if(e.KeyCode==Keys.Delete){ foreach(DataGridViewCell c in g.SelectedCells) if(!c.ReadOnly) c.Value=""; e.Handled=true; } };
    var ok=new Btn{Text="Lưu và cập nhật bản vẽ",Kind=0}; var no=new Btn{Text="Đóng",DialogResult=DialogResult.Cancel}; CancelButton=no; Controls.AddRange(new Control[]{num,re,tip,g,info,ok,no});
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height; int tr=Z(156)+(bar.On?Z(40):0); bar.Bounds=new Rectangle(Z(16),Z(156),w-Z(32),Z(36)); g.Bounds=new Rectangle(Z(16),tr,w-Z(32),h-tr-Z(76)); info.Bounds=new Rectangle(Z(16),h-Z(70),w-Z(350),Z(64)); ok.Bounds=new Rectangle(w-Z(16)-Z(190),h-Z(56),Z(190),Z(38)); no.Bounds=new Rectangle(w-Z(16)-Z(290),h-Z(56),Z(92),Z(38)); }; Resize+=delegate{ lay(); }; lay();
    foreach(var b in new[]{DuAn,MaCum,TenCum,Rev}) b.TextChanged+=delegate{ Hint(); };
    cum.SelectedIndexChanged+=delegate{ t.Stop(); Keep(); Show((Item)cum.SelectedItem); }; So.TextChanged+=delegate{ if(cur!=null&&g.Rows.Count==rows.Count) for(int i=0;i<rows.Count;i++) g.Rows[i].Cells[4].Value=QS(rows[i]); }; Qt.SelectedIndexChanged+=delegate{ So.Enabled=!Whole; if(cur==null) return; Keep(); Paint2(); QTell(); };
    g.CurrentCellChanged+=delegate{ LoSync(); }; g.CellEndEdit+=(o,e)=>{ if(cur!=null&&e.ColumnIndex==1&&e.RowIndex<rows.Count) Moved(rows[e.RowIndex],T(g.Rows[e.RowIndex].Cells[1].Value)); };
    num.Click+=delegate{ Number(false); }; re.Click+=delegate{ if(Ask("Xoá mọi Draw No và Part name đang có của cụm “"+T(TenCum.Text)+"” rồi đánh số lại theo bậc?\n\nNếu bản vẽ đã phát hành thì mã sẽ đổi khác so với bản đã phát.")) Number(true); }; Lo.SelectedIndexChanged+=delegate{ if(!quiet) SetLoai(LoKey[Lo.SelectedIndex]); };
    ok.Click+=delegate{ int q; if(!int.TryParse(So.Text.Trim(),out q)||q<1){ Tell("Số bộ phải là số nguyên từ 1 trở lên.",Color.Firebrick); return; } Keep(); var cs=new HashSet<string>(mays.SelectMany(m=>m.Cums).Select(c=>c.N.Sys)); var dup=st.Ct.Where(c=>c.Value[1]!=""&&cs.Contains(c.Key.Split('|')[0])).Select(c=>c.Value[1]).GroupBy(x=>x,StringComparer.OrdinalIgnoreCase).Where(x=>x.Count()>1).Select(x=>x.Key).ToArray(); Paint2(); int nul=rows.Count(r=>r.Ma==""&&!r.Flat); save(cur.M,cur.C,rows,Whole?0:N());
      try{ Clipboard.SetText(cmd); }catch(Exception){ } tu=DateTime.UtcNow; t.Start(); string them=(dup.Length>0?"\nChú ý: Draw No bị trùng: "+string.Join(", ",dup):nul>0?"\nCòn "+nul+" dòng của cụm này chưa có Draw No.":""); var mau=dup.Length+nul>0?Amber:Ui.Green; string noi=cur.M.Label.Split('·')[0].Trim(), tc=T(TenCum.Text); Tell("Đã lưu, đang gửi vào Creo…"+them,Ui.Grey); Noi.Gui(this,guiCmd(cur.M),n=>{ if(!t.Enabled) return; Tell((n>0?"✓  Đã lưu và gửi vào "+noi+". Bản vẽ của cụm “"+tc+"” phải đang mở ở đó.":"✓  Đã lưu, đã sao chép lệnh. Mở bản vẽ của cụm “"+tc+"” trong "+noi+", dán lệnh vào ô nhập lệnh rồi Enter.")+them,mau); }); };
    t.Interval=1000; t.Tick+=delegate{ if(cur==null) return; Keep(); string r=state(cur.M,cur.C,rows); if(r!=null){ t.Stop(); Paint2(); Tell(r,r.StartsWith("✓")?Ui.Green:Color.Firebrick); } }; FormClosed+=delegate{ if(cur!=null){ Keep(); save(cur.M,cur.C,null,1); } t.Dispose(); };
    // mo san cum co it nhat 1 chi tiet nam sau cap may, neu co
    int first=0; for(int i=0;i<cum.Items.Count;i++){ var it=(Item)cum.Items[i]; if(it.C.N!=it.M.Asm[0]&&ld(it.M,it.C).Count>0){ first=i; break; } } cum.SelectedIndex=first;
  }
  // Chon san cum cua ban ve dang mo. Khong thay thi bao
  ThanhChua bar=new ThanhChua(); public ThanhChua Bar{ get{ return bar; } }
  public void ChonTheo(List<string> sys,int soTo){ int i=ThanhChua.Tim(cum.Items.Cast<Item>().Select(x=>x.C).ToList(),sys); if(i>=0) cum.SelectedIndex=i; else if(soTo>0) Tell("Bản vẽ đang mở không gắn với chi tiết 3D nào trong Creo này. Hãy nạp cả 3D của bản vẽ rồi bấm lại.",Amber); }
  public void NoiChua(Func<KMay,KCum,List<string>> dem,Action<KMay,KCum> xep){ Controls.Add(bar); Action xem=()=>{ bar.Dat(cur==null?new List<string>():dem(cur.M,cur.C)); OnResize(EventArgs.Empty); }; cum.SelectedIndexChanged+=delegate{ xem(); }; bar.Bam=()=>{ xep(cur.M,cur.C); Keep(); Show(cur); xem(); }; xem(); }
  void Tell(string s,Color c){ info.Text=s; info.ForeColor=c; }
  int N(){ int q; return int.TryParse(So.Text.Trim(),out q)&&q>0?q:1; }
  static string T(object v){ return (""+v).Trim().Replace("\t"," ").Replace("\r"," ").Replace("\n"," "); }
  static readonly string[] LoName={"Hàn","Hàn, gia công lại sau hàn","Lắp ráp","Không ra bản vẽ riêng"}, LoKey={"H","G","L","K"};
  bool Whole{ get{ return Qt.SelectedIndex==1; } }
  string QS(KRow r){ return (Whole?r.All:r.Qty*N()).ToString("00"); }
  KRow Sel(){ return cur!=null&&g.CurrentCell!=null&&g.CurrentCell.RowIndex<rows.Count&&g.Rows.Count==rows.Count?rows[g.CurrentCell.RowIndex]:null; }
  void LoSync(){ var r=Sel(); if(r!=null&&r.Bth) r=r.Par; quiet=true; bool lob=r!=null&&r.Asm; if(!lob&&Lo.Focused) ActiveControl=null; Lo.Enabled=lob; Lo.SelectedIndex=Lo.Enabled?Array.IndexOf(LoKey,r.Loai):-1; quiet=false; Hint(); }
  // Dong dang chon: cac dong "i/N Buoc..." se ghi o goc tren ban ve; chua co thi hien mau Draw No
  void Hint(){ var r=Sel(); var b=r==null?new string[0]:r.Buoc.Where(x=>x!="").ToArray(); tip.Text=b.Length>0?string.Join("\n",b.Skip(b.Length>2?1:0).ToArray()):"Từ "+(T(DuAn.Text)==""?"<mã dự án>":T(DuAn.Text))+"-"+(T(MaCum.Text)==""?"<mã cụm>":T(MaCum.Text))+"-01"; }
  static KRow Up(KRow r){ var a=r.Par; while(a!=null&&a.Flat) a=a.Par; return a; }
  // So to va dong cong doan theo quy uoc AMA TECH: 1 + ba cap hai chu so; N = so chi tiet + ban tong han + ban gia cong sau han (neu co)
  void Calc(){
    string root="-"+T(MaCum.Text)+"-"; foreach(var r in rows){ r.So=""; r.Buoc=new[]{"","",""}; if(r.Flat||r.Ma=="") continue;
      int i=r.Ma.IndexOf(root,StringComparison.OrdinalIgnoreCase); if(i<0||root=="--") continue; string x=r.Ma.Substring(i+root.Length); bool bth=x.EndsWith("(BTH)"); if(bth) x=x.Substring(0,x.Length-5);
      var c=x.Split('-'); if(c.Length>3||!c.All(y=>Regex.IsMatch(y,@"^\d{1,2}$"))||(bth&&c.Length>1)) continue; r.So="1"+string.Concat(c.Select(y=>y.PadLeft(2,'0')).ToArray()).PadRight(6,'0'); if(bth) r.So=r.So.Substring(0,6)+"1"; }
    var kids=rows.Where(r=>!r.Flat&&!r.Bth&&Up(r)!=null).GroupBy(Up).ToDictionary(x=>x.Key,x=>x.OrderBy(r=>r.Ma,StringComparer.Ordinal).ToList());
    Func<KRow,int> total=a=>{ List<KRow> v; return (kids.TryGetValue(a,out v)?v.Count:0)+(a.Loai=="G"?2:1); }; Func<KRow,bool> weld=a=>a.Loai=="H"||a.Loai=="G";
    foreach(var r in rows){ if(r.Flat) continue; var b=new List<string>(); var me=r.Bth?r.Par:r;
      if(me.Asm&&weld(me)){ int n=total(me); b.Add(r.Bth?(n-1)+"/"+n+" Bước 2: Bản tổng hàn":me.Loai=="G"?n+"/"+n+" Bước 3: Gia công sau hàn":n+"/"+n+" Bước 2: Bản tổng hàn"); }
      for(KRow c=me,a=Up(me);a!=null;c=a,a=Up(a)) if(weld(a)) b.Insert(0,(kids[a].IndexOf(c)+1)+"/"+total(a)+" Bước 1: Gia công chi tiết trước hàn");
      for(int i=0;i<3&&i<b.Count;i++) r.Buoc[i]=b[i]; }
  }
  static bool Under(KRow r,KRow a){ for(var p=r.Par;p!=null;p=p.Par) if(p==a) return true; return false; }
  // Ca may: chi tiet co ban ve o nhieu cum thi moi ban ve deu ghi tong, de bi lam thua
  void QTell(){
    if(!Whole){ Tell("Qty trên bản vẽ là số lượng trong 1 cụm này.",Ui.Grey); return; }
    var me=cur.C.N.Sys; var two=rows.Where(r=>!r.Asm&&!r.Bth&&st.Ct.Any(c=>c.Value[1]!=""&&c.Key.EndsWith("|"+r.Sys)&&c.Key!=me+"|"+r.Sys)).Select(r=>r.Creo).ToArray();
    Tell("Qty trên bản vẽ là tổng trong cả máy."+(two.Length>0?"\nChú ý: "+string.Join(", ",two.Take(4).ToArray())+(two.Length>4?"…":"")+" còn có bản vẽ ở cụm khác. Hai bản vẽ cùng ghi tổng cả máy thì xưởng dễ làm thừa.":""),two.Length>0?Amber:Ui.Grey);
  }
  // Doi so ban ve cha (-02 -> -03): cac ban ve con doi theo (-02-01 -> -03-01)
  public void Moved(KRow a,string now){
    string old=a.Ma, tc=T(TenCum.Text), p=T(DuAn.Text)+"-"+T(MaCum.Text)+"-"; Keep(); if(old==""||now==""||old==now) return;
    foreach(var r in rows){ if(r!=a&&!(a.Asm&&Under(r,a)&&(r.Ma.StartsWith(old+"-",StringComparison.OrdinalIgnoreCase)||r.Ma.StartsWith(old+"(",StringComparison.OrdinalIgnoreCase)))) continue; string was=r==a?old:r.Ma; if(r!=a) r.Ma=now+r.Ma.Substring(old.Length);
      if(was.StartsWith(p,StringComparison.OrdinalIgnoreCase)&&r.Ma.StartsWith(p,StringComparison.OrdinalIgnoreCase)&&r.Ten==tc+"-"+was.Substring(p.Length)) r.Ten=tc+"-"+r.Ma.Substring(p.Length); }
    for(int i=0;i<rows.Count&&i<g.Rows.Count;i++){ g.Rows[i].Cells[1].Value=rows[i].Ma; g.Rows[i].Cells[2].Value=rows[i].Ten; } Keep();
  }
  void SetLoai(string to){
    var a=Sel(); if(a!=null&&a.Bth) a=a.Par; if(a==null||!a.Asm||a.Loai==to) return; Keep(); string key=cur.C.N.Sys+"|"+a.Sys; bool flat=to=="K"||a.Loai=="K"; // doi co/khong co ban ve thi so ben trong phai danh lai
    var hit=rows.Where(r=>r==a||Under(r,a)).ToList(); if(flat&&hit.Any(r=>r.Ma!="")&&!Ask("Draw No của “"+a.Creo.Trim()+"” và các chi tiết bên trong sẽ bị xoá để đánh số lại. Tiếp tục?")){ LoSync(); return; }
    if(flat) foreach(var r in hit){ r.Ma=""; r.Ten=""; } Keep2(); st.Loai[key]=to; if(to!="G") st.Ct.Remove(key+"#BTH"); bool num=!flat&&a.Ma!="";
    rows=load(cur.M,cur.C); int at=rows.FindIndex(r=>r.Sys==a.Sys); g.CurrentCell=null; Paint2(); if(num) Number(false); g.CurrentCell=g.Rows[at].Cells[0]; Keep(); LoSync();
    string nm="“"+a.Creo.Trim()+"” "; Tell(to=="K"?nm+"không có bản vẽ riêng. Chi tiết bên trong đánh số chung với cấp trên. Bấm Đánh số bản vẽ.":to=="G"?nm+"có hai bản vẽ: gia công sau hàn"+(num?" "+rows[at].Ma:"")+" và bản tổng hàn (BTH).\nTrong 2D, số tờ bản gia công nhỏ hơn bản tổng hàn (ví dụ 1010000 và 1010001).":nm+(to=="H"?"là cụm hàn, chỉ có bản tổng hàn.":"là cụm lắp ráp, không ghi các dòng Bước hàn.")+(num?"":" Bấm Đánh số bản vẽ."),Ui.Grey);
  }
  void Keep2(){ foreach(var r in rows) st.Put(cur.C.N.Sys,r); }
  // Theo cay Creo: chi tiet va cum con cung cap danh -01, -02... ; ben trong cum con -02 la -02-01, -02-02... ; sau hon thi them bac
  void Number(bool all){
    g.EndEdit(); string da=T(DuAn.Text), mc=T(MaCum.Text), tc=T(TenCum.Text); if(da==""||mc==""||tc==""){ Tell("Hãy điền Mã dự án, Tên cụm và Mã cụm trước.",Color.Firebrick); return; }
    var up=st.Ct.FirstOrDefault(c=>c.Key.EndsWith("|"+cur.C.N.Sys)&&c.Value[1]!=""); if(up.Key!=null&&!Ask("Cụm này đã là bản vẽ "+up.Value[1]+" trong một cụm lớn hơn. Đánh số riêng ở đây sẽ tách nó khỏi cụm đó. Tiếp tục?")) return;
    if(up.Key!=null){ string uc=up.Key.Split('|')[0]+"|", um=up.Value[1]; foreach(var x in st.Ct.Where(c=>c.Key.StartsWith(uc)&&(c.Value[1]==um||c.Value[1].StartsWith(um+"-",StringComparison.OrdinalIgnoreCase)||c.Value[1].StartsWith(um+"(",StringComparison.OrdinalIgnoreCase))).Select(c=>c.Key).ToArray()) st.Ct.Remove(x); }
    Keep(); if(all) { foreach(var r in rows){ r.Ma=""; r.Ten=""; } Paint2(); Keep(); }
    string root=da+"-"+mc+"-"; var max=new Dictionary<string,int>(StringComparer.OrdinalIgnoreCase); int n=0;
    foreach(var r in rows){ if(r.Flat) continue; if(r.Bth&&r.Ma==""){ r.Ma=r.Par.Ma+"(BTH)"; n++; if(Regex.IsMatch(r.Ten,"^"+Regex.Escape(tc)+@"(-\d+)+(\(BTH\)|-GC)$")) r.Ten=""; } // rows theo thu tu cay: cha luon dung truoc con
      if(r.Ma==""){ var a=r.Par; while(a!=null&&a.Flat) a=a.Par; string p=a==null?root:a.Ma+"-"; int m;
        if(!max.TryGetValue(p,out m)) foreach(var ma in st.Ct.Values.Select(x=>x[1])){ int v; if(ma.StartsWith(p,StringComparison.OrdinalIgnoreCase)&&Regex.IsMatch(ma.Substring(p.Length),@"^\d+$")&&int.TryParse(ma.Substring(p.Length),out v)) m=Math.Max(m,v); }
        max[p]=++m; r.Ma=p+m.ToString("00"); n++; if(Regex.IsMatch(r.Ten,"^"+Regex.Escape(tc)+@"(-\d+)+$")) r.Ten=""; }
      if(r.Ten==""&&r.Ma.StartsWith(root,StringComparison.OrdinalIgnoreCase)) r.Ten=tc+"-"+r.Ma.Substring(root.Length); if(r.Rev=="") r.Rev=T(Rev.Text); }
    Paint2(); Keep(); int bad=rows.Count(r=>{ var a=r.Par; while(a!=null&&a.Flat) a=a.Par; return a!=null&&!r.Flat&&!r.Bth&&!r.Ma.StartsWith(a.Ma+"-",StringComparison.OrdinalIgnoreCase); });
    Tell((n>0?"✓  Đã đánh số "+n+" bản vẽ."+(all?"":" Số đã có được giữ nguyên."):"Mọi dòng của cụm này đã có Draw No.")+(bad>0?"\n"+bad+" chi tiết trong cụm con còn mang số cũ, chưa theo bậc. Muốn đổi thì bấm Đánh lại từ đầu.":""),bad>0?Amber:Ui.Green);
  }
  void Keep(){ if(cur==null) return; g.EndEdit(); for(int i=0;i<rows.Count&&i<g.Rows.Count;i++){ var r=rows[i]; if(r.Flat) continue; var c=g.Rows[i].Cells; r.Ma=T(c[1].Value); r.Ten=T(c[2].Value); r.Rev=T(c[3].Value); r.Treat=T(c[6].Value); r.Fin=T(c[7].Value); }
    foreach(var r in rows) st.Put(cur.C.N.Sys,r); st.May.Remove(cur.M.Top); st.May[cur.M.Top]=new[]{T(May.Text),Whole?"M":"",T(DuAn.Text),T(Des.Text),T(Chk.Text),T(App_.Text)}; if(cur.C.N.Sys!="") st.Cum[cur.C.N.Sys]=new[]{T(TenCum.Text),T(MaCum.Text),N().ToString()}; }
  void Show(Item k){
    cur=null; rows=load(k.M,k.C); var v=st.MayOf(k.M.Top); Qt.SelectedIndex=v[1]=="M"?1:0; So.Enabled=!Whole; May.Text=v[0]; DuAn.Text=v[2]; Des.Text=v[3]; Chk.Text=v[4]; App_.Text=v[5]; var c=st.CumOf(k.C.N); TenCum.Text=c[0]; MaCum.Text=c[1]; So.Text=c[2]==""?"1":c[2]; cur=k; Paint2(); LoSync(); if(Whole){ QTell(); if(info.ForeColor==Amber) return; }
    int inst; k.M.Count.TryGetValue(k.C.N.Sys,out inst); var sub=Skip(k.C.N,st).Select(n=>n.Name).ToArray();
    int na=rows.Count(r=>r.Asm); Tell(rows.Count(r=>!r.Asm&&!r.Bth)+" chi tiết gia công"+(na>0?", "+na+" cụm con":"")+". Qty là "+(Whole?"tổng trong cả máy.":"số lượng trong 1 cụm này.")+(inst>1?" Máy có "+inst+" cụm giống nhau.":"")+(sub.Length>0?"\nKhông gồm cụm con đã có bản vẽ riêng: "+string.Join(", ",sub):""),Ui.Grey);
  }
  // Cum con da danh so rieng thi khong tinh lai trong cum cha, de tong cac cum = tong ca may
  public static List<Node> Skip(Node n,KhungStore st){ var o=new List<Node>(); foreach(var k in n.Kids) if(!k.Part&&!k.Gom){ if(st.Drawn(k.Sys)) o.Add(k); else o.AddRange(Skip(k,st)); } return o; }
  public static bool Fit(KRow r){ return r.So!=""&&r.To.Split(new[]{", "},StringSplitOptions.None).Any(x=>x.Split(' ')[0]==r.So); }
  void Paint2(){
    Calc(); int fit=rows.Count(Fit), got=rows.Count(r=>r.To!=""&&r.To!="Chưa có"); var at=g.CurrentCell==null?Point.Empty:g.CurrentCellAddress; g.Rows.Clear();
    foreach(var r in rows){ int n=g.Rows.Add(new string(' ',r.Depth*5)+r.Creo,r.Ma,r.Ten,r.Rev,r.Flat?"":QS(r),r.Mat==""?r.Asm||r.Bth?"":"Chưa gán":r.Mat,r.Treat,r.Fin,r.Flat?"":r.So,r.Flat?"":r.To,r.Flat?"":r.All.ToString("00")); var row=g.Rows[n];
      if(r.To=="Chưa có"||(fit*2>=got&&r.To!=""&&r.So!=""&&!Fit(r))) row.Cells[9].Style.ForeColor=Amber; if(r.Mat==""&&!r.Asm&&!r.Bth) row.Cells[5].Style.ForeColor=Amber;
      if(r.Asm){ row.Cells[0].Style.Font=Wizard.Fnt("Segoe UI",9.5f,FontStyle.Bold); if(r.Flat){ row.ReadOnly=true; row.Cells[1].Value="Không ra bản vẽ"; row.Cells[1].Style.ForeColor=Ui.Grey; } else row.Cells[0].Style.ForeColor=Ui.Ink; } }
    if(at.Y>=0&&at.Y<g.Rows.Count&&at.X>=0) g.CurrentCell=g.Rows[at.Y].Cells[at.X]; LoSync();
  }
  public void Paste(string s){
    if(g.CurrentCell==null||string.IsNullOrEmpty(s)) return; g.EndEdit(); var ls=s.Replace("\r","").TrimEnd('\n').Split('\n'); var sel=g.SelectedCells.Cast<DataGridViewCell>().Where(c=>!c.ReadOnly).ToList();
    if(ls.Length==1&&ls[0].IndexOf('\t')<0&&sel.Count>1){ foreach(var c in sel) c.Value=ls[0].Trim(); return; }
    int r0=sel.Count>0?sel.Min(c=>c.RowIndex):g.CurrentCell.RowIndex, c0=sel.Count>0?sel.Min(c=>c.ColumnIndex):g.CurrentCell.ColumnIndex;
    for(int i=0;i<ls.Length&&r0+i<g.Rows.Count;i++){ var f=ls[i].Split('\t'); for(int k=0;k<f.Length&&c0+k<g.Columns.Count;k++) if(!g.Columns[c0+k].ReadOnly) g.Rows[r0+i].Cells[c0+k].Value=f[k].Trim(); }
  }
  public DataGridView Grid{ get{ return g; } } public ComboBox Cum{ get{ return cum; } } public void Press(string b){ foreach(Control c in Controls) if(c is Btn&&c.Text==b) ((Btn)c).PerformClick(); } public string Info{ get{ return info.Text; } }
}
// Thanh nhac chi tiet chua phan loai cua cum dang chon, bam 1 lan la tinh het la gia cong
public class ThanhChua : Panel {
  Label l=new Label(); Btn b=new Btn(); public Action Bam; public string Chu{ get{ return on?l.Text:""; } } bool on; public bool On{ get{ return on; } }
  public ThanhChua(){ BackColor=Color.FromArgb(255,243,224); Visible=false; l.ForeColor=Color.FromArgb(140,74,0); l.TextAlign=ContentAlignment.MiddleLeft; l.AutoEllipsis=true; b.Text="Tính hết là gia công"; b.Font=Wizard.Fnt("Segoe UI",9f); b.Click+=delegate{ if(Bam!=null) Bam(); }; Controls.Add(l); Controls.Add(b); Resize+=delegate{ int bw=Wizard.Z(158); b.Bounds=new Rectangle(Width-bw-Wizard.Z(4),Wizard.Z(3),bw,Height-Wizard.Z(6)); l.Bounds=new Rectangle(Wizard.Z(10),0,Math.Max(10,Width-bw-Wizard.Z(24)),Height); }; }
  public void Dat(List<string> t){ on=t.Count>0; Visible=on; l.Text=t.Count+" loại chưa phân loại nên chưa có trong bảng: "+string.Join(", ",t.ToArray()); }
  public void An1(){ b.PerformClick(); }
  // cum nho nhat chua nhieu chi tiet cua ban ve nhat; -1 neu khong co
  public static int Tim(List<KCum> l,List<string> sys){ var s=new HashSet<string>(sys.Where(x=>x!="")); if(s.Count==0) return -1; int best=-1,bn=0,bs=0; for(int i=0;i<l.Count;i++){ var t=new HashSet<string>(); Nhat(l[i].N,t); int n=t.Count(x=>s.Contains(x)); if(n>bn||n==bn&&n>0&&t.Count<bs){ best=i; bn=n; bs=t.Count; } } return best; }
  static void Nhat(Node n,HashSet<string> t){ t.Add(n.Sys); if(n.Sys2!="") t.Add(n.Sys2); foreach(var c in n.Kids) Nhat(c,t); }
}
