using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions; using System.Windows.Forms;
// Khung ten ban ve. Quy uoc: Draw No = <ma du an>-<ma cum>-<so>-R0 ; Part name = <ten cum>-<so>
public class KRow { public string Sys="", Creo="", Ma="", Ten="", Mat="", Rev="", Treat="", Fin="", To=""; public int Qty, All; } // Qty: trong 1 bo cum ; All: ca may
public class KCum { public Node N; public string Label; }
public class KMay { public string Id, Top, Label; public List<KCum> Cums=new List<KCum>(); public List<Node> Asm=new List<Node>(); public Dictionary<string,int> Count=new Dictionary<string,int>(); }
public class KhungStore {
  // Mot chi tiet dung o 2 cum co 2 ban ve rieng, nen Ct nho theo cap "ma cum|ma chi tiet".
  // Ct: ten Creo, ma, ten, rev, treatment, finish ; May: ten may, (bo trong), ma du an, designer, check, approved ; Cum: ten cum, ma cum, so bo
  public Dictionary<string,string[]> Old=new Dictionary<string,string[]>(); // ban 0.9 nho theo chi tiet
  public Dictionary<string,string[]> Ct=new Dictionary<string,string[]>(), May=new Dictionary<string,string[]>(), Cum=new Dictionary<string,string[]>();
  static string[] Pad(IEnumerable<string> v,int n){ return v.Concat(Enumerable.Repeat("",n)).Take(n).ToArray(); }
  public void Load(string f){ if(!File.Exists(f)) return; foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length<4) continue;
      if(a[0]=="M") May[a[1]]=Pad(a.Skip(2),6); else if(a[0]=="A") Cum[a[1]]=Pad(a.Skip(2),3);
      else if(a[0]=="D") Ct[a[1]]=Pad(a.Skip(2),6); else if(a[0]=="C"&&!(a.Length==6&&Guess09(a))) Old[a[1]]=Pad(a.Skip(2),6); } }
  // Ban 0.9 tu doan ma/ten tu ten Creo roi luu lai; bo cac gia tri doan do, giu gia tri nguoi dung da sua
  static bool Guess09(string[] a){ string b=Gom.Base(a[2]), t=Regex.Replace(b,"[._]+"," ").Trim(); return (a[3]==""&&(a[4]==""||a[4]==t))||(a[3]==b&&a[4]==""); }
  public void Save(string f){ Directory.CreateDirectory(Path.GetDirectoryName(f)); Func<string,Dictionary<string,string[]>,string> w=(k,d)=>string.Concat(d.Select(m=>k+"\t"+m.Key+"\t"+string.Join("\t",m.Value)+"\r\n").ToArray()); File.WriteAllText(f,w("M",May)+w("A",Cum)+w("C",Old)+w("D",Ct),new UTF8Encoding(false)); }
  public void Fill(string cum,KRow r){
    string[] v; if(!Ct.TryGetValue(cum+"|"+r.Sys,out v)){ // du lieu 0.9: chi nhan ve cum co cung ma
      string[] c; if(!Old.TryGetValue(r.Sys,out v)||!Cum.TryGetValue(cum,out c)||c[1]==""||v[1].IndexOf("-"+c[1]+"-",StringComparison.OrdinalIgnoreCase)<0) return; }
    r.Ma=v[1]; r.Ten=v[2]; r.Rev=v[3]; r.Treat=v[4]; r.Fin=v[5]; }
  public void Put(string cum,KRow r){ string k=cum+"|"+r.Sys; if(r.Ma+r.Ten+r.Rev+r.Treat+r.Fin=="") Ct.Remove(k); else Ct[k]=new[]{r.Creo,r.Ma,r.Ten,r.Rev,r.Treat,r.Fin}; }
  public bool Drawn(string cum){ return Ct.Any(c=>c.Key.StartsWith(cum+"|")&&c.Value[1]!=""); } // cum da co ban ve rieng
  public string[] MayOf(string top){ string[] v; if(May.TryGetValue(top,out v)) return v; var last=May.Values.LastOrDefault(); return new[]{Clean(top),"1","",last==null?"":last[3],last==null?"":last[4],last==null?"":last[5]}; } // nguoi ky lay theo may gan nhat
  public string[] CumOf(Node n){ string[] v; if(Cum.TryGetValue(n.Sys,out v)) return v; string t=Clean(n.Name); return new[]{t,Short(t),"1"}; }
  // "05. Cum_dap.1" -> "Cum dap"
  public static string Clean(string n){ return Regex.Replace(Regex.Replace(Gom.Base(n),@"^\d+\s*\.\s*",""),"[._]+"," ").Trim(); }
  // "Cum uon ngang 2" -> UN2 : chu cai dau moi tu, bo tu "cum", giu so
  public static string Short(string t){ var b=new StringBuilder(); foreach(var raw in t.Split(' ','-')){ string w=Regex.Replace(raw.Replace('đ','d').Replace('Đ','D').Normalize(NormalizationForm.FormD),@"\p{Mn}",""); if(w==""||w.Equals("cum",StringComparison.OrdinalIgnoreCase)) continue; if(char.IsDigit(w[0])) b.Append(Regex.Match(w,@"^\d+").Value); else if(char.IsLetter(w[0])){ b.Append(char.ToUpperInvariant(w[0])); b.Append(Regex.Match(w,@"\d+$").Value); } } return b.ToString(); }
  public static string DrawNo(KRow r){ return r.Ma==""?"":r.Ma+(r.Rev==""?"":"-"+r.Rev); }
}
public class KhungForm : Form {
  class Item { public KMay M; public KCum C; public override string ToString(){ return C.Label; } }
  KhungStore st; Action<KMay,KCum,List<KRow>,int> save; Func<KMay,KCum,List<KRow>,string> state; Func<KMay,KCum,List<KRow>> load; DataGridView g=new DataGridView(); ComboBox cum=new ComboBox(); Label info=new Label(); System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); Item cur; List<KRow> rows=new List<KRow>();
  public TextBox May=new TextBox(), So=new TextBox(), DuAn=new TextBox(), Des=new TextBox(), Chk=new TextBox(), App_=new TextBox(), TenCum=new TextBox(), MaCum=new TextBox(), Rev=new TextBox();
  static readonly Color Amber=Color.FromArgb(176,96,0);
  void F(string s,Control c,int x,int y,int lw,int w){ Controls.Add(new Label{Text=s,TextAlign=ContentAlignment.MiddleLeft,Bounds=new Rectangle(Wizard.Z(x),Wizard.Z(y),Wizard.Z(lw),Wizard.Z(28))}); c.Bounds=new Rectangle(Wizard.Z(x+lw),Wizard.Z(y+1),Wizard.Z(w),Wizard.Z(28)); Controls.Add(c); }
  public KhungForm(List<KMay> mays,KhungStore s,string cmd,Func<KMay,KCum,List<KRow>> ld,Action<KMay,KCum,List<KRow>,int> sv,Func<KMay,KCum,List<KRow>,string> stt){
    Func<int,int> Z=Wizard.Z; st=s; save=sv; state=stt; load=ld; Text="Khung tên bản vẽ 2D"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(1060),Z(650)); MinimumSize=new Size(Z(1070),Z(500)); StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false; MinimizeBox=false;
    cum.DropDownStyle=ComboBoxStyle.DropDownList; cum.MaxDropDownItems=24; foreach(var m in mays) foreach(var c in m.Cums) cum.Items.Add(new Item{M=m,C=c});
    F("Cụm:",cum,16,12,74,420); F("Mã dự án:",DuAn,530,12,76,150); F("Số bộ:",So,780,12,62,50);
    F("Tên máy:",May,16,46,74,420); F("Designer:",Des,530,46,76,150); F("Check:",Chk,780,46,62,150);
    F("Tên cụm:",TenCum,16,80,74,240); F("Mã cụm:",MaCum,346,80,64,100); F("Approved:",App_,530,80,76,150); F("Revision:",Rev,780,80,62,50); Rev.Text="R0";
    var num=new Btn{Text="Đánh số bản vẽ",Kind=0,Bounds=new Rectangle(Z(90),Z(116),Z(150),Z(32))}; var tip=new Label{ForeColor=Ui.Grey,TextAlign=ContentAlignment.MiddleLeft,Bounds=new Rectangle(Z(250),Z(116),Z(790),Z(32))};
    Wizard.Setup(g,new[]{"Tên trong Creo","Draw No","Part name","Rev","Qty","Material","Treatment","Finish","Tờ 2D","Cả máy"},new[]{-36,-44,-44,44,44,92,92,92,74,68}); g.ReadOnly=false; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.ClipboardCopyMode=DataGridViewClipboardCopyMode.EnableWithoutHeaderText;
    foreach(int i in new[]{0,4,5,8,9}){ g.Columns[i].ReadOnly=true; g.Columns[i].DefaultCellStyle.ForeColor=Ui.Grey; } foreach(DataGridViewColumn c in g.Columns) c.SortMode=DataGridViewColumnSortMode.NotSortable;
    g.KeyDown+=(o,e)=>{ if(e.Control&&e.KeyCode==Keys.V){ try{ Paste(Clipboard.GetText()); }catch(Exception){ } e.Handled=true; } else if(e.KeyCode==Keys.Delete){ foreach(DataGridViewCell c in g.SelectedCells) if(!c.ReadOnly) c.Value=""; e.Handled=true; } };
    var ok=new Btn{Text="Lưu và sao chép lệnh",Kind=0}; var no=new Btn{Text="Đóng",DialogResult=DialogResult.Cancel}; CancelButton=no; Controls.AddRange(new Control[]{num,tip,g,info,ok,no});
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height; g.Bounds=new Rectangle(Z(16),Z(156),w-Z(32),h-Z(156)-Z(76)); info.Bounds=new Rectangle(Z(16),h-Z(70),w-Z(350),Z(64)); ok.Bounds=new Rectangle(w-Z(16)-Z(190),h-Z(56),Z(190),Z(38)); no.Bounds=new Rectangle(w-Z(16)-Z(290),h-Z(56),Z(92),Z(38)); }; Resize+=delegate{ lay(); }; lay();
    Action ex=()=>{ tip.Text="Dòng trống sẽ thành:  "+(DuAn.Text.Trim()==""?"<mã dự án>":DuAn.Text.Trim())+"-"+(MaCum.Text.Trim()==""?"<mã cụm>":MaCum.Text.Trim())+"-01-"+Rev.Text.Trim()+"    |    "+(TenCum.Text.Trim()==""?"<tên cụm>":TenCum.Text.Trim())+"-01"; }; foreach(var b in new[]{DuAn,MaCum,TenCum,Rev}) b.TextChanged+=delegate{ ex(); }; ex();
    cum.SelectedIndexChanged+=delegate{ t.Stop(); Keep(); Show((Item)cum.SelectedItem); }; So.TextChanged+=delegate{ if(cur!=null&&g.Rows.Count==rows.Count) for(int i=0;i<rows.Count;i++) g.Rows[i].Cells[4].Value=(rows[i].Qty*N()).ToString("00"); };
    num.Click+=delegate{ Number(); };
    ok.Click+=delegate{ int q; if(!int.TryParse(So.Text.Trim(),out q)||q<1){ Tell("Số bộ phải là số nguyên từ 1 trở lên.",Color.Firebrick); return; } Keep(); var cs=new HashSet<string>(mays.SelectMany(m=>m.Cums).Select(c=>c.N.Sys)); var dup=st.Ct.Where(c=>c.Value[1]!=""&&cs.Contains(c.Key.Split('|')[0])).Select(c=>c.Value[1]).GroupBy(x=>x,StringComparer.OrdinalIgnoreCase).Where(x=>x.Count()>1).Select(x=>x.Key).ToArray(); int nul=rows.Count(r=>r.Ma==""); save(cur.M,cur.C,rows,N());
      try{ Clipboard.SetText(cmd); }catch(Exception){ } t.Start(); Tell("✓  Đã lưu, đã sao chép lệnh. Mở đúng bản vẽ của cụm “"+T(TenCum.Text)+"” trong "+cur.M.Label.Split('·')[0].Trim()+", dán lệnh vào ô nhập lệnh rồi Enter."+(dup.Length>0?"\nChú ý: Draw No bị trùng: "+string.Join(", ",dup):nul>0?"\nCòn "+nul+" chi tiết của cụm này chưa có Draw No.":""),dup.Length+nul>0?Amber:Ui.Green); };
    t.Interval=1000; t.Tick+=delegate{ if(cur==null) return; Keep(); string r=state(cur.M,cur.C,rows); if(r!=null){ t.Stop(); Paint2(); Tell(r,r.StartsWith("✓")?Ui.Green:Color.Firebrick); } }; FormClosed+=delegate{ if(cur!=null){ Keep(); save(cur.M,cur.C,null,1); } t.Dispose(); };
    // mo san cum co it nhat 1 chi tiet nam sau cap may, neu co
    int first=0; for(int i=0;i<cum.Items.Count;i++) if(((Item)cum.Items[i]).C.N!=((Item)cum.Items[i]).M.Asm[0]){ first=i; break; } cum.SelectedIndex=first;
  }
  void Tell(string s,Color c){ info.Text=s; info.ForeColor=c; }
  int N(){ int q; return int.TryParse(So.Text.Trim(),out q)&&q>0?q:1; }
  static string T(object v){ return (""+v).Trim().Replace("\t"," ").Replace("\r"," ").Replace("\n"," "); }
  void Number(){
    g.EndEdit(); string da=T(DuAn.Text), mc=T(MaCum.Text), tc=T(TenCum.Text); if(da==""||mc==""||tc==""){ Tell("Hãy điền Mã dự án, Tên cụm và Mã cụm trước.",Color.Firebrick); return; }
    Keep(); string p=da+"-"+mc+"-"; int max=0; foreach(var ma in st.Ct.Values.Select(x=>x[1])){ int v; if(ma.StartsWith(p,StringComparison.OrdinalIgnoreCase)&&int.TryParse(ma.Substring(p.Length),out v)) max=Math.Max(max,v); }
    int n=0; foreach(var r in rows){ if(r.Ma==""){ r.Ma=p+(++max).ToString("00"); n++; if(Regex.IsMatch(r.Ten,"^"+Regex.Escape(tc)+@"-\d+$")) r.Ten=""; } if(r.Ten==""&&r.Ma.StartsWith(p,StringComparison.OrdinalIgnoreCase)) r.Ten=tc+"-"+r.Ma.Substring(p.Length); if(r.Rev=="") r.Rev=T(Rev.Text); }
    Paint2(); Keep(); Tell(n>0?"✓  Đã đánh số "+n+" chi tiết. Số đã có được giữ nguyên.":"Mọi chi tiết của cụm này đã có Draw No.",Ui.Green);
  }
  void Keep(){ if(cur==null) return; g.EndEdit(); for(int i=0;i<rows.Count&&i<g.Rows.Count;i++){ var r=rows[i]; var c=g.Rows[i].Cells; r.Ma=T(c[1].Value); r.Ten=T(c[2].Value); r.Rev=T(c[3].Value); r.Treat=T(c[6].Value); r.Fin=T(c[7].Value); }
    foreach(var r in rows) st.Put(cur.C.N.Sys,r); st.May.Remove(cur.M.Top); st.May[cur.M.Top]=new[]{T(May.Text),"",T(DuAn.Text),T(Des.Text),T(Chk.Text),T(App_.Text)}; if(cur.C.N.Sys!="") st.Cum[cur.C.N.Sys]=new[]{T(TenCum.Text),T(MaCum.Text),N().ToString()}; }
  void Show(Item k){
    cur=null; rows=load(k.M,k.C); var v=st.MayOf(k.M.Top); May.Text=v[0]; DuAn.Text=v[2]; Des.Text=v[3]; Chk.Text=v[4]; App_.Text=v[5]; var c=st.CumOf(k.C.N); TenCum.Text=c[0]; MaCum.Text=c[1]; So.Text=c[2]==""?"1":c[2]; cur=k; Paint2();
    int inst; k.M.Count.TryGetValue(k.C.N.Sys,out inst); var sub=Skip(k.C.N,st).Select(n=>n.Name).ToArray();
    Tell(rows.Count+" chi tiết gia công. Qty là số lượng trong 1 cụm này."+(inst>1?" Máy có "+inst+" cụm giống nhau.":"")+(sub.Length>0?"\nKhông gồm cụm con đã có bản vẽ riêng: "+string.Join(", ",sub):""),Ui.Grey);
  }
  // Cum con da danh so rieng thi khong tinh lai trong cum cha, de tong cac cum = tong ca may
  public static List<Node> Skip(Node n,KhungStore st){ var o=new List<Node>(); foreach(var k in n.Kids) if(!k.Part&&!k.Gom){ if(st.Drawn(k.Sys)) o.Add(k); else o.AddRange(Skip(k,st)); } return o; }
  void Paint2(){
    g.Rows.Clear(); foreach(var r in rows){ int n=g.Rows.Add(r.Creo,r.Ma,r.Ten,r.Rev,(r.Qty*N()).ToString("00"),r.Mat==""?"Chưa gán":r.Mat,r.Treat,r.Fin,r.To,r.All.ToString("00")); if(r.To=="Chưa có") g.Rows[n].Cells[8].Style.ForeColor=Amber; if(r.Mat=="") g.Rows[n].Cells[5].Style.ForeColor=Amber; }
  }
  public void Paste(string s){
    if(g.CurrentCell==null||string.IsNullOrEmpty(s)) return; g.EndEdit(); var ls=s.Replace("\r","").TrimEnd('\n').Split('\n'); var sel=g.SelectedCells.Cast<DataGridViewCell>().Where(c=>!c.ReadOnly).ToList();
    if(ls.Length==1&&ls[0].IndexOf('\t')<0&&sel.Count>1){ foreach(var c in sel) c.Value=ls[0].Trim(); return; }
    int r0=sel.Count>0?sel.Min(c=>c.RowIndex):g.CurrentCell.RowIndex, c0=sel.Count>0?sel.Min(c=>c.ColumnIndex):g.CurrentCell.ColumnIndex;
    for(int i=0;i<ls.Length&&r0+i<g.Rows.Count;i++){ var f=ls[i].Split('\t'); for(int k=0;k<f.Length&&c0+k<g.Columns.Count;k++) if(!g.Columns[c0+k].ReadOnly) g.Rows[r0+i].Cells[c0+k].Value=f[k].Trim(); }
  }
  public DataGridView Grid{ get{ return g; } } public ComboBox Cum{ get{ return cum; } } public void Press(string b){ foreach(Control c in Controls) if(c is Btn&&c.Text==b) ((Btn)c).PerformClick(); } public string Info{ get{ return info.Text; } }
}
