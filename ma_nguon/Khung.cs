using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions; using System.Windows.Forms;
// Thong tin khung ten ban ve cua mot chi tiet gia cong
public class KRow { public string Sys="", Creo="", Ma="", Ten="", Mat="", Rev="", To=""; public int Qty; }
public class KMay { public string Id, Top, Label; public List<KRow> Rows=new List<KRow>(); public List<Node> Asm=new List<Node>(); public Dictionary<string,int> Count=new Dictionary<string,int>(); }
public class KhungStore {
  public Dictionary<string,string[]> Ct=new Dictionary<string,string[]>(), May=new Dictionary<string,string[]>(); // ma noi dung -> ten Creo, ma, ten, rev ; may -> ten may, so may
  Dictionary<string,string[]> byName=new Dictionary<string,string[]>(StringComparer.OrdinalIgnoreCase);
  static readonly Regex Code=new Regex(@"^[A-Za-z]{1,8}[-_.]?\d");
  public void Load(string f){ if(!File.Exists(f)) return; foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length==4&&a[0]=="M") May[a[1]]=new[]{a[2],a[3]}; if(a.Length==6&&a[0]=="C") Put(a[1],new[]{a[2],a[3],a[4],a[5]}); } }
  public void Put(string sys,string[] v){ Ct[sys]=v; if(!Bom.IsDefault(v[0])) byName[Gom.Base(v[0])]=v; }
  public void Save(string f){ Directory.CreateDirectory(Path.GetDirectoryName(f)); File.WriteAllText(f,string.Concat(May.Select(m=>"M\t"+m.Key+"\t"+string.Join("\t",m.Value)+"\r\n").ToArray())+string.Concat(Ct.Select(c=>"C\t"+c.Key+"\t"+string.Join("\t",c.Value)+"\r\n").ToArray()),new UTF8Encoding(false)); }
  // Da nhap truoc do thi dung lai; chua thi doan: ten Creo giong ma ban ve -> o Ma, khong thi -> o Ten
  public void Fill(KRow r){
    string[] v; if(Ct.TryGetValue(r.Sys,out v)||(!Bom.IsDefault(r.Creo)&&byName.TryGetValue(Gom.Base(r.Creo),out v))){ r.Ma=v[1]; r.Ten=v[2]; r.Rev=v[3]; return; }
    string b=Gom.Base(r.Creo); if(Bom.IsDefault(r.Creo)) return; if(Code.IsMatch(b)) r.Ma=b; else r.Ten=Regex.Replace(b,"[._]+"," ").Trim();
  }
}
public class KhungForm : Form {
  List<KMay> mays; KhungStore st; Action<bool> save; Func<string> state; DataGridView g=new DataGridView(); ComboBox may=new ComboBox(); TextBox ten=new TextBox(), so=new TextBox(), rev=new TextBox(), pre=new TextBox(); Label info=new Label(); System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); KMay cur;
  static Label L(string s,int x,int y,int w){ return new Label{Text=s,TextAlign=ContentAlignment.MiddleLeft,Bounds=new Rectangle(Wizard.Z(x),Wizard.Z(y),Wizard.Z(w),Wizard.Z(28))}; }
  static void At(Control c,int x,int y,int w){ c.Bounds=new Rectangle(Wizard.Z(x),Wizard.Z(y),Wizard.Z(w),Wizard.Z(28)); }
  public KhungForm(List<KMay> m,KhungStore s,string cmd,Action<bool> sv,Func<string> stt){
    Func<int,int> Z=Wizard.Z; mays=m; st=s; save=sv; state=stt; Text="Khung tên bản vẽ 2D"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(980),Z(620)); MinimumSize=new Size(Z(900),Z(480)); StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false; MinimizeBox=false;
    may.DropDownStyle=ComboBoxStyle.DropDownList; foreach(var x in m) may.Items.Add(x.Label); At(may,88,14,330); At(ten,506,14,300); At(so,884,14,60);
    At(pre,196,50,120); At(rev,560,50,60); var num=new Btn{Text="Đánh mã",Bounds=new Rectangle(Z(324),Z(49),Z(94),Z(30))}; var rv=new Btn{Text="Điền cho dòng trống",Bounds=new Rectangle(Z(628),Z(49),Z(160),Z(30))}; rev.Text="00";
    Wizard.Setup(g,new[]{"Tên trong Creo","Mã chi tiết","Tên chi tiết","Vật liệu","SL","Rev","Tờ 2D"},new[]{-40,-35,-45,120,50,60,130}); g.ReadOnly=false; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.ClipboardCopyMode=DataGridViewClipboardCopyMode.EnableWithoutHeaderText;
    foreach(int i in new[]{0,3,4,6}){ g.Columns[i].ReadOnly=true; g.Columns[i].DefaultCellStyle.ForeColor=Ui.Grey; } foreach(DataGridViewColumn c in g.Columns) c.SortMode=DataGridViewColumnSortMode.NotSortable;
    g.KeyDown+=(o,e)=>{ if(e.Control&&e.KeyCode==Keys.V){ try{ Paste(Clipboard.GetText()); }catch(Exception){ } e.Handled=true; } else if(e.KeyCode==Keys.Delete){ foreach(DataGridViewCell c in g.SelectedCells) if(!c.ReadOnly) c.Value=""; e.Handled=true; } };
    var ok=new Btn{Text="Lưu và sao chép lệnh",Kind=0}; var no=new Btn{Text="Đóng",DialogResult=DialogResult.Cancel}; CancelButton=no;
    Controls.AddRange(new Control[]{L("Máy:",16,14,70),may,L("Tên máy:",432,14,74),ten,L("Số máy:",818,14,64),so,L("Mã trống bắt đầu bằng:",16,50,178),pre,num,L("Revision:",490,50,70),rev,rv,g,info,ok,no});
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height; g.Bounds=new Rectangle(Z(16),Z(90),w-Z(32),h-Z(90)-Z(76)); info.Bounds=new Rectangle(Z(16),h-Z(70),w-Z(350),Z(64)); ok.Bounds=new Rectangle(w-Z(16)-Z(190),h-Z(56),Z(190),Z(38)); no.Bounds=new Rectangle(w-Z(16)-Z(290),h-Z(56),Z(92),Z(38)); }; Resize+=delegate{ lay(); }; lay();
    may.SelectedIndexChanged+=delegate{ Keep(); Show(may.SelectedIndex); }; so.TextChanged+=delegate{ Qty(); };
    num.Click+=delegate{ g.EndEdit(); string p=pre.Text.Trim(); if(p==""){ Tell("Hãy nhập phần đầu của mã, ví dụ P05D0205-",Color.Firebrick); return; } var used=new HashSet<string>(g.Rows.Cast<DataGridViewRow>().Select(r=>(""+r.Cells[1].Value).Trim()),StringComparer.OrdinalIgnoreCase); int k=1,n=0; foreach(DataGridViewRow r in g.Rows) if((""+r.Cells[1].Value).Trim()==""){ while(used.Contains(p+k.ToString("00"))) k++; r.Cells[1].Value=p+k.ToString("00"); used.Add(p+k.ToString("00")); n++; } Tell("Đã đánh mã cho "+n+" chi tiết.",Ui.Green); };
    rv.Click+=delegate{ g.EndEdit(); foreach(DataGridViewRow r in g.Rows) if((""+r.Cells[5].Value).Trim()=="") r.Cells[5].Value=rev.Text.Trim(); };
    ok.Click+=delegate{ int q; if(!int.TryParse(so.Text.Trim(),out q)||q<1){ Tell("Số máy phải là số nguyên từ 1 trở lên.",Color.Firebrick); return; } Keep(); var dup=cur.Rows.Where(r=>r.Ma!="").GroupBy(r=>r.Ma,StringComparer.OrdinalIgnoreCase).Where(x=>x.Count()>1).Select(x=>x.Key).ToArray(); save(true);
      try{ Clipboard.SetText(cmd); }catch(Exception){ } t.Start(); Tell("✓  Đã lưu, đã sao chép lệnh. Mở bản vẽ trong Annotation của "+cur.Label.Split('·')[0].Trim()+", dán lệnh vào ô nhập lệnh rồi Enter."+(dup.Length>0?"\nChú ý: mã bị trùng: "+string.Join(", ",dup):""),dup.Length>0?Color.FromArgb(176,96,0):Ui.Green); };
    t.Interval=1000; t.Tick+=delegate{ string r=state(); if(r!=null){ t.Stop(); int k=may.SelectedIndex; Keep(); Show(k); Tell(r,Ui.Green); } }; FormClosed+=delegate{ if(cur!=null){ Keep(); save(false); } t.Dispose(); };
    may.SelectedIndex=0;
  }
  void Tell(string s,Color c){ info.Text=s; info.ForeColor=c; }
  int N(){ int q; return int.TryParse(so.Text.Trim(),out q)&&q>0?q:1; }
  void Qty(){ if(cur==null||g.Rows.Count!=cur.Rows.Count) return; for(int i=0;i<cur.Rows.Count;i++) g.Rows[i].Cells[4].Value=cur.Rows[i].Qty*N(); }
  static string C(DataGridViewRow r,int i){ return (""+r.Cells[i].Value).Trim().Replace("\t"," ").Replace("\r"," ").Replace("\n"," "); }
  void Keep(){ if(cur==null) return; g.EndEdit(); for(int i=0;i<cur.Rows.Count&&i<g.Rows.Count;i++){ var r=cur.Rows[i]; r.Ma=C(g.Rows[i],1); r.Ten=C(g.Rows[i],2); r.Rev=C(g.Rows[i],5); st.Put(r.Sys,new[]{r.Creo,r.Ma,r.Ten,r.Rev}); } st.May[cur.Top]=new[]{ten.Text.Trim().Replace("\t"," "),N().ToString()}; }
  void Show(int i){
    cur=null; var m=mays[i]; string[] v; if(!st.May.TryGetValue(m.Top,out v)) v=new[]{Gom.Base(m.Top),"1"}; ten.Text=v[0]; so.Text=v[1]; g.Rows.Clear();
    foreach(var r in m.Rows){ int n=g.Rows.Add(r.Creo,r.Ma,r.Ten,r.Mat==""?"Chưa gán":r.Mat,r.Qty*N(),r.Rev,r.To==""?"":r.To); if(r.To=="Chưa có") g.Rows[n].Cells[6].Style.ForeColor=Color.FromArgb(176,96,0); if(r.Mat=="") g.Rows[n].Cells[3].Style.ForeColor=Color.FromArgb(176,96,0); }
    cur=m; Tell(m.Rows.Count+" chi tiết gia công. Bấm ô để sửa; dán được cả cột từ Excel (Ctrl+V).",Ui.Grey);
  }
  public void Paste(string s){
    if(g.CurrentCell==null||string.IsNullOrEmpty(s)) return; g.EndEdit(); var ls=s.Replace("\r","").TrimEnd('\n').Split('\n'); var sel=g.SelectedCells.Cast<DataGridViewCell>().Where(c=>!c.ReadOnly).ToList();
    if(ls.Length==1&&ls[0].IndexOf('\t')<0&&sel.Count>1){ foreach(var c in sel) c.Value=ls[0].Trim(); return; } // mot gia tri vao nhieu o
    int r0=sel.Count>0?sel.Min(c=>c.RowIndex):g.CurrentCell.RowIndex, c0=sel.Count>0?sel.Min(c=>c.ColumnIndex):g.CurrentCell.ColumnIndex;
    for(int i=0;i<ls.Length&&r0+i<g.Rows.Count;i++){ var f=ls[i].Split('\t'); for(int k=0;k<f.Length&&c0+k<g.Columns.Count;k++) if(!g.Columns[c0+k].ReadOnly) g.Rows[r0+i].Cells[c0+k].Value=f[k].Trim(); }
  }
  public DataGridView Grid{ get{ return g; } } public void Press(string b){ foreach(Control c in Controls) if(c is Btn&&c.Text==b) ((Btn)c).PerformClick(); } public string Info{ get{ return info.Text; } } public TextBox Prefix{ get{ return pre; } } public TextBox Machines{ get{ return so; } }
}
