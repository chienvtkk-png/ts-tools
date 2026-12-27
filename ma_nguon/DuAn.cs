using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Du an = ten + thu muc tren may. Moi model thuoc 1 du an, file xuat ra vao thang thu muc do
public class DuAn {
  public List<string[]> L=new List<string[]>();                                                            // ten, thu muc
  public Dictionary<string,string> Model=new Dictionary<string,string>(StringComparer.OrdinalIgnoreCase);  // ten model -> ten du an
  public string Cuoi="";                                                                                   // du an dung lan truoc
  public static string Khoa(string top){ return Gom.Base(top).Trim(); }
  static string S(string s){ return (s??"").Replace('\t',' ').Replace("\r","").Replace("\n"," ").Trim().Trim('"').Trim(); }
  public void Load(string f){ L.Clear(); Model.Clear(); Cuoi=""; if(!File.Exists(f)) return; foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a[0]=="D"&&a.Length==3&&a[1]!=""&&a[2]!="") L.Add(new[]{a[1],a[2]}); else if(a[0]=="M"&&a.Length==3) Model[a[1]]=a[2]; else if(a[0]=="C"&&a.Length==2) Cuoi=a[1]; } }
  public void Save(string f){ Directory.CreateDirectory(Path.GetDirectoryName(f)); File.WriteAllText(f,"TKC\t\r\n"+string.Concat(L.Select(x=>"D\t"+S(x[0])+"\t"+S(x[1])+"\r\n").ToArray())+string.Concat(Model.Where(x=>L.Any(d=>d[0]==x.Value)).Select(x=>"M\t"+S(x.Key)+"\t"+x.Value+"\r\n").ToArray())+"C\t"+Cuoi+"\r\n",new UTF8Encoding(false)); }
  public string[] Cua(string top){ string t; return Model.TryGetValue(Khoa(top),out t)?L.FirstOrDefault(d=>d[0]==t):null; }
  static string Chu(string s){ return new string(Loai.Norm2(s).Where(char.IsLetterOrDigit).ToArray()); }
  // Doan du an cho model moi: ten model chua ten du an (hoac nguoc lai), khong thi du an dung lan truoc
  public string Doan(string top){ string m=Chu(Khoa(top)); var d=L.Where(x=>{ string c=Chu(x[0]); return c.Length>=4&&m.Length>=4&&(m.Contains(c)||c.Contains(m)); }).OrderByDescending(x=>x[0].Length).FirstOrDefault()??L.FirstOrDefault(x=>x[0]==Cuoi)??L.FirstOrDefault(); return d==null?null:d[0]; }
}
public class DuAnForm : Form {
  DataGridView g=new DataGridView(); Label info=new Label(), den=new Label(); public CheckBox Nho=new CheckBox(); string con; public string KetQua; public DuAn D; List<string> tops; public DataGridView Grid{ get{ return g; } } public string Info{ get{ return info.Text; } }
  public Func<string> Duyet; // hop chon thu muc
  // con: thu muc con (BOM, Gui gia cong). null = chi khai bao du an cho model
  public DuAnForm(DuAn d,List<string> tp,string sub,string loi){
    Func<int,int> Z=Wizard.Z; D=d; tops=tp; con=sub; Text=sub==null?"Thư mục dự án":"Lưu vào dự án nào?"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(760),Z(440)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; ShowInTaskbar=false; StartPosition=FormStartPosition.CenterParent;
    Controls.Add(new Label{Text=tp.Count==0?"Chưa mở model nào, chỉ sửa danh sách dự án":"Model: "+string.Join(", ",tp.ToArray()),Font=Wizard.Fnt("Segoe UI",10.5f,FontStyle.Bold),AutoEllipsis=true,Bounds=new Rectangle(Z(16),Z(12),Z(728),Z(26))});
    Controls.Add(new Label{Text="Bấm vào dự án của model này. Chưa có thì bấm Thêm dự án rồi chọn thư mục dự án trên máy.",ForeColor=Ui.Grey,Bounds=new Rectangle(Z(16),Z(38),Z(728),Z(24))});
    Wizard.Setup(g,new[]{"Dự án","Thư mục trên máy"},new[]{-34,-66}); g.ReadOnly=false; g.MultiSelect=false; g.SelectionMode=DataGridViewSelectionMode.FullRowSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.Bounds=new Rectangle(Z(16),Z(68),Z(728),Z(204)); foreach(var x in d.L) g.Rows.Add(x[0],x[1]);
    var add=new Btn{Text="Thêm dự án",Kind=1,Bounds=new Rectangle(Z(16),Z(282),Z(118),Z(34))}; var del=new Btn{Text="Bỏ khỏi danh sách",Kind=1,Bounds=new Rectangle(Z(142),Z(282),Z(158),Z(34))}; var tip=new Label{Text="Bấm đúp để sửa tên hoặc đường dẫn.",ForeColor=Ui.Grey,TextAlign=ContentAlignment.MiddleLeft,Bounds=new Rectangle(Z(312),Z(282),Z(432),Z(34))};
    den.Bounds=new Rectangle(Z(16),Z(322),Z(728),Z(24)); den.AutoEllipsis=true; den.ForeColor=Ui.Green; Nho.Text="Nhớ cho model này, lần sau lưu thẳng không hỏi"; Nho.Checked=true; Nho.Visible=sub!=null; Nho.Bounds=new Rectangle(Z(16),Z(348),Z(500),Z(26)); info.ForeColor=Color.Firebrick; info.Text=loi??""; info.Bounds=new Rectangle(Z(16),Z(380),Z(330),Z(48)); info.TextAlign=ContentAlignment.MiddleLeft;
    var ok=new Btn{Text=sub==null?"Lưu lựa chọn":"Lưu vào đây",Kind=0,Bounds=new Rectangle(Z(604),Z(386),Z(140),Z(38))}; var kh=new Btn{Text="Chỗ khác",Kind=1,Visible=sub!=null,Bounds=new Rectangle(Z(456),Z(386),Z(140),Z(38))}; var no=new Btn{Text="Huỷ",Kind=1,DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(356),Z(386),Z(92),Z(38))}; CancelButton=no; Controls.AddRange(new Control[]{g,add,del,tip,den,Nho,info,kh,no,ok});
    Duyet=()=>{ using(var f=new FolderBrowserDialog{Description="Chọn thư mục dự án trên máy",ShowNewFolderButton=true}) return f.ShowDialog(this)==DialogResult.OK?f.SelectedPath:null; };
    add.Click+=delegate{ string p=Duyet(); if(string.IsNullOrEmpty(p)) return; string t=new DirectoryInfo(p).Name.TrimEnd('\\'), t0=t; for(int i=2;g.Rows.Cast<DataGridViewRow>().Any(r=>(""+r.Cells[0].Value).Equals(t,StringComparison.OrdinalIgnoreCase));i++) t=t0+" ("+i+")"; Chon(g.Rows.Add(t,p)); info.Text=""; };
    del.Click+=delegate{ if(g.CurrentRow!=null){ g.Rows.Remove(g.CurrentRow); Den(); } };
    kh.Click+=delegate{ string p=Duyet(); if(!string.IsNullOrEmpty(p)){ KetQua=p; DialogResult=DialogResult.OK; } };
    ok.Click+=delegate{ Luu(); }; g.CellDoubleClick+=(o,e)=>{ if(e.RowIndex>=0&&!g.IsCurrentCellInEditMode) g.BeginEdit(true); }; g.SelectionChanged+=delegate{ Den(); }; g.CellValueChanged+=delegate{ Den(); };
    var cu=tp.Select(t=>d.Cua(t)).FirstOrDefault(x=>x!=null); string c0=cu!=null?cu[0]:d.Doan(tp.Count==0?"":tp[0]); Shown+=delegate{ for(int i=0;i<g.Rows.Count;i++) if(""+g.Rows[i].Cells[0].Value==c0){ Chon(i); return; } Den(); };
  }
  void Chon(int i){ g.ClearSelection(); g.CurrentCell=g.Rows[i].Cells[0]; g.Rows[i].Selected=true; Den(); }
  string Thu(){ return g.CurrentRow==null?"":(""+g.CurrentRow.Cells[1].Value).Trim().Trim('"').Trim(); }
  void Den(){ string t=Thu(); try{ den.Text=t==""?"":"File sẽ vào:  "+(con==null?t:Path.Combine(t,con)); }catch(ArgumentException){ den.Text=""; } }
  public void Press(string s){ Controls.OfType<Btn>().First(b=>b.Text==s).PerformClick(); }
  void Luu(){
    g.EndEdit(); if(g.CurrentRow==null){ info.Text="Chưa có dự án nào. Bấm Thêm dự án để chọn thư mục."; return; }
    var l=new List<string[]>(); foreach(DataGridViewRow r in g.Rows){ string a=(""+r.Cells[0].Value).Trim(), b=(""+r.Cells[1].Value).Trim().Trim('"').Trim(); if(a==""||b==""){ info.Text="Dự án phải có cả tên và thư mục."; return; } if(l.Any(x=>x[0].Equals(a,StringComparison.OrdinalIgnoreCase))){ info.Text="Tên dự án “"+a+"” bị trùng."; return; } l.Add(new[]{a,b}); }
    string t=Thu(), ten=(""+g.CurrentRow.Cells[0].Value).Trim(); if(t.StartsWith("http",StringComparison.OrdinalIgnoreCase)){ info.Text="Đây là link web. Hãy chọn thư mục trên máy đã đồng bộ với link đó."; return; } if(!Directory.Exists(t)){ info.Text="Không thấy thư mục này. Kiểm tra ổ mạng hoặc chọn lại."; return; }
    for(int i=0;i<D.L.Count&&D.L.Count==l.Count;i++) if(D.L[i][1]==l[i][1]&&D.L[i][0]!=l[i][0]) foreach(var k in D.Model.Where(x=>x.Value==D.L[i][0]).Select(x=>x.Key).ToList()) D.Model[k]=l[i][0]; // doi ten du an
    D.L=l; D.Cuoi=ten; if(con==null||Nho.Checked) foreach(var x in tops) D.Model[DuAn.Khoa(x)]=ten; KetQua=con==null?t:Path.Combine(t,con); DialogResult=DialogResult.OK; }
}
