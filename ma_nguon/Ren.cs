using System; using System.Collections.Generic; using System.Drawing; using System.Globalization; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Bang mui khoan cho lo ren he met, va du lieu ren doc tu 3D cua Creo
public class RDong { public double D, P, Khoan; }
public class Ren1 { public string Ten=""; public double D, Loi, P, R; public bool Trong=true, Met=true, CoVt; public V3 L, G; }
public class RKq { public XRow X; public string Ren="", Kl=""; public int So; public double D3, Chuan; public bool Warn; }
public class BangRen {
  static readonly CultureInfo Ci=CultureInfo.InvariantCulture; public List<RDong> L=Goc();
  // Mui khoan taro thong dung (ISO 2306)
  public static List<RDong> Goc(){ return "2 .4 1.6;2.5 .45 2.05;3 .5 2.5;4 .7 3.3;5 .8 4.2;6 1 5;8 1.25 6.8;8 1 7;10 1.5 8.5;10 1.25 8.8;10 1 9;12 1.75 10.2;12 1.5 10.5;12 1.25 10.8;14 2 12;14 1.5 12.5;16 2 14;16 1.5 14.5;18 2.5 15.5;18 1.5 16.5;20 2.5 17.5;20 1.5 18.5;22 2.5 19.5;24 3 21;24 2 22;27 3 24;30 3.5 26.5".Split(';').Select(x=>x.Split(' ').Select(y=>double.Parse(y,Ci)).ToArray()).Select(a=>new RDong{D=a[0],P=a[1],Khoan=a[2]}).ToList(); }
  public void Load(string f){ L=Goc(); if(!File.Exists(f)) return; var l=new List<RDong>(); foreach(var a in Session.Decode(File.ReadAllBytes(f)).Split('\n').Select(x=>x.TrimEnd('\r').Split('\t'))){ double d,p,k; if(a.Length>=3&&HeSoK.So(a[0],out d)&&HeSoK.So(a[1],out p)&&HeSoK.So(a[2],out k)) l.Add(new RDong{D=d,P=p,Khoan=k}); } if(l.Count>0) L=l; }
  public void Save(string f){ File.WriteAllText(f,string.Concat(L.Select(x=>HeSoK.Viet(x.D)+"\t"+HeSoK.Viet(x.P)+"\t"+HeSoK.Viet(x.Khoan)+"\r\n").ToArray()),new UTF8Encoding(false)); }
  public double Khoan(Ren1 r){ if(!r.Met) return double.NaN; var x=L.FirstOrDefault(y=>Math.Abs(y.D-r.D)<0.01&&Math.Abs(y.P-r.P)<0.01); return x==null?double.NaN:x.Khoan; }
  // Buoc lon la buoc lon nhat trong bang cua cung duong kinh
  public string Ten(Ren1 r){ if(!r.Met) return r.Ten!=""?r.Ten:"ren inch"; var s=L.Where(y=>Math.Abs(y.D-r.D)<0.01).ToList(); bool lon=r.P<=0||(s.Count>0&&Math.Abs(s.Max(y=>y.P)-r.P)<0.01); return "M"+HeSoK.Viet(r.D)+(lon?"":"x"+HeSoK.Viet(r.P)); }
  static V3 Vt(string[] a,int i,ref bool ok){ double x,y,z; if(HeSoK.So(a[i],out x)&&HeSoK.So(a[i+1],out y)&&HeSoK.So(a[i+2],out z)) return new V3(x,y,z); ok=false; return new V3(); }
  // R, ma chi tiet, INNER/OUTER, d, loi, buoc, ten, ban kinh, 3 toa do rieng, 3 toa do chung
  public static Dictionary<string,List<Ren1>> Doc(string t){
    var o=new Dictionary<string,List<Ren1>>(); foreach(var a in t.Split('\n').Select(x=>x.TrimEnd('\r').Split('\t'))){ if(a[0]!="R"||a.Length<14) continue; var r=new Ren1{Trong=a[2].ToUpperInvariant()!="OUTER",Ten=a[6]=="NIL"?"":a[6],CoVt=true}; r.Met=HeSoK.So(a[3],out r.D)&&r.D>0&&HeSoK.So(a[5],out r.P)&&r.P>0; HeSoK.So(a[4],out r.Loi); if(!HeSoK.So(a[7],out r.R)||r.R<=0) continue; r.L=Vt(a,8,ref r.CoVt); r.G=Vt(a,11,ref r.CoVt);
      List<Ren1> l; if(!o.TryGetValue(a[1],out l)) o[a[1]]=l=new List<Ren1>(); if(r.CoVt&&l.Any(x=>x.CoVt&&(x.G-r.G).Len<0.01&&Math.Abs(x.R-r.R)<0.01)) continue; l.Add(r); } return o; }
  public List<RKq> Xet(XRow x){
    var o=new List<RKq>(); foreach(var g in x.Ren.GroupBy(r=>(r.Trong?"":"ren ngoài ")+Ten(r)+"|"+Math.Round(2*r.R,2).ToString(Ci))){ var r=g.First(); double d3=Math.Round(2*r.R,3), k=Khoan(r); var q=new RKq{X=x,Ren=g.Key.Split('|')[0],So=g.Count(),D3=d3};
      if(!r.Met) q.Kl="Ren inch: chưa có trong bảng, hãy tự kiểm tra"; else if(!r.Trong){ q.Chuan=r.D; q.Warn=Math.Abs(d3-r.D)>0.3; q.Kl=q.Warn?"3D khác đường kính ngoài của ren":"Đúng"; }
      else if(double.IsNaN(k)){ q.Warn=true; q.Kl="Chưa có trong Bảng ren"; } else { q.Chuan=k; if(Math.Abs(d3-k)<=0.06) q.Kl="Đúng"; else if(Math.Abs(d3-r.D)<=0.06){ q.Warn=true; q.Kl="3D đang vẽ theo đường kính ngoài"; } else if(d3>=r.D-1.3*r.P&&d3<=r.D-0.9*r.P) q.Kl="Chấp nhận, lệch "+Math.Abs(d3-k).ToString("0.00",Ci)+" mm so với mũi khoan"; else { q.Warn=true; q.Kl="3D khác đường kính lỗ ren"; } } o.Add(q); }
    return o; }
  // Dua lo ren tren hinh trai ve duong kinh mui khoan. Nhan lo theo vi tri 3D; Creo co the xuat STEP theo toa do rieng hoac chung.
  public string Ap(HinhTrai h,List<Ren1> ren){
    var lo=h.Cat.Where(d=>d.K=='C').ToList(); var tr=ren.Where(r=>r.Trong).ToList(); foreach(var d in lo) d.Ren=null; string note="";
    if(tr.Count>0&&lo.Count>0){ Func<Doan,Ren1,V3,bool> hop=(d,r,p)=>{ var v=p-d.O3; return (v-d.Z3*v.Dot(d.Z3)).Len<0.05&&d.R>=r.R-0.02&&d.R<=Math.Max(r.R,r.D/2)+1.5; }; Func<Func<Ren1,V3>,int> dem=f=>tr.Count(r=>r.CoVt&&lo.Any(d=>hop(d,r,f(r)))); int a=dem(r=>r.L),b=dem(r=>r.G);
      if(a+b>0){ foreach(var r in tr.Where(r=>r.CoVt)) foreach(var d in lo) if(hop(d,r,a>=b?r.L:r.G)) d.Ren=r; }
      else foreach(var g in tr.GroupBy(r=>Math.Round(r.R,2))){ var c=lo.Where(d=>Math.Abs(d.R-g.Key)<0.02).ToList(); if(c.Count==g.Count()&&g.Select(Ten).Distinct().Count()==1) foreach(var d in c) d.Ren=g.First(); else if(c.Count>0) note="không rõ lỗ nào là lỗ ren "+Ten(g.First()); }
      foreach(var d in lo.Where(d=>d.Ren!=null)){ double k=Khoan(d.Ren); if(double.IsNaN(k)) note="ren "+Ten(d.Ren)+" chưa có trong Bảng ren"; else { h.DienTich+=Math.PI*(d.R*d.R-k*k/4); d.R=k/2; } } }
    h.Lo=string.Join(", ",lo.GroupBy(d=>d.Ren==null?"ø"+(2*d.R).ToString("0.##",Ci):Ten(d.Ren)+" (khoan "+(2*d.R).ToString("0.##",Ci)+")").OrderBy(g=>g.Key,StringComparer.Ordinal).Select(g=>g.Count()+"×"+g.Key).ToArray()); return note; }
}
public class BangRenForm : Form {
  DataGridView g=new DataGridView(); Label info=new Label(); public List<RDong> Result; public DataGridView Grid{ get{ return g; } } public string Info{ get{ return info.Text; } }
  public BangRenForm(BangRen b){
    Func<int,int> Z=Wizard.Z; Text="Bảng ren"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(520),Z(560)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false;
    Controls.Add(new Label{Text="Đường kính mũi khoan trước khi taro, hệ mét. DXF trải tấm cắt lỗ ren theo cột Mũi khoan.",ForeColor=Ui.Grey,Bounds=new Rectangle(Z(16),Z(10),Z(488),Z(42))});
    Wizard.Setup(g,new[]{"Ren M","Bước (mm)","Mũi khoan (mm)"},new[]{-30,-30,-40}); g.ReadOnly=false; g.AllowUserToAddRows=true; g.AllowUserToDeleteRows=true; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.Bounds=new Rectangle(Z(16),Z(54),Z(488),Z(424)); Do(b.L);
    var ok=new Btn{Text="Lưu",Kind=0,Bounds=new Rectangle(Z(404),Z(506),Z(100),Z(38))}; var no=new Btn{Text="Huỷ",Kind=1,DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(310),Z(506),Z(86),Z(38))}; var re=new Btn{Text="Về mặc định",Kind=1,Bounds=new Rectangle(Z(16),Z(506),Z(120),Z(38))}; CancelButton=no; info.Bounds=new Rectangle(Z(16),Z(480),Z(488),Z(24)); info.ForeColor=Color.Firebrick; Controls.AddRange(new Control[]{g,ok,no,re,info}); ok.Click+=delegate{ Luu(); }; re.Click+=delegate{ Do(BangRen.Goc()); };
  }
  void Do(List<RDong> l){ g.Rows.Clear(); foreach(var x in l) g.Rows.Add(HeSoK.Viet(x.D),HeSoK.Viet(x.P),HeSoK.Viet(x.Khoan)); }
  public void Luu(){
    g.EndEdit(); var l=new List<RDong>(); foreach(DataGridViewRow r in g.Rows){ if(r.IsNewRow) continue; var c=r.Cells.Cast<DataGridViewCell>().Select(x=>(""+x.Value).Trim().TrimStart('M','m')).ToArray(); if(c.All(x=>x=="")) continue; double d,p,k; string e=null;
      if(!HeSoK.So(c[0],out d)||!HeSoK.So(c[1],out p)||!HeSoK.So(c[2],out k)||d<=0||p<=0||k<=0) e="Dòng "+(r.Index+1)+": cả ba ô phải là số lớn hơn 0."; else if(k>=d||k<d-1.5*p) e="M"+c[0]+"x"+c[1]+": mũi khoan "+c[2]+" không hợp lý (thường gần "+HeSoK.Viet(d-p)+")."; else if(l.Any(x=>x.D==d&&x.P==p)) e="M"+c[0]+"x"+c[1]+" bị trùng."; else l.Add(new RDong{D=d,P=p,Khoan=k}); if(e!=null){ info.Text=e; return; } }
    if(l.Count==0){ info.Text="Bảng đang trống."; return; } Result=l; DialogResult=DialogResult.OK; }
}
