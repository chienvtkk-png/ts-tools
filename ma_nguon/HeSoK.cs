using System; using System.Collections.Generic; using System.Drawing; using System.Globalization; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Bang he so K theo vat lieu va do day (chuan ANSI: 0 la mat trong, 0.5 la giua tam)
public class KDong { public string Mat=""; public double Day; public double K; } // Day = 0: moi do day
public class HeSoK {
  public List<KDong> L=new List<KDong>(); static readonly CultureInfo Ci=CultureInfo.InvariantCulture;
  public static bool So(string s,out double v){ return double.TryParse((s??"").Trim().Replace(',','.'),NumberStyles.Float,Ci,out v); }
  public static string Viet(double v){ return v.ToString("0.####",Ci); }
  public double Tim(string mat,double day){ var m=L.Where(x=>x.Mat.Trim().Equals((mat??"").Trim(),StringComparison.OrdinalIgnoreCase)).ToList(); var r=m.FirstOrDefault(x=>x.Day>0&&Math.Abs(x.Day-day)<0.05)??m.FirstOrDefault(x=>x.Day==0); return r==null?double.NaN:r.K; }
  public void Load(string f){ L.Clear(); if(!File.Exists(f)) return; foreach(var a in Session.Decode(File.ReadAllBytes(f)).Split('\n').Select(x=>x.TrimEnd('\r').Split('\t'))){ double d,k; if(a.Length>=3&&a[0]!=""&&So(a[1],out d)&&So(a[2],out k)) L.Add(new KDong{Mat=a[0],Day=d,K=k}); } }
  public void Save(string f){ File.WriteAllText(f,string.Concat(L.Select(x=>x.Mat+"\t"+Viet(x.Day)+"\t"+Viet(x.K)+"\r\n").ToArray()),new UTF8Encoding(false)); }
}
public class HeSoKForm : Form {
  DataGridView g=new DataGridView(); Label info=new Label(), kq=new Label(); public TextBox A=new TextBox(), B=new TextBox(), L0=new TextBox(), T=new TextBox(), R=new TextBox(); public List<KDong> Result; public DataGridView Grid{ get{ return g; } } public string Info{ get{ return info.Text; } } public string Tinh{ get{ return kq.Text; } }
  public HeSoKForm(HeSoK h,IEnumerable<string> can){
    Func<int,int> Z=Wizard.Z; Text="Hệ số K theo vật liệu"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(640),Z(560)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false;
    Controls.Add(new Label{Text="K từ 0 đến 0.5, tính theo cả bề dày tấm (0.5 là giữa tấm). Để trống Độ dày nếu dùng chung cho mọi độ dày.",ForeColor=Ui.Grey,Bounds=new Rectangle(Z(16),Z(10),Z(608),Z(42))});
    Wizard.Setup(g,new[]{"Vật liệu","Độ dày (mm)","Hệ số K"},new[]{-60,140,140}); g.ReadOnly=false; g.AllowUserToAddRows=true; g.AllowUserToDeleteRows=true; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2; g.Bounds=new Rectangle(Z(16),Z(54),Z(608),Z(270));
    foreach(var x in h.L) g.Rows.Add(x.Mat,x.Day>0?HeSoK.Viet(x.Day):"",HeSoK.Viet(x.K)); foreach(var m in can.Where(m=>m!=""&&!h.L.Any(x=>x.Mat.Equals(m,StringComparison.OrdinalIgnoreCase))).Distinct(StringComparer.OrdinalIgnoreCase)) g.Rows.Add(m,"","");
    var box=new Card{Bounds=new Rectangle(Z(16),Z(334),Z(608),Z(136))}; Action<string,Control,int,int> F=(s,c,x,y)=>{ box.Controls.Add(new Label{Text=s,Bounds=new Rectangle(Z(x),Z(y),Z(118),Z(26)),TextAlign=ContentAlignment.MiddleLeft}); c.Bounds=new Rectangle(Z(x+118),Z(y),Z(60),Z(26)); box.Controls.Add(c); c.TextChanged+=delegate{ Dem(); }; };
    box.Controls.Add(new Label{Text="Tính K từ mẫu thử uốn 90° (mm)",Font=Wizard.Fnt("Segoe UI",10f,FontStyle.Bold),Bounds=new Rectangle(Z(12),Z(8),Z(400),Z(24))}); F("Phôi trước uốn:",L0,12,38); F("Cạnh ngoài 1:",A,208,38); F("Cạnh ngoài 2:",B,404,38); F("Độ dày tấm:",T,12,70); F("Bán kính trong:",R,208,70); kq.Bounds=new Rectangle(Z(12),Z(102),Z(580),Z(26)); kq.TextAlign=ContentAlignment.MiddleLeft; box.Controls.Add(kq); Dem();
    var ok=new Btn{Text="Lưu",Kind=0,Bounds=new Rectangle(Z(504),Z(506),Z(120),Z(38))}; var no=new Btn{Text="Huỷ",Kind=1,DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(404),Z(506),Z(92),Z(38))}; CancelButton=no; info.Bounds=new Rectangle(Z(16),Z(478),Z(380),Z(70)); info.TextAlign=ContentAlignment.MiddleLeft; Controls.AddRange(new Control[]{g,box,ok,no,info}); ok.Click+=delegate{ Luu(); };
  }
  void Dem(){ double a,b,l,t,r; if(HeSoK.So(A.Text,out a)&&HeSoK.So(B.Text,out b)&&HeSoK.So(L0.Text,out l)&&HeSoK.So(T.Text,out t)&&HeSoK.So(R.Text,out r)&&t>0){ double k=Trai.KThu(a,b,l,t,r); bool ok=k>0&&k<=0.5; kq.Text=ok?"K = "+k.ToString("0.000",CultureInfo.InvariantCulture):"K = "+k.ToString("0.000",CultureInfo.InvariantCulture)+": ngoài khoảng 0–0.5, hãy đo lại."; kq.ForeColor=ok?Ui.Green:Color.Firebrick; } else { kq.Text="Uốn thử một mẩu cùng vật liệu và độ dày, đo rồi điền vào các ô trên."; kq.ForeColor=Ui.Grey; } }
  public void Luu(){
    g.EndEdit(); var l=new List<KDong>(); foreach(DataGridViewRow r in g.Rows){ if(r.IsNewRow) continue; string m=(""+r.Cells[0].Value).Trim(),d=(""+r.Cells[1].Value).Trim(),k=(""+r.Cells[2].Value).Trim(); double dv=0,kv; if(k=="") continue; string err=null;
      if(m=="") err="Có dòng chưa ghi vật liệu."; else if(d!=""&&(!HeSoK.So(d,out dv)||dv<=0)) err=m+": độ dày không hợp lệ."; else if(!HeSoK.So(k,out kv)||kv<=0) err=m+": hệ số K không hợp lệ."; else if(kv>0.5) err=m+": K lớn hơn 0.5. Nếu số này theo chuẩn DIN thì chia đôi rồi nhập."; else if(l.Any(x=>x.Mat.Equals(m,StringComparison.OrdinalIgnoreCase)&&Math.Abs(x.Day-dv)<0.05)) err=m+": bị trùng độ dày."; else l.Add(new KDong{Mat=m,Day=dv,K=kv});
      if(err!=null){ info.Text=err; info.ForeColor=Color.Firebrick; return; } }
    Result=l; DialogResult=DialogResult.OK; }
}
