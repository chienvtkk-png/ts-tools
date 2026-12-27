using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Danh sach chon san cho xu ly vat lieu (nhiet luyen...) va xu ly be mat (ma, son...)
public class XuLy {
  public const string Khong="Không";
  public List<string> Nhiet=new List<string>(), Be=new List<string>();
  static readonly string[] N0={"Nhiệt luyện HRC 40-45","Nhiệt luyện HRC 50-55","Nhiệt luyện HRC 58-62","Tôi cao tần HRC 50-55","Tôi chân không","Thấm carbon","Thấm nitơ","Thường hoá","Ủ khử ứng suất"}, B0={"Sơn tĩnh điện","Mạ kẽm","Mạ niken","Mạ crom cứng","Anod trắng","Anod đen","Anod cứng","Nhuộm đen","Đánh bóng","Phun cát","Xước hairline"};
  public XuLy(){ Goc(); } void Goc(){ Nhiet=N0.ToList(); Be=B0.ToList(); }
  public static string Sach(string s){ return (s??"").Replace('\t',' ').Replace("\r"," ").Replace("\n"," ").Trim(); }
  public void Load(string f){ Goc(); if(!File.Exists(f)) return; Nhiet.Clear(); Be.Clear(); foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length==2&&a[1]!="") Them(a[0]=="N"?Nhiet:a[0]=="B"?Be:new List<string>(),a[1]); } }
  public void Save(string f){ File.WriteAllText(f,"TKC\r\n"+string.Concat(Nhiet.Select(x=>"N\t"+x+"\r\n").ToArray())+string.Concat(Be.Select(x=>"B\t"+x+"\r\n").ToArray()),new UTF8Encoding(false)); }
  public static bool Them(List<string> l,string s){ s=Sach(s); if(s==""||s.Equals(Khong,StringComparison.OrdinalIgnoreCase)||l.Any(x=>x.Equals(s,StringComparison.OrdinalIgnoreCase))) return false; l.Add(s); return true; }
}
public class XuLyForm : Form {
  public TextBox N=new TextBox(), B=new TextBox();
  public XuLyForm(XuLy x){
    Func<int,int> Z=Wizard.Z; Text="Xử lý vật liệu, xử lý bề mặt"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(640),Z(460)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; ShowInTaskbar=false; StartPosition=FormStartPosition.CenterParent;
    Controls.Add(new Label{Text="Mỗi dòng một mục. Các mục này hiện trong ô chọn khi gán cho chi tiết.",ForeColor=Ui.Grey,Bounds=new Rectangle(Z(16),Z(12),Z(608),Z(24))});
    Action<string,TextBox,List<string>,int> F=(s,t,l,px)=>{ Controls.Add(new Label{Text=s,Font=Wizard.Fnt("Segoe UI",10f,FontStyle.Bold),Bounds=new Rectangle(Z(px),Z(42),Z(296),Z(24))}); t.Multiline=true; t.AcceptsReturn=true; t.ScrollBars=ScrollBars.Vertical; t.Text=string.Join("\r\n",l.ToArray()); t.Bounds=new Rectangle(Z(px),Z(68),Z(296),Z(324)); Controls.Add(t); }; F("Xử lý vật liệu",N,x.Nhiet,16); F("Xử lý bề mặt",B,x.Be,328);
    var ok=new Btn{Text="Lưu",Kind=0,Bounds=new Rectangle(Z(524),Z(406),Z(100),Z(38))}; var no=new Btn{Text="Huỷ",Kind=1,DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(424),Z(406),Z(92),Z(38))}; CancelButton=no; Controls.AddRange(new Control[]{ok,no});
    ok.Click+=delegate{ Func<TextBox,List<string>> d=t=>{ var l=new List<string>(); foreach(var s in t.Text.Split('\n')) XuLy.Them(l,s); return l; }; x.Nhiet=d(N); x.Be=d(B); DialogResult=DialogResult.OK; }; Shown+=delegate{ N.SelectionStart=0; N.SelectionLength=0; };
  }
}
