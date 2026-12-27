using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Danh sach chon san cho xu ly vat lieu (nhiet luyen...) va xu ly be mat (ma, son...)
public class XuLy {
  public const string Khong="Không";
  public List<string> Nhiet=new List<string>(), Be=new List<string>(), Ky=new List<string>(); // Ky: nguoi ve, kiem, duyet
  static readonly string[] N0={"Nhiệt luyện HRC 40-45","Nhiệt luyện HRC 50-55","Nhiệt luyện HRC 58-62","Tôi cao tần HRC 50-55","Tôi chân không","Thấm carbon","Thấm nitơ","Thường hoá","Ủ khử ứng suất"}, B0={"Sơn tĩnh điện","Mạ kẽm","Mạ niken","Mạ crom cứng","Anod trắng","Anod đen","Anod cứng","Nhuộm đen","Đánh bóng","Phun cát","Xước hairline"};
  public XuLy(){ Goc(); } void Goc(){ Nhiet=N0.ToList(); Be=B0.ToList(); }
  public static string Sach(string s){ return (s??"").Replace('\t',' ').Replace("\r"," ").Replace("\n"," ").Trim(); }
  public void Load(string f){ Goc(); if(!File.Exists(f)) return; Nhiet.Clear(); Be.Clear(); Ky.Clear(); foreach(var l in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length==2&&a[1]!="") Them(a[0]=="N"?Nhiet:a[0]=="B"?Be:a[0]=="K"?Ky:new List<string>(),a[1]); } }
  public void Save(string f){ File.WriteAllText(f,"TKC\r\n"+string.Concat(Nhiet.Select(x=>"N\t"+x+"\r\n").ToArray())+string.Concat(Be.Select(x=>"B\t"+x+"\r\n").ToArray())+string.Concat(Ky.Select(x=>"K\t"+x+"\r\n").ToArray()),new UTF8Encoding(false)); }
  public static bool Them(List<string> l,string s){ s=Sach(s); if(s==""||s.Equals(Khong,StringComparison.OrdinalIgnoreCase)||l.Any(x=>x.Equals(s,StringComparison.OrdinalIgnoreCase))) return false; l.Add(s); return true; }
}
