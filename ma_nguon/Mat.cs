using System; using System.Collections.Generic; using System.Drawing; using System.Globalization; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
public class Mat { public string Name, Group; public double Dens; } // Dens: g/cm3
// Thu vien vat lieu: file van ban vat_lieu.txt (ten <tab> nhom <tab> g/cm3)
public static class MatLib {
  static readonly string Seed="SS400|Thép|7.85;S45C|Thép|7.85;S50C|Thép|7.85;SCM440|Thép|7.85;SKD11|Thép|7.70;SKD61|Thép|7.80;SUJ2|Thép|7.83;SPCC|Thép tấm|7.85;SPHC|Thép tấm|7.85;SECC|Thép tấm|7.85;FC250|Gang|7.20;SUS303|Inox|7.93;SUS304|Inox|7.93;SUS316|Inox|7.98;SUS430|Inox|7.70;SUS440C|Inox|7.75;A2017|Nhôm|2.79;A5052|Nhôm|2.68;A6061|Nhôm|2.70;A6063|Nhôm|2.69;A7075|Nhôm|2.80;C1100 (đồng đỏ)|Đồng|8.94;C3604 (đồng thau)|Đồng|8.50;POM|Nhựa|1.41;MC Nylon|Nhựa|1.16;PMMA (mica)|Nhựa|1.19;PC|Nhựa|1.20;PVC|Nhựa|1.40;PTFE (teflon)|Nhựa|2.17;PEEK|Nhựa|1.31;PU|Nhựa|1.20;Bakelite|Nhựa|1.40";
  public static List<Mat> Default(){ return Seed.Split(';').Select(x=>x.Split('|')).Select(f=>new Mat{Name=f[0],Group=f[1],Dens=double.Parse(f[2],CultureInfo.InvariantCulture)}).ToList(); }
  public static bool Num(string s,out double v){ return double.TryParse((s??"").Trim().Replace(',','.'),NumberStyles.AllowDecimalPoint,CultureInfo.InvariantCulture,out v); }
  public static List<Mat> Parse(string t){
    var l=new List<Mat>(); foreach(var raw in t.Normalize(NormalizationForm.FormC).Split('\n')){ var f=raw.TrimEnd('\r').Split('\t'); double d; if(f.Length<3||f[0].Trim()==""||!Num(f[2],out d)||d<=0||l.Any(m=>m.Name.Equals(f[0].Trim(),StringComparison.OrdinalIgnoreCase))) continue; l.Add(new Mat{Name=f[0].Trim(),Group=f[1].Trim(),Dens=d}); } return l; }
  public static string Text(List<Mat> l){ return string.Concat(l.Select(m=>m.Name+"\t"+m.Group+"\t"+m.Dens.ToString("0.####",CultureInfo.InvariantCulture)+"\r\n").ToArray()); }
  public static List<Mat> Load(string file){ if(!File.Exists(file)) return Default(); return Parse(Session.Decode(File.ReadAllBytes(file))); }
  public static void Save(string file,List<Mat> l){ Directory.CreateDirectory(Path.GetDirectoryName(file)); File.WriteAllText(file+".tmp",Text(l),new UTF8Encoding(true)); if(File.Exists(file)) File.Delete(file); File.Move(file+".tmp",file); }
}
// Cho Creo thuc hien viec ghi va bao ket qua
public class WriteForm : Form {
  System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); public Label info=new Label();
  public WriteForm(string cmd,Func<string> poll){
    Func<int,int> Z=Wizard.Z; Text="Ghi vật liệu vào Creo"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Color.White; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(640),Z(420)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; ShowInTaskbar=false; StartPosition=FormStartPosition.CenterParent;
    var h=new Label{Text="Đang gửi vào Creo…",Bounds=new Rectangle(Z(20),Z(16),Z(600),Z(108))};
    var c=new TextBox{Text=cmd,ReadOnly=true,Font=Wizard.Fnt("Consolas",10f),BackColor=Color.FromArgb(240,244,249),Bounds=new Rectangle(Z(20),Z(132),Z(480),Z(28))};
    var b=new Btn{Text="Sao chép",Kind=0,Bounds=new Rectangle(Z(510),Z(129),Z(110),Z(32))}; b.Click+=delegate{ try{ Clipboard.SetText(cmd); b.Text="Đã chép ✓"; }catch(Exception){ } };
    info.Bounds=new Rectangle(Z(20),Z(178),Z(600),Z(180)); info.Text=poll();
    var x=new Btn{Text="Đóng",DialogResult=DialogResult.OK,Bounds=new Rectangle(Z(510),Z(370),Z(110),Z(36))}; CancelButton=x; Controls.AddRange(new Control[]{h,c,b,info,x});
    try{ Clipboard.SetText(cmd); }catch(Exception){ } t.Interval=1000; t.Tick+=delegate{ info.Text=poll(); }; t.Start(); FormClosed+=delegate{ t.Dispose(); };
    const string luu="\n\nCreo chưa lưu model. Bạn kiểm tra rồi tự lưu."; Shown+=delegate{ Noi.Gui(this,cmd,n=>{ h.Text=n>0?"✓  Đã gửi vào "+n+" Creo, không cần dán lệnh.\nNếu Creo hiện hộp thoại “TKC Gan vat lieu” thì bấm OK."+luu:"Chưa gửi thẳng được. Lệnh đã sao chép: dán (Ctrl+V, Enter) vào ô nhập lệnh của Creo.\nNếu hiện hộp thoại “TKC Gan vat lieu” thì bấm OK."+luu; }); };
  }
}
