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
// Cua so sua thu vien
public class LibForm : Form {
  public List<Mat> Result; DataGridView g=new DataGridView();
  public LibForm(List<Mat> l){
    Func<int,int> Z=Wizard.Z; Text="Thư viện vật liệu"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(620),Z(560)); MinimumSize=new Size(Z(600),Z(420)); StartPosition=FormStartPosition.CenterParent; MinimizeBox=false; ShowInTaskbar=false;
    Wizard.Setup(g,new[]{"Tên vật liệu","Nhóm","Khối lượng riêng (g/cm³)"},new[]{-45,-25,190}); g.ReadOnly=false; g.AllowUserToAddRows=true; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnKeystrokeOrF2;
    Put(l); var tip=new Label{Text="Gõ vào dòng trống cuối bảng để thêm. Thép khoảng 7.85, nhôm khoảng 2.7. Số có sẵn là giá trị danh nghĩa.",ForeColor=Ui.Grey};
    var add=new Btn{Text="Nhập file"}; var exp=new Btn{Text="Xuất file"}; var del=new Btn{Text="Xoá dòng"}; var ok=new Btn{Text="Lưu",Kind=0}; var no=new Btn{Text="Huỷ"};
    Controls.AddRange(new Control[]{tip,g,add,exp,del,ok,no}); AcceptButton=null; CancelButton=no; no.DialogResult=DialogResult.Cancel;
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height,m=Z(16); tip.Bounds=new Rectangle(m,Z(12),w-2*m,Z(42)); g.Bounds=new Rectangle(m,Z(58),w-2*m,h-Z(58)-Z(64)); int y=h-Z(50),bh=Z(36);
      del.Bounds=new Rectangle(m,y,Z(92),bh); add.Bounds=new Rectangle(m+Z(100),y,Z(92),bh); exp.Bounds=new Rectangle(m+Z(200),y,Z(92),bh); ok.Bounds=new Rectangle(w-m-Z(100),y,Z(100),bh); no.Bounds=new Rectangle(w-m-Z(208),y,Z(100),bh); };
    Resize+=delegate{ lay(); }; lay();
    del.Click+=delegate{ g.EndEdit(); foreach(var r in g.SelectedCells.Cast<DataGridViewCell>().Select(c=>c.OwningRow).Distinct().Where(r=>!r.IsNewRow).ToList()) g.Rows.Remove(r); };
    exp.Click+=delegate{ List<Mat> o; if(!Read(out o)) return; using(var d=new SaveFileDialog{Filter="Thư viện vật liệu (*.txt)|*.txt",FileName="vat_lieu_TKC.txt"}) if(d.ShowDialog(this)==DialogResult.OK) try{ MatLib.Save(d.FileName,o); }catch(Exception e){ MessageBox.Show(this,e.Message,Text); } };
    add.Click+=delegate{ using(var d=new OpenFileDialog{Filter="Thư viện vật liệu (*.txt)|*.txt"}) if(d.ShowDialog(this)==DialogResult.OK) try{ var o=MatLib.Parse(Session.Decode(File.ReadAllBytes(d.FileName))); if(o.Count==0) MessageBox.Show(this,"File không có vật liệu nào hợp lệ.",Text); else if(MessageBox.Show(this,"Thay bảng hiện tại bằng "+o.Count+" vật liệu trong file?",Text,MessageBoxButtons.YesNo)==DialogResult.Yes) Put(o); }catch(Exception e){ MessageBox.Show(this,e.Message,Text); } };
    ok.Click+=delegate{ List<Mat> o; if(Read(out o)){ Result=o; DialogResult=DialogResult.OK; } };
  }
  void Put(List<Mat> l){ g.Rows.Clear(); foreach(var m in l) g.Rows.Add(m.Name,m.Group,m.Dens.ToString("0.####",CultureInfo.InvariantCulture)); }
  public bool Read(out List<Mat> o){
    g.EndEdit(); o=new List<Mat>(); foreach(DataGridViewRow r in g.Rows){ if(r.IsNewRow) continue; string n=(""+r.Cells[0].Value).Trim().Replace("\t"," "), k=(""+r.Cells[1].Value).Trim().Replace("\t"," "), s=""+r.Cells[2].Value; double d; if(n==""&&k==""&&s.Trim()=="") continue;
      string bad=n==""?"Thiếu tên vật liệu.":o.Any(m=>m.Name.Equals(n,StringComparison.OrdinalIgnoreCase))?"Tên “"+n+"” bị trùng.":!MatLib.Num(s,out d)?"Khối lượng riêng của “"+n+"” không phải là số.":d<0.01||d>25?"Khối lượng riêng của “"+n+"” phải từ 0.01 đến 25 g/cm³ (thép khoảng 7.85).":null;
      if(bad!=null){ g.CurrentCell=r.Cells[n==""||bad.StartsWith("Tên")?0:2]; MessageBox.Show(this,bad,Text); return false; }
      MatLib.Num(s,out d); o.Add(new Mat{Name=n,Group=k,Dens=d}); }
    return true;
  }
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
