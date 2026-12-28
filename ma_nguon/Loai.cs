using System; using System.Collections.Generic; using System.Drawing; using System.Globalization; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions; using System.Windows.Forms;
// Phan loai: GC = gia cong, MN = mua ngoai, "" = chua ro
public class Loai {
  public Dictionary<string,string> Hand=new Dictionary<string,string>(StringComparer.OrdinalIgnoreCase); // nguoi dung chon, theo ten
  public List<string[]> Rules=new List<string[]>{new[]{"P##D*","GC"},new[]{"MAIN-*","GC"}};               // mau ten: * = bat ky, # = chu so
  public static string Name(string c){ return c=="GC"?"Gia công":c=="KC"?"Kết cấu":c=="SP"?"Sản phẩm":c=="MN"?"Mua ngoài":"Chưa rõ"; }
  public static bool Lam(string c){ return c=="GC"||c=="KC"; } // KC = ket cau (kim loai tam): van la hang tu lam, co ban ve, chi khac noi gui
  public static bool Mua(string c){ return c=="MN"||c=="SP"; } // SP = san pham co san: khong mua, khong lam, khong can vat lieu hay ban ve
  public static string Ma(string n){ return n=="Gia công"?"GC":n=="Kết cấu"?"KC":n=="Mua ngoài"?"MN":n=="Sản phẩm"?"SP":""; }
  public static string Key(Row r){ return r.Bad&&r.Ids.Count>0?"#"+r.Ids.First():Gom.Base(r.Name); } // p1, p2 trung ten khap noi nen nho theo ma rieng
  static readonly Regex Std=new Regex(@"(^|[ _.\-(])(DIN|ISO|JIS)[ _.\-]?[A-Z]?[ _]?\d",RegexOptions.IgnoreCase),
    Brand=new Regex(@"(^|[ _.\-])(smc|misumi|keyence|omron|autonics|panasonic|mitsubishi|festo|airtac|ckd|thk|hiwin|nsk|iko|siemens|schneider|yaskawa|cognex|sick|ifm|balluff|hanyoung|idec|orientalmotor|oriental|tsubaki|habasit|bosch|rexroth|fanuc|weintek|proface|samkoon|parker|norgren|pisco|koganei|leuze|datalogic)([ _.\-]|$)",RegexOptions.IgnoreCase),
    File=new Regex(@"[._-](asm|stp|step|igs|iges|x_t|x_b|sldasm|sldprt|iam|ipt|catpart|prt|jt)(\.\d+)*$",RegexOptions.IgnoreCase),
    Buy=new Regex(@"^(screw|bolt|nut|washer|bulong|bu long|bulon|dai oc|oc|vit|long den|vong dem|din rail|sensor|cam bien|motor|servo|dong co|hop so|xy lanh|xylanh|xi lanh|cylinder|bearing|vong bi|bac dan|o bi|ray truot|thanh ray|con truot|lm guide|robot|valve|van|hmi|plc|nut nhan|den bao|day dai|puly|lo xo|spring|coupling|khop noi)( |$)"),
    Make=new Regex(@"^(ga|tam|de|bat|truc|chan|khuon|khung|mika|mica|nap|vo|bich|jig|plate|base|bracket|shaft|cover|block|frame|stopper|chan de|mieng|ban ma)( |$)");
  // bo dau, chu thuong, moi dau cach thanh 1 khoang trang
  public static string Norm(string s){ var b=new StringBuilder(); foreach(char c in s.Replace('đ','d').Replace('Đ','D').Normalize(NormalizationForm.FormD)) if(CharUnicodeInfo.GetUnicodeCategory(c)!=UnicodeCategory.NonSpacingMark) b.Append(char.IsLetter(c)?char.ToLowerInvariant(c):' '); return Regex.Replace(b.ToString()," +"," ").Trim(); }
  public static string Norm2(string s){ var b=new StringBuilder(); foreach(char c in s.Replace('đ','d').Replace('Đ','D').Normalize(NormalizationForm.FormD)) if(CharUnicodeInfo.GetUnicodeCategory(c)!=UnicodeCategory.NonSpacingMark) b.Append(char.ToLowerInvariant(c)); return b.ToString(); }
  public static bool Like(string n,string p){ return p.Trim()!=""&&Regex.IsMatch(n,"^"+Regex.Escape(p.Trim()).Replace("\\*",".*").Replace("\\#","[0-9]").Replace("#","[0-9]")+"$",RegexOptions.IgnoreCase); }
  public string Of(Row r){
    string v; if(Hand.TryGetValue(Key(r),out v)) return v; string n=Gom.Base(r.Name);
    foreach(var q in Rules) if(Like(n,q[0])||Like(r.Name,q[0])) return q[1];
    if(r.Size>0) return "MN"; if(r.Mats.Any(m=>m!="")) return "GC"; if(r.Bad) return "";
    string ten=r.Nhap?global::Gom.BoDuoi(n):r.Name; if(r.Nhap) n=ten; if(Std.IsMatch(ten)) return "MN"; string t=Norm(n); if(Buy.IsMatch(t)) return "MN"; if(Make.IsMatch(t)) return "GC";
    if(Brand.IsMatch(n)||File.IsMatch(ten)||r.Surf) return "MN"; return "";
  }
  public void Load(string f){ if(!System.IO.File.Exists(f)) return; Hand.Clear(); Rules.Clear(); foreach(var l in Session.Decode(System.IO.File.ReadAllBytes(f)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length!=3||(!Lam(a[2])&&!Mua(a[2]))||a[1]=="") continue; if(a[0]=="T") Hand[a[1]]=a[2]; else if(a[0]=="Q") Rules.Add(new[]{a[1],a[2]}); } }
  public void Save(string f){ Directory.CreateDirectory(Path.GetDirectoryName(f)); System.IO.File.WriteAllText(f,"TKC\t\t\r\n"+string.Concat(Rules.Select(q=>"Q\t"+q[0]+"\t"+q[1]+"\r\n").ToArray())+string.Concat(Hand.Select(q=>"T\t"+q.Key+"\t"+q.Value+"\r\n").ToArray()),new UTF8Encoding(false)); }
}
public class RuleForm : Form {
  public List<string[]> Result; DataGridView g=new DataGridView();
  public RuleForm(List<string[]> l){
    Func<int,int> Z=Wizard.Z; Text="Quy tắc phân loại theo tên"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(560),Z(470)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; ShowInTaskbar=false; StartPosition=FormStartPosition.CenterParent;
    var tip=new Label{Text="Dùng  *  thay cho chữ bất kỳ,  #  thay cho một chữ số.\nVí dụ  P##D*  khớp P05D0205-01.   SI-*  khớp SI-160-M36.\nDòng trên được xét trước.",Bounds=new Rectangle(Z(16),Z(12),Z(528),Z(62)),ForeColor=Ui.Grey};
    Wizard.Setup(g,new[]{"Mẫu tên"},new[]{-60}); g.ReadOnly=false; g.AllowUserToAddRows=true; g.SelectionMode=DataGridViewSelectionMode.CellSelect; g.EditMode=DataGridViewEditMode.EditOnEnter; var c=new DataGridViewComboBoxColumn{HeaderText="Loại",Width=Z(190),FlatStyle=FlatStyle.Flat}; c.Items.AddRange("Gia công","Kết cấu","Mua ngoài","Sản phẩm"); g.Columns.Add(c); g.Bounds=new Rectangle(Z(16),Z(80),Z(528),Z(320));
    g.DataError+=(o,e)=>{ e.ThrowException=false; }; foreach(var q in l) g.Rows.Add(q[0],Loai.Name(q[1]));
    var del=new Btn{Text="Xoá dòng",Bounds=new Rectangle(Z(16),Z(416),Z(100),Z(36))}; var ok=new Btn{Text="Lưu",Kind=0,Bounds=new Rectangle(Z(444),Z(416),Z(100),Z(36))}; var no=new Btn{Text="Huỷ",DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(336),Z(416),Z(100),Z(36))}; CancelButton=no; Controls.AddRange(new Control[]{tip,g,del,ok,no});
    del.Click+=delegate{ g.EndEdit(); var r=g.CurrentRow; if(r!=null&&!r.IsNewRow) g.Rows.Remove(r); };
    ok.Click+=delegate{ g.EndEdit(); var o=new List<string[]>(); foreach(DataGridViewRow r in g.Rows){ if(r.IsNewRow) continue; string p=(""+r.Cells[0].Value).Trim().Replace("\t"," "), k=""+r.Cells[1].Value; if(p=="") continue; if(k==""){ g.CurrentCell=r.Cells[1]; MessageBox.Show(this,"Hãy chọn loại cho mẫu “"+p+"”.",Text); return; } if(p.Trim('*')==""){ MessageBox.Show(this,"Mẫu “"+p+"” khớp với mọi chi tiết. Hãy ghi cụ thể hơn.",Text); return; } o.Add(new[]{p,Loai.Ma(k)}); } Result=o; DialogResult=DialogResult.OK; };
  }
}
