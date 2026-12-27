using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Thu vien rieng cua nguoi dung: vat lieu, xu ly vat lieu, xu ly be mat trong mot cua so. Thu tu dong = thu tu trong o chon cua Creo.
public class ThuVien {
  public List<Mat> Vl=new List<Mat>(); public List<string> Nhiet=new List<string>(), Be=new List<string>(), Ky=new List<string>(); public List<string> Ds(int i){ return i==1?Nhiet:i==2?Be:Ky; }
  // V <tab> ten <tab> nhom <tab> g/cm3 ; N, B, K <tab> ten. Doc duoc ca file vat lieu cu (3 cot)
  public string Chu(){ return "TKC THU VIEN\r\n"+string.Concat(Vl.Select(m=>"V\t"+m.Name+"\t"+m.Group+"\t"+m.Dens.ToString("0.####",System.Globalization.CultureInfo.InvariantCulture)+"\r\n").ToArray())+string.Concat(Nhiet.Select(x=>"N\t"+x+"\r\n").ToArray())+string.Concat(Be.Select(x=>"B\t"+x+"\r\n").ToArray())+string.Concat(Ky.Select(x=>"K\t"+x+"\r\n").ToArray()); }
  public static ThuVien Doc(string t){
    var v=new ThuVien(); var l=t.Split('\n').Select(x=>x.TrimEnd('\r').TrimStart('\uFEFF')).ToList(); foreach(var x in l){ var a=x.Split('\t'); if(a.Length==2&&a[0]=="N") XuLy.Them(v.Nhiet,a[1]); else if(a.Length==2&&a[0]=="B") XuLy.Them(v.Be,a[1]); else if(a.Length==2&&a[0]=="K") XuLy.Them(v.Ky,a[1]); }
    v.Vl=MatLib.Parse(string.Join("\n",l.Select(x=>x.Split('\t')).Where(a=>a.Length==4&&a[0]=="V"||a.Length==3).Select(a=>string.Join("\t",a.Length==4?a.Skip(1).ToArray():a)).ToArray())); return v; }
}
public class ThuVienForm : Form {
  public ThuVien Result; DataGridView[] g; Btn[] tab; int cur=-1; string dau=""; Label dem=new Label(), tip=new Label{ForeColor=Ui.Grey}; static readonly string[] Ten={"Vật liệu","Xử lý vật liệu","Xử lý bề mặt","Người ký"};
  static readonly string[] Goi={"Bấm vào ô để sửa. Khối lượng riêng tính bằng g/cm³: thép khoảng 7.85, nhôm khoảng 2.7.","Bấm vào ô để sửa. Các mục này hiện trong ô Xử lý vật liệu, Treatment.","Bấm vào ô để sửa. Các mục này hiện trong ô Xử lý bề mặt, Finish.","Bấm + Thêm rồi gõ tên. Các tên này hiện trong ô Designer, Check, Approved của khung tên."};
  static bool Trung(string a,string b){ return a.Equals(b,StringComparison.OrdinalIgnoreCase); }
  public ThuVienForm(ThuVien v,int mo){
    Func<int,int> Z=Wizard.Z; Text="Thư viện của tôi"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(720),Z(600)); MinimumSize=new Size(Z(700),Z(460)); StartPosition=FormStartPosition.CenterParent; MinimizeBox=false; ShowInTaskbar=false; KeyPreview=true;
    g=new DataGridView[4]; tab=new Btn[4]; dem.ForeColor=Ui.Grey; dem.TextAlign=ContentAlignment.MiddleLeft;
    for(int i=0;i<4;i++){ int k=i; var q=g[i]=new DataGridView(); if(i==0) Wizard.Setup(q,new[]{"Tên vật liệu","Nhóm","Khối lượng riêng (g/cm³)"},new[]{-45,-25,190}); else Wizard.Setup(q,new[]{Ten[i]},new[]{-100}); q.ReadOnly=false; q.SelectionMode=DataGridViewSelectionMode.CellSelect; q.EditMode=DataGridViewEditMode.EditOnEnter; q.Visible=false; foreach(DataGridViewColumn c in q.Columns) c.SortMode=DataGridViewColumnSortMode.NotSortable;
      q.RowsAdded+=delegate{ Dem(); }; q.RowsRemoved+=delegate{ Dem(); }; tab[i]=new Btn{Text=Ten[i]}; tab[i].Click+=delegate{ Mo(k); }; Controls.Add(q); Controls.Add(tab[i]); }
    Dat(v); dau=Tho();
    var them=new Btn{Text="+ Thêm",Kind=2}; var xoa=new Btn{Text="Xoá"}; var len=new Btn{Text="▲ Lên"}; var xg=new Btn{Text="▼ Xuống"}; var goc=new Btn{Text="Lấy lại mục gốc"}; var nh=new Btn{Text="Nhập file"}; var xu=new Btn{Text="Xuất file"}; var ok=new Btn{Text="Lưu",Kind=0}; var no=new Btn{Text="Huỷ"};
    var nut=new[]{them,xoa,len,xg,goc}; Controls.AddRange(new Control[]{tip,dem,nh,xu,ok,no}); Controls.AddRange(nut);
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height,m=Z(16),cot=Z(150); for(int i=0;i<4;i++) tab[i].Bounds=new Rectangle(m+i*Z(158),Z(12),Z(150),Z(36)); tip.Bounds=new Rectangle(m,Z(56),w-2*m,Z(24)); foreach(var q in g) q.Bounds=new Rectangle(m,Z(84),w-2*m-cot-Z(12),h-Z(84)-Z(64)); for(int i=0;i<nut.Length;i++) nut[i].Bounds=new Rectangle(w-m-cot,Z(84)+i*Z(44)+(i==4?Z(12):0),cot,Z(36));
      int y=h-Z(50),bh=Z(36); nh.Bounds=new Rectangle(m,y,Z(96),bh); xu.Bounds=new Rectangle(m+Z(104),y,Z(96),bh); dem.Bounds=new Rectangle(m+Z(212),y,w-2*m-Z(212)-Z(212),bh); ok.Bounds=new Rectangle(w-m-Z(100),y,Z(100),bh); no.Bounds=new Rectangle(w-m-Z(204),y,Z(96),bh); };
    Resize+=delegate{ lay(); }; lay(); Mo(mo);
    them.Click+=delegate{ Them(); }; xoa.Click+=delegate{ Xoa(); }; len.Click+=delegate{ Doi(-1); }; xg.Click+=delegate{ Doi(1); }; goc.Click+=delegate{ Goc(); }; ok.Click+=delegate{ Luu(); }; no.Click+=delegate{ Close(); };
    xu.Click+=delegate{ ThuVien o; if(!Doc(out o)) return; using(var d=new SaveFileDialog{Filter="Thư viện TKC (*.txt)|*.txt",FileName="Thu_vien_TKC.txt"}) if(d.ShowDialog(this)==DialogResult.OK) try{ File.WriteAllText(d.FileName,o.Chu(),new UTF8Encoding(true)); }catch(Exception e){ MessageBox.Show(this,"Không ghi được file: "+e.Message,Text); } };
    nh.Click+=delegate{ using(var d=new OpenFileDialog{Filter="Thư viện TKC (*.txt)|*.txt"}) if(d.ShowDialog(this)==DialogResult.OK) try{ var o=ThuVien.Doc(Session.Decode(File.ReadAllBytes(d.FileName))); int n=o.Vl.Count+o.Nhiet.Count+o.Be.Count+o.Ky.Count; if(n==0){ MessageBox.Show(this,"File này không có mục nào đọc được.",Text); return; }
        var r=MessageBox.Show(this,"File có "+o.Vl.Count+" vật liệu, "+o.Nhiet.Count+" xử lý vật liệu, "+o.Be.Count+" xử lý bề mặt, "+o.Ky.Count+" người ký.\n\nYes: chỉ thêm các mục chưa có\nNo: thay toàn bộ thư viện bằng file này",Text,MessageBoxButtons.YesNoCancel,MessageBoxIcon.Question); if(r==DialogResult.Yes) Gop(o); else if(r==DialogResult.No) Dat(o); }catch(Exception e){ MessageBox.Show(this,"Không đọc được file: "+e.Message,Text); } };
    FormClosing+=(o,e)=>{ if(DialogResult==DialogResult.OK||Tho()==dau) return; var r=MessageBox.Show(this,"Bạn đã sửa thư viện nhưng chưa lưu. Lưu lại không?",Text,MessageBoxButtons.YesNoCancel,MessageBoxIcon.Question); if(r==DialogResult.Cancel) e.Cancel=true; else if(r==DialogResult.Yes){ ThuVien t; if(Doc(out t)){ Result=t; DialogResult=DialogResult.OK; } else e.Cancel=true; } };
  }
  void Dem(){ int n=cur<0?0:g[cur].Rows.Count; dem.Text=n+" mục"; }
  public void Mo(int k){ for(int i=0;i<4;i++){ g[i].EndEdit(); g[i].Visible=i==k; tab[i].Kind=i==k?0:1; tab[i].Invalidate(); } cur=k; tip.Text=Goi[k]; Dem(); }
  static string So(double d){ return d.ToString("0.####",System.Globalization.CultureInfo.InvariantCulture); }
  void Dat(ThuVien v){ g[0].Rows.Clear(); foreach(var m in v.Vl) g[0].Rows.Add(m.Name,m.Group,So(m.Dens)); for(int i=1;i<4;i++){ g[i].Rows.Clear(); foreach(var s in v.Ds(i)) g[i].Rows.Add(s); } Dem(); }
  static string O(DataGridViewRow r,int c){ return XuLy.Sach(""+r.Cells[c].Value); }
  string Tho(){ foreach(var q in g) q.EndEdit(); return string.Join("\n",g.SelectMany(q=>q.Rows.Cast<DataGridViewRow>().Select(r=>string.Join("\t",r.Cells.Cast<DataGridViewCell>().Select(c=>XuLy.Sach(""+c.Value)).ToArray())).Concat(new[]{"--"})).ToArray()); }
  void Chon(int r,int c){ var q=g[cur]; if(r<0||r>=q.Rows.Count) return; q.ClearSelection(); q.CurrentCell=q.Rows[r].Cells[c]; q.Rows[r].Cells[c].Selected=true; }
  // them ngay duoi dong dang chon; vat lieu moi lay san nhom va khoi luong rieng cua dong do
  public void Them(){ var q=g[cur]; q.EndEdit(); int at=q.CurrentCell==null?q.Rows.Count:q.CurrentCell.RowIndex+1; if(cur==0){ var m=at>0&&at<=q.Rows.Count?q.Rows[at-1]:null; q.Rows.Insert(at,"",m==null?"":m.Cells[1].Value,m==null?"":m.Cells[2].Value); } else q.Rows.Insert(at,""); Chon(at,0); q.Focus(); q.BeginEdit(true); }
  public void Xoa(){ var q=g[cur]; q.EndEdit(); var l=q.SelectedCells.Cast<DataGridViewCell>().Select(c=>c.OwningRow).Distinct().ToList(); if(l.Count==0&&q.CurrentRow!=null) l.Add(q.CurrentRow); if(l.Count==0) return; int at=l.Min(r=>r.Index); if(l.Count>1&&MessageBox.Show(this,"Xoá "+l.Count+" mục đang chọn?",Text,MessageBoxButtons.YesNo)!=DialogResult.Yes) return; foreach(var r in l) q.Rows.Remove(r); if(q.Rows.Count>0) Chon(Math.Min(at,q.Rows.Count-1),0); }
  public void Doi(int d){ var q=g[cur]; q.EndEdit(); if(q.CurrentCell==null) return; int a=q.CurrentCell.RowIndex,b=a+d,c=q.CurrentCell.ColumnIndex; if(b<0||b>=q.Rows.Count) return; for(int i=0;i<q.Columns.Count;i++){ var t=q.Rows[a].Cells[i].Value; q.Rows[a].Cells[i].Value=q.Rows[b].Cells[i].Value; q.Rows[b].Cells[i].Value=t; } Chon(b,c); }
  int Gop(ThuVien v){ int n=0; for(int i=0;i<4;i++){ var co=g[i].Rows.Cast<DataGridViewRow>().Select(r=>O(r,0)).ToList(); if(i==0){ foreach(var m in v.Vl.Where(m=>!co.Any(x=>Trung(x,m.Name)))){ g[0].Rows.Add(m.Name,m.Group,So(m.Dens)); n++; } } else foreach(var s in v.Ds(i).Where(s=>!co.Any(x=>Trung(x,s)))){ g[i].Rows.Add(s); n++; } } Dem(); return n; }
  public void Goc(){ foreach(var q in g) q.EndEdit(); var x=new XuLy(); var v=new ThuVien(); if(cur==0) v.Vl=MatLib.Default(); else if(cur==1) v.Nhiet=x.Nhiet; else if(cur==2) v.Be=x.Be; else { MessageBox.Show(this,"Danh sách người ký do bạn tự nhập nên không có mục gốc.",Text); return; } int n=Gop(v); MessageBox.Show(this,n==0?"Các mục có sẵn ban đầu vẫn còn đủ.":"Đã thêm lại "+n+" mục có sẵn ban đầu ở cuối bảng. Các mục của bạn giữ nguyên.",Text); }
  bool Loi(int k,int r,int c,string s){ Mo(k); Chon(r,c); MessageBox.Show(this,s,Text); return false; }
  public bool Doc(out ThuVien v){
    v=new ThuVien(); foreach(var q in g) q.EndEdit();
    foreach(DataGridViewRow r in g[0].Rows){ string n=O(r,0),k=O(r,1),s=O(r,2); double d; if(n==""&&(k==""||s==""||r.Index>=0&&n=="")) { if(k==""&&s=="") continue; return Loi(0,r.Index,0,"Dòng này chưa có tên vật liệu. Hãy gõ tên hoặc xoá dòng."); }
      if(v.Vl.Any(m=>Trung(m.Name,n))) return Loi(0,r.Index,0,"Tên “"+n+"” bị trùng."); if(!MatLib.Num(s,out d)) return Loi(0,r.Index,2,"Khối lượng riêng của “"+n+"” không phải là số."); if(d<0.01||d>25) return Loi(0,r.Index,2,"Khối lượng riêng của “"+n+"” phải từ 0.01 đến 25 g/cm³ (thép khoảng 7.85)."); v.Vl.Add(new Mat{Name=n,Group=k,Dens=d}); }
    if(v.Vl.Count==0){ Mo(0); MessageBox.Show(this,"Thư viện cần có ít nhất một vật liệu.",Text); return false; }
    for(int i=1;i<4;i++){ var l=v.Ds(i); foreach(DataGridViewRow r in g[i].Rows){ string n=O(r,0); if(n=="") continue; if(Trung(n,XuLy.Khong)) return Loi(i,r.Index,0,"“Không” đã có sẵn trong ô chọn, không cần thêm."); if(!XuLy.Them(l,n)) return Loi(i,r.Index,0,"Mục “"+n+"” bị trùng."); } }
    return true; }
  public void Luu(){ ThuVien v; if(Doc(out v)){ Result=v; DialogResult=DialogResult.OK; } }
  public DataGridView Bang{ get{ return g[cur]; } }
}
