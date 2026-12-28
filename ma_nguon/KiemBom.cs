using System; using System.Collections.Generic; using System.Drawing; using System.Linq; using System.Windows.Forms;
// So bang BOM da ve voi 3D luc nay va voi khung ten cac to. Chi doc.
public class KiemBom {
  public class Dong { public string Vt="",Khoa="",Ten="",Sl="",Ma="",Vl="",Chung="",Note="",Loai="",Duong=""; }
  public class To { public string So="",Id="",Ten="",Sl="",Ma="",Vl=""; }
  public class Loi { public int Muc; public string Ten="",Gi="",Bang="",Ba="",Sua=""; } // 0 lech, 1 nen xem, 2 khop
  public string So="",Cum=""; public bool CoTin,CoBang; public int TongCt,Nuot; public List<Dong> Ba=new List<Dong>(),Bang=new List<Dong>(),Het=new List<Dong>(); public List<string[]> Bo=new List<string[]>(); public List<To> Tos=new List<To>(); public List<Loi> L=new List<Loi>();
  static string O(string[] a,int i){ return i<a.Length?a[i].Trim():""; } static int I(string s){ int n; int.TryParse(s,out n); return n; }
  static Dong D(string[] a){ return new Dong{Vt=O(a,1),Khoa=O(a,2),Ten=O(a,3),Sl=O(a,4),Ma=O(a,5),Vl=O(a,6),Chung=O(a,7),Note=O(a,8),Loai=O(a,9).ToUpper(),Duong=O(a,10)}; }
  static string T(Dong d){ return (d.Vt==""?"":d.Vt+". ")+d.Ten; }
  static string Goc(string p){ var a=p.Split('/'); return a[a.Length-1]; }
  void Them(int m,string ten,string gi,string bang,string ba,string sua){ L.Add(new Loi{Muc=m,Ten=ten,Gi=gi,Bang=bang,Ba=ba,Sua=sua}); }
  public int Lech{ get{ return L.Count(x=>x.Muc==0); } } public int Xem{ get{ return L.Count(x=>x.Muc==1); } }
  public int TrongDong;
  public KiemBom(string yc){
    foreach(var x in (yc??"").Split('\n')){ var a=x.TrimEnd('\r').Split('\t'); if(a[0]=="BK"){ CoTin=true; So=O(a,1); Cum=O(a,2); CoBang=O(a,3)=="1"; TongCt=I(O(a,4)); Nuot=I(O(a,5)); TrongDong=I(O(a,6)); } else if(a[0]=="BM") Ba.Add(D(a)); else if(a[0]=="BT") Het.Add(D(a)); else if(a[0]=="BL") Bang.Add(D(a)); else if(a[0]=="BX") Bo.Add(new[]{O(a,1),O(a,2),O(a,3)}); else if(a[0]=="BS") Tos.Add(new To{So=O(a,1),Id=O(a,2),Ten=O(a,3),Sl=O(a,4),Ma=O(a,5),Vl=O(a,6)}); }
    if(!CoTin) return; if(Het.Count==0) Het=Ba; string lap="Bấm Cập nhật từ 3D";
    if(CoBang&&Bang.Count>0){
      var cu=new Dictionary<string,Dong>(); foreach(var d in Bang) cu[d.Khoa]=d; var moi=new HashSet<string>(Ba.Select(x=>x.Khoa));
      foreach(var d in Ba){ Dong c; if(!cu.TryGetValue(d.Khoa,out c)){ Them(0,d.Ten,"Có trong 3D, thiếu trên bảng","",d.Sl+" cái",lap); continue; } bool ok=true;
        Action<string,string,string> s=(n,p,q)=>{ if(p!=q){ ok=false; Them(0,T(c),n+" khác nhau",p==""?"(trống)":p,q==""?"(trống)":q,lap); } };
        s("Số lượng",c.Sl,d.Sl); s("Tên",c.Ten,d.Ten); s("Mã",c.Ma,d.Ma); s("Vật liệu",c.Vl,d.Vl); s("Dùng chung",c.Chung,d.Chung); s("Ghi chú",c.Note,d.Note); 
        if(ok) Them(2,T(c),"Khớp",c.Sl+" cái",d.Sl+" cái",""); }
      var tt=Ba.Where(x=>cu.ContainsKey(x.Khoa)&&cu[x.Khoa].Vt!=x.Vt).ToList(); if(tt.Count>0) Them(0,"Số vị trí",tt.Count+" dòng phải đánh lại số","dòng "+cu[tt[0].Khoa].Vt,"dòng "+tt[0].Vt,lap);
      foreach(var d in Bang.Where(x=>!moi.Contains(x.Khoa))) Them(0,T(d),"Có trên bảng, không còn trong 3D",d.Sl+" cái","",lap);
    }
    // khung ten cac to so voi 3D
    foreach(var t in Tos.Where(x=>x.Id!="")){ var d=Het.FirstOrDefault(x=>x.Khoa==t.Id); if(d==null) continue; string n="Tờ "+t.So+" ("+T(d)+")";
      Action<string,string,string> s=(k,p,q)=>{ if(p!=q&&!(q.EndsWith("...")&&p.StartsWith(q.Substring(0,q.Length-3)))) Them(0,n,"Khung tên: "+k+" khác 3D",p==""?"(trống)":p,q==""?"(trống)":q,"Ô này có thể đã sửa tay, xem trong Điền khung tên"); };
      s("số lượng",t.Sl,d.Sl); s("mã",t.Ma,d.Ma); s("tên",t.Ten,d.Ten); if(d.Loai!="CUM") s("vật liệu",t.Vl=="-"?"":t.Vl,d.Vl); }
    int tr=TrongDong+Nuot; if(tr!=TongCt) Them(0,"Tổng số chi tiết","Đếm không khớp",""+tr,""+TongCt,"Bấm Tôi gặp lỗi");
    // khai bao con thieu
    var co=new HashSet<string>(Tos.Select(x=>x.Id)); foreach(var d in Het.Where(x=>x.Loai!="MUA")){ string o3=d.Duong==""?"":Goc(d.Duong);
      if(d.Loai=="LA") Them(1,T(d),"Chưa phân loại","",o3,"Bấm 1. Khai báo bên 3D"); else if(!co.Contains(d.Khoa)) Them(1,T(d),d.Loai=="CUM"?"Cụm hàn chưa có bản vẽ":"Gia công nhưng chưa có bản vẽ","",o3,d.Loai=="CUM"?"Vẽ thêm tờ tổng hàn":"Vẽ thêm tờ, hoặc đổi thành mua");
      if(d.Vl==""&&d.Loai!="CUM") Them(1,T(d),"Chưa gán vật liệu","",o3,"Bấm 1. Khai báo bên 3D"); }
    foreach(var b in Bo) Them(1,b[0],"Đã bỏ khỏi BOM","",b[1]+" cái","Đưa lại trong BOM 3D nếu cần");
    foreach(var g in Het.Where(x=>x.Loai=="GC"&&x.Duong!="").GroupBy(x=>Goc(x.Duong).ToUpper()).Where(g=>g.Count()>1)) Them(1,Goc(g.First().Duong),"Trùng tên 3D nhưng là "+g.Count()+" chi tiết khác nhau","dòng "+string.Join(", ",g.Select(x=>x.Vt==""?"-":x.Vt).ToArray()),"","Nếu là một chi tiết thì cho dùng chung bên 3D");
    L=L.Select((x,i)=>new{x,i}).OrderBy(z=>z.x.Muc).ThenBy(z=>z.i).Select(z=>z.x).ToList(); }
  public string Ket(){ if(!CoTin) return "Không tìm thấy cụm 3D của bản vẽ này. Hãy nạp 3D rồi bấm lại."; if(!CoBang) return "Tờ "+So+" chưa có bảng BOM. Hãy bấm Lập BOM trước."; if(Bang.Count==0) return "Bảng này vẽ bằng bản phần mềm cũ nên chưa so được. Hãy bấm Lập BOM một lần rồi kiểm tra lại.";
    return Lech==0?"Bảng BOM khớp với 3D: đủ "+Ba.Count+" dòng.":"Có "+Lech+" chỗ lệch giữa bảng BOM, 3D và khung tên."; }
  public string Dem(){ return !CoTin?"":"3D có "+TongCt+" chi tiết: "+TrongDong+" chiếc nằm trong các dòng, "+Nuot+" chiếc nằm bên trong hàng mua hoặc cụm để gọn."+(TrongDong+Nuot==TongCt?" Đủ.":" KHÔNG ĐỦ."); }
}
public class KiemBomForm : Form {
  public KiemBom K; public DataGridView G=new DataGridView(); public CheckBox Het=new CheckBox();
  public KiemBomForm(string yc){ Func<int,int> Z=Wizard.Z; K=new KiemBom(yc); Text="Kiểm tra BOM"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(1040),Z(560)); MinimumSize=new Size(Z(820),Z(400)); StartPosition=FormStartPosition.CenterScreen; ShowInTaskbar=false; MinimizeBox=false;
    bool tot=K.CoTin&&K.CoBang&&K.Bang.Count>0&&K.Lech==0; var a=new Label{Text=(tot?"✓  ":"!  ")+K.Ket(),ForeColor=tot?Color.FromArgb(20,120,60):Color.Firebrick,Font=Wizard.Fnt("Segoe UI",12f),TextAlign=ContentAlignment.MiddleLeft}; var b=new Label{Text=K.Dem()+(K.Xem>0?"\nNgoài ra có "+K.Xem+" mục khai báo bên 3D nên xem lại.":""),ForeColor=Ui.Grey};
    Wizard.Setup(G,new[]{"","Chi tiết","Kết quả","Trên bảng","Trong 3D","Cách sửa"},new[]{Z(70),-22,-23,-12,-13,-21}); G.ReadOnly=true; G.ScrollBars=ScrollBars.Vertical; G.ShowCellToolTips=true; G.AllowUserToAddRows=false; Het.Text="Hiện cả các dòng khớp"; Het.CheckedChanged+=delegate{ Do(); };
    var no=new Btn{Text="Đóng"}; no.Click+=delegate{ Close(); }; CancelButton=null; Controls.AddRange(new Control[]{a,b,G,Het,no}); KeyPreview=true; Shown+=delegate{ G.ClearSelection(); G.CurrentCell=null; }; G.DefaultCellStyle.WrapMode=DataGridViewTriState.True; G.AutoSizeRowsMode=DataGridViewAutoSizeRowsMode.AllCells; KeyDown+=(o,e)=>{ if(e.KeyCode==Keys.Escape) Close(); };
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height,m=Z(16); a.Bounds=new Rectangle(m,Z(10),w-2*m,Z(32)); b.Bounds=new Rectangle(m,Z(46),w-2*m,Z(46)); G.Bounds=new Rectangle(m,Z(96),w-2*m,h-Z(96)-Z(62)); Het.Bounds=new Rectangle(m,h-Z(48),Z(300),Z(30)); no.Bounds=new Rectangle(w-m-Z(110),h-Z(50),Z(110),Z(36)); }; Resize+=delegate{ lay(); }; lay(); Do(); }
  void Do(){ G.Rows.Clear(); foreach(var x in K.L.Where(o=>o.Muc<2||Het.Checked)){ int i=G.Rows.Add(x.Muc==0?"Lệch":x.Muc==1?"Nên xem":"Khớp",x.Ten,x.Gi,x.Bang,x.Ba,x.Sua); G.Rows[i].Cells[0].Style.ForeColor=x.Muc==0?Color.Firebrick:x.Muc==1?Color.FromArgb(180,95,0):Color.FromArgb(20,120,60); } G.ClearSelection(); }
}
