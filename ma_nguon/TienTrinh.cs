using System; using System.Collections.Generic; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Threading; using System.Windows.Forms;
// Cua so tien trinh cho viec dang chay trong Creo. Creo ghi tien_trinh.txt; cua so ghi lenh_viec.txt (CHAY, DUNG, HUY).
public class TienTrinh : Form {
  class Muc { public string Nhan="",Kq=""; public bool Xong; }
  string dir, id="", ma="", trang="", lenh="", raw=""; List<Muc> ds=new List<Muc>(); DateTime doi=DateTime.UtcNow, bam=DateTime.MinValue, dau=DateTime.UtcNow, het=DateTime.MinValue; double nghi; bool tuDong=true; int lucDau;
  Label t1=new Label(), t2=new Label(); ListBox lb=new ListBox(); Btn dung=new Btn{Text="Tạm dừng",Kind=0}, huy=new Btn{Text="Huỷ",Kind=1}; Panel thanh=new Panel(); System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); public Func<string,int> Gui;
  string P(string f){ return Path.Combine(dir,f); }
  protected override bool ShowWithoutActivation{ get{ return true; } }
  public TienTrinh(string d){
    dir=d; if(Wizard.K==0) using(var g0=Graphics.FromHwnd(IntPtr.Zero)) Wizard.K=Math.Max(0.75f,g0.DpiX/96f); Func<int,int> Z=Wizard.Z; Text="Đang chạy trong Creo"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=false; TopMost=true; StartPosition=FormStartPosition.Manual; ClientSize=new Size(Z(400),Z(370));
    var r=Screen.PrimaryScreen.WorkingArea; Location=new Point(r.Right-Width-Z(24),r.Bottom-Height-Z(48));
    t1.Font=Wizard.Fnt("Segoe UI",11.5f,FontStyle.Bold); t1.AutoEllipsis=true; t1.Bounds=new Rectangle(Z(16),Z(12),Z(368),Z(28)); t2.ForeColor=Ui.Grey; t2.Bounds=new Rectangle(Z(16),Z(62),Z(368),Z(44)); thanh.Bounds=new Rectangle(Z(16),Z(44),Z(368),Z(12));
    thanh.Paint+=(o,e)=>{ var g=e.Graphics; g.Clear(Ui.Line); int w=ds.Count==0?0:(int)((long)thanh.Width*ds.Count(x=>x.Xong)/ds.Count); using(var b=new SolidBrush(trang=="HUY"||trang=="KHACBV"?Color.Firebrick:trang=="DUNG"?Color.FromArgb(214,137,16):trang=="XONG"?Ui.Green:Ui.Blue)) g.FillRectangle(b,0,0,w,thanh.Height); };
    lb.Bounds=new Rectangle(Z(16),Z(110),Z(368),Z(200)); lb.IntegralHeight=false; lb.BorderStyle=BorderStyle.FixedSingle; lb.SelectionMode=SelectionMode.None; lb.DrawMode=DrawMode.OwnerDrawFixed; lb.ItemHeight=Z(24);
    lb.DrawItem+=(o,e)=>{ if(e.Index<0||e.Index>=ds.Count) return; var m=ds[e.Index]; bool chay=!m.Xong&&trang=="CHAY"&&e.Index==ds.Count(x=>x.Xong), loi=m.Xong&&m.Kq!="OK"; using(var b=new SolidBrush(chay?Color.FromArgb(226,238,250):Color.White)) e.Graphics.FillRectangle(b,e.Bounds);
      string s=(m.Xong?loi?"!   ":"✓  ":chay?"▶  ":"     ")+Ten(m.Nhan)+(chay?"   đang làm":loi?":  "+KqChu(m.Kq):!m.Xong&&trang=="HUY"?"   không làm":""); TextRenderer.DrawText(e.Graphics,s,Font,new Rectangle(e.Bounds.X+Z(8),e.Bounds.Y,e.Bounds.Width-Z(10),e.Bounds.Height),loi?Color.FromArgb(176,96,0):m.Xong?Ui.Green:chay?Ui.Ink:Ui.Grey,TextFormatFlags.Left|TextFormatFlags.VerticalCenter|TextFormatFlags.EndEllipsis|TextFormatFlags.NoPrefix); };
    dung.Bounds=new Rectangle(Z(16),Z(322),Z(178),Z(36)); huy.Bounds=new Rectangle(Z(206),Z(322),Z(178),Z(36)); Controls.AddRange(new Control[]{t1,thanh,t2,lb,dung,huy});
    dung.Click+=delegate{ BamDung(); }; huy.Click+=delegate{ BamHuy(); };
    FormClosing+=(o,e)=>{ if(trang=="CHAY"&&lenh!="HUY"&&e.CloseReason==CloseReason.UserClosing){ e.Cancel=true; WindowState=FormWindowState.Minimized; } }; // dang chay: chi thu nho, de con nut dung
    Gui=s=>Noi.GuiNgay(s,9000); t.Interval=150; t.Tick+=delegate{ Doc(); }; Load+=delegate{ Doc(); t.Start(); };
  }
  string Ten(string n){ return ma=="XUAT"?n:"Tờ "+n; } static string KqChu(string k){ return k=="LOI"?"không xuất được":k; }
  static string Doc1(string f){ try{ if(!File.Exists(f)) return null; using(var s=new FileStream(f,FileMode.Open,FileAccess.Read,FileShare.ReadWrite|FileShare.Delete)){ var b=new byte[s.Length]; int n=s.Read(b,0,b.Length); return Session.Decode(b.Take(n).ToArray()); } }catch(IOException){ return null; }catch(UnauthorizedAccessException){ return null; } }
  bool Ghi(string l){ for(int i=0;i<20;i++) try{ var b=Encoding.ASCII.GetBytes(id+" "+l+"\r\n"); using(var s=new FileStream(P("lenh_viec.txt"),FileMode.Create,FileAccess.Write,FileShare.ReadWrite|FileShare.Delete)) s.Write(b,0,b.Length); lenh=l; return true; }catch(IOException){ Thread.Sleep(50); }catch(UnauthorizedAccessException){ Thread.Sleep(50); } return false; }
  bool Het1{ get{ return trang=="XONG"||trang=="HUY"; } }
  public void Doc(){
    string s=Doc1(P("tien_trinh.txt")); if(s!=null&&s.TrimEnd().EndsWith("HET")&&s!=raw){ raw=s; doi=DateTime.UtcNow; var l=s.Split('\n').Select(x=>x.TrimEnd('\r').Split('\t')).ToList();
      if(l[0].Length==3){ bool moi=l[0][0]!=id; id=l[0][0]; ma=l[0][1]; string cu=trang; trang=l[0][2]; ds=l.Skip(1).Where(x=>x.Length==3&&(x[0]=="D"||x[0]=="C")).Select(x=>new Muc{Nhan=x[1],Kq=x[2],Xong=x[0]=="D"}).ToList();
        if(moi){ dau=DateTime.UtcNow; nghi=0; tuDong=true; lucDau=ds.Count(x=>x.Xong); lenh=""; if(!Het1) Ghi("CHAY"); if(WindowState==FormWindowState.Minimized) WindowState=FormWindowState.Normal; }
        if(cu!="DUNG"&&trang=="DUNG") bam=DateTime.MinValue; if(cu=="DUNG"&&trang=="CHAY") lenh="CHAY"; if(Het1) het=DateTime.UtcNow; int at=Math.Min(ds.Count(x=>x.Xong),ds.Count-1);
        lb.BeginUpdate(); if(lb.Items.Count!=ds.Count){ lb.Items.Clear(); foreach(var m in ds) lb.Items.Add(m.Nhan); } if(at>=0) lb.TopIndex=Math.Max(0,at-4); lb.EndUpdate(); lb.Invalidate(); thanh.Invalidate(); } }
    Ve(); if(trang=="XONG"&&tuDong&&ds.All(x=>x.Kq=="OK")&&(DateTime.UtcNow-het).TotalSeconds>5) Close();
  }
  void Ve(){
    int n=ds.Count, x=ds.Count(q=>q.Xong), loi=ds.Count(q=>q.Xong&&q.Kq!="OK"); string dv=ma=="XUAT"?"file":"tờ", viec=ma=="THAY"?"Thay khung":ma=="KHUNG"?"Điền khung tên":ma=="XUAT"?"Xuất file":ma=="INPDF"?"In PDF":ma=="DANHSO"?"Đánh số bản vẽ":ma=="VE"?"Tạo bản vẽ":"Đang chờ Creo"; double lau=(DateTime.UtcNow-doi).TotalSeconds; string b="";
    if(trang=="XONG") b="Đã xong "+(x-loi)+"/"+n+" "+dv+"."+(loi>0?" Có "+loi+" "+dv+" cần xem lại trong danh sách dưới đây.":""); else if(trang=="HUY") b=ma=="INPDF"?"Đã huỷ, không tạo file PDF.":"Đã huỷ. "+x+"/"+n+" "+dv+" đã làm được giữ nguyên."+(ma=="XUAT"?"":ma=="DANHSO"?" Bấm Đánh số để làm tiếp.":" Muốn trả lại như cũ thì bấm Undo trong Creo.");
    else if(trang=="KHACBV") b="Bản vẽ đang mở không phải bản vẽ lúc bắt đầu. Hãy mở lại đúng bản vẽ rồi bấm Tiếp tục."; else if(trang=="DUNG") b=lenh=="CHAY"?(bam!=DateTime.MinValue&&(DateTime.UtcNow-bam).TotalSeconds>12?"Creo chưa nhận lệnh. Trong Creo, bấm nút Tạo bản vẽ ở tab TKC, chọn Làm tiếp việc dở rồi bấm OK.":"Đang báo cho Creo làm tiếp…"):"Đang tạm dừng sau "+x+"/"+n+" "+dv+". Bạn dùng Creo bình thường được.";
    else if(trang=="CHAY"&&lenh=="DUNG") b="Sẽ tạm dừng khi làm xong "+dv+" này…"; else if(trang=="CHAY"&&lenh=="HUY") b="Sẽ huỷ khi làm xong "+dv+" này…"; else if(trang=="CHAY"&&lau>40) b="Creo làm "+dv+" này đã "+(int)lau+" giây. Nếu Creo đang hiện thông báo thì hãy đóng thông báo đó.";
    else if(trang=="CHAY"){ b="Đã xong "+x+"/"+n+" "+dv; int l2=x-lucDau; double s=(doi-dau).TotalSeconds; if(l2>=2&&x<n) b+=", còn khoảng "+Math.Max(1,(int)Math.Ceiling(s/l2*(n-x)-lau))+" giây"; b+="."; }
    Dat(t1,viec+(n>0?"  "+(n==0?0:x*100/n)+"%":"")); Dat(t2,b); bool choi=trang=="DUNG"||trang=="KHACBV"; Dat(dung,choi?"Tiếp tục":"Tạm dừng"); bool bd=choi?!(lenh=="CHAY"&&bam!=DateTime.MinValue&&(DateTime.UtcNow-bam).TotalSeconds<12):trang=="CHAY"&&lenh=="CHAY"; if(dung.Enabled!=bd) dung.Enabled=bd; Dat(huy,Het1?"Đóng":"Huỷ"); bool bh=Het1||(id!=""&&lenh!="HUY"); if(huy.Enabled!=bh) huy.Enabled=bh;
  }
  static void Dat(Control c,string s){ if(c.Text!=s) c.Text=s; }
  public void BamDung(){ if(trang=="CHAY") Ghi("DUNG"); else if(trang=="DUNG"||trang=="KHACBV"){ if(!Ghi("CHAY")) return; bam=DateTime.UtcNow; lucDau=ds.Count(x=>x.Xong); dau=DateTime.UtcNow; GuiTiep(); } Ve(); }
  // Huy khi dang tam dung: Creo khong chay nen phai goi Creo de ket thuc viec
  public void BamHuy(){ if(Het1){ Close(); return; } bool dg=trang!="CHAY"; Ghi("HUY"); if(dg){ GuiTiep(); trang="HUY"; het=DateTime.UtcNow; thanh.Invalidate(); lb.Invalidate(); } Ve(); }
  void GuiTiep(){ string l="(load \""+dir.Replace('\\','/')+"/ts_viec.lsp\") ts_viec_tiep complete"; var g=Gui; var th=new Thread(()=>{ try{ g(l); }catch(Exception){ } }); th.IsBackground=true; th.SetApartmentState(ApartmentState.STA); th.Start(); }
  public string TrangThai{ get{ return t1.Text+" | "+t2.Text+" | "+dung.Text+(dung.Enabled?"":"(mờ)")+" | "+huy.Text+(huy.Enabled?"":"(mờ)"); } }
  public static void Chay(string d){ bool moi; using(var mu=new Mutex(true,"TKC_TienTrinh",out moi)){ if(!moi) return; Application.Run(new TienTrinh(d)); GC.KeepAlive(mu); } }
}
