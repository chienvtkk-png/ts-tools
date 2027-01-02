using System; using System.Collections.Generic; using System.Drawing; using System.Drawing.Drawing2D; using System.IO; using System.Linq; using System.Reflection; using System.Text; using System.Threading; using System.Windows.Forms;
// Vi du mau ve truyen dong: bam hinh de xem ban lam xong, hoac tu lam theo tung buoc. Creo dung vi du bang ts_vm.lsp
public class VdBai { public int So; public string Ten,Mo,Day; public string[] Buoc; public bool May; public string Nho=""; }
public static class VdSach { public static readonly VdBai[] Ds={
  new VdBai{So=1,Ten="Đai răng hai trục",Mo="Motor kéo trục bằng đai S5M, giảm tốc 1:2",Day="Nút Truyền động: bấm hai trục là có puly và đai, biết ngay tỉ số và khoảng cách trục cần chỉnh.",Buoc=new[]{
    "Trong Creo, mở tab TKC, bấm nút Truyền động.",
    "Bấm vào đầu trục có motor phía sau. Đó là Trục chủ động.",
    "Bấm vào đầu trục còn lại. Đó là Trục bị động.",
    "Loại: chọn Đai S5M. Răng chủ động gõ 24, Răng bị động gõ 48. Bản rộng đai chọn 15.",
    "Cách đầu trục gõ 5, để bánh lùi vào 5 mm.",
    "Nhìn phần kết quả: Tỉ số 1 : 2, Trục cần cách ghi Vừa đúng là đai khít. Nếu không khít, ô Dời trục cho biết phải dời bao nhiêu.",
    "Bấm OK. Hai puly và dây đai hiện ra.",
    "Bấm nút Chạy thử trên tab TKC để xem bánh quay, đai chạy."},Nho="Muốn đổi số răng: bấm Truyền động và chọn lại hai trục đó, bộ cũ tự được thay."},
  new VdBai{So=2,Ten="Xích 40B giảm tốc",Mo="Nhông 15 răng kéo nhông 30 răng",Day="Cũng nút Truyền động nhưng dùng xích: máy tính số mắt chẵn và nhắc khi nhông không có sẵn.",Buoc=new[]{
    "Bấm nút Truyền động.",
    "Bấm đầu trục có motor, rồi bấm đầu trục kia.",
    "Loại: chọn Xích 40B. Răng chủ động gõ 15, Răng bị động gõ 30.",
    "Cách đầu trục gõ 5.",
    "Xem ô Dài dây: số mắt xích. Số mắt luôn chẵn để khỏi phải dùng mắt nửa.",
    "Xem ô Lưu ý: nếu lỗ trục to hơn mức cho phép hoặc nhông không có sẵn, máy ghi ở đây.",
    "Bấm OK, rồi bấm Chạy thử để xem."},Nho="Moay-ơ Quay vào là phần cổ bánh hướng về phía tấm đứng. Muốn hướng ra ngoài thì chọn Quay ra."},
  new VdBai{So=3,Ten="Một đai qua nhiều bánh",Mo="Đai S8M qua 3 puly, thêm một bánh căng",Day="Nút Nhiều bánh: bấm trục theo đường dây đi. Bánh căng tì lưng đai được tự nhận ra.",Buoc=new[]{
    "Bấm nút Nhiều bánh.",
    "Loại: chọn Đai S8M, Bản rộng đai chọn 25, Số răng gõ 24.",
    "Bấm lần lượt theo đường dây đi: TRUC 1 (có motor, góc dưới trái), TRUC 2 (góc dưới phải), TRUC 3 (trên cao), rồi TRUC 4 (trục nhỏ ở giữa, bên trái).",
    "Mỗi lần bấm, đường dây hiện sẵn trên màn hình để anh xem trước.",
    "Đổi số răng từng bánh: chọn số ở ô Đang sửa bánh rồi gõ Số răng. Bánh 2 là 40, bánh 3 là 30, bánh 4 là 20.",
    "Bánh 4 nằm phía ngoài đai nên Dây ôm tự nhận là Lưng dây. Nếu nhận sai thì chọn lại ở ô Dây ôm.",
    "Xem ô Chỉnh căng: cho biết phải dời bánh căng bao nhiêu thì dây vừa khít.",
    "Cách đầu trục gõ 5, bấm OK, rồi bấm Chạy thử."},Nho="Bấm nhầm trục thì chọn bánh đó ở ô Đang sửa bánh rồi bấm Bỏ bánh này."},
  new VdBai{So=4,Ten="Bánh răng nối tiếp",Mo="Ba bánh răng module 2, ăn khớp liền nhau",Day="Nút Bánh răng: máy tự tính số răng theo khoảng cách trục, bánh thứ ba dùng lại bánh đã có ở giữa.",Buoc=new[]{
    "Bấm nút Bánh răng.",
    "Bấm đầu TRUC 1 (có motor), rồi bấm đầu TRUC 2 ở giữa.",
    "Module chọn 2, Răng 1 gõ 20, Răng 2 gõ 40, Bề dày răng 20, Cách đầu trục 5. Bấm OK.",
    "Bấm lại nút Bánh răng. Lần này bấm TRUC 2, rồi bấm TRUC 3 bên phải.",
    "Module 2, Răng 1 để 0 vì TRUC 2 đã có bánh 40 răng, Răng 2 gõ 30. Bấm OK.",
    "Bấm Chạy thử: bánh liền kề quay ngược chiều nhau, bánh đầu và bánh cuối quay cùng chiều."},Nho="Khoảng cách hai trục phải bằng module x tổng số răng / 2. Ở đây 2 x (20 + 40) / 2 = 60 mm. Nếu lệch, ô Dời trục cho biết phải dời bao nhiêu."},
  new VdBai{So=5,May=true,Ten="Xi lanh đẩy và kẹp phôi",Mo="Hai xi lanh chạy lần lượt, có thời gian gia công",Day="Nút Chạy máy: khai từng cơ cấu một lần, xếp bước Ra, Về, xem cycle time.",Buoc=new[]{
    "Bấm nút Chạy máy. Cửa sổ nằm sát đáy màn hình.",
    "Bấm Khai cơ cấu. Trong Creo bấm vào tấm màu cam của CUM DAY (tấm đẩy phôi). Ở ô Lấy chọn Cụm chứa nó, để phôi và cần cùng đi.",
    "Ô Hướng chạy: bấm mặt tấm cam quay về phía cột kẹp. Mũi tên phải chỉ về phía cột kẹp, nếu ngược thì tích Đảo chiều. Hành trình gõ 103, đặt tên Xi lanh đẩy. Bấm OK.",
    "Bấm Khai cơ cấu lần nữa: bấm đầu kẹp tròn màu cam, Lấy chọn Cụm chứa nó, hướng bấm mặt tròn đó sao cho mũi tên chỉ xuống, hành trình 40, tên Xi lanh kẹp. Bấm OK.",
    "Chọn từng cơ cấu để gõ thời gian: đẩy ra 0.6, về 0.5; kẹp ra 0.3, về 0.3.",
    "Xếp bước: + Ra của Xi lanh đẩy, + Ra của Xi lanh kẹp, + Chờ, thao tác (gõ 1 vào cột Giây), + Về của Xi lanh kẹp, + Về của Xi lanh đẩy.",
    "Cycle time phải ra 2.70 s. Bấm Chạy máy để xem."},Nho="Bước tô cam là bước quyết định cycle time. Muốn máy nhanh hơn thì rút ngắn các bước đó."},
  new VdBai{So=6,May=true,Ten="Tay gắp đặt hai trục",Mo="Bàn trượt motor mang xi lanh nâng, hai ngàm kẹp",Day="Cơ cấu gắn trên cơ cấu khác, motor có tăng giảm tốc, và hai ngàm chạy song song.",Buoc=new[]{
    "Bấm Chạy máy, rồi bấm Khai cơ cấu.",
    "Bấm tấm trượt màu xanh, Lấy chọn Cụm chứa nó, hướng bấm mặt bên phải của tấm, hành trình 320, tên Bàn trượt X. Bấm OK. Trong thẻ số liệu đổi Xi lanh thành Motor, tốc độ 500, gia tốc 3000.",
    "Khai cơ cấu: bấm thân tay kẹp (khối dưới cùng của cụm nâng), Lấy chọn Cụm chứa nó, hướng chỉ xuống, hành trình 70, tên Nâng hạ Z, ra và về đều 0.4 giây.",
    "Khai hai ngàm màu cam: Lấy để Đúng cái bấm, hành trình 10, 0.2 giây. Ngàm trái chạy sang phải, ngàm phải chạy sang trái.",
    "Không cần khai gì thêm để ngàm đi theo tay nâng, tay nâng đi theo bàn trượt: ô Gắn trên tự nhận theo cây cụm.",
    "Xếp bước: Z ra, ngàm trái ra, ngàm phải ra, Z về, X ra, Z ra, ngàm trái về, ngàm phải về, Z về, X về.",
    "Hai bước ngàm phải: bấm vào dòng đó rồi bấm Song song bước trên.",
    "Bấm Chạy máy. Sau đó thử đổi tốc độ motor 500 thành 800 xem cycle time giảm bao nhiêu."},Nho="Hai bước của hai cơ cấu khác nhau, nếu không vướng nhau, thì cho chạy song song là cách giảm cycle time rẻ nhất. Phôi xanh lá đứng yên: phần mềm chưa cho phôi đi theo ngàm."},
  new VdBai{So=7,May=true,Ten="Bàn xoay, xi lanh ép và gạt",Mo="Cơ cấu quay 90 độ và bước tự chọn giây bắt đầu",Day="Khai cơ cấu quay, và cho một bước bắt đầu đúng giây mình muốn.",Buoc=new[]{
    "Bấm Chạy máy, rồi Khai cơ cấu: bấm mặt bàn tròn, Lấy chọn Cụm chứa nó.",
    "Ô Hướng chạy: bấm mặt trụ tròn bên hông bàn để lấy trục quay. Chuyển động chọn Quay, Hành trình gõ 90, tên Bàn xoay. Ra và về 0.8 giây.",
    "Khai Xi lanh ép: đầu ép màu cam, Cụm chứa nó, hướng xuống, 34 mm, 0.3 giây.",
    "Khai Xi lanh gạt: đầu gạt màu cam bên trái, Cụm chứa nó, hướng về phía bàn, 45 mm, 0.3 giây.",
    "Xếp bước: Bàn xoay ra, Xi lanh ép ra, Xi lanh gạt ra, Xi lanh gạt về, + Chờ, thao tác (gõ 1 vào cột Giây), Xi lanh ép về, Bàn xoay về.",
    "Dòng Xi lanh gạt ra: gõ 0.9 vào cột Từ (s). Xi lanh gạt bắt đầu đúng giây 0.9, cùng lúc đang ép.",
    "Dòng Chờ: cột Bắt đầu chọn Xong bước 2, vì giữ ép tính từ lúc ép xong, không chờ xi lanh gạt.",
    "Bấm Chạy máy. Thử kéo thanh Xi lanh gạt trên timeline sang trái, sang phải xem có ảnh hưởng cycle time không."},Nho="Thanh xanh là bước còn dư thời gian, dời qua lại không đổi cycle time. Thanh cam thì dời là đổi."}};
  public static Image Hinh(int so){ try{ using(var s=Assembly.GetExecutingAssembly().GetManifestResourceStream("vi_du_"+so+".jpg")) using(var b=new Bitmap(s)) return new Bitmap(b); }catch(Exception){ return null; } } }
// khong tu cuon toi nut dang chon
public class PanelYen : Panel { protected override Point ScrollToControl(Control c){ return DisplayRectangle.Location; } }
public class ViDuForm : Form { public const string TieuDe="Ví dụ mẫu - TKC"; readonly string dir; string P(string f){ return Path.Combine(dir,f); } Panel trang=new PanelYen(); Label tom=new Label(); System.Windows.Forms.Timer dh=new System.Windows.Forms.Timer(); DateTime hen; bool cho; string xongCau=""; public Func<string,int> Gui; VdBai dang; List<Btn> khoa=new List<Btn>(); HashSet<string> xongBuoc=new HashSet<string>();
  public ViDuForm(string d){ dir=d; Gui=s=>Noi.GuiNgay(s,9000); Func<int,int> Z=Wizard.Z; Text=TieuDe; Font=Wizard.Fnt("Segoe UI",9.75f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; FormBorderStyle=FormBorderStyle.FixedSingle; MaximizeBox=false; StartPosition=FormStartPosition.Manual; TopMost=true; try{ Icon=Icon.ExtractAssociatedIcon(Application.ExecutablePath); }catch(Exception){ } var m=Screen.FromPoint(Cursor.Position).WorkingArea; ClientSize=new Size(Z(430),Math.Min(Z(820),m.Height-Z(150))); Location=new Point(m.Left,m.Top+Z(112));
    trang.Dock=DockStyle.Fill; trang.AutoScroll=true; tom.Dock=DockStyle.Bottom; tom.Height=Z(52); tom.Padding=new Padding(Z(12),Z(4),Z(8),Z(4)); tom.TextAlign=ContentAlignment.MiddleLeft; tom.BackColor=Color.White; Controls.Add(trang); Controls.Add(tom); foreach(var x in Dong(P("vm_xong.txt"))) xongBuoc.Add(x); Danh(); dh.Interval=150; dh.Tick+=delegate{ Xem(); }; dh.Start(); FormClosed+=delegate{ dh.Dispose(); }; KeyPreview=true; KeyDown+=(s,e)=>{ if(e.KeyCode==Keys.Escape&&dang!=null) Danh(); }; }
  static string[] Dong(string f){ try{ return File.Exists(f)?File.ReadAllText(f,Encoding.UTF8).Split('\n').Select(x=>x.TrimEnd('\r')).Where(x=>x!="").ToArray():new string[0]; }catch(IOException){ return new string[0]; } }
  void Bao(string s,Color c){ tom.Text=s; tom.ForeColor=c; }
  void Don(){ trang.SuspendLayout(); trang.AutoScrollPosition=Point.Empty; foreach(Control c in trang.Controls.Cast<Control>().ToList()) c.Dispose(); trang.Controls.Clear(); khoa.Clear(); }
  // bai Chay may: thu ngan lai de khong che cua so Chay may nam sat day man hinh
  void Cao(bool may){ Func<int,int> Z=Wizard.Z; var m=Screen.FromControl(this).WorkingArea; int day=may?m.Bottom-Z(334):m.Bottom-Z(38), vien=Height-ClientSize.Height, tren=Top; if(day-tren<Z(330)) tren=Math.Max(m.Top,day-Z(330)); int c=Math.Min(Z(820)+vien,day-tren); if(c>Z(200)) SetBounds(Left,tren,Width,c); }
  Label Chu(string s,int x,int y,int w,float co,bool dam,Color mau){ var f=Wizard.Fnt("Segoe UI",co,dam?FontStyle.Bold:FontStyle.Regular); int cao=TextRenderer.MeasureText(s,f,new Size(Wizard.Z(w)-6,9999),TextFormatFlags.WordBreak).Height+4; var l=new Label{Text=s,Font=f,ForeColor=mau,UseMnemonic=false,Bounds=new Rectangle(Wizard.Z(x),y,Wizard.Z(w),cao)}; return l; }
  // ---- danh sach vi du
  public void Danh(){ dang=null; Cao(false); Don(); Func<int,int> Z=Wizard.Z; int y=Z(10); var t=Chu("Ví dụ mẫu về truyền động",14,y,390,13f,true,Ui.Navy); trang.Controls.Add(t); y=t.Bottom; t=Chu("Bấm một ví dụ để xem máy chạy và cách tự làm.",14,y,390,9.75f,false,Ui.Grey); trang.Controls.Add(t); y=t.Bottom+Z(8);
    foreach(var b in VdSach.Ds){ var x=b; if(b.So==1||b.So==5){ t=Chu(b.So==1?"Dây, xích, bánh răng":"Máy chạy và cycle time",14,y,390,10f,true,Ui.Blue); trang.Controls.Add(t); y=t.Bottom+Z(4); } var k=new Card{Bounds=new Rectangle(Z(12),y,Z(394),Z(92)),BackColor=Color.White,Cursor=Cursors.Hand}; var a=new PictureBox{Bounds=new Rectangle(Z(6),Z(6),Z(140),Z(80)),SizeMode=PictureBoxSizeMode.Zoom,Image=VdSach.Hinh(b.So),BackColor=Color.FromArgb(238,242,247),Cursor=Cursors.Hand}; var n=new Label{Text=b.So+". "+b.Ten,Font=Wizard.Fnt("Segoe UI",10.5f,FontStyle.Bold),Bounds=new Rectangle(Z(154),Z(8),Z(232),Z(24)),AutoEllipsis=true}; var mo=new Label{Text=b.Mo,ForeColor=Ui.Grey,Font=Wizard.Fnt("Segoe UI",9f),Bounds=new Rectangle(Z(154),Z(32),Z(232),Z(36))}; int c=b.Buoc.Select((q,i)=>b.So+"."+i).Count(xongBuoc.Contains); var tt=new Label{Text=c==0?"":c>=b.Buoc.Length?"✓ Đã làm xong":"Đã làm "+c+" / "+b.Buoc.Length+" bước",ForeColor=Ui.Green,Font=Wizard.Fnt("Segoe UI",8.5f),Bounds=new Rectangle(Z(154),Z(68),Z(232),Z(20))}; EventHandler m=delegate{ BeginInvoke(new Action(()=>Bai(x))); }; foreach(Control q in new Control[]{k,a,n,mo,tt}) q.Click+=m; k.Controls.AddRange(new Control[]{a,n,mo,tt}); trang.Controls.Add(k); y+=Z(98); }
    var xo=new Btn{Text="Xoá các ví dụ khỏi Creo",Kind=1,Bounds=new Rectangle(Z(12),y+Z(4),Z(394),Z(32))}; xo.Click+=delegate{ if(Hoi("Xoá mọi ví dụ đang có trong Creo? Model khác của anh giữ nguyên.")) Lenh("XOA 0","Đã xoá ví dụ khỏi Creo."); }; khoa.Add(xo); trang.Controls.Add(xo); trang.Controls.Add(new Label{Bounds=new Rectangle(0,y+Z(40),1,Z(8))}); trang.ResumeLayout(); Bao("Ví dụ nằm riêng một cụm tên VI DU, không đụng tới model của anh.",Ui.Grey); }
  public Func<string,bool> Hoi=s=>MessageBox.Show(s,"TKC",MessageBoxButtons.YesNo,MessageBoxIcon.Question)==DialogResult.Yes;
  // ---- mot bai
  public void Bai(VdBai b){ dang=b; Cao(b.May); Don(); Func<int,int> Z=Wizard.Z; int ha=b.May?140:210; int y=Z(8); var lui=new Btn{Text="◀  Tất cả ví dụ",Kind=1,Bounds=new Rectangle(Z(12),y,Z(130),Z(30))}; lui.Click+=delegate{ BeginInvoke(new Action(Danh)); }; trang.Controls.Add(lui); y+=Z(38); var t=Chu(b.So+". "+b.Ten,14,y,390,13f,true,Ui.Navy); trang.Controls.Add(t); y=t.Bottom+Z(4); trang.Controls.Add(new PictureBox{Bounds=new Rectangle(Z(12),y,Z(394),Z(ha)),SizeMode=PictureBoxSizeMode.Zoom,Image=VdSach.Hinh(b.So),BackColor=Color.FromArgb(238,242,247)}); y+=Z(ha+6); t=Chu(b.Day,14,y,390,9.75f,false,Ui.Ink); trang.Controls.Add(t); y=t.Bottom+Z(8);
    Func<string,int,int,int,Action,Btn> nut=(s,k,x,w,a)=>{ var q=new Btn{Text=s,Kind=k,Bounds=new Rectangle(Z(x),y,Z(w),Z(36))}; q.Click+=delegate{ a(); }; khoa.Add(q); trang.Controls.Add(q); return q; }; nut("Xem mẫu đã làm xong",0,12,194,()=>Lenh("MAU "+b.So,b.May?"Mẫu đã có trong Creo. Bấm Chạy xem để mở cửa sổ Chạy máy.":"Mẫu đã có trong Creo. Bấm Chạy xem để xem bánh quay.")); nut("▶  Chạy xem",2,212,194,()=>{ Goi(b.May?"TS-VM-G-MAY":"TS-VM-G-THU"); Bao(b.May?"Trong cửa sổ Chạy máy, bấm nút Chạy máy ở góc trái.":"Creo đang cho bánh quay vài giây.",Ui.Ink); }); y+=Z(44); nut("Lấy bài để tự làm",1,12,394,()=>Lenh("BAI "+b.So,"Bài đã có trong Creo. Làm theo các bước bên dưới.")); y+=Z(48);
    t=Chu("Tự làm theo từng bước",14,y,390,10.5f,true,Ui.Blue); trang.Controls.Add(t); y=t.Bottom+Z(2); t=Chu("Làm xong bước nào thì bấm vào số của bước đó.",14,y,390,9f,false,Ui.Grey); trang.Controls.Add(t); y=t.Bottom+Z(6);
    for(int i=0;i<b.Buoc.Length;i++){ string ma=b.So+"."+i; int so=i+1; var l=Chu(b.Buoc[i],58,0,340,9.75f,false,Ui.Ink); int cao=Math.Max(Z(36),l.Height+Z(10)); var k=new Card{Bounds=new Rectangle(Z(12),y,Z(394),cao),Cursor=Cursors.Hand}; l.Location=new Point(Z(46),(cao-l.Height)/2+1); var n=new Label{TextAlign=ContentAlignment.MiddleCenter,Font=Wizard.Fnt("Segoe UI",10f,FontStyle.Bold),Bounds=new Rectangle(Z(8),Z(5),Z(30),Z(26)),Cursor=Cursors.Hand}; Action ve=()=>{ bool x=xongBuoc.Contains(ma); n.Text=x?"✓":so.ToString(); n.BackColor=x?Ui.Green:Color.FromArgb(224,234,246); n.ForeColor=x?Color.White:Ui.Navy; l.ForeColor=x?Ui.Grey:Ui.Ink; k.BackColor=Color.White; }; EventHandler bam=delegate{ if(!xongBuoc.Remove(ma)) xongBuoc.Add(ma); ve(); try{ File.WriteAllLines(P("vm_xong.txt"),xongBuoc.ToArray()); }catch(Exception){ } }; n.Click+=bam; k.Click+=bam; l.Click+=bam; ve(); k.Controls.Add(n); k.Controls.Add(l); trang.Controls.Add(k); y+=cao+Z(5); }
    if(b.Nho!=""){ t=Chu("Nhớ thêm: "+b.Nho,14,y+Z(4),390,9.75f,false,Color.FromArgb(150,84,12)); trang.Controls.Add(t); y=t.Bottom; } trang.Controls.Add(new Label{Bounds=new Rectangle(0,y,1,Z(14))}); trang.ResumeLayout(); Bao("Xem mẫu trước, rồi lấy bài để tự làm. Hai bản nằm cạnh nhau trong Creo.",Ui.Grey); Nut(); }
  // ---- noi voi Creo
  void Nut(){ foreach(var b in khoa) if(!b.IsDisposed) b.Enabled=!cho; }
  bool Goi(string ham){ var p=Dong(P("vm_phien.txt")); if(p.Length==0){ Bao("Hãy bấm nút Ví dụ mẫu trong Creo.",Color.Firebrick); return false; } try{ File.WriteAllText(P("ts_vm_goi.lsp"),Noi.LenhGoi("ts_vm_goi.lsp",ham,"*TS-VM-MA*",p[0],""),new UTF8Encoding(false)); }catch(Exception e){ Bao(e.Message,Color.Firebrick); return false; } string l="(load \""+dir.Replace('\\','/')+"/ts_vm_goi.lsp\")"; var fn=Gui; var h=new Thread(()=>{ try{ fn(l); }catch(Exception){ } }); h.IsBackground=true; h.SetApartmentState(ApartmentState.STA); h.Start(); return true; }
  public void Lenh(string viec,string cau){ try{ File.Delete(P("vm_kq.txt")); File.WriteAllText(P("vm_viec.txt"),viec+"\r\n"); }catch(IOException e){ Bao(e.Message,Color.Firebrick); return; } if(!Goi("TS-VM-G-LAM")) return; cho=true; xongCau=cau; hen=DateTime.UtcNow.AddSeconds(90); Nut(); Bao("Creo đang làm, chờ vài giây…",Ui.Ink); }
  void Xem(){ if(!cho) return; var k=Dong(P("vm_kq.txt")); if(k.Length>0){ var x=k[0].Split('\t'); cho=false; Nut(); if(x[0]=="XONG") Bao("✓  "+xongCau,Ui.Green); else Bao(x.Length>1?x[1]:"Creo không làm được.",Color.Firebrick); } else if(DateTime.UtcNow>hen){ cho=false; Nut(); Bao("Creo chưa trả lời. Hãy đóng bảng đang mở trong Creo rồi bấm lại.",Color.Firebrick); } }
}
