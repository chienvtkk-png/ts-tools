using System; using System.Collections.Generic; using System.Diagnostics; using System.Drawing; using System.Linq;
using System.IO; using System.Net; using System.Security.Cryptography; using System.Threading; using System.Reflection; using System.Text; using System.Windows.Forms;
[assembly: AssemblyTitle(App.Name)]
[assembly: AssemblyProduct(App.Name)]
[assembly: AssemblyVersion("4.10.0.0")]
[assembly: AssemblyFileVersion("4.8.0.0")]

public static class App {
  public const string Name="TKC Design Tools", OldExe="TS_Tools.exe";
  public static string Full{ get{ return Name+" v"+Wizard.V(Updater.Current); } }
}

public class Node { public string So="", MaG="", TenG=""; public string Sys2="", Treat="", Fin=""; public bool Nhap, Lam; public string Name="", Sys="", Key="", Mat="", Kind=""; public bool Gom; public int Size; public bool Part; public List<Node> Kids=new List<Node>(); }
public class Session {
  public string Id, Label; public DateTime Time; public Node Root=new Node();
  public int Count(bool part){ return Cnt(Root,part); }
  static int Cnt(Node n,bool p){ return n.Kids.Sum(k=>(k.Part==p?1:0)+Cnt(k,p)); }
  // Creo tra ve theo thu tu noi bo; xep theo ten nhu cay cau truc cua Creo
  static void Sort(Node n){ n.Kids=n.Kids.OrderBy(k=>k.Name,StringComparer.Ordinal).ToList(); foreach(var k in n.Kids) Sort(k); }
  // Ca may nap tu 1 file (MAU-TKC.stp): Creo boc them 1 lop cum X_1.ASM va gan duoi .ASM/.PRT cho moi thu. Bo lop boc, danh dau de khong coi duoi do la hang nhap
  static void MoNhap(Node t){ if(t.Part||!Gom.LaFile(t.Name)||!Het(t)) return; if(t.Kids.Count==1&&!t.Kids[0].Part){ t.Sys2=t.Kids[0].Sys; t.Kids=t.Kids[0].Kids; } Danh(t); }
  static bool Het(Node n){ return n.Kids.All(k=>Gom.BoDuoi(k.Name)!=k.Name&&Het(k)); } // moi muc deu co duoi .ASM/.PRT: dung la nap nguyen tu file
  static void Danh(Node n){ foreach(var k in n.Kids){ k.Nhap=true; Danh(k); } }
  // null neu Creo chua ghi xong file
  public static Session Parse(string id,string text){
    var s=new Session{Id=id}; s.Root.Key=id; var stack=new List<Node>{s.Root};
    foreach(var raw in text.Normalize(NormalizationForm.FormC).Split('\n')){
      var f=raw.TrimEnd('\r').Split('\t'); int d;
      if(f[0]=="HET"){ foreach(var t in s.Root.Kids) MoNhap(t); Sort(s.Root); return s; }
      if(f.Length<3||!int.TryParse(f[1],out d)||d<0||d>=stack.Count) continue;
      stack.RemoveRange(d+1,stack.Count-d-1); var up=stack[d];
      var n=new Node{Name=f[2],Part=f[0]=="P",Sys=f.Length>3?f[3]:"",Mat=f.Length>4?f[4]:"",Kind=f.Length>6?f[6]:"",Treat=f.Length>7?f[7]:"",Fin=f.Length>8?f[8]:"",Lam=f.Length>9&&f[9]=="1",So=f.Length>10?f[10]:"",MaG=f.Length>11?f[11].Trim():"",TenG=f.Length>12?f[12].Trim():"",Key=up.Key+"/"+f[2]};
      up.Kids.Add(n); if(!n.Part) stack.Add(n);
    }
    return null;
  }
  public static string Decode(byte[] b){
    try{ return new UTF8Encoding(false,true).GetString(b).TrimStart('\uFEFF'); }
    catch(DecoderFallbackException){ return Encoding.Default.GetString(b); }
  }
}
public class Row { public string Machine, Name; public int Qty; public string Cls=""; public string Cum=""; public int Nhom; public List<string> Treats=new List<string>(), Fins=new List<string>(); public Dictionary<string,int> Noi=new Dictionary<string,int>(); public HashSet<string> Ban=new HashSet<string>(); // Cum: nam o cum nao; Ban: cac ban giong nhau cua cum do
  static string Gop(List<string> l){ return string.Join(" / ",l.Where(m=>m!="").ToArray())+(l.Contains("")&&l.Count>1?" / (thiếu)":""); } public string Treat{ get{ return Gop(Treats); } } public string Fin{ get{ return Gop(Fins); } }
  public bool Bad, Pend, Surf, Nhap; public int Size; // Size>0: cum da gom, gom bao nhieu manh
  public List<string> Mats=new List<string>(); public HashSet<string> Ids=new HashSet<string>(); // Ids: ma noi dung
  public string Mat{ get{ return string.Join(" / ",Mats.Where(m=>m!="").ToArray())+(Mats.Contains("")&&Mats.Count>1?" / (thiếu)":""); } } public bool NoMat{ get{ return Loai.Lam(Cls)&&Mats.Contains(""); } } }
public static class Bom {
  // Khoa nho vat lieu: ma noi dung cua Creo (cac ban the hien dung chung co cung ma)
  public static string Id(Node k){ return k.Sys; }
  public static bool IsDefault(string n){ return System.Text.RegularExpressions.Regex.IsMatch(n,@"^[pP][0-9]+(\.[0-9]+)*$"); }
  // on: khoa cua cac muc duoc tich trong cay. Moi chi tiet duoc tinh khi chinh no duoc tich.
  // px: xu ly dang cho ghi (null = giu nguyen). cum = true: tach dong theo tung cum nhu cay cua Creo
  public static List<Row> Build(IEnumerable<Session> ss,HashSet<string> on,bool merge,Dictionary<string,string> pend,Dictionary<string,string[]> px=null,bool cum=false){
    var rows=new List<Row>(); var map=new Dictionary<string,Row>(); var v=new Vi{Px=px??new Dictionary<string,string[]>(),Cum=cum};
    foreach(var s in ss) Walk(s,s.Root,null,on,merge,rows,map,pend,v,"","","");
    foreach(var r in rows) r.Cum=cum?r.Noi.Keys.First()+(r.Ban.Count>1?"  (×"+r.Ban.Count+")":""):string.Join("; ",r.Noi.Select(x=>x.Key+(r.Noi.Count>1?" ("+x.Value+")":"")).ToArray());
    return cum?rows.OrderBy(r=>r.Nhom).ToList():rows;
  }
  class Vi { public Dictionary<string,string[]> Px; public bool Cum; public Dictionary<string,int> Nhom=new Dictionary<string,int>(); }
  static void Cho(Row r,Vi v,string noi,string ma,string ban,int nhom){ if(noi=="") noi="(cấp máy)"; int q; r.Noi.TryGetValue(noi,out q); r.Noi[noi]=q+1; r.Ban.Add(ban); if(r.Qty==0) r.Nhom=nhom; }
  static string TkcBase(Node k){ return global::Gom.Base(k.Name); }
  static void Walk(Session s,Node n,string top,HashSet<string> on,bool merge,List<Row> rows,Dictionary<string,Row> map,Dictionary<string,string> pend,Vi v,string noi,string ma,string ban){
    string km=merge?noi:s.Id+ma; int nhom; if(!v.Nhom.TryGetValue(km,out nhom)) v.Nhom[km]=nhom=v.Nhom.Count; string pre=v.Cum?"|"+km+"|":"";
    foreach(var k in n.Kids){
      if(k.Gom){
        if(!on.Contains(k.Key)) continue; string gm=s.Label+" · "+(top??k.Name), nm=TkcBase(k), a="K\t"+pre+(merge?"":gm)+"\t"+k.Sys, b="K\t"+pre+(merge?"":gm)+"\t="+nm+"\t"+k.Size; Row gr;
        if(!map.TryGetValue(a,out gr)&&!map.TryGetValue(b,out gr)){ gr=new Row{Machine=gm,Name=nm,Size=k.Size}; rows.Add(gr); } map[a]=gr; map[b]=gr;
        if(merge&&!gr.Machine.Split(new[]{"; "},StringSplitOptions.None).Contains(gm)) gr.Machine+="; "+gm; Cho(gr,v,noi,ma,ban,nhom); gr.Qty++; continue;
      }
      if(!k.Part){ string t0=top==null?"":(noi==""?"":noi+" › ")+TkcBase(k); Walk(s,k,top??k.Name,on,merge,rows,map,pend,v,t0,ma+"/"+(k.Sys==""?k.Name:k.Sys),k.Key); continue; }
      if(!on.Contains(k.Key)) continue;
      string m=s.Label+" · "+(top??"(chi tiết rời)"); bool bad=IsDefault(k.Name);
      // ten mac dinh khong gop giua cac may: p1 o may nay khac p1 o may kia
      string key=pre+(merge&&!bad?"N\t"+k.Name:"S\t"+m+"\t"+(k.Sys==""?k.Key:k.Sys));
      Row r; if(!map.TryGetValue(key,out r)){ r=new Row{Machine=m,Name=k.Name,Bad=bad,Nhap=k.Nhap}; map[key]=r; rows.Add(r); }
      else if(merge&&!r.Machine.Split(new[]{"; "},StringSplitOptions.None).Contains(m)) r.Machine+="; "+m;
      if(k.Kind=="F"||k.Kind=="W"||k.Kind=="E") r.Surf=true; Cho(r,v,noi,ma,ban,nhom); r.Qty++; string id=Id(k), w; string[] xl; v.Px.TryGetValue(id,out xl); if(xl!=null) r.Pend=true; string tr=xl!=null&&xl[0]!=null?xl[0]:k.Treat, fi=xl!=null&&xl[1]!=null?xl[1]:k.Fin; if(!r.Treats.Contains(tr)) r.Treats.Add(tr); if(!r.Fins.Contains(fi)) r.Fins.Add(fi); if(pend.TryGetValue(id,out w)) r.Pend=true; else w=k.Mat; if(!r.Mats.Contains(w)) r.Mats.Add(w); if(k.Sys!="") r.Ids.Add(id);
    }
  }
}
public class Update { public Version Ver; public string Sha="", Note="", Src=""; }
public static class Updater {
  public const string Default="https://raw.githubusercontent.com/chienvtkk-png/ts-tools/main";
  public static Version Current{ get{ return Assembly.GetExecutingAssembly().GetName().Version; } }
  static byte[] Get(string src,string file){
    if(src.StartsWith("https://",StringComparison.OrdinalIgnoreCase)){
      ServicePointManager.SecurityProtocol=(SecurityProtocolType)3072; // TLS 1.2
      using(var c=new WebClient()){ if(c.Proxy!=null) c.Proxy.Credentials=CredentialCache.DefaultCredentials; return c.DownloadData(src.TrimEnd('/')+"/"+file+"?t="+DateTime.UtcNow.Ticks); }
    }
    if(src.Contains("://")) throw new InvalidOperationException("Nguồn cập nhật phải là địa chỉ https hoặc thư mục.");
    return File.ReadAllBytes(Path.Combine(src,file));
  }
  // version.txt: dong 1 = phien ban, dong 2 = SHA-256 cua TS_Tools.exe, cac dong sau = noi dung thay doi
  public static Update Check(string src){
    var l=Session.Decode(Get(src,"version.txt")).Replace("\r","").Split(new[]{'\n'},3);
    Version v; if(l.Length<2||!Version.TryParse(l[0].Trim(),out v)||l[1].Trim().Length!=64) throw new InvalidDataException("File version.txt không hợp lệ.");
    return new Update{Ver=v,Sha=l[1].Trim(),Note=l.Length>2?l[2].Trim():"",Src=src};
  }
  // Tai ban moi, kiem tra roi thay file dang chay. Loi o buoc nao thi ban cu van con nguyen.
  public static void Apply(Update u,string exe){
    var b=Get(u.Src,"TS_Tools.exe"); string h; using(var a=SHA256.Create()) h=BitConverter.ToString(a.ComputeHash(b)).Replace("-","");
    if(!h.Equals(u.Sha,StringComparison.OrdinalIgnoreCase)) throw new InvalidDataException("File tải về không khớp mã kiểm tra. Chưa thay đổi gì, hãy thử lại sau vài phút.");
    string neu=exe+".new", old=exe+".old"; File.WriteAllBytes(neu,b); if(File.Exists(old)) File.Delete(old);
    File.Move(exe,old); try{ File.Move(neu,exe); }catch{ File.Move(old,exe); throw; }
  }
}
class Tree : TreeView { protected override void WndProc(ref Message m){ if(m.Msg==0x203){ m.Result=IntPtr.Zero; return; } base.WndProc(ref m); } } // bo double-click: loi o tich cua Windows

// --- Thanh phan giao dien
public static class Ui {
  public static readonly Color Blue=Color.FromArgb(0,95,170), Green=Color.FromArgb(20,120,60), Grey=Color.FromArgb(95,104,117), Ink=Color.FromArgb(28,37,48), Navy=Color.FromArgb(16,38,63), Page=Color.FromArgb(243,246,250), Line=Color.FromArgb(218,225,233);
  public static System.Drawing.Drawing2D.GraphicsPath Round(RectangleF r,float d){
    var p=new System.Drawing.Drawing2D.GraphicsPath(); p.AddArc(r.X,r.Y,d,d,180,90); p.AddArc(r.Right-d,r.Y,d,d,270,90); p.AddArc(r.Right-d,r.Bottom-d,d,d,0,90); p.AddArc(r.X,r.Bottom-d,d,d,90,90); p.CloseFigure(); return p; }
}
public class Card : Panel {
  public Card(){ DoubleBuffered=true; ResizeRedraw=true; BackColor=Color.White; }
  protected override void OnPaint(PaintEventArgs e){ base.OnPaint(e); using(var p=new Pen(Ui.Line)) e.Graphics.DrawRectangle(p,0,0,Width-1,Height-1); }
}
// Kind: 0 = nut chinh (xanh), 1 = nut phu (vien), 2 = xuat Excel (xanh la), 3 = nut tren thanh ben
public class Btn : Button {
  public int Kind=1; bool hot,down;
  public Btn(){ SetStyle(ControlStyles.UserPaint|ControlStyles.AllPaintingInWmPaint|ControlStyles.OptimizedDoubleBuffer|ControlStyles.ResizeRedraw,true); Cursor=Cursors.Hand; }
  protected override void OnMouseEnter(EventArgs e){ hot=true; Invalidate(); base.OnMouseEnter(e); }
  protected override void OnMouseLeave(EventArgs e){ hot=down=false; Invalidate(); base.OnMouseLeave(e); }
  protected override void OnMouseDown(MouseEventArgs e){ down=true; Invalidate(); base.OnMouseDown(e); }
  protected override void OnMouseUp(MouseEventArgs e){ bool t=down&&e.Button==MouseButtons.Left&&Enabled&&ClientRectangle.Contains(e.Location); down=false; da=false; Invalidate(); base.OnMouseUp(e); if(t&&!da&&!IsDisposed) OnClick(e); }
  // cua so vo hinh cua phan mem khac (lop phu NVIDIA, Zalo) nam de len nut thi Windows khong bao Click: tu goi
  bool da; protected override void OnClick(EventArgs e){ da=true; base.OnClick(e); }
  protected override void OnPaint(PaintEventArgs e){
    var g=e.Graphics; g.Clear(Parent==null?Color.White:Parent.BackColor); g.SmoothingMode=System.Drawing.Drawing2D.SmoothingMode.AntiAlias;
    Color f,b,t=Color.White;
    if(Kind==0||Kind==2){ f=Kind==0?Ui.Blue:Color.FromArgb(29,112,68); if(down) f=ControlPaint.Dark(f,0.05f); else if(hot) f=Kind==0?Color.FromArgb(0,112,200):Color.FromArgb(36,135,82); b=f; }
    else if(Kind==3){ f=hot?Color.FromArgb(38,66,98):Ui.Navy; b=Color.FromArgb(88,112,140); }
    else { f=hot?Color.FromArgb(233,240,248):Color.White; b=Color.FromArgb(190,200,212); t=Ui.Ink; }
    if(!Enabled){ if(Kind==3) t=Color.FromArgb(130,148,170); else { f=Color.FromArgb(231,235,240); b=f; t=Color.FromArgb(125,134,146); } }
    using(var p=Ui.Round(new RectangleF(0.5f,0.5f,Width-1.5f,Height-1.5f),Math.Min(Height,10*Wizard.K))){ using(var br=new SolidBrush(f)) g.FillPath(br,p); using(var pn=new Pen(Focused&&ShowFocusCues?Color.Orange:b,Focused&&ShowFocusCues?2:1)) g.DrawPath(pn,p); }
    TextRenderer.DrawText(g,Text,Font,ClientRectangle,t,TextFormatFlags.HorizontalCenter|TextFormatFlags.VerticalCenter|TextFormatFlags.SingleLine|TextFormatFlags.EndEllipsis);
  }
}
// Mot buoc tren thanh ben: vong tron so / dau tich + ten. Bam vao buoc da qua de quay lai.
public class StepItem : Control {
  public int No, State; // 0 = chua toi, 1 = dang lam, 2 = xong
  public StepItem(){ SetStyle(ControlStyles.UserPaint|ControlStyles.AllPaintingInWmPaint|ControlStyles.OptimizedDoubleBuffer|ControlStyles.ResizeRedraw,true); }
  protected override void OnPaint(PaintEventArgs e){
    var g=e.Graphics; float k=Wizard.K; g.SmoothingMode=System.Drawing.Drawing2D.SmoothingMode.AntiAlias; g.Clear(Ui.Navy);
    if(State==1) using(var p=Ui.Round(new RectangleF(0,0,Width-1,Height-1),12*k)) using(var b=new SolidBrush(Color.FromArgb(34,64,98))) g.FillPath(b,p);
    float d=26*k, x=10*k, y=(Height-d)/2; var c=State==1?Color.FromArgb(45,140,215):State==2?Color.FromArgb(38,140,88):Color.FromArgb(58,82,110); using(var b=new SolidBrush(c)) g.FillEllipse(b,x,y,d,d);
    if(State==2) using(var p=new Pen(Color.White,2.2f*k)) g.DrawLines(p,new[]{new PointF(x+7*k,y+13.5f*k),new PointF(x+11.5f*k,y+18*k),new PointF(x+19*k,y+9*k)});
    else TextRenderer.DrawText(g,No.ToString(),Font,Rectangle.Round(new RectangleF(x,y,d,d)),Color.White,TextFormatFlags.HorizontalCenter|TextFormatFlags.VerticalCenter|TextFormatFlags.NoPadding);
    TextRenderer.DrawText(g,Text,Font,Rectangle.Round(new RectangleF(x+d+8*k,0,Width-x-d-8*k,Height)),State==0?Color.FromArgb(160,177,197):Color.White,TextFormatFlags.Left|TextFormatFlags.VerticalCenter|TextFormatFlags.SingleLine);
  }
}

public class Wizard : Form {
  public string Dir; public int Step=0; public List<Session> Sess=new List<Session>(); public List<Row> Rows=new List<Row>();
  static readonly string[] Names={"Cài đặt","Mở Creo","Lấy dữ liệu","Chọn cụm"}; const string Lsp="ts_doc_cum.lsp", LspGan="ts_gan_vat_lieu.lsp", LspKt="ts_khung_ten.lsp", LspXu="ts_xuat.lsp", LspTd="ts_tu_dong.lsp", LspNoi="ts_noi_creo.lsp", LspKd="ts_khoi_dong.lsp", LspCh="ts_chung.lsp", LspTab="ts_tab.lsp", LspT2="ts_tab_2d.lsp", LspTh="ts_them.lsp", LspDi="ts_dien.lsp", LspVi="ts_viec.lsp", LspBo="ts_bom.lsp", LspB3="ts_bom3d.lsp", LspKb="ts_khai.lsp", LspNh="ts_nhom.lsp", LspSo="ts_so.lsp", LspVe="ts_ve.lsp", LspDl="ts_dl.lsp", LspBl="ts_bl.lsp", LspLu="ts_luu.lsp";
  StepItem[] nav=new StepItem[4]; Label title=new Label(), body=new Label(), status=new Label();
  TextBox cmd=new TextBox(); Btn act=new Btn(), next=new Btn(), back=new Btn(), err=new Btn(), clean=new Btn(), mayKhac=new Btn(), all=new Btn(), none=new Btn(), wipe=new Btn(), give=new Btn(), drop=new Btn(), lib=new Btn(), write=new Btn(); public ComboBox pick=new ComboBox(); public CheckBox auto=new CheckBox(); public Loai Kinds=new Loai(); public ComboBox filter=new ComboBox(); public List<Row> AllRows=new List<Row>(); Btn kGC=new Btn(), kMN=new Btn(), kKC=new Btn(), kAuto=new Btn(), kRule=new Btn(), kKhung=new Btn(), kXuat=new Btn(); public CheckBox tuNoi=new CheckBox(); public KhungStore Khung=new KhungStore(); Label kLab=new Label(); Btn gomB=new Btn(), tachB=new Btn(); public List<Mat> Mats=new List<Mat>(); public Dictionary<string,string> Pend=new Dictionary<string,string>();
  Panel side=new Panel(), foot=new Card(); Card card=new Card(), listCard=new Card(), left=new Card(), right=new Card(); SplitContainer split=new SplitContainer(); Label hList=new Label(), hTree=new Label(), hGrid=new Label(), brand=new Label();
  public CheckBox merge=new CheckBox(); public TreeView tree=new Tree(); DataGridView grid=new DataGridView(), list=new DataGridView(); System.Windows.Forms.Timer timer=new System.Windows.Forms.Timer();
  static readonly Color Green=Ui.Green, Grey=Ui.Grey;
  Dictionary<string,bool> memo=new Dictionary<string,bool>(); HashSet<string> opened=new HashSet<string>(); Dictionary<string,string> stamp=new Dictionary<string,string>(); string lastError="", readErr=""; bool busy; int made=0; Btn upd=new Btn{Kind=3}, moiB=new Btn{Kind=3}; Label ver=new Label(); public string Src; bool checking;

  // Toan bo kich thuoc va co chu tinh theo pixel o 100%, roi nhan ty le man hinh (125%, 150%...)
  public static float K=0;
  static void InitScale(){
    if(K==0) using(var g=Graphics.FromHwnd(IntPtr.Zero)) K=g.DpiX/96f;
    var a=Screen.PrimaryScreen.WorkingArea; K=Math.Max(0.75f,Math.Min(K,Math.Min(a.Width/1140f,a.Height/745f)));
  }
  public static int Z(int v){ return (int)Math.Round(v*K); }
  static Rectangle R(int x,int y,int w,int h){ return new Rectangle(Z(x),Z(y),Z(w),Z(h)); }
  public static Font Fnt(string n,float pt,FontStyle st=FontStyle.Regular){ return new Font(n,pt*96f/72f*K,st,GraphicsUnit.Pixel); }
  // Bieu tuong ve san: 0 = cum, 1 = chi tiet, 2 = cua so Creo, 3 = cum da gom
  static ImageList Icons(){
    var l=new ImageList{ColorDepth=ColorDepth.Depth32Bit,ImageSize=new Size(Z(16),Z(16))};
    for(int i=0;i<4;i++){ var b=new Bitmap(Z(16),Z(16)); using(var g=Graphics.FromImage(b)){ g.ScaleTransform(K,K);
      if(i==0){ Box(g,1,2,8,Color.FromArgb(70,130,200)); Box(g,7,7,8,Color.FromArgb(0,95,170)); } else if(i==1) Box(g,3,4,10,Color.FromArgb(40,150,140)); else if(i==3) Box(g,1,2,13,Color.FromArgb(225,140,30));
      else { g.FillRectangle(Brushes.SlateGray,1,2,14,10); g.FillRectangle(Brushes.White,2,4,12,7); g.FillRectangle(Brushes.SlateGray,5,13,6,2); } } l.Images.Add(b); }
    return l;
  }
  static void Box(Graphics g,int x,int y,int n,Color c){ using(var b=new SolidBrush(c)) g.FillRectangle(b,x,y,n,n); using(var p=new Pen(Color.White)) g.DrawRectangle(p,x,y,n-1,n-1); }

  // w > 0: cot rong co dinh; w < 0: cot nở theo cua so, |w| la ty trong
  public static void Setup(DataGridView g,string[] h,int[] w){
    g.ReadOnly=true; g.AllowUserToAddRows=false; g.AllowUserToResizeRows=false; g.RowHeadersVisible=false; g.BackgroundColor=Color.White; g.SelectionMode=DataGridViewSelectionMode.FullRowSelect;
    g.BorderStyle=BorderStyle.None; g.CellBorderStyle=DataGridViewCellBorderStyle.SingleHorizontal; g.GridColor=Color.FromArgb(232,236,241); g.EnableHeadersVisualStyles=false; g.ColumnHeadersBorderStyle=DataGridViewHeaderBorderStyle.None;
    var hs=g.ColumnHeadersDefaultCellStyle; hs.BackColor=hs.SelectionBackColor=Color.FromArgb(232,238,245); hs.ForeColor=hs.SelectionForeColor=Ui.Ink; hs.Font=Fnt("Segoe UI",9.5f,FontStyle.Bold); hs.Padding=new Padding(Z(4),0,0,0); hs.WrapMode=DataGridViewTriState.False;
    var cs=g.DefaultCellStyle; cs.ForeColor=cs.SelectionForeColor=Ui.Ink; cs.SelectionBackColor=Color.FromArgb(214,232,248); cs.Font=Fnt("Segoe UI",9.5f); cs.Padding=new Padding(Z(4),0,0,0);
    for(int i=0;i<h.Length;i++){ g.Columns.Add("c"+i,h[i]); var c=g.Columns[i]; if(w[i]>0) c.Width=Z(w[i]); else { c.AutoSizeMode=DataGridViewAutoSizeColumnMode.Fill; c.FillWeight=-w[i]; c.MinimumWidth=Z(60); } }
    g.ColumnHeadersHeightSizeMode=DataGridViewColumnHeadersHeightSizeMode.DisableResizing; g.ColumnHeadersHeight=Z(34); g.RowTemplate.Height=Z(28);
    try{ typeof(DataGridView).GetProperty("DoubleBuffered",BindingFlags.Instance|BindingFlags.NonPublic).SetValue(g,true,null); }catch(Exception){ }
  }
  [System.Runtime.InteropServices.DllImport("uxtheme.dll",CharSet=System.Runtime.InteropServices.CharSet.Unicode)] static extern int SetWindowTheme(IntPtr h,string a,string b);
  static void Head(Label l,string t,Control p){ l.Text=t; l.Font=Fnt("Segoe UI",11f,FontStyle.Bold); l.ForeColor=Ui.Ink; l.TextAlign=ContentAlignment.MiddleLeft; p.Controls.Add(l); }
  static void B(Btn b,string t,int kind,EventHandler h){ b.Text=t; b.Kind=kind; b.Click+=h; }

  public Wizard(string dir){
    Dir=dir; NoiThang.So=Path.Combine(dir,"nhat_ky_noi.txt"); Text=App.Full; InitScale(); AutoScaleMode=AutoScaleMode.None; Font=Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; DoubleBuffered=true;
    FormBorderStyle=FormBorderStyle.Sizable; MaximizeBox=true; StartPosition=FormStartPosition.CenterScreen; ClientSize=new Size(Z(1120),Z(700)); MinimumSize=new Size(Z(1088),Z(620));
    try{ Icon=new Icon(Assembly.GetExecutingAssembly().GetManifestResourceStream("app.ico")); }catch(Exception){ }
    side.BackColor=Ui.Navy; brand.Text=App.Name; brand.ForeColor=Color.White; brand.Font=Fnt("Segoe UI",12.5f,FontStyle.Bold); brand.TextAlign=ContentAlignment.MiddleLeft; side.Controls.Add(brand);
    for(int i=0;i<4;i++){ int to=i; nav[i]=new StepItem{No=i+1,Text=Names[i],Font=Fnt("Segoe UI",10.5f)}; nav[i].Click+=delegate{ if(to<Step) Go(to); }; side.Controls.Add(nav[i]); }
    ver.ForeColor=Color.FromArgb(160,177,197); ver.Font=Fnt("Segoe UI",9f); ver.Text="Phiên bản "+V(Updater.Current); side.Controls.Add(ver);
    upd.Font=Fnt("Segoe UI",9.5f); B(upd,"Kiểm tra cập nhật",3,delegate{ CheckUpdate(true); }); side.Controls.Add(upd); moiB.Font=upd.Font; B(moiB,"Nhật ký thay đổi",3,delegate{ try{ Process.Start(Application.ExecutablePath,"nhat_ky"); }catch(Exception e){ lastError=e.Message; } }); side.Controls.Add(moiB);
    try{ Src=File.ReadAllText(P("nguon_cap_nhat.txt")).Trim(); }catch(Exception){ } if(string.IsNullOrEmpty(Src)) Src=Updater.Default;
    title.Font=Fnt("Segoe UI",17f,FontStyle.Bold); title.ForeColor=Ui.Ink; status.TextAlign=ContentAlignment.MiddleLeft; status.AutoEllipsis=true;
    cmd.ReadOnly=true; cmd.BackColor=Color.FromArgb(240,244,249); cmd.BorderStyle=BorderStyle.FixedSingle; cmd.Font=Fnt("Consolas",11f);
    // Chuot phai vao danh sach: gan vat lieu hoac phan loai cho cac dong dang chon
    var mn=new ContextMenuStrip{Font=Fnt("Segoe UI",9.5f)}; mn.Opening+=(o,e)=>{ mn.Items.Clear(); if(grid.SelectedRows.Count==0){ e.Cancel=true; return; } foreach(var m in Mats){ string v=m.Name; mn.Items.Add(v,null,delegate{ pick.Text=v; Give(); }); } mn.Items.Add(new ToolStripSeparator()); mn.Items.Add("Gia công",null,delegate{ Classify("GC"); }); mn.Items.Add("Kết cấu",null,delegate{ Classify("KC"); }); mn.Items.Add("Mua ngoài",null,delegate{ Classify("MN"); }); mn.Items.Add("Sản phẩm (có sẵn)",null,delegate{ Classify("SP"); }); e.Cancel=false; }; grid.ContextMenuStrip=mn;
    grid.CellMouseDown+=(o,e)=>{ if(e.Button==MouseButtons.Right&&e.RowIndex>=0&&!grid.Rows[e.RowIndex].Selected){ grid.ClearSelection(); grid.Rows[e.RowIndex].Selected=true; } };
    act.Click+=delegate{ Act(); };
    Setup(list,new[]{"Phiên","Máy / cụm cấp cao nhất","Số cụm","Số chi tiết","Lấy lúc"},new[]{90,-100,90,110,100});
    Setup(grid,new[]{"STT","Máy","Cụm","Tên chi tiết","SL","Loại","Vật liệu","Xử lý vật liệu","Xử lý bề mặt","Ghi chú"},new[]{44,-30,-44,-56,38,80,84,-34,-30,84}); grid.MultiSelect=true; grid.ColumnHeadersDefaultCellStyle.WrapMode=DataGridViewTriState.True; grid.ColumnHeadersHeight=Z(46); foreach(int z in new[]{2,3}) grid.Columns[z].MinimumWidth=Z(96); foreach(int z in new[]{7,8}) grid.Columns[z].MinimumWidth=Z(70);
    pick.DropDownStyle=ComboBoxStyle.DropDown; pick.AutoCompleteMode=AutoCompleteMode.SuggestAppend; pick.AutoCompleteSource=AutoCompleteSource.ListItems; pick.MaxDropDownItems=16; LoadMats(); lMat.Text="Vật liệu"; lTreat.Text="Xử lý vật liệu"; lFin.Text="Xử lý bề mặt"; foreach(var q in new[]{lMat,lTreat,lFin}){ q.ForeColor=Grey; q.Font=Fnt("Segoe UI",8.5f); q.AutoEllipsis=true; right.Controls.Add(q); } foreach(var q in new[]{pTreat,pFin}){ q.DropDownStyle=ComboBoxStyle.DropDown; q.MaxDropDownItems=16; q.DropDownWidth=Z(220); q.AutoCompleteMode=AutoCompleteMode.SuggestAppend; q.AutoCompleteSource=AutoCompleteSource.ListItems; right.Controls.Add(q); } NapXuLy();
    theoCum.Text="Theo cụm"; theoCum.Checked=TheoCum; right.Controls.Add(theoCum); theoCum.CheckedChanged+=delegate{ try{ Directory.CreateDirectory(Dir); File.WriteAllText(P("xem.txt"),theoCum.Checked?"1":"0"); }catch(Exception e){ lastError=e.Message; } if(Step==3) Fill(); };
    filter.DropDownStyle=ComboBoxStyle.DropDownList; filter.Items.AddRange(new object[]{"Tất cả","Gia công","Kết cấu","Mua ngoài","Sản phẩm","Chưa rõ"}); filter.SelectedIndex=0; filter.SelectedIndexChanged+=delegate{ if(!busy) Fill(); };
    try{ Kinds.Load(P("phan_loai.txt")); }catch(Exception e){ lastError=e.Message; }
    kLab.Text="Phân loại:"; kLab.TextAlign=ContentAlignment.MiddleLeft; B(kGC,"Gia công",1,delegate{ Classify("GC"); }); B(kKC,"Kết cấu",1,delegate{ Classify("KC"); }); B(kMN,"Mua ngoài",1,delegate{ Classify("MN"); }); B(kAuto,"Tự động",1,delegate{ Classify(null); }); B(kRule,"Quy tắc",1,delegate{ EditRules(); }); B(kKhung,"Khung tên 2D",1,delegate{ OpenKhung(); }); B(kXuat,"Xuất STEP / DXF",1,delegate{ OpenXuat(); }); try{ Khung.Load(P("ten_ve.txt")); }catch(Exception e){ lastError=e.Message; }
    B(give,"Gán",0,delegate{ Give(); }); B(drop,"Xoá",1,delegate{ Ungive(); }); B(lib,"Thư viện",1,delegate{ EditLib(); }); B(write,"Ghi vào Creo",1,delegate{ WriteCreo(); });
    tree.CheckBoxes=true; tree.ImageList=Icons(); tree.ItemHeight=Z(26); tree.Indent=Z(20); tree.HideSelection=false; tree.BorderStyle=BorderStyle.None; tree.ShowLines=false; tree.ForeColor=Ui.Ink; tree.BackColor=Color.White;
    tree.HandleCreated+=delegate{ try{ SetWindowTheme(tree.Handle,"explorer",null); }catch(Exception){ } };
    tree.AfterCheck+=(o,e)=>{ if(busy) return; busy=true; Cascade(e.Node,e.Node.Checked); busy=false; Fill(); };
    auto.Text="Tự gom hàng nhập"; auto.Checked=true; LoadRule(); auto.CheckedChanged+=delegate{ SaveRule(); if(Step==3){ Remember(); BuildTree(); } }; gomB.Font=tachB.Font=Fnt("Segoe UI",9f);
    B(gomB,"Gom",1,delegate{ SetGom(SelKey(),true); }); B(tachB,"Tách",1,delegate{ SetGom(SelKey(),false); });
    var menu=new ContextMenuStrip(); menu.Items.Add("Gom thành 1 món",null,delegate{ SetGom(SelKey(),true); }); menu.Items.Add("Tách ra các chi tiết",null,delegate{ SetGom(SelKey(),false); });
    tree.NodeMouseClick+=(o,e)=>{ if(e.Button!=MouseButtons.Right) return; tree.SelectedNode=e.Node; var n=Find((string)e.Node.Tag); if(n==null) return; menu.Items[0].Enabled=!n.Gom; menu.Items[1].Enabled=n.Gom; menu.Show(tree,e.Location); };
    B(all,"Chọn tất cả",1,delegate{ SetAll(true); }); B(none,"Bỏ chọn",1,delegate{ SetAll(false); }); all.Font=none.Font=wipe.Font=Fnt("Segoe UI",9f);
    merge.Text="Gộp các máy theo tên"; merge.CheckedChanged+=delegate{ Fill(); };
    B(err,"Tôi gặp lỗi",1,delegate{ Report(); }); B(clean,"Gỡ công cụ",1,delegate{ Clean(true); }); B(mayKhac,"Bộ cài máy khác",1,delegate{ TaoBoCai(); }); B(wipe,"Xoá danh sách",1,delegate{ Wipe(); Poll(); });
    B(back,"Quay lại",1,delegate{ if(Step==3) Lay(true); else Go(Step-1); }); B(next,"Tiếp tục",0,delegate{ if(Step==3) Close(); else { Go(Step+1); if(Step==2&&Sess.Count==0) Lay(true); } });
    Head(hList,"Dữ liệu đã nhận",listCard); Head(hTree,"Cây cụm",left); Head(hGrid,"Danh sách",right);
    tuNoi.Text="Tự kết nối khi mở Creo (không phải dán lệnh)"; tuNoi.CheckedChanged+=delegate{ if(!ve) DatTuNoi(tuNoi.Checked); }; card.Controls.AddRange(new Control[]{body,cmd,act,status,tuNoi}); listCard.Controls.AddRange(new Control[]{wipe,list}); left.Controls.AddRange(new Control[]{all,none,tree,auto,gomB,tachB}); right.Controls.AddRange(new Control[]{merge,grid,pick,give,drop,lib,write,filter,kLab,kGC,kKC,kMN,kAuto,kRule}); foot.Controls.AddRange(new Control[]{kKhung,kXuat,err,clean,back,next,mayKhac});
    split.BackColor=Ui.Page; split.SplitterWidth=Z(12); left.Dock=right.Dock=DockStyle.Fill; split.Panel1.Controls.Add(left); split.Panel2.Controls.Add(right);
    Controls.AddRange(new Control[]{title,card,listCard,split,foot,side});
    split.Size=new Size(Z(854),Z(400)); split.SplitterDistance=Z(272); split.Panel1MinSize=Z(270); split.Panel2MinSize=Z(476);
    left.Resize+=delegate{ LayLeft(); }; right.Resize+=delegate{ LayRight(); }; Resize+=delegate{ if(WindowState!=FormWindowState.Minimized) Lay(); };
    timer.Interval=1000; timer.Tick+=delegate{ Poll(); }; timer.Start(); FormClosed+=delegate{ timer.Stop(); }; Go(0);
  }
  // Xep lai moi thu theo kich thuoc cua so hien tai
  void Lay(){
    int W=ClientSize.Width, H=ClientSize.Height, sw=Z(214), m=Z(26), fh=Z(64), x=sw+m, w=W-x-m; if(w<10||H<Z(300)) return; SuspendLayout();
    side.Bounds=new Rectangle(0,0,sw,H); brand.Bounds=R(20,20,190,34); for(int i=0;i<4;i++) nav[i].Bounds=R(12,78+i*48,190,42);
    upd.Bounds=new Rectangle(Z(16),H-Z(50),sw-Z(32),Z(34)); moiB.Bounds=new Rectangle(Z(16),H-Z(90),sw-Z(32),Z(34)); ver.Bounds=new Rectangle(Z(18),H-Z(138),sw-Z(28),Z(42));
    foot.Bounds=new Rectangle(sw,H-fh,W-sw,fh); int by=Z(14), bh=Z(36);
    err.Bounds=new Rectangle(m,by,Z(116),bh); clean.Bounds=new Rectangle(m+Z(126),by,Z(116),bh); mayKhac.Bounds=new Rectangle(m+Z(252),by,Z(150),bh); kKhung.Bounds=new Rectangle(m+Z(252),by,Z(130),bh); kKhung.Visible=kXuat.Visible=Step==3; kXuat.Bounds=new Rectangle(m+Z(392),by,Z(142),bh); next.Bounds=new Rectangle(foot.Width-m-Z(120),by,Z(120),bh); back.Bounds=new Rectangle(foot.Width-m-Z(246),by,Z(116),bh);
    title.Bounds=new Rectangle(x-Z(3),Z(20),w,Z(38)); int bot=H-fh-Z(18);
    var bp=Step==3?(Control)this:card; if(body.Parent!=bp) body.Parent=bp; var ap=Step==3?right:card; if(act.Parent!=ap) act.Parent=ap; var sp=Step==3?right:Step==2?listCard:card; if(status.Parent!=sp) status.Parent=sp;
    int p=Z(24), cw=w-2*p;
    if(Step<2){
      card.Bounds=new Rectangle(x,Z(72),w,Z(330)); body.Bounds=new Rectangle(p,Z(22),cw,Z(170));
      tuNoi.Bounds=new Rectangle(p+Z(220),Z(210),Z(400),Z(28)); act.Bounds=new Rectangle(p,Z(204),Z(200),Z(40)); status.Bounds=new Rectangle(p,Step==0?Z(256):Z(204),cw,Z(50));
    } else if(Step==2){
      card.Bounds=new Rectangle(x,Z(72),w,Z(194)); body.Bounds=new Rectangle(p,Z(16),cw,Z(118)); act.Bounds=new Rectangle(w-p-Z(130),Z(142),Z(130),Z(34)); cmd.Bounds=new Rectangle(p,Z(146),cw-Z(142),Z(28));
      int y=Z(280), h=bot-y; listCard.Bounds=new Rectangle(x,y,w,h); hList.Bounds=new Rectangle(Z(16),Z(8),Z(300),Z(32)); wipe.Bounds=new Rectangle(w-Z(12)-Z(120),Z(9),Z(120),Z(30));
      list.Bounds=new Rectangle(1,Z(48),w-2,h-Z(48)-Z(54)); status.Bounds=new Rectangle(Z(16),h-Z(52),w-Z(32),Z(48));
    } else { body.Bounds=new Rectangle(x,Z(58),w,Z(24)); split.Bounds=new Rectangle(x,Z(90),w,bot-Z(90)); LayLeft(); LayRight(); }
    ResumeLayout();
  }
  void LayLeft(){ int w=left.Width,h=left.Height; hTree.Bounds=new Rectangle(Z(14),Z(8),Z(90),Z(32)); none.Bounds=new Rectangle(w-Z(10)-Z(72),Z(9),Z(72),Z(30)); all.Bounds=new Rectangle(w-Z(16)-Z(72)-Z(86),Z(9),Z(86),Z(30)); tree.Bounds=new Rectangle(Z(8),Z(48),Math.Max(10,w-Z(9)),Math.Max(10,h-Z(48)-Z(46))); auto.Bounds=new Rectangle(Z(14),h-Z(40),Math.Max(10,w-Z(140)),Z(32)); gomB.Bounds=new Rectangle(w-Z(122),h-Z(39),Z(54),Z(30)); tachB.Bounds=new Rectangle(w-Z(64),h-Z(39),Z(54),Z(30)); }
  void LayRight(){
    if(Step!=3) return; int w=right.Width,h=right.Height; bool rong=w>=Z(620); hGrid.Bounds=new Rectangle(Z(14),Z(8),Z(90),Z(32)); int fw=rong?Z(170):Z(136); filter.Bounds=new Rectangle(Z(106),Z(11),fw,Z(28)); theoCum.Bounds=new Rectangle(Z(116)+fw,Z(10),Z(100),Z(28)); merge.Bounds=new Rectangle(w-Z(184),Z(10),Z(178),Z(28));
    int ky=h-Z(162), kx=Z(12); kLab.Visible=rong; kLab.Bounds=new Rectangle(kx,ky,Z(74),Z(32)); if(rong) kx+=Z(76); kGC.Bounds=new Rectangle(kx,ky,Z(76),Z(32)); kKC.Bounds=new Rectangle(kx+Z(80),ky,Z(74),Z(32)); kMN.Bounds=new Rectangle(kx+Z(158),ky,Z(84),Z(32)); kAuto.Bounds=new Rectangle(kx+Z(246),ky,Z(74),Z(32)); kRule.Bounds=new Rectangle(kx+Z(324),ky,Z(72),Z(32)); write.Bounds=new Rectangle(w-Z(12)-Z(142),ky,Z(142),Z(32));
    grid.Bounds=new Rectangle(1,Z(48),Math.Max(10,w-2),Math.Max(10,h-Z(48)-Z(172)));
    int y=h-Z(98), lx=Z(12), cw=Math.Max(Z(70),Math.Min(Z(250),(w-Z(24)-Z(18)-Z(54+6+54+6+80))/3)); foreach(var q in new[]{new{L=lMat,C=pick},new{L=lTreat,C=pTreat},new{L=lFin,C=pFin}}){ q.L.Bounds=new Rectangle(lx,y-Z(22),cw,Z(22)); q.C.Bounds=new Rectangle(lx,y+Z(3),cw,Z(28)); lx+=cw+Z(6); }
    give.Bounds=new Rectangle(lx,y,Z(54),Z(34)); drop.Bounds=new Rectangle(lx+Z(60),y,Z(54),Z(34)); lib.Bounds=new Rectangle(lx+Z(120),y,Z(80),Z(34));
    act.Bounds=new Rectangle(w-Z(12)-Z(142),h-Z(50),Z(142),Z(36)); status.Bounds=new Rectangle(Z(14),h-Z(54),Math.Max(10,w-Z(180)),Z(48));
  }
  // F11: toan man hinh (an ca thanh tieu de), Esc hoac F11 de thoat
  bool full; FormWindowState was;
  public void Full(bool on){ if(on==full) return; full=on; if(on){ was=WindowState; WindowState=FormWindowState.Normal; FormBorderStyle=FormBorderStyle.None; WindowState=FormWindowState.Maximized; } else { WindowState=FormWindowState.Normal; FormBorderStyle=FormBorderStyle.Sizable; WindowState=was; } Lay(); }
  protected override bool ProcessCmdKey(ref Message m,Keys k){ if(k==Keys.F11){ Full(!full); return true; } if(k==Keys.Escape&&full){ Full(false); return true; } return base.ProcessCmdKey(ref m,k); }
  string P(string f){ return Path.Combine(Dir,f); }
  string Fwd{ get{ return Dir.Replace('\\','/'); } }
  void Say(string s,Color c){ if(c==Color.Firebrick) sai=s; if(status.Text!=s) status.Text=s; status.ForeColor=c; }
  static int CreoCount(){ try{ return Process.GetProcessesByName("SolidDesigner").Length; }catch{ return 0; } }

  public void Go(int s){
    Remember(); Step=Math.Max(0,Math.Min(3,s));
    for(int i=0;i<4;i++){ nav[i].State=i<Step?2:i==Step?1:0; nav[i].Cursor=i<Step?Cursors.Hand:Cursors.Default; nav[i].Invalidate(); }
    title.Text=Names[Step]; back.Enabled=Step>0; back.Text=Step==3?"Lấy lại":"Quay lại"; den=false; tuNoi.Visible=Step==0; if(Step==0) VeTuNoi(); next.Text=Step==3?"Đóng":"Tiếp tục";
    card.Visible=Step<3; listCard.Visible=cmd.Visible=Step==2; split.Visible=Step==3; act.Visible=Step!=1; clean.Visible=Step==0||Step==3; mayKhac.Visible=Step==0; mayKhac.Enabled=Installed();
    act.Kind=Step==3?2:0; act.Enabled=true; next.Kind=Step==3?1:0; next.Invalidate(); Lay();
    next.Enabled=true; Say("",Grey);
    if(Step==0){
      body.Text="Công cụ này đọc cây cụm từ nhiều cửa sổ Creo đang mở, để bạn tích chọn cụm tuỳ ý và xuất danh sách chi tiết.\n\n•  Chỉ sửa model khi bạn bấm Ghi vào Creo để gán vật liệu. Không tự lưu model.\n•  Chỉ thêm dòng tự kết nối vào cài đặt cá nhân của Creo khi bạn cho phép.\n\nBấm nút dưới đây để chép công cụ vào "+Dir+".";
      act.Text="Cài đặt"; next.Enabled=Installed(); if(next.Enabled) Say("✓  Đã cài. Bấm Tiếp tục.",Green);
    } else if(Step==1) body.Text="1.  Mở các cửa sổ Creo Elements/Direct Modeling như bạn vẫn làm.\n2.  Mở máy hoặc cụm cần xem trong từng cửa sổ. Lần đầu nên dùng BẢN SAO.\n\nCửa sổ này tự đếm số Creo đang chạy.";
    else if(Step==2){
      body.Text="Bấm Lấy từ Creo. Phần mềm tự đọc mọi cửa sổ Creo đang mở, mỗi Creo hiện một dòng dưới đây.\n\nNếu không kết nối được: đóng Creo rồi mở lại một lần. Hoặc dán lệnh dưới đây (đã sao chép sẵn) vào ô nhập lệnh của Creo.\n\nKhi model thay đổi, bấm Lấy từ Creo lần nữa.";
      cmd.Text="(load \""+Fwd+"/"+LspNoi+"\")"; act.Text="Lấy từ Creo";
    } else { body.Text="Tích cụm hoặc chi tiết cần lấy. Tích cụm sẽ lấy mọi thứ bên trong; bỏ tích mục nào để loại mục đó."; act.Text="Mở bằng Excel"; BuildTree(); }
    Poll();
  }
  public static string V(Version v){ return v.Major+"."+v.Minor+(v.Build>0?"."+v.Build:""); }
  // Tu cap nhat file lenh da cai khi phan mem len ban moi
  public void Refresh2(){ try{ if(File.Exists(P(Lsp))&&!Installed()) Write(); }catch(Exception e){ lastError=e.Message; } Go(0); }
  public void CheckUpdate(bool manual){
    if(checking) return; checking=true; upd.Enabled=false; string src=Src;
    ThreadPool.QueueUserWorkItem(delegate{ Update u=null; Exception x=null; try{ u=Updater.Check(src); }catch(Exception e){ x=e; }
      try{ BeginInvoke((MethodInvoker)delegate{ checking=false; upd.Enabled=true; Checked(u,x,manual); }); }catch(InvalidOperationException){ } });
  }
  void Checked(Update u,Exception x,bool manual){ if(An&&manual){ moi=null; if(x==null&&u.Ver<=Updater.Current) MessageBox.Show(this,"Đang dùng bản mới nhất: "+V(Updater.Current)+".","Cập nhật"); else Kiem(u,x,true); if(!IsDisposed) Close(); } else Kiem(u,x,manual); }
  void Kiem(Update u,Exception x,bool manual){
    string v="Phiên bản "+V(Updater.Current);
    if(x!=null){ lastError="Cập nhật: "+x.Message; ver.Text=v+(manual?"\nKhông kiểm tra được":""); if(manual) MessageBox.Show(this,"Chưa kiểm tra được bản mới. Phần mềm vẫn dùng bình thường.\n\n"+x.Message,"Cập nhật"); return; }
    if(u.Ver<=Updater.Current){ ver.Text=v+"\nĐang là bản mới nhất"; return; }
    ver.Text=v+"\nCó bản mới "+V(u.Ver); if(An) TopMost=true; // chay ngam: hop hoi phai noi tren Creo, neu khong nguoi dung khong thay va moi nut TKC bi treo
    if(MessageBox.Show(this,"Có bản "+V(u.Ver)+".\n\n"+u.Note+"\n\nCập nhật ngay? Phần mềm sẽ tự mở lại.","Cập nhật",MessageBoxButtons.YesNo)!=DialogResult.Yes) return;
    try{ Cursor=Cursors.WaitCursor; Updater.Apply(u,Application.ExecutablePath); if(An) Process.Start(Application.ExecutablePath,"sau_cap_nhat"); else Process.Start(Application.ExecutablePath); dongRoi=true; Close(); }
    catch(Exception e){ Cursor=Cursors.Default; lastError="Cập nhật: "+e.Message; MessageBox.Show(this,"Chưa cập nhật được, bản hiện tại vẫn dùng bình thường.\n\n"+e.Message,"Cập nhật"); }
  }
  bool Installed(){ try{ return File.ReadAllText(P(Lsp))==Script("tool.lsp")&&File.ReadAllText(P(LspGan))==Script("gan.lsp")&&File.ReadAllText(P(LspKt))==Script("khung.lsp")&&File.ReadAllText(P(LspXu))==Script("xuat.lsp")&&File.ReadAllText(P(LspNoi))==Script("noi.lsp")&&File.ReadAllText(P(LspKd))==Script("khoidong.lsp")&&File.ReadAllText(P(LspCh))==Script("chung.lsp")&&File.ReadAllText(P(LspTab))==Script("tab.lsp")&&File.ReadAllText(P(LspT2))==Script("tab2d.lsp")&&File.ReadAllText(P(LspTh))==Script("them.lsp")&&File.ReadAllText(P(LspDi))==Script("dien.lsp")&&File.ReadAllText(P(LspVi))==Script("viec.lsp")&&File.ReadAllText(P(LspBo))==Script("bom.lsp")&&File.ReadAllText(P(LspB3))==Script("bom3d.lsp")&&File.ReadAllText(P(LspKb))==Script("khai.lsp")&&File.ReadAllText(P(LspNh))==Script("nhom.lsp")&&File.ReadAllText(P(LspSo))==Script("so.lsp")&&File.ReadAllText(P(LspVe))==Script("ve.lsp")&&File.ReadAllText(P(LspDl))==Script("dl.lsp")&&File.ReadAllText(P(LspBl))==Script("bl.lsp")&&File.ReadAllText(P(LspLu))==Script("luu.lsp")&&File.ReadAllText(P("ts_kt3.lsp"))==Script("kt3.lsp")&&File.ReadAllText(P("ts_tv.lsp"))==Script("tv.lsp")&&File.ReadAllText(P("ts_kt2.lsp"))==Script("kt2.lsp")&&File.ReadAllText(P("ts_nk.lsp"))==Script("nk.lsp")&&File.ReadAllText(P("ts_td.lsp"))==Script("td.lsp")&&File.ReadAllText(P("ts_cm.lsp"))==Script("cm.lsp")&&File.ReadAllText(P("ts_vm.lsp"))==Script("vm.lsp")&&Mi.All(m=>File.ReadAllText(P(m))==Script(m)); }catch(Exception){ return false; } }

  // Doc cac file phien; tra ve true neu co thay doi
  bool Reload(){
    if(!Directory.Exists(Dir)){ bool had=Sess.Count>0; Sess.Clear(); stamp.Clear(); return had; }
    bool ch=false; readErr=""; var files=Directory.GetFiles(Dir,"phien_*.txt"); var ids=files.Select(f=>Path.GetFileNameWithoutExtension(f)).ToList();
    if(Sess.RemoveAll(s=>!ids.Contains(s.Id))>0) ch=true;
    foreach(var f in files.OrderBy(x=>x)) try{
      string id=Path.GetFileNameWithoutExtension(f); var fi=new FileInfo(f); string st=fi.LastWriteTimeUtc.Ticks+"_"+fi.Length, old; if(stamp.TryGetValue(id,out old)&&old==st&&Sess.Any(x=>x.Id==id)) continue;
      var s=Session.Parse(id,Session.Decode(File.ReadAllBytes(f))); if(s==null) continue;
      s.Time=fi.LastWriteTime; int i=Sess.FindIndex(x=>x.Id==id); if(i>=0){ s.Label=Sess[i].Label; Sess[i]=s; } else { s.Label="Creo "+(++made); Sess.Add(s); } stamp[id]=st; ch=true;
    }catch(IOException){ } catch(Exception e){ readErr=lastError="Đọc "+Path.GetFileName(f)+": "+e.Message; }
    return ch;
  }
  string noiMsg="";
  public void Poll(){
    bool ch=false; try{ ch=Reload(); if(ch){ Settle(); GhiMuaNgoai(); } }catch(Exception e){ readErr=lastError=e.Message; } int n=CreoCount();
    if(Step==1) Say(n>0?"✓  Đang thấy "+n+" cửa sổ Creo. Mở đủ máy xong thì bấm Tiếp tục.":"Chưa thấy Creo. Nếu Creo đã mở rồi, bạn cứ bấm Tiếp tục.",n>0?Green:Grey);
    else if(Step==2){
      if(ch||list.Rows.Count!=Sess.Count){ list.Rows.Clear(); foreach(var s in Sess) list.Rows.Add(s.Label,string.Join(", ",s.Root.Kids.Select(k=>k.Name).ToArray()),s.Count(false),s.Count(true),s.Time.ToString("HH:mm:ss")); list.ClearSelection(); }
      next.Enabled=Sess.Count>0; if(den&&readErr==""&&Sess.Count>0&&Sess.All(s=>s.Root.Kids.Count>0)){ den=false; Go(3); return; }
      if(readErr!="") Say("Creo đã gửi dữ liệu nhưng phần mềm không đọc được. Hãy bấm “Tôi gặp lỗi”.\n"+readErr,Color.Firebrick);
      else if(Sess.Count==0&&noiMsg!="") Say(noiMsg,Color.Firebrick);
      else if(Sess.Count==0) Say("Đang chờ dữ liệu từ Creo...\nNếu Creo báo lỗi hoặc chờ quá 1 phút, bấm “Tôi gặp lỗi”.",Grey);
      else if(Sess.Any(s=>s.Root.Kids.Count==0)) Say("Có Creo gửi về danh sách rỗng. Hãy mở model trong Creo đó rồi bấm Lấy từ Creo.",Color.Firebrick);
      else Say("✓  Đã nhận "+Sess.Count+(n>0?" phiên, đang có "+n+" cửa sổ Creo chạy.":" phiên.")+" Đủ rồi thì bấm Tiếp tục.",Green);
    } else if(Step==3&&ch){ Remember(); BuildTree(); }
    try{ if(NhapLoai()&&Step==3) Fill(); YeuCau(); }catch(Exception e){ lastError=e.Message; }
  }
  void Remember(){ if(Step==3) foreach(var t in Each(tree.Nodes)){ memo[(string)t.Tag]=t.Checked; if(t.IsExpanded) opened.Add((string)t.Tag); else opened.Remove((string)t.Tag); } }
  static IEnumerable<TreeNode> Each(TreeNodeCollection c){ foreach(TreeNode t in c){ yield return t; foreach(var x in Each(t.Nodes)) yield return x; } }
  // --- Gom cum nhap tu file ngoai
  public Dictionary<string,bool> Rule=new Dictionary<string,bool>();
  void LoadRule(){ try{ if(File.Exists(P("gom.txt"))) foreach(var l in Session.Decode(File.ReadAllBytes(P("gom.txt"))).Split('\n')){ var f=l.TrimEnd('\r').Split('\t'); if(f.Length==2&&f[0]=="TU") auto.Checked=f[1]=="1"; else if(f.Length==2&&f[0]!="") Rule[f[0]]=f[1]=="1"; } }catch(Exception e){ lastError=e.Message; } }
  void SaveRule(){ try{ Directory.CreateDirectory(Dir); File.WriteAllText(P("gom.txt"),"TU\t"+(auto.Checked?"1":"0")+"\r\n"+string.Concat(Rule.Select(p=>p.Key+"\t"+(p.Value?"1":"0")+"\r\n").ToArray()),new UTF8Encoding(false)); }catch(Exception e){ lastError=e.Message; } }
  static IEnumerable<Node> Asms(Node n){ foreach(var k in n.Kids) if(!k.Part){ yield return k; foreach(var x in Asms(k)) yield return x; } }
  Node Find(string key){ return Sess.SelectMany(s=>Asms(s.Root)).FirstOrDefault(n=>n.Key==key); }
  public void SetGom(string key,bool on){
    var n=key==null?null:Find(key); if(n==null){ Say(on?"Hãy bấm vào tên một cụm trong cây trước, rồi bấm Gom.":"Hãy bấm vào tên một cụm đã gom (biểu tượng cam) trước, rồi bấm Tách.",Color.Firebrick); return; }
    if(n.Gom==on){ Say(on?"Cụm này đã gom rồi.":"Cụm này chưa gom nên không cần tách.",Grey); return; }
    int c=Gom.Parts(n).Count(); if(c==0){ Say("Cụm này không có chi tiết nào.",Grey); return; } string b=Gom.Base(n.Name); Remember();
    foreach(var a in Sess.SelectMany(s=>Asms(s.Root)).Where(a=>a.Sys==n.Sys||(Gom.Base(a.Name)==b&&Gom.Parts(a).Count()==c)).ToList()){ Rule[a.Sys]=on; foreach(var m in memo.Keys.Where(m=>m.StartsWith(a.Key+"/")).ToList()) memo.Remove(m); if(!on) opened.Add(a.Key); }
    SaveRule(); Step=-1; BuildTree(); Step=3; var t=Each(tree.Nodes).FirstOrDefault(x=>(string)x.Tag==key); if(t!=null){ tree.SelectedNode=t; t.EnsureVisible(); }
    Say(on?"✓  Đã gom "+b+": "+c+" mảnh tính là 1 món.":"✓  Đã tách "+b+" thành các chi tiết riêng.",Green);
  }
  string SelKey(){ return tree.SelectedNode==null?null:(string)tree.SelectedNode.Tag; }
  void BuildTree(){
    Gom.Mark(Sess,Rule,auto.Checked);
    busy=true; tree.BeginUpdate(); tree.Nodes.Clear();
    foreach(var s in Sess){ var t=Add(tree.Nodes,s.Root,s.Label+"  ("+s.Time.ToString("HH:mm")+")",false); t.Expand(); }
    tree.EndUpdate(); busy=false; Fill();
  }
  TreeNode Add(TreeNodeCollection c,Node n,string text,bool parentOn){
    bool on; if(!memo.TryGetValue(n.Key,out on)) on=parentOn;   // cum moi them theo trang thai cum cha
    if(n.Gom) text+="   (gom "+n.Size+")"; int ic=n.Gom?3:n.Part?1:c==tree.Nodes?2:0; var t=new TreeNode(text,ic,ic){Tag=n.Key}; c.Add(t); t.Checked=on;
    if(!n.Gom) foreach(var k in n.Kids) Add(t.Nodes,k,k.Name,on); if(opened.Contains(n.Key)) t.Expand(); return t;
  }
  static void Cascade(TreeNode t,bool v){ foreach(TreeNode k in t.Nodes){ k.Checked=v; Cascade(k,v); } }
  public void SetAll(bool v){ busy=true; foreach(TreeNode t in tree.Nodes){ t.Checked=v; Cascade(t,v); } busy=false; Fill(); }
  bool TheoCum{ get{ try{ return !File.Exists(P("xem.txt"))||File.ReadAllText(P("xem.txt")).Trim()!="0"; }catch(Exception){ return true; } } }
  Font dam0; Font dam{ get{ return dam0??(dam0=Fnt("Segoe UI",9.5f,FontStyle.Bold)); } }
  public void Fill(){
    var on=new HashSet<string>(Each(tree.Nodes).Where(t=>t.Checked).Select(t=>(string)t.Tag)); AllRows=Bom.Build(Sess,on,merge.Checked,Pend,PendX,theoCum.Checked); foreach(var a in AllRows) a.Cls=Kinds.Of(a); string[] cl={null,"GC","KC","MN","SP",""}; int fx=Math.Max(0,filter.SelectedIndex); busy=true; for(int z=0;z<6;z++){ int cnt=z==0?AllRows.Count:AllRows.Count(a=>a.Cls==cl[z]); string tx=(z==0?"Tất cả":Loai.Name(cl[z]))+" ("+cnt+")"; if((string)filter.Items[z]!=tx) filter.Items[z]=tx; } if(filter.SelectedIndex!=fx) filter.SelectedIndex=fx; busy=false; Rows=fx==0?AllRows:AllRows.Where(a=>a.Cls==cl[fx]).ToList(); var amber=Color.FromArgb(176,96,0);
    bool nm2=Sess.SelectMany(s=>s.Root.Kids).Count()>1; merge.Visible=nm2||merge.Checked; grid.Columns[1].Visible=AllRows.Select(a=>a.Machine).Distinct().Count()>1; grid.Rows.Clear(); int i=0; foreach(var r in Rows){ int n=grid.Rows.Add(++i,r.Machine,r.Cum,r.Name,r.Qty,Loai.Name(r.Cls),r.Mat==""?(Loai.Lam(r.Cls)?"Chưa gán":""):r.Mat,r.Treat,r.Fin,r.Size>0?"Gom "+r.Size+" mảnh":(r.Surf?"Chỉ có mặt"+(r.Pend||r.Bad?", ":""):"")+(r.Pend?(r.Mat+r.Treat+r.Fin==""?"Chờ xoá":"Chờ ghi"):"")+(r.Pend&&r.Bad?", ":"")+(r.Bad?"Chưa đặt tên":"")); if(!Loai.Lam(r.Cls)){ var kc=grid.Rows[n].Cells[5].Style; kc.ForeColor=kc.SelectionForeColor=r.Cls==""?amber:Ui.Grey; } if(r.Pend) foreach(int z in new[]{6,7,8}){ var c=grid.Rows[n].Cells[z].Style; c.ForeColor=c.SelectionForeColor=Ui.Blue; } if(r.NoMat){ var c=grid.Rows[n].Cells[6].Style; c.ForeColor=c.SelectionForeColor=amber; } grid.Rows[n].Cells[2].ToolTipText=r.Cum; { var c=grid.Rows[n].Cells[2].Style; bool lap=theoCum.Checked&&i>1&&Rows[i-2].Nhom==r.Nhom; c.ForeColor=lap?Color.FromArgb(150,160,172):Ui.Ink; if(!lap) c.Font=dam; } if(theoCum.Checked&&r.Nhom%2==1) grid.Rows[n].DefaultCellStyle.BackColor=Color.FromArgb(246,249,252); if(r.Bad) grid.Rows[n].DefaultCellStyle.BackColor=Color.FromArgb(255,243,205); } grid.ClearSelection();
    act.Enabled=give.Enabled=drop.Enabled=Rows.Count>0; int pc=PendHere().Count; write.Enabled=pc>0; write.Text=pc>0?"Ghi vào Creo ("+pc+")":"Ghi vào Creo"; int nm=Rows.Count(r=>r.NoMat); int bad=Rows.Count(r=>r.Bad);
    kGC.Enabled=kKC.Enabled=kMN.Enabled=kAuto.Enabled=Rows.Count>0; int un=AllRows.Count(r=>r.Cls=="");
    if(Rows.Count==0&&AllRows.Count>0) Say("Không có dòng nào thuộc loại này.",Grey);
    else if(Rows.Count==0) Say("Chưa có chi tiết nào. Hãy tích cụm hoặc chi tiết bên trái.",Grey);
    else Say("Tổng "+Rows.Sum(r=>r.Qty)+" chi tiết, "+Rows.Count+" dòng."+(un>0?" "+un+" dòng chưa rõ loại.":"")+(nm>0?" "+nm+" dòng gia công chưa có vật liệu.":"")+(bad>0?" "+bad+" dòng chưa đặt tên (tô vàng).":""),Green);
  }
  // --- Phan loai
  // Cho nut "Tim vat lieu" trong Creo biet chi tiet nao la hang mua ngoai: ma <tab> 1/0
  void GhiMuaNgoai(){ try{ var sb=new StringBuilder(); var co=new HashSet<string>(); foreach(var s in Sess){ var on=new HashSet<string>(); Keys2(s.Root,on); var gc=new Dictionary<string,string>(); foreach(var b in Bom.Build(new[]{s},on,false,Pend)) foreach(var id in b.Ids) gc[id]=Kinds.Of(b); foreach(var k in Parts(s.Root)) if(k.Sys!=""&&co.Add(k.Sys)) sb.Append(k.Sys+"\t"+(gc.ContainsKey(Bom.Id(k))&&!Loai.Mua(gc[Bom.Id(k)])?"0\t"+gc[Bom.Id(k)]:"1\t"+(gc.ContainsKey(Bom.Id(k))?gc[Bom.Id(k)]:"MN"))+"\r\n"); }
      if(sb.Length>0) File.WriteAllText(P("mua_ngoai.txt"),sb.ToString(),new UTF8Encoding(false)); }catch(Exception e){ lastError=e.Message; } }
  void SaveKinds(){ try{ Kinds.Save(P("phan_loai.txt")); GhiMuaNgoai(); }catch(Exception e){ lastError=e.Message; Say("Không lưu được phân loại: "+e.Message,Color.Firebrick); } }
  public void Classify(string c){
    var ix=Chosen(); if(ix==null) return; foreach(int i in ix){ string k=Loai.Key(Rows[i]); if(c==null) Kinds.Hand.Remove(k); else Kinds.Hand[k]=c; } SaveKinds(); Redraw(ix);
    Say(c==null?"✓  "+ix.Count+" dòng trở về phân loại tự động.":"✓  Đã xếp "+ix.Count+" dòng vào "+Loai.Name(c)+". Lần sau gặp tên này sẽ tự nhận.",Green);
  }
  void EditRules(){ using(var f=new RuleForm(Kinds.Rules)) { Hien(f); if(f.DialogResult==DialogResult.OK){ Kinds.Rules=f.Result; SaveKinds(); Fill(); } } }
  // --- Khung ten 2D
  static void Keys2(Node n,HashSet<string> o){ o.Add(n.Key); foreach(var k in n.Kids) Keys2(k,o); }
  List<Row> KhungBom(Node n,HashSet<string> on,string cls="GC"){ var one=new Session{Id="x",Label=""}; one.Root.Key="x"; one.Root.Kids.Add(n); return Bom.Build(new[]{one},on,false,Pend,PendX).Where(b=>b.Size==0&&b.Ids.Count>0&&(cls=="GC"?Loai.Lam(Kinds.Of(b)):cls=="MN"?Loai.Mua(Kinds.Of(b)):Kinds.Of(b)==cls)).ToList(); }
  // Mo tu nut trong Creo thi chi lay dung phien Creo do. toVe: cac to cua ban ve dang mo (ten to, ma 3D, ten 3D, P/A)
  bool chiPhien; List<string[]> toVe=new List<string[]>(); int coVe=-1;
  List<string> ChuaLoai(KMay m,KCum c){ var on=new HashSet<string>(); Keys2(c.N,on); return KhungBom(c.N,on,"").Select(b=>Gom.BoDuoi(Gom.Base(b.Name))).Distinct().OrderBy(z=>z).ToList(); }
  void XepGC(KMay m,KCum c){ var on=new HashSet<string>(); Keys2(c.N,on); foreach(var b in KhungBom(c.N,on,"")) Kinds.Hand[Loai.Key(b)]="GC"; SaveKinds(); if(Step==3) Fill(); }
  // Chi tiet da co to ban ve la hang gia cong, tru khi nguoi dung da tu xep loai
  public int LoaiTheoVe(Session s){ var co=new HashSet<string>(toVe.Where(z=>z[3]=="P"&&z[1]!="").Select(z=>z[1])); if(co.Count==0) return 0; var on=new HashSet<string>(); Keys2(s.Root,on); int n=0; foreach(var b in Bom.Build(new[]{s},on,false,Pend)) if(b.Size==0&&b.Ids.Overlaps(co)&&!Kinds.Hand.ContainsKey(Loai.Key(b))&&!Loai.Lam(Kinds.Of(b))){ Kinds.Hand[Loai.Key(b)]="GC"; n++; } if(n>0){ SaveKinds(); if(Step==3) Fill(); } return n; }
  public List<KMay> KhungData(){
    var o=new List<KMay>(); foreach(var s in Sess.Where(z=>!chiPhien||z.Id==uu)) foreach(var top in s.Root.Kids.Where(k=>!k.Part)){
      var m=new KMay{Id=s.Id,Top=top.Name,Label=s.Label+" · "+top.Name}; m.Asm.Add(top); m.Asm.AddRange(Asms(top)); foreach(var x in m.Asm.Concat(Gom.Parts(top))){ int c; m.Count.TryGetValue(x.Sys,out c); m.Count[x.Sys]=c+1; }
      var on=new HashSet<string>(); Keys2(top,on); AddCum(m,top,0,new HashSet<string>(KhungBom(top,on).Concat(KhungBom(top,on,"")).SelectMany(x=>x.Ids)),s.Label+" · "); if(m.Cums.Count>0) o.Add(m); }
    return o.OrderBy(m=>m.Id==uu?0:1).ToList();
  }
  public List<KRow> KhungRows(KMay m,KCum c){
    var on=new HashSet<string>(); Keys2(c.N,on); foreach(var x in KhungForm.Skip(c.N,Khung)){ var no=new HashSet<string>(); Keys2(x,no); on.ExceptWith(no); }
    var map=new Dictionary<string,Row>(); foreach(var b in KhungBom(c.N,on)) foreach(var id in b.Ids) map[id]=b;
    var mua=new HashSet<string>(KhungBom(c.N,on,"MN").SelectMany(b=>b.Ids)); var l=new List<KRow>(); KTree(m,c.N,c.N.Sys,null,0,on,map,mua,new HashSet<object>(),l); var sub=Asms(c.N).ToList(); foreach(var r in l) if(r.Asm) r.Qty=sub.Count(x=>x.Sys==r.Sys); else if(r.Bth) r.Qty=r.Par.Qty; return l;
  }
  // Theo dung thu tu cay Creo; chi tiet (hoac cum con) lap lai trong cung cum chi co 1 ban ve, o cho gap dau tien
  void KTree(KMay m,Node n,string cum,KRow par,int d,HashSet<string> on,Dictionary<string,Row> map,HashSet<string> mua,HashSet<object> seen,List<KRow> l){
    foreach(var k in n.Kids){ if(!on.Contains(k.Key)||k.Gom) continue; Row b; KRow r;
      if(k.Part){ if(k.Sys==""||!map.TryGetValue(k.Sys,out b)||!seen.Add(b)) continue; r=new KRow{Sys=k.Sys,Creo=b.Name,Mat=b.Mat,Qty=b.Qty,MTreat=b.Treat,MFin=b.Fin}; }
      else { if(!Gom.Parts(k).Any(p=>on.Contains(p.Key)&&map.ContainsKey(p.Sys))||k.Sys==""||!seen.Add("A"+k.Sys)) continue; r=new KRow{Sys=k.Sys,Creo=k.Name,Asm=true}; if(!Khung.Loai.TryGetValue(cum+"|"+k.Sys,out r.Loai)) r.Loai=Asms(k).Any(x=>x.Gom)||Gom.Parts(k).Any(p=>mua.Contains(p.Sys))?"L":"H"; r.Flat=r.Loai=="K"; // co hang mua ben trong thi la cum lap
        var mt=Gom.Parts(k).Where(p=>map.ContainsKey(p.Sys)).Select(p=>map[p.Sys].Mat).Distinct().ToArray(); if(!r.Flat&&!mt.Contains("")) r.Mat=string.Join("/",mt); }
      r.Par=par; r.Depth=d; m.Count.TryGetValue(r.Sys,out r.All); Khung.Fill(cum,r); if(r.Flat) r.Ma=r.Ten=""; l.Add(r); if(r.Loai=="G"){ var w=new KRow{Sys=k.Sys+"#BTH",Creo="Bản tổng hàn: "+KhungStore.Clean(k.Name),Bth=true,Mat=r.Mat,Par=r,Depth=d,All=r.All}; Khung.Fill(cum,w); l.Add(w); }
      if(!k.Part) KTree(m,k,cum,r,d+1,on,map,mua,seen,l); }
  }
  // Danh sach chon cum: ca may va cac cum con 3 cap, chi giu cum co chi tiet gia cong; cac ban giong nhau chi hien 1 lan
  static void AddCum(KMay m,Node n,int d,HashSet<string> have,string pre){
    var c=new KCum{N=n,Label=(d==0?pre:new string(' ',d*5))+n.Name}; if(!Gom.Parts(n).Any(p=>have.Contains(p.Sys))||m.Cums.Any(x=>x.N.Sys==n.Sys)) return; m.Cums.Add(c); if(d<3&&!n.Gom) foreach(var k in n.Kids) if(!k.Part) AddCum(m,k,d+1,have,pre);
  }
  // Danh dau chi tiet nao da co to ban ve. Tra ve cau tom tat neu Annotation da tra loi
  string ReadSheets(KMay m,KCum c,List<KRow> rows){
    string f=P("banve_"+m.Id.Substring(6)+".txt"), t=""; try{ if(File.Exists(f)) t=Session.Decode(File.ReadAllBytes(f)); }catch(IOException){ } if(!t.Contains("HET")) return null;
    var map=new Dictionary<string,string>(); int sheets=0, free=0, other=0; bool stop=false; var mine=new HashSet<string>(rows.Select(r=>r.Sys)); mine.Add(c.N.Sys); foreach(var a in Asms(c.N)) mine.Add(a.Sys);
    foreach(var x in t.Split('\n').Select(x=>x.TrimEnd('\r').Split('\t'))){ if(x[0]=="KHAC") stop=true; if(x[0]!="T"||x.Length!=3) continue; sheets++; if(x[2]==""){ free++; continue; } if(!mine.Contains(x[2])) other++; string v; map[x[2]]=map.TryGetValue(x[2],out v)?v+", "+x[1]:x[1]; }
    if(stop) return "Chưa cập nhật gì: bản vẽ đang mở có vẻ không phải của cụm này ("+other+"/"+sheets+" tờ vẽ chi tiết ở cụm khác). Hãy mở đúng bản vẽ hoặc chọn đúng cụm.";
    foreach(var r in rows){ string v; r.To=map.TryGetValue(r.Sys,out v)?v:"Chưa có"; } int miss=rows.Count(r=>r.To=="Chưa có"&&!r.Flat);
    return "✓  Annotation đã nhận. Bản vẽ có "+sheets+" tờ"+(free>0?", "+free+" tờ không gắn với 3D":"")+(other>0?", "+other+" tờ vẽ chi tiết ngoài cụm":"")+". "+(miss>0?miss+" dòng của cụm chưa có tờ.":"Mọi chi tiết gia công của cụm đều có bản vẽ.")+Lech(rows);
  }
  // Chi nhac khi ban ve dang theo quy uoc 7 chu so (it nhat mot nua so to dung)
  static string Lech(List<KRow> rows){
    var got=rows.Where(r=>r.To!=""&&r.To!="Chưa có"&&r.So!="").ToList(); var bad=got.Where(r=>!KhungForm.Fit(r)).ToList(); if(bad.Count==0||bad.Count*2>got.Count) return "";
    return "\nSố tờ khác quy ước: "+string.Join("; ",bad.Take(3).Select(r=>r.To+" nên là "+r.So).ToArray())+(bad.Count>3?"; và "+(bad.Count-3)+" tờ nữa":"")+".";
  }
  // rows = null: chi luu. Nguoc lai gui du lieu cua DUNG cum dang chon sang Creo dang mo cum do
  public void SaveKhung(KMay m,KCum c,List<KRow> rows,int bo){
    Khung.Save(P("ten_ve.txt")); if(rows==null) return; Del(P("banve_"+m.Id.Substring(6)+".txt")); var v=Khung.MayOf(m.Top); var cu=Khung.CumOf(c.N); var sb=new StringBuilder(); var seen=new HashSet<string>(); var bu=new Dictionary<string,string[]>(); foreach(var r in rows) bu[r.Sys]=r.Buoc;
    Action<string,string,string,string,string,int,string,string,string> ln=(sys,ten,ma,rev,mat,qty,dn,tr,fi)=>{ if(sys!=""&&seen.Add(sys)) sb.Append("K\t"+string.Join("\t",new[]{sys,v[0],ten,ma,mat,qty.ToString("00"),rev,dn,tr,fi,v[3],v[4],v[5]}.Concat(bu.ContainsKey(sys)?bu[sys]:new[]{"","",""}).ToArray())+"\r\n"); };
    Func<string,int,int> qn=(sys,one)=>{ int all; return bo>0?one*bo:m.Count.TryGetValue(sys,out all)?all:one; }; // bo = 0: ghi tong ca may
    foreach(var r in rows) if(!r.Flat) ln(r.Sys,r.Ten,r.Ma,r.Rev,r.Mat,qn(r.Bth?r.Par.Sys:r.Sys,r.Qty),KhungStore.DrawNo(r),r.Treat==r.MTreat?"":r.Treat,r.Fin==r.MFin?"":r.Fin);
    string ma2=v[2]==""||cu[1]==""?"":v[2]+"-"+cu[1]; ln(c.N.Sys,cu[0],ma2,ma2==""?"":"R0","",qn(c.N.Sys,1),ma2==""?"":ma2+"-R0","",""); // ban ve lap cua cum
    var sub=Asms(c.N).ToList(); foreach(var a in sub) ln(a.Sys,Khung.CumOf(a)[0],"","","",qn(a.Sys,sub.Count(x=>x.Sys==a.Sys)),"","","");
    File.WriteAllText(P("khung_"+m.Id.Substring(6)+".txt"),sb.ToString(),new UTF8Encoding(false));
  }
  public string KhungCmd{ get{ return "(load \""+Fwd+"/"+LspKt+"\") ts_viec_tiep complete"; } }
  // Lenh chi chay trong dung Creo co ma phien nay, cac Creo khac bo qua
  string Rieng(KMay m){ File.WriteAllText(P(LspTd),"(in-package :ts-tools)\r\n(defvar *ts-id* nil)\r\n(when (equal *ts-id* \""+m.Id.Substring(6)+"\") (load \""+Fwd+"/"+LspKt+"\"))\r\n",new UTF8Encoding(false)); return "(load \""+Fwd+"/"+LspTd+"\")"; }
  public KhungForm MakeKhung(){ KhungForm.guiCmd=Rieng; var l=KhungData(); return l.Count==0?null:NoiK(new KhungForm(l,Khung,KhungCmd,KhungRows,(m,c,r,n)=>{ try{ SaveKhung(m,c,r,n); }catch(Exception e){ lastError=e.Message; MessageBox.Show(this,"Không lưu được: "+e.Message,"Khung tên"); } },ReadSheets)); }
  KhungForm NoiK(KhungForm f){ f.NoiChua(ChuaLoai,XepGC); if(chiPhien&&coVe>=0) f.ChonTheo(toVe.Select(z=>z[1]).ToList(),toVe.Count); return f; }
  void OpenKhung(){ try{ NapXuLy(); KhungForm.Ky=XL.Ky.ToList(); using(var f=MakeKhung()){ if(f==null) Say("Model này không có chi tiết nào để ra bản vẽ hoặc gửi gia công. Nếu tool xếp nhầm, hãy bấm Phân loại trong Creo rồi chọn Gia công.",Color.Firebrick); else { Hien(f); bool m=false; foreach(var n in new[]{f.Des.Text,f.Chk.Text,f.App_.Text}) if(n.Trim().Length>1) m|=XuLy.Them(XL.Ky,n); if(m) LuuXuLy(); } } }catch(Exception e){ lastError=e.Message; Say("Không mở được khung tên: "+e.Message,Color.Firebrick); } }
  // --- Xuat STEP / DXF gui gia cong
  void DelTmp(string d){ try{ if(Directory.Exists(d)){ foreach(var f in Directory.GetFiles(d,"*.*").Where(x=>x.EndsWith(".stp")||x.EndsWith(".dxf"))) File.Delete(f); if(Directory.GetFileSystemEntries(d).Length==0) Directory.Delete(d); } }catch(Exception e){ lastError=e.Message; } }
  // Cum tong da danh so ben 3D chua cum nay; null neu chua danh so
  static Node Goc3D(KMay m,KCum c){ return m.Asm.Where(a=>a.MaG!=""&&(a==c.N||Asms(a).Contains(c.N))).LastOrDefault(); }
  // 3D la goc: dong nao da co so luu trong 3D thi lay ma theo do, giong het khung ten ban ve
  static void So3D(KMay m,KCum c,List<XRow> l){
    var g=Goc3D(m,c); if(g==null) return; var so=new Dictionary<string,string>(); foreach(var k in Asms(g).Concat(Gom.Parts(g))) if(DanhSo.Dang(k.So)) so[k.Sys]=k.So; so[g.Sys]="1";
    foreach(var x in l){ string s; if(!so.TryGetValue(x.R.Bth&&x.R.Par!=null?x.R.Par.Sys:x.R.Sys,out s)) continue; x.Ma=g.MaG+DanhSo.Duoi(s)+(x.R.Bth?"(BTH)":""); if(g.TenG!="") x.Ten=(g.TenG+DanhSo.Duoi(s).Replace('-',' ')+(x.R.Bth?" (BTH)":"")); x.R.Ma=x.Ma; x.R.Rev=""; }
  }
  public List<XRow> XuatRows(KMay m,KCum c){
    var v=Khung.MayOf(m.Top); var cu=Khung.CumOf(c.N); int bo; if(!int.TryParse(cu[2],out bo)||bo<1) bo=1; bool all=v[1]=="M"; int qc; m.Count.TryGetValue(c.N.Sys,out qc); string ma=v[2]==""||cu[1]==""?"":v[2]+"-"+cu[1];
    var l=new List<XRow>{new XRow{On=false,Ma=ma,Ten=cu[0],R=new KRow{Sys=c.N.Sys,Creo="Cả cụm: "+KhungStore.Clean(c.N.Name),Ma=ma,Rev=ma==""?"":"R0",Asm=true,Qty=all?Math.Max(1,qc):bo}}};
    foreach(var r in KhungRows(m,c)){ if(r.Flat||r.Sys==c.N.Sys) continue; r.Qty=all?r.All:r.Qty*bo; l.Add(new XRow{R=r,Ma=r.Ma,Ten=r.Ten,HasStep=!r.Bth}); } So3D(m,c,l);
    // ket cau: chi tiet xep KC; cum han la ket cau khi moi chi tiet tu lam ben trong deu la KC
    var on=new HashSet<string>(); Keys2(c.N,on); var kc=new HashSet<string>(KhungBom(c.N,on,"KC").SelectMany(b=>b.Ids)); var gc=new HashSet<string>(KhungBom(c.N,on).SelectMany(b=>b.Ids)); gc.ExceptWith(kc); var theo=new Dictionary<string,bool>(); foreach(var a in Asms(c.N)){ var p=Gom.Parts(a).Select(Bom.Id).ToList(); theo[a.Sys]=p.Any(kc.Contains)&&!p.Any(gc.Contains); }
    var idp=new Dictionary<string,string>(); foreach(var p in Gom.Parts(c.N)) idp[p.Sys]=Bom.Id(p); foreach(var x in l.Skip(1)){ var r=x.R.Bth&&x.R.Par!=null?x.R.Par:x.R; bool b; string d; x.Kc=r.Asm?theo.TryGetValue(r.Sys,out b)&&b:idp.TryGetValue(r.Sys,out d)&&kc.Contains(d); } return l;
  }
  string XF(string k,XJob j){ return P(k+j.Id.Substring(6)+".txt"); } string XTmp(XJob j){ return P("xuat_"+j.Id.Substring(6)); }
  public string XuatCmd{ get{ return "(load \""+Fwd+"/"+LspXu+"\") ts_xuat complete"; } }
  static string HetFile(string f){ try{ if(!File.Exists(f)) return null; string t=Session.Decode(File.ReadAllBytes(f)); return t.TrimEnd().EndsWith("HET")?t:null; }catch(IOException){ return null; } }
  public XuatForm MakeXuat(){
    var l=KhungData(); if(l.Count==0) return null; try{ Xuat.K.Load(P("he_so_k.txt")); Xuat.R.Load(P("bang_ren.txt")); }catch(Exception e){ lastError=e.Message; } string dest=""; try{ if(File.Exists(P("xuat_vao.txt"))) dest=Session.Decode(File.ReadAllBytes(P("xuat_vao.txt"))).Trim(); }catch(Exception e){ lastError=e.Message; } if(dest=="") dest=Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments),"Gui gia cong");
    var xf=new XuatForm(l,XuatRows,dest,(m,c)=>{ var g3=Goc3D(m,c); if(g3!=null&&(g3==c.N||DanhSo.Dang(c.N.So))) return g3.MaG+(g3==c.N?"":DanhSo.Duoi(c.N.So))+" "+KhungStore.Clean(c.N==g3&&g3.TenG!=""?g3.TenG:c.N.Name); var v=Khung.MayOf(m.Top); var cu=Khung.CumOf(c.N); return (v[2]==""||cu[1]==""?"":v[2]+"-"+cu[1]+" ")+(cu[0]==""?KhungStore.Clean(c.N.Name):cu[0]); },
      j=>{ Del(XF("kqxuat_",j)); Del(XF("renxuat_",j)); DelTmp(XTmp(j)); Directory.CreateDirectory(XTmp(j)); File.WriteAllText(XF("xuat_",j),Xuat.JobText(j),new UTF8Encoding(false)); return XuatCmd; },
      j=>HetFile(XF("kqxuat_",j)),j=>HetFile(XF("renxuat_",j)),
      XTmp,d=>{ try{ File.WriteAllText(P("xuat_vao.txt"),d,new UTF8Encoding(false)); }catch(Exception e){ lastError=e.Message; } },()=>Xuat.K.Save(P("he_so_k.txt")),()=>Xuat.R.Save(P("bang_ren.txt"))); if(!KhongHoi) xf.TheoDuAn(m=>{ string e; return DuCua(new[]{m.Top},"Gui gia cong",out e); },m=>NoiLuu(new List<string>{m.Top},"Gui gia cong",true)); xf.NoiChua(ChuaLoai,XepGC); if(chiPhien&&coVe>=0) xf.ChonTheo(toVe.Select(z=>z[1]).ToList(),toVe.Count); return xf;
  }
  void OpenXuat(){ OpenXuat(null); }
  void OpenXuat(bool? hai){ try{ using(var f=MakeXuat()){ if(f==null) Say("Model này không có chi tiết nào để ra bản vẽ hoặc gửi gia công. Nếu tool xếp nhầm, hãy bấm Phân loại trong Creo rồi chọn Gia công.",Color.Firebrick); else { if(hai!=null) f.CheDo(hai.Value); Hien(f); foreach(var s in Sess) DelTmp(P("xuat_"+s.Id.Substring(6))); } } }catch(Exception e){ lastError=e.Message; Say("Không mở được mục xuất file: "+e.Message,Color.Firebrick); } }
  // --- Vat lieu
  void LoadMats(){ try{ Mats=MatLib.Load(P("vat_lieu.txt")); }catch(Exception e){ lastError=e.Message; Mats=MatLib.Default(); } string old=pick.Text; pick.Items.Clear(); foreach(var m in Mats) pick.Items.Add(m.Name); pick.Text=old;
    Pend.Clear(); PendX.Clear(); try{ if(File.Exists(P("cho_ghi.txt"))) foreach(var l in Session.Decode(File.ReadAllBytes(P("cho_ghi.txt"))).Split('\n')){ var f=l.TrimEnd('\r').Split('\t'); if(f.Length==2&&f[0]!="") Pend[f[0]]=f[1]; else if(f.Length==4&&f[0]=="X") PendX[f[1]]=new[]{f[2]=="="?null:f[2],f[3]=="="?null:f[3]}; } }catch(Exception e){ lastError=e.Message; } }
  void SavePend(){ try{ string f=P("cho_ghi.txt"); if(Pend.Count+PendX.Count==0){ if(File.Exists(f)) File.Delete(f); } else { Directory.CreateDirectory(Dir); File.WriteAllText(f,string.Concat(Pend.Select(p=>p.Key+"\t"+p.Value+"\r\n").ToArray())+string.Concat(PendX.Select(p=>"X\t"+p.Key+"\t"+(p.Value[0]??"=")+"\t"+(p.Value[1]??"=")+"\r\n").ToArray()),new UTF8Encoding(false)); } }catch(Exception e){ lastError=e.Message; } }
  static IEnumerable<Node> Parts(Node n){ foreach(var k in n.Kids) if(k.Part) yield return k; else foreach(var x in Parts(k)) yield return x; }
  // Xu ly vat lieu, be mat dang cho ghi: ma -> {vat lieu, be mat}; null = giu nguyen, "" = xoa
  public Dictionary<string,string[]> PendX=new Dictionary<string,string[]>(); public XuLy XL=new XuLy(); public ComboBox pTreat=new ComboBox(), pFin=new ComboBox(); Label lMat=new Label(), lTreat=new Label(), lFin=new Label(); public CheckBox theoCum=new CheckBox();
  void NapXuLy(){ try{ XL.Load(P("xu_ly.txt")); }catch(Exception e){ lastError=e.Message; } foreach(var q in new[]{new{C=pTreat,L=XL.Nhiet},new{C=pFin,L=XL.Be}}){ string cu=q.C.Text; q.C.Items.Clear(); q.C.Items.Add(XuLy.Khong); foreach(var s in q.L) q.C.Items.Add(s); q.C.Text=cu; } }
  void LuuXuLy(){ try{ Directory.CreateDirectory(Dir); XL.Save(P("xu_ly.txt")); }catch(Exception e){ lastError=e.Message; } }
  bool ChoGhi(string id){ return Pend.ContainsKey(id)||PendX.ContainsKey(id); }
  HashSet<string> PendHere(){ return new HashSet<string>(Sess.SelectMany(s=>Parts(s.Root)).Select(k=>Bom.Id(k)).Where(ChoGhi)); }
  // Creo da co dung vat lieu thi bo khoi danh sach cho
  void Settle(){ int n=Pend.Count; foreach(var g in Sess.SelectMany(s=>Parts(s.Root)).Where(k=>Pend.ContainsKey(Bom.Id(k))).GroupBy(k=>Bom.Id(k)).ToList()) if(g.All(k=>k.Mat==Pend[g.Key])) Pend.Remove(g.Key); int nx=PendX.Count; foreach(var g in Sess.SelectMany(s=>Parts(s.Root)).Where(k=>PendX.ContainsKey(Bom.Id(k))).GroupBy(k=>Bom.Id(k)).ToList()){ var v=PendX[g.Key]; if(g.All(k=>(v[0]==null||k.Treat==v[0])&&(v[1]==null||k.Fin==v[1]))) PendX.Remove(g.Key); } if(Pend.Count!=n||PendX.Count!=nx) SavePend(); }
  static void Dau(params ComboBox[] l){ foreach(var q in l) try{ q.Select(0,0); }catch(Exception){ } }
  public void SelectRows(IEnumerable<int> ix){ grid.ClearSelection(); foreach(int i in ix) if(i<grid.Rows.Count) grid.Rows[i].Selected=true; }
  List<int> Chosen(){ var ix=grid.SelectedRows.Cast<DataGridViewRow>().Select(x=>(int)x.Cells[0].Value-1).ToList(); if(ix.Count==0){ Say("Hãy chọn dòng trước: bấm vào dòng, giữ Ctrl hoặc Shift để chọn nhiều, Ctrl+A để chọn tất cả.",Color.Firebrick); return null; } return ix; }
  void Redraw(List<int> ix){ Settle(); SavePend(); int top=grid.FirstDisplayedScrollingRowIndex; Fill(); if(filter.SelectedIndex==0) SelectRows(ix); if(top>=0&&top<grid.Rows.Count) try{ grid.FirstDisplayedScrollingRowIndex=top; }catch(Exception){ } }
  public void Give(){
    var ix=Chosen(); if(ix==null) return; string vl=pick.Text.Trim(), xt=XuLy.Sach(pTreat.Text), xf=XuLy.Sach(pFin.Text); if(vl+xt+xf==""){ Say("Hãy chọn ít nhất một ô: vật liệu, xử lý vật liệu hoặc xử lý bề mặt.",Color.Firebrick); return; }
    var m=Mats.FirstOrDefault(x=>x.Name.Equals(vl,StringComparison.OrdinalIgnoreCase)); if(m==null&&vl!=""){ Say("“"+vl+"” chưa có trong thư viện. Bấm Thư viện để thêm.",Color.Firebrick); return; }
    var go=ix.Where(i=>!Loai.Mua(Rows[i].Cls)&&Rows[i].Size==0).ToList(); if(go.Count==0){ Say("Các dòng này là hàng mua ngoài hoặc cụm đã gom nên không gán vật liệu. Nếu là hàng gia công, hãy bấm Gia công trước.",Color.Firebrick); return; }
    bool moi=XuLy.Them(XL.Nhiet,xt)|XuLy.Them(XL.Be,xf); if(moi){ LuuXuLy(); NapXuLy(); } Func<string,string> gt=s=>s==""?null:s.Equals(XuLy.Khong,StringComparison.OrdinalIgnoreCase)?"":s; string t=gt(xt), f=gt(xf);
    bool learn=false; foreach(int i in go){ foreach(var id in Rows[i].Ids){ if(m!=null) Pend[id]=m.Name; if(t!=null||f!=null){ string[] cu; PendX.TryGetValue(id,out cu); PendX[id]=new[]{t??(cu==null?null:cu[0]),f??(cu==null?null:cu[1])}; } } if(Rows[i].Cls==""){ Kinds.Hand[Loai.Key(Rows[i])]="GC"; learn=true; } } if(learn) SaveKinds(); int skip=ix.Count-go.Count; Redraw(ix);
    Say("✓  Đã gán "+string.Join(", ",new[]{vl==""?"":m.Name,t==""?"không xử lý vật liệu":xt,f==""?"không xử lý bề mặt":xf}.Where(s=>s!="").ToArray())+" cho "+go.Count+" dòng"+(skip>0?", bỏ qua "+skip+" dòng mua ngoài":"")+". Bấm Ghi vào Creo để lưu vào model.",Green); Dau(pick,pTreat,pFin);
  }
  // Dang cho ghi thi huy viec cho; da co trong Creo thi danh dau cho xoa
  public void Ungive(){
    var ix=Chosen(); if(ix==null) return; var coVl=new HashSet<string>(); var coXl=new HashSet<string>(); foreach(var k in Sess.SelectMany(s=>Parts(s.Root))){ if(k.Mat!="") coVl.Add(Bom.Id(k)); if(k.Treat+k.Fin!="") coXl.Add(Bom.Id(k)); }
    int undo=0, del=0; foreach(var id in ix.SelectMany(i=>Rows[i].Ids).Distinct().ToList()){ bool a=Pend.Remove(id), b=PendX.Remove(id); if(a||b) undo++; else if(coVl.Contains(id)||coXl.Contains(id)){ if(coVl.Contains(id)) Pend[id]=""; if(coXl.Contains(id)) PendX[id]=new[]{"",""}; del++; } } Redraw(ix);
    if(undo+del==0) Say("Các dòng này chưa có vật liệu, không có gì để xoá.",Grey);
    else Say("✓  "+(undo>0?"Đã huỷ "+undo+" mục đang chờ. ":"")+(del>0?del+" loại chờ xoá vật liệu và xử lý, bấm Ghi vào Creo để thực hiện.":""),Green);
  }
  // Thu vien rieng: luu ca 3 danh sach; giu ban truoc do trong thu_vien_truoc.txt
  void EditLib(int mo=0){ LoadMats(); NapXuLy(); var cu=new ThuVien{Vl=Mats,Nhiet=XL.Nhiet,Be=XL.Be,Ky=XL.Ky}; using(var f=new ThuVienForm(cu,mo)){ Hien(f); if(f.Result==null||f.DialogResult!=DialogResult.OK) return; var v=f.Result;
    try{ Directory.CreateDirectory(Dir); File.WriteAllText(P("thu_vien_truoc.txt"),cu.Chu(),new UTF8Encoding(true)); MatLib.Save(P("vat_lieu.txt"),v.Vl); XL.Nhiet=v.Nhiet; XL.Be=v.Be; XL.Ky=v.Ky; XL.Save(P("xu_ly.txt")); LoadMats(); NapXuLy(); Say("✓  Đã lưu thư viện: "+v.Vl.Count+" vật liệu, "+v.Nhiet.Count+" xử lý vật liệu, "+v.Be.Count+" xử lý bề mặt, "+v.Ky.Count+" người ký.",Green); }catch(Exception e){ lastError=e.Message; Say("Không lưu được thư viện: "+e.Message,Color.Firebrick); } } }
  // Ghi file viec cho tung phien Creo. Tra ve cac phien co viec, hoac null neu co vat lieu khong con trong thu vien
  Dictionary<string,int> jobs=new Dictionary<string,int>();
  public string WriteJobs(){
    jobs.Clear(); foreach(var f in Directory.GetFiles(Dir,"*gan_*.txt")) Del(f);
    var miss=PendHere().Where(Pend.ContainsKey).Select(id=>Pend[id]).Distinct().Where(n=>n!=""&&!Mats.Any(m=>m.Name==n)).ToArray(); if(miss.Length>0) return "Không còn trong thư viện: "+string.Join(", ",miss)+". Hãy thêm lại hoặc gán vật liệu khác.";
    foreach(var s in Sess){ var sb=new StringBuilder(); int n=0; foreach(var g in Parts(s.Root).Where(k=>ChoGhi(Bom.Id(k))).GroupBy(k=>k.Sys)){ string v; string id=Bom.Id(g.First()); if(!Pend.TryGetValue(id,out v)) v="="; string[] xl; PendX.TryGetValue(id,out xl); sb.Append("G\t"+g.Key+"\t"+v+"\t"+(v==""||v=="="?0:(long)Math.Round(Mats.First(x=>x.Name==v).Dens*1e6))+"\t"+(xl==null?"=":xl[0]??"=")+"\t"+(xl==null?"=":xl[1]??"=")+"\r\n"); n++; }
      if(n>0){ File.WriteAllText(P("gan_"+s.Id.Substring(6)+".txt"),sb+"HET\r\n",new UTF8Encoding(false)); jobs[s.Id]=n; } }
    return null;
  }
  public string GanCmd{ get{ return "(load \""+Fwd+"/"+LspGan+"\") ts_gan_vat_lieu complete"; } }
  public string JobState(){
    Poll(); var sb=new StringBuilder(); foreach(var j in jobs){ var s=Sess.FirstOrDefault(x=>x.Id==j.Key); string who=s==null?j.Key:s.Label+" ("+string.Join(", ",s.Root.Kids.Take(3).Select(k=>k.Name).ToArray())+")", f=P("kqgan_"+j.Key.Substring(6)+".txt"), t="";
      try{ if(File.Exists(f)) t=Session.Decode(File.ReadAllBytes(f)); }catch(IOException){ }
      if(!t.Contains("HET")){ sb.Append("…  "+who+": đang chờ, "+j.Value+" chi tiết\n"); continue; }
      Del(P("gan_"+j.Key.Substring(6)+".txt")); var l=t.Split('\n').Select(x=>x.TrimEnd('\r').Split('\t')[0]).ToList(); int ok=l.Count(x=>x=="OK"), ro=l.Count(x=>x=="CHIDOC"), er=l.Count(x=>x=="LOI"), de=l.Count(x=>x=="TYTRONG"), no=j.Value-ok-ro-er-de;
      sb.Append((ok==j.Value?"✓  ":"!  ")+who+": đã ghi "+ok+"/"+j.Value+(ro>0?", "+ro+" chi tiết chỉ đọc":"")+(er>0?", "+er+" lỗi":"")+(de>0?", "+de+" có tên vật liệu nhưng chưa ghi được khối lượng riêng":"")+(no>0?", "+no+" không còn trong Creo":"")+"\n"); }
    return sb.ToString();
  }
  void WriteCreo(){
    try{ var ph=PendHere(); int n=ph.Count(Pend.ContainsKey), d=ph.Count(id=>Pend.ContainsKey(id)&&Pend[id]==""), nx=ph.Count(PendX.ContainsKey); if(MessageBox.Show(this,(n>d?"Ghi vật liệu và khối lượng riêng cho "+(n-d)+" loại chi tiết.\n":"")+(d>0?"Xoá vật liệu của "+d+" loại chi tiết (khối lượng riêng giữ nguyên).\n":"")+(nx>0?"Ghi xử lý vật liệu, xử lý bề mặt cho "+nx+" loại chi tiết.\n":"")+"\nThực hiện trên model đang mở trong Creo?\n\nMàu chi tiết giữ nguyên. Creo không tự lưu model. Lần đầu nên thử trên bản sao.","Ghi vào Creo",MessageBoxButtons.YesNo)!=DialogResult.Yes) return;
      string e=WriteJobs(); if(e!=null){ Say(e,Color.Firebrick); return; } using(var f=new WriteForm(GanCmd,JobState)) f.ShowDialog(this); foreach(var x in Directory.GetFiles(Dir,"*gan_*.txt")) Del(x); Fill();
    }catch(Exception e){ lastError=e.Message; Say("Không làm được: "+e.Message,Color.Firebrick); }
  }
  // Ten cac cum tich o cap cao nhat (bo qua cum con cua cum da tich)
  bool Tich(Node k){ return Each(tree.Nodes).Any(t=>t.Checked&&((string)t.Tag==k.Key||((string)t.Tag).StartsWith(k.Key+"/"))); }
  public List<string> Picked(){ return Each(tree.Nodes).Where(t=>t.Checked&&(t.Parent==null||!t.Parent.Checked)).Select(t=>t.Parent==null?"Toàn bộ "+t.Text:t.Text).ToList(); }
  public void Act(){
    try{
      if(Step==0){ Install(); Go(0); BatDau(); }
      else if(Step==2) Lay(false);
      else if(Step==3){ var tp=Sess.SelectMany(s=>s.Root.Kids).Where(k=>Tich(k)).Select(k=>k.Name).Distinct().ToList(); string noi=NoiLuu(tp,"BOM",false); if(noi==null){ Say("Đã huỷ, chưa lưu file.",Grey); return; } Directory.CreateDirectory(noi); var t=DateTime.Now; string f=Path.Combine(noi,Xlsx.FileName(Rows,t)); Xlsx.Write(f,Rows,Picked(),merge.Checked,t,theoCum.Checked); Say("✓  Đã lưu: "+f,Green); Process.Start(f); }
    }catch(Exception e){ lastError=e.Message; Say("Không làm được: "+e.Message,Color.Firebrick); }
  }
  string Script(string res){ using(var r=new StreamReader(Assembly.GetExecutingAssembly().GetManifestResourceStream(res))) { string t=r.ReadToEnd().Replace("@DIR@",Fwd).Replace("@BAN@",V(Updater.Current)); return res=="tab.lsp"||res=="them.lsp"||res=="dien.lsp"||res=="viec.lsp"||res=="bom.lsp"||res=="bom3d.lsp"||res=="khai.lsp"||res=="nhom.lsp"||res=="so.lsp"||res=="ve.lsp"||res=="dl.lsp"||res=="bl.lsp"||res=="luu.lsp"||res=="kt3.lsp"||res=="tv.lsp"||res=="kt2.lsp"||res=="nk.lsp"||res=="td.lsp"||res=="cm.lsp"||res=="vm.lsp"?System.Text.RegularExpressions.Regex.Replace(t,"[^\\x00-\\x7f]",m=>"#"+((int)m.Value[0]).ToString("x")+"#"):t; } }
  void Write(){ Directory.CreateDirectory(Dir); File.WriteAllText(P(Lsp),Script("tool.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspGan),Script("gan.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspKt),Script("khung.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspXu),Script("xuat.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspNoi),Script("noi.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspKd),Script("khoidong.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspCh),Script("chung.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspTab),Script("tab.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspT2),Script("tab2d.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspTh),Script("them.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspDi),Script("dien.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspVi),Script("viec.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspBo),Script("bom.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspB3),Script("bom3d.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspKb),Script("khai.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspNh),Script("nhom.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspSo),Script("so.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspVe),Script("ve.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspDl),Script("dl.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspBl),Script("bl.lsp"),new UTF8Encoding(false)); File.WriteAllText(P(LspLu),Script("luu.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_kt3.lsp"),Script("kt3.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_tv.lsp"),Script("tv.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_kt2.lsp"),Script("kt2.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_nk.lsp"),Script("nk.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_td.lsp"),Script("td.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_cm.lsp"),Script("cm.lsp"),new UTF8Encoding(false)); File.WriteAllText(P("ts_vm.lsp"),Script("vm.lsp"),new UTF8Encoding(false)); foreach(var m in Mi) File.WriteAllText(P(m),Script(m),new UTF8Encoding(false)); Hinh("tkc_thu_vien.png"); Hinh("tkc_nhat_ky.png"); Hinh("tkc_truyen_dong.png"); Hinh("tkc_chay_thu.png"); Hinh("tkc_nhieu_banh.png"); Hinh("tkc_banh_rang.png"); Hinh("tkc_chay_may.png"); Hinh("tkc_vi_du.png"); Hinh("tkc_lay_tb.png"); Hinh("tkc_thay_tb.png"); GhiExe(); }
  // hinh cua nut: chep nguyen tung byte. Khong ghi duoc thi nut dung hinh san cua Creo
  void Hinh(string ten){ try{ using(var i=Assembly.GetExecutingAssembly().GetManifestResourceStream(ten)) using(var o=new MemoryStream()){ i.CopyTo(o); File.WriteAllBytes(P(ten),o.ToArray()); } }catch(Exception e){ lastError=e.Message; } }
  static readonly string[] Mi={"bom_dong.mi","bom_dau.mi","bom_so.mi","ts_so.m","ts_ve.m"}; // mau bang BOM
  // De nut trong Creo biet goi file nao
  // cho dat co dinh cua chuong trinh tren may nay (khi cai tu USB, Downloads thi khac file dang chay)
  public string NhaExe; bool chuaMau; // chuaMau: dang cai, khoan ghi bang mau de du lieu trong bo cai duoc vao truoc
  // Cai tron goi: file lenh, du lieu cong ty, chuong trinh, loi tat. Moi dong: muc TAB ten TAB ghi chu
  public string CaiMay(string exe){ var r=new List<string>(); chuaMau=true; try{ Install(); }finally{ chuaMau=false; } var g=BoCai.Nhan(exe,Dir,new Tv3(Dir,Tv3.MacDinh(BoCai.ExeDaCai(Dir)??Path.Combine(Dir,App.Name+".exe"))).Goc); NhaExe=BoCai.DatExe(exe,Dir); Mats=MatLib.Load(P("vat_lieu.txt")); GhiExe(); File.WriteAllText(P("tu_noi.txt"),"1");
    r.Add("DUOC\tPhần mềm\t"+NhaExe); if(g.Count>0) r.Add("DUOC\tDữ liệu công ty\t"+string.Join(", ",g.ToArray())); else r.Add("LUUY\tDữ liệu công ty\tKhông có trong file cài, đang dùng bảng mẫu");
    bool a=BoCai.LoiTat(NhaExe,Environment.GetFolderPath(Environment.SpecialFolder.DesktopDirectory)); BoCai.LoiTat(NhaExe,Environment.GetFolderPath(Environment.SpecialFolder.Programs)); if(a) r.Add("DUOC\tLối tắt\tĐã đặt trên màn hình và trong menu Start"); return string.Join("\n",r.ToArray()); }
  public int NoiCreo(){ return TuNoi.Bat(Fwd+"/"+LspKd); }
  void TaoBoCai(){ using(var d=new SaveFileDialog{Title="Lưu bộ cài cho máy khác",FileName="Cai TKC Design Tools "+V(Updater.Current)+".exe",Filter="Bộ cài (*.exe)|*.exe",OverwritePrompt=true}){ if(d.ShowDialog(Form.ActiveForm??(IWin32Window)this)!=DialogResult.OK) return; try{ Cursor.Current=Cursors.WaitCursor; var tv=new Tv3(Dir,Tv3.MacDinh(Application.ExecutablePath)); var l=BoCai.Tao(Dir,Application.ExecutablePath,tv.Goc,d.FileName); Cursor.Current=Cursors.Default; MessageBox.Show(Form.ActiveForm??(IWin32Window)this,"Đã tạo bộ cài ("+Math.Max(1,new FileInfo(d.FileName).Length>>20)+" MB), gồm:\n\n•  Phần mềm bản "+V(Updater.Current)+"\n•  "+string.Join("\n•  ",l.ToArray())+"\n\nChép file này sang máy mới, bấm đúp rồi bấm Cài đặt là xong.\nFile có khung tên và dữ liệu công ty, chỉ đưa cho người được phép.",App.Name); }catch(Exception e){ lastError=e.Message; MessageBox.Show("Chưa tạo được bộ cài: "+e.Message,App.Name); } } }
  public void GhiExe(){ if(chuaMau) return; try{ if(!Directory.Exists(Dir)||!File.Exists(P(Lsp))) return; File.WriteAllText(P("tkc_exe.txt"),(NhaExe??Application.ExecutablePath).Replace('\\','/')+"\r\n",new UTF8Encoding(false)); if(!File.Exists(P("vat_lieu.txt"))) MatLib.Save(P("vat_lieu.txt"),Mats); if(!File.Exists(P("xu_ly.txt"))) XL.Save(P("xu_ly.txt")); }catch(Exception e){ lastError=e.Message; } }
  // Yeu cau tu nut tren tab TKC trong Creo: viec <tab> ma phien
  string uu="", dangLam="", sai=null; public bool An; Update moi; public string Loi{ get{ return lastError; } } // An: chay ngam, chi hien dung cua so duoc goi tu Creo
  string[] DocYeuCau(){ string f=P("yeu_cau.txt"), t=HetFile(f); if(t==null||(DateTime.UtcNow-File.GetLastWriteTimeUtc(f)).TotalMinutes>2) return null; var l=t.Split('\n').Select(q=>q.TrimEnd('\r').Split('\t')).ToList(); inTin=InPdf.Doc(t); ycTho=t; var gt=l.FirstOrDefault(q=>q.Length==2&&q[0]=="GIU"); giuTok=gt==null?"":gt[1]; toVe=l.Where(q=>q.Length==5&&q[0]=="S").Select(q=>q.Skip(1).ToArray()).ToList(); var v=l.FirstOrDefault(q=>q.Length==2&&q[0]=="V"); coVe=v==null?-1:v[1]=="1"?1:0; return l[0].Length==2&&l[0][1]!=""?l[0].Concat(l.Where(q=>q.Length==2&&q[0]=="C").Select(q=>q[1])).ToArray():null; }
  public string PhienYeuCau(){ try{ var x=DocYeuCau(); if(x==null) return null; An=x[0]!="MO"; return "phien_"+x[1]; }catch(Exception e){ lastError=e.Message; return null; } }
  // Chay ngam: cua so chinh trong suot, van co tren thanh tac vu de bam vao la hien cua so con
  public void ChayNgam(){ Opacity=0; ShowInTaskbar=false; timer.Interval=400; Shown+=delegate{ NangTuNoi(); string src=Src; ThreadPool.QueueUserWorkItem(delegate{ try{ var u=Updater.Check(src); if(u.Ver>Updater.Current) moi=u; }catch(Exception){ } }); Poll(); if(dangLam==""&&!IsDisposed) BeginInvoke((MethodInvoker)Xong); }; }
  void Xong(){
    if(!An||IsDisposed) return; if(File.Exists(P("yeu_cau.txt"))){ Poll(); if(dangLam!="") return; }
    var u=moi; moi=null; try{ if(u!=null&&!(File.Exists(P("bo_qua.txt"))&&File.ReadAllText(P("bo_qua.txt")).Trim()==V(u.Ver))){ File.WriteAllText(P("bo_qua.txt"),V(u.Ver)); Checked(u,null,false); TopMost=false; } }catch(Exception e){ lastError=e.Message; } if(!IsDisposed&&!dongRoi&&File.Exists(P("yeu_cau.txt"))){ Poll(); if(dangLam!="") return; } if(!IsDisposed) Close(); }
  [System.Runtime.InteropServices.DllImport("user32.dll")] static extern bool SetForegroundWindow(IntPtr h); [System.Runtime.InteropServices.DllImport("user32.dll")] static extern IntPtr GetLastActivePopup(IntPtr h); static void LenTruoc(IntPtr h){ SetForegroundWindow(GetLastActivePopup(h)); }
  bool dongRoi; void HienLen(){ try{ TopMost=true; LenTruoc(Handle); }catch(Exception){ } }
  string giuTok=""; static readonly string[] NhuLenh={"CAY3D","CAY2D","INPDF","KTBOM","XUAT","XUAT2D","KHUNG","DANHSO","MAUIN"}; // dong duoc khi chuyen lenh; cua so sua du lieu (thu vien...) thi khong
  void Hien(Form f){ if(An&&!Application.OpenForms.Cast<Form>().Any(o=>o!=this&&o.Modal)) new GiuLenh(f,Dir,giuTok,Array.IndexOf(NhuLenh,dangLam)>=0); if(An) f.Shown+=delegate{ f.Activate(); }; f.ShowDialog(Application.OpenForms.Cast<Form>().LastOrDefault(o=>o!=this&&o.Modal)??(Form)this); }
  bool YeuCau(){
    string f=P("yeu_cau.txt"); if(!Visible||!File.Exists(f)) return false; var x=DocYeuCau(); if(x==null&&HetFile(f)==null) return false;
    var dang=Application.OpenForms.Cast<Form>().Where(o=>o!=this&&o.Modal).ToList(); if(An&&x!=null&&dang.Count>0&&Array.IndexOf(NhuLenh,dangLam)>=0&&!dang.Any(o=>o is IBan&&((IBan)o).Ban)){ GiuLenh.DongHet(null); return true; } // bam nut khac trong Creo: dong cua so dang mo roi lam nut moi
    if(An&&!CanFocus&&dang.Count==0&&dangLam==""){ HienLen(); return false; } // dang hoi cap nhat: giu yeu cau lai, tra loi xong thi lam
    Del(f); if(x==null||File.Exists(f)) return false;
    var con=Application.OpenForms.Cast<Form>().LastOrDefault(o=>o!=this&&o.Modal); if(!CanFocus||con!=null||dangLam!=""){ if(con!=null&&con.CanFocus&&dangLam!=x[0]) MessageBox.Show(con,con is IBan&&((IBan)con).Ban?"Creo đang làm dở việc của cửa sổ này. Hãy chờ xong rồi bấm lại nút.":"Hãy lưu hoặc đóng cửa sổ này trước, rồi bấm lại nút trong Creo.",App.Name); return true; }
    bool cay=Array.IndexOf(new[]{"MO","KHUNG","XUAT","XUAT2D","EXCEL","CAY3D","CAY2D"},x[0])>=0; Session s=null;
    if(cay){ uu="phien_"+x[1]; s=Sess.FirstOrDefault(q=>q.Id==uu); }
    if(WindowState==FormWindowState.Minimized) WindowState=FormWindowState.Normal;
    if(x[0]=="CAIDAT"||x[0]=="DUAN"){ uu="phien_"+x[1]; s=Sess.FirstOrDefault(q=>q.Id==uu); }
    dangLam=x[0]; BeginInvoke((MethodInvoker)delegate{ sai=null; try{ if(cay&&s==null) Say("Creo đã gửi yêu cầu nhưng phần mềm chưa đọc được dữ liệu. Hãy bấm lại nút trong Creo.",Color.Firebrick); else Lam(x,s); }catch(Exception e){ lastError=e.Message; Say("Không làm được: "+e.Message,Color.Firebrick); }
      dangLam=""; if(An){ if(sai!=null){ TopMost=true; MessageBox.Show(this,sai,App.Name); } if(x[0]!="CAPNHAT"&&!checking) Xong(); } }); return true; }
  static List<string> TopCua(Session s){ return s==null?new List<string>():s.Root.Kids.Where(k=>!k.Part).Concat(s.Root.Kids).Select(k=>k.Name).Take(1).ToList(); }
  public static Action<CaiDatForm> ThuCD; public static Action<BulongForm> ThuBl; public static Action<Tv3Form> ThuTv;
  void CaiDat(string[] x,Session s){
    var tp=TopCua(s); Action<string> goi=v=>{ var y=new[]{v}; Lam2(y,null); };
    var l=new List<CaiDatForm.Muc>{
      new CaiDatForm.Muc{Ten="Thư viện 3D",MoTa="Động cơ, xi lanh... của bạn, chọn bằng hình rồi lắp",Gia=()=>{ var t3=new Tv3(Dir,Tv3.MacDinh(Application.ExecutablePath)); return Directory.Exists(t3.Goc)?Tv3.File3D(t3.Goc,true).Count+" chi tiết, "+Tv3.Con(t3.Goc).Count+" mục":"Chưa có gì, bấm để tạo mục đầu tiên"; },DongLai=giuTok!="",Bam=()=>goi("TVIEN")},
      new CaiDatForm.Muc{Ten="Vật liệu, xử lý",MoTa="Vật liệu, xử lý vật liệu, xử lý bề mặt, người ký",Gia=()=>Mats.Count+" vật liệu, "+XL.Nhiet.Count+" xử lý vật liệu, "+XL.Be.Count+" xử lý bề mặt, "+XL.Ky.Count+" người ký",Bam=()=>goi("THUVIEN")},
      new CaiDatForm.Muc{Ten="Mẫu nhôm định hình",MoTa="Thêm mẫu: bấm một thanh nhôm có sẵn trên 3D",Gia=()=>{ int n=File.Exists(P("nhom.txt"))?File.ReadAllLines(P("nhom.txt")).Count(q=>q.TrimStart('\uFEFF').StartsWith("P\t")):0; return n+" mẫu"+(giuTok==""?". Mở cửa sổ này từ tab TKC bên 3D để thêm":""); },DongLai=giuTok!="",Bam=()=>{ if(giuTok!="") GiuLenh.Lenh(Dir,giuTok,"ts_nhom_them"); }},
      new CaiDatForm.Muc{Ten="Quy tắc phân loại",MoTa="Tên nào là Gia công, tên nào là Mua ngoài",Gia=()=>Kinds.Rules.Count+" quy tắc, "+Kinds.Hand.Count+" chi tiết đã xếp bằng tay",Bam=()=>goi("QUYTAC")},
      new CaiDatForm.Muc{Ten="Bảng ren",MoTa="Đường kính khoan trước khi taro",Gia=()=>{ Xuat.R.Load(P("bang_ren.txt")); return Xuat.R.L.Count+" cỡ ren"; },Bam=()=>goi("BANGREN")},
      new CaiDatForm.Muc{Ten="Hệ số K",MoTa="Dùng khi trải tấm uốn",Gia=()=>{ Xuat.K.Load(P("he_so_k.txt")); int n=Xuat.K.L.Count(q=>q.K>0); return n==0?"Chưa nhập, tấm uốn sẽ chưa trải được":n+" dòng"; },Bam=()=>goi("HESOK")},
      new CaiDatForm.Muc{Ten="Màu in bản vẽ",MoTa="Màu và độ dày nét khi in PDF từ Annotation",Gia=()=>File.Exists(P("mau_in.txt"))?"Đã lưu bảng màu riêng":"Đang dùng màu gợi ý",Bam=()=>goi("MAUIN")},
      new CaiDatForm.Muc{Ten="Thư mục dự án",MoTa="Nơi lưu Excel, STEP, DXF của model này",Gia=()=>{ Du.Load(P("du_an.txt")); var d=tp.Count==0?null:Du.Cua(tp[0]); return d==null?(tp.Count==0?Du.L.Count+" dự án đã khai báo":"Chưa chọn, tool sẽ hỏi khi xuất file"):d[0]+"  →  "+d[1]; },Bam=()=>NoiLuu(tp,null,true)},
      new CaiDatForm.Muc{Ten="Chỗ lưu bản mới",MoTa="Thư mục và tên file của nút Lưu bản mới",Gia=()=>{ string[] a=File.Exists(P("luu_model.txt"))?File.ReadAllLines(P("luu_model.txt")).Select(q=>q.TrimStart('\uFEFF').Split('\t')).FirstOrDefault(q=>q.Length>2&&tp.Count>0&&tp[0].StartsWith(q[0])):null; return a==null?"Chưa có, lần đầu bấm nút sẽ hỏi":a[2]+".bdl  →  "+a[1]; },DongLai=giuTok!="",Bam=()=>{ if(giuTok!="") GiuLenh.Lenh(Dir,giuTok,"ts_luu_cho"); }},
      new CaiDatForm.Muc{Ten="Bộ cài máy khác",MoTa="Tạo một file cài cho máy mới, có sẵn khung tên và vật liệu",Gia=()=>"Máy mới chỉ cần bấm đúp file đó",Bam=()=>TaoBoCai()},
      new CaiDatForm.Muc{Ten="Cập nhật phần mềm",MoTa="Kiểm tra và cài bản mới",Gia=()=>"Đang dùng bản "+V(Updater.Current),DongLai=true,Bam=()=>goi("CAPNHAT")},
      new CaiDatForm.Muc{Ten="Tôi gặp lỗi",MoTa="Sao chép thông tin để gửi hỗ trợ",Gia=()=>"",Bam=()=>Report()}};
    using(var f=new CaiDatForm(tp.Count==0?"":tp[0],l)){ if(ThuCD!=null) f.Shown+=delegate{ ThuCD(f); }; Hien(f); }
    if(x[0]=="CAPNHAT") CheckUpdate(true); }
  InTin inTin=new InTin(); string ycTho=""; public static Action<DanhSoForm> ThuSo; public static Action<InPdfForm> ThuIn;
  public static Action<CayForm> ThuCay;
  void CayMo(bool ba,Session s){ if(!ba&&s!=null) LoaiTheoVe(s); GhiMuaNgoai(); using(var f=new CayForm(Dir,ycTho,ba)){ f.TinhGC=l=>{ var on=new HashSet<string>(); Keys2(s.Root,on); foreach(var b in Bom.Build(new[]{s},on,false,Pend)) if(b.Ids.Overlaps(l)&&!Loai.Lam(Kinds.Of(b))) Kinds.Hand[Loai.Key(b)]="GC"; SaveKinds(); }; if(ThuCay!=null) f.Shown+=delegate{ ThuCay(f); }; Hien(f); } }
  void InPdfMo(){ string e, th=inTin.May==""?null:DuCua(new[]{inTin.May},"PDF",out e); using(var f=new InPdfForm(Dir,inTin,th,ycTho)){ f.SuaMau=()=>{ using(var q=new MauInForm(Dir)) Hien(q); }; if(ThuIn!=null) f.Shown+=delegate{ ThuIn(f); }; Hien(f); } }
  void Lam(string[] x,Session s){ chiPhien=s!=null&&x[0]!="MO"; try{ Lam2(x,s); } finally{ chiPhien=false; } }
  void Lam2(string[] x,Session s){
    if((x[0]=="XUAT2D"||x[0]=="INPDF"||x[0]=="DANHSO"||x[0]=="CAY2D"||x[0]=="KTBOM")&&coVe==0){ Say("Chưa mở bản vẽ nào trong Annotation.",Color.Firebrick); return; }
    if(s!=null){ if(Step!=3) Go(3); if(x[0]!="EXCEL"&&x[0]!="DUAN"&&x[0]!="CAIDAT"){ var nut=tree.Nodes.Cast<TreeNode>().FirstOrDefault(t=>(string)t.Tag==s.Root.Key); if(nut!=null&&!nut.Checked&&!Each(nut.Nodes).Any(t=>t.Checked)){ busy=true; nut.Checked=true; Cascade(nut,true); busy=false; Fill(); } } }
    if(s!=null&&coVe==1&&(x[0]=="KHUNG"||x[0]=="XUAT2D")) LoaiTheoVe(s);
    switch(x[0]){
      case "CAIDAT": CaiDat(x,s); break;
      case "KHUNG": OpenKhung(); break; case "XUAT": OpenXuat(false); break; case "XUAT2D": OpenXuat(true); break; case "THUVIEN": EditLib(); break; case "XULY": EditLib(1); break; case "MAUIN": using(var q=new MauInForm(Dir)) Hien(q); break; case "INPDF": InPdfMo(); break; case "KTBOM": using(var q=new KiemBomForm(ycTho)) Hien(q); break; case "CAY3D": case "CAY2D": CayMo(x[0]=="CAY3D",s); break; case "DANHSO": using(var q=new DanhSoForm(Dir,ycTho)){ if(ThuSo!=null) q.Shown+=delegate{ ThuSo(q); }; Hien(q); } break; case "QUYTAC": EditRules(); break; case "EXCEL": string f=ExcelCreo(s,x.Skip(2).ToList()); if(f!=null) try{ Process.Start(f); }catch(Exception e){ Say("Đã lưu danh sách nhưng không mở được Excel.\n"+f+"\n\n"+e.Message,Color.Firebrick); } break;
      case "DUAN": NoiLuu(TopCua(s),null,true); break;
      case "BULONG": using(var bf=new BulongForm(P("bl_nho.txt"))){ if(ThuBl!=null) bf.Shown+=delegate{ ThuBl(bf); }; Hien(bf); if(bf.Lam=="DUNG") File.WriteAllText(P("bl_nho.txt"),bf.Chu(),new UTF8Encoding(false)); if(bf.Lam!=""&&giuTok!="") GiuLenh.Lenh(Dir,giuTok,bf.Lam=="KHO"?"(ts-tools::ts-bl-kho)":"ts_lap_bl"); } break;
      case "TVIEN": case "TVTHAY": case "TVCAT": case "TVHINH": { var t3=new Tv3(Dir,Tv3.MacDinh(Application.ExecutablePath)); string mo=null; try{ mo=t3.Gom(); }catch(Exception e){ lastError=t3.Loi=e.Message; } string cu=""; if(x[0]=="TVTHAY") try{ cu=File.ReadAllText(P("tt_cu.txt"),Encoding.UTF8).Trim(); }catch(Exception){ } using(var tf=new Tv3Form(t3,giuTok!="",mo,cu)){ if(ThuTv!=null) tf.Shown+=delegate{ ThuTv(tf); }; Hien(tf); if(tf.Lam!=""&&giuTok!="") GiuLenh.Lenh(Dir,giuTok,tf.Lam=="LAP"?(cu!=""?"ts_tt_nap complete":"ts_tv_nap complete"):tf.Lam=="CAT"?"ts_tv_cat":"ts_tv_hinh complete"); } } break;
      case "HESOK": Xuat.K.Load(P("he_so_k.txt")); using(var k=new HeSoKForm(Xuat.K,new string[0])){ Hien(k); if(k.Result!=null&&k.DialogResult==DialogResult.OK){ Xuat.K.L=k.Result; Xuat.K.Save(P("he_so_k.txt")); } } break;
      case "BANGREN": Xuat.R.Load(P("bang_ren.txt")); using(var b=new BangRenForm(Xuat.R)){ Hien(b); if(b.Result!=null&&b.DialogResult==DialogResult.OK){ Xuat.R.L=b.Result; Xuat.R.Save(P("bang_ren.txt")); } } break;
      case "CAPNHAT": if(An) TopMost=true; CheckUpdate(true); break; case "BAOLOI": if(An) TopMost=true; Report(); break; } }
  // Thu muc luu cho cac model: theo du an da gan; chua gan (hoac khong thay thu muc) thi hoi. null = nguoi dung huy
  public DuAn Du=new DuAn(); public static bool KhongHoi; public static Action<DuAnForm> Thu;
  string DuCua(IEnumerable<string> tops,string con,out string loi){ loi=null; Du.Load(P("du_an.txt")); var l=tops.Select(t=>Du.Cua(t)).ToList(); if(l.Count==0||l.Any(x=>x==null)||l.Select(x=>x[0]).Distinct().Count()!=1) return null; if(!Directory.Exists(l[0][1])){ loi="Không thấy thư mục "+l[0][1]+". Kiểm tra ổ mạng hoặc chọn lại."; return null; } return Path.Combine(l[0][1],con??""); }
  public string NoiLuu(List<string> tops,string con,bool hoi){
    if(KhongHoi) return Dir; string loi, d=DuCua(tops,con,out loi); if(d!=null&&!hoi) return d;
    using(var f=new DuAnForm(Du,tops,con,loi)){ if(Thu!=null) f.Shown+=delegate{ Thu(f); }; Hien(f); if(f.DialogResult!=DialogResult.OK) return null; Du.Save(P("du_an.txt")); return f.KetQua; } }
  // cum rong: ca model. Nguoc lai: cac cum da chon tren 3D, moi lan chon tinh mot lan
  public string ExcelCreo(Session s,List<string> cum){
    Gom.Mark(Sess,Rule,auto.Checked); var on=new HashSet<string>(); var ten=new List<string>(); if(cum.Count==0){ Keys2(s.Root,on); ten.Add("Toàn bộ "+string.Join(", ",s.Root.Kids.Select(k=>k.Name).ToArray())); }
    else { var can=cum.GroupBy(q=>q).ToDictionary(g=>g.Key,g=>g.Count()); foreach(var n in Asms(s.Root)){ int c; string ma=can.ContainsKey(n.Sys)?n.Sys:n.Sys2; if(on.Contains(n.Key)||!can.TryGetValue(ma,out c)||c==0) continue; can[ma]=c-1; Keys2(n,on); ten.Add(n.Name); } }
    bool tc=TheoCum; var l=Bom.Build(new[]{s},on,false,Pend,PendX,tc); foreach(var a in l) a.Cls=Kinds.Of(a); if(l.Count==0){ Say("Cụm này không có chi tiết nào.",Color.Firebrick); return null; }
    string noi=NoiLuu(TopCua(s),"BOM",false); if(noi==null){ Say("Đã huỷ, chưa lưu file.",Grey); return null; } Directory.CreateDirectory(noi); var t=DateTime.Now; string p=Path.Combine(noi,Xlsx.FileName(l,t)); Xlsx.Write(p,l,ten,false,t,tc); Say("✓  Đã lưu: "+p,Green); return p; }
  // Phan loai chon tren 3D trong Creo
  bool NhapLoai(){
    string f=P("phan_loai_creo.txt"), g=f+".doc"; if(!File.Exists(f)&&!File.Exists(g)) return false; try{ if(!File.Exists(g)) File.Move(f,g); }catch(IOException){ return false; }
    foreach(var l in Session.Decode(File.ReadAllBytes(g)).Split('\n')){ var a=l.TrimEnd('\r').Split('\t'); if(a.Length!=3||a[2]=="") continue; string k=Bom.IsDefault(a[2])?"#"+a[1]:Gom.Base(a[2]); if(a[0]=="TU") Kinds.Hand.Remove(k); else if(Loai.Lam(a[0])||Loai.Mua(a[0])) Kinds.Hand[k]=a[0]; } SaveKinds(); Del(g); return true; }
  public void Install(){ try{ Write(); } catch(UnauthorizedAccessException){ Dir=@"C:\Users\Public\TS_Tools"; Write(); } }
  public void Wipe(string giu=null){ if(Directory.Exists(Dir)) foreach(var f in Directory.GetFiles(Dir,"phien_*.txt").Where(x=>Path.GetFileNameWithoutExtension(x)!=giu).Concat(Directory.GetFiles(Dir,"*gan_*.txt")).Concat(An?new string[0]:Directory.GetFiles(Dir,"khung_*.txt")).Concat(An?new string[0]:Directory.GetFiles(Dir,"banve_*.txt")).Concat(Directory.GetFiles(Dir,"*xuat_*.txt").Where(x=>Path.GetFileName(x)!="xuat_vao.txt"))) Del(f); if(Directory.Exists(Dir)) foreach(var d in Directory.GetDirectories(Dir,"xuat_*")) DelTmp(d); made=0; }
  void Del(string f){ try{ File.Delete(f); }catch(Exception e){ lastError=e.Message; } }
  void Report(){
    string s=App.Full+" | Bước "+(Step+1)+" ("+Names[Step]+")\r\nWindows: "+Environment.OSVersion+"\r\nSố Creo đang chạy: "+CreoCount()+"\r\nĐã cài: "+Installed()+"\r\nKết nối Creo: "+(Noi.LoiCuoi==""?"không có lỗi":Noi.LoiCuoi)+"\r\nSố phiên đã nhận: "+Sess.Count+"\r\nTab TKC trong Creo: "+(File.Exists(P("tab_creo.txt"))?File.ReadAllText(P("tab_creo.txt")).Trim():"chưa tạo")+" | 2D: "+(File.Exists(P("tab_creo_2d.txt"))?File.ReadAllText(P("tab_creo_2d.txt")).Trim():"chưa tạo")+"\r\nThư mục: "+Dir+"\r\nLỗi: "+(lastError==""?"(không ghi nhận)":lastError);
    try{ Clipboard.SetText(s); }catch(Exception){ }
    MessageBox.Show(Application.OpenForms.Cast<Form>().LastOrDefault(o=>o!=this&&o.Modal)??(Form)this,s+"\r\n\r\nThông tin trên đã được sao chép. Hãy dán vào khung chat cho Claude, kèm ảnh chụp thông báo lỗi trong Creo.","Báo lỗi");
  }
  // Doc moi Creo dang mo. den = nhan duoc du lieu thi sang thang buoc Chon cum.
  bool den; public void Lay(bool sang){
    try{ if(Step==2) Clipboard.SetText(cmd.Text); }catch(Exception){ } int cu=Step; if(cu==2){ act.Enabled=false; act.Text="Đang gửi…"; } else { back.Enabled=false; back.Text="Đang lấy…"; }
    Noi.Gui(this,"(load \""+Fwd+"/"+Lsp+"\")",n=>{ if(Step==3){ back.Enabled=true; back.Text="Lấy lại"; Poll(); if(n==0) Say(KhongNoi(),Color.Firebrick); return; } if(Step!=2) return; act.Enabled=true; act.Text="Lấy từ Creo"; den=sang&&n>0; noiMsg=n>0?"Creo đã nhận lệnh nhưng chưa trả dữ liệu. Nếu chờ quá 1 phút, bấm “Tôi gặp lỗi”.":KhongNoi(); Poll(); }); }
  string KhongNoi(){ bool b=false; try{ b=TuNoi.Dang(Fwd+"/"+LspKd); }catch(Exception e){ lastError=e.Message; } return CreoCount()==0?"Chưa thấy Creo nào đang mở.":b?"Creo này mở từ trước khi bật tự kết nối. Hãy lưu model, đóng Creo rồi mở lại, sau đó bấm Lấy từ Creo.":"Chưa kết nối được với Creo. Hãy tích “Tự kết nối khi mở Creo” ở bước Cài đặt, rồi mở lại Creo."; }
  public void DatTuNoi(bool b){ try{ if(b){ int n=TuNoi.Bat(Fwd+"/"+LspKd); if(n==0) Say("Không thấy thư mục cài đặt cá nhân của Creo. Hãy mở Creo một lần rồi thử lại.",Color.Firebrick); else Say("✓  Đã bật. Creo sẽ tự kết nối từ lần mở sau.",Green); } else { TuNoi.Tat(); Say("Đã tắt tự kết nối.",Grey); } File.WriteAllText(P("tu_noi.txt"),b?"1":"0"); }catch(Exception e){ lastError=e.Message; Say("Không đổi được thiết lập: "+e.Message,Color.Firebrick); } VeTuNoi(); }
  bool ve; void VeTuNoi(){ ve=true; try{ tuNoi.Checked=TuNoi.Dang(Fwd+"/"+LspKd); }catch(Exception e){ lastError=e.Message; } ve=false; }
  // Sau khi cap nhat: dua ban moi vao Creo dang mo, khong phai tat Creo. Tra ve cau bao
  public string NapVaoCreo(){
    if(CreoCount()==0) return "Mở Creo là dùng được bản mới."; string f=P("ban_creo.txt"); try{ File.Delete(f); }catch(Exception e){ lastError=e.Message; } int n=Noi.GuiNgay("(load \""+Fwd+"/"+LspTab+"\")",9000);
    for(int i=0;n>0&&i<20&&!File.Exists(f);i++) Thread.Sleep(200); return n>0&&File.Exists(f)?"Creo đang mở đã nhận bản mới, không cần tắt.":"Không cần tắt Creo. Trong Creo, bấm nút Cài đặt trên tab TKC một lần để nhận bản mới."; }
  public void NangTuNoi(){ try{ if(Installed()&&File.Exists(P("tu_noi.txt"))&&File.ReadAllText(P("tu_noi.txt")).Trim()=="1"&&!TuNoi.Dang(Fwd+"/"+LspKd)) TuNoi.Bat(Fwd+"/"+LspKd); }catch(Exception e){ lastError=e.Message; } }
  // Mo phan mem: neu da cai thi hoi mot lan ve tu ket noi, roi lay du lieu luon
  public void BatDau(){
    if(!Installed()) return;
    try{ if(!File.Exists(P("tu_noi.txt"))&&TuNoi.ThuMuc().Count>0&&!TuNoi.Dang(Fwd+"/"+LspKd)) DatTuNoi(MessageBox.Show(this,"Cho Creo tự kết nối với phần mềm mỗi khi mở?\n\nKhi đó bạn chỉ dùng chuột, không phải dán lệnh. Phần mềm thêm một dòng nạp vào file sd_customize cá nhân của Creo. Model và các thiết lập khác không đổi. Tắt lại được ở bước Cài đặt.","Tự kết nối",MessageBoxButtons.YesNo,MessageBoxIcon.Question)==DialogResult.Yes);
      }catch(Exception e){ lastError=e.Message; } NangTuNoi();
    if(CreoCount()==0) Go(1); else { Go(2); Lay(true); } }
  public void Clean(bool ask){
    if(ask&&MessageBox.Show(this,"Xoá các file công cụ trong "+Dir+"?\nFile BOM đã xuất, thư viện vật liệu, phân loại và khung tên được giữ lại.","Gỡ công cụ",MessageBoxButtons.YesNo)!=DialogResult.Yes) return;
    try{ TuNoi.Tat(); }catch(Exception e){ lastError=e.Message; } BoCai.BoLoiTat(); Wipe(); foreach(var f in new[]{"tkc_thu_vien.png","tkc_nhat_ky.png","tkc_truyen_dong.png","tkc_chay_thu.png","tkc_nhieu_banh.png","tkc_banh_rang.png","tkc_chay_may.png","tkc_vi_du.png","tkc_lay_tb.png","tkc_thay_tb.png","tt_cu.txt","ts_vm.lsp","ts_vm_goi.lsp","vm_phien.txt","vm_viec.txt","vm_kq.txt","vm_xong.txt","ts_cm.lsp","ts_cm_goi.lsp","cm_cc.txt","cm_tt.txt","cm_phien.txt","cm_dem.txt","cm_chay.txt","cm_kq.txt","cm_dung.txt","cm_sua.txt","cm_chon.txt","cm_cua_so.txt","vd_hinh.txt","vd_kq.txt","vd_cam.txt","vd_nho.txt","ts_td.lsp","td_nho.txt","bom_dong.mi","bom_dau.mi","bom_so.mi",Lsp,LspGan,LspKt,LspXu,LspTd,LspNoi,LspKd,LspCh,LspTab,LspT2,LspTh,LspDi,LspVi,LspBo,LspB3,LspKb,LspNh,LspSo,LspVe,LspDl,LspBl,LspLu,"ts_kt3.lsp","ts_tv.lsp","ts_kt2.lsp","ts_nk.lsp","ts_nk_goi.lsp","nk_phien.txt","nk_sang.txt","ts_so.m","ts_ve.m","so_hinh.txt","ve_hinh.txt","tien_trinh.txt","lenh_viec.txt","giu.txt","giu_viec.txt","ts_giu_goi.lsp","cay_viec.txt","cay_kq.txt","ts_cay_goi.lsp","hinh_viec.txt","hinh_kq.txt","ts_hinh_goi.lsp","so_viec.txt","so_kq.txt","ts_so_goi.lsp","in_viec.txt","in_kq.txt","ts_in_goi.lsp","ts_mau_in.lsp","tab_creo_2d.txt","phan_loai_creo.txt","mua_ngoai.txt","ban_creo.txt","bo_qua.txt","tkc_exe.txt","yeu_cau.txt","tab_creo.txt","tu_noi.txt","xuat_vao.txt","gom.txt","ts_kiem_tra_cum.lsp","da_nap.txt","ket_qua.txt","nguon_cap_nhat.txt"}) if(File.Exists(P(f))) Del(P(f));
    try{ if(Directory.Exists(Dir)&&Directory.GetFileSystemEntries(Dir).Length==0) Directory.Delete(Dir); }catch(IOException){ }
    Go(0); Say("Đã gỡ công cụ.",Green);
  }
}
public static class Program {
  // Ban cu ten TS_Tools.exe: tao file ten moi canh do, mo file moi roi thoat. Loi thi cu chay tiep nhu thuong.
  public static string Migrate(string exe){
    if(!Path.GetFileName(exe).Equals(App.OldExe,StringComparison.OrdinalIgnoreCase)) return null;
    try{
      string neu=Path.Combine(Path.GetDirectoryName(exe),App.Name+".exe");
      if(!File.Exists(neu)||AssemblyName.GetAssemblyName(neu).Version<Updater.Current) File.Copy(exe,neu,true);
      return neu;
    }catch(Exception){ return null; }
  }
  // Don file cu sau khi da chay bang ten moi (file cu co the con dang dong nen thu lai vai lan)
  public static void CleanOld(string exe,int tries){
    var old=new List<string>{exe+".old"};
    if(Path.GetFileName(exe).Equals(App.Name+".exe",StringComparison.OrdinalIgnoreCase)){ string o=Path.Combine(Path.GetDirectoryName(exe),App.OldExe); old.Add(o); old.Add(o+".old"); }
    for(int i=0;i<tries;i++){
      old.RemoveAll(f=>{ try{ if(File.Exists(f)&&AssemblyName.GetAssemblyName(f).Name=="TS_Tools") File.Delete(f); return true; }catch(BadImageFormatException){ return true; }catch(Exception){ return false; } });
      if(old.Count==0) return; Thread.Sleep(500);
    }
  }
  [System.Runtime.InteropServices.DllImport("user32.dll")] static extern bool SetForegroundWindow(IntPtr h);
  [System.Runtime.InteropServices.DllImport("user32.dll")] static extern bool ShowWindow(IntPtr h,int c);
  [System.Runtime.InteropServices.DllImport("user32.dll")] static extern bool IsIconic(IntPtr h);
  [System.Runtime.InteropServices.DllImport("user32.dll")] static extern IntPtr GetLastActivePopup(IntPtr h);
  // Bam nut trong Creo khi phan mem dang mo san: dua cua so do ra truoc, ban vua goi thi thoat
  static bool HienBanCu(){ try{ var me=Process.GetCurrentProcess(); foreach(var p in Process.GetProcessesByName(me.ProcessName)) if(p.Id!=me.Id&&p.MainWindowHandle!=IntPtr.Zero&&p.MainWindowTitle.StartsWith(App.Name)){ var h=p.MainWindowHandle; if(IsIconic(h)) ShowWindow(h,9); SetForegroundWindow(GetLastActivePopup(h)); return true; } }catch(Exception){ } return false; }
  [STAThread] public static void Main(string[] a){
    if(a.Length>0&&a[0]=="tien_trinh"){ Application.EnableVisualStyles(); TienTrinh.Chay(BoCai.Nha()); return; }
    if(a.Length>0&&a[0]=="nhat_ky"){ try{ var me=Process.GetCurrentProcess(); foreach(var p in Process.GetProcessesByName(me.ProcessName)) if(p.Id!=me.Id&&p.MainWindowHandle!=IntPtr.Zero&&p.MainWindowTitle==NhatKyForm.TieuDe){ if(IsIconic(p.MainWindowHandle)) ShowWindow(p.MainWindowHandle,9); SetForegroundWindow(p.MainWindowHandle); return; } }catch(Exception){ } Application.EnableVisualStyles(); new Wizard(BoCai.Nha()).Dispose(); Application.Run(new NhatKyForm(BoCai.Nha())); return; }
    if(a.Length>0&&a[0]=="chay_may"){ try{ var me=Process.GetCurrentProcess(); foreach(var p in Process.GetProcessesByName(me.ProcessName)) if(p.Id!=me.Id&&p.MainWindowHandle!=IntPtr.Zero&&p.MainWindowTitle==ChayMayForm.TieuDe){ if(IsIconic(p.MainWindowHandle)) ShowWindow(p.MainWindowHandle,9); SetForegroundWindow(p.MainWindowHandle); return; } }catch(Exception){ } Application.EnableVisualStyles(); new Wizard(BoCai.Nha()).Dispose(); Application.Run(new ChayMayForm(BoCai.Nha())); return; }
    if(a.Length>0&&a[0]=="vi_du"){ try{ var me=Process.GetCurrentProcess(); foreach(var p in Process.GetProcessesByName(me.ProcessName)) if(p.Id!=me.Id&&p.MainWindowHandle!=IntPtr.Zero&&p.MainWindowTitle==ViDuForm.TieuDe){ if(IsIconic(p.MainWindowHandle)) ShowWindow(p.MainWindowHandle,9); SetForegroundWindow(p.MainWindowHandle); return; } }catch(Exception){ } Application.EnableVisualStyles(); new Wizard(BoCai.Nha()).Dispose(); Application.Run(new ViDuForm(BoCai.Nha())); return; }
    if(a.Length>0&&a[0]=="xep_bom"){ XepBom.Chay(BoCai.Nha()); return; }
    string exe=Application.ExecutablePath, neu=Migrate(exe);
    if(neu!=null) try{ Process.Start(neu); return; }catch(Exception){ }
    ThreadPool.QueueUserWorkItem(delegate{ CleanOld(exe,20); });
    Application.EnableVisualStyles();
    string d=BoCai.Nha();
    // File cai, hoac may chua cai: hien cua so cai mot nut. May da cai ma chay ban chep o cho khac: mo ban da cai, khong doi cho cua no
    string da=BoCai.ExeDaCai(d); bool khac=da!=null&&!string.Equals(Path.GetFullPath(da),Path.GetFullPath(exe),StringComparison.OrdinalIgnoreCase);
    if(a.Length==0&&(BoCai.DoDai(exe)>0||!File.Exists(Path.Combine(d,"ts_doc_cum.lsp"))||da==null)){ var c=new Wizard(d); Application.Run(new CaiMayForm(c,exe,()=>c.CaiMay(exe))); return; }
    if(a.Length==0&&khac&&!File.Exists(Path.Combine(d,"yeu_cau.txt"))){ try{ var dat=BoCai.DatExe(exe,d); var nx=new Wizard(d); nx.NhaExe=dat; nx.Refresh2(); nx.GhiExe(); Process.Start(dat); return; }catch(Exception){ } }
    var w=new Wizard(d); string yc=w.PhienYeuCau(); if(yc!=null&&HienBanCu()) return; System.Threading.Mutex mu=null; if(yc!=null&&w.An){ mu=new System.Threading.Mutex(false,"TKC_DesignTools_Creo"); bool co=false; for(int i=0;i<40&&!co;i++){ try{ co=mu.WaitOne(100); }catch(AbandonedMutexException){ co=true; } if(!co&&!File.Exists(Path.Combine(d,"yeu_cau.txt"))) return; } if(!co) return; } /* ban dang chay se tu nhan yeu cau */ w.Wipe(yc); w.Refresh2(); w.GhiExe(); if(a.Length>0&&a[0]=="sau_cap_nhat"){ w.NangTuNoi(); MessageBox.Show("Đã cập nhật lên bản "+Wizard.V(Updater.Current)+".\n\n"+w.NapVaoCreo(),App.Name); return; } if(yc!=null&&w.An) w.ChayNgam();
    w.Shown+=delegate{ if(w.An) return; if(yc!=null) w.Poll(); else w.BatDau(); w.CheckUpdate(false); }; Application.Run(w); if(mu!=null) GC.KeepAlive(mu);
  }
}
