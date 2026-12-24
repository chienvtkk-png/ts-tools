using System; using System.Collections.Generic; using System.Diagnostics; using System.Drawing; using System.Linq;
using System.IO; using System.Net; using System.Security.Cryptography; using System.Threading; using System.Reflection; using System.Text; using System.Windows.Forms;
[assembly: AssemblyTitle(App.Name)]
[assembly: AssemblyProduct(App.Name)]
[assembly: AssemblyVersion("0.4.2.0")]
[assembly: AssemblyFileVersion("0.4.2.0")]

public static class App {
  public const string Name="TKC Design Tools", OldExe="TS_Tools.exe";
  public static string Full{ get{ return Name+" v"+Wizard.V(Updater.Current); } }
}

public class Node { public string Name="", Sys="", Key=""; public bool Part; public List<Node> Kids=new List<Node>(); }
public class Session {
  public string Id, Label; public DateTime Time; public Node Root=new Node();
  public int Count(bool part){ return Cnt(Root,part); }
  static int Cnt(Node n,bool p){ return n.Kids.Sum(k=>(k.Part==p?1:0)+Cnt(k,p)); }
  // Creo tra ve theo thu tu noi bo; xep theo ten nhu cay cau truc cua Creo
  static void Sort(Node n){ n.Kids=n.Kids.OrderBy(k=>k.Name,StringComparer.Ordinal).ToList(); foreach(var k in n.Kids) Sort(k); }
  // null neu Creo chua ghi xong file
  public static Session Parse(string id,string text){
    var s=new Session{Id=id}; s.Root.Key=id; var stack=new List<Node>{s.Root};
    foreach(var raw in text.Normalize(NormalizationForm.FormC).Split('\n')){
      var f=raw.TrimEnd('\r').Split('\t'); int d;
      if(f[0]=="HET"){ Sort(s.Root); return s; }
      if(f.Length<3||!int.TryParse(f[1],out d)||d<0||d>=stack.Count) continue;
      stack.RemoveRange(d+1,stack.Count-d-1); var up=stack[d];
      var n=new Node{Name=f[2],Part=f[0]=="P",Sys=f.Length>3?f[3]:"",Key=up.Key+"/"+f[2]};
      up.Kids.Add(n); if(!n.Part) stack.Add(n);
    }
    return null;
  }
  public static string Decode(byte[] b){
    try{ return new UTF8Encoding(false,true).GetString(b).TrimStart('\uFEFF'); }
    catch(DecoderFallbackException){ return Encoding.Default.GetString(b); }
  }
}
public class Row { public string Machine, Name; public int Qty; public bool Bad; }
public static class Bom {
  public static bool IsDefault(string n){ return System.Text.RegularExpressions.Regex.IsMatch(n,@"^[pP][0-9]+(\.[0-9]+)*$"); }
  // on: khoa cua cac muc duoc tich trong cay. Moi chi tiet duoc tinh khi chinh no duoc tich.
  public static List<Row> Build(IEnumerable<Session> ss,HashSet<string> on,bool merge){
    var rows=new List<Row>(); var map=new Dictionary<string,Row>();
    foreach(var s in ss) Walk(s,s.Root,null,on,merge,rows,map);
    return rows;
  }
  static void Walk(Session s,Node n,string top,HashSet<string> on,bool merge,List<Row> rows,Dictionary<string,Row> map){
    foreach(var k in n.Kids){
      if(!k.Part){ Walk(s,k,top??k.Name,on,merge,rows,map); continue; }
      if(!on.Contains(k.Key)) continue;
      string m=s.Label+" · "+(top??"(chi tiết rời)"); bool bad=IsDefault(k.Name);
      // ten mac dinh khong gop giua cac may: p1 o may nay khac p1 o may kia
      string key=merge&&!bad?"N\t"+k.Name:"S\t"+m+"\t"+(k.Sys==""?k.Key:k.Sys);
      Row r; if(!map.TryGetValue(key,out r)){ r=new Row{Machine=m,Name=k.Name,Bad=bad}; map[key]=r; rows.Add(r); }
      else if(merge&&!r.Machine.Split(new[]{"; "},StringSplitOptions.None).Contains(m)) r.Machine+="; "+m;
      r.Qty++;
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

public class Wizard : Form {
  public string Dir; public int Step=0; public List<Session> Sess=new List<Session>(); public List<Row> Rows=new List<Row>();
  static readonly string[] Names={"Cài đặt","Mở Creo","Lấy dữ liệu","Chọn cụm"}; const string Lsp="ts_doc_cum.lsp";
  Label[] nav=new Label[4]; Label title=new Label(), body=new Label(), status=new Label();
  TextBox cmd=new TextBox(); Button act=new Button(), next=new Button(), back=new Button(), err=new Button(), clean=new Button(), all=new Button(), none=new Button(), wipe=new Button();
  public CheckBox merge=new CheckBox(); public TreeView tree=new Tree(); DataGridView grid=new DataGridView(), list=new DataGridView(); System.Windows.Forms.Timer timer=new System.Windows.Forms.Timer();
  static readonly Color Blue=Color.FromArgb(0,95,170), Green=Color.FromArgb(20,120,60), Grey=Color.FromArgb(95,100,110);
  Dictionary<string,bool> memo=new Dictionary<string,bool>(); Dictionary<string,string> stamp=new Dictionary<string,string>(); string lastError="", readErr=""; bool busy; int made=0; Button upd=new Button(); Label ver=new Label(); public string Src; bool checking;

  // Toan bo kich thuoc va co chu tinh theo pixel o 100%, roi nhan ty le man hinh (125%, 150%...)
  public static float K=0;
  static void InitScale(){
    if(K==0) using(var g=Graphics.FromHwnd(IntPtr.Zero)) K=g.DpiX/96f;
    var a=Screen.PrimaryScreen.WorkingArea; K=Math.Max(0.75f,Math.Min(K,Math.Min(a.Width/1080f,a.Height/690f)));
  }
  static int Z(int v){ return (int)Math.Round(v*K); }
  static Rectangle R(int x,int y,int w,int h){ return new Rectangle(Z(x),Z(y),Z(w),Z(h)); }
  static Font Fnt(string n,float pt,FontStyle st=FontStyle.Regular){ return new Font(n,pt*96f/72f*K,st,GraphicsUnit.Pixel); }
  // Bieu tuong ve san: 0 = cum, 1 = chi tiet, 2 = cua so Creo
  static ImageList Icons(){
    var l=new ImageList{ColorDepth=ColorDepth.Depth32Bit,ImageSize=new Size(Z(16),Z(16))};
    for(int i=0;i<3;i++){ var b=new Bitmap(Z(16),Z(16)); using(var g=Graphics.FromImage(b)){ g.ScaleTransform(K,K);
      if(i==0){ Box(g,1,2,8,Color.FromArgb(70,130,200)); Box(g,7,7,8,Color.FromArgb(0,95,170)); } else if(i==1) Box(g,3,4,10,Color.FromArgb(40,150,140));
      else { g.FillRectangle(Brushes.SlateGray,1,2,14,10); g.FillRectangle(Brushes.White,2,4,12,7); g.FillRectangle(Brushes.SlateGray,5,13,6,2); } } l.Images.Add(b); }
    return l;
  }
  static void Box(Graphics g,int x,int y,int n,Color c){ using(var b=new SolidBrush(c)) g.FillRectangle(b,x,y,n,n); using(var p=new Pen(Color.White)) g.DrawRectangle(p,x,y,n-1,n-1); }

  static void Setup(DataGridView g,string[] h,int[] w){
    g.ReadOnly=true; g.AllowUserToAddRows=false; g.AllowUserToResizeRows=false; g.RowHeadersVisible=false; g.BackgroundColor=Color.White; g.SelectionMode=DataGridViewSelectionMode.FullRowSelect;
    for(int i=0;i<h.Length;i++){ g.Columns.Add("c"+i,h[i]); g.Columns[i].Width=Z(w[i]); }
    g.ColumnHeadersHeightSizeMode=DataGridViewColumnHeadersHeightSizeMode.DisableResizing; g.ColumnHeadersHeight=Z(28); g.RowTemplate.Height=Z(24);
  }
  public Wizard(string dir){
    Dir=dir; Text=App.Full; InitScale(); ClientSize=new Size(Z(1060),Z(640));
    FormBorderStyle=FormBorderStyle.FixedSingle; MaximizeBox=false; StartPosition=FormStartPosition.CenterScreen;
    Font=Fnt("Segoe UI",10f); BackColor=Color.White; AutoScaleMode=AutoScaleMode.None;
    var side=new Panel{Bounds=R(0,0,170,640),BackColor=Color.FromArgb(240,243,247)}; Controls.Add(side);
    for(int i=0;i<4;i++){ nav[i]=new Label{Bounds=R(16,28+i*44,150,30),TextAlign=ContentAlignment.MiddleLeft}; side.Controls.Add(nav[i]); }
    ver.Bounds=R(16,526,150,54); ver.ForeColor=Grey; ver.Font=Fnt("Segoe UI",9f); ver.Text="Phiên bản "+V(Updater.Current); side.Controls.Add(ver);
    upd.Bounds=R(12,588,146,36); upd.Text="Kiểm tra cập nhật"; upd.Font=Fnt("Segoe UI",9f); upd.BackColor=Color.White; upd.Click+=delegate{ CheckUpdate(true); }; side.Controls.Add(upd);
    try{ Src=File.ReadAllText(P("nguon_cap_nhat.txt")).Trim(); }catch(Exception){ } if(string.IsNullOrEmpty(Src)) Src=Updater.Default;
    title.Bounds=R(196,20,830,36); title.Font=Fnt("Segoe UI",16f,FontStyle.Bold);
    cmd.ReadOnly=true; cmd.Font=Fnt("Consolas",10.5f); cmd.Bounds=R(196,190,560,28);
    act.BackColor=Blue; act.ForeColor=Color.White; act.FlatStyle=FlatStyle.Flat; act.Click+=delegate{ Act(); };
    Setup(list,new[]{"Phiên","Máy / cụm cấp cao nhất","Số cụm","Số chi tiết","Lấy lúc"},new[]{80,420,90,100,120}); list.Bounds=R(196,236,838,250);
    tree.CheckBoxes=true; tree.ImageList=Icons(); tree.ItemHeight=Z(22); tree.HideSelection=true; tree.Bounds=R(196,96,320,396); tree.AfterCheck+=(o,e)=>{ if(busy) return; busy=true; Cascade(e.Node,e.Node.Checked); busy=false; Fill(); };
    all.Text="Chọn tất cả"; all.Bounds=R(196,500,155,34); all.Click+=delegate{ SetAll(true); }; none.Text="Bỏ chọn"; none.Bounds=R(361,500,155,34); none.Click+=delegate{ SetAll(false); };
    Setup(grid,new[]{"STT","Máy","Tên chi tiết","SL","Ghi chú"},new[]{45,145,160,45,85}); grid.Bounds=R(530,96,504,396);
    merge.Text="Cộng gộp các máy theo tên"; merge.Bounds=R(530,502,240,30); merge.CheckedChanged+=delegate{ Fill(); };
    err.Bounds=R(196,588,120,36); err.Text="Tôi gặp lỗi"; err.Click+=delegate{ Report(); };
    clean.Bounds=R(324,588,120,36); clean.Text="Gỡ công cụ"; clean.Click+=delegate{ Clean(true); };
    wipe.Bounds=R(884,190,150,36); wipe.Text="Xoá danh sách"; wipe.Click+=delegate{ Wipe(); Poll(); };
    back.Bounds=R(804,588,110,36); back.Text="Quay lại"; back.Click+=delegate{ Go(Step-1); };
    next.Bounds=R(924,588,110,36); next.Click+=delegate{ if(Step==3) Close(); else Go(Step+1); };
    Controls.AddRange(new Control[]{title,body,cmd,act,status,list,tree,grid,all,none,merge,err,clean,wipe,back,next});
    timer.Interval=1000; timer.Tick+=delegate{ Poll(); }; timer.Start(); Go(0);
  }
  string P(string f){ return Path.Combine(Dir,f); }
  string Fwd{ get{ return Dir.Replace('\\','/'); } }
  void Say(string s,Color c){ if(status.Text!=s) status.Text=s; status.ForeColor=c; }
  static int CreoCount(){ try{ return Process.GetProcessesByName("SolidDesigner").Length; }catch{ return 0; } }

  public void Go(int s){
    Remember(); Step=Math.Max(0,Math.Min(3,s));
    for(int i=0;i<4;i++){ nav[i].Text=(i<Step?"✓  ":(i+1)+".  ")+Names[i]; nav[i].ForeColor=i==Step?Blue:i<Step?Green:Grey; nav[i].Font=Fnt("Segoe UI",10.5f,i==Step?FontStyle.Bold:FontStyle.Regular); }
    title.Text="Bước "+(Step+1)+": "+Names[Step]; back.Enabled=Step>0; next.Text=Step==3?"Đóng":"Tiếp tục";
    list.Visible=cmd.Visible=wipe.Visible=Step==2; tree.Visible=grid.Visible=all.Visible=none.Visible=merge.Visible=Step==3; act.Visible=Step!=1; clean.Visible=Step==0||Step==3;
    body.Bounds=R(196,62,838,Step==3?28:Step==2?120:170);
    act.Bounds=Step==0?R(196,250,240,40):Step==2?R(764,190,112,28):R(854,500,180,36);
    status.Bounds=Step==2?R(196,496,838,60):Step==3?R(196,546,838,30):R(196,304,838,60);
    next.Enabled=true; Say("",Grey);
    if(Step==0){
      body.Text="Công cụ này đọc cây cụm từ nhiều cửa sổ Creo đang mở, để bạn tích chọn cụm tuỳ ý và xuất danh sách chi tiết.\n\n•  Chỉ đọc model: không sửa, không xoá, không lưu model.\n•  Không thay đổi cài đặt của Creo.\n\nBấm nút dưới đây để chép công cụ vào "+Dir+".";
      act.Text="Cài đặt"; next.Enabled=Installed(); if(next.Enabled) Say("✓  Đã cài. Bấm Tiếp tục.",Green);
    } else if(Step==1) body.Text="1.  Mở các cửa sổ Creo Elements/Direct Modeling như bạn vẫn làm.\n2.  Mở máy hoặc cụm cần xem trong từng cửa sổ. Lần đầu nên dùng BẢN SAO.\n\nCửa sổ này tự đếm số Creo đang chạy.";
    else if(Step==2){
      body.Text="1.  Bấm Sao chép.\n2.  Sang TỪNG cửa sổ Creo, bấm vào ô nhập lệnh, nhấn Ctrl+V rồi Enter.\n3.  Mỗi Creo gửi xong sẽ hiện thêm một dòng dưới đây.\n\nKhi model thay đổi, dán lại lệnh trong Creo đó để cập nhật.";
      cmd.Text="(load \""+Fwd+"/"+Lsp+"\")"; act.Text="Sao chép";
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
  void Checked(Update u,Exception x,bool manual){
    string v="Phiên bản "+V(Updater.Current);
    if(x!=null){ lastError="Cập nhật: "+x.Message; ver.Text=v+(manual?"\nKhông kiểm tra được":""); if(manual) MessageBox.Show(this,"Chưa kiểm tra được bản mới. Phần mềm vẫn dùng bình thường.\n\n"+x.Message,"Cập nhật"); return; }
    if(u.Ver<=Updater.Current){ ver.Text=v+"\nĐang là bản mới nhất"; return; }
    ver.Text=v+"\nCó bản "+V(u.Ver);
    if(MessageBox.Show(this,"Có bản "+V(u.Ver)+".\n\n"+u.Note+"\n\nCập nhật ngay? Phần mềm sẽ tự mở lại.","Cập nhật",MessageBoxButtons.YesNo)!=DialogResult.Yes) return;
    try{ Cursor=Cursors.WaitCursor; Updater.Apply(u,Application.ExecutablePath); Process.Start(Application.ExecutablePath); Close(); }
    catch(Exception e){ Cursor=Cursors.Default; lastError="Cập nhật: "+e.Message; MessageBox.Show(this,"Chưa cập nhật được, bản hiện tại vẫn dùng bình thường.\n\n"+e.Message,"Cập nhật"); }
  }
  bool Installed(){ try{ return File.ReadAllText(P(Lsp))==Script(); }catch(Exception){ return false; } }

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
  public void Poll(){
    bool ch=false; try{ ch=Reload(); }catch(Exception e){ readErr=lastError=e.Message; } int n=CreoCount();
    if(Step==1) Say(n>0?"✓  Đang thấy "+n+" cửa sổ Creo. Mở đủ máy xong thì bấm Tiếp tục.":"Chưa thấy Creo. Nếu Creo đã mở rồi, bạn cứ bấm Tiếp tục.",n>0?Green:Grey);
    else if(Step==2){
      if(ch||list.Rows.Count!=Sess.Count){ list.Rows.Clear(); foreach(var s in Sess) list.Rows.Add(s.Label,string.Join(", ",s.Root.Kids.Select(k=>k.Name).ToArray()),s.Count(false),s.Count(true),s.Time.ToString("HH:mm:ss")); list.ClearSelection(); }
      next.Enabled=Sess.Count>0;
      if(readErr!="") Say("Creo đã gửi dữ liệu nhưng phần mềm không đọc được. Hãy bấm “Tôi gặp lỗi”.\n"+readErr,Color.Firebrick);
      else if(Sess.Count==0) Say("Đang chờ dữ liệu từ Creo...\nNếu Creo báo lỗi hoặc chờ quá 1 phút, bấm “Tôi gặp lỗi”.",Grey);
      else if(Sess.Any(s=>s.Root.Kids.Count==0)) Say("Có Creo gửi về danh sách rỗng. Hãy mở model trong Creo đó rồi dán lại lệnh.",Color.Firebrick);
      else Say("✓  Đã nhận "+Sess.Count+(n>0?" phiên, đang có "+n+" cửa sổ Creo chạy.":" phiên.")+" Đủ rồi thì bấm Tiếp tục.",Green);
    } else if(Step==3&&ch){ Remember(); BuildTree(); }
  }
  void Remember(){ if(Step==3) foreach(var t in Each(tree.Nodes)) memo[(string)t.Tag]=t.Checked; }
  static IEnumerable<TreeNode> Each(TreeNodeCollection c){ foreach(TreeNode t in c){ yield return t; foreach(var x in Each(t.Nodes)) yield return x; } }
  void BuildTree(){
    busy=true; tree.BeginUpdate(); tree.Nodes.Clear();
    foreach(var s in Sess){ var t=Add(tree.Nodes,s.Root,s.Label+"  ("+s.Time.ToString("HH:mm")+")",false); t.Expand(); }
    tree.EndUpdate(); busy=false; Fill();
  }
  TreeNode Add(TreeNodeCollection c,Node n,string text,bool parentOn){
    bool on; if(!memo.TryGetValue(n.Key,out on)) on=parentOn;   // cum moi them theo trang thai cum cha
    int ic=n.Part?1:c==tree.Nodes?2:0; var t=new TreeNode(text,ic,ic){Tag=n.Key}; c.Add(t); t.Checked=on;
    foreach(var k in n.Kids) Add(t.Nodes,k,k.Name,on); return t;
  }
  static void Cascade(TreeNode t,bool v){ foreach(TreeNode k in t.Nodes){ k.Checked=v; Cascade(k,v); } }
  public void SetAll(bool v){ busy=true; foreach(TreeNode t in tree.Nodes){ t.Checked=v; Cascade(t,v); } busy=false; Fill(); }
  public void Fill(){
    var on=new HashSet<string>(Each(tree.Nodes).Where(t=>t.Checked).Select(t=>(string)t.Tag)); Rows=Bom.Build(Sess,on,merge.Checked);
    grid.Rows.Clear(); int i=0; foreach(var r in Rows){ int n=grid.Rows.Add(++i,r.Machine,r.Name,r.Qty,r.Bad?"Chưa đặt tên":""); if(r.Bad) grid.Rows[n].DefaultCellStyle.BackColor=Color.FromArgb(255,243,205); } grid.ClearSelection();
    act.Enabled=Rows.Count>0; int bad=Rows.Count(r=>r.Bad);
    if(Rows.Count==0) Say("Chưa có chi tiết nào. Hãy tích cụm hoặc chi tiết bên trái.",Grey);
    else Say("Tổng "+Rows.Sum(r=>r.Qty)+" chi tiết, "+Rows.Count+" dòng."+(bad>0?" "+bad+" dòng chưa đặt tên (tô vàng).":""),Green);
  }
  // Ten cac cum tich o cap cao nhat (bo qua cum con cua cum da tich)
  public List<string> Picked(){ return Each(tree.Nodes).Where(t=>t.Checked&&(t.Parent==null||!t.Parent.Checked)).Select(t=>t.Parent==null?"Toàn bộ "+t.Text:t.Text).ToList(); }
  public void Act(){
    try{
      if(Step==0){ Install(); Go(0); }
      else if(Step==2){ Clipboard.SetText(cmd.Text); act.Text="Đã chép ✓"; }
      else if(Step==3){ var t=DateTime.Now; string f=P(Xlsx.FileName(Rows,t)); Xlsx.Write(f,Rows,Picked(),merge.Checked,t); Say("✓  Đã lưu: "+f,Green); Process.Start(f); }
    }catch(Exception e){ lastError=e.Message; Say("Không làm được: "+e.Message,Color.Firebrick); }
  }
  string Script(){ using(var r=new StreamReader(Assembly.GetExecutingAssembly().GetManifestResourceStream("tool.lsp"))) return r.ReadToEnd().Replace("@DIR@",Fwd); }
  void Write(){ Directory.CreateDirectory(Dir); File.WriteAllText(P(Lsp),Script(),new UTF8Encoding(false)); }
  public void Install(){ try{ Write(); } catch(UnauthorizedAccessException){ Dir=@"C:\Users\Public\TS_Tools"; Write(); } }
  public void Wipe(){ if(Directory.Exists(Dir)) foreach(var f in Directory.GetFiles(Dir,"phien_*.txt")) Del(f); made=0; }
  void Del(string f){ try{ File.Delete(f); }catch(Exception e){ lastError=e.Message; } }
  void Report(){
    string s=App.Full+" | Bước "+(Step+1)+" ("+Names[Step]+")\r\nWindows: "+Environment.OSVersion+"\r\nSố Creo đang chạy: "+CreoCount()+"\r\nĐã cài: "+Installed()+"\r\nSố phiên đã nhận: "+Sess.Count+"\r\nThư mục: "+Dir+"\r\nLỗi: "+(lastError==""?"(không ghi nhận)":lastError);
    try{ Clipboard.SetText(s); }catch(Exception){ }
    MessageBox.Show(this,s+"\r\n\r\nThông tin trên đã được sao chép. Hãy dán vào khung chat cho Claude, kèm ảnh chụp thông báo lỗi trong Creo.","Báo lỗi");
  }
  public void Clean(bool ask){
    if(ask&&MessageBox.Show(this,"Xoá các file công cụ trong "+Dir+"?\nFile BOM bạn đã xuất được giữ lại.","Gỡ công cụ",MessageBoxButtons.YesNo)!=DialogResult.Yes) return;
    Wipe(); foreach(var f in new[]{Lsp,"ts_kiem_tra_cum.lsp","da_nap.txt","ket_qua.txt","nguon_cap_nhat.txt"}) if(File.Exists(P(f))) Del(P(f));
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
  [STAThread] public static void Main(){
    string exe=Application.ExecutablePath, neu=Migrate(exe);
    if(neu!=null) try{ Process.Start(neu); return; }catch(Exception){ }
    ThreadPool.QueueUserWorkItem(delegate{ CleanOld(exe,20); });
    Application.EnableVisualStyles();
    string d=@"C:\TS_Tools"; if(!Directory.Exists(d)&&Directory.Exists(@"C:\Users\Public\TS_Tools")) d=@"C:\Users\Public\TS_Tools";
    var w=new Wizard(d); w.Wipe(); w.Refresh2();
    w.Shown+=delegate{ w.CheckUpdate(false); }; Application.Run(w);
  }
}
