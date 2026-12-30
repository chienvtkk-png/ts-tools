using System; using System.Collections.Generic; using System.Diagnostics; using System.Drawing; using System.IO; using System.Linq; using System.Runtime.InteropServices; using System.Text; using System.Threading;
// Xep bang BOM 3D trong Creo: nam duoi hop thoai, rong het khung nhin 3D, khong tran khoi khung nhin. Creo goi file exe voi chu "xep_bom" ngay sau khi mo bang.
public static class XepBom {
  [DllImport("user32.dll")] static extern bool EnumWindows(Cb f,IntPtr p); [DllImport("user32.dll")] static extern bool EnumChildWindows(IntPtr h,Cb f,IntPtr p); delegate bool Cb(IntPtr h,IntPtr p);
  [DllImport("user32.dll",CharSet=CharSet.Unicode)] static extern int GetWindowText(IntPtr h,StringBuilder s,int n); [DllImport("user32.dll",CharSet=CharSet.Unicode)] static extern int GetClassName(IntPtr h,StringBuilder s,int n);
  [DllImport("user32.dll")] static extern bool IsWindowVisible(IntPtr h); [DllImport("user32.dll")] static extern bool GetWindowRect(IntPtr h,out R r); [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h,out uint p);
  [DllImport("user32.dll")] static extern bool SetWindowPos(IntPtr h,IntPtr sau,int x,int y,int w,int c,uint f); [DllImport("user32.dll")] static extern IntPtr GetForegroundWindow(); [DllImport("user32.dll")] static extern int GetWindowLong(IntPtr h,int i);
  [StructLayout(LayoutKind.Sequential)] struct R { public int L,T,P,B; }
  static Rectangle O(IntPtr h){ R r; return GetWindowRect(h,out r)?Rectangle.FromLTRB(r.L,r.T,Math.Max(r.L,r.P),Math.Max(r.T,r.B)):Rectangle.Empty; }
  static string Ten(IntPtr h){ var s=new StringBuilder(300); GetWindowText(h,s,300); return s.ToString(); } static string Lop(IntPtr h){ var s=new StringBuilder(300); GetClassName(h,s,300); return s.ToString(); }
  static uint Pid(IntPtr h){ uint p; GetWindowThreadProcessId(h,out p); return p; }
  public const string TenBang="TKC BOM 3D (", TenHop="TKC BOM 3D", TenSua="TKC S";
  static bool LaBang(string t){ return t.StartsWith(TenBang)||(t.StartsWith("TKC Ki")&&t.EndsWith(")")); } static bool LaHop(string t){ return t==TenHop||t.StartsWith(TenSua)||(t.StartsWith("TKC Ki")&&!t.EndsWith(")")); }
  // Khung nhin 3D: cua so con nho nhat van chua diem giua ben phai cua Creo va chiem phan lon cua so. Khong thay thi lay phan sau cay cau truc
  public static Rectangle KhungNhin(Rectangle chinh,IEnumerable<Rectangle> con){
    var g=new Point(chinh.Left+chinh.Width*65/100,chinh.Top+chinh.Height*50/100); var l=con.Where(r=>r.Contains(g)&&r.Width>=chinh.Width*35/100&&r.Height>=chinh.Height*40/100&&r.Height<chinh.Height*95/100).OrderBy(r=>(long)r.Width*r.Height).ToList();
    return l.Count>0?Rectangle.Intersect(l[0],chinh):Rectangle.FromLTRB(chinh.Left+chinh.Width*22/100,chinh.Top+chinh.Height*14/100,chinh.Right-chinh.Width*2/100,chinh.Bottom-chinh.Height*6/100); }
  // Cho dat bang: sat duoi hop thoai. Man hinh thap, khong con du cho thi nam ben phai hop thoai, sat day
  public static Rectangle ChoBang(Rectangle nhin,Rectangle hop){
    int x=nhin.Left+2, w=nhin.Width-4, y=hop.IsEmpty?nhin.Bottom-nhin.Height*45/100:hop.Bottom+6, min=Math.Min(220,nhin.Height/2);
    if(!hop.IsEmpty&&(hop.Right<nhin.Left||hop.Left>nhin.Right)) y=nhin.Bottom-nhin.Height*45/100; // hop thoai nam ngoai khung nhin
    if(nhin.Bottom-2-y<min){ y=nhin.Bottom-2-Math.Max(min,nhin.Height*40/100); if(!hop.IsEmpty&&hop.Right<nhin.Left+nhin.Width/2&&hop.Right>nhin.Left){ x=hop.Right+6; w=nhin.Right-2-x; } }
    return new Rectangle(x,y,w,nhin.Bottom-2-y); }
  // Bang khong co gian duoc ma rong hon khung nhin (cay cau truc keo rong): lui sang trai cho mep phai vua khung nhin, khong ra ngoai cua so Creo
  public static Rectangle GiuTrong(Rectangle c,int w,Rectangle chinh,Rectangle nhin){ if(c.X+w>nhin.Right-2) c.X=Math.Max(chinh.Left+2,nhin.Right-2-w); return c; }
  // Bang cao co dinh: khong biet hop thoai o dau thi nam sat day khung nhin; biet thi nam ngay duoi hop, dai qua day thi lui len
  public static Rectangle GiuDay(Rectangle c,int cao,Rectangle nhin,Rectangle hop){ int day=nhin.Bottom-2-cao; if(hop.IsEmpty||c.Y>day) c.Y=Math.Max(nhin.Top,day); return c; }
  public static void Chay(string dir){
    var log=new StringBuilder(); try{
      IntPtr bang=IntPtr.Zero; for(int i=0;i<30&&bang==IntPtr.Zero;i++){ uint truoc=Pid(GetForegroundWindow()); var tim=new List<IntPtr>(); EnumWindows((h,p)=>{ if(IsWindowVisible(h)&&LaBang(Ten(h))) tim.Add(h); return true; },IntPtr.Zero); bang=tim.FirstOrDefault(h=>Pid(h)==truoc); if(bang==IntPtr.Zero&&tim.Count>0) bang=tim[0]; if(bang==IntPtr.Zero) Thread.Sleep(100); }
      if(bang==IntPtr.Zero){ log.AppendLine("khong thay bang"); return; }
      uint pid=Pid(bang); IntPtr chinh=IntPtr.Zero,hop=IntPtr.Zero; long to=0; for(int i=0;i<25&&hop==IntPtr.Zero;i++){ if(i>0) Thread.Sleep(100); EnumWindows((h,p)=>{ if(h==bang||!IsWindowVisible(h)||Pid(h)!=pid) return true; string t=Ten(h); var r=O(h); if(LaHop(t)) hop=h; else if((long)r.Width*r.Height>to){ to=(long)r.Width*r.Height; chinh=h; } return true; },IntPtr.Zero); }
      // hop thoai co the nam long trong khung nhin 3D chu khong phai cua so rieng
      if(hop==IntPtr.Zero&&chinh!=IntPtr.Zero){ EnumChildWindows(chinh,(h,p)=>{ if(!IsWindowVisible(h)) return true; string t=Ten(h); var r=O(h); if(LaHop(t)&&r.Height>150) hop=h; return true; },IntPtr.Zero); log.AppendLine("tim ben trong "+(hop!=IntPtr.Zero)); }
      if(chinh==IntPtr.Zero){ log.AppendLine("khong thay cua so Creo"); return; }
      var con=new List<Rectangle>(); EnumChildWindows(chinh,(h,p)=>{ if(IsWindowVisible(h)){ var r=O(h); if(r.Width>300&&r.Height>200){ con.Add(r); log.AppendLine("con "+Lop(h)+" "+r); } } return true; },IntPtr.Zero);
      var nhin=KhungNhin(O(chinh),con); var hr=hop==IntPtr.Zero?Rectangle.Empty:O(hop); var c=ChoBang(nhin,hr); bool dan=(GetWindowLong(bang,-16)&0x40000)!=0; if(!dan) { c=GiuTrong(c,O(bang).Width,O(chinh),nhin); c=GiuDay(c,O(bang).Height,nhin,hr); } log.AppendLine("chinh "+O(chinh)+" nhin "+nhin+" hop "+hr+" bang cu "+O(bang)+" moi "+c+" doi co "+dan);
      SetWindowPos(bang,IntPtr.Zero,c.X,c.Y,c.Width,c.Height,0x14u|(dan?0u:1u)); Thread.Sleep(150); log.AppendLine("sau "+O(bang));
    }catch(Exception e){ log.AppendLine(e.Message); } finally{ try{ File.WriteAllText(Path.Combine(dir,"nhat_ky_xep.txt"),log.ToString()); }catch(Exception){ } } }
}
