using System; using System.Collections.Generic; using System.Diagnostics; using System.IO; using System.Runtime.InteropServices; using System.Text; using System.Threading; using System.Windows.Forms;
// Gui lenh DDE thang vao cua so cua Creo, khong hoi moi cua so tren may: phan mem khac dang ngu lam cach cu cham hang chuc giay.
public static class NoiThang {
  delegate bool Moi(IntPtr h,IntPtr l);
  [DllImport("user32.dll")] static extern bool EnumWindows(Moi m,IntPtr l); [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h,out uint p);
  [DllImport("user32.dll",CharSet=CharSet.Unicode)] static extern int GetClassNameW(IntPtr h,StringBuilder s,int n); [DllImport("user32.dll")] static extern bool IsWindowUnicode(IntPtr h); [DllImport("user32.dll")] static extern bool IsWindow(IntPtr h);
  [DllImport("user32.dll",EntryPoint="SendMessageTimeoutW")] static extern IntPtr SendMessageTimeout(IntPtr h,int m,IntPtr w,IntPtr l,uint f,uint ms,out IntPtr r); [DllImport("user32.dll",EntryPoint="PostMessageW")] static extern bool PostMessage(IntPtr h,int m,IntPtr w,IntPtr l);
  [DllImport("user32.dll")] static extern bool UnpackDDElParam(int m,IntPtr l,out UIntPtr lo,out UIntPtr hi); [DllImport("user32.dll")] static extern bool FreeDDElParam(int m,IntPtr l);
  [DllImport("kernel32.dll",CharSet=CharSet.Unicode)] static extern ushort GlobalAddAtomW(string s); [DllImport("kernel32.dll")] static extern ushort GlobalDeleteAtom(ushort a);
  [DllImport("kernel32.dll")] static extern IntPtr GlobalAlloc(uint f,UIntPtr n); [DllImport("kernel32.dll")] static extern IntPtr GlobalLock(IntPtr h); [DllImport("kernel32.dll")] static extern bool GlobalUnlock(IntPtr h); [DllImport("kernel32.dll")] static extern IntPtr GlobalFree(IntPtr h);
  const int INIT=0x3E0,TERM=0x3E1,ACK=0x3E4,EXEC=0x3E8;
  class Cua : NativeWindow { public bool Chao=true; public List<IntPtr> May=new List<IntPtr>(); public HashSet<IntPtr> Dap=new HashSet<IntPtr>();
    protected override void WndProc(ref Message m){
      if(m.Msg==ACK){ if(Chao){ long l=m.LParam.ToInt64(); GlobalDeleteAtom((ushort)(l&0xffff)); GlobalDeleteAtom((ushort)((l>>16)&0xffff)); May.Add(m.WParam); }
        else { UIntPtr a,b; if(UnpackDDElParam(ACK,m.LParam,out a,out b)){ FreeDDElParam(ACK,m.LParam); if(b!=UIntPtr.Zero) GlobalFree(unchecked((IntPtr)(long)(ulong)b)); } Dap.Add(m.WParam); } m.Result=IntPtr.Zero; return; }
      if(m.Msg==TERM){ Dap.Add(m.WParam); return; } base.WndProc(ref m); } }
  // -1: khong noi thang duoc, chua gui gi, dung cach cu
  public static int Gui(string lenh,int ms){
    var ids=new HashSet<uint>(); foreach(var p in Process.GetProcessesByName("SolidDesigner")) ids.Add((uint)p.Id); if(ids.Count==0) return -1;
    var hs=new List<KeyValuePair<uint,IntPtr>>(); EnumWindows((h,l)=>{ uint p; GetWindowThreadProcessId(h,out p); if(ids.Contains(p)){ var s=new StringBuilder(64); GetClassNameW(h,s,64); if(s.ToString().StartsWith("DDEML",StringComparison.OrdinalIgnoreCase)) hs.Add(new KeyValuePair<uint,IntPtr>(p,h)); } return true; },IntPtr.Zero); if(hs.Count==0) return -1;
    var w=new Cua(); w.CreateHandle(new CreateParams()); ushort s1=GlobalAddAtomW("PESD"),t1=GlobalAddAtomW("GENERAL"); var dich=new List<IntPtr>();
    try{ var xong=new HashSet<uint>(); foreach(var k in hs){ if(xong.Contains(k.Key)) continue; int n0=w.May.Count; IntPtr r; SendMessageTimeout(k.Value,INIT,w.Handle,new IntPtr((int)((uint)s1|((uint)t1<<16))),0,3000,out r); Application.DoEvents(); for(int i=n0;i<w.May.Count;i++){ if(xong.Add(k.Key)) dich.Add(w.May[i]); else PostMessage(w.May[i],TERM,w.Handle,IntPtr.Zero); } }
      if(dich.Count==0) return -1; w.Chao=false; int n=0; var cho=new List<IntPtr>();
      foreach(var d in dich){ var b=(IsWindowUnicode(d)&&IsWindowUnicode(w.Handle)?Encoding.Unicode:Encoding.ASCII).GetBytes(lenh+"\0"); IntPtr g=GlobalAlloc(0x2042,(UIntPtr)(uint)b.Length); if(g==IntPtr.Zero) continue; Marshal.Copy(b,0,GlobalLock(g),b.Length); GlobalUnlock(g); if(PostMessage(d,EXEC,w.Handle,g)){ n++; cho.Add(d); } else GlobalFree(g); }
      var luc=Stopwatch.StartNew(); while(luc.ElapsedMilliseconds<ms&&cho.Exists(d=>!w.Dap.Contains(d)&&IsWindow(d))){ Application.DoEvents(); Thread.Sleep(5); }
      foreach(var d in dich) PostMessage(d,TERM,w.Handle,IntPtr.Zero); luc.Restart(); while(luc.ElapsedMilliseconds<60){ Application.DoEvents(); Thread.Sleep(5); } return n; }
    finally{ GlobalDeleteAtom(s1); GlobalDeleteAtom(t1); w.DestroyHandle(); } }
  public static string So=""; // noi ghi thoi gian gui lenh, de tim cho cham
  public static void Ghi(string cach,int n,long ms){ if(So=="") return; try{ if(File.Exists(So)&&new FileInfo(So).Length>40000) File.Delete(So); File.AppendAllText(So,DateTime.Now.ToString("dd/MM HH:mm:ss")+"\t"+cach+"\t"+n+"\t"+ms+" ms\r\n"); }catch(Exception){ } }
}
