using System; using System.Collections.Generic; using System.Runtime.InteropServices; using System.Text; using System.Threading; using System.Windows.Forms;
// Gui lenh thang vao moi Creo dang mo qua kenh DDE cua Creo (dich vu PESD, chu de GENERAL), nhu go vao o nhap lenh.
public static class Noi {
  delegate IntPtr Goi(uint t,uint f,IntPtr c,IntPtr a,IntPtr b,IntPtr d,IntPtr x,IntPtr y);
  // Dung ban ANSI: lenh chi co ky tu ASCII, Windows tu doi sang Unicode cho Creo
  [DllImport("user32.dll",CharSet=CharSet.Ansi,ExactSpelling=true)] static extern uint DdeInitializeA(ref uint inst,Goi cb,uint cmd,uint res);
  [DllImport("user32.dll",CharSet=CharSet.Ansi,ExactSpelling=true)] static extern IntPtr DdeCreateStringHandleA(uint inst,string s,int cp);
  [DllImport("user32.dll")] static extern bool DdeFreeStringHandle(uint inst,IntPtr h);
  [DllImport("user32.dll")] static extern IntPtr DdeConnectList(uint inst,IntPtr s,IntPtr t,IntPtr l,IntPtr ctx);
  [DllImport("user32.dll")] static extern IntPtr DdeQueryNextServer(IntPtr l,IntPtr prev);
  [DllImport("user32.dll")] static extern bool DdeDisconnectList(IntPtr l);
  [DllImport("user32.dll")] static extern IntPtr DdeConnect(uint inst,IntPtr s,IntPtr t,IntPtr ctx);
  [DllImport("user32.dll")] static extern bool DdeDisconnect(IntPtr c);
  [DllImport("user32.dll")] static extern IntPtr DdeClientTransaction(byte[] data,uint len,IntPtr conv,IntPtr item,uint fmt,uint type,uint timeout,out uint res);
  [DllImport("user32.dll")] static extern uint DdeGetLastError(uint inst);
  [DllImport("user32.dll")] static extern bool DdeUninitialize(uint inst);
  static readonly Goi cbk=(t,f,c,a,b,d,x,y)=>IntPtr.Zero; public static string LoiCuoi="";
  static bool Mot(uint inst,IntPtr conv,byte[] d){ uint r; if(DdeClientTransaction(d,(uint)d.Length,conv,IntPtr.Zero,0,0x4050,8000,out r)!=IntPtr.Zero) return true; uint e=DdeGetLastError(inst); LoiCuoi="DDE "+e.ToString("X"); return e==0x4005; } // 4005: Creo da nhan va dang chay lenh lau
  // Tra ve so Creo da nhan lenh. Chay trong luong rieng.
  public static DateTime Cuoi=DateTime.MinValue; // luc gui lenh lam viec gan nhat, khong ke lenh giu cua so
  public static volatile bool DangGiu;
  static int Gui(string lenh){ if(lenh.EndsWith(" ; giu")) lenh=lenh.Substring(0,lenh.Length-6); else { Cuoi=DateTime.UtcNow; if(DangGiu){ DangGiu=false; lenh="cancel "+lenh; } } // bo lenh giu truoc, khong thi Creo coi viec gui toi la du lieu cua lenh do
    var dem=System.Diagnostics.Stopwatch.StartNew(); if(Environment.OSVersion.Platform==PlatformID.Win32NT){ int n0=-1; try{ n0=NoiThang.Gui(lenh,8000); }catch(EntryPointNotFoundException){ } NoiThang.Ghi("thang",n0,dem.ElapsedMilliseconds); if(n0>=0) return n0; dem.Restart(); }
    uint inst=0; uint k=DdeInitializeA(ref inst,cbk,0x10,0); if(k!=0){ LoiCuoi="DDE khởi tạo "+k.ToString("X"); return 0; } int n=0; IntPtr s=IntPtr.Zero,t=IntPtr.Zero;
    try{ s=DdeCreateStringHandleA(inst,"PESD",1004); t=DdeCreateStringHandleA(inst,"GENERAL",1004); var d=Encoding.ASCII.GetBytes(lenh+"\0"); IntPtr l=DdeConnectList(inst,s,t,IntPtr.Zero,IntPtr.Zero); int thay=0;
      if(l!=IntPtr.Zero){ var cs=new List<IntPtr>(); for(IntPtr c=DdeQueryNextServer(l,IntPtr.Zero);c!=IntPtr.Zero;c=DdeQueryNextServer(l,c)) cs.Add(c); thay=cs.Count; foreach(var c in cs) if(Mot(inst,c,d)) n++; DdeDisconnectList(l); }
      if(thay==0){ IntPtr c=DdeConnect(inst,s,t,IntPtr.Zero); if(c!=IntPtr.Zero){ if(Mot(inst,c,d)) n++; DdeDisconnect(c); } else LoiCuoi="DDE không thấy Creo ("+DdeGetLastError(inst).ToString("X")+")"; } }
    finally{ if(s!=IntPtr.Zero) DdeFreeStringHandle(inst,s); if(t!=IntPtr.Zero) DdeFreeStringHandle(inst,t); DdeUninitialize(inst); } NoiThang.Ghi("cu",n,dem.ElapsedMilliseconds); return n; }
  // Gui va cho toi da ms
  // file .lsp nho goi mot ham trong Creo. Nhieu Creo cung nhan lenh nay: chi Creo da bam nut (dung ma) moi chay, Creo khac khong dung toi file viec va khong bi chen lenh
  public static string LenhGoi(string file,string ham,string bien,string ma,string tiep="ts_viec_tu"){ return ";; "+file+" - TKC Design Tools goi\r\n(let* ((p (find-package \"TS-TOOLS\")) (m (if p (find-symbol \""+bien+"\" p) nil)) (f (if p (find-symbol \""+ham+"\" p) nil)))\r\n (when (and m (boundp m) (equal (symbol-value m) \""+ma+"\") f (fboundp f)) (funcall f)"+(tiep==""?"":" (funcall (find-symbol \"TS-GOI\" p) \"SD-PUT-BUFFER\" \""+tiep+"\")")+"))\r\n"; }
  public static volatile bool Cham; // lan gui vua roi qua gio ma chua biet Creo nhan chua
  public static int GuiNgay(string lenh,int ms){ int n=0; LoiCuoi=""; var th=new Thread(()=>{ try{ n=Gui(lenh); }catch(Exception e){ LoiCuoi=e.GetType().Name+": "+e.Message; } }); th.IsBackground=true; th.SetApartmentState(ApartmentState.STA); th.Start(); Cham=!th.Join(ms); return n; }
  public static void Gui(Control chu,string lenh,Action<int> xong){
    var th=new Thread(()=>{ int n=0; LoiCuoi=""; try{ n=Gui(lenh); }catch(Exception e){ LoiCuoi=e.GetType().Name+": "+e.Message; } try{ if(chu.IsHandleCreated&&!chu.IsDisposed) chu.BeginInvoke((Action)(()=>xong(n))); }catch(InvalidOperationException){ } }); th.IsBackground=true; th.SetApartmentState(ApartmentState.STA); th.Start(); }
}
