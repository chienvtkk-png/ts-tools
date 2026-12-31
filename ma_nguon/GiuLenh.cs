using System; using System.Collections.Generic; using System.Diagnostics; using System.Drawing; using System.IO; using System.Linq; using System.Runtime.InteropServices; using System.Text; using System.Windows.Forms;
public interface IBan { bool Ban{ get; } } // dang cho Creo lam viec, khong duoc dong ngang
// Cho cua so cu xu nhu lenh cua Creo: di kem lenh ts_giu dang mo trong Creo. Creo chuyen lenh khac thi ts_giu bi ngat, cua so tu dong.
// Cua so luon nam tren Creo khi dang lam viec voi Creo, khong che phan mem khac.
public class GiuLenh {
  [DllImport("user32.dll")] static extern IntPtr GetForegroundWindow(); [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h,out uint p); [DllImport("user32.dll")] static extern bool GetWindowRect(IntPtr h,out R r); [DllImport("user32.dll")] static extern bool IsIconic(IntPtr h); [DllImport("user32.dll")] static extern bool SetWindowPos(IntPtr h,IntPtr sau,int x,int y,int w,int c,uint f);
  struct R { public int L,T,P,B; }
  readonly Form f; readonly string dir,tok; readonly bool giu; Timer t=new Timer(); int tt,lan,seq; DateTime luc; public static Func<string,int> Gui=s=>Noi.GuiNgay(s,9000); public static Func<int> SoCreo=()=>{ try{ return Process.GetProcessesByName("SolidDesigner").Length; }catch(Exception){ return 1; } }; bool muon; static int dem=Environment.TickCount&0xffffff; public int TrangThai{ get{ return tt; } }
  public static bool Tat; // cho bai thu
  string P(string x){ return Path.Combine(dir,x); }
  static bool LaCreo(IntPtr h){ try{ uint p; GetWindowThreadProcessId(h,out p); return Process.GetProcessById((int)p).ProcessName.Equals("SolidDesigner",StringComparison.OrdinalIgnoreCase); }catch(Exception){ return false; } }
  static bool CuaMinh(IntPtr h){ try{ uint p; GetWindowThreadProcessId(h,out p); return p==Process.GetCurrentProcess().Id; }catch(Exception){ return false; } }
  // dat cua so vao giua cua so Creo dang dung
  public static void Giua(Form f){ try{ IntPtr h=GetForegroundWindow(); if(!LaCreo(h)){ h=IntPtr.Zero; foreach(var p in Process.GetProcessesByName("SolidDesigner")) if(p.MainWindowHandle!=IntPtr.Zero&&!IsIconic(p.MainWindowHandle)){ h=p.MainWindowHandle; break; } } R r; if(h==IntPtr.Zero||!GetWindowRect(h,out r)||r.P-r.L<400) return; var s=Screen.FromHandle(h).WorkingArea; int x=(r.L+r.P-f.Width)/2,y=(r.T+r.B-f.Height)/2; f.Location=new Point(Math.Max(s.Left,Math.Min(x,s.Right-f.Width)),Math.Max(s.Top,Math.Min(y,s.Bottom-f.Height))); }catch(Exception){ } }
  public GiuLenh(Form f0,string d,string token,bool giuLenh){ f=f0; dir=d; tok=token; giu=giuLenh&&token!=""; t.Interval=300; t.Tick+=delegate{ try{ Nhip(); }catch(Exception){ } }; f.Shown+=delegate{ Giua(f); if(!Tat) t.Start(); }; f.FormClosed+=delegate{ t.Dispose(); if(tt==2||tt==1) Bo(); }; }
  void Tren(){ try{ IntPtr h=GetForegroundWindow(); if(h==IntPtr.Zero) return; bool c=LaCreo(h)||CuaMinh(h); if(f.TopMost!=c){ f.TopMost=c; if(!c) SetWindowPos(f.Handle,h,0,0,0,0,0x13); } }catch(Exception){ } }
  bool Ban{ get{ return f is IBan&&((IBan)f).Ban||(DateTime.UtcNow-Noi.Cuoi).TotalSeconds<2.5; } }
  string Doc(){ try{ if(!File.Exists(P("giu.txt"))) return ""; var a=File.ReadAllText(P("giu.txt")).Trim().Split('\t'); return a.Length==2&&a[0]==""+seq?a[1]:""; }catch(IOException){ return ""; } }
  // bao dung Creo vua bam nut mo mot lenh cua TKC
  public static void Lenh(string d,string tok,string lenh){ File.WriteAllText(Path.Combine(d,"giu_viec.txt"),tok+"\t0\tLENH\t"+lenh+"\n",new UTF8Encoding(false)); File.WriteAllText(Path.Combine(d,"ts_giu_goi.lsp"),Lsp,new UTF8Encoding(false)); string l="(load \""+d.Replace('\\','/')+"/ts_giu_goi.lsp\") ; giu"; var g=Gui; var h=new System.Threading.Thread(()=>{ try{ g(l); }catch(Exception){ } }); h.SetApartmentState(System.Threading.ApartmentState.STA); h.Start(); }
  const string Lsp=";; ts_giu_goi.lsp - TKC Design Tools goi\r\n(let ((f (if (find-package \"TS-TOOLS\") (find-symbol \"TS-GIU-GOI\" \"TS-TOOLS\") nil)))\r\n (when (and f (fboundp f)) (funcall f)))\r\n";
  void Goi(string viec,string thang){ try{ File.WriteAllText(P("giu_viec.txt"),tok+"\t"+seq+"\t"+viec+"\n",new UTF8Encoding(false)); File.WriteAllText(P("ts_giu_goi.lsp"),";; ts_giu_goi.lsp - TKC Design Tools goi\r\n(let ((f (if (find-package \"TS-TOOLS\") (find-symbol \"TS-GIU-GOI\" \"TS-TOOLS\") nil)))\r\n (when (and f (fboundp f)) (funcall f)))\r\n",new UTF8Encoding(false)); }catch(Exception){ return; }
    string l=thang!=null&&SoCreo()<=1?thang:"(load \""+dir.Replace('\\','/')+"/ts_giu_goi.lsp\") ; giu"; var g=Gui; var h=new System.Threading.Thread(()=>{ try{ g(l); }catch(Exception){ } }); h.SetApartmentState(System.Threading.ApartmentState.STA); h.Start(); } // khong chay nen: phan mem doi gui xong moi thoat
  void Bo(){ bool chac=tt==2; tt=0; Noi.DangGiu=false; if(Doc()=="DONG") return; Goi("TAT",chac?"cancel ; giu":null); } // chua chac dang giu thi khong gui cancel thang, ke o huy nham lenh cua nguoi dung
  public void Nhip(){
    Tren(); if(!giu||f.IsDisposed) return; if(muon){ Dong(); return; } string s=tt>0?Doc():""; if(tt==1){ if(s=="BAT"){ tt=2; luc=DateTime.UtcNow; lan=0; Noi.DangGiu=true; } else if((DateTime.UtcNow-luc).TotalSeconds>20){ tt=0; lan++; } return; }
    if(tt==2&&s=="DONG"){ Noi.DangGiu=false; if(Noi.Cuoi>luc||f is IBan&&((IBan)f).Ban) tt=0; else { tt=0; muon=true; Dong(); return; } }
    if(tt==0&&lan<2&&!Ban){ seq=++dem; tt=1; luc=DateTime.UtcNow; Goi("BAT",null); } }
  void Dong(){ if(f is IBan&&((IBan)f).Ban) return; DongHet(f); }
  // dong tu cua so con ra ngoai; dang co hop hoi thi de nhip sau
  public static bool DongHet(Form goc){ var l=Application.OpenForms.Cast<Form>().Where(o=>o.Modal).Reverse().ToList(); foreach(var o in l){ if(!o.CanFocus&&!Con(o)) return false; o.DialogResult=DialogResult.Cancel; o.Close(); if(o==goc) break; } return true; }
  static bool Con(Form o){ return Application.OpenForms.Cast<Form>().Any(x=>x!=o&&x.Owner==o); }
}
