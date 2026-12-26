using System; using System.Collections.Generic; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions;
// Them / bo mot doan danh dau trong file sd_customize ca nhan cua Creo. Noi dung khac trong file duoc giu nguyen tung byte.
public static class TuNoi {
  const string Dau=";; >>> TKC Design Tools: tu ket noi khi mo Creo", Cuoi=";; <<< TKC Design Tools"; public static string Goc; static readonly Encoding L1=Encoding.GetEncoding(28591);
  public static List<string> ThuMuc(){
    var o=new List<string>(); string e=Environment.GetEnvironmentVariable("SDUSERCUSTOMIZEDIR"); if(!string.IsNullOrEmpty(e)&&Directory.Exists(e)) o.Add(e);
    string p=Path.Combine(Goc??Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData),"PTC"); if(Directory.Exists(p)) foreach(var a in Directory.GetDirectories(p,"Creo Elements Direct Modeling*")) foreach(var b in Directory.GetDirectories(a)) if(Regex.IsMatch(Path.GetFileName(b),@"^\d+\.\d+$")) o.Add(b); return o; }
  static string F(string d){ return Path.Combine(d,"sd_customize"); }
  static string Doan(string lsp){ return Dau+"\r\n(when (probe-file \""+lsp+"\") (load \""+lsp+"\"))\r\n"+Cuoi+"\r\n"; }
  static string Bo(string s){ int i=s.IndexOf(Dau,StringComparison.Ordinal); if(i<0) return s; int j=s.IndexOf(Cuoi,i,StringComparison.Ordinal); if(j<0) return s; j+=Cuoi.Length; if(j<s.Length&&s[j]=='\r') j++; if(j<s.Length&&s[j]=='\n') j++; return s.Remove(i,j-i); }
  public static bool Dang(string lsp){ var d=ThuMuc(); return d.Count>0&&d.All(x=>File.Exists(F(x))&&L1.GetString(File.ReadAllBytes(F(x))).Contains(Doan(lsp))); }
  // Tra ve so thu muc da them
  public static int Bat(string lsp){ int n=0; foreach(var d in ThuMuc()){ string f=F(d), s=File.Exists(f)?L1.GetString(File.ReadAllBytes(f)):""; if(s.IndexOf('\0')>=0) continue; if(s.Contains(Doan(lsp))){ n++; continue; } string g=Bo(s); if(g!=""&&!g.EndsWith("\n")) g+="\r\n"; if(s!=""&&!s.Contains(Dau)&&!File.Exists(f+".truoc_TKC")) File.Copy(f,f+".truoc_TKC"); File.WriteAllBytes(f,L1.GetBytes(g+Doan(lsp))); n++; } return n; }
  public static void Tat(){ foreach(var d in ThuMuc()){ string f=F(d); if(!File.Exists(f)) continue; string s=L1.GetString(File.ReadAllBytes(f)), g=Bo(s); if(g==s) continue; if(g.Trim()=="") File.Delete(f); else File.WriteAllBytes(f,L1.GetBytes(g)); } }
}
