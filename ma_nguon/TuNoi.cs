using System; using System.Collections.Generic; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions;
// Them / bo mot doan danh dau trong file sd_customize ca nhan cua Creo. Noi dung khac trong file duoc giu nguyen tung byte.
public static class TuNoi {
  const string Dau=";; >>> TKC Design Tools: tu ket noi khi mo Creo", Cuoi=";; <<< TKC Design Tools"; public static string Goc; static readonly Encoding L1=Encoding.GetEncoding(28591);
  // Chi noi vao Creo 20: ban khac chua thu, khong dung toi. moi = true: moi phien ban, dung khi go
  public static List<string> ThuMuc(bool moi=false){
    var o=new List<string>(); string e=Environment.GetEnvironmentVariable("SDUSERCUSTOMIZEDIR"); if(!string.IsNullOrEmpty(e)&&Directory.Exists(e)) o.Add(e);
    string p=Path.Combine(Goc??Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData),"PTC"); if(Directory.Exists(p)) foreach(var a in Directory.GetDirectories(p,"Creo Elements Direct Modeling*")) foreach(var b in Directory.GetDirectories(a)) if(Regex.IsMatch(Path.GetFileName(b),moi?@"^\d+\.\d+$":@"^20\.\d+$")) o.Add(b); return o; }
  // co thiet lap cua nguoi dung hoac phan mem khac trong file ca nhan cua Creo
  public static bool CoSan(){ try{ return Muc("").Any(x=>Bo(Doc(x[0])).Trim()!=""); }catch(Exception){ return false; } }
  static string Doan(string lsp){ return Dau+"\r\n(when (probe-file \""+lsp+"\") (load \""+lsp+"\"))\r\n"+Cuoi+"\r\n"; }
  static string Bo(string s){ int i=s.IndexOf(Dau,StringComparison.Ordinal); if(i<0) return s; int j=s.IndexOf(Cuoi,i,StringComparison.Ordinal); if(j<0) return s; j+=Cuoi.Length; if(j<s.Length&&s[j]=='\r') j++; if(j<s.Length&&s[j]=='\n') j++; return s.Remove(i,j-i); }
  // sd_customize nap khi mo Creo; ANNOTATION\am_customize nap khi vao 2D. Moi muc: file, lenh nap
  static IEnumerable<string[]> Muc(string lsp,bool moi=false){ foreach(var d in ThuMuc(moi)){ yield return new[]{Path.Combine(d,"sd_customize"),lsp}; yield return new[]{Path.Combine(Path.Combine(d,"ANNOTATION"),"am_customize"),lsp.Replace("ts_khoi_dong","ts_tab_2d")}; } }
  static string Doc(string f){ return File.Exists(f)?L1.GetString(File.ReadAllBytes(f)):""; }
  public static bool Dang(string lsp){ var l=Muc(lsp).ToList(); return l.Count>0&&l.All(x=>Doc(x[0]).Contains(Doan(x[1]))); }
  // Tra ve so file da them
  public static int Bat(string lsp){ int n=0; foreach(var x in Muc(lsp).ToList()){ string f=x[0], s=Doc(f); if(s.IndexOf('\0')>=0) continue; if(s.Contains(Doan(x[1]))){ n++; continue; } string g=Bo(s); if(g!=""&&!g.EndsWith("\n")) g+="\r\n"; if(s!=""&&!s.Contains(Dau)&&!File.Exists(f+".truoc_TKC")) File.Copy(f,f+".truoc_TKC"); Directory.CreateDirectory(Path.GetDirectoryName(f)); File.WriteAllBytes(f,L1.GetBytes(g+Doan(x[1]))); n++; } return n; }
  public static void Tat(){ foreach(var x in Muc("",true).ToList()){ string f=x[0]; if(!File.Exists(f)) continue; string s=Doc(f), g=Bo(s); if(g==s) continue; if(g.Trim()=="") File.Delete(f); else File.WriteAllBytes(f,L1.GetBytes(g)); } }
}
