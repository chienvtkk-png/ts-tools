using System; using System.Collections.Generic; using System.Globalization; using System.IO; using System.IO.Compression; using System.Linq; using System.Text;
// Gop cac file PDF theo thu tu, doi kho giay tung trang. Doc duoc PDF thuong va PDF co object stream; khong ho tro file dat mat khau
public class PdfGop {
  class Ref{ public int N; } class Ten{ public string S; } class Tho{ public string S; } // Tho: so, chuoi, bool... giu nguyen chu
  public class Dong{ public Dictionary<string,object> D; public byte[] B; }
  static readonly Encoding L1=Encoding.GetEncoding(28591);
  class Doc{
    byte[] b; string s; public Dictionary<int,object> O=new Dictionary<int,object>(); int p;
    public Doc(byte[] x){ b=x; s=L1.GetString(x); if(!s.StartsWith("%PDF")&&s.IndexOf("%PDF",0,Math.Min(1024,s.Length))<0) throw new InvalidDataException("không phải file PDF"); Quet(); }
    static bool W(char c){ return c==' '||c=='\n'||c=='\r'||c=='\t'||c=='\f'||c=='\0'; } static bool G(char c){ return "()<>[]{}/%".IndexOf(c)>=0; }
    void Bo(){ while(p<s.Length){ if(W(s[p])) p++; else if(s[p]=='%'){ while(p<s.Length&&s[p]!='\n'&&s[p]!='\r') p++; } else break; } }
    string Tu(){ int a=p; while(p<s.Length&&!W(s[p])&&!G(s[p])) p++; return s.Substring(a,p-a); }
    static bool So(string t,out int n){ return int.TryParse(t,NumberStyles.None,CultureInfo.InvariantCulture,out n); }
    object Gt(){ Bo(); if(p>=s.Length) throw new InvalidDataException("file PDF bị cụt"); char c=s[p];
      if(c=='/'){ p++; return new Ten{S=Tu()}; }
      if(c=='<'&&p+1<s.Length&&s[p+1]=='<'){ p+=2; var d=new Dictionary<string,object>(); while(true){ Bo(); if(p+1<s.Length&&s[p]=='>'&&s[p+1]=='>'){ p+=2; return d; } var k=Gt() as Ten; if(k==null) throw new InvalidDataException("PDF sai cấu trúc"); d[k.S]=Gt(); } }
      if(c=='['){ p++; var l=new List<object>(); while(true){ Bo(); if(p<s.Length&&s[p]==']'){ p++; return l; } l.Add(Gt()); } }
      if(c=='('){ int a=p,n=0; do{ if(s[p]=='\\') p++; else if(s[p]=='(') n++; else if(s[p]==')') n--; p++; } while(n>0&&p<s.Length); return new Tho{S=s.Substring(a,p-a)}; }
      if(c=='<'){ int a=p; p=s.IndexOf('>',p)+1; if(p==0) throw new InvalidDataException("PDF sai cấu trúc"); return new Tho{S=s.Substring(a,p-a)}; }
      string t=Tu(); if(t==""){ p++; return new Tho{S="null"}; } int n1,n2; if(So(t,out n1)){ int q=p; Bo(); if(So(Tu(),out n2)){ Bo(); if(p<s.Length&&s[p]=='R'&&(p+1>=s.Length||W(s[p+1])||G(s[p+1]))){ p++; return new Ref{N=n1}; } } p=q; } return new Tho{S=t}; }
    void Quet(){ p=0; while(true){ int i=s.IndexOf("obj",p,StringComparison.Ordinal); if(i<0) break; int a=i-1; while(a>=0&&W(s[a])) a--; int e2=a; while(a>=0&&char.IsDigit(s[a])) a--; int g0=a+1; while(a>=0&&W(s[a])) a--; int e1=a; while(a>=0&&char.IsDigit(s[a])) a--; int n; if(e2<g0||e1<a+1||!So(s.Substring(a+1,e1-a),out n)){ p=i+3; continue; }
        p=i+3; object v; try{ v=Gt(); }catch(InvalidDataException){ p=i+3; continue; } int q=p; Bo(); var d=v as Dictionary<string,object>;
        if(d!=null&&string.CompareOrdinal(s,p,"stream",0,6)==0){ p+=6; if(p<s.Length&&s[p]=='\r') p++; if(p<s.Length&&s[p]=='\n') p++; int len=-1; object lo; if(d.TryGetValue("Length",out lo)){ var t=lo as Tho; if(t!=null) int.TryParse(t.S,out len); } int end=-1; if(len>=0&&p+len<=s.Length){ int z=p+len; while(z<s.Length&&W(s[z])) z++; if(string.CompareOrdinal(s,z,"endstream",0,9)==0) end=p+len; } if(end<0){ end=s.IndexOf("endstream",p,StringComparison.Ordinal); if(end<0) end=s.Length; else { if(end>p&&s[end-1]=='\n') end--; if(end>p&&s[end-1]=='\r') end--; } } var bb=new byte[end-p]; Buffer.BlockCopy(b,p,bb,0,bb.Length); p=end; var dg=new Dong{D=d,B=bb}; O[n]=dg; } else { p=q; O[n]=v; } }
      if(s.IndexOf("/Encrypt",StringComparison.Ordinal)>=0) throw new InvalidDataException("file PDF có mật khẩu");
    }
    // object stream: noi dung la nhieu object lien nhau
    Doc(string noi){ s=noi; b=null; }
    public static byte[] Mo(Dong d){ if(!La(d.D,"Filter","FlateDecode")) return d.B; using(var i=new MemoryStream(d.B,2,d.B.Length-2)) using(var z=new DeflateStream(i,CompressionMode.Decompress)) using(var o=new MemoryStream()){ z.CopyTo(o); return o.ToArray(); } }
    public void MoObjStm(){ foreach(var kv in O.Where(x=>x.Value is Dong&&La(((Dong)x.Value).D,"Type","ObjStm")).ToList()){ var dg=(Dong)kv.Value; int n=I(dg.D,"N"),f=I(dg.D,"First"); var x=new Doc(L1.GetString(Mo(dg))); var h=new List<int[]>(); for(int k=0;k<n;k++){ x.Bo(); int a,c; So(x.Tu(),out a); x.Bo(); So(x.Tu(),out c); h.Add(new[]{a,c}); } foreach(var q in h){ x.p=f+q[1]; if(!O.ContainsKey(q[0])) O[q[0]]=x.Gt(); } } }
    int I(Dictionary<string,object> d,string k){ object o; int n=0; if(d.TryGetValue(k,out o)){ var t=Tim(o) as Tho; if(t!=null) int.TryParse(t.S,out n); } return n; }
    public static bool La(Dictionary<string,object> d,string k,string v){ object o; if(!d.TryGetValue(k,out o)) return false; var l=o as List<object>; if(l!=null&&l.Count==1) o=l[0]; var t=o as Ten; return t!=null&&t.S==v; }
    public object Tim(object o){ int n=0; while(o is Ref&&n++<50){ object v; if(!O.TryGetValue(((Ref)o).N,out v)) return null; o=v; } return o; }
    public Dictionary<string,object> Catalog(){ return O.Values.OfType<Dictionary<string,object>>().LastOrDefault(d=>La(d,"Type","Catalog")); }
    public List<Dictionary<string,object>> Trang(){ var r=new List<Dictionary<string,object>>(); var c=Catalog(); object g; if(c==null||!c.TryGetValue("Pages",out g)) throw new InvalidDataException("PDF không có trang"); Di(g,new Dictionary<string,object>(),r,0); return r; }
    void Di(object o,Dictionary<string,object> cha,List<Dictionary<string,object>> r,int sau){ var d=Tim(o) as Dictionary<string,object>; if(d==null||sau>60) return; var m=new Dictionary<string,object>(cha); foreach(var k in new[]{"Resources","MediaBox","CropBox","Rotate"}) if(d.ContainsKey(k)) m[k]=d[k]; object kids; if(d.TryGetValue("Kids",out kids)){ var l=Tim(kids) as List<object>; if(l!=null) foreach(var x in l) Di(x,m,r,sau+1); return; } var t=new Dictionary<string,object>(d); foreach(var kv in m) t[kv.Key]=kv.Value; r.Add(t); }
    public double[] Hop(object o){ var l=Tim(o) as List<object>; if(l==null||l.Count!=4) return null; var v=l.Select(x=>{ double z=0; var t=Tim(x) as Tho; if(t!=null) double.TryParse(t.S,NumberStyles.Float,CultureInfo.InvariantCulture,out z); return z; }).ToArray(); return new[]{Math.Min(v[0],v[2]),Math.Min(v[1],v[3]),Math.Max(v[0],v[2]),Math.Max(v[1],v[3])}; }
  }
  // ---- ghi
  MemoryStream o=new MemoryStream(); List<long> vt=new List<long>(); List<int> tr=new List<int>();
  int Moi(){ vt.Add(0); return vt.Count; } void W(string s){ var x=L1.GetBytes(s); o.Write(x,0,x.Length); } static string N(double d){ return d.ToString("0.####",CultureInfo.InvariantCulture); }
  void Bat(int n){ vt[n-1]=o.Position; W(n+" 0 obj\n"); }
  PdfGop(){ W("%PDF-1.5\n%\u00e2\u00e3\u00cf\u00d3\n"); Moi(); Moi(); } // 1 Catalog, 2 Pages
  void Viet(object v,Doc d,Dictionary<int,int> map,Queue<int> cho,StringBuilder sb){
    if(v==null){ sb.Append("null"); return; } var r=v as Ref; if(r!=null){ if(!d.O.ContainsKey(r.N)){ sb.Append("null"); return; } int m; if(!map.TryGetValue(r.N,out m)){ m=map[r.N]=Moi(); cho.Enqueue(r.N); } sb.Append(m+" 0 R"); return; }
    var t=v as Ten; if(t!=null){ sb.Append("/"+t.S); return; } var th=v as Tho; if(th!=null){ sb.Append(th.S); return; } var l=v as List<object>; if(l!=null){ sb.Append("["); foreach(var x in l){ Viet(x,d,map,cho,sb); sb.Append(" "); } sb.Append("]"); return; }
    var q=v as Dictionary<string,object>; if(q!=null){ sb.Append("<<"); foreach(var kv in q){ sb.Append("/"+kv.Key+" "); Viet(kv.Value,d,map,cho,sb); sb.Append("\n"); } sb.Append(">>"); } }
  void Khoi(int n,object v,Doc d,Dictionary<int,int> map,Queue<int> cho){ var sb=new StringBuilder(); var dg=v as Dong; if(dg!=null){ var q=new Dictionary<string,object>(dg.D); q["Length"]=new Tho{S=dg.B.Length.ToString()}; Viet(q,d,map,cho,sb); Bat(n); W(sb+"\nstream\n"); o.Write(dg.B,0,dg.B.Length); W("\nendstream\nendobj\n"); } else { Viet(v,d,map,cho,sb); Bat(n); W(sb+"\nendobj\n"); } }
  int Lenh(string s){ int n=Moi(); Bat(n); W("<</Length "+s.Length+">>\nstream\n"+s+"\nendstream\nendobj\n"); return n; }
  // kho: {canh ngan, canh dai} mm, null = giu nguyen
  void Them(byte[] f,double[] kho){ var d=new Doc(f); d.MoObjStm(); var map=new Dictionary<int,int>(); var cho=new Queue<int>(); foreach(var p in d.Trang()){
      foreach(var k in new[]{"Parent","B","StructParents","Thumb","Metadata","PieceInfo","LastModified"}) p.Remove(k); object x; var h=p.TryGetValue("CropBox",out x)?d.Hop(x):null; if(h==null) h=p.TryGetValue("MediaBox",out x)?d.Hop(x):null; if(h==null||h[2]-h[0]<1||h[3]-h[1]<1) h=new[]{0,0,595.28,841.89};
      double w=h[2]-h[0],c=h[3]-h[1]; string truoc=null,sau=null; if(kho!=null){ double mm=72/25.4,W1=(w>c?kho[1]:kho[0])*mm,H1=(w>c?kho[0]:kho[1])*mm,s=Math.Min(W1/w,H1/c); if(Math.Abs(W1-w)>1||Math.Abs(H1-c)>1){ truoc="q "+N(s)+" 0 0 "+N(s)+" "+N((W1-w*s)/2-h[0]*s)+" "+N((H1-c*s)/2-h[1]*s)+" cm\n"; sau="\nQ"; h=new[]{0,0,W1,H1}; p.Remove("Annots"); } }
      foreach(var k in new[]{"CropBox","BleedBox","TrimBox","ArtBox"}) p.Remove(k); p["MediaBox"]=new Tho{S="["+string.Join(" ",h.Select(N).ToArray())+"]"}; p["Parent"]=new Tho{S="2 0 R"};
      if(truoc!=null&&p.TryGetValue("Contents",out x)){ int a=Lenh(truoc),b=Lenh(sau); var l=new List<object>{new Tho{S=a+" 0 R"}}; var cu=d.Tim(x) as List<object>; if(cu!=null) l.AddRange(cu); else l.Add(x); l.Add(new Tho{S=b+" 0 R"}); p["Contents"]=l; }
      int n=Moi(); tr.Add(n); Khoi(n,p,d,map,cho); while(cho.Count>0){ int q=cho.Dequeue(); Khoi(map[q],d.O[q],d,map,cho); } } }
  static string Hex(string s){ return "<FEFF"+string.Concat(Encoding.BigEndianUnicode.GetBytes(s).Select(b=>b.ToString("X2")).ToArray())+">"; }
  // muc luc dang cay: ten, bac, trang
  int MucLuc(List<KeyValuePair<string,int>> t,List<int> tg){
    int g=Moi(), n=t.Count; var id=new int[n]; var cha=new int[n]; var ng=new List<int>(); for(int i=0;i<n;i++){ id[i]=Moi(); while(ng.Count>0&&t[ng[ng.Count-1]].Value>=t[i].Value) ng.RemoveAt(ng.Count-1); cha[i]=ng.Count==0?-1:ng[ng.Count-1]; ng.Add(i); }
    Func<int,List<int>> con=c=>Enumerable.Range(0,n).Where(i=>cha[i]==c).ToList(); Func<List<int>,string> dc=k=>k.Count==0?"":"/First "+id[k[0]]+" 0 R/Last "+id[k[k.Count-1]]+" 0 R/Count "+k.Count;
    var go=con(-1); Bat(g); W("<</Type/Outlines"+dc(go)+">>\nendobj\n"); for(int c=-1;c<n;c++){ var k=con(c); for(int j=0;j<k.Count;j++){ int i=k[j]; var kc=con(i); Bat(id[i]); W("<</Title "+Hex(t[i].Key)+"/Parent "+(c<0?g:id[c])+" 0 R"+(j>0?"/Prev "+id[k[j-1]]+" 0 R":"")+(j<k.Count-1?"/Next "+id[k[j+1]]+" 0 R":"")+dc(kc).Replace("/Count ","/Count -")+"/Dest["+tr[tg[i]]+" 0 R/Fit]>>\nendobj\n"); } } return g; }
  int ml;
  byte[] Xong(){ Bat(1); W("<</Type/Catalog/Pages 2 0 R"+(ml>0?"/Outlines "+ml+" 0 R/PageMode/UseOutlines":"")+">>\nendobj\n"); Bat(2); W("<</Type/Pages/Count "+tr.Count+"/Kids["+string.Join(" ",tr.Select(x=>x+" 0 R").ToArray())+"]>>\nendobj\n"); long x0=o.Position; W("xref\n0 "+(vt.Count+1)+"\n0000000000 65535 f \n"); foreach(var v in vt) W(v.ToString("0000000000")+" 00000 n \n"); W("trailer\n<</Size "+(vt.Count+1)+"/Root 1 0 R>>\nstartxref\n"+x0+"\n%%EOF\n"); return o.ToArray(); }
  // Trong PDF co net nao mang mau that (khong phai den, xam, trang) khong
  public static bool CoMau(byte[] f){ var d=new Doc(f); d.MoObjStm(); foreach(var g in d.O.Values.OfType<Dong>()){ if(Doc.La(g.D,"Subtype","Image")||Doc.La(g.D,"Type","XRef")||Doc.La(g.D,"Type","ObjStm")||g.D.ContainsKey("Length1")) continue; string s; try{ s=L1.GetString(Doc.Mo(g)); }catch(Exception){ return true; } foreach(System.Text.RegularExpressions.Match m in System.Text.RegularExpressions.Regex.Matches(s,@"(?<![\d.])(\d*\.?\d+)\s+(\d*\.?\d+)\s+(\d*\.?\d+)\s+(?:\d*\.?\d+\s+k|\d*\.?\d+\s+K|rg|RG|sc|SC|scn|SCN)\b")){ var v=Enumerable.Range(1,3).Select(i=>double.Parse(m.Groups[i].Value,NumberStyles.Float,CultureInfo.InvariantCulture)).ToArray(); if(v.Max()-v.Min()>.05) return true; } } return false; }
  public static byte[] Gop(IEnumerable<KeyValuePair<string,double[]>> f,List<KeyValuePair<string,int>> muc=null){ var g=new PdfGop(); var tg=new List<int>(); foreach(var x in f) try{ tg.Add(g.tr.Count); g.Them(File.ReadAllBytes(x.Key),x.Value); }catch(InvalidDataException e){ throw new InvalidDataException(Path.GetFileName(x.Key)+": "+e.Message); } if(g.tr.Count==0) throw new InvalidDataException("không có trang nào"); if(muc!=null&&muc.Count>1&&muc.Count==tg.Count&&tg.All(i=>i<g.tr.Count)) g.ml=g.MucLuc(muc,tg); return g.Xong(); }
}
