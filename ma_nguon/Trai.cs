using System; using System.Collections.Generic; using System.Globalization; using System.IO; using System.Linq; using System.Text;
// Trai kim loai tam tu file STEP ra DXF 1:1. Chi nhan tam phang va goc uon tru; gap thu khac thi bao ly do, khong doan.
// Nang: chi tiet dung la tam mong nhung chua trai duoc, nguoi dung can xem lai
public class TraiLoi : Exception { public bool Nang; public TraiLoi(string s):base(s){} }
public struct V3 { public double X,Y,Z; public V3(double x,double y,double z){X=x;Y=y;Z=z;}
  public static V3 operator+(V3 a,V3 b){return new V3(a.X+b.X,a.Y+b.Y,a.Z+b.Z);} public static V3 operator-(V3 a,V3 b){return new V3(a.X-b.X,a.Y-b.Y,a.Z-b.Z);} public static V3 operator*(V3 a,double k){return new V3(a.X*k,a.Y*k,a.Z*k);}
  public double Dot(V3 b){return X*b.X+Y*b.Y+Z*b.Z;} public V3 Cross(V3 b){return new V3(Y*b.Z-Z*b.Y,Z*b.X-X*b.Z,X*b.Y-Y*b.X);} public double Len{get{return Math.Sqrt(Dot(this));}} public V3 Unit(){double l=Len; return l<1e-12?this:this*(1/l);} }
public struct V2 { public double X,Y; public V2(double x,double y){X=x;Y=y;} public static V2 operator+(V2 a,V2 b){return new V2(a.X+b.X,a.Y+b.Y);} public static V2 operator-(V2 a,V2 b){return new V2(a.X-b.X,a.Y-b.Y);} public static V2 operator*(V2 a,double k){return new V2(a.X*k,a.Y*k);} public double Dot(V2 b){return X*b.X+Y*b.Y;} public double Cross(V2 b){return X*b.Y-Y*b.X;} public double Len{get{return Math.Sqrt(X*X+Y*Y);}} }
// Mot doan bien dang phang: L = doan thang, A = cung, C = duong tron, P = da tuyen
public class Doan { public char K; public List<V2> P=new List<V2>(); public V2 O; public double R; public V3 O3, Z3; public Ren1 Ren; public V2 A{get{return P[0];}} public V2 B{get{return P[P.Count-1];}} }
public class HinhTrai { public double Day, Dai, Rong, DienTich, Dt50; public int Uon; public List<Doan> Cat=new List<Doan>(), DuongUon=new List<Doan>(); public string Chu="", Lo=""; }
class Ref { public int I; }
class Ent { public string N; public List<object> A; }
class Step {
  string s; int p; public Dictionary<int,List<Ent>> E=new Dictionary<int,List<Ent>>(); public double Mm=1;
  public Step(string text){
    var sb=new StringBuilder(); bool q=false; for(int i=0;i<text.Length;i++){ char c=text[i]; if(c=='\''){ q=!q; sb.Append(c); } else if(!q&&c=='/'&&i+1<text.Length&&text[i+1]=='*'){ int j=text.IndexOf("*/",i+2); if(j<0) break; i=j+1; } else if(q||!char.IsWhiteSpace(c)) sb.Append(c); } s=sb.ToString();
    int d=s.IndexOf("DATA;"); if(d<0) throw new TraiLoi("file STEP không đọc được"); p=d+5;
    while(p<s.Length&&s[p]=='#'){ p++; int id=(int)Num(); p++; var l=new List<Ent>(); if(s[p]=='('){ p++; while(s[p]!=')') l.Add(One()); p++; } else l.Add(One()); if(s[p]!=';') throw new TraiLoi("file STEP không đọc được"); p++; E[id]=l; }
    foreach(var l in E.Values) if(l.Any(x=>x.N=="LENGTH_UNIT")){ var si=l.FirstOrDefault(x=>x.N=="SI_UNIT"); if(si!=null){ string pre=si.A[0] as string; Mm=pre==".MILLI."?1:pre==".CENTI."?10:pre==".MICRO."?0.001:1000; } else { var cv=l.FirstOrDefault(x=>x.N=="CONVERSION_BASED_UNIT"); if(cv!=null&&(cv.A[0]+"").ToUpperInvariant().Contains("INCH")) Mm=25.4; else throw new TraiLoi("đơn vị trong file STEP lạ"); } break; }
  }
  Ent One(){ int a=p; while(s[p]!='(') p++; var e=new Ent{N=s.Substring(a,p-a)}; e.A=Arr(); return e; }
  double Num(){ int a=p; while(p<s.Length&&("+-.0123456789Ee".IndexOf(s[p])>=0)) p++; return double.Parse(s.Substring(a,p-a),CultureInfo.InvariantCulture); }
  List<object> Arr(){ var l=new List<object>(); p++; while(s[p]!=')'){ if(s[p]==','){ p++; continue; } l.Add(Val()); } p++; return l; }
  object Val(){ char c=s[p]; if(c=='(') return Arr(); if(c=='#'){ p++; return new Ref{I=(int)Num()}; } if(c=='\''){ int a=++p; while(true){ if(s[p]=='\''){ if(s[p+1]=='\''){ p+=2; continue; } break; } p++; } string t=s.Substring(a,p-a); p++; return "'"+t; } if(c=='$'||c=='*'){ p++; return null; } if(c=='.'&&char.IsLetter(s[p+1])){ int a=p; p=s.IndexOf('.',p+1)+1; return s.Substring(a,p-a); } if(char.IsLetter(c)||c=='"'){ int a=p; while(s[p]!='('&&s[p]!=','&&s[p]!=')') p++; return s[p]=='('?(object)Arr():s.Substring(a,p-a); } return Num(); }
  public List<Ent> Get(object r){ List<Ent> l; if(!(r is Ref)||!E.TryGetValue(((Ref)r).I,out l)) throw new TraiLoi("file STEP thiếu dữ liệu"); return l; }
  public Ent G(object r){ return Get(r)[0]; }
  public V3 Pt(object r){ var a=(List<object>)G(r).A[1]; return new V3((double)a[0],(double)a[1],(double)a[2])*Mm; }
  public V3 Dir(object r){ var a=(List<object>)G(r).A[1]; return new V3((double)a[0],(double)a[1],(double)a[2]).Unit(); }
  public void Ax(object r,out V3 o,out V3 z,out V3 x){ var a=G(r).A; o=Pt(a[1]); z=a.Count>2&&a[2]!=null?Dir(a[2]):new V3(0,0,1); x=a.Count>3&&a[3]!=null?Dir(a[3]):Math.Abs(z.X)<0.9?new V3(1,0,0):new V3(0,1,0); x=(x-z*x.Dot(z)).Unit(); }
}
class Canh { public int Id; public V3 A,B; public char K; public V3 O,Z,X; public double R1,R2; public List<V3> P=new List<V3>(); public List<MTam> F=new List<MTam>(); public bool Kin; }
class MTam { public int Id; public char K; public V3 O,Z,X,N; public double R,Dt; public bool Loi; public List<List<Canh>> L=new List<List<Canh>>(); public bool Dat; public double C,S,Tx,Ty,Rn,R50,T0; public string La="";
  public V3 Nor(V3 p){ if(K=='P') return N; var d=p-O; d=(d-Z*d.Dot(Z)).Unit(); return Loi?d:d*-1; }
  // toa do phang rieng cua mat, nhin tu phia ngoai vat lieu
  public V2 Loc(V3 p){ var d=p-O; if(K=='P') return new V2(d.Dot(X),d.Dot(N.Cross(X))); double t=Goc(p)-T0; while(t<0) t+=2*Math.PI; while(t>=2*Math.PI) t-=2*Math.PI; if(t>2*Math.PI-1e-7) t=0; return new V2((Loi?t:-t)*Rn,d.Dot(Z)); }
  public double Goc(V3 p){ var d=p-O; return Math.Atan2(d.Dot(Z.Cross(X)),d.Dot(X)); }
  public V2 Map(V3 p){ return Tx2(Loc(p)); } public V2 Tx2(V2 q){ return new V2(C*q.X-S*q.Y+Tx,S*q.X+C*q.Y+Ty); }
}
public static class Trai {
  static readonly CultureInfo Ci=CultureInfo.InvariantCulture;
  static bool T(object o){ return (o as string)!=".F."; }
  static Canh Edge(Step s,int id){
    var a=s.G(new Ref{I=id}).A; var e=new Canh{Id=id,A=s.Pt(s.G(a[1]).A[1]),B=s.Pt(s.G(a[2]).A[1])}; bool same=T(a[4]); var c=s.Get(a[3]);
    for(int g=0;g<4;g++){ if(c[0].N=="SURFACE_CURVE"||c[0].N=="SEAM_CURVE"||c[0].N=="INTERSECTION_CURVE"){ c=s.Get(c[0].A[1]); } else if(c[0].N=="TRIMMED_CURVE"){ if(!T(c[0].A[4])) same=!same; c=s.Get(c[0].A[1]); } }
    e.Kin=((Ref)a[1]).I==((Ref)a[2]).I||(e.A-e.B).Len<1e-6; string n=c[0].N;
    if(n=="LINE"){ e.K='L'; e.P.Add(e.A); e.P.Add(e.B); return e; }
    if(n=="CIRCLE"||n=="ELLIPSE"){ e.K=n=="CIRCLE"?'C':'E'; s.Ax(c[0].A[1],out e.O,out e.Z,out e.X); e.R1=(double)c[0].A[2]*s.Mm; e.R2=n=="CIRCLE"?e.R1:(double)c[0].A[3]*s.Mm; var y=e.Z.Cross(e.X); Func<V3,double> ang=q=>{ var d=q-e.O; return Math.Atan2(d.Dot(y)/e.R2,d.Dot(e.X)/e.R1); };
      double t1=ang(e.A),t2=e.Kin?t1+(same?2:-2)*Math.PI:ang(e.B); if(!e.Kin){ if(same){ while(t2<=t1+1e-9) t2+=2*Math.PI; } else while(t2>=t1-1e-9) t2-=2*Math.PI; } int m=Math.Max(8,(int)Math.Ceiling(Math.Abs(t2-t1)/(Math.PI/90))); for(int i=0;i<=m;i++){ double t=t1+(t2-t1)*i/m; e.P.Add(e.O+e.X*(e.R1*Math.Cos(t))+y*(e.R2*Math.Sin(t))); } e.P[0]=e.A; e.P[m]=e.B; return e; }
    var bs=c.FirstOrDefault(x=>x.N=="B_SPLINE_CURVE_WITH_KNOTS"); if(bs==null) throw new TraiLoi("có đường cong lạ ("+n+")"); e.K='S'; var ba=c.FirstOrDefault(x=>x.N=="B_SPLINE_CURVE"); int deg; List<object> cp; int k0; if(ba!=null){ deg=(int)(double)ba.A[0]; cp=(List<object>)ba.A[1]; k0=0; } else { deg=(int)(double)bs.A[1]; cp=(List<object>)bs.A[2]; k0=6; }
    var mu=((List<object>)bs.A[k0]).Select(x=>(int)(double)x).ToList(); var kn=((List<object>)bs.A[k0+1]).Select(x=>(double)x).ToList(); var U=new List<double>(); for(int i=0;i<mu.Count;i++) for(int j=0;j<mu[i];j++) U.Add(kn[i]); var P=cp.Select(x=>s.Pt(x)).ToList(); var ra=c.FirstOrDefault(x=>x.N=="RATIONAL_B_SPLINE_CURVE"); var W=ra==null?P.Select(x=>1.0).ToList():((List<object>)ra.A[0]).Select(x=>(double)x).ToList(); if(U.Count!=P.Count+deg+1) throw new TraiLoi("đường spline lạ");
    var sm=new List<V3>(); double u0=U[deg],u1=U[P.Count]; int M=Math.Max(200,40*(P.Count-deg)); for(int i=0;i<=M;i++) sm.Add(Bor(P,W,U,deg,u0+(u1-u0)*i/M));
    if(!same) sm.Reverse(); if(!e.Kin){ int ia=0,ib=M; double da=1e99,db=1e99; for(int i=0;i<=M;i++){ double x=(sm[i]-e.A).Len; if(x<da-1e-9){ da=x; ia=i; } x=(sm[i]-e.B).Len; if(x<=db+1e-9){ db=x; ib=i; } } if(ia<ib) sm=sm.GetRange(ia,ib-ia+1); else if((sm[0]-sm[M]).Len<1e-6&&ia>ib) sm=sm.GetRange(ia,M-ia).Concat(sm.GetRange(0,ib+1)).ToList(); else throw new TraiLoi("đường spline lạ"); }
    sm[0]=e.A; sm[sm.Count-1]=e.B; e.P=sm; return e;
  }
  static V3 Bor(List<V3> P,List<double> W,List<double> U,int d,double u){ int k=d; while(k<P.Count-1&&u>=U[k+1]) k++; var q=new V3[d+1]; var w=new double[d+1]; for(int j=0;j<=d;j++){ w[j]=W[j+k-d]; q[j]=P[j+k-d]*w[j]; } for(int r=1;r<=d;r++) for(int j=d;j>=r;j--){ double den=U[j+1+k-r]-U[j+k-d], a=den<1e-14?0:(u-U[j+k-d])/den; q[j]=q[j-1]*(1-a)+q[j]*a; w[j]=w[j-1]*(1-a)+w[j]*a; } return q[d]*(1/w[d]); }
  static double Shoe(List<V2> p){ double a=0; for(int i=0;i<p.Count;i++) a+=p[i].Cross(p[(i+1)%p.Count]); return a/2; }
  // Dien tich mat phang theo dien tich vecto cua cac vong
  static double PlaneArea(MTam f,List<List<List<V3>>> loops){ V3 t=new V3(); foreach(var l in loops) foreach(var e in l) for(int i=0;i+1<e.Count;i++) t=t+(e[i]-f.O).Cross(e[i+1]-f.O); return Math.Abs(t.Dot(f.N))/2; }
  static Dictionary<MTam,List<List<List<V3>>>> ori;
  static List<MTam> Read(Step s){
    var sh=s.E.Where(e=>e.Value.Any(x=>x.N=="CLOSED_SHELL"||x.N=="OPEN_SHELL")).ToList(); if(sh.Count==0) throw new TraiLoi("file STEP không có khối đặc"); if(sh.Count>1) throw new TraiLoi("có "+sh.Count+" khối rời, không phải một tấm");
    var es=new Dictionary<int,Canh>(); var fs=new List<MTam>(); ori=new Dictionary<MTam,List<List<List<V3>>>>();
    foreach(var fr in (List<object>)sh[0].Value[0].A[1]){ var f=s.G(fr); if(f.N=="ORIENTED_FACE") f=s.G(f.A[f.A.Count-2]); var m=new MTam{Id=((Ref)fr).I}; bool sense=T(f.A[3]); var su=s.Get(f.A[2]); string n=su[0].N;
      if(n=="PLANE"){ m.K='P'; s.Ax(su[0].A[1],out m.O,out m.Z,out m.X); m.N=sense?m.Z:m.Z*-1; } else if(n=="CYLINDRICAL_SURFACE"){ m.K='T'; s.Ax(su[0].A[1],out m.O,out m.Z,out m.X); m.R=(double)su[0].A[2]*s.Mm; m.Loi=sense; } else m.K='?';
      var lo=new List<List<List<V3>>>(); foreach(var br in (List<object>)f.A[1]){ var b=s.G(br); var lp=s.G(b.A[1]); if(lp.N!="EDGE_LOOP") continue; var cs=new List<Canh>(); var ps=new List<List<V3>>(); foreach(var oe in (List<object>)lp.A[1]){ var o=s.G(oe).A; int id=((Ref)o[3]).I; Canh e; if(!es.TryGetValue(id,out e)) es[id]=e=Edge(s,id); e.F.Add(m); cs.Add(e); var q=T(o[4])?e.P.ToList():Enumerable.Reverse(e.P).ToList(); ps.Add(q); } m.L.Add(cs); if(!T(b.A[2])){ ps.Reverse(); ps=ps.Select(x=>Enumerable.Reverse(x).ToList()).ToList(); } lo.Add(ps); }
      ori[m]=lo; if(m.K=='P') m.Dt=PlaneArea(m,lo); fs.Add(m); }
    return fs;
  }
  // The tich theo dinh ly Gauss, chi khi moi mat la phang hoac tru; NaN neu co mat khac
  static double TheTich(List<MTam> fs){ double v=0; foreach(var f in fs){ if(f.K=='?') return double.NaN; if(f.K=='P'){ v+=f.O.Dot(f.N)*f.Dt; continue; }
      var y=f.Z.Cross(f.X); double a=f.O.Dot(f.X),b=f.O.Dot(y),sg=f.Loi?1:-1,t=0,ar=0; foreach(var lp in ori[f]){ bool first=true; double th=0,z=0; foreach(var e in lp) foreach(var p in e){ double g=f.Goc(p),h=(p-f.O).Dot(f.Z); if(first){ th=g; z=h; first=false; continue; } g-=2*Math.PI*Math.Round((g-th)/(2*Math.PI)); double m=(th+g)/2,dz=h-z; t+=(a*Math.Sin(m)-b*Math.Cos(m)+f.R*m)*dz; ar+=m*dz; th=g; z=h; }
        } // vong kin quanh truc (lo tron khong co duong noi) thi tich phan theo z bi mat: bao khong tinh duoc
      if(f.L.Count>1&&f.L.All(l=>l.All(e=>e.K=='C'))) return double.NaN; v+=sg*(ar<0?-1:1)*t*f.R; } return v/3; }
  static bool Tiep(Canh e,MTam a,MTam b){ if(a==b||a.K=='?'||b.K=='?') return false; var p=e.P[e.P.Count/2]; if(e.K=='L') p=(e.A+e.B)*0.5; return a.Nor(p).Dot(b.Nor(p))>0.9995; }
  static List<MTam> Loang(MTam f0,string la){ var o=new List<MTam>{f0}; f0.La=la; for(int i=0;i<o.Count;i++) foreach(var e in o[i].L.SelectMany(x=>x)) foreach(var g in e.F) if(g!=o[i]&&g.La==""&&Tiep(e,o[i],g)){ g.La=la; o.Add(g); } return o; }
  static bool CungMat(MTam a,MTam b){ return a.K==b.K&&(a.K=='T'?DongTruc(a,b)&&Math.Abs(a.R-b.R)<0.001&&a.Loi==b.Loi:a.K=='P'&&a.N.Dot(b.N)>0.99999&&Math.Abs((b.O-a.O).Dot(a.N))<0.001); }
  static bool DongTruc(MTam a,MTam b){ return Math.Abs(a.Z.Dot(b.Z))>0.99999&&(b.O-a.O-a.Z*(b.O-a.O).Dot(a.Z)).Len<0.01; }
  // k(day) tra ve he so K, hoac NaN neu bang chua co
  public static HinhTrai Doc(string step,double dayMax,Func<double,double> k){ bool mong=false; try{ return Doc(step,dayMax,k,ref mong); }catch(TraiLoi e){ e.Nang=mong||e.Message.Contains("STEP")||e.Message.Contains("lạ"); throw; }catch(Exception e){ throw new TraiLoi("không trải được: "+e.Message){Nang=true}; } }
  static HinhTrai Doc(string step,double dayMax,Func<double,double> k,ref bool mong){
    List<MTam> fs; try{ fs=Read(new Step(step)); }catch(TraiLoi){ throw; }catch(Exception e){ throw new TraiLoi("file STEP lạ: "+e.Message); }
    var f0=fs.Where(f=>f.K=='P').OrderByDescending(f=>f.Dt).FirstOrDefault(); if(f0==null) throw new TraiLoi("không có mặt phẳng nào");
    var op=fs.Where(f=>f.K=='P'&&f!=f0&&f.N.Dot(f0.N)<-0.99999&&f.Dt>=f0.Dt*0.4&&Math.Abs((f.O-f0.O).Dot(f0.N))>0.05).OrderBy(f=>Math.Abs((f.O-f0.O).Dot(f0.N))).FirstOrDefault(); if(op==null) throw new TraiLoi("không phải tấm (không có hai mặt song song)");
    double day=Math.Abs((op.O-f0.O).Dot(f0.N)); if(day>dayMax+1e-6) throw new TraiLoi("dày "+day.ToString("0.##",Ci)+" mm, quá giới hạn tấm"); mong=true;
    var a=Loang(f0,"A"); if(a.Contains(op)) throw new TraiLoi("mép bo tròn hoặc tiết diện kín, không trải được"); var b=Loang(op,"B");
    if(a.Concat(b).Any(f=>f.K=='P'&&!f0.Equals(f)&&f.Dt<1e-6)) throw new TraiLoi("có mặt suy biến");
    // thanh ben co the bi chia lop theo be day: di theo cac mat ke nhau cung be mat, ca nhom phai cham du hai mat tam
    int kep=0; foreach(var f in fs) if(f.La==""){ var nh=new List<MTam>{f}; bool ca=false,cb=false; for(int i=0;i<nh.Count;i++) foreach(var x in nh[i].L.SelectMany(y=>y).SelectMany(e=>e.F)){ if(x.La=="A") ca=true; else if(x.La=="B") cb=true; else if(!nh.Contains(x)&&CungMat(nh[i],x)) nh.Add(x); } if(!ca||!cb) kep++; }
    var ta=a.Where(f=>f.K=='T').ToList(); var tb=b.Where(f=>f.K=='T').ToList(); double kk=0; if(ta.Count+tb.Count>0){ if(ta.Count==0||tb.Count==0) throw new TraiLoi("góc bo chỉ có một phía, không phải góc uốn"); }
    foreach(var x in new[]{new{P=ta,Q=tb},new{P=tb,Q=ta}}) foreach(var f in x.P){ var g=x.Q.FirstOrDefault(y=>DongTruc(f,y)&&Math.Abs(Math.Abs(f.R-y.R)-day)<0.02); if(g==null) throw new TraiLoi("góc bo R"+f.R.ToString("0.##",Ci)+" không đều chiều dày, không phải góc uốn"); f.Rn=Math.Min(f.R,g.R); f.R50=f.Rn+day/2; }
    if(ta.Count>0){ kk=k(day); if(double.IsNaN(kk)) throw new TraiLoi("chưa có hệ số K (tấm dày "+day.ToString("0.##",Ci)+" mm)"); foreach(var f in ta.Concat(tb)) f.Rn+=kk*day; }
    string wa,wb; var ha=Phang(a,f0,out wa); var hb=Phang(b,op,out wb); var h=hb.DienTich>ha.DienTich*1.00001?hb:ha; double tt=TheTich(fs), lech=double.IsNaN(tt)?0:tt/(day*h.Dt50)-1; if(Math.Abs(lech)>0.15) throw new TraiLoi("thể tích không khớp hình trải: góc uốn nhọn chưa có bán kính, hoặc không phải tấm");
    // khong tinh duoc the tich thi do cap mat song song nam ngoai hai mat tam
    var ngoai=fs.Where(f=>f.K=='P'&&f.La==""&&f.Dt>day*day).Where(f=>{ var n=f.L.SelectMany(x=>x).SelectMany(e=>e.F).ToList(); return !(n.Any(x=>x.La=="A")&&n.Any(x=>x.La=="B")); }).ToList(); if(ngoai.Any(f=>ngoai.Any(g=>g!=f&&f.N.Dot(g.N)<-0.99999&&Math.Abs(Math.Abs((g.O-f.O).Dot(f.N))-day)<0.02))) throw new TraiLoi("còn cánh tấm chưa trải được: góc uốn nhọn chưa có bán kính"); h.Day=Math.Round(day,3);
    var chu=new List<string>(); if(kep>0||Math.Abs(lech)>0.001||Math.Abs(ha.DienTich-hb.DienTich)>Math.Max(0.5,h.DienTich*0.0005)) chu.Add("có vát, hốc, lỗ bậc hoặc lỗ cắt chéo: hãy kiểm tra"); string w=h==ha?wa:wb; if(w!="") chu.Add(w); h.Chu=string.Join("; ",chu.ToArray()); return h;
  }
  static HinhTrai Phang(List<MTam> da,MTam f0,out string warn){
    warn=""; string la=f0.La; foreach(var f in da){ f.Dat=false; if(f.K=='T'){ // chon goc bat dau ngay sau khoang trong lon nhat
        var g=f.L.SelectMany(x=>x).SelectMany(e=>e.P).Select(f.Goc).OrderBy(x=>x).ToList(); double best=g[0]+2*Math.PI-g[g.Count-1]; f.T0=g[0]; for(int i=0;i+1<g.Count;i++) if(g[i+1]-g[i]>best){ best=g[i+1]-g[i]; f.T0=g[i+1]; } if(best<0.05) throw new TraiLoi("ống tròn kín, không trải được"); f.T0-=1e-9; } else f.X=(f.X-f.N*f.X.Dot(f.N)).Unit(); }
    f0.Dat=true; f0.C=1; f0.S=f0.Tx=f0.Ty=0; var q=new Queue<MTam>(); q.Enqueue(f0); var giua=new HashSet<Canh>();
    while(q.Count>0){ var f=q.Dequeue(); foreach(var e in f.L.SelectMany(x=>x)) foreach(var g in e.F){ if(g==f||g.La!=la||!Tiep(e,f,g)) continue; giua.Add(e); if((f.K=='T'||g.K=='T')&&e.K!='L') throw new TraiLoi("góc uốn nối với mặt khác bằng đường cong"); V2 p1=f.Map(e.A),p2=f.Map(e.B); if(e.Kin) throw new TraiLoi("mặt nối nhau bằng vòng kín");
        if(g.Dat){ if((g.Map(e.A)-p1).Len+(g.Map(e.B)-p2).Len>0.02) throw new TraiLoi("tiết diện kín hoặc uốn khép vòng (hộp, ống), không trải được"); continue; }
        V2 a=g.Loc(e.A),b=g.Loc(e.B),u=b-a,v=p2-p1; if(u.Len<1e-6||Math.Abs(u.Len-v.Len)>0.01) throw new TraiLoi("mép nối góc uốn không khớp"); double l=u.Len*v.Len; g.C=u.Dot(v)/l; g.S=u.Cross(v)/l; g.Tx=p1.X-(g.C*a.X-g.S*a.Y); g.Ty=p1.Y-(g.S*a.X+g.C*a.Y); g.Dat=true; q.Enqueue(g); } }
    var h=new HinhTrai(); double sum=0; foreach(var f in da){ if(!f.Dat) throw new TraiLoi("không nối được các mặt"); double t=0; foreach(var lp in ori[f]) foreach(var e in lp){ var m=e.Select(f.Map).ToList(); for(int i=0;i+1<m.Count;i++) t+=m[i].Cross(m[i+1]); } t=Math.Abs(t)/2; sum+=t; h.Dt50+=f.K=='T'?t*f.R50/f.Rn:t; }
    foreach(var f in da) foreach(var e in f.L.SelectMany(x=>x).Distinct()){ if(giua.Contains(e)) continue; if(e.F.Count(x=>x==f)>1) continue; var d=new Doan{K='P',P=e.P.Select(f.Map).ToList()};
      if(e.K=='L'||(f.K=='T'&&e.K=='C'&&Math.Abs(e.Z.Dot(f.Z))>0.99999)){ d.K='L'; d.P=new List<V2>{d.A,d.B}; } else if(f.K=='P'&&e.K=='C'&&Math.Abs(e.Z.Dot(f.N))>0.99999){ d.K=e.Kin?'C':'A'; d.O=f.Map(e.O); d.R=e.R1; d.O3=e.O; d.Z3=e.Z; } if(d.K=='P'||d.K=='A'||d.K=='C'||(d.A-d.B).Len>1e-5) h.Cat.Add(d); }
    // noi thanh vong kin
    var con=h.Cat.ToList(); var vong=new List<List<Doan>>(); while(con.Count>0){ var v=new List<Doan>{con[0]}; con.RemoveAt(0); while((v[v.Count-1].B-v[0].A).Len>0.01){ var end=v[v.Count-1].B; int j=-1; double bd=0.01; bool rev=false; for(int i=0;i<con.Count;i++){ if(con[i].K=='C') continue; double x=(con[i].A-end).Len; if(x<bd){ bd=x; j=i; rev=false; } x=(con[i].B-end).Len; if(x<bd){ bd=x; j=i; rev=true; } } if(j<0) throw new TraiLoi("biên dạng trải bị hở"); var d=con[j]; con.RemoveAt(j); if(rev) d.P.Reverse(); v.Add(d); } vong.Add(v); }
    // lo tron bi chia thanh nhieu cung thi gop lai thanh mot duong tron
    foreach(var v in vong) if(v.Count>1&&v.All(d=>d.K=='A'&&(d.O-v[0].O).Len<0.002&&Math.Abs(d.R-v[0].R)<0.002)){ var c=new Doan{K='C',O=v[0].O,R=v[0].R,O3=v[0].O3,Z3=v[0].Z3,P=v.SelectMany((d,i)=>i==0?d.P:d.P.Skip(1)).ToList()}; v.Clear(); v.Add(c); }
    // gop cac doan thang noi tiep cung phuong
    foreach(var v in vong){ for(int i=0;i<v.Count&&v.Count>3;){ var x=v[i]; var y=v[(i+1)%v.Count]; if(x!=y&&x.K=='L'&&y.K=='L'){ V2 u=x.B-x.A,w=y.B-y.A; if(Math.Abs(u.Cross(w))<1e-4*u.Len&&u.Dot(w)>0){ x.P[1]=y.B; v.Remove(y); if(i>=v.Count) i=v.Count-1; continue; } } i++; } }
    var poly=vong.Select(v=>v.SelectMany(d=>d.P.Take(d.P.Count-1)).ToList()).ToList(); var ar=poly.Select(p=>Math.Abs(Shoe(p))).ToList(); int big=ar.IndexOf(ar.Max()); h.DienTich=2*ar[big]-ar.Sum(); if(Math.Abs(h.DienTich-sum)>Math.Max(0.5,sum*0.001)) throw new TraiLoi("hình trải không khớp diện tích, có thể các cánh chồng lên nhau"); if(Cat(poly[big])) throw new TraiLoi("các cánh trải ra chồng lên nhau"); for(int i=0;i<poly.Count;i++) if(i!=big&&!Trong(poly[i][0],poly[big])) throw new TraiLoi("có lỗ nằm ngoài biên dạng");
    h.Cat=vong.SelectMany(v=>v).ToList();
    // Mot goc uon co the bi chia thanh nhieu mat; dem theo truc
    var truc=new List<MTam>(); foreach(var f in da.Where(x=>x.K=='T')){ if(!truc.Any(x=>DongTruc(x,f))) truc.Add(f); var ps=ori[f].SelectMany(x=>x).SelectMany(x=>x).Select(f.Loc).ToList(); double s0=ps.Min(x=>x.X),s1=ps.Max(x=>x.X),mid=(s0+s1)/2,z0=ps.Min(x=>x.Y),z1=ps.Max(x=>x.Y); h.DuongUon.Add(new Doan{K='L',P=new List<V2>{f.Tx2(new V2(mid,z0)),f.Tx2(new V2(mid,z1))}}); } h.Uon=truc.Count;
    // xoay canh dai nhat nam ngang, dua goc ve 0,0
    var lg=h.Cat.Where(d=>d.K=='L').OrderByDescending(d=>Math.Round((d.B-d.A).Len,3)).FirstOrDefault(); double an=lg==null?0:-Math.Atan2((lg.B-lg.A).Y,(lg.B-lg.A).X), co=Math.Cos(an),si=Math.Sin(an); Func<V2,V2> ro=p=>new V2(co*p.X-si*p.Y,si*p.X+co*p.Y); var all=h.Cat.Concat(h.DuongUon).ToList(); foreach(var d in all){ d.P=d.P.Select(ro).ToList(); d.O=ro(d.O); }
    // bien cua cung tron da lay mau 2 do nen bo sung diem cuc tri
    var ex=new List<V2>(); foreach(var d in h.Cat){ ex.AddRange(d.P); if(d.K=='C') foreach(int i in new[]{-1,1}){ ex.Add(d.O+new V2(i*d.R,0)); ex.Add(d.O+new V2(0,i*d.R)); } if(d.K=='A') foreach(var u in new[]{new V2(1,0),new V2(-1,0),new V2(0,1),new V2(0,-1)}){ var p=d.O+u*d.R; if(d.P.Any(y=>(y-p).Len<d.R*0.0176)) ex.Add(p); } }
    double x0=ex.Min(p=>p.X),y0=ex.Min(p=>p.Y); var mv=new V2(-x0,-y0); h.Dai=ex.Max(p=>p.X)-x0; h.Rong=ex.Max(p=>p.Y)-y0; foreach(var d in all){ d.P=d.P.Select(p=>p+mv).ToList(); d.O=d.O+mv; } return h;
  }
  static bool Trong(V2 p,List<V2> q){ bool c=false; for(int i=0,j=q.Count-1;i<q.Count;j=i++) if((q[i].Y>p.Y)!=(q[j].Y>p.Y)&&p.X<(q[j].X-q[i].X)*(p.Y-q[i].Y)/(q[j].Y-q[i].Y)+q[i].X) c=!c; return c; }
  static bool Cat(List<V2> p){ int n=p.Count; for(int i=0;i<n;i++){ V2 a=p[i],b=p[(i+1)%n]; for(int j=i+2;j<n;j++){ if(i==0&&j==n-1) continue; V2 c=p[j],d=p[(j+1)%n]; if(Math.Max(a.X,b.X)<Math.Min(c.X,d.X)||Math.Max(c.X,d.X)<Math.Min(a.X,b.X)||Math.Max(a.Y,b.Y)<Math.Min(c.Y,d.Y)||Math.Max(c.Y,d.Y)<Math.Min(a.Y,b.Y)) continue; double l1=(b-a).Len,l2=(d-c).Len; if(l1<1e-9||l2<1e-9) continue; double s1=(b-a).Cross(c-a)/l1,s2=(b-a).Cross(d-a)/l1,s3=(d-c).Cross(a-c)/l2,s4=(d-c).Cross(b-c)/l2; if(s1*s2<0&&s3*s4<0&&Math.Min(Math.Min(Math.Abs(s1),Math.Abs(s2)),Math.Min(Math.Abs(s3),Math.Abs(s4)))>0.005) return true; } } return false; }
  // DXF R12, 1 don vi = 1 mm. Lop CAT: bien dang cat ; lop UON: tam goc uon (tuy chon)
  public static string Dxf(HinhTrai h,bool uon){
    var b=new StringBuilder(); Action<int,string> w=(c,v)=>b.Append(c.ToString().PadLeft(3)+"\r\n"+v+"\r\n"); Func<double,string> n=v=>(Math.Abs(v)<5e-7?0:v).ToString("0.000000",Ci); Action<int,V2> pt=(c,p)=>{ w(10+c,n(p.X)); w(20+c,n(p.Y)); w(30+c,"0.0"); };
    w(0,"SECTION"); w(2,"HEADER"); w(9,"$ACADVER"); w(1,"AC1009"); w(9,"$EXTMIN"); pt(0,new V2(0,0)); w(9,"$EXTMAX"); pt(0,new V2(h.Dai,h.Rong)); w(0,"ENDSEC"); w(0,"SECTION"); w(2,"TABLES"); w(0,"TABLE"); w(2,"LTYPE"); w(70,"1"); w(0,"LTYPE"); w(2,"CONTINUOUS"); w(70,"0"); w(3,"Solid line"); w(72,"65"); w(73,"0"); w(40,"0.0"); w(0,"ENDTAB"); w(0,"TABLE"); w(2,"LAYER"); w(70,"2"); foreach(var l in new[]{new[]{"CAT","7"},new[]{"UON","1"}}){ w(0,"LAYER"); w(2,l[0]); w(70,"0"); w(62,l[1]); w(6,"CONTINUOUS"); } w(0,"ENDTAB"); w(0,"ENDSEC"); w(0,"SECTION"); w(2,"ENTITIES");
    foreach(var x in h.Cat.Select(d=>new{d,L="CAT"}).Concat(uon?h.DuongUon.Select(d=>new{d,L="UON"}):h.DuongUon.Take(0).Select(d=>new{d,L="UON"}))){ var d=x.d;
      if(d.K=='L'){ w(0,"LINE"); w(8,x.L); pt(0,d.A); pt(1,d.B); } else if(d.K=='C'){ w(0,"CIRCLE"); w(8,x.L); pt(0,d.O); w(40,n(d.R)); }
      else if(d.K=='A'){ V2 s=d.A,e=d.B,m=d.P[d.P.Count/2]; if((m-s).Cross(e-m)<0){ s=d.B; e=d.A; } Func<V2,double> g=p=>{ double t=Math.Atan2(p.Y-d.O.Y,p.X-d.O.X)*180/Math.PI; return t<0?t+360:t; }; w(0,"ARC"); w(8,x.L); pt(0,d.O); w(40,n(d.R)); w(50,n(g(s))); w(51,n(g(e))); }
      else { w(0,"POLYLINE"); w(8,x.L); w(66,"1"); pt(0,new V2(0,0)); w(70,"0"); foreach(var p in Gon(d.P,0.005)){ w(0,"VERTEX"); w(8,x.L); pt(0,p); } w(0,"SEQEND"); w(8,x.L); } }
    w(0,"ENDSEC"); w(0,"EOF"); return b.ToString();
  }
  static List<V2> Gon(List<V2> p,double tol){ var keep=new bool[p.Count]; keep[0]=keep[p.Count-1]=true; var st=new Stack<int[]>(); st.Push(new[]{0,p.Count-1}); while(st.Count>0){ var r=st.Pop(); V2 a=p[r[0]],b=p[r[1]]; double l=(b-a).Len,best=tol; int at=-1; for(int i=r[0]+1;i<r[1];i++){ double d=l<1e-9?(p[i]-a).Len:Math.Abs((b-a).Cross(p[i]-a))/l; if(d>best){ best=d; at=i; } } if(at>0){ keep[at]=true; st.Push(new[]{r[0],at}); st.Push(new[]{at,r[1]}); } } return p.Where((x,i)=>keep[i]).ToList(); }
  // K theo mau thu uon 90 do: a, b la hai canh do ngoai, l0 la chieu dai phoi truoc khi uon
  public static double KThu(double a,double b,double l0,double t,double r){ return ((l0-(a-t-r)-(b-t-r))/(Math.PI/2)-r)/t; }
}
