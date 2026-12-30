using System; using System.Collections.Generic; using System.Linq; using System.Text.RegularExpressions;
// Nhan ra cum nhap tu file ngoai (STEP, Parasolid, CAD khac...) de tinh la 1 mon thay vi hang tram manh.
public static class Gom {
  static readonly Regex Ext=new Regex(@"[._-](asm|stp|step|igs|iges|x_t|x_b|xt|sat|sldasm|sldprt|iam|ipt|catpart|catproduct|prt|jt)(\.\d+)*$",RegexOptions.IgnoreCase),
    Frag=new Regex(@"^(imported|solid|surface|body|face|shell|compound|manifold|brep|open_shell|closed_shell)([\s_.\-]*\d+)*$",RegexOptions.IgnoreCase), Tail=new Regex(@"(\.\d+)+$");
  public static string Base(string n){ string b=Tail.Replace(n,""); return b==""?n:b; }   // Creo them .1 .2 khi trung ten
  public static IEnumerable<Node> Parts(Node n){ foreach(var k in n.Kids) if(k.Part) yield return k; else foreach(var x in Parts(k)) yield return x; }
  static readonly Regex Goc=new Regex(@"[._-](stp|step|igs|iges|x_t|x_b|xt|sat|sldasm|sldprt|iam|ipt|catpart|catproduct|jt)(\.\d+)*$",RegexOptions.IgnoreCase), Duoi=new Regex(@"\.(asm|prt)(\.\d+)*$",RegexOptions.IgnoreCase);
  public static bool LaFile(string n){ return Goc.IsMatch(n); }
  public static string BoDuoi(string n){ return Duoi.Replace(n,""); }   // KHUNG_HAN.ASM -> KHUNG_HAN
  static bool Shape(Node p){ return p.Kind=="F"||p.Kind=="W"||p.Kind=="E"; }
  public static bool Foreign(Node a){
    var ps=Parts(a).ToList(); int n=ps.Count; if(n==0) return false;
    if(a.Nhap) return LaFile(BoDuoi(a.Name))||n>=3&&(ps.Count(Shape)*2>=n||ps.Count(p=>Frag.IsMatch(BoDuoi(p.Name)))*5>=n*4); // trong may nap tu STEP, duoi .ASM/.PRT khong noi len gi
    if(Ext.IsMatch(a.Name)) return true;                                       // ten cum la ten file: S2ER...ASM, GT2708_A.stp
    if(n<3||a.Kids.Count(k=>k.Part)*2<n) return false;                         // chi xet cum chua truc tiep cac manh
    if(ps.Count(Shape)*2>=n) return true;                                      // qua nua chi la mat / day / rong
    if(ps.Count(p=>Shape(p)||Ext.IsMatch(p.Name)||Frag.IsMatch(p.Name))*10<n*9) return false;
    if(ps.Count(p=>Frag.IsMatch(p.Name))*5>=n*4) return true;                  // IMPORTED, SOLID...
    return ps.GroupBy(p=>p.Name.Length<6?p.Name:p.Name.Substring(0,6),StringComparer.OrdinalIgnoreCase).Max(g=>g.Count())*5>=n*4; // cung ma hang o dau ten
  }
  // rule: lua chon cua nguoi dung theo ma noi dung cua cum (true = gom, false = tach)
  public static void Mark(IEnumerable<Session> ss,Dictionary<string,bool> rule,bool auto){ foreach(var s in ss) Go(s.Root,0,rule,auto); }
  static void Go(Node n,int depth,Dictionary<string,bool> rule,bool auto){
    foreach(var k in n.Kids){ if(k.Part) continue; bool g; if(!rule.TryGetValue(k.Sys,out g)) g=auto&&depth>0&&Foreign(k)&&!Parts(k).Any(p=>p.Lam); // cum cap cao nhat la ca may: khong tu gom
      k.Gom=g; k.Size=g?Parts(k).Count():0; if(g) Clear(k); else Go(k,depth+1,rule,auto); } }
  static void Clear(Node n){ foreach(var k in n.Kids){ k.Gom=false; if(!k.Part) Clear(k); } }
}
