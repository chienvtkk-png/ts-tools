using System; using System.Collections.Generic; using System.IO; using System.Linq; using System.Text; using System.Text.RegularExpressions;
// Khung ten truoc / sau khi cap nhat tu 3D. Truoc: chu that dang in tren to (khung_chu.txt). Sau: tinh dung nhu ts-kt-gia trong ts_khung_ten.lsp
public class KhungChu {
  public class O { public string Ma,Ten; public int Rong; public O(string m,string t,int r){ Ma=m; Ten=t; Rong=r; } }
  public static readonly O[] Os={ new O("PART_NAME","Part name",148), new O("DRAW_NO","Draw No",138), new O("QTY","Q.ty",42), new O("MATERIAL","Material",80), new O("TREATMENT","Treatment",86), new O("FINISH","Finish",98), new O("DESIGNER","Designer",130), new O("CHECK","Check",100), new O("APPROVED","Approved",100), new O("MACHINE","Machine name",108), new O("STEP","Bước hàn",122), new O("SHARED","Dùng chung",100) };
  static readonly Dictionary<string,string> Cu=new Dictionary<string,string>{{"MACHINE_NAME","MACHINE"},{"TEN_MAY","MACHINE"},{"TEN_CHI_TIET","PART_NAME"},{"VAT_LIEU","MATERIAL"},{"SO_LUONG","QTY"}};
  public Dictionary<string,Dictionary<string,string>> Truoc=new Dictionary<string,Dictionary<string,string>>(); Dictionary<string,Dictionary<string,string>> tin=new Dictionary<string,Dictionary<string,string>>(); public bool Co;
  public static string Gon(string s){ s=Regex.Replace(s??"",@"\s+"," ").Trim(); return s=="-"?"":s; }
  // TO|to ; K|TR:TKC:PART_NAME:...|chu dang in
  public void DocTruoc(string f){ Truoc.Clear(); Co=false; try{ if(!File.Exists(f)) return; Dictionary<string,string> t=null; foreach(var q in Session.Decode(File.ReadAllBytes(f)).Split('\n')){ var a=q.TrimEnd('\r').Split(new[]{'|'},3); if(a[0].TrimStart('\uFEFF')=="TO"&&a.Length>1){ Truoc[a[1]]=t=new Dictionary<string,string>(); Co=true; } else if(a[0]=="K"&&a.Length==3&&t!=null){ var k=a[1].Split(':'); if(k.Length<3) continue; string m=k[2],v; if(Cu.TryGetValue(m,out v)) m=v; if(!t.ContainsKey(m)||t[m]=="") t[m]=Gon(a[2]); } }
      foreach(var x in Truoc.Values) if(x.Count>0) x["STEP"]=string.Join(" | ",new[]{"STEP_1","STEP_2","STEP_3"}.Where(x.ContainsKey).Select(k=>x[k]).Where(v=>v!="").ToArray()); }catch(IOException){ } }
  // J to khoa gia-tri
  public void DocSau(string yc){ foreach(var q in yc.Split('\n')){ var a=q.TrimEnd('\r').Split('\t'); if(a[0]!="J"||a.Length!=4) continue; Dictionary<string,string> t; if(!tin.TryGetValue(a[1],out t)) tin[a[1]]=t=new Dictionary<string,string>(); t[a[2]]=Gon(a[3]); } }
  public void DoiSo(Dictionary<string,string> d){ tin=tin.ToDictionary(x=>d.ContainsKey(x.Key)?d[x.Key]:x.Key,x=>x.Value); }
  public bool CoKhung(string so){ Dictionary<string,string> t; return Truoc.TryGetValue(so,out t)&&t.Count>0; }
  static string Dau(params string[] l){ return l.FirstOrDefault(x=>!string.IsNullOrEmpty(x))??""; }
  // so: to hien tai (null neu chua co to); moi: so se doi thanh; x: muc trong cay 3D; dem: so luong trong cum tong
  public Dictionary<string,string> Sau(string so,string moi,ToSo x,string mat,int dem,string ma,string cum){
    Dictionary<string,string> j; if(so==null||!tin.TryGetValue(so,out j)) j=new Dictionary<string,string>(); Func<string,string> J=k=>{ string v; return j.TryGetValue(k,out v)?v:""; }; string rm=Dau(J("RMA"),ma), rc=Dau(J("RCUM"),cum), rev=J("REV"); if(rev=="R0") rev=""; bool bth=DanhSo.LaBth(moi), cuoi=moi.Length==7&&moi.StartsWith("19"), goc=J("GTEN")!="";
    var r=new Dictionary<string,string>(); r["PART_NAME"]=Dau(J("RTEN"),J("KTEN")==""?"":J("KTEN")+(bth?" (BTH)":""),cuoi&&goc?J("GTEN"):"",DanhSo.TenCt(rc,moi),J("GTEN")); r["DRAW_NO"]=Dau(J("RDNO"),cuoi&&goc||rm==""?"":rm+DanhSo.Duoi(moi)+(rev==""?"":"-"+rev)); r["QTY"]=Dau(J("RSL"),x!=null&&dem>0?dem.ToString("00"):"",J("SL")); r["MATERIAL"]=Dau(J("VL"),so==null?mat:""); r["TREATMENT"]=J("TRE"); r["FINISH"]=J("FIN"); r["DESIGNER"]=J("DES"); r["CHECK"]=J("CHK"); r["APPROVED"]=J("APP"); r["MACHINE"]=J("MAY"); r["STEP"]=x==null?"":string.Join(" | ",x.Buoc); r["SHARED"]=x==null?"":x.Ghi; foreach(var k in r.Keys.ToList()) r[k]=Gon(r[k]); return r; }
}
