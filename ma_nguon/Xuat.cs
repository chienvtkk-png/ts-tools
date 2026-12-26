using System; using System.Collections.Generic; using System.Diagnostics; using System.Drawing; using System.IO; using System.Linq; using System.Text; using System.Windows.Forms;
// Xuat STEP / DXF theo cum de gui gia cong
public class XRow { public KRow R; public string Ma="", Ten="", Code="", Step="", Dxf=""; public bool On=true, HasStep=true; public List<string> SF=new List<string>(), DF=new List<string>(); }
public class XJob { public string Id, Name; public List<XRow> Rows; public bool Step, Dxf; public DateTime At=DateTime.Now; }
public static class Xuat {
  // Ten file hop le tren Windows; giu nguyen dau tieng Viet
  public static string Safe(string s){ var b=new StringBuilder(); foreach(char c in s??"") b.Append(c<' '||"\\/:*?\"<>|".IndexOf(c)>=0?'_':c); s=b.ToString().Trim().TrimEnd('.',' '); return s.Length>120?s.Substring(0,120):s==""?"khong_ten":s; }
  public static string DrawNo(XRow x){ return x.Ma==""?"":KhungStore.DrawNo(x.R); }
  // Ten file = Draw No; chua co Draw No thi lay ten trong Creo. Khong bao gio trung nhau.
  public static void Names(List<XRow> rows,bool more){
    var used=new HashSet<string>(StringComparer.OrdinalIgnoreCase); foreach(var x in rows){ string n=x.Ma!=""?DrawNo(x):x.R.Creo; if(more) n+=(x.R.Mat==""?"":"_"+x.R.Mat)+"_SL"+x.R.Qty.ToString("00"); n=Safe(n); string k=n; for(int i=2;!used.Add(k);i++) k=n+" ("+i+")"; x.Code=k; } }
  public static string JobText(XJob j){
    var sb=new StringBuilder(); for(int i=0;i<j.Rows.Count;i++){ var x=j.Rows[i]; sb.Append("K\t"+x.R.Sys+"\r\n"); if(!x.On) continue; if(j.Step&&x.HasStep) sb.Append("S\t"+x.R.Sys+"\ts"+(i+1).ToString("000")+"\r\n"); if(j.Dxf) sb.Append("D\t"+x.R.Sys+"\td"+(i+1).ToString("000")+"\r\n"); }
    return sb+"HET\r\n"; }
  // Doc ket qua, chep file tu thu muc tam sang thu muc gui. Tra ve thu muc dich, null neu khong co file nao.
  public static string Take(XJob j,string kq,string tmp,string dest,out string msg,out bool good){
    var l=kq.Split('\n').Select(x=>x.TrimEnd('\r').Split('\t')).Where(x=>x.Length>=3).ToList(); int es=l.Count(x=>x[0]=="S"&&x[2]!="OK"), ed=l.Count(x=>x[0]=="D"&&x[2]!="OK"); bool noStep=l.Any(x=>x[0]=="M"&&x[1]=="STEP"), noDxf=l.Any(x=>x[0]=="M"&&x[1]=="DXF"); int ns=0,nd=0,bad=0; string root=dest;
    for(int i=2;Directory.Exists(root)||File.Exists(root);i++) root=dest+" ("+i+")"; foreach(var x in j.Rows){ x.SF.Clear(); x.DF.Clear(); x.Step=x.Dxf=""; }
    foreach(var a in l){ if(a[0]!="S"&&a[0]!="D") continue; var c=a[1].Split('_'); int i; if(!int.TryParse(c[0].Substring(1),out i)||i<1||i>j.Rows.Count) continue; var x=j.Rows[i-1]; string ext=a[0]=="S"?".stp":".dxf", src=Path.Combine(tmp,a[1]+ext); if(!File.Exists(src)&&File.Exists(src+ext)) src+=ext;
      if(a[2]!="OK"||!File.Exists(src)||new FileInfo(src).Length==0){ bad++; continue; }
      string dir=Path.Combine(root,a[0]=="S"?"STEP":"DXF"), name=x.Code+(c.Length>1?"_to"+c[1]:"")+ext; Directory.CreateDirectory(dir); File.Copy(src,Path.Combine(dir,name),true); if(a[0]=="S"){ x.SF.Add(name); ns++; } else { x.DF.Add(name); nd++; } }
    foreach(var x in j.Rows.Where(x=>x.On)){ if(j.Step) x.Step=!x.HasStep?"Chung 3D":x.SF.Count>0?"✓":"Thiếu"; if(j.Dxf) x.Dxf=x.DF.Count>1?"✓ "+x.DF.Count+" tờ":x.DF.Count>0?"✓":"Thiếu"; }
    int ms=j.Rows.Count(x=>x.Step=="Thiếu"), md=j.Rows.Count(x=>x.Dxf=="Thiếu"); good=ns+nd>0&&ms+md==0&&bad==0;
    var why=new List<string>(); if(noStep) why.Add("Creo chưa bật được module STEP: vào File > Modules > Data Interfaces, bật STEP rồi dán lại lệnh."); else if(ms>0) why.Add("Thiếu STEP của "+ms+" dòng"+(es>0?" (Creo không ghi được "+es+" file).":": không thấy chi tiết trong Creo này.")); if(noDxf) why.Add("Chưa có DXF: Annotation chưa mở bản vẽ nào."); else if(md>0) why.Add("Thiếu DXF của "+md+" dòng"+(ed>0?" (Creo không ghi được "+ed+" file).":": bản vẽ đang mở không có tờ của chi tiết đó."));
    msg=(ns+nd>0?"✓  Đã xuất "+ns+" file STEP, "+nd+" file DXF.":"Chưa xuất được file nào.")+(why.Count>0?"\n"+string.Join(" ",why.ToArray()):""); if(ns+nd==0) return null;
    Xlsx.List(Path.Combine(root,"Danh sach gui gia cong.xlsx"),"DANH SÁCH GỬI GIA CÔNG",j.Name,j.Rows.Where(x=>x.On).ToList(),j.Step,j.Dxf,j.At); return root; }
}
public class XuatForm : Form {
  class Item { public KMay M; public KCum C; public override string ToString(){ return C.Label; } }
  ComboBox cum=new ComboBox(); DataGridView g=new DataGridView(); Label info=new Label(); System.Windows.Forms.Timer t=new System.Windows.Forms.Timer(); Func<KMay,KCum,List<XRow>> load; Item cur; public List<XRow> Rows=new List<XRow>(); XJob job; string last;
  public CheckBox CStep=new CheckBox(), CDxf=new CheckBox(), CMore=new CheckBox(); public TextBox Dest=new TextBox(); Btn open; static readonly Color Amber=Color.FromArgb(176,96,0);
  public DataGridView Grid{ get{ return g; } } public ComboBox Cum{ get{ return cum; } } public string Info{ get{ return info.Text; } } public string Last{ get{ return last; } }
  public XuatForm(List<KMay> mays,Func<KMay,KCum,List<XRow>> ld,string dest,Func<KMay,KCum,string> title,Func<XJob,string> send,Func<XJob,string> read,Func<XJob,string> tmp,Action<string> keep){
    Func<int,int> Z=Wizard.Z; load=ld; Text="Xuất STEP / DXF gửi gia công"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(960),Z(620)); MinimumSize=new Size(Z(900),Z(460)); StartPosition=FormStartPosition.CenterParent; ShowInTaskbar=false; MinimizeBox=false;
    Action<string,Control,int,int,int,int> F=(s,c,x,y,lw,w)=>{ Controls.Add(new Label{Text=s,Bounds=new Rectangle(Z(x),Z(y),Z(lw),Z(28)),TextAlign=ContentAlignment.MiddleLeft}); c.Bounds=new Rectangle(Z(x+lw),Z(y+1),Z(w),Z(26)); Controls.Add(c); };
    cum.DropDownStyle=ComboBoxStyle.DropDownList; cum.MaxDropDownItems=24; foreach(var m in mays) foreach(var c in m.Cums) cum.Items.Add(new Item{M=m,C=c});
    F("Cụm:",cum,16,12,74,420); F("Lưu vào:",Dest,16,46,74,420); Dest.Text=dest; Dest.ReadOnly=true; Dest.BackColor=Color.White; var br=new Btn{Text="Chọn thư mục",Kind=1,Bounds=new Rectangle(Z(520),Z(44),Z(124),Z(30))}; open=new Btn{Text="Mở thư mục vừa xuất",Kind=1,Enabled=false,Bounds=new Rectangle(Z(652),Z(44),Z(176),Z(30))};
    CStep.Text="STEP từng chi tiết"; CDxf.Text="DXF từng tờ bản vẽ"; CMore.Text="Thêm vật liệu và số lượng vào tên file"; CStep.Checked=CDxf.Checked=true; int cx=90; foreach(var c in new[]{CStep,CDxf,CMore}){ int w=c==CMore?300:170; c.Bounds=new Rectangle(Z(cx),Z(80),Z(w),Z(28)); cx+=w+8; Controls.Add(c); }
    Wizard.Setup(g,new[]{"Xuất","Tên trong Creo","Tên file","Vật liệu","Qty","STEP","DXF"},new[]{52,-40,-60,110,50,90,90}); g.Columns.RemoveAt(0); g.Columns.Insert(0,new DataGridViewCheckBoxColumn{HeaderText="Xuất",Width=Z(52),AutoSizeMode=DataGridViewAutoSizeColumnMode.None}); g.ReadOnly=false; foreach(DataGridViewColumn c in g.Columns){ c.SortMode=DataGridViewColumnSortMode.NotSortable; if(c.Index>0){ c.ReadOnly=true; } }
    var ok=new Btn{Text="Sao chép lệnh xuất",Kind=0}; var no=new Btn{Text="Đóng",DialogResult=DialogResult.Cancel}; CancelButton=no; info.TextAlign=ContentAlignment.MiddleLeft; Controls.AddRange(new Control[]{br,open,g,info,ok,no});
    Action lay=()=>{ int w=ClientSize.Width,h=ClientSize.Height; g.Bounds=new Rectangle(Z(16),Z(116),w-Z(32),h-Z(116)-Z(76)); info.Bounds=new Rectangle(Z(16),h-Z(72),w-Z(334),Z(68)); ok.Bounds=new Rectangle(w-Z(16)-Z(180),h-Z(56),Z(180),Z(38)); no.Bounds=new Rectangle(w-Z(16)-Z(280),h-Z(56),Z(92),Z(38)); }; Resize+=delegate{ lay(); }; lay();
    br.Click+=delegate{ using(var d=new FolderBrowserDialog{Description="Chọn nơi lưu file gửi gia công",SelectedPath=Directory.Exists(Dest.Text)?Dest.Text:""}) if(d.ShowDialog(this)==DialogResult.OK){ Dest.Text=d.SelectedPath; keep(Dest.Text); } };
    open.Click+=delegate{ try{ Process.Start(new ProcessStartInfo(last){UseShellExecute=true}); }catch(Exception e){ Tell("Không mở được thư mục: "+e.Message,Color.Firebrick); } };
    g.CurrentCellDirtyStateChanged+=delegate{ if(g.IsCurrentCellDirty) g.CommitEdit(DataGridViewDataErrorContexts.Commit); }; g.CellValueChanged+=(o,e)=>{ if(e.ColumnIndex==0&&e.RowIndex>=0&&e.RowIndex<Rows.Count) Rows[e.RowIndex].On=true.Equals(g.Rows[e.RowIndex].Cells[0].Value); };
    CMore.CheckedChanged+=delegate{ Names(); }; cum.SelectedIndexChanged+=delegate{ t.Stop(); job=null; cur=(Item)cum.SelectedItem; Rows=load(cur.M,cur.C); Names(); int no2=Rows.Count(x=>x.On&&x.Ma==""); Tell(no2>0?no2+" dòng chưa có Draw No nên tên file lấy theo tên trong Creo. Muốn tên file đúng mã bản vẽ, hãy đánh số trong Khung tên 2D trước.":"Tên file lấy theo Draw No. Bỏ tích dòng nào không cần gửi.",no2>0?Amber:Ui.Grey); };
    ok.Click+=delegate{ if(!Rows.Any(x=>x.On)||(!CStep.Checked&&!CDxf.Checked)){ Tell("Hãy tích ít nhất một dòng và một loại file.",Color.Firebrick); return; }
      foreach(var x in Rows) x.Step=x.Dxf=""; Names(); job=new XJob{Id=cur.M.Id,Name=title(cur.M,cur.C),Rows=Rows,Step=CStep.Checked,Dxf=CDxf.Checked}; string c; try{ c=send(job); }catch(Exception e){ job=null; Tell("Không ghi được lệnh: "+e.Message,Color.Firebrick); return; }
      try{ Clipboard.SetText(c); }catch(Exception){ } t.Start(); Tell("✓  Đã sao chép lệnh. "+(job.Dxf?"Mở bản vẽ của cụm trong ":"Sang ")+cur.M.Label.Split('·')[0].Trim()+", dán vào ô nhập lệnh, Enter, rồi bấm OK trong hộp thoại.\nCụm lớn có thể mất vài phút. Đừng đóng cửa sổ này.",Ui.Green); };
    t.Interval=1000; t.Tick+=delegate{ if(job==null){ t.Stop(); return; } string k=read(job); if(k==null) return; t.Stop(); string msg; bool good; try{ string to=Xuat.Take(job,k,tmp(job),Path.Combine(Dest.Text,Xuat.Safe(job.Name+" "+job.At.ToString("yyyy-MM-dd HHmm"))),out msg,out good); if(to!=null){ last=to; open.Enabled=true; } Paint2(); Tell(msg,good?Ui.Green:to==null?Color.Firebrick:Amber); }catch(Exception e){ Tell("Creo đã xuất xong nhưng không chép được sang thư mục đã chọn: "+e.Message,Color.Firebrick); } };
    FormClosed+=delegate{ t.Dispose(); };
    int first=0; for(int i=0;i<cum.Items.Count;i++) if(((Item)cum.Items[i]).C.N!=((Item)cum.Items[i]).M.Asm[0]){ first=i; break; } cum.SelectedIndex=first;
  }
  void Tell(string s,Color c){ info.Text=s; info.ForeColor=c; }
  void Names(){ Xuat.Names(Rows,CMore.Checked); Paint2(); }
  void Paint2(){ int top=g.FirstDisplayedScrollingRowIndex; g.Rows.Clear(); foreach(var x in Rows){ int n=g.Rows.Add(x.On,new string(' ',x.R.Depth*5)+x.R.Creo,x.Code,x.R.Mat,x.R.Qty.ToString("00"),x.Step==""&&!x.HasStep?"Chung 3D":x.Step,x.Dxf); foreach(int i in new[]{5,6}){ string v=""+g.Rows[n].Cells[i].Value; g.Rows[n].Cells[i].Style.ForeColor=v=="Thiếu"?Amber:v.StartsWith("✓")?Ui.Green:Ui.Grey; } if(x.R.Asm) g.Rows[n].Cells[1].Style.Font=Wizard.Fnt("Segoe UI",9.5f,FontStyle.Bold); } if(top>0&&top<g.Rows.Count) try{ g.FirstDisplayedScrollingRowIndex=top; }catch(Exception){ } }
  public void Press(string s){ Controls.OfType<Btn>().First(b=>b.Text==s).PerformClick(); }
}
