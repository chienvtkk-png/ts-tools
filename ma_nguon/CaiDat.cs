using System; using System.Collections.Generic; using System.Drawing; using System.Linq; using System.Windows.Forms;
// Mot cua so cho moi thu it dung: thu vien, quy tac, he so K, bang ren, thu muc du an, cap nhat
public class CaiDatForm : Form {
  public class Muc { public string Ten, MoTa; public Func<string> Gia; public Action Bam; public bool DongLai; }
  List<Muc> l; List<Label> gia=new List<Label>(); List<Btn> nut=new List<Btn>();
  public CaiDatForm(string model,List<Muc> muc){
    Func<int,int> Z=Wizard.Z; l=muc; Text="Cài đặt TKC"; Font=Wizard.Fnt("Segoe UI",10f); BackColor=Ui.Page; ForeColor=Ui.Ink; AutoScaleMode=AutoScaleMode.None; ClientSize=new Size(Z(640),Z(62+58*muc.Count+56)); FormBorderStyle=FormBorderStyle.FixedDialog; MaximizeBox=MinimizeBox=false; ShowInTaskbar=false; StartPosition=FormStartPosition.CenterParent;
    Controls.Add(new Label{Text=model==""?"Chưa mở model nào trong Creo":"Model: "+model,Font=Wizard.Fnt("Segoe UI",10.5f,FontStyle.Bold),AutoEllipsis=true,Bounds=new Rectangle(Z(16),Z(14),Z(608),Z(28))});
    for(int i=0;i<muc.Count;i++){ var m=muc[i]; int y=52+58*i; var c=new Card{Bounds=new Rectangle(Z(16),Z(y),Z(608),Z(52))}; var b=new Btn{Text=m.Ten,Kind=1,Bounds=new Rectangle(Z(8),Z(8),Z(180),Z(36))}; var a=new Label{Text=m.MoTa,Bounds=new Rectangle(Z(200),Z(6),Z(400),Z(21)),AutoEllipsis=true}; var g=new Label{ForeColor=Ui.Grey,Font=Wizard.Fnt("Segoe UI",9f),Bounds=new Rectangle(Z(200),Z(27),Z(400),Z(20)),AutoEllipsis=true}; c.Controls.AddRange(new Control[]{b,a,g}); Controls.Add(c); gia.Add(g); nut.Add(b); b.Click+=delegate{ if(m.DongLai){ DialogResult=DialogResult.OK; m.Bam(); return; } m.Bam(); Lai(); }; }
    var no=new Btn{Text="Đóng",Kind=1,DialogResult=DialogResult.Cancel,Bounds=new Rectangle(Z(524),Z(62+58*muc.Count),Z(100),Z(38))}; CancelButton=no; Controls.Add(no); Lai();
  }
  void Lai(){ for(int i=0;i<l.Count;i++) try{ gia[i].Text=l[i].Gia==null?"":l[i].Gia(); }catch(Exception e){ gia[i].Text=e.Message; } }
  public void Press(string s){ nut.First(b=>b.Text==s).PerformClick(); }
  public string[] Gia{ get{ return gia.Select(g=>g.Text).ToArray(); } }
}
