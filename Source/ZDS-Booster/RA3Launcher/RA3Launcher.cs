using System;
using System.IO;
using System.Text;
using System.Diagnostics;
using System.Threading;
using System.Runtime.InteropServices;
using System.Collections.Generic;

class RA3Launcher {
    const string U="user32.dll";
    delegate bool Visit(IntPtr h,IntPtr data);
    [StructLayout(LayoutKind.Sequential)] struct Rect { public int x,y,r,b; }
    [DllImport(U)] static extern bool EnumWindows(Visit f, IntPtr d);
    [DllImport(U)] static extern bool EnumChildWindows(IntPtr w, Visit f, IntPtr d);
    [DllImport(U)] static extern int GetWindowThreadProcessId(IntPtr w,out int pid);
    [DllImport(U)] static extern bool GetWindowRect(IntPtr h,out Rect r);
    [DllImport(U)] static extern IntPtr GetParent(IntPtr h);
    [DllImport(U)] static extern int GetDlgCtrlID(IntPtr h);
    [DllImport(U)] static extern int GetClassName(IntPtr h,StringBuilder name,int n);
    [DllImport(U)] static extern bool IsWindow(IntPtr h);
    [DllImport(U,CharSet=CharSet.Unicode)] static extern int SendMessage(IntPtr h,int m,int a,IntPtr b);
    [DllImport(U,CharSet=CharSet.Unicode)] static extern int SendMessage(IntPtr h,int m,int a,StringBuilder b);
    [DllImport(U,CharSet=CharSet.Unicode)] static extern int SendMessage(IntPtr h,int m,int a,string b);
    [DllImport(U,CharSet=CharSet.Unicode)] static extern int MessageBox(IntPtr h,string text,string title,int flags);
    static readonly IntPtr Z=IntPtr.Zero;
    static IntPtr type,num;
    static int ra;
    static string root=AppDomain.CurrentDomain.BaseDirectory;
    static string Class(IntPtr h){var b=new StringBuilder(128);GetClassName(h,b,128);return b.ToString();}
    static int Msg(IntPtr h,int m,int a=0){return SendMessage(h,m,a,Z);}
    static int Find(IntPtr h,string v){return SendMessage(h,0x158,-1,v);}
    static string Item(IntPtr h,int i){
        if(i<0)return "";
        int n=Msg(h,0x149,i);
        if(n<0||n>2048)return "";
        var b=new StringBuilder(4096);
        SendMessage(h,0x148,i,b);return b.ToString();
    }
    static void Choose(IntPtr h,int i){
        if(Msg(h,0x14e,i)<0)return;
        SendMessage(GetParent(h),0x111,65536|(GetDlgCtrlID(h)&65535),h);
    }
    // ZDS 55.008 draws the stock locomotive preview directly on Form1.
    // Its list of JPEG filenames is fixed. Keep this child only while the
    // extra RA-3 entry is selected; the underlying stock images stay intact.
    static IntPtr menu;
    static Preview preview;
    static string previewNumber;
    static EventWaitHandle selection;
    static bool Valid(string s) {
        if(s.Length!=5)return false;
        foreach(char c in s)if(c<'0'||c>'9')return false;
        return true;
    }
    static string Folder(string number) {
        return Path.Combine(root,"data","ra-3",number);
    }
    static List<string> Liveries(){
        var result=new List<string>();
        string path=Folder("");
        if(Directory.Exists(path))foreach(string dir in Directory.GetDirectories(path)){
            string name=Path.GetFileName(dir);
            if(Valid(name)&&File.Exists(Path.Combine(dir,"newcab","objects_data.txt"))&&
               Directory.Exists(Path.Combine(dir,"newmodel")))result.Add(name);
        }
        result.Sort(StringComparer.Ordinal);
        return result;
    }
    [DllImport(U)] static extern bool GetClientRect(IntPtr h,out Rect r);
    sealed class Preview : System.Windows.Forms.Control {
        readonly IntPtr host;
        readonly System.Drawing.Bitmap photo;
        public Preview(IntPtr parent,string path,int width) {
            host=parent;
            using(var src=System.Drawing.Image.FromFile(path))
                photo=new System.Drawing.Bitmap(src);
            SetStyle(System.Windows.Forms.ControlStyles.UserPaint |
                System.Windows.Forms.ControlStyles.AllPaintingInWmPaint |
                System.Windows.Forms.ControlStyles.OptimizedDoubleBuffer,true);
            SetBounds(0,0,width,(width*126+214)/428);
            Enabled=false;
            CreateControl();
        }
        protected override System.Windows.Forms.CreateParams CreateParams {
            get {
                var cp=base.CreateParams;
                if(host!=IntPtr.Zero)cp.Parent=host;
                return cp;
            }
        }
        protected override void OnPaint(System.Windows.Forms.PaintEventArgs e) {
            e.Graphics.InterpolationMode=System.Drawing.Drawing2D.InterpolationMode.HighQualityBicubic;
            e.Graphics.DrawImage(photo,ClientRectangle);
        }
        protected override void Dispose(bool disposing) {
            if(disposing && photo!=null)photo.Dispose();
            base.Dispose(disposing);
        }
    }
    static void ClearPreview(){
        if(preview==null)return;
        preview.Dispose();preview=null;
        if(IsWindow(menu))InvalidateRect(menu,Z,true);
    }
    static void UpdatePreview(bool selected,string number){
        if(!selected){ClearPreview();return;}
        if(!Valid(number)){ClearPreview();return;}
        if(previewNumber==number && preview!=null && preview.IsHandleCreated && IsWindow(preview.Handle))return;
        previewNumber=number;
        ClearPreview();
        Rect r;
        if(!GetClientRect(menu,out r)||r.r<100)return;
        string path=Path.Combine(Folder(number),"preview.jpg");
        if(!File.Exists(path))path=Path.Combine(root,"logo_ra3.jpg");
        if(!File.Exists(path))return;
        try {
            preview=new Preview(menu,path,r.r);
            preview.Show();
            preview.Refresh();
        } catch(Exception e) {
            // A missing or unreadable optional picture must not break selection.
            Debug.WriteLine(e);ClearPreview();
        }
    }
    static bool Locate(int pid){
        IntPtr form=Z;
        EnumWindows(delegate(IntPtr h,IntPtr d){
            int id;GetWindowThreadProcessId(h,out id);
            if(id==pid&&Class(h)=="TForm1"){form=h;return false;}return true;
        },Z);
        if(form==Z)return false;
        if(form!=menu){ClearPreview();menu=form;}
        var boxes=new List<IntPtr>();
        EnumChildWindows(form,delegate(IntPtr h,IntPtr d){
            if(Class(h)=="TComboBox")boxes.Add(h);return true;
        },Z);
        type=num=Z;
        foreach(var h in boxes){
            if(Find(h,"RA-3")>=0){type=h;break;}
        }
        if(type==Z)return false;
        ra=Find(type,"RA-3");
        if(ra<0)return false;
        Rect t;GetWindowRect(type,out t);
        int nearest=int.MaxValue;
        foreach(var h in boxes){
            if(GetParent(type)!=GetParent(h))continue;
            Rect r;GetWindowRect(h,out r);
            if(r.x>=t.r&&Math.Abs(t.y-r.y)<5&&r.x<nearest){num=h;nearest=r.x;}
        }
        return num!=Z;
    }
    static void SelectRA(string saved){
        var items=Liveries();
        if(items.Count==0)throw new Exception(@"RA-3: нет комплектов в data\ra-3. Проверьте папку 01801.");
        Msg(type,11);Msg(num,11);
        try {
            Msg(type,0x14e,ra);
            Msg(num,0x14b);
            foreach(string name in items)SendMessage(num,0x143,0,name);
            int selected=Find(num,saved);
            if(selected<0)selected=Find(num,"01801");
            selection.Set();
            Choose(num,Math.Max(0,selected));
        } finally {Msg(type,11,1);Msg(num,11,1);InvalidateRect(type,Z,true);InvalidateRect(num,Z,true);}
    }
    [DllImport(U)] static extern bool InvalidateRect(IntPtr h,IntPtr rect,bool erase);
    static string SavedRA(){
        string path=Path.Combine(root,"settings.ini"),id="",number="";
        if(!File.Exists(path))return "";
        foreach(string line in File.ReadAllLines(path,Encoding.Default)){
            string s=line.Trim();
            if(s.StartsWith("LocNum=",StringComparison.OrdinalIgnoreCase))number=s.Substring(7).Trim();
            if(s.StartsWith("LocomotiveType=",StringComparison.OrdinalIgnoreCase))id=s.Substring(15).Trim();
        }
        if(number.StartsWith("RA3-",StringComparison.OrdinalIgnoreCase))number=number.Substring(4);
        else if(id!="180301")return "";
        return Valid(number)?number:"";
    }
    static void Run(){
        string exe=Path.Combine(root,"zdsimulator.exe");
        Process app=null;
        foreach(var p in Process.GetProcessesByName("zdsimulator")){
            try{if(String.Equals(p.MainModule.FileName,exe,StringComparison.OrdinalIgnoreCase)){app=p;break;}}catch(System.ComponentModel.Win32Exception){}
        }
        if(app==null)app=Process.Start(new ProcessStartInfo(exe){WorkingDirectory=root});
        selection=new EventWaitHandle(false,EventResetMode.ManualReset,
            @"Local\ZDS_RA3_"+root.Replace('\\','/').ToUpperInvariant());
        string saved=SavedRA();
        int last=-2,tries=0;
        while(!app.WaitForExit(45)){
            System.Windows.Forms.Application.DoEvents();
            if(!IsWindow(type)||!IsWindow(num)){
                if(!Locate(app.Id)){
                    if(++tries>300)throw new Exception("Cannot find RA-3 in the ZDS 55.008 locomotive list.");
                    continue;
                }
                last=-2;tries=0;
            }
            int i=Msg(type,0x147);
            if(Msg(type,0x157)!=0)continue;
            if(i==last){
                if(i==ra){
                    string current=Item(num,Msg(num,0x147));
                    if(Valid(current))saved=current;
                    else if(Msg(num,0x157)==0)SelectRA(saved);
                }
                UpdatePreview(i==ra,saved);continue;
            }
            if(i==ra||(last<0&&saved!=""&&(i<0||Msg(num,0x147)<0||Item(num,Msg(num,0x147))==saved))){
                SelectRA(saved);last=ra;saved=Item(num,Msg(num,0x147));UpdatePreview(true,saved);
            }else{
                selection.Reset();ClearPreview();last=i;
            }
        }
    }
    [STAThread]
    static void Main(){
        bool first;
        using(var mutex=new Mutex(true,@"Local\ZDS55008_RA3_Native_"+root.ToUpperInvariant().GetHashCode().ToString("X8"),out first)){
            if(!first)return;
            try{Run();}catch(Exception e){MessageBox(Z,e.Message,"ZDS RA-3",16);}finally{if(selection!=null)selection.Dispose();ClearPreview();}
        }
    }
}
