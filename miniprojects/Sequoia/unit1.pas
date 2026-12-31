(******************************************************************************)
(* Sequoia                                                         02.06.2024 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : visualizes sizes of folders and subfolders                   *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - Show file / folder infos                              *)
(*               0.03 - improove UI                                           *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  usunburstchart;

Const
  Colors: Array Of TColor =
  (
    $00FEF906, $00B9F8C5, $004BF44C, $0002BA0A, $00FD39FD,
    $00B60AB3, $002FF4FB, $00F5433C, $00C40000, $00FEBFBA,
    $000001BF, $00BEC4F8
    );

Type

  TKind = (kFile, kFolder, kRest); // kRest = Summary of all elements of a folder, that are to small to be shown

  PUserData = ^TUserData;

  TUserData = Record
    Kind: TKind;
    Folder, Name: String;
    Size: UInt64;
    // if Kind = kFolder -> Filecount
    Files: integer;
    // if Kind = kFolder -> Filecount of all subfolders
    RecursiveFiles: integer;
    // if Kind = kFolder -> all Files and Folders, sorted by size
    Childs: Array Of PUserData;
  End;

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    CheckBox1: TCheckBox;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    SelectDirectoryDialog1: TSelectDirectoryDialog;
    StatusBar1: TStatusBar;
    SunburstChart1: TSunburstChart;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure CheckBox1Click(Sender: TObject);
    Procedure Edit1KeyPress(Sender: TObject; Var Key: char);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
  private
    aColor: Integer;
    aStack: TStringArray;
    fTree: PUserData; // The loaded directory
    fCurrent: PUserData; // The folder shown in the chart, always part of fTree
    fScanning, fAbort: Boolean;
    fUnreadable: integer; // Number of folders that could not be read
    fNextUpdate: QWord;

    Function DefaultElement(): TSunBurstChartElement;

    Procedure ScanDir(Const aDir: String; Node: PUserData);

    Procedure AddToChart(ParentElement: PSunBurstChartElement; Node: PUserData);

    Procedure LoadDirectory(Const aDirectory: String);
    Procedure LoadParamDirectory(Data: PtrInt);
    Procedure ShowFolder(Node: PUserData);
    Procedure ShowInfo(Const aText: String);

    Procedure OnChartBeforeSegmentPaint(Sender: TObject; Const aElement: PSunBurstChartElement);
    Procedure OnChartResize(Sender: Tobject);
    Procedure OnChartMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    Procedure OnChartMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    Procedure OnChartDeleteElementsUserData(Sender: TObject; aUserData: Pointer);
  public

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses math, LazFileUtils;

Const
  MinPart = 720; // Elements smaller than 1 / MinPart of the shown folder (= 0.5 degree) will be summarized

Function FileSizeToString(Value: Int64): String;
Var
  s: char;
  r: Int64;
Begin
  s := ' ';
  r := 0;
  If value >= 1000 Then Begin
    s := 'K';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'M';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'G';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'T';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'P';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If (r Div 100) <> 0 Then Begin
    value := value * 10 + round(r / 100);
    result := format('%0.1f%sB', [value / 10, s]);
  End
  Else
    result := inttostr(value) + s + 'B'
End;  

Function NewUserData(aKind: TKind; Const aFolder, aName: String): PUserData;
Begin
  new(result);
  result^.Kind := aKind;
  result^.Folder := aFolder;
  result^.Name := aName;
  result^.Size := 0;
  result^.Files := 0;
  result^.RecursiveFiles := 0;
  result^.Childs := Nil;
End;

Procedure FreeUserData(Var Node: PUserData);
Var
  i: Integer;
Begin
  If Not assigned(Node) Then exit;
  For i := 0 To high(Node^.Childs) Do Begin
    FreeUserData(Node^.Childs[i]);
  End;
  dispose(Node);
  Node := Nil;
End;

Function PathOf(Node: PUserData): String;
Begin
  result := IncludeTrailingPathDelimiter(Node^.Folder + Node^.Name);
End;

(*
 * Searches for the folder aPath in Node and all its subfolders, Nil if not found
 *)

Function FindFolder(Node: PUserData; Const aPath: String): PUserData;
Var
  i: Integer;
Begin
  result := Nil;
  If Not assigned(Node) Then exit;
  If (Node^.Kind <> kFolder) Or (pos(PathOf(Node), aPath) <> 1) Then exit;
  If PathOf(Node) = aPath Then Begin
    result := Node;
    exit;
  End;
  For i := 0 To high(Node^.Childs) Do Begin
    result := FindFolder(Node^.Childs[i], aPath);
    If assigned(result) Then exit;
  End;
End;

(*
 * Sorts by size, biggest first
 *)

Procedure SortBySize(Var Childs: Array Of PUserData; li, re: integer);
Var
  l, r: Integer;
  p: UInt64;
  h: PUserData;
Begin
  If li >= re Then exit;
  p := Childs[(li + re) Div 2]^.Size;
  l := li;
  r := re;
  While l <= r Do Begin
    While Childs[l]^.Size > p Do
      inc(l);
    While Childs[r]^.Size < p Do
      dec(r);
    If l <= r Then Begin
      h := Childs[l];
      Childs[l] := Childs[r];
      Childs[r] := h;
      inc(l);
      dec(r);
    End;
  End;
  SortBySize(Childs, li, r);
  SortBySize(Childs, l, re);
End;

(*
 * Links to other folders must not be followed, otherwise their content is
 * counted multiple times (or endless if the link points to one of its parents).
 *)

Function IsLink(Const sr: TSearchRec): Boolean;
Begin
  result := (sr.Attr And faSymLink{%H-}) <> 0;
{$IFDEF Windows}
  // Other reparse points (e.g. cloud storages) are normal folders
  If result Then Begin
    result := (sr.FindData.dwReserved0 = $A0000003) // IO_REPARSE_TAG_MOUNT_POINT
    Or (sr.FindData.dwReserved0 = $A000000C); // IO_REPARSE_TAG_SYMLINK
  End;
{$ENDIF}
End;

{ TForm1 }

Function TForm1.DefaultElement: TSunBurstChartElement;
Var
  c: TColor;
Begin
  result := DefaultSunBurstChartElement();
  c := Colors[aColor];
  result.Color.BrushColor := c;
  If Red(c) * 3 + Green(c) * 6 + Blue(c) < 1000 Then result.Color.FontColor := clWhite; // readable on dark colors
  result.Color.PenWitdh := 1;
  aColor := (aColor + 1) Mod length(Colors);
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  caption := 'Sequoia view ver. 0.03 by Corpsman';
  // Create the component by hand, so we do not need to register it into the IDE
  SunburstChart1 := TSunburstChart.Create(self);
  SunburstChart1.Name := 'SunburstChart1';
  SunburstChart1.Parent := self;
  SunburstChart1.Top := 100;
  SunburstChart1.Left := 8;
  SunburstChart1.OnResize := @OnChartResize;
  SunburstChart1.OnMouseDown := @OnChartMouseDown;
  SunburstChart1.OnMouseMove := @OnChartMouseMove;
  SunburstChart1.OnDeleteElementsUserData := @OnChartDeleteElementsUserData;
  SunburstChart1.OnBeforeSegmentPaint := @OnChartBeforeSegmentPaint;
  fTree := Nil;
  fCurrent := Nil;
  fScanning := false;
  fAbort := false;
  aStack := Nil;
  edit1.text := '';
  ShowInfo('Please load a directory');
  SunburstChart1.Align := alClient;
  // Wait until the form is visible, reading could take some time
  If ParamCount > 0 Then Application.QueueAsyncCall(@LoadParamDirectory, 0);
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  Application.RemoveAsyncCalls(self);
  SunburstChart1.Clear; // Uses the data of fTree
  FreeUserData(fTree);
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  fAbort := true; // Stop a running ScanDir
End;

Procedure TForm1.LoadParamDirectory(Data: PtrInt);
Begin
  If DirectoryExists(ParamStr(1)) Then Begin
    LoadDirectory(ParamStr(1));
  End;
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Begin
  If DirectoryExists(trim(FileNames[0])) Then Begin
    LoadDirectory(trim(FileNames[0]));
  End;
  If FileExists(trim(FileNames[0])) Then Begin
    LoadDirectory(ExtractFilePath(trim(FileNames[0])));
  End;
End;

Procedure TForm1.ScanDir(Const aDir: String; Node: PUserData);
Var
  sR: TSearchRec;
  child: PUserData;
  cnt: integer;
Begin
  If GetTickCount64() >= fNextUpdate Then Begin
    fNextUpdate := GetTickCount64() + 100;
    StatusBar1.Panels[0].Text := 'reading ..';
    StatusBar1.Panels[1].Text := aDir;
    Application.ProcessMessages;
  End;
  If fAbort Then exit;
  // Without faSymLink links are resolved and can not be detected
  If FindFirstUTF8(aDir + '*', faAnyFile Or faSymLink{%H-}, sr) <> 0 Then Begin
    inc(fUnreadable);
    exit;
  End;
  cnt := 0;
  Try
    Repeat
      If CheckBox1.Checked Then Begin
        If (sr.Attr And faHidden) = faHidden Then Continue;
      End;
      If (sr.Name = '.') Or (sr.Name = '..') Then Continue;
      If cnt > high(Node^.Childs) Then setlength(Node^.Childs, cnt * 2 + 8);
      child := NewUserData(kFile, aDir, sr.Name);
      Node^.Childs[cnt] := child;
      inc(cnt);
      If (sR.Attr And faDirectory = faDirectory) Then Begin
        child^.Kind := kFolder;
        If Not IsLink(sr) Then ScanDir(IncludeTrailingPathDelimiter(adir + sr.Name), child);
        Node^.RecursiveFiles := Node^.RecursiveFiles + child^.RecursiveFiles;
      End
      Else Begin
        child^.Size := sR.Size;
        inc(Node^.RecursiveFiles);
      End;
      Node^.Size := Node^.Size + child^.Size;
    Until fAbort Or (FindNextUTF8(sr) <> 0);
  Finally
    FindCloseUTF8(sr);
  End;
  setlength(Node^.Childs, cnt);
  Node^.Files := cnt;
  SortBySize(Node^.Childs, 0, cnt - 1);
End;

Procedure TForm1.LoadDirectory(Const aDirectory: String);
Var
  Dir: String;
Begin
  If fScanning Then exit;
  Dir := IncludeTrailingPathDelimiter(aDirectory);
  ShowInfo('Reading directory ..');
  fCurrent := Nil;
  FreeUserData(fTree);
  fTree := NewUserData(kFolder,
    IncludeTrailingPathDelimiter(ExtractFileDir(ExcludeTrailingPathDelimiter(Dir))),
    ExtractFileName(ExcludeTrailingPathDelimiter(Dir)));
  fAbort := false;
  fUnreadable := 0;
  fNextUpdate := GetTickCount64() + 100;
  fScanning := true;
  GroupBox1.Enabled := false;
  Button3.Caption := 'Stop';
  Try
    ScanDir(Dir, fTree);
  Finally
    fScanning := false;
    GroupBox1.Enabled := true;
    Button3.Caption := 'Load';
  End;
  ShowFolder(fTree);
End;

Procedure TForm1.ShowFolder(Node: PUserData);
Begin
  SunburstChart1.Clear;
  fCurrent := Node;
  edit1.text := ExcludeTrailingPathDelimiter(PathOf(Node));
  If edit1.text = '' Then edit1.text := PathDelim; // The root directory on Linux
  aColor := 0;
  AddToChart(Nil, Node);
  OnChartMouseMove(Nil, [], -1, -1);
  SunburstChart1.Invalidate;
End;

(*
 * Shows only aText in the chart
 *)

Procedure TForm1.ShowInfo(Const aText: String);
Var
  e: TSunBurstChartElement;
Begin
  SunburstChart1.Clear;
  aColor := 0;
  e := DefaultElement;
  e.Caption := aText;
  SunburstChart1.AddChildElement(Nil, e);
End;

(*
 * Adds Node and all its childs that are big enough to be seen. The chart can
 * not handle folders with 10000's of files.
 *)

Procedure TForm1.AddToChart(ParentElement: PSunBurstChartElement;
  Node: PUserData);
Var
  e: TSunBurstChartElement;
  p: PSunBurstChartElement;
  Rest: PUserData;
  i, j: Integer;
Begin
  e := DefaultElement;
  e.Value := Node^.Size;
  If ParentElement = Nil Then e.Value := max(1, Node^.Size); // Show at least the empty folder
  e.UserData := Node;
  p := SunburstChart1.AddChildElement(ParentElement, e);
  For i := 0 To high(Node^.Childs) Do Begin
    If (Node^.Childs[i]^.Size > 0) And (Node^.Childs[i]^.Size >= fCurrent^.Size Div MinPart) Then Begin
      AddToChart(p, Node^.Childs[i]);
    End
    Else Begin
      // Childs is sorted, so all remaining are to small
      Rest := NewUserData(kRest, PathOf(Node), '');
      For j := i To high(Node^.Childs) Do Begin
        Rest^.Size := Rest^.Size + Node^.Childs[j]^.Size;
      End;
      Rest^.Files := Node^.Files - i;
      If (Rest^.Size > 0) And (Rest^.Size >= fCurrent^.Size Div MinPart) Then Begin
        e := DefaultElement;
        e.Color.BrushColor := clSilver;
        e.Color.FontColor := clBlack;
        e.Value := Rest^.Size;
        e.UserData := Rest;
        SunburstChart1.AddChildElement(p, e);
      End
      Else Begin
        FreeUserData(Rest);
      End;
      break;
    End;
  End;
End;

(*
 * Labels all segments which are big enough
 *)

Procedure TForm1.OnChartBeforeSegmentPaint(Sender: TObject;
  Const aElement: PSunBurstChartElement);

  Function Fits(aWidth, aHeight: integer): Boolean;
  Var
    c, s: extended;
    a, r, x, y, d: Single;
    i, j: Integer;
  Begin
    result := false;
    a := (aElement^.AbsStartAngle + aElement^.AbsEndAngle) / 2;
    r := (aElement^.Level + 0.5) * aElement^.LevelRadius;
    SinCos(a, s, c);
    For i := -1 To 1 Do Begin
      For j := -1 To 1 Do Begin
        x := r * c + i * (aWidth / 2 + 2);
        y := r * s + j * (aHeight / 2 + 1);
        d := sqrt(sqr(x) + sqr(y));
        If (d < aElement^.Level * aElement^.LevelRadius) Or (d > (aElement^.Level + 1) * aElement^.LevelRadius) Then exit;
        d := abs(ArcTan2(y, x) - a);
        If d > pi Then d := abs(2 * pi - d);
        If d > (aElement^.AbsEndAngle - aElement^.AbsStartAngle) / 2 Then exit;
      End;
    End;
    result := true;
  End;

Var
  ud: PUserData;
  aName, aSize: String;
  w, h: Integer;
Begin
  ud := aElement^.UserData;
  If Not assigned(ud) Then exit;
  aName := ud^.Name;
  If ud^.Kind = kRest Then aName := format('%d small', [ud^.Files]);
  If aName = '' Then aName := ud^.Folder; // Root directory
  aSize := FileSizeToString(ud^.Size);
  w := SunburstChart1.Canvas.TextWidth(aName);
  h := SunburstChart1.Canvas.TextHeight('8');
  If (aElement^.Level = 0) Or Fits(max(w, SunburstChart1.Canvas.TextWidth(aSize)), 2 * h) Then Begin
    aElement^.Caption := aName + LineEnding + aSize;
  End
  Else Begin
    If Fits(w, h) Then Begin
      aElement^.Caption := aName;
    End
    Else Begin
      aElement^.Caption := '';
    End;
  End;
End;

Procedure TForm1.OnChartResize(Sender: Tobject);
Begin
  SunburstChart1.PieCenter := point(SunburstChart1.Width Div 2, SunburstChart1.Height Div 2);
  SunburstChart1.PieRadius := min(SunburstChart1.Width / 2, SunburstChart1.Height / 2) - 10;
  SunburstChart1.Invalidate;
End;

Procedure TForm1.OnChartMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  segment: PSunBurstChartElement;
  ud: PUserData;
  s: String;
Begin
  If fScanning Then exit;
  If ssleft In shift Then Begin
    If SunburstChart1.GetSegmentAtPos(x, y, segment) Then Begin
      ud := segment^.UserData;
      If Not assigned(ud) Then exit;
      If ud^.Kind = kRest Then ud := segment^.Parent^.UserData;
      If (ud^.Kind = kFolder) And (ud <> fCurrent) Then Begin
        setlength(aStack, high(aStack) + 2);
        aStack[high(aStack)] := PathOf(fCurrent);
        ShowFolder(ud);
        OnChartMouseMove(sender, [], x, y);
      End;
    End;
  End;
  If ssRight In shift Then Begin
    If high(aStack) <> -1 Then Begin
      s := aStack[high(aStack)];
      setlength(aStack, high(aStack));
      ud := FindFolder(fTree, s);
      If assigned(ud) Then Begin
        ShowFolder(ud);
        OnChartMouseMove(sender, [], x, y);
      End
      Else Begin
        LoadDirectory(s);
      End;
    End;
  End;
End;

Procedure TForm1.OnChartMouseMove(Sender: TObject; Shift: TShiftState; X,
  Y: Integer);
Var
  segment: PSunBurstChartElement;
  ud: PUserData;
  s: String;
Begin
  If fScanning Or Not assigned(fCurrent) Then exit;
  If SunburstChart1.GetSegmentAtPos(x, y, segment) Then Begin
    ud := segment^.UserData;
    If Not assigned(ud) Then exit;
    StatusBar1.Panels[0].Text := format('%s (%0.1f%%)', [FileSizeToString(ud^.Size), ud^.Size * 100 / max(1, fCurrent^.Size)]);
    Case ud^.Kind Of
      kFile: StatusBar1.Panels[1].Text := ud^.Folder + ud^.Name;
      kFolder: StatusBar1.Panels[1].Text := format('%s   [%d entries, %d files in total]', [ud^.Folder + ud^.Name, ud^.Files, ud^.RecursiveFiles]);
      kRest: StatusBar1.Panels[1].Text := format('%s   [%d small files / folders]', [ud^.Folder, ud^.Files]);
    End;
  End
  Else Begin
    StatusBar1.Panels[0].Text := FileSizeToString(fCurrent^.Size);
    s := 'Left click: zoom into folder, right click: back';
    If fUnreadable > 0 Then s := format('%d folders could not be read. ', [fUnreadable]) + s;
    If fAbort Then s := 'Reading was stopped, sizes are incomplete. ' + s;
    StatusBar1.Panels[1].Text := s;
  End;
End;

Procedure TForm1.OnChartDeleteElementsUserData(Sender: TObject;
  aUserData: Pointer);
Var
  userData: PUserData;
Begin
  userData := aUserData;
  If userData^.Kind = kRest Then FreeUserData(userData); // Everything else belongs to fTree
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  If DirectoryExists(Edit1.Text) Then Begin
    LoadDirectory(IncludeTrailingPathDelimiter(Edit1.text));
  End
  Else Begin
    If Edit1.Text <> '' Then showmessage(format('Error, directory "%s" not found.', [Edit1.Text]));
  End;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  If fScanning Then Begin
    fAbort := true;
    exit;
  End;
  If DirectoryExists(Edit1.Text) Then SelectDirectoryDialog1.InitialDir := Edit1.Text;
  If SelectDirectoryDialog1.Execute Then Begin
    Edit1.Text := SelectDirectoryDialog1.FileName;
    button2.Click;
  End;
End;

Procedure TForm1.CheckBox1Click(Sender: TObject);
Begin
  button2.Click;
End;

Procedure TForm1.Edit1KeyPress(Sender: TObject; Var Key: char);
Begin
  If key = #13 Then Begin
    key := #0; // Reading changes the focus, the next control shall not get the Return
    button2.Click;
  End;
End;

End.

