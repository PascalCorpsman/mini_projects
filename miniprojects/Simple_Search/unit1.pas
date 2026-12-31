(******************************************************************************)
(* Simple Search                                                   ??.??.???? *)
(*                                                                            *)
(* Version     : 0.14                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : A Windows 98 Style search dialog                             *)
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
(* Known Issues: Das Drag & Drop nach draußen ist noch nicht optimal, aber    *)
(*                  geht                                                      *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*                                                                            *)
(*               0.02 - Versuch Regex zu integrieren, die regex Klasse scheint*)
(*                        aber nicht korrekt zu arbeiten, deswegen inaktiv ...*)
(*                      Umstellen InFile Search auf TMemorystream             *)
(*                      Einbaun Zeitmessung der Suche                         *)
(*               0.03 - StayOnTop Option, OnKeypress auch im Scan in          *)
(*               0.04 - Drag Drop von Dateinamen aus der Anwendung in andere  *)
(*                        Rein.                                               *)
(*               0.05 - UTF8 Zeichen in Dateinamen wurden falsch behandelt.   *)
(*               0.06 - Suche nach xy.exe hatte die Datei nicht gefunden      *)
(*                        obwohl es sie gab.                                  *)
(*                      Bei jedem neuen Unterverzeichnisscan ein              *)
(*                        Application.processmessages (dann friert die        *)
(*                        Anwendung nicht ein, wenn lange nichts gefunden     *)
(*                        wird)                                               *)
(*                      Bessere Ausgabe in der Statusbar.                     *)
(*                      Exportiere Dateiliste                                 *)
(*               0.07 - Anpassung Auswertung Parameter, damit das ganze mit   *)
(*                        Caja geht                                           *)
(*               0.08 - Freischalten multiselect, delete                      *)
(*               0.09 - Suchen Ersetzen auf Dateinamen Ebene                  *)
(*               0.10 - Copy Filefolder                                       *)
(*               0.11 - Anzeigen Löschen                                      *)
(*               0.12 - Copy selected to                                      *)
(*               0.13 - do not follow symlinks                                *)
(*               0.14 - Adjust file name pattern matching to be mor flexible  *)
(*                                                                            *)
(* Missing Features: Exclude beim Suchen                                      *)
(*                                                                            *)
(******************************************************************************)

Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, lazFileUtils, lazutf8, Forms, Controls, Graphics, Dialogs, StdCtrls,
  LCLType, Menus, ComCtrls, Regex, NativeDnD;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    ListBox1: TListBox;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    SaveDialog1: TSaveDialog;
    SelectDirectoryDialog1: TSelectDirectoryDialog;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    StatusBar1: TStatusBar;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Edit2KeyPress(Sender: TObject; Var Key: char);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
  private
    { private declarations }
    Procedure DragFileListEvent(Sender: TObject; FileList: TStringList);
    Procedure CopyOrMoveSelectedFiles(Move: Boolean);
  public
    { public declarations }
    Procedure AddFile(Filename: String);
    Procedure ProceedFind(Filename: String);
    Procedure GetFilesInDirectory(ADirectory: String; Const AMask: Tstringlist; ARekursiv: Boolean);
  End;

Var
  Form1: TForm1;
  panik: Boolean;
  CloseAfterScan: Boolean = false;
  UnreadableFiles: Integer; // Anzahl der Dateien, die bei der letzten Suche nicht gelesen werden konnten
  BasePath: String;
  Rex: TRegexEngine;
  fDragDrop: TNativeDragSource;

Implementation

{$R *.lfm}

Uses Clipbrd, LCLIntf, unit2, FileUtil, Masks;

Function HasWildcards(Const aMask: String): Boolean;
Begin
  result := (pos('*', aMask) <> 0) Or (pos('?', aMask) <> 0);
End;

{ TForm1 }

Procedure TForm1.ProceedFind(Filename: String);
  Function lower(b: Byte): Byte;
  Begin
    result := b;
    If (result >= 65) And (result <= 90) Then Begin
      result := result + 32;
    End;
  End;

Var
  f: TFilestream;
  m: TMemoryStream;
  mc, ms: int64;
  s: String;
  sb: Array Of byte;
  b: Byte;
  CaseSensitive: Boolean;
  j, i: Integer;
  searchptrs: Array Of Integer;
Begin
  If edit3.text = '' Then Begin
    AddFile(Filename);
  End
  Else Begin
    If Not (FileExistsUTF8(Filename)) Then exit; // Wenn Filename ein Verzeichnis ist.
    s := Edit3.text;
    CaseSensitive := CheckBox2.Checked;
    If Not CaseSensitive Then Begin
      s := LowerCase(s);
    End;
    sb := Nil;
    setlength(sb, Length(s));
    searchptrs := Nil;
    For i := 0 To high(sb) Do Begin
      sb[i] := ord(s[i + 1]);
    End;
    f := Nil;
    m := TMemoryStream.Create;
    Try
      f := TFileStream.Create(UTF8ToSys(Filename), fmOpenRead Or fmShareDenyNone);
      m.CopyFrom(f, f.Size);
    Except
      // Nicht lesbare Dateien werden nur gezählt, sonst käme beim Suchen ein Dialog je Datei
      inc(UnreadableFiles);
      f.free;
      m.free;
      exit;
    End;
    m.Position := 0;
    f.free;
    ms := m.Size;
    mc := 0;
    b := 0;
    While (mc < ms) And (Not panik) Do Begin
      m.read(b, sizeof(b));
      inc(mc);
      If Not CaseSensitive Then Begin
        b := lower(b);
      End;
      // Das Suchwort wird evtl neu gefunden, jede ÜBereinstimmung mit dem ersten zeichen des Suchworts startet eine neue "Suche"
      If sb[0] = b Then Begin
        setlength(searchptrs, high(searchptrs) + 2);
        searchptrs[high(searchptrs)] := 0;
      End;
      For i := high(searchptrs) Downto 0 Do Begin
        If sb[searchptrs[i]] = b Then Begin
          inc(searchptrs[i]);
          If searchptrs[i] > high(sb) Then Begin
            AddFile(Filename);
            //closefile(f);
            m.free;
            setlength(sb, 0);
            setlength(searchptrs, 0);
            exit;
          End;
        End
        Else Begin
          // Löschen des Aktuellen Such versuchs, hat nicht geklappt
          For j := i To high(searchptrs) - 1 Do
            searchptrs[j] := searchptrs[j + 1];
          setlength(searchptrs, high(searchptrs));
        End;
      End;
    End;
    m.free;
  End;
End;

Procedure TForm1.GetFilesInDirectory(ADirectory: String;
  Const AMask: Tstringlist; ARekursiv: Boolean);
Var
  sr: TSearchRec;
  t: String;
{$IFDEF Linux}
  s: RawByteString;
{$ENDIF}
  dummy1, dummy2, i: integer;
  b: Boolean;
Begin
  If panik Then exit;
  Application.ProcessMessages;
{$IFDEF Linux}
  s := '';
{$ENDIF}
  // Include Trailing Backslash
  ADirectory := IncludeTrailingPathDelimiter(ADirectory);
  // Suchen der Dateien im Ordner
  If (FindFirstUTF8(ADirectory + '*', faAnyFile And faDirectory, SR) = 0) Then Begin
    Repeat
      // Dank dieser Variante sind wir case insensitiv, obwohl es das Betriebsystem eventuell ist !
      For i := 0 To amask.count - 1 Do Begin
        If CheckBox3.Checked Then Begin
          t := ADirectory + SR.Name;
          dummy2 := 0;
          b := Rex.MatchString(t, dummy1, dummy2);
        End
        Else Begin
          t := lowercase(ADirectory + SR.Name);
          b := (amask[i] = '*') Or
            (pos(amask[i], t) <> 0) Or
            (HasWildcards(amask[i]) And MatchesMask(lowercase(SR.Name), amask[i]));
        End;
        If b Then Begin
          If (SR.Name <> '.') And (SR.Name <> '..') Then Begin
            StatusBar1.Panels[0].Text := copy(ADirectory + SR.Name, length(BasePath), length(ADirectory + SR.Name));
            ProceedFind(ADirectory + SR.Name);
            Application.ProcessMessages;
          End;
          break; // Sonst wird die Datei für jede passende Maske einmal gelistet
        End;
      End;
      (*
       * Rekursiver Abstieg
       *)
      If ARekursiv Then Begin
        If (SR.Name <> '.') And (SR.Name <> '..') And (SR.Attr And FaDirectory = FaDirectory) Then Begin
{$IFDEF Linux}
          If Not FileGetSymLinkTarget(ADirectory + SR.Name, s) Then Begin // Kein Symlink gefunden
{$ENDIF}
            GetFilesInDirectory(ADirectory + SR.Name, AMask, True);
{$IFDEF Linux}
          End;
{$ENDIF}
        End;
      End;
    Until (FindNextUTF8(SR) <> 0) Or panik;
  End;
  FindCloseUTF8(SR);
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Begin
  If length(FileNames) <> 0 Then Begin
    If Not DirectoryExistsUTF8(FileNames[0]) Then Begin
      edit1.text := ExtractFilePath(FileNames[0]);
      edit2.text := ExtractFileExt(FileNames[0]);
    End
    Else Begin
      edit1.text := IncludeTrailingPathDelimiter(FileNames[0]);
      edit2.text := '*';
    End;
  End;
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  edit2.SetFocus;
End;

Procedure TForm1.MenuItem10Click(Sender: TObject);
Var
  sl: TStringList;
  i: Integer;
Begin
  // Copy Foldername
  sl := TStringList.Create;
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      sl.add(ExtractFilePath(ListBox1.Items[i]));
    End;
  End;
  Clipboard.AsText := sl.CommaText;
  sl.free;
End;

Procedure TForm1.CopyOrMoveSelectedFiles(Move: Boolean);
Const
  verb: Array[Boolean] Of String = ('copy', 'move');
  done: Array[Boolean] Of String = ('Copied', 'Moved');
Var
  ok: Boolean;
  p, sou, Des: String;
  c, i, answer: Integer;
Begin
  If ListBox1.SelCount = 0 Then Begin
    showmessage('Error nothing selected.');
    exit;
  End;
  If SelectDirectoryDialog1.Execute Then Begin
    p := IncludeTrailingPathDelimiter(SelectDirectoryDialog1.FileName);
    c := 0;
    answer := mrNone;
    For i := 0 To ListBox1.Items.Count - 1 Do Begin
      If ListBox1.Selected[i] Then Begin
        sou := ListBox1.Items[i];
        Des := p + ExtractFileName(ListBox1.Items[i]);
        If CompareFilenames(sou, Des) = 0 Then Continue; // Ist schon dort
        // Gleiche Dateinamen aus verschiedenen Ordnern dürfen sich nicht ungefragt überschreiben
        If FileExistsUTF8(Des) And (answer <> mrYesToAll) Then Begin
          If answer <> mrNoToAll Then
            answer := MessageDlg('Overwrite', Des + LineEnding + 'already exists, overwrite ?', mtConfirmation, [mbYes, mbNo, mbYesToAll, mbNoToAll, mbCancel], 0);
          If answer In [mrCancel, mrClose, mrNone] Then break;
          If answer In [mrNo, mrNoToAll] Then Continue;
        End;
        If Move Then Begin
          // RenameFile geht nicht über Laufwerksgrenzen, dann wird kopiert und gelöscht
          ok := (Not FileExistsUTF8(Des)) And RenameFileUTF8(sou, Des);
          If Not ok Then ok := CopyFile(utf8tosys(sou), utf8tosys(Des), [cffOverwriteFile, cffPreserveTime]) And DeleteFileUTF8(sou);
          If ok Then ListBox1.Items[i] := Des;
        End
        Else Begin
          ok := CopyFile(utf8tosys(sou), utf8tosys(Des));
        End;
        If Not ok Then Begin
          ShowMessage('Error, could not ' + verb[Move] + ': ' + LineEnding +
            '  ' + Sou + LineEnding +
            'to ' + LineEnding +
            '  ' + des);
        End
        Else Begin
          inc(c);
        End;
      End;
    End;
    showmessage(format('%s %d files.', [done[Move], c]));
  End;
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Begin
  CopyOrMoveSelectedFiles(false);
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  CopyOrMoveSelectedFiles(true);
End;

Procedure TForm1.MenuItem1Click(Sender: TObject);
Var
  sl: TStringList;
  i: Integer;
Begin
  // Copy Filename
  sl := TStringList.Create;
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      sl.add(ListBox1.Items[i]);
    End;
  End;
  Clipboard.AsText := sl.CommaText;
  sl.free;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Var
  i: integer;
Begin
  // Open Containing Folder
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      OpenURL(ExtractFilePath(ListBox1.Items[i]));
    End;
  End;
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Var
  i: integer;
Begin
  // Öffne Datei
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      OpenURL(ListBox1.Items[i]);
    End;
  End;
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Stay on Top
  MenuItem4.Checked := Not MenuItem4.Checked;
  If MenuItem4.Checked Then Begin
    form1.FormStyle := fsSystemStayOnTop;
  End
  Else Begin
    form1.FormStyle := fsNormal;
  End;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  // Export found list
  If SaveDialog1.Execute Then Begin
    ListBox1.Items.SaveToFile(SaveDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Var
  i: Integer;
  error: String;
Begin
  // Delete
  If ListBox1.SelCount = 0 Then exit;
  If MessageDlg('Delete', format('Delete %d selected file(s) from disk ?', [ListBox1.SelCount]), mtConfirmation, [mbYes, mbNo], 0, mbNo) <> mrYes Then exit;
  error := '';
  For i := ListBox1.Items.Count - 1 Downto 0 Do Begin
    If ListBox1.Selected[i] Then Begin
      If DeleteFileUTF8(ListBox1.Items[i]) Then Begin
        ListBox1.Items.Delete(i);
      End
      Else Begin
        error := error + LineEnding + ListBox1.Items[i];
      End;
    End;
  End;
  If error <> '' Then Begin
    showmessage('Error unable to delete: ' + error);
  End;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Var
  i: integer;
Begin
  // Select all
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    ListBox1.Selected[i] := true;
  End;
End;

Procedure TForm1.MenuItem9Click(Sender: TObject);
Var
  i, c: integer;
Begin
  c := 0;
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      inc(c);
      break;
    End;
  End;
  If c = 0 Then Begin
    showmessage('Error nothing selected.');
    exit;
  End;
  form2.Edit1Change(Nil);
  form2.ActiveControl := form2.Edit1;
  form2.ShowModal;
End;

Procedure TForm1.DragFileListEvent(Sender: TObject; FileList: TStringList);
Var
  i: Integer;
Begin
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      FileList.Add(ListBox1.Items[i]);
    End;
  End;
End;

Procedure TForm1.AddFile(Filename: String);
Begin
  ListBox1.Items.Add(Filename);
  If (ListBox1.ItemIndex = -1) Or (ListBox1.ItemIndex = ListBox1.Items.Count - 2) Then
    ListBox1.TopIndex := ListBox1.Items.Count - 1;
  Application.ProcessMessages;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  param: String;
Begin
  caption := 'Simple scan ver 0.14, by Corpsman, www.Corpsman.de';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Application.Title := caption;
{$IFDEF Linux}
  edit1.text := '/';
{$ELSE}
  edit1.text := 'c:\';
{$ENDIF}
  edit2.text := '';
  edit3.text := '';
  param := trim(ParamStrUTF8(1));
  param := StringReplace(param, '"', '', [rfReplaceAll]);
  param := trim(param);
  If FileExistsUTF8(param) Or DirectoryExistsUTF8(param) Then Begin
    FormDropFiles(self, param);
  End;
  rex := TRegexEngine.Create('');
  fDragDrop := TNativeDragSource.Create(self);
  fDragDrop.Control := ListBox1;
  fDragDrop.OnDragGetFileList := @DragFileListEvent;
End;

Procedure TForm1.Button1Click(Sender: TObject);

  Function prettyTime(val: int64): String;
  Var
    s, e: String;
    v: int64;
  Begin
    If val <= 0 Then Begin
      result := '0.0s';
    End
    Else Begin
      e := 'ms';
      s := '.';
      v := 0;
      If val > 1000 Then Begin // Sekunden
        e := 's';
        v := val Mod 1000;
        val := val Div 1000;
        If val > 60 Then Begin // Minuten
          e := 'm';
          s := ':';
          v := val Mod 60;
          val := val Div 60;
        End;
        If val > 60 Then Begin // Stunden
          e := 'h';
          s := ':';
          v := val Mod 60;
          val := val Div 60;
        End;
      End;
      If v = 0 Then Begin
        result := format('%d%s', [val, e]);
      End
      Else Begin
        result := format('%d%s%0.3d%s', [val, s, v, e]);
      End;
    End;
  End;

Var
  path: String;
  sl: TStringList;
  i: Integer;
  Startime: int64;
  EndTime: int64;
  s: String;
Begin
  If button1.Caption = 'Scan' Then Begin
    If Not DirectoryExistsUTF8(Edit1.Text) Then Begin
      showmessage('Unable to open: ' + Edit1.Text);
      exit;
    End;
    If trim(edit2.text) = '' Then edit2.text := '*';
    button1.Caption := 'Stop';
    StatusBar1.Panels[0].Text := 'Searching..';
    panik := false;
    ListBox1.Clear;
    path := edit1.text;
    sl := Tstringlist.create;
    sl.CommaText := lowercase(Edit2.Text);
    // Abschneiden eines "*" wenn z.B. *.pas steht
    For i := sl.count - 1 Downto 0 Do Begin
      If sl[i] = '' Then Begin // z.B. "*.pas,"
        sl.Delete(i);
        Continue;
      End;
      If sl[i] = '*.*' Then sl[i] := '*';
      If (sl[i][1] = '*') And (length(sl[i]) > 1) And (Not HasWildcards(copy(sl[i], 2, length(sl[i])))) Then Begin
        sl[i] := copy(sl[i], 2, length(sl[i]));
      End;
      // Case Insensitiv suchen
      If Not CheckBox2.Checked Then
        sl[i] := lowercase(sl[i]);
    End;
    If sl.Count = 0 Then sl.Add('*');
    BasePath := path;
    UnreadableFiles := 0;
    If CheckBox3.Checked Then Begin
      rex.RegexString := edit2.text;
    End;
    startime := GetTickCount64;
    Try
      GetFilesInDirectory(path, sl, CheckBox1.Checked);
    Finally
      sl.free;
      button1.Caption := 'Scan';
    End;
    EndTime := GetTickCount64;
    ListBox1.Invalidate;
    s := '';
    If UnreadableFiles <> 0 Then s := format(', %d files not readable', [UnreadableFiles]);
    If panik Then Begin
      StatusBar1.Panels[0].Text := format('Search canceled, %d elements found%s. [Time: %s]', [ListBox1.Items.Count, s, prettyTime(EndTime - Startime)]);
    End
    Else Begin
      StatusBar1.Panels[0].Text := format('Search done, %d elements found%s. [Time: %s]', [ListBox1.Items.Count, s, prettyTime(EndTime - Startime)]);
    End;
    If CloseAfterScan Then close;
  End
  Else Begin
    // Stop
    panik := true;
  End;
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Select folder
  SelectDirectoryDialog1.FileName := Edit1.Text;
  If SelectDirectoryDialog1.Execute Then Begin
    Edit1.Text := SelectDirectoryDialog1.FileName;
  End;
End;

Procedure TForm1.Edit2KeyPress(Sender: TObject; Var Key: char);
Begin
  If key = #13 Then Button1.Click;
  If key = #27 Then panik := true; // Suche abbrechen
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: boolean);
Begin
  If button1.Caption <> 'Scan' Then Begin
    // Erst die laufende Suche beenden, Button1Click schließt dann das Fenster
    panik := true;
    CloseAfterScan := true;
    CanClose := false;
    exit;
  End;
  rex.free;
End;

End.

