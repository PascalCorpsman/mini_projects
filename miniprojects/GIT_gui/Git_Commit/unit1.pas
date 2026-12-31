(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GIT gui                                               *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, PairSplitter,
  ExtCtrls, Grids, Menus;

Const

  (*
   * History: 0.01 = Initialversion (26.11.2023)
   *          0.02 = Added Psoudo Popup Menu to Button1
   *          0.03 = Fix: Lines added / removed was calculated wrong
   *          0.04 = Fix popup menu entry on add to gitignore
   *                 Add: "Clear staging area" button
   *                 FIX: Caretpos of log was not updated
   *                 Add: Create Branch during commit, if requested
   *          0.05 = ADD: "Del" also for folders
   *                 FIX: delete "sort" icon in columncaption after recreate
   *                 ADD: Missing implementation for "select Added" / "select Deleted"
   *                 ADD: Restore manual sorting after Reload
   *          0.06 = ADD: STRG + A in Stringgrid
   *          0.07 = FIX: calculations of selected files when using the filter shortcuts
   *          0.08 = ADD: "edit .gitignore" Button
   *          0.09 = ADD: ability to edit sshCommand
   *          0.10 = ADD: "Reload view" in context menu
   *
   * Icons geladen von: https://peacocksoftware.com/silk
   *)
  DefCaption = ' - Commit - CorpsmanGit ver. 0.10';
  CommitText = 'Commit               | ▼';
  ReCommitText = 'ReCommit           | ▼';
  CommitAndPushText = 'Commit && Push | ▼';

Type
  TBufferListItem = Record
    IndexPath: String;
    IndexStatus: String;
  End;

  TBufferList = Array Of TBufferListItem;

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    CheckBox4: TCheckBox;
    CheckBox5: TCheckBox;
    CheckBox6: TCheckBox;
    CheckBox7: TCheckBox;
    CheckBox8: TCheckBox;
    CheckBox9: TCheckBox;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    ImageList1: TImageList;
    Label1: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    Label13: TLabel;
    Label14: TLabel;
    Label15: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    Memo1: TMemo;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem17: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    PairSplitter1: TPairSplitter;
    PairSplitterSide1: TPairSplitterSide;
    PairSplitterSide2: TPairSplitterSide;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    PopupMenu3: TPopupMenu;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure CheckBox1Click(Sender: TObject);
    Procedure CheckBox4Click(Sender: TObject);
    Procedure CheckBox8Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
    Procedure Label10Click(Sender: TObject);
    Procedure Label4Click(Sender: TObject);
    Procedure Label5Click(Sender: TObject);
    Procedure Label6Click(Sender: TObject);
    Procedure Label7Click(Sender: TObject);
    Procedure Label8Click(Sender: TObject);
    Procedure Label9Click(Sender: TObject);
    Procedure Memo1Change(Sender: TObject);
    Procedure Memo1KeyPress(Sender: TObject; Var Key: char);
    Procedure Memo1KeyUp(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem13Click(Sender: TObject);
    Procedure MenuItem14Click(Sender: TObject);
    Procedure MenuItem15Click(Sender: TObject);
    Procedure MenuItem16Click(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
    Procedure PopupMenu1Popup(Sender: TObject);
    Procedure StringGrid1CheckboxToggled(Sender: TObject; aCol, aRow: Integer;
      aState: TCheckboxState);
    Procedure StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
      BRow: Integer; Var Result: integer);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure StringGrid1KeyPress(Sender: TObject; Var Key: char);
    Procedure StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
      aState: TGridDrawState);
  private
    BeforeAmentTextBakup: String;
    ProjectRoot: String;
    Procedure ReloadStringgridContent;
    Procedure UpdateInfo();
    Procedure CheckEnableCommitButton();

    Function GetSelection(): TBufferList;
    Function GetIndexOfBufferItem(Const Item: TBufferListItem): Integer;
    Procedure Commit();
    Function AddFileToGitIgnore(Const entry: String): Boolean; // True if .gitignore was created
    Procedure UpdateMemoCursor;
    Procedure HideUnversionedFiles;
    Function GetCommitMessage(Const aHash: String): String;
  public
    Procedure LoadCommitInformations();
  End;

Var
  Form1: TForm1;
  Form1ShowOnce: Boolean = true;

Implementation

{$R *.lfm}

Uses ugit_common, FileUtil, LazFileUtils, LazUTF8, uGITOptions, ugitprogress, LCLType, lclintf;

Const
  IndexChecked = 0;
  IndexPath = 1;
  IndexFileExt = 2;
  IndexStatus = 3;

  { TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Var
  aDir: String;
  i: Integer;
Begin
  (*
   * Known Bugs:
   *)
  CheckBox1Click(Nil);
  memo1.clear;
  edit1.text := '';
  aDir := '';
  For i := 1 To Paramcount Do Begin
    If DirectoryExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      aDir := IncludeTrailingPathDelimiter(trim(ParamStrUTF8(i)));
      break;
    End;
    If FileExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      aDir := trim(ParamStrUTF8(i));
      break;
    End;
  End;
  ProjectRoot := GetRepoRoot(aDir);
  If ProjectRoot = '' Then ProjectRoot := AskForRepoRoot(aDir);
  If ProjectRoot = '' Then halt;
  LoadCommitInformations();
  button1.caption := CommitText;
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  If Form1ShowOnce Then Begin
    Form1ShowOnce := false;
    Memo1.SetFocus;
  End;
End;

Procedure TForm1.Label10Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Modified
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[0, i] := BoolToStr(StringGrid1.Cells[3, i] = TextModified, '1', '0');
  End;
  UpdateInfo;
End;

Procedure TForm1.Label4Click(Sender: TObject);
Var
  i: Integer;
Begin
  // All
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.cells[0, i] := '1';
  End;
  UpdateInfo;
End;

Procedure TForm1.Label5Click(Sender: TObject);
Var
  i: Integer;
Begin
  // None
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.cells[0, i] := '0';
  End;
  UpdateInfo;
End;

Procedure TForm1.Label6Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Unversioned
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[0, i] := BoolToStr(StringGrid1.Cells[3, i] = TextNotVersioned, '1', '0');
  End;
  UpdateInfo;
End;

Procedure TForm1.Label7Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Versioned
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[0, i] := BoolToStr(StringGrid1.Cells[3, i] <> TextNotVersioned, '1', '0');
  End;
  UpdateInfo;
End;

Procedure TForm1.Label8Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Added
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[0, i] := BoolToStr(StringGrid1.Cells[3, i] = TextAdded, '1', '0');
  End;
  UpdateInfo;
End;

Procedure TForm1.Label9Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Deleted
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    StringGrid1.Cells[0, i] := BoolToStr(StringGrid1.Cells[3, i] = TextDeleted, '1', '0');
  End;
  UpdateInfo;
End;

Procedure TForm1.Memo1Change(Sender: TObject);
Begin
  CheckEnableCommitButton();
End;

Procedure TForm1.Memo1KeyPress(Sender: TObject; Var Key: char);
Begin
  UpdateMemoCursor();
End;

Procedure TForm1.Memo1KeyUp(Sender: TObject; Var Key: Word; Shift: TShiftState);
Begin
  UpdateMemoCursor();
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Begin
  button1.caption := CommitText;
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  button1.caption := ReCommitText;
End;

Procedure TForm1.MenuItem13Click(Sender: TObject);
Begin
  button1.caption := CommitAndPushText;
End;

Procedure TForm1.MenuItem14Click(Sender: TObject);
Var
  res: TStringList;
Begin
  // Clear Staging area
  res := RunCommand(ProjectRoot, 'git', ['reset', 'HEAD', '--', '.']);
  res.free;
  ReloadStringgridContent();
End;

Procedure TForm1.MenuItem15Click(Sender: TObject);
Var
  j, li, ExitCode: Integer;
  BufferList: TBufferList;
  res: TStringList;
  NeedReload: Boolean;
Begin
  // Unversion file
  BufferList := GetSelection();
  NeedReload := false;
  For j := 0 To high(BufferList) Do Begin
    li := GetIndexOfBufferItem(BufferList[j]);
    If li = -1 Then Continue;
    res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'rm', '--cached', '--', GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li])], ExitCode);
    If ExitCode <> 0 Then ShowMessage(res.Text);
    NeedReload := true;
    res.free;
  End;
  If NeedReload Then Begin
    ReloadStringgridContent();
  End;
End;

Procedure TForm1.MenuItem16Click(Sender: TObject);
Var
  j, li, i, ExitCode: Integer;
  BufferList: TBufferList;
  res: TStringList;
  Added, NeedReload: Boolean;
Begin
  // Unversion and Ignore File
  BufferList := GetSelection();
  NeedReload := false;
  added := false;
  For j := 0 To high(BufferList) Do Begin
    li := GetIndexOfBufferItem(BufferList[j]);
    If li = -1 Then Continue;
    res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'rm', '--cached', '--', GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li])], ExitCode);
    If ExitCode <> 0 Then ShowMessage(res.Text);
    NeedReload := true;
    res.free;
    Added := AddFileToGitIgnore(EscapeGitIgnore(GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li]))) Or added;
  End;
  If NeedReload Then Begin
    ReloadStringgridContent();
    If added Then Begin
      For i := 1 To StringGrid1.RowCount - 1 Do Begin
        If StringGrid1.Cells[IndexPath, i] = '.gitignore' Then Begin
          StringGrid1.Cells[IndexChecked, i] := '1';
          break;
        End;
      End;
    End;
    UpdateInfo();
  End;
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Begin
  ReloadStringgridContent;
End;

Procedure TForm1.MenuItem1Click(Sender: TObject);
Var
  li, j, ExitCode: integer;
  res: TStringList;
  BufferList: TBufferList;
  showWarning, NeedReload: Boolean;
Begin
  // ADD
  showWarning := false;
  NeedReload := false;
  BufferList := GetSelection();
  For j := 0 To high(BufferList) Do Begin
    If BufferList[j].IndexStatus = TextNotVersioned Then Begin
      res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'add', '--', BufferList[j].IndexPath], ExitCode);
      If ExitCode <> 0 Then ShowMessage(res.Text);
      res.free;
      NeedReload := true;
    End
    Else Begin
      showWarning := true;
    End;
  End;
  If NeedReload Then Begin
    ReloadStringgridContent();
    // Da wir die Dateien ja explizit geadded haben wollten tragen wir nun den "Hacken" ein, der duch das ReloadStringgridContent "erhalten" wurde..
    For j := 0 To high(BufferList) Do Begin
      li := GetIndexOfBufferItem(BufferList[j]);
      If (li = -1) Or (BufferList[j].IndexStatus <> TextNotVersioned) Then Continue;
      StringGrid1.Cells[IndexChecked, li] := '1';
      StringGrid1.Row := li; // Select the row that changed :=)
    End;
    UpdateInfo();
  End;
  If showWarning Then Begin
    showmessage('Error, only not versioned files are allowed to be added.');
  End;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Var
  li, i, j, ExitCode: integer;
  res: TStringList;
  pathbakup, s: String;
  BufferList: TBufferList;
Begin
  // Revert
  BufferList := GetSelection();
  // Die Änderungen sind danach unwiederbringlich weg
  s := '';
  For j := 0 To high(BufferList) Do Begin
    If BufferList[j].IndexStatus = TextModified Then s := s + LineEnding + BufferList[j].IndexPath;
  End;
  If (s <> '') And (MessageDlg('Discard all local changes of:' + LineEnding + s + LineEnding + LineEnding + 'This can not be undone.',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then exit;
  For j := 0 To high(BufferList) Do Begin
    li := GetIndexOfBufferItem(BufferList[j]);
    If li = -1 Then Continue;
    Case StringGrid1.Cells[IndexStatus, li] Of
      TextDeleted: Begin // Revert Deleted -> wieder her stellen
          s := ProjectRoot + StringGrid1.Cells[IndexPath, li];
          If FileExistsUTF8(s) Or DirectoryExistsUTF8(s) Then Begin
            // "Unversion file", was auf der Platte liegt darf nicht überschrieben werden -> nur wieder versionieren
            res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'reset', '-q', '--', StringGrid1.Cells[IndexPath, li]], ExitCode);
            If ExitCode <> 0 Then ShowMessage(res.Text);
            res.free;
            ReloadStringgridContent;
            Continue;
          End;
          // HEAD, damit auch bereits gestagte Änderungen zurückgenommen werden
          res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'checkout', 'HEAD', '--', StringGrid1.Cells[IndexPath, li]], ExitCode);
          If ExitCode = 0 Then Begin
            StringGrid1.DeleteColRow(false, li);
            UpdateInfo();
          End
          Else Begin
            ShowMessage(res.Text);
          End;
          res.free;
        End;
      TextModified: Begin // Revert local Changes
          res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'checkout', 'HEAD', '--', StringGrid1.Cells[IndexPath, li]], ExitCode);
          If ExitCode <> 0 Then ShowMessage(res.Text);
          res.free;
          ReloadStringgridContent;
          UpdateInfo();
        End;
      TextAdded: Begin // Revert Add -> nicht mehr versionieren
          pathbakup := StringGrid1.Cells[IndexPath, li];
          res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'reset', '-q', '--', StringGrid1.Cells[IndexPath, li]]);
          res.free;
          ReloadStringgridContent;
          // Da wir die Datei ja explizit nicht geadded haben wollten tragen wir nun den "Hacken" weg, der duch das ReloadStringgridContent "erhalten" wurde..
          For i := 1 To StringGrid1.RowCount - 1 Do Begin
            If StringGrid1.Cells[IndexPath, i] = pathbakup Then Begin
              StringGrid1.Cells[IndexChecked, i] := '0';
              StringGrid1.Row := i; // Select the row that changed :=)
              break;
            End;
          End;
          UpdateInfo();
        End;
    End;
  End;
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Begin
  // Compare with base -> weiter leiten an dbl click
  StringGrid1DblClick(Nil);
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Paste last recent Message
  Memo1.text := GetCommitMessage('HEAD');
End;

Function TForm1.GetCommitMessage(Const aHash: String): String;
Var
  res: TStringList;
  ExitCode: Integer;
Begin
  result := '';
  res := RunCommand(ProjectRoot, 'git', ['log', '-1', '--pretty=%B', aHash, '--'], ExitCode);
  If ExitCode = 0 Then result := res.Text;
  res.free;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Var
  res: TStringList;
  i, ExitCode: Integer;
Begin
  // Paste Recent Messages
  res := RunCommand(ProjectRoot, 'git', ['log', '-25', '--pretty=%h %s'], ExitCode);
  If ExitCode = 0 Then Begin
    i := InputCombo('Paste recent message', 'Please select a commit:', res);
    If i <> -1 Then Begin
      // Der Hash steht am Zeilenanfang
      Memo1.Text := GetCommitMessage(copy(res[i], 1, pos(' ', res[i]) - 1));
    End;
  End
  Else Begin
    showmessage('There are no commits so far.');
  End;
  res.free;
End;

Procedure TForm1.MenuItem7Click(Sender: TObject);
Var
  li, j: integer;
  fn, s: String;
  BufferList: TBufferList;
  needUpdate: Boolean;
Begin
  // Delete
  BufferList := GetSelection();
  needUpdate := false;
  s := '';
  For j := 0 To high(BufferList) Do Begin
    If GetIndexOfBufferItem(BufferList[j]) <> -1 Then s := s + LineEnding + GetNewFileName(BufferList[j].IndexPath, BufferList[j].IndexStatus);
  End;
  If (s = '') Or (MessageDlg('Delete the following files from disk:' + LineEnding + s, mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then exit;
  For j := 0 To high(BufferList) Do Begin
    li := GetIndexOfBufferItem(BufferList[j]);
    If li = -1 Then Continue;
    fn := IncludeTrailingPathDelimiter(ProjectRoot) + GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li]);
    If FileExistsUTF8(fn) Or FileIsSymlink(fn) Then Begin // Bei einem Link nur diesen löschen, nicht den Inhalt des Ziels
      If DeleteFileUTF8(fn) Then Begin
        needUpdate := true;
      End
      Else Begin
        showmessage('Error, could not delete: ' + fn);
      End;
    End
    Else Begin
      If DirectoryExistsUTF8(fn) Then Begin
        If DeleteDirectory(fn, True) Then Begin
          RemoveDirUTF8(fn);
        End;
        needUpdate := true;
      End;
    End;
  End;
  If needUpdate Then Begin
    ReloadStringgridContent;
    UpdateInfo();
  End;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Var
  li, j: integer;
  fn, fo: String;
  BufferList: TBufferList;
Begin
  // Open Folder
  BufferList := GetSelection();
  For j := 0 To high(BufferList) Do Begin
    li := GetIndexOfBufferItem(BufferList[j]);
    If li = -1 Then Continue;
    fn := IncludeTrailingPathDelimiter(ProjectRoot) + GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li]);
    fo := ExtractFileDir(fn);
    OpenDocument(fo);
  End;
End;

Procedure TForm1.MenuItem9Click(Sender: TObject);
Var
  i, j: Integer;
  added, showWarning, NeedReload: Boolean;
  BufferList: TBufferList;
  entry: String;
Begin
  // Add to Git Ignore
  BufferList := GetSelection();
  showWarning := false;
  NeedReload := false;
  added := false;
  For j := 0 To high(BufferList) Do Begin
    If BufferList[j].IndexStatus = TextNotVersioned Then Begin
      entry := BufferList[j].IndexPath;
      If Sender = MenuItem10 Then Begin
        entry := ExtractFileExt(entry);
        If entry = '' Then Continue; // "*" würde alles ignorieren
        entry := '*' + EscapeGitIgnore(entry);
      End
      Else Begin
        entry := EscapeGitIgnore(entry);
      End;
      added := AddFileToGitIgnore(entry) Or added;
      NeedReload := true;
    End
    Else Begin
      showWarning := true;
    End;
  End;
  If NeedReload Then Begin
    ReloadStringgridContent;
    // Wir wollten ja den Ignore -> also Adden wir die .gitignore
    If added Then Begin
      For i := 1 To StringGrid1.RowCount - 1 Do Begin
        If StringGrid1.Cells[IndexPath, i] = '.gitignore' Then Begin
          StringGrid1.Cells[IndexChecked, i] := '1';
          break;
        End;
      End;
    End;
    UpdateInfo();
  End;
  If showWarning Then Begin
    showmessage('Error, only un versioned files can be ignored.');
  End;
End;

Procedure TForm1.PopupMenu1Popup(Sender: TObject);
Var
  li: integer;
Begin
  // Prüfen auf was das Popup erstellt wurde ..
  li := StringGrid1.Selection.Top;
  MenuItem1.Visible := false; // ADD
  MenuItem2.Visible := false; // Revert
  MenuItem15.Visible := false; // Unversion file
  MenuItem16.Visible := false; // Unversion and ignore file
  MenuItem6.Visible := false; // Add to Git Ignore
  If li > 0 Then Begin
    If StringGrid1.Selection.Top = StringGrid1.Selection.Bottom Then Begin
      MenuItem9.Caption := StringGrid1.Cells[IndexPath, li];
      MenuItem10.Caption := '*' + StringGrid1.Cells[IndexFileExt, li];
      MenuItem10.Visible := StringGrid1.Cells[IndexFileExt, li] <> ''; // "*" würde alles ignorieren
    End
    Else Begin
      MenuItem9.Caption := 'By name';
      MenuItem10.Caption := 'By extension';
      MenuItem10.Visible := true;
    End;
    Case StringGrid1.Cells[IndexStatus, li] Of
      TextDeleted: MenuItem2.Visible := true;
      TextNotVersioned: Begin
          MenuItem1.Visible := true;
          MenuItem6.Visible := true;
        End;
      TextAdded: MenuItem2.Visible := true;
      TextModified: MenuItem2.Visible := true;
    End;
    If (StringGrid1.Cells[IndexStatus, li] <> TextNotVersioned) And
      (StringGrid1.Cells[IndexStatus, li] <> TextConflicted) Then MenuItem15.Visible := true;
    MenuItem16.Visible := MenuItem15.Visible;
  End
  Else Begin
    // TODO: Verhindern dass das Popup kommt ?
  End;
End;

Procedure TForm1.StringGrid1CheckboxToggled(Sender: TObject; aCol,
  aRow: Integer; aState: TCheckboxState);
Begin
  UpdateInfo();
End;

Procedure TForm1.StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
  BRow: Integer; Var Result: integer);
Begin
  Case ACol Of
    IndexChecked: Begin
        result := strtointdef(StringGrid1.Cells[ACol, arow], 0) - strtointdef(StringGrid1.Cells[BCol, brow], 0);
      End
  Else Begin
      result := CompareStr(StringGrid1.Cells[acol, arow], StringGrid1.Cells[bcol, brow]);
    End;
  End;
  If StringGrid1.SortOrder = soDescending Then Begin
    result := -Result;
  End;
End;

Procedure TForm1.StringGrid1DblClick(Sender: TObject);
Var
  li: integer;
  res: TStringList;
  fn: String;
Begin
  // Diff Anzeigen
  // TODO: Support Multiple Lines !
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit;
  Case StringGrid1.Cells[IndexStatus, li] Of
    TextModified: Begin
        If GetEffectiveRepoSettings(ProjectRoot).DiffTool <> '' Then Begin
          res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'difftool', '--no-prompt', 'HEAD', '--', StringGrid1.Cells[IndexPath, li]]);
          res.free;
        End
        Else Begin
          showmessage('Error, no difftool set. Click on "Options" to set one (e.g. meld or kdiff3).');
        End;
      End;
    TextDeleted: Begin
        // Die Datei ist gelöscht -> wir müssen sie geschwind laden damit wir sie anzeigen können
        fn := GetTempFileName;
        fn := ChangeFileExt(fn, StringGrid1.Cells[IndexFileExt, li]);
        res := RunCommand(ProjectRoot, 'git', ['show', 'HEAD:' + StringGrid1.Cells[IndexPath, li]]);
        res.SaveToFile(fn);
        res.free;
        OpenDocument(fn);
        // TODO: Theoretisch sollte man das TMP-File nachdem OpenDocument fertig ist auch wieder löschen ...
      End
  Else Begin
      OpenDocument(IncludeTrailingPathDelimiter(ProjectRoot) + GetNewFileName(StringGrid1.Cells[IndexPath, li], StringGrid1.Cells[IndexStatus, li]));
    End;
  End;
End;

Procedure TForm1.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  // Neu Einlesen des Quellverzeichnisses
  If key = VK_F5 Then Begin
    ReloadStringgridContent;
  End;
  If (ssCtrl In Shift) And (key = VK_A) Then Begin
    StringGrid1.Selection := Rect(0, 1, StringGrid1.ColCount - 1, StringGrid1.RowCount - 1);
    StringGrid1.Invalidate;
  End;
End;

Procedure TForm1.StringGrid1KeyPress(Sender: TObject; Var Key: char);
Begin
  // Unter Windows gehts, unter Linux muss das von Hand gemacht werden *g*
  If (key = #32) And (StringGrid1.Selection.Top <> -1) Then Begin
    If StringGrid1.Cells[0, StringGrid1.Selection.Top] = '1' Then Begin
      StringGrid1.Cells[0, StringGrid1.Selection.Top] := '0';
    End
    Else Begin
      StringGrid1.Cells[0, StringGrid1.Selection.Top] := '1';
    End;
    StringGrid1.Invalidate;
    // Evtl, hat sich ein Checked geändert
    UpdateInfo;
  End;
End;

Procedure TForm1.StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
  aState: TGridDrawState);
Begin
  If arow = 0 Then Begin
    StringGrid1.canvas.Font.Color := clblack;
  End
  Else Begin
    Case StringGrid1.Cells[IndexStatus, arow] Of
      TextModified: StringGrid1.canvas.Font.Color := clblue;
      TextAdded: StringGrid1.canvas.Font.Color := clPurple;
      TextDeleted: StringGrid1.canvas.Font.Color := clMaroon;
      TextConflicted: StringGrid1.canvas.Font.Color := clRed;
    Else
      StringGrid1.canvas.Font.Color := clblack;
    End;
    If arow = StringGrid1.Selection.Top Then Begin
      StringGrid1.canvas.Font.Color := clWhite;
    End;
  End;
End;

Procedure TForm1.LoadCommitInformations;
Var
  r: TCommitInformations;
  i: Integer;
  bUnversioned, bVersioned, bAdded, bDeleted, bModified: Boolean;
Begin
  r := GetCommitInformations(ProjectRoot, '0000000000000000000000000000000000000000');
  caption := r.RepoRoot + DefCaption;
  Label15.caption := r.BranchSelector.Local;
  StringGrid1.RowCount := length(r.CommitFileInfo) + 1;
  bUnversioned := false;
  bVersioned := false;
  bAdded := false;
  bDeleted := false;
  bModified := false;
  For i := 0 To high(r.CommitFileInfo) Do Begin
    StringGrid1.Cells[0, i + 1] := BoolToStr(Not (r.CommitFileInfo[i].Status In [csNotVersioned, csConflicted]), '1', '0');
    StringGrid1.Cells[1, i + 1] := r.CommitFileInfo[i].FileName;
    StringGrid1.Cells[2, i + 1] := ExtractFileExt(r.CommitFileInfo[i].FileName);
    StringGrid1.Cells[3, i + 1] := StatusToString(r.CommitFileInfo[i].Status);
    StringGrid1.Cells[4, i + 1] := inttostr(r.CommitFileInfo[i].LinesAdded);
    StringGrid1.Cells[5, i + 1] := inttostr(r.CommitFileInfo[i].LinesRemoved);
    bUnversioned := bUnversioned Or (r.CommitFileInfo[i].Status = csNotVersioned);
    bVersioned := bVersioned Or (r.CommitFileInfo[i].Status = csModified)
      Or (r.CommitFileInfo[i].Status = csAddedWithModifications)
      Or (r.CommitFileInfo[i].Status = csModifiedWithFurtherModifications)
      Or (r.CommitFileInfo[i].Status = csAdded)
      Or (r.CommitFileInfo[i].Status = csDeleted)
      Or (r.CommitFileInfo[i].Status = csRenamed)
      Or (r.CommitFileInfo[i].Status = csCopied);
    badded := bAdded Or (r.CommitFileInfo[i].Status = csAdded);
    bDeleted := bDeleted Or (r.CommitFileInfo[i].Status = csDeleted);
    bModified := bModified Or (r.CommitFileInfo[i].Status = csModified)
      Or (r.CommitFileInfo[i].Status = csAddedWithModifications)
      Or (r.CommitFileInfo[i].Status = csModifiedWithFurtherModifications);
  End;
  label6.Enabled := bUnversioned;
  label7.Enabled := bVersioned;
  label8.Enabled := bAdded;
  label9.Enabled := bDeleted;
  label10.Enabled := bModified;
  If Not CheckBox8.Checked Then HideUnversionedFiles;
  StringGrid1.AutoSizeColumns;
  StringGrid1.ColWidths[0] := Scale96ToForm(50); // Das Autosize scheitert bei der "Checkbox" Spalte
  CheckEnableCommitButton();
  UpdateInfo();
End;

Procedure TForm1.UpdateInfo;
Var
  i, cnt: integer;
Begin
  cnt := 0;
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    If StringGrid1.cells[0, i] = '1' Then Begin
      inc(cnt);
    End;
  End;
  label13.caption := format('%d files selected, %d files total', [cnt, StringGrid1.RowCount - 1]);
End;

Procedure TForm1.ReloadStringgridContent;
Var
  i: Integer;
  j, sc: Integer;
  bakup: Array Of Record
    Checked: String;
    Path: String;
    NotVersioned: Boolean;
  End;
  s, selection: String;
Begin
  sc := StringGrid1.SortColumn;
  If StringGrid1.Selection.Top > 0 Then Begin
    selection := StringGrid1.Cells[IndexPath, StringGrid1.Selection.Top];
  End
  Else Begin
    selection := '';
  End;
  s := Memo1.Text;
  // Speichern des "Checked" und Unchecked Status
  bakup := Nil;
  setlength(bakup, StringGrid1.RowCount - 1);
  For i := 0 To high(bakup) Do Begin
    bakup[i].Checked := StringGrid1.Cells[IndexChecked, i + 1];
    bakup[i].Path := StringGrid1.Cells[IndexPath, i + 1];
    bakup[i].NotVersioned := StringGrid1.Cells[IndexStatus, i + 1] = TextNotVersioned;
  End;
  // Neu Laden
  LoadCommitInformations;
  // Wieder Herstellen von "allem" was geht
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    For j := 0 To high(bakup) Do Begin
      // Nach "Unversion file" gibt es die Datei 2 mal (Deleted und Unknown), angehakt bleiben darf nur die 1.
      If (bakup[j].Path = StringGrid1.Cells[IndexPath, i]) And
        (bakup[j].NotVersioned = (StringGrid1.Cells[IndexStatus, i] = TextNotVersioned)) Then Begin
        StringGrid1.Cells[IndexChecked, i] := bakup[j].Checked;
        break;
      End;
    End;
  End;
  Memo1.Text := s;
  UpdateInfo();
  If sc <> -1 Then Begin
    StringGrid1.SortColRow(true, sc);
  End;
  If selection <> '' Then Begin
    For i := 0 To StringGrid1.RowCount - 1 Do Begin
      If StringGrid1.Cells[IndexPath, i] = selection Then Begin
        StringGrid1.TopRow := i;
        StringGrid1.Row := i;
        StringGrid1.Invalidate;
        break;
      End;
    End;
  End;
End;

Procedure TForm1.CheckBox1Click(Sender: TObject);
Begin
  edit1.Visible := CheckBox1.Checked;
End;

Procedure TForm1.CheckBox4Click(Sender: TObject);
Var
  allowed: Boolean;
  i: Integer;
Begin
  If CheckBox4.Checked Then Begin
    BeforeAmentTextBakup := Memo1.Text; // Auch das Checked := false unten stellt den Text wieder her
    // Das Ammend, geht nur, wenn keine Modifizierten / Geaddedet, Gelöschten .. Dateien da sind
    allowed := true;
    For i := 1 To StringGrid1.RowCount - 1 Do Begin
      If StringGrid1.Cells[IndexStatus, i] = TextAdded Then allowed := false;
      If StringGrid1.Cells[IndexStatus, i] = TextModified Then allowed := false;
      If StringGrid1.Cells[IndexStatus, i] = TextDeleted Then allowed := false;
      If StringGrid1.Cells[IndexStatus, i] = TextRenamed Then allowed := false;
      If StringGrid1.Cells[IndexStatus, i] = TextCopied Then allowed := false;
      If StringGrid1.Cells[IndexStatus, i] = TextConflicted Then allowed := false;
    End;
    If Not allowed Then Begin
      CheckBox4.Checked := false;
      ShowMessage('Amend the last commit message is only allowed if there is nothing staged.');
      exit;
    End;
    MenuItem4Click(Nil); // Laden des letzten Log textes
    // TODO: Theoretisch müsste der komplette letzte Commit in das Stringgrid geladen werden, aber wie ?
    //       \-> So ist das Ammend nur zum ändern der Texte geeignet...
  End
  Else Begin
    Memo1.Text := BeforeAmentTextBakup;
  End;
End;

Procedure TForm1.CheckBox8Click(Sender: TObject);
Begin
  // Show hide versioned files
  If CheckBox8.Checked Then Begin
    ReloadStringgridContent;
  End
  Else Begin
    HideUnversionedFiles;
    UpdateInfo();
  End;
End;

Procedure TForm1.HideUnversionedFiles;
Var
  i: Integer;
Begin
  StringGrid1.BeginUpdate;
  For i := StringGrid1.RowCount - 1 Downto 1 Do Begin
    If StringGrid1.cells[IndexStatus, i] = TextNotVersioned Then Begin
      StringGrid1.DeleteColRow(false, i);
    End;
  End;
  StringGrid1.EndUpdate(true);
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Var
  p: TPoint;
Begin
  // Entweder der "Button" oder das Popup, bei Tastaturbedienung immer der Button
  p := Button1.ScreenToClient(Mouse.CursorPos);
  If (Sender = Button1) And PtInRect(Rect(button1.Width - Button1.Height, 0, Button1.Width, Button1.Height), p) Then Begin
    p := Button1.ClientToScreen(point(0, button1.Height));
    PopupMenu3.PopUp(p.x, p.y);
  End
  Else Begin
    Commit();
  End;
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
Begin
  // Strg + Enter => Commit, wie bei Tortoise
  If (Key = VK_RETURN) And (ssCtrl In Shift) Then Begin
    Key := 0;
    If Button1.Enabled Then Button1Click(Nil);
  End;
End;

Procedure TForm1.Button4Click(Sender: TObject);
Begin
  // Options
  GitOptions.LoadOptions(ProjectRoot);
  GitOptions.Showmodal;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Var
  fn: String;
  sl: TStringList;
Begin
  // edit .gitignore
  fn := ProjectRoot + '.gitignore';
  If Not FileExists(fn) Then Begin
    sl := TStringList.Create;
    sl.add('');
    sl.add('# add files to be ignored by git');
    sl.add('');
    sl.SaveToFile(fn);
    sl.free;
  End;
  OpenURL(fn);
End;

Procedure TForm1.Commit;
Var
  cnt, i, ExitCode: integer;
  sl, res, Staged: TStringList;
  fn, fnPaths, aPath, Conflicts, Unversioned, Errors, Paths: String;
  Partial, CommitOK: Boolean;
  Params: Array Of String;

  Procedure AddParam(Const aParam: String);
  Begin
    setlength(Params, high(Params) + 2);
    Params[high(Params)] := aParam;
  End;

Begin
  // Commit
  // -- Darf überhaupt Eingecheckt werden ?
  cnt := 0;
  Partial := false;
  Conflicts := '';
  Unversioned := '';
  Staged := GetStagedFiles(ProjectRoot);
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    aPath := StringGrid1.Cells[IndexPath, i];
    If StringGrid1.Cells[IndexChecked, i] = '1' Then Begin
      inc(cnt);
      If StringGrid1.Cells[IndexStatus, i] = TextConflicted Then Begin
        Conflicts := Conflicts + LineEnding + aPath;
      End;
      If (StringGrid1.Cells[IndexStatus, i] = TextDeleted) And FileExistsUTF8(ProjectRoot + aPath) Then Begin
        Unversioned := Unversioned + LineEnding + aPath;
      End;
    End
    Else Begin
      // Git würde alles einchecken was im Stage liegt, auch wenn es hier abgewählt wurde
      If (StringGrid1.Cells[IndexStatus, i] <> TextNotVersioned) And
        ((Staged.IndexOf(GetNewFileName(aPath, StringGrid1.Cells[IndexStatus, i])) <> -1) Or (Staged.IndexOf(GetOldFileName(aPath, StringGrid1.Cells[IndexStatus, i])) <> -1)) Then Partial := true;
    End;
  End;
  Staged.free;
  If (cnt = 0) And (Not CheckBox4.Checked) Then Begin // Beim Amend lassen wir es zu, dass nichts geändert wird ..
    showmessage('Error, nothing selected.');
    exit;
  End;
  If (Conflicts <> '') And (MessageDlg('The following files had a merge conflict:' + LineEnding + Conflicts + LineEnding + LineEnding +
    'Are all conflicts resolved ?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Begin
    exit;
  End;
  If Partial And (Unversioned <> '') Then Begin
    // Bei "--only" nimmt Git den Stand von der Platte, die Datei würde also versioniert bleiben
    showmessage('Error, the following files are unversioned but still exist on disk:' + LineEnding + Unversioned + LineEnding + LineEnding +
      'They can only be committed together with everything that is staged, please check the other staged files too.');
    exit;
  End;
  // Ist das ein Commit und Gleizeitig neuer Branch ?
  If CheckBox1.Checked Then Begin
    If Not IsValidBranchName(edit1.text) Then Begin
      showmessage('Error branch name must not be empty or is invalid.');
      exit;
    End;
    res := RunCommand(ProjectRoot, 'git', ['checkout', '-b', Edit1.Text], ExitCode);
    If ExitCode <> 0 Then Begin
      ShowMessage(res.Text);
      res.free;
      exit;
    End;
    res.free;
    // Schlägt der Commit fehl, sind wir trotzdem schon im neuen Branch
    label15.Caption := Edit1.Text;
    CheckBox1.Checked := false;
    CheckBox1Click(Nil);
  End;
  GitProgress.InitProgressbar(cnt);
  GitProgress.Memo1.Clear;
  GitProgress.ModalResult := mrNone;
  GitProgress.SetContinueButtonTo('Push');
  GitProgress.Show;
  Application.ProcessMessages;
  // Einchecken der Einzelnen Dateien
  Errors := '';
  Paths := '';
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    If StringGrid1.Cells[IndexChecked, i] = '1' Then Begin
      GitProgress.ProgressBar1.Position := GitProgress.ProgressBar1.Position + 1;
      Application.ProcessMessages;
      aPath := StringGrid1.Cells[IndexPath, i];
      If (StringGrid1.Cells[IndexStatus, i] = TextDeleted) Or
        ((StringGrid1.Cells[IndexStatus, i] = TextAdded) And (Not FileExistsUTF8(ProjectRoot + aPath)) And (Not DirectoryExistsUTF8(ProjectRoot + aPath))) Then Begin
        res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'rm', '-r', '--cached', '--ignore-unmatch', '--', aPath], ExitCode);
        If StringGrid1.Cells[IndexStatus, i] = TextDeleted Then Paths := Paths + aPath + #0;
      End
      Else Begin
        res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'add', '--', GetNewFileName(aPath, StringGrid1.Cells[IndexStatus, i])], ExitCode);
        Paths := Paths + GetNewFileName(aPath, StringGrid1.Cells[IndexStatus, i]) + #0;
        If StringGrid1.Cells[IndexStatus, i] = TextRenamed Then Paths := Paths + GetOldFileName(aPath, StringGrid1.Cells[IndexStatus, i]) + #0;
      End;
      If ExitCode <> 0 Then Errors := Errors + res.Text;
      res.free;
    End;
  End;
  If Errors <> '' Then Begin
    GitProgress.Hide;
    showmessage('Error, nothing committed:' + LineEnding + LineEnding + Errors);
    ReloadStringgridContent;
    exit;
  End;
  // Es gab was ein zu checken, dann adden wir das nun
  fn := GetTempFileName();
  sl := TStringList.Create;
  sl.Text := Memo1.Text + LineEnding;
  sl.SaveToFile(fn);
  sl.free;
  fnPaths := '';
  Params := Nil;
  AddParam('--literal-pathspecs');
  AddParam('commit');
  If CheckBox4.Checked Then AddParam('--amend');
  AddParam('--file=' + fn);
  If Partial Then AddParam('--only'); // Nur die ausgewählten Dateien, der Rest bleibt so im Stage wie er ist
  If Partial And (Paths <> '') Then Begin
    fnPaths := fn + '.paths';
    With TFileStream.Create(fnPaths, fmCreate) Do Begin
      Write(Paths[1], length(Paths));
      free;
    End;
    AddParam('--pathspec-from-file=' + fnPaths);
    AddParam('--pathspec-file-nul');
  End;
  If Button1.Caption = CommitAndPushText Then GitProgress.AutoContinue := true;
  CommitOK := GitProgress.RunVisualCommand(ProjectRoot, 'git', Params);
  GitProgress.AutoContinue := false;
  DeleteFile(fn);
  If fnPaths <> '' Then DeleteFile(fnPaths);
  If CommitOK And (Button1.Caption <> ReCommitText) Then Begin
    close;
  End
  Else Begin
    If CommitOK Then Begin
      // ReCommit: bereit für den nächsten Commit
      CheckBox4.Checked := false;
      Memo1.Clear;
    End;
    ReloadStringgridContent;
  End;
End;

Function TForm1.AddFileToGitIgnore(Const entry: String): Boolean;
Var
  fn: String;
  sl: TStringList;
Begin
  result := false;
  fn := IncludeTrailingPathDelimiter(ProjectRoot) + '.gitignore';
  sl := TStringList.Create;
  // 1. Gibt es die Git Ignore schon ?
  If FileExistsUTF8(fn) Then Begin
    sl.LoadFromFile(fn);
  End
  Else Begin
    result := true;
  End;
  If sl.IndexOf(entry) = -1 Then Begin // Ganze Zeilen vergleichen, sonst gilt "a.txt" durch "data.txt" als vorhanden
    sl.Add(entry);
  End;
  sl.SaveToFile(fn);
  sl.free;
End;

Procedure TForm1.UpdateMemoCursor;
Var
  p: TPoint;
Begin
  p := memo1.CaretPos;
  label2.caption := format('%d/%d', [p.y + 1, p.x + 1]);
End;

Procedure TForm1.CheckEnableCommitButton;
Var
  b: Boolean;
Begin
  b := true;
  If (StringGrid1.RowCount = 1) And (Not CheckBox4.Checked) Then b := false; // Beim Amend darf nur der Text geändert werden
  If trim(memo1.Text) = '' Then b := false;
  button1.enabled := b;

  UpdateMemoCursor;
End;

Function TForm1.GetSelection: TBufferList;
Var
  i: LongInt;
Begin
  Result := Nil;
  setlength(Result, StringGrid1.Selection.Bottom - StringGrid1.Selection.Top + 1);
  For i := StringGrid1.Selection.Top To StringGrid1.Selection.Bottom Do Begin
    Result[i - StringGrid1.Selection.Top].IndexPath := StringGrid1.Cells[IndexPath, i];
    Result[i - StringGrid1.Selection.Top].IndexStatus := StringGrid1.Cells[IndexStatus, i];
  End;
End;

Function TForm1.GetIndexOfBufferItem(Const Item: TBufferListItem): Integer;
Var
  i: Integer;
Begin
  Result := -1;
  For i := 1 To StringGrid1.RowCount - 1 Do Begin
    If Item.IndexPath = StringGrid1.Cells[IndexPath, i] Then Begin
      Result := i;
      break;
    End;
  End;
End;

End.

