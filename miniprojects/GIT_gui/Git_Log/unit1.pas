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
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, EditBtn,
  FileCtrl, Buttons, Grids, ExtCtrls, Menus, Types, ugitgraph;

(*
 * Docu: https://tortoisegit.org/docs/tortoisegit/tgit-dug-showlog.html
 *)

 (*
  * History: 0.01 = Initialversion (26.11.2023)
  *          0.02 = Activate Git graph
  *          0.03 = FIX: Git graph could not display Merge and Branch at the same line
  *          0.04 = FIX: Git graph could not display Merge of a branch without "removing" branch
  *          0.05 = FIX: Git graph sometimes merged the wrong branches
  *          0.06 = ADD: show Branch locations (Red / Green / Brown text in front of commit message)
  *                 ADD: Ability to create branches / tags
  *                 ADD: Bold font for current Head branch
  *                 ADD: Switch/Checkout dialog
  *          0.07 = FIX: Keep merge nodes on their incoming lane
  *                 ADD: Offline ref labels and batched history loading
  *
  * Icons geladen von: https://peacocksoftware.com/silk
  *)

Const
  DefCaption = ' - Log Messages - CorpsmanGit ver. 0.07';

  IndexActionFileModified = 0; // If a revision modified a file or directory, the modified icon is shown in the first column.
  IndexActionFileAdded = 1; // If a revision added a File Or directory, the added icon Is shown In the second column.
  IndexActionFileDeleted = 2; // If a revision deleted a file or directory, the deleted icon is shown in the third column.
  IndexActionFileRenamed = 3; // If a revision replaced(rename) a file, the replaced icon is shown in the fourth column.

  BitFileModified = 1;
  BitFileAdded = 2;
  BitFileDeleted = 4;
  BitFileRenamed = 8;

Type

  TBranch = Record
    Name: String;
    Color: TColor;
  End;

  TAdditional = Record
    Branchs: Array Of TBranch;
    Tags: Array Of String;
  End;

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    ComboBox1: TComboBox;
    DateEdit1: TDateEdit;
    DateEdit2: TDateEdit;
    Edit1: TEdit;
    FilterComboBox1: TFilterComboBox;
    ImageList1: TImageList;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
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
    MenuItem18: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem24: TMenuItem;
    MenuItem25: TMenuItem;
    MenuItem26: TMenuItem;
    MenuItem27: TMenuItem;
    MenuItem28: TMenuItem;
    MenuItem29: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem30: TMenuItem;
    MenuItem31: TMenuItem;
    MenuItem32: TMenuItem;
    MenuItem33: TMenuItem;
    MenuItem34: TMenuItem;
    MenuItem35: TMenuItem;
    MenuItem36: TMenuItem;
    MenuItem37: TMenuItem;
    MenuItem38: TMenuItem;
    MenuItem39: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem40: TMenuItem;
    MenuItem41: TMenuItem;
    MenuItem42: TMenuItem;
    MenuItem43: TMenuItem;
    MenuItem44: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    PopupMenu3: TPopupMenu;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    Separator6: TMenuItem;
    Separator7: TMenuItem;
    Separator8: TMenuItem;
    Separator9: TMenuItem;
    SpeedButton1: TSpeedButton;
    SpeedButton2: TSpeedButton;
    Splitter1: TSplitter;
    Splitter2: TSplitter;
    StringGrid1: TStringGrid;
    StringGrid2: TStringGrid;
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure CheckBox2Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem18Click(Sender: TObject);
    Procedure MenuItem19Click(Sender: TObject);
    Procedure MenuItem20Click(Sender: TObject);
    Procedure MenuItem21Click(Sender: TObject);
    Procedure MenuItem22Click(Sender: TObject);
    Procedure MenuItem23Click(Sender: TObject);
    Procedure MenuItem24Click(Sender: TObject);
    Procedure MenuItem25Click(Sender: TObject);
    Procedure MenuItem26Click(Sender: TObject);
    Procedure MenuItem27Click(Sender: TObject);
    Procedure MenuItem28Click(Sender: TObject);
    Procedure MenuItem29Click(Sender: TObject);
    Procedure MenuItem30Click(Sender: TObject);
    Procedure MenuItem38Click(Sender: TObject);
    Procedure MenuItem44Click(Sender: TObject);
    Procedure PopupMenu3Popup(Sender: TObject);
    Procedure StringGrid1Click(Sender: TObject);
    Procedure StringGrid1DrawCell(Sender: TObject; aCol, aRow: Integer;
      aRect: TRect; aState: TGridDrawState);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure StringGrid2DblClick(Sender: TObject);
  private
    ProjectRoot: String;
    ProjectFileFolder: String; // Datei oder Verzeichnis zu welchem die Historie angezeigt werden soll..
    Graph: TGraph;
    Additionals: Array Of TAdditional;
    FirstLoadLCL: Boolean;
    HeadHash: String;
  public
    Procedure LoadLCL;
  End;

Var
  FormShowOnce: Boolean = true;
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses
  unit2 // Create Branch Dialog
  , unit3 // Switch to Branch Dialog
  , LCLType, Clipbrd
  , uGITOptions, ugit_common, LazFileUtils, LazUTF8, math, DateUtils, LCLIntf, fgl;

Type
  THashRows = specialize TFPGMap<String, Integer>;

{ TForm1 }

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  Close
End;

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  // Options
  GitOptions.LoadOptions(ProjectRoot);
  GitOptions.Showmodal;
End;

Procedure TForm1.Button6Click(Sender: TObject);
Var
  p: Tpoint;
Begin
  p := Button6.ClientToScreen(point(0, button6.Height));
  PopupMenu1.PopUp(p.x, p.y);
End;

Procedure TForm1.Button7Click(Sender: TObject);
Var
  p: Tpoint;
Begin
  p := Button7.ClientToScreen(point(0, button7.Height));
  PopupMenu2.PopUp(p.x, p.y);
End;

Procedure TForm1.CheckBox2Click(Sender: TObject);
Begin
  LoadLCL; // Geändert Alle Branches oder nicht
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  i: Integer;
  aDir: String;
Begin
  // TODO: Context Menu completely missing !
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  (*
   * Known Bugs:
   *)
  ProjectFileFolder := '';
  aDir := '';
  For i := 1 To Paramcount Do Begin
    If DirectoryExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      aDir := IncludeTrailingPathDelimiter(trim(ParamStrUTF8(i)));
      break;
    End;
    If FileExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      ProjectFileFolder := trim(ParamStrUTF8(i));
      aDir := IncludeTrailingPathDelimiter(ExtractFilePath(ProjectFileFolder));
      break;
    End;
  End;
  ProjectRoot := GetRepoRoot(aDir);
  If ProjectRoot = '' Then Begin
    ProjectFileFolder := '';
    ProjectRoot := AskForRepoRoot(aDir);
  End;
  If ProjectRoot = '' Then halt;
  FirstLoadLCL := true;
  // Alle Menüpunkte die es noch nicht gibt, auch als solche kennzeichnen
  For i := 0 To ComponentCount - 1 Do Begin
    If (Components[i] Is TMenuItem) And (TMenuItem(Components[i]).Count = 0) And
      (Not TMenuItem(Components[i]).IsLine) And (Not assigned(TMenuItem(Components[i]).OnClick)) Then Begin
      TMenuItem(Components[i]).Enabled := false;
    End;
  End;
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  StringGrid1.SetFocus;
  If FormShowOnce Then Begin
    FormShowOnce := false;
    LoadLCL;
  End;
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem18Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem19Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem20Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem21Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem22Click(Sender: TObject);
Var
  li: Integer;
Begin
  // Switch Checkout to this
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit; // Keine Ahnung nichts ausgewählt
  // Die Auswahllisten kennt schon der Create Branch Dialog
  form3.ComboBox2.Items.Assign(form2.ComboBox2.Items);
  form3.ComboBox3.Items.Assign(form2.ComboBox3.Items);
  If Assigned(Additionals[li].Branchs) Then Begin
    form3.Init(ProjectRoot, Additionals[li].Branchs[0].Name, 'Branch');
  End
  Else Begin
    form3.Init(ProjectRoot, StringGrid1.Cells[5, li], 'Commit');
  End;
  If form3.showmodal = mrOK Then Begin
    LoadLCL;
  End;
End;

Procedure TForm1.MenuItem23Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem24Click(Sender: TObject);
Var
  li: Integer;
Begin
  // Create Branch at this version
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit; // Keine Ahnung nichts ausgewählt
  form2.Init(ProjectRoot, StringGrid1.Cells[5, li], 'Branch');
  If form2.showmodal = mrOK Then Begin
    LoadLCL;
  End;
End;

Procedure TForm1.MenuItem25Click(Sender: TObject);
Var
  li: LongInt;
Begin
  // Create Tag at this version
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit; // Keine Ahnung nichts ausgewählt
  form2.Init(ProjectRoot, StringGrid1.Cells[5, li], 'Tag');
  If form2.showmodal = mrOK Then Begin
    LoadLCL;
  End;
End;

Procedure TForm1.MenuItem26Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem27Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem28Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem29Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem30Click(Sender: TObject);
Begin
  showmessage('todo.');
End;

Procedure TForm1.MenuItem44Click(Sender: TObject);
Var
  li: LongInt;
  res: TStringList;
Begin
  // Delete Tag
  li := StringGrid1.Selection.Top;
  If (li <= 0) Or (Not assigned(Additionals[li].Tags)) Then exit; // Keine Ahnung nichts ausgewählt
  If MessageDlg('Delete tag "' + Additionals[li].Tags[0] + '" ?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes Then exit;
  res := RunCommand(ProjectRoot, 'git', ['tag', '-d', Additionals[li].Tags[0]]);
  showmessage(res.text);
  res.free;
  //form2.Init(ProjectRoot, StringGrid1.Cells[5, li], 'Tag');
  //If form2.showmodal = mrOK Then Begin
  LoadLCL;
  //End;
End;

Procedure TForm1.MenuItem38Click(Sender: TObject);
Var
  li: LongInt;
Begin
  // Copy to clipboard -> SHA-1
  li := StringGrid1.Selection.Top;
  If li <= 1 Then exit;
  Clipboard.AsText := StringGrid1.Cells[5, li];
End;

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  // Refresh
  LoadLCL;
End;

Procedure TForm1.PopupMenu3Popup(Sender: TObject);
Var
  li: Integer;
Begin
  // Create Branch at this version
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit; // Keine Ahnung nichts ausgewählt
  // TODO: Anpassen aller möglichen Popup Einträge ...
  MenuItem22.Visible := li > 1; // Switch/Checkout to this
  MenuItem24.Visible := li > 1; // Create Branch at this version
  MenuItem25.Visible := li > 1; // Create Tag at this version
  MenuItem38.Enabled := li > 1; // Copy SHA-1
  MenuItem44.Visible := assigned(Additionals[li].Tags);
  Separator9.Visible := MenuItem44.Visible;
  If assigned(Additionals[li].Tags) Then Begin
    // TODO: Theoretisch sollte hier ermittelt werden auf welchem Tag die Maus steht und dann der Richtige angewählt werden !
    MenuItem44.Caption := 'Delete refs/tags/' + Additionals[li].Tags[0];
  End;
End;

Procedure TForm1.StringGrid1Click(Sender: TObject);
Var
  li, i: Integer;
  CHash: String;
  info: TCommitInformations;
Begin
  li := StringGrid1.Selection.Top;
  If li <= 0 Then exit; // Keine Ahnung nichts ausgewählt
  cHash := StringGrid1.Cells[5, li];
  info := GetCommitInformations(ProjectRoot, CHash);
  Memo1.Text := 'SHA-1: ' + cHash + LineEnding + LineEnding + '* ' + info.LogMessage;
  StringGrid2.RowCount := length(info.CommitFileInfo) + 1;
  For i := 0 To high(info.CommitFileInfo) Do Begin
    StringGrid2.Cells[0, i + 1] := info.CommitFileInfo[i].FileName;
    StringGrid2.Cells[1, i + 1] := ExtractFileExt(info.CommitFileInfo[i].FileName);
    StringGrid2.Cells[2, i + 1] := StatusToString(info.CommitFileInfo[i].Status);
    StringGrid2.Cells[3, i + 1] := inttostr(info.CommitFileInfo[i].LinesAdded);
    StringGrid2.Cells[4, i + 1] := inttostr(info.CommitFileInfo[i].LinesRemoved);
  End;
  StringGrid2.AutoSizeColumns;
End;

Procedure TForm1.StringGrid1DrawCell(Sender: TObject; aCol, aRow: Integer;
  aRect: TRect; aState: TGridDrawState);
Var
  w: integer;
  aValue: Integer;
  r: TRect;
  offset, h, j: integer;
  bc, fc: TColor;

  Procedure DrawRefLabel(Const Name: String; Color: TColor);
  Var
    LabelRect: TRect;
    Padding: Integer;
  Begin
    Padding := Scale96ToForm(4);
    LabelRect := Rect(aRect.Left + offset, aRect.Top + Scale96ToForm(2),
      aRect.Left + offset + StringGrid1.Canvas.TextWidth(Name) + 2 * Padding,
      aRect.Bottom - Scale96ToForm(2));
    StringGrid1.Canvas.Brush.Color := Color;
    StringGrid1.Canvas.Pen.Color := $00606060;
    StringGrid1.Canvas.Font.Color := clBlack;
    StringGrid1.Canvas.Rectangle(LabelRect);
    StringGrid1.Canvas.TextOut(LabelRect.Left + Padding,
      (aRect.Bottom + aRect.Top - StringGrid1.Canvas.TextHeight(Name)) Div 2, Name);
    offset := LabelRect.Right - aRect.Left + Padding;
  End;

Begin
  If (aCol = 1) And (aRow > 0) Then Begin // Spalte "Actions"
    // Hintergrund Löschen
    If gdSelected In aState Then Begin
      StringGrid1.Canvas.Brush.Color := clHighlight;
      StringGrid1.Canvas.Pen.Color := clHighlight;
    End
    Else Begin
      StringGrid1.Canvas.Brush.Color := StringGrid1.Color;
      StringGrid1.Canvas.Pen.Color := StringGrid1.Color;
    End;
    StringGrid1.Canvas.Rectangle(aRect);
    // Auslesen der Actions und passend Malen
    aValue := strtointdef(StringGrid1.Cells[aCol, aRow], 0);
    w := Scale96ToForm(ImageList1.Width);
    h := Scale96ToForm(ImageList1.Height);
    r.Left := aRect.Left + w Div 2;
    r.Right := aRect.Left + (w * 3) Div 2;
    r.Top := aRect.Top + (StringGrid1.RowHeights[aRow] - h) Div 2;
    r.Bottom := aRect.Top + (StringGrid1.RowHeights[aRow] - h) Div 2 + h;
    If aValue And BitFileModified > 0 Then Begin
      ImageList1.StretchDraw(StringGrid1.Canvas, IndexActionFileModified, r);
    End;
    r.Left := r.Left + w;
    r.Right := r.Right + w;
    If aValue And BitFileAdded > 0 Then Begin
      ImageList1.StretchDraw(StringGrid1.Canvas, IndexActionFileAdded, r);
    End;
    r.Left := r.Left + w;
    r.Right := r.Right + w;
    If aValue And BitFileDeleted > 0 Then Begin
      ImageList1.StretchDraw(StringGrid1.Canvas, IndexActionFileDeleted, r);
    End;
    r.Left := r.Left + w;
    r.Right := r.Right + w;
    If aValue And BitFileRenamed > 0 Then Begin
      ImageList1.StretchDraw(StringGrid1.Canvas, IndexActionFileRenamed, r);
    End;
  End;
  If (aCol = 0) And (aRow > 0) Then Begin
    If high(Graph) < aRow - 1 Then exit; // Graph noch nicht initialisiert
    StringGrid1.Canvas.Brush.Color := StringGrid1.Color;
    StringGrid1.Canvas.FillRect(aRect);
    DrawGraphRow(StringGrid1.Canvas, Graph[aRow - 1], aRect);
  End;
  If (aCol = 2) And (aRow > 0) And (aRow < Length(Additionals)) Then Begin
    If StringGrid1.cells[5, aRow] = HeadHash Then Begin
      StringGrid1.canvas.Font.Style := [fsBold];
    End
    Else Begin
      StringGrid1.canvas.Font.Style := [];
    End;
    // ggf Branch Infos mit rein malen
    offset := Scale96ToForm(4);
    bc := StringGrid1.canvas.Brush.Color;
    fc := StringGrid1.canvas.Font.Color;
    StringGrid1.canvas.Pen.Color := StringGrid1.canvas.Brush.Color;
    StringGrid1.canvas.Rectangle(aRect.Left + 1, aRect.Top + 1, aRect.Right - 1, aRect.Bottom - 1);
    If assigned(Additionals[aRow].tags) Or Assigned(Additionals[aRow].Branchs) Then Begin
      // Die Zelle "Löschen"
      If assigned(Additionals[aRow].Branchs) Then Begin
        For j := 0 To high(Additionals[aRow].Branchs) Do Begin
          DrawRefLabel(Additionals[aRow].Branchs[j].Name, Additionals[aRow].Branchs[j].Color);
        End;
      End;
      If assigned(Additionals[aRow].tags) Then Begin
        For j := 0 To high(Additionals[aRow].tags) Do Begin
          DrawRefLabel(Additionals[aRow].tags[j], $0080FFFF);
        End;
      End;
    End;
    // Den eigentlichen Text der Zelle anfügen
    StringGrid1.canvas.Brush.Color := bc;
    StringGrid1.canvas.Font.Color := fc;
    StringGrid1.canvas.TextOut(aRect.Left + offset, (aRect.Bottom + aRect.Top - StringGrid1.Canvas.TextHeight('8')) Div 2, StringGrid1.Cells[aCol, aRow]);
  End;
End;

Procedure TForm1.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If key = vk_F5 Then LoadLCL;
End;

Procedure TForm1.StringGrid2DblClick(Sender: TObject);
Var
  li: integer;
  hash: String;
  res: TStringList;
Begin
  If GetEffectiveRepoSettings(ProjectRoot).DiffTool <> '' Then Begin
    li := StringGrid2.Selection.Top;
    If li <= 0 Then exit;
    hash := StringGrid1.Cells[5, StringGrid1.Selection.Top];
    If hash = '0000000000000000000000000000000000000000' Then Begin
      If (StringGrid2.Cells[2, li] <> TextModified) And (StringGrid2.Cells[2, li] <> TextDeleted) Then Begin
        res := TStringList.Create;
        OpenDocument(IncludeTrailingPathDelimiter(ProjectRoot) + GetNewFileName(StringGrid2.Cells[0, li], StringGrid2.Cells[2, li]));
      End
      Else Begin
        res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'difftool', '--no-prompt', 'HEAD', '--', StringGrid2.Cells[0, li]]);
      End;
    End
    Else Begin
      res := RunCommand(ProjectRoot, 'git', ['--literal-pathspecs', 'difftool', '-y', hash, '--', GetOldFileName(StringGrid2.Cells[0, li], StringGrid2.Cells[2, li]), GetNewFileName(StringGrid2.Cells[0, li], StringGrid2.Cells[2, li])]);
    End;
    res.free;
  End
  Else Begin
    showmessage('Error, no difftool set. Click on "Options" to set one (e.g. meld or kdiff3).');
  End;
End;

Procedure TForm1.LoadLCL;

  Procedure CalcAdditionals();
  Var
    res: TStringList;
    i, j, index: Integer;
    sa: TStringArray;
    aBranch, p, hash, name: String;
    Rows: THashRows;

  Begin
    // First get name of Actual Branch by using "git symbolic-ref --short HEAD" or "git branch --show-current"
    res := RunCommand(ProjectRoot, 'git', ['symbolic-ref', '-q', '--short', 'HEAD']);
    aBranch := trim(res.Text);
    res.free;
    Additionals := Nil;
    setlength(Additionals, StringGrid1.RowCount);
    For i := 0 To high(Additionals) Do Begin
      Additionals[i].tags := Nil;
      Additionals[i].Branchs := Nil;
    End;
    form2.ComboBox2.Clear;
    form2.ComboBox3.Clear;
    form2.ComboBox3.Items.Add('FETCH_HEAD');
    Rows := THashRows.Create;
    Rows.Sorted := true;
    Try
      For j := 2 To StringGrid1.RowCount - 1 Do
        Rows.Add(StringGrid1.Cells[5, j], j);
      res := RunCommand(ProjectRoot, 'git', ['for-each-ref',
        '--format=%(objectname)%09%(refname)%09%(*objectname)%09%(symref)',
        'refs/heads', 'refs/tags', 'refs/remotes']);
      Try
        For i := 0 To res.Count - 1 Do Begin
          sa := res[i].Split(#9);
          If Length(sa) <> 4 Then
            raise Exception.Create('Invalid git ref output: ' + res[i]);
          If sa[3] <> '' Then continue;
          p := sa[1];
          hash := sa[0];
          If sa[2] <> '' Then hash := sa[2];
          index := Rows.IndexOf(hash);
          If Pos('refs/tags/', p) = 1 Then Begin
            name := Copy(p, Length('refs/tags/') + 1, Length(p));
            form2.ComboBox2.Items.Add(name);
            If index >= 0 Then Begin
              j := Rows.Data[index];
              SetLength(Additionals[j].Tags, Length(Additionals[j].Tags) + 1);
              Additionals[j].Tags[High(Additionals[j].Tags)] := name;
            End;
          End
          Else Begin
            If Pos('refs/heads/', p) = 1 Then
              name := Copy(p, Length('refs/heads/') + 1, Length(p))
            Else
              name := Copy(p, Length('refs/remotes/') + 1, Length(p));
            If Pos('refs/heads/', p) = 1 Then Begin
              form2.ComboBox3.Items.Add(name);
              If name = aBranch Then
                form2.ComboBox3.ItemIndex := form2.ComboBox3.Items.Count - 1;
            End
            Else
              form2.ComboBox3.Items.Add('remotes/' + name);
            If index >= 0 Then Begin
              j := Rows.Data[index];
              SetLength(Additionals[j].Branchs, Length(Additionals[j].Branchs) + 1);
              Additionals[j].Branchs[High(Additionals[j].Branchs)].Name := name;
              If Pos('refs/remotes/', p) = 1 Then
                Additionals[j].Branchs[High(Additionals[j].Branchs)].Color := $00AADDFF
              Else If name = aBranch Then
                Additionals[j].Branchs[High(Additionals[j].Branchs)].Color := $0080A0FF
              Else
                Additionals[j].Branchs[High(Additionals[j].Branchs)].Color := $0080D080;
            End;
          End;
        End;
        If form2.ComboBox2.Items.Count > 0 Then form2.ComboBox2.ItemIndex := 0;
      Finally
        res.Free;
      End;
    Finally
      Rows.Free;
    End;
  End;

Var
  sl: TStringList;
  aParams: Array Of String;
  sa, sa2: TStringArray;
  aActions, i, j, Row, Count, LaneCount, ExitCode, w: Integer;
  s, tmp: String;
  d, FromDate, ToDate: TDateTime;
  first: Boolean;
  GraphInfo: TGraphInfoArray;
  aSingleFile: Boolean;
Begin
  If ProjectFileFolder <> '' Then Begin
    caption := ProjectFileFolder + DefCaption;
  End
  Else Begin
    caption := ProjectRoot + DefCaption;
  End;
  HeadHash := GetActualHeadHash(ProjectRoot);
  edit1.text := '';
  aParams := Nil;
  (*
   * Command to create debug log streams for Git_Graph test environment:
   * git --no-pager log --date-order --pretty=format:"%H;%P;%s" --all > log.txt
   *)
  tmp := '';
  If ProjectFileFolder <> '' Then Begin
    tmp := trim(ExtractRelativePath(ProjectRoot, ProjectFileFolder));
  End;
  aSingleFile := false;
  If tmp <> '' Then Begin
    aSingleFile := true;
  End;
  setlength(aParams, 6);
  aParams[0] := '--no-pager';
  aParams[1] := 'log';
  aParams[2] := '--date=format:%d.%m.%Y %H:%M:%S';
  aParams[3] := '--pretty=format:%x01%H%x09%P%x09%an%x09%ad%x09%s';
  aParams[4] := '--name-status';
  aParams[5] := '--date-order';
  If CheckBox2.Checked Then Begin
    setlength(aParams, high(aParams) + 2);
    aParams[high(aParams)] := '--all';
  End;
  If tmp <> '' Then Begin
    setlength(aParams, Length(aParams) + 2);
    aParams[high(aParams) - 1] := '--';
    aParams[high(aParams)] := tmp;
  End;
  sl := RunCommand(ProjectRoot, 'git', aParams, ExitCode);
  If ExitCode <> 0 Then sl.Clear; // z.B. "your current branch does not have any commits yet"
  StringGrid1.BeginUpdate;
  Try
  Count := 0;
  For i := 0 To sl.Count - 1 Do
    If Copy(sl[i], 1, 1) = #1 Then Inc(Count);
  StringGrid1.RowCount := Count + 2;
  For j := 0 To StringGrid1.ColCount - 1 Do StringGrid1.Cells[j, 1] := '';
  StringGrid1.Cells[2, 1] := 'Working tree changes';
  StringGrid1.Cells[5, 1] := '0000000000000000000000000000000000000000';
  SetLength(GraphInfo, Count);
  Row := 1;
  FromDate := Date;
  ToDate := Date;
  i := 0;
  first := true;
  While i < sl.count Do Begin
    If Copy(sl[i], 1, 1) = #1 Then Begin
      sa := Copy(sl[i], 2, Length(sl[i])).Split(#9);
      If Length(sa) < 5 Then
        raise Exception.Create('Invalid git log output: ' + sl[i]);
      If first Then Begin
        first := false;
        d := ScanDateTime('DD.MM.YYYY HH:NN:SS', sa[3]);
        FromDate := d;
        ToDate := d;
      End
      Else Begin
        d := ScanDateTime('DD.MM.YYYY HH:NN:SS', sa[3]);
        FromDate := min(FromDate, d);
        ToDate := max(ToDate, d);
      End;
      Inc(Row);
      GraphInfo[Row - 2].hash := sa[0];
      If trim(sa[1]) <> '' Then Begin
        sa2 := trim(sa[1]).Split(' ');
        setlength(GraphInfo[Row - 2].ParentsHash, length(sa2));
        For j := 0 To high(sa2) Do Begin
          GraphInfo[Row - 2].ParentsHash[j] := sa2[j];
        End;
      End
      Else Begin
        GraphInfo[Row - 2].ParentsHash := Nil;
      End;
      StringGrid1.Cells[5, Row] := sa[0];
      StringGrid1.Cells[3, Row] := sa[2];
      StringGrid1.Cells[4, Row] := sa[3];
      s := sa[4];
      For j := 5 To high(sa) Do Begin
        s := s + #9 + sa[j];
      End;
      StringGrid1.Cells[2, Row] := s;
      inc(i);
      aActions := 0;
      While (i < sl.count) And (Copy(sl[i], 1, 1) <> #1) Do Begin
        s := sl[i];
        s := copy(sl[i], 1, pos(#9, sl[i]));
        If pos('M', s) <> 0 Then aActions := aActions Or BitFileModified;
        If pos('A', s) <> 0 Then aActions := aActions Or BitFileAdded;
        If pos('D', s) <> 0 Then aActions := aActions Or BitFileDeleted;
        If pos('R', s) <> 0 Then aActions := aActions Or BitFileRenamed;
        inc(i);
      End;
      StringGrid1.Cells[1, Row] := inttostr(aActions);
    End
    Else If Trim(sl[i]) = '' Then Begin
      inc(i);
    End
    Else Begin
      raise Exception.Create('Unexpected git log output: ' + sl[i]);
    End;
  End;
  Graph := CalcGraph(GraphInfo, aSingleFile);
  CalcAdditionals();
  // TODO: Sammeln der Actions eines Branches damit die auch alle Richtig angezeigt werden können
  DateEdit1.Date := FromDate;
  DateEdit2.Date := ToDate;
  If FirstLoadLCL Then Begin
    FirstLoadLCL := false;
    StringGrid1.AutoSizeColumns;
    // Das AutoSize kennt die Branch und Tag Labels nicht, ohne den Platz dafür ist die eigentliche Nachricht nicht mehr zu lesen
    StringGrid1.Canvas.Font.Assign(StringGrid1.Font);
    StringGrid1.Canvas.Font.Style := [fsBold];
    For Row := 1 To StringGrid1.RowCount - 1 Do Begin
      s := '';
      For i := 0 To high(Additionals[Row].Branchs) Do s := s + Additionals[Row].Branchs[i].Name;
      For i := 0 To high(Additionals[Row].Tags) Do s := s + Additionals[Row].Tags[i];
      If s = '' Then Continue;
      w := (length(Additionals[Row].Branchs) + length(Additionals[Row].Tags)) * Scale96ToForm(12) + Scale96ToForm(12);
      w := w + StringGrid1.Canvas.TextWidth(s + StringGrid1.Cells[2, Row]);
      StringGrid1.ColWidths[2] := max(StringGrid1.ColWidths[2], w);
    End;
  End;
  StringGrid1.ColWidths[2] := min(StringGrid1.ColWidths[2], Form1.Width Div 2);
  LaneCount := 1;
  For i := 1 To High(Graph) Do
    For j := LaneCount To MaxBranches - 1 Do
      If Graph[i, j].Elements <> [] Then LaneCount := j + 1;
  StringGrid1.ColWidths[0] := Max(Scale96ToForm(80),
    LaneCount * StringGrid1.DefaultRowHeight);
  StringGrid1.ColWidths[1] := max(StringGrid1.ColWidths[1], Scale96ToForm(ImageList1.Width * 5));
  StringGrid1.Selection := rect(0, 1, StringGrid1.ColCount - 1, 1); // Die 1. Zeile Anwählen
  Finally
    StringGrid1.EndUpdate;
    sl.Free;
  End;
  StringGrid1Click(Nil);
End;

End.

