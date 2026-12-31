(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of Episode manager                                       *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit2;

{$MODE ObjFPC}{$H+}

Interface

Uses
  SysUtils, Classes, Forms, StdCtrls, Dialogs, Controls, Grids, LCLType,
  uepisodenmanager;

Type

  { TForm2 }

  TForm2 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Edit1: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    StringGrid1: TStringGrid;
    Procedure Button6Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure Button5Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
  private
    { Private-Deklarationen }
    fRows: Array Of TDatensatz; // Die Datensätze zu den Zeilen des StringGrid1
    Procedure MarkChecked(Value: Boolean);
    Procedure CheckAll(Value: Boolean);
    Procedure ReloadAndRestorePosition;
  public
    { Public-Deklarationen }
    Procedure DBToLCL;
  End;

Var
  Form2: TForm2;

Implementation

{$R *.lfm}

Uses
  Unit1
  , unit5, math;

Const
  ColChecked = 0;
  ColSeen = 1;
  ColSeries = 2;
  ColSeason = 3;
  ColEpisode = 4;

Procedure TForm2.FormCreate(Sender: TObject);
Begin
  caption := 'Found entries';
  Constraints.MinWidth := 640;
  Constraints.MinHeight := 260;
End;

Procedure TForm2.FormShow(Sender: TObject);
Begin
  Edit1.SetFocus;
End;

Procedure TForm2.Edit1Change(Sender: TObject);
Begin
  DBToLCL;
End;

Procedure TForm2.StringGrid1DblClick(Sender: TObject);
Var
  p: TPoint;
Begin
  // Nur wenn wirklich eine Zeile getroffen wurde, nicht bei der Titelzeile
  p := StringGrid1.MouseToCell(StringGrid1.ScreenToClient(Mouse.CursorPos));
  If (p.x > ColChecked) And (p.y > 0) Then Button6.Click;
End;

Procedure TForm2.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If StringGrid1.Row < 1 Then exit;
  Case Key Of
    VK_RETURN: Begin
        Key := 0;
        Button6.Click;
      End;
    VK_SPACE: Begin
        Key := 0;
        If StringGrid1.Cells[ColChecked, StringGrid1.Row] = '1' Then
          StringGrid1.Cells[ColChecked, StringGrid1.Row] := '0'
        Else
          StringGrid1.Cells[ColChecked, StringGrid1.Row] := '1';
      End;
  End;
End;

Procedure TForm2.Button6Click(Sender: TObject);
Var
  d, nd: TDatensatz;
Begin
  // Edit / Delete
  If (StringGrid1.Row < 1) Or (StringGrid1.Row > length(fRows)) Then exit;
  d := fRows[StringGrid1.Row - 1];
  form5.Init(d);
  Case form5.ShowModal Of
    mrOK: Begin
        nd := form5.lclToDatensatz;
        If (Trim(nd.Serie) = '') Or (Trim(nd.Episodenname) = '') Then Begin
          showmessage('Please enter at least a series and an episode name.');
          exit;
        End;
        Database.ReplaceWith(d, nd);
      End;
    mrNo: Begin // Wird zweckentfremdet für "delete"
        If MessageDlg('Delete "' + d.Serie + ' - ' + d.Staffel + ' - ' + d.Episodenname + '" ?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes Then exit;
        If Not Database.DeleteDataset(d) Then Begin
          showmessage('Error, unable to delete dataset.');
          exit;
        End;
      End;
  Else
    exit;
  End;
  AktualisiereCheckListboxen(true);
  ReloadAndRestorePosition;
End;

Procedure TForm2.Button5Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm2.Button4Click(Sender: TObject);
Begin
  CheckAll(true);
End;

Procedure TForm2.Button3Click(Sender: TObject);
Begin
  CheckAll(false);
End;

Procedure TForm2.Button1Click(Sender: TObject);
Begin
  MarkChecked(true);
End;

Procedure TForm2.Button2Click(Sender: TObject);
Begin
  MarkChecked(false);
End;

Procedure TForm2.CheckAll(Value: Boolean);
Var
  i: integer;
Begin
  For i := 1 To StringGrid1.RowCount - 1 Do
    StringGrid1.Cells[ColChecked, i] := BoolToStr(Value, '1', '0');
End;

Procedure TForm2.MarkChecked(Value: Boolean);
Var
  l: Tstringlist;
  i: integer;
Begin
  l := TStringList.create;
  For i := 0 To high(fRows) Do
    If StringGrid1.Cells[ColChecked, i + 1] = '1' Then
      l.add(TDatabase.Pretty(fRows[i]));
  // Ohne Häkchen ist die gewählte Zeile gemeint
  If (l.Count = 0) And (StringGrid1.Row >= 1) And (StringGrid1.Row <= length(fRows)) Then
    l.add(TDatabase.Pretty(fRows[StringGrid1.Row - 1]));
  Database.MarkWithValue(l, Value);
  l.free;
  ReloadAndRestorePosition;
End;

Procedure TForm2.ReloadAndRestorePosition;
Var
  r, t: Integer;
Begin
  r := StringGrid1.Row;
  t := StringGrid1.TopRow;
  DBToLCL;
  If StringGrid1.RowCount > 1 Then Begin
    StringGrid1.Row := EnsureRange(r, 1, StringGrid1.RowCount - 1);
    StringGrid1.TopRow := EnsureRange(t, 1, StringGrid1.RowCount - 1);
  End;
End;

Procedure TForm2.DBToLCL;
Var
  g, i, j, k: Integer;
  l: TStringList;
  d: TDatensatz;
  Filter: String;
Begin
  // Neu Laden
  g := 0;
  Filter := lowercase(trim(Edit1.Text));
  setlength(fRows, 0);
  For i := 0 To form1.Checklistbox1.Items.count - 1 Do
    If form1.Checklistbox1.Checked[i] Then
      For j := 0 To form1.Checklistbox2.Items.count - 1 Do
        If form1.Checklistbox2.Checked[j] Then Begin
          l := Database.gebeAlleDatensaetzemit(form1.Checklistbox1.Items[i], form1.Checklistbox2.Items[j], true);
          For k := 0 To l.count - 1 Do Begin
            d := TDatabase.PrettyToDatensatz(l[k]);
            If (Filter <> '') And (pos(Filter, lowercase(d.Serie + ' ' + d.Staffel + ' ' + d.Episodenname)) = 0) Then Continue;
            If d.Gesehen Then inc(g);
            setlength(fRows, length(fRows) + 1);
            fRows[high(fRows)] := d;
          End;
          l.free;
        End;
  StringGrid1.BeginUpdate;
  StringGrid1.RowCount := length(fRows) + 1;
  For i := 0 To high(fRows) Do Begin
    StringGrid1.Cells[ColChecked, i + 1] := '0';
    StringGrid1.Cells[ColSeen, i + 1] := BoolToStr(fRows[i].Gesehen, 'yes', 'no');
    StringGrid1.Cells[ColSeries, i + 1] := fRows[i].Serie;
    StringGrid1.Cells[ColSeason, i + 1] := fRows[i].Staffel;
    StringGrid1.Cells[ColEpisode, i + 1] := fRows[i].Episodenname;
  End;
  StringGrid1.EndUpdate;
  label1.caption := inttostr(length(fRows)) + ' found entries. ' + inttostr(g) + ' seen.';
End;

End.

