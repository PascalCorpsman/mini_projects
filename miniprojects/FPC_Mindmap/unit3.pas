(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of FPC Mindmap                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  LCLType, ufpc_mindmap;

Type

  { TForm3 }

  TForm3 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    ComboBox1: TComboBox;
    ComboBox2: TComboBox;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    ListView1: TListView;
    Memo1: TMemo;
    Procedure Button1Click(Sender: TObject);
    Procedure DataChange(Sender: TObject);
    Procedure FilterChange(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure ListView1SelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
  private
    fDB: TMindmapDB;
    fFacts: TFactArray;
    fIndex: Integer; // Index in fFacts of the shown entry, -1 = none
    fLoading: Boolean;
    fModified: Boolean;
    Procedure SetModified(aValue: Boolean);
    Procedure RefreshList(aSelectID: Int64);
    Procedure FillItem(aItem: TListItem; Const aFact: TFactRecord);
    Procedure ShowFact(aIndex: Integer);
    Function SaveFact: Boolean;
    Function AskForSave: Boolean;
  public
    Procedure Init(aDB: TMindmapDB);
  End;

Var
  Form3: TForm3;

Implementation

{$R *.lfm}

Const
  MaxResults = 500;

  { TForm3 }

Procedure TForm3.FormCreate(Sender: TObject);
Begin
  Caption := 'Search and edit';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  fIndex := -1;
End;

Procedure TForm3.Init(aDB: TMindmapDB);
Begin
  fDB := aDB;
  fLoading := True;
  Edit1.Text := '';
  ComboBox1.ItemIndex := 0;
  CheckBox1.Checked := False;
  fLoading := False;
  fIndex := -1;
  ActiveControl := Edit1;
End;

Procedure TForm3.FormShow(Sender: TObject);
Begin
  RefreshList(-1);
End;

Procedure TForm3.SetModified(aValue: Boolean);
Begin
  fModified := aValue;
  Button1.Enabled := aValue;
End;

Procedure TForm3.FillItem(aItem: TListItem; Const aFact: TFactRecord);
Var
  s: String;
Begin
  aItem.Caption := IntToStr(aFact.ID);
  aItem.SubItems.Clear;
  aItem.SubItems.Add(copy(aFact.CreatedAt, 1, 10));
  If aFact.IsOutdated Then
    aItem.SubItems.Add(aFact.Kind + ' (outdated)')
  Else
    aItem.SubItems.Add(aFact.Kind);
  aItem.SubItems.Add(aFact.Keywords);
  s := StringReplace(aFact.Content, #13, '', [rfReplaceAll]);
  aItem.SubItems.Add(StringReplace(s, #10, ' ', [rfReplaceAll]));
End;

Procedure TForm3.RefreshList(aSelectID: Int64);
Var
  i, sel: Integer;
  Kind: String;
Begin
  Kind := '';
  If ComboBox1.ItemIndex > 0 Then
    Kind := ComboBox1.Text;
  If Not fDB.SearchFacts(Edit1.Text, '', Kind, CheckBox1.Checked, MaxResults, fFacts) Then
    ShowMessage('Could not read the facts:' + LineEnding + fDB.LastError);
  sel := -1;
  fLoading := True;
  ListView1.BeginUpdate;
  Try
    ListView1.Items.Clear;
    For i := 0 To High(fFacts) Do Begin
      FillItem(ListView1.Items.Add, fFacts[i]);
      If fFacts[i].ID = aSelectID Then sel := i;
    End;
  Finally
    ListView1.EndUpdate;
    fLoading := False;
  End;
  If (sel < 0) And (length(fFacts) > 0) Then sel := 0;
  If length(fFacts) = 0 Then
    Label7.Caption := 'Nothing found'
  Else If length(fFacts) = MaxResults Then
    Label7.Caption := format('First %d hits', [MaxResults])
  Else
    Label7.Caption := format('%d found', [length(fFacts)]);
  If sel >= 0 Then Begin
    ListView1.Items[sel].Selected := True;
    ListView1.Items[sel].Focused := True;
  End;
  ShowFact(sel);
End;

Procedure TForm3.ShowFact(aIndex: Integer);
Var
  Fact: TFactRecord;
  Links: TFactLinkArray;
  s: String;
  i: Integer;
Begin
  fIndex := aIndex;
  Fact := Default(TFactRecord);
  s := '';
  If fIndex >= 0 Then Begin
    Fact := fFacts[fIndex];
    If fDB.GetLinksForFact(Fact.ID, Links) Then Begin
      For i := 0 To High(Links) Do Begin
        If s <> '' Then s := s + ', ';
        If Links[i].ID1 = Fact.ID Then
          s := s + 'to ' + IntToStr(Links[i].ID2)
        Else
          s := s + 'from ' + IntToStr(Links[i].ID1);
        If Links[i].Reason <> '' Then
          s := s + ' (' + Links[i].Reason + ')';
      End;
    End;
  End;
  fLoading := True;
  Edit2.Text := Fact.Keywords;
  Edit3.Text := Fact.Source;
  Edit4.Text := s;
  ComboBox2.ItemIndex := ComboBox2.Items.IndexOf(Fact.Kind);
  CheckBox2.Checked := Fact.IsOutdated;
  Memo1.Text := Fact.Content;
  fLoading := False;
  Edit2.Enabled := fIndex >= 0;
  Edit3.Enabled := fIndex >= 0;
  ComboBox2.Enabled := fIndex >= 0;
  CheckBox2.Enabled := fIndex >= 0;
  Memo1.Enabled := fIndex >= 0;
  SetModified(False);
End;

Function TForm3.SaveFact: Boolean;
Begin
  Result := fDB.UpdateFact(fFacts[fIndex].ID, ComboBox2.Text, Edit2.Text,
    Edit3.Text, Memo1.Text, CheckBox2.Checked);
  If Not Result Then Begin
    ShowMessage('Could not save fact:' + LineEnding + fDB.LastError);
    Exit;
  End;
  SetModified(False);
  fDB.GetFactByID(fFacts[fIndex].ID, fFacts[fIndex]);
  FillItem(ListView1.Items[fIndex], fFacts[fIndex]);
End;

Function TForm3.AskForSave: Boolean;
Begin
  Result := True;
  If Not fModified Then Exit;
  Case MessageDlg('Question', format('Save the changes of entry %d?', [fFacts[fIndex].ID]),
      mtConfirmation, [mbYes, mbNo, mbCancel], 0) Of
    mrYes: Result := SaveFact;
    mrNo: SetModified(False);
  Else
    Result := False;
  End;
End;

Procedure TForm3.ListView1SelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
Var
  NewIndex: Integer;
Begin
  If fLoading Or Not Selected Or (Item.Index = fIndex) Then Exit;
  NewIndex := Item.Index;
  If AskForSave Then
    ShowFact(NewIndex)
  Else Begin
    // Stay on the entry that is not yet saved
    ListView1.Items[fIndex].Selected := True;
    ListView1.Items[fIndex].Focused := True;
  End;
End;

Procedure TForm3.FilterChange(Sender: TObject);
Var
  ID: Int64;
Begin
  If fLoading Then Exit;
  ID := -1;
  If fIndex >= 0 Then ID := fFacts[fIndex].ID;
  If AskForSave Then RefreshList(ID);
End;

Procedure TForm3.DataChange(Sender: TObject);
Begin
  If Not fLoading Then SetModified(True);
End;

Procedure TForm3.Button1Click(Sender: TObject);
Begin
  SaveFact;
End;

Procedure TForm3.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
Begin
  If (Key = VK_S) And (Shift = [ssCtrl]) Then Begin
    Key := 0;
    If fModified Then SaveFact;
  End;
  If (Key = VK_F) And (Shift = [ssCtrl]) Then Begin
    Key := 0;
    Edit1.SetFocus;
  End;
End;

Procedure TForm3.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  CanClose := AskForSave;
End;

End.
