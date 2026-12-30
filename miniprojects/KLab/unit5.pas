(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of KLab                                                  *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit5;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, FileUtil, Forms, Controls, Graphics, Dialogs, StdCtrls;

Type

  { TForm5 }

  TForm5 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    CheckBox1: TCheckBox;
    CheckBox10: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    CheckBox4: TCheckBox;
    CheckBox5: TCheckBox;
    CheckBox6: TCheckBox;
    CheckBox7: TCheckBox;
    CheckBox8: TCheckBox;
    CheckBox9: TCheckBox;
    ComboBox1: TComboBox;
    ComboBox2: TComboBox;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    GroupBox3: TGroupBox;
    GroupBox4: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure CheckBox10Click(Sender: TObject);
    Procedure CheckBox5Click(Sender: TObject);
    Procedure CheckBox6Click(Sender: TObject);
    Procedure CheckBox7Click(Sender: TObject);
    Procedure CheckBox8Click(Sender: TObject);
    Procedure CheckBox9Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private
    { private declarations }
    Procedure StartReplace(Onetime: Boolean);
  public
    { public declarations }
    Function Replace_text(Data: String; OneTime: Boolean; Out ltchange: integer): String;
    Procedure DoReplace(Onetime: Boolean; Var P: Tpoint; Var TL: Integer);
  End;

Var
  Form5: TForm5;

Implementation

{$R *.lfm}

Uses uklab, unit1, math;

{ TForm5 }

Function CursorPosToIndex(Const Text: TStrings; Pos: TPoint): integer;
Const
{$IFDEF WINDOWS}
  crtlen = 2;
{$ELSE}
  crtlen = 1;
{$ENDIF}
Var
  i, res: Integer;
Begin
  res := min(length(text[pos.y - 1]), pos.x);
  For i := 0 To pos.y - 2 Do
    res := res + length(text[i]) + crtlen;
  CursorPosToIndex := res;
End;

Function ReversePos(Substr: String; S: String): Integer;
Var
  i, j: Integer;
  b: Boolean;
Begin
  result := 0;
  For i := length(s) - Length(Substr) Downto 0 Do Begin
    b := true;
    For j := 1 To Length(substr) Do
      If s[i + j] <> substr[j] Then Begin
        b := false;
        break;
      End;
    If b Then Begin
      result := i + 1;
      exit;
    End;
  End;
End;

Function TForm5.Replace_text(Data: String; OneTime: Boolean; Out ltchange: integer): String;
Var
  Searchtext, Replacetext: String;
  b: Boolean;
Begin
  result := '';
  Searchtext := ComboBox1.text;
  Replacetext := ComboBox2.text;
  If Not CheckBox1.checked Then Begin // Wenn nicht Case Sensitiv
    Searchtext := lowercase(Searchtext);
    Replacetext := Replacetext;
    If CheckBox6.checked Then Begin // Rückwärts Ersetzen
      b := True;
      While b Do Begin
        b := false;
        If ReversePos(Searchtext, lowercase(data)) <> 0 Then Begin
          b := True;
          result := Replacetext + copy(data, ReversePos(Searchtext, lowercase(data)) + length(Searchtext), length(data)) + result;
          delete(data, ReversePos(Searchtext, lowercase(data)), length(data));
        End;
        If onetime Then b := false; // Wenn nur ein Ergebniss gesetzt werden soll.
      End;
      ltchange := length(data);
      result := data + result;
    End
    Else Begin // Vorwärts Ersetzen
      b := True;
      While b Do Begin
        b := false;
        If pos(Searchtext, lowercase(data)) <> 0 Then Begin
          b := True;
          result := result + copy(data, 1, pos(Searchtext, lowercase(data)) - 1) + Replacetext;
          delete(data, 1, pos(Searchtext, lowercase(data)) - 1 + length(Searchtext));
        End;
        If onetime Then b := false; // Wenn nur ein Ergebniss gesetzt werden soll.
      End;
      ltchange := length(result);
      result := result + Data;
    End;
  End
  Else Begin
    If CheckBox6.checked Then Begin // Rückwärts Ersetzen
      b := True;
      While b Do Begin
        b := false;
        If ReversePos(Searchtext, {lowercase}(data)) <> 0 Then Begin
          b := True;
          result := Replacetext + copy(data, ReversePos(Searchtext, data) + length(Searchtext), length(data)) + result;
          delete(data, ReversePos(Searchtext, data), length(data));
        End;
        If onetime Then b := false; // Wenn nur ein Ergebniss gesetzt werden soll.
      End;
      ltchange := length(data);
      result := data + result;
    End
    Else Begin // Vorwärts Ersetzen
      b := True;
      While b Do Begin
        b := false;
        If pos(Searchtext, {lowercase}(data)) <> 0 Then Begin
          b := True;
          result := result + copy(data, 1, pos(Searchtext, data) - 1) + Replacetext;
          delete(data, 1, pos(Searchtext, data) - 1 + length(Searchtext));
        End;
        If onetime Then b := false; // Wenn nur ein Ergebniss gesetzt werden soll.
      End;
      ltchange := length(result);
      result := result + Data;
    End;
  End;
End;

Procedure TForm5.DoReplace(Onetime: Boolean; Var P: Tpoint; Var TL: Integer);
  // Setzt den neuen Text als einen Undo Schritt, P wird die Position hinter dem Zeichen CaretIndex
  Procedure SetText(Const NewText: String; CaretIndex: integer);
  Var
    i: integer;
  Begin
    p := point(1, 1);
    For i := 1 To CaretIndex Do Begin
      Case NewText[i] Of
        #10: p := point(1, p.y + 1);
        #13: ;
      Else
        inc(p.x);
      End;
    End;
    AktualSynedit.BeginUndoBlock;
    AktualSynedit.SelectAll;
    // .Text endet immer mit einem Zeilenumbruch, SelText würde daraus eine Leerzeile machen
    If copy(NewText, length(NewText) - length(LineEnding) + 1, length(LineEnding)) = LineEnding Then
      AktualSynedit.SelText := copy(NewText, 1, length(NewText) - length(LineEnding))
    Else
      AktualSynedit.SelText := NewText;
    AktualSynedit.EndUndoBlock;
  End;

Var
  ltc, i: Integer;
  s, t, u, old: String;
Begin
  old := AktualSynedit.Text;
  If checkbox8.checked Then Begin // Selektierter Text -- Suchrichtung EGAL
    (*
    Das die Richtung egal ist, da sind wir uns noch nicht so sicher ...
    *)
    If length(AktualSynedit.SelText) <> 0 Then Begin
      u := copy(old, 1, AktualSynedit.SelStart - 1);
      // Nicht SelText, da die Selektierung auch "Länger" als eine Zeile sein kann
      s := Replace_text(copy(old, AktualSynedit.SelStart, AktualSynedit.SelEnd - AktualSynedit.SelStart), Onetime, ltc);
      t := copy(old, AktualSynedit.SelEnd, length(old));
    End
    Else Begin
      Application.MessageBox('nothing selected.', 'Error', 0);
      exit;
    End;
  End
  Else Begin // Ganzer Text
    u := '';
    t := '';
    If CheckBox10.Checked Then Begin // Von Anfang an
      s := Replace_text(old, Onetime, ltc);
    End
    Else Begin // Vom Cursor an
      i := CursorPosToIndex(AktualSynedit.Lines, AktualSynedit.CaretXY);
      If CheckBox6.Checked Then Begin // Rückwärts Suche
        s := Replace_text(copy(old, 1, i - 1), Onetime, ltc);
        t := copy(old, i, length(old));
      End
      Else Begin // Vorwärts Suche
        u := copy(old, 1, i - 1);
        s := Replace_text(copy(old, i, length(old)), Onetime, ltc);
      End;
    End;
  End;
  If u + s + t = old Then Begin
    Application.MessageBox('Nothing found to replace with.', 'Info', 0);
    exit;
  End;
  SetText(u + s + t, length(u) + ltc);
  tl := tl; // Verhindert die Warnung, evtl müssen wir auch noch an TopLine Ran ..
End;


Procedure TForm5.FormCreate(Sender: TObject);
Begin
  Tform(self).Constraints.MaxHeight := Tform(self).Height;
  Tform(self).Constraints.MinHeight := Tform(self).Height;
  Tform(self).Constraints.Maxwidth := Tform(self).width;
  Tform(self).Constraints.Minwidth := Tform(self).width;
  combobox1.text := '';
  combobox2.text := '';
  form5.CheckBox9.Checked := True; // Von Cursor Pos
  form5.CheckBox10.Checked := false; // Vom Beginn an
  form5.CheckBox5.Checked := true; // Richtung Vorwärts
  form5.CheckBox6.Checked := false; // Richtung Rückwärts
End;

Procedure TForm5.CheckBox9Click(Sender: TObject);
Begin
  If CheckBox9.Checked Then CheckBox10.Checked := false;
End;

Procedure TForm5.CheckBox10Click(Sender: TObject);
Begin
  If CheckBox10.Checked Then CheckBox9.Checked := false;
End;

Procedure TForm5.CheckBox8Click(Sender: TObject);
Begin
  If CheckBox8.checked Then Begin
    checkbox7.checked := false;
    GroupBox4.Enabled := false;
  End;
End;

Procedure TForm5.CheckBox7Click(Sender: TObject);
Begin
  If CheckBox7.checked Then Begin
    checkbox8.checked := false;
    GroupBox4.Enabled := true;
  End;
End;

Procedure TForm5.CheckBox6Click(Sender: TObject);
Begin
  If checkbox6.checked Then checkbox5.checked := false;
End;

Procedure TForm5.CheckBox5Click(Sender: TObject);
Begin
  If checkbox5.checked Then checkbox6.checked := false;
End;

Procedure TForm5.Button1Click(Sender: TObject);
Begin
  StartReplace(true); // Nur den nächsten Treffer, der Dialog bleibt offen
End;

Procedure TForm5.Button2Click(Sender: TObject);
Begin
  StartReplace(false);
  close;
End;

Procedure TForm5.Button3Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm5.StartReplace(Onetime: Boolean);
Var
  b: Boolean;
  tl, i: Integer;
  p: Tpoint;
  old: String;
Begin
  If (length(ComboBox1.text) = 0) Or (Not assigned(AktualSynedit)) Then exit;
  // Übernehmen der Begriffe
  b := True;
  For i := 0 To ComboBox1.items.count - 1 Do
    If lowercase(ComboBox1.text) = lowercase(ComboBox1.items[i]) Then Begin
      b := false;
      break;
    End;
  If b Then
    ComboBox1.Items.add(ComboBox1.text);
  If length(ComboBox2.text) <> 0 Then Begin
    b := True;
    For i := 0 To ComboBox2.items.count - 1 Do
      If lowercase(ComboBox2.text) = lowercase(ComboBox2.items[i]) Then Begin
        b := false;
        break;
      End;
    If b Then
      ComboBox2.Items.add(ComboBox2.text);
  End;
  // Bakup der Daten
  old := AktualSynedit.Text;
  tl := AktualSynedit.TopLine;
  p := AktualSynedit.CaretXY;
  // Das Eigentliche Ersetzten
  DoReplace(Onetime, p, tl);
  If AktualSynedit.Text = old Then exit; // Nichts ersetzt
  // setzen der Daten
  If (tl + AktualSynedit.LinesInWindow >= p.y) And (tl <= p.y) Then Begin
    AktualSynedit.TopLine := tl;
  End
  Else Begin
    AktualSynedit.TopLine := max(0, p.y - AktualSynedit.LinesInWindow + 1);
  End;
  AktualSynedit.CaretXY := p;
  form1.SynEdit1Change(Nil);
End;

End.

