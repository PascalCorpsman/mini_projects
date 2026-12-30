(******************************************************************************)
(* Intercept theorem                                               ??.??.???? *)
(*                                                                            *)
(* Version     : 0.02                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Demo to calculate the fourth missing value of the intercept  *)
(*               theorem                                                      *)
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
(*               0.02 - made more robust                                      *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Edit5: TEdit;
    Label1: TLabel;
    Procedure Button1Click(Sender: TObject);
    Procedure Edit1KeyPress(Sender: TObject; Var Key: char);
    Procedure FormCreate(Sender: TObject);
  private

  public

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
  Constraints.MinWidth := Width;
  Constraints.MaxWidth := Width;
  edit1.text := '100';
  edit2.text := '50';
  edit3.text := '200';
  edit4.text := '?';
  edit5.text := '';
  caption := 'Intercept theorem ver. 0.01';
End;

Procedure TForm1.Edit1KeyPress(Sender: TObject; Var Key: char);
Begin
  If key In ['.', ','] Then key := DefaultFormatSettings.DecimalSeparator;
  If key = #13 Then Button1.Click;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Var
  Edits: Array[0..3] Of TEdit;
  i, c: Integer;
  d: Double;
Begin
  // Check input: exact one "?" and 3 valid numbers
  Edits[0] := Edit1;
  Edits[1] := Edit2;
  Edits[2] := Edit3;
  Edits[3] := Edit4;
  edit5.text := '';
  c := 0;
  For i := 0 To high(Edits) Do Begin
    If trim(Edits[i].Text) = '?' Then Begin
      inc(c);
    End
    Else Begin
      If (Not TryStrToFloat(trim(Edits[i].Text), d)) Or (d = 0) Then Begin
        showmessage('"' + Edits[i].Text + '" is not a valid number (<> 0).');
        Edits[i].SetFocus;
        exit;
      End;
    End;
  End;
  If c <> 1 Then Begin
    showmessage('Enter 3 numbers and a "?" for the value to calculate.');
    exit;
  End;
  // Calc
  If trim(edit1.text) = '?' Then Begin
    edit5.text := FloatToStr(strtofloat(edit3.text) * strtofloat(edit2.text) / strtofloat(edit4.text));
  End;
  If trim(edit2.text) = '?' Then Begin
    edit5.text := FloatToStr(strtofloat(edit1.text) * strtofloat(edit4.text) / strtofloat(edit3.text));
  End;
  If trim(edit3.text) = '?' Then Begin
    edit5.text := FloatToStr(strtofloat(edit1.text) * strtofloat(edit4.text) / strtofloat(edit2.text));
  End;
  If trim(edit4.text) = '?' Then Begin
    edit5.text := FloatToStr(strtofloat(edit3.text) * strtofloat(edit2.text) / strtofloat(edit1.text));
  End;
End;

End.

