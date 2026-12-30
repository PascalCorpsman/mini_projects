(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of Imageshop                                             *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit4;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, SynEdit,
  SynHighlighterPas;

Type

  { TForm4 }

  TForm4 = Class(TForm)
    Button1: TButton;
    SynEdit1: TSynEdit;
    SynPasSyn1: TSynPasSyn;
    Procedure Button1Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private

  public

  End;

Var
  Form4: TForm4;

Implementation

{$R *.lfm}

{ TForm4 }

Procedure TForm4.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm4.FormCreate(Sender: TObject);
Begin
  caption := 'Help';
  SynEdit1.text :=
    '// This is a list of all inbuild functions, that you can use.' + LineEnding +
    '// Types     : Integer, Boolean, Single, TPixel' + LineEnding +
    '// Statements: :=, If Then Else, For To / Downto Do, While Do, own functions' + LineEnding +
    '// Operators : + - * / div mod, trunc round, not and or xor, = <> < > <= >=' + LineEnding +
    '//' + LineEnding +
    '// r, g, b, x, y and SliderValue are in the range [0 .. 1]' + LineEnding +
    '// a is the transparency (0 = opaque, 1 = invisible)' + LineEnding +
    '';
End;

End.

