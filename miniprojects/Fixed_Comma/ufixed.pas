(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of Fixed comma                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit ufixed;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils;


(*
 * If you get a compiler error with missing file
 * just create a file namend "ufixed.inc" in your project folder and
 * insert the following content:
 *
 * ---------- Content of file ----------

 {.$DEFINE AllowAccesToInternalData} // Zugriff auf die interne Datenstructur

   ---------- End content of file ----------
 *)




{$I ufixed.inc}

Type

  { TFixedComma }

  TFixedComma = Class
  private
    fone: uint64;
    fvalue: uint64;
    fn: integer;
    fp: integer;
    fsigned: Boolean;
    Function Clamp(AValue: int64): uint64;
    Function getValue: Double;
    Procedure setValue(AValue: Double);
  public
{$IFDEF AllowAccesToInternalData}
    Property RaWValue: uint64 read fvalue write fvalue;
{$ENDIF}
    Property Value: Double read getValue write setValue;
    Constructor Create(N, P: integer; Signed: Boolean); virtual;
    Destructor Destroy; override;
  End;

Operator + (a, b: TFixedComma): TFixedComma;
Operator - (a, b: TFixedComma): TFixedComma;
Operator * (a, b: TFixedComma): TFixedComma;
Operator / (a, b: TFixedComma): TFixedComma;

Implementation

Uses math;

Procedure Check(a, b: TFixedComma);
Begin
  If (a.fp <> b.fp) Then Raise exception.create('Oparand with different comma position');
  If (a.fn <> b.fn) Then Raise exception.create('Oparand with different bit width');
  If (a.fsigned <> b.fsigned) Then Raise exception.create('Oparand with different signing');
End;

// Erzeugt das Ergebnis einer Operation im Format von a, begrenzt auf dessen Wertebereich

Function CreateResult(Const a: TFixedComma; Value: int64): TFixedComma;
Begin
  If a.fsigned Then Begin
    result := TFixedComma.Create(a.fn, a.fp, a.fsigned);
  End
  Else Begin
    result := TFixedComma.Create(a.fn, a.fp - 1, a.fsigned); // Der Constructor addiert die 1 wieder dazu
  End;
  result.fvalue := result.Clamp(Value);
End;

Operator + (a, b: TFixedComma): TFixedComma;
Begin
  Check(a, b);
  result := CreateResult(a, int64(a.fvalue) + int64(b.fvalue));
End;

Operator - (a, b: TFixedComma): TFixedComma;
Begin
  Check(a, b);
  result := CreateResult(a, int64(a.fvalue) - int64(b.fvalue));
End;

Operator * (a, b: TFixedComma): TFixedComma;
Begin
  Check(a, b);
  If a.fsigned Then Begin
    result := CreateResult(a, SarInt64(int64(a.fvalue) * int64(b.fvalue), a.fp));
  End
  Else Begin
    result := CreateResult(a, (a.fvalue * b.fvalue) Shr a.fp);
  End;
End;

Operator / (a, b: TFixedComma): TFixedComma;
Var
  v: uint64;
Begin
  Check(a, b);
  If b.fvalue = 0 Then Raise exception.create('Division by zero.');
  If a.fsigned Then Begin
    result := CreateResult(a, (int64(a.fvalue) * int64(a.fone)) Div int64(b.fvalue));
  End
  Else Begin
    v := (a.fvalue * a.fone) Div b.fvalue;
    If v > High(uint32) Then v := High(uint32);
    result := CreateResult(a, v);
  End;
End;

{ TFixedComma }

Function TFixedComma.Clamp(AValue: int64): uint64;
Begin
  If fsigned Then Begin
    result := uint64(EnsureRange(AValue, -(int64(1) Shl (fn - 1)), (int64(1) Shl (fn - 1)) - 1));
  End
  Else Begin
    result := EnsureRange(AValue, 0, (int64(1) Shl fn) - 1);
  End;
End;

Function TFixedComma.getValue: Double;
Begin
  If fsigned Then Begin
    result := int64(fvalue) / fone;
  End
  Else Begin
    result := fvalue / fone;
  End;
End;

Procedure TFixedComma.setValue(AValue: Double);
Begin
  // Erst grob als Float begrenzen, damit trunc nicht überläuft
  fvalue := Clamp(trunc(EnsureRange(AValue * fone, -High(uint32), High(uint32))));
End;

Constructor TFixedComma.Create(N, P: integer; Signed: Boolean);
Begin
  Inherited create;
  If (n Mod 8 <> 0) Or (n <= 0) Or (n > 32) Then Begin
    Raise Exception.Create('Invalid Bitnumber.');
  End;
  If (p + 1 > n) Then Begin
    Raise Exception.Create('Invalid comma position.');
  End;
  fn := n;
  If Signed Then Begin
    fp := p;
  End
  Else Begin
    fp := p + 1;
  End;
  fone := 1 Shl fp;
  fsigned := Signed;
  fvalue := 0;
End;

Destructor TFixedComma.Destroy;
Begin

End;

End.

