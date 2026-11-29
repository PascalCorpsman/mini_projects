(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GFX Creator                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit ugfxformula;

{$MODE objfpc}{$H+}

Interface

Uses
  ugfxtypes, ugfxmodel;

Const
  GfxMaxFormulaPoints = 128;

Type
  TGfxFormulaGenerator = Class
  private
    FPoints: Array Of TGfxPosition;
    FClampedCount: Integer;
    Function GetCount: Integer;
    Function GetPoint(AIndex: Integer): TGfxPosition;
  public
    Procedure Generate(Const AXExpression, AYExpression: String; ALastIndex: Integer);
    // Returns an edited copy; the source document is never modified.
    Function CreateDocument(ASource: TGfxDocument; AConnect: Boolean;
      Out APointIds: TGfxIdArray): TGfxDocument;
    Property Count: Integer read GetCount;
    Property Points[AIndex: Integer]: TGfxPosition read GetPoint;
    Property ClampedCount: Integer read FClampedCount;
  End;

Implementation

Uses
  SysUtils, Math, umathsolver;

Function SubstituteVariables(Const Expression: String; T, N: Integer): String;
Var
  I, Start: Integer;
  Token: String;
Begin
  Result := '';
  I := 1;
  While I <= Length(Expression) Do Begin
    Start := I;
    If Expression[I] In ['a'..'z', 'A'..'Z', '_'] Then Begin
      Inc(I);
      While (I <= Length(Expression)) And
        (Expression[I] In ['a'..'z', 'A'..'Z', '0'..'9', '_']) Do
        Inc(I);
      Token := Copy(Expression, Start, I - Start);
      If LowerCase(Token) = 't' Then
        Token := '(' + IntToStr(T) + ')'
      Else If LowerCase(Token) = 'n' Then
        Token := '(' + IntToStr(N) + ')';
      Result := Result + Token;
    End
    Else Begin
      Result := Result + Expression[I];
      Inc(I);
    End;
  End;
End;

Procedure TGfxFormulaGenerator.Generate(Const AXExpression, AYExpression: String;
  ALastIndex: Integer);
Var
  NewPoints: Array Of TGfxPosition;
  Position, Clamped: TGfxPosition;
  I, ClampedPoints: Integer;
  PreviousSeparator: Char;
  Settings: TFormatSettings;
  XExpression, YExpression: String;

  Function Coordinate(Const Expression, Axis: String; T: Integer): Double;
  Var
    Value: String;
  Begin
    Value := EvalString(SubstituteVariables(Expression, T, ALastIndex));
    If Not TryStrToFloat(Value, Result, Settings) Or IsNan(Result) Or IsInfinite(Result) Then
      Raise EGfxModelError.CreateFmt(
        '%s formula could not be evaluated at t = %d. Check its syntax and numeric domain.',
        [Axis, T]);
  End;

Begin
  If (ALastIndex < 0) Or (ALastIndex >= GfxMaxFormulaPoints) Then
    Raise EGfxModelError.CreateFmt('N must be a whole number from 0 to %d.',
      [GfxMaxFormulaPoints - 1]);
  If (Trim(AXExpression) = '') Or (Trim(AYExpression) = '') Then
    Raise EGfxModelError.Create('Enter both an X formula and a Y formula.');
  // Accept a decimal comma like the inspector inputs; commas have no other formula meaning.
  XExpression := StringReplace(AXExpression, ',', '.', [rfReplaceAll]);
  YExpression := StringReplace(AYExpression, ',', '.', [rfReplaceAll]);
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  NewPoints := Nil;
  SetLength(NewPoints, ALastIndex + 1);
  ClampedPoints := 0;
  PreviousSeparator := GetDecimalSeparator;
  SetDecimalSeparator('.');
  Try
    For I := 0 To ALastIndex Do Begin
      Position.X := Coordinate(XExpression, 'X', I);
      Position.Y := Coordinate(YExpression, 'Y', I);
      Clamped := GfxClampPosition(Position);
      If (Clamped.X <> Position.X) Or (Clamped.Y <> Position.Y) Then Inc(ClampedPoints);
      NewPoints[I] := Clamped;
    End;
  Finally
    SetDecimalSeparator(PreviousSeparator);
  End;
  FPoints := NewPoints;
  FClampedCount := ClampedPoints;
End;

Function TGfxFormulaGenerator.GetCount: Integer;
Begin
  Result := Length(FPoints);
End;

Function TGfxFormulaGenerator.GetPoint(AIndex: Integer): TGfxPosition;
Begin
  If (AIndex < 0) Or (AIndex >= Count) Then
    Raise EGfxModelError.Create('Formula point index is out of range.');
  Result := FPoints[AIndex];
End;

Function TGfxFormulaGenerator.CreateDocument(ASource: TGfxDocument; AConnect: Boolean;
  Out APointIds: TGfxIdArray): TGfxDocument;
Var
  Layer: TGfxLayer;
  Ids: TGfxIdArray;
  Stroke: TGfxStroke;
  I: Integer;
Begin
  APointIds := Nil;
  If (ASource = Nil) Or (ASource.ActiveLayerIndex = GfxNoLayer) Then
    Raise EGfxModelError.Create('Choose a visible active layer before generating points.');
  If Count = 0 Then Raise EGfxModelError.Create('Generate a valid preview first.');
  Result := ASource.Clone;
  Try
    Layer := Result.Layers[Result.ActiveLayerIndex];
    Ids := Nil;
    SetLength(Ids, Count);
    Stroke.Color := GfxColor(35, 75, 120, 255);
    Stroke.Width := 2 / Result.ImageSize;
    For I := 0 To Count - 1 Do Begin
      Ids[I] := Layer.AddPoint(FPoints[I]).Id;
      If AConnect And (I > 0) Then Layer.AddLine(Ids[I - 1], Ids[I], Stroke);
    End;
    APointIds := Ids;
  Except
    Result.Free;
    Raise;
  End;
End;

End.

