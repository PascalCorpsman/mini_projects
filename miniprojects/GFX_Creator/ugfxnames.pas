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

Unit ugfxnames;

{$MODE objfpc}{$H+}

Interface

Function NormalizeGfxName(Const AName: String): String;
Function GfxNameKey(Const AName: String): String;
Procedure SplitGfxPath(Const APath: String; Out ALayerName, AObjectName: String);

Implementation

Uses
  SysUtils, ugfxtypes;

Function NormalizeGfxName(Const AName: String): String;
Var
  I, Count: SizeInt;
  PendingSpace: Boolean;
Begin
  Result := '';
  SetLength(Result, Length(AName));
  Count := 0;
  PendingSpace := False;
  For I := 1 To Length(AName) Do Begin
    Case AName[I] Of
      ' ':
        PendingSpace := Count > 0;
      'A'..'Z', 'a'..'z', '0'..'9', '_': Begin
          If PendingSpace Then Begin
            Inc(Count);
            Result[Count] := ' ';
          End;
          Inc(Count);
          Result[Count] := AName[I];
          PendingSpace := False;
        End;
    Else
      Raise EGfxModelError.CreateFmt(
        'Invalid name character at position %d.', [I]);
    End;
  End;
  If Count = 0 Then
    Raise EGfxModelError.Create('A name must not be empty.');
  SetLength(Result, Count);
End;

Function GfxNameKey(Const AName: String): String;
Var
  I: SizeInt;
Begin
  Result := NormalizeGfxName(AName);
  For I := 1 To Length(Result) Do
    If Result[I] In ['a'..'z'] Then
      Result[I] := Chr(Ord(Result[I]) - Ord('a') + Ord('A'));
End;

Procedure SplitGfxPath(Const APath: String; Out ALayerName, AObjectName: String);
Var
  Separator: SizeInt;
Begin
  Separator := Pos('.', APath);
  If Separator = 0 Then
    Raise EGfxModelError.Create('An object path must have the form Layer.Object.');
  ALayerName := NormalizeGfxName(Copy(APath, 1, Separator - 1));
  AObjectName := NormalizeGfxName(Copy(APath, Separator + 1, Length(APath)));
End;

End.

