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

unit ugfxnames;

{$mode objfpc}{$H+}

interface

function NormalizeGfxName(const AName: String): String;
function GfxNameKey(const AName: String): String;
procedure SplitGfxPath(const APath: String; out ALayerName, AObjectName: String);

implementation

uses
  SysUtils, ugfxtypes;

function NormalizeGfxName(const AName: String): String;
var
  I, Count: SizeInt;
  PendingSpace: Boolean;
begin
  Result := '';
  SetLength(Result, Length(AName));
  Count := 0;
  PendingSpace := False;
  for I := 1 to Length(AName) do begin
    case AName[I] of
      ' ':
        PendingSpace := Count > 0;
      'A'..'Z', 'a'..'z', '0'..'9', '_': begin
          if PendingSpace then begin
            Inc(Count);
            Result[Count] := ' ';
          end;
          Inc(Count);
          Result[Count] := AName[I];
          PendingSpace := False;
        end;
      else
        raise EGfxModelError.CreateFmt(
          'Invalid name character at position %d.', [I]);
    end;
  end;
  if Count = 0 then
    raise EGfxModelError.Create('A name must not be empty.');
  SetLength(Result, Count);
end;

function GfxNameKey(const AName: String): String;
var
  I: SizeInt;
begin
  Result := NormalizeGfxName(AName);
  for I := 1 to Length(Result) do
    if Result[I] in ['a'..'z'] then
      Result[I] := Chr(Ord(Result[I]) - Ord('a') + Ord('A'));
end;

procedure SplitGfxPath(const APath: String; out ALayerName, AObjectName: String);
var
  Separator: SizeInt;
begin
  Separator := Pos('.', APath);
  if Separator = 0 then
    raise EGfxModelError.Create('An object path must have the form Layer.Object.');
  ALayerName := NormalizeGfxName(Copy(APath, 1, Separator - 1));
  AObjectName := NormalizeGfxName(Copy(APath, Separator + 1, Length(APath)));
end;

end.
