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

Unit ugfxexport;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, ugfxraster;

Type
  TGfxFrameRenderer = Function(AIndex, ASize: Integer): TGfxPixels Of Object;

Procedure ExportGfxImage(Const AFileName: String; ASize: Integer;
  Const APixels: TGfxPixels);
Procedure WriteGfxPNG(AStream: TStream; ASize: Integer; Const APixels: TGfxPixels);
Procedure GfxSheetLayout(AFrameCount, ARequestedColumns: Integer; Out AColumns, ARows: Integer);
Procedure ExportGfxSpriteSheet(Const AFileName: String; ASize, AFrameCount,
  ARequestedColumns: Integer; ARenderFrame: TGfxFrameRenderer);
Procedure WriteGfxSpriteSheetPNG(AStream: TStream; ASize, AFrameCount,
  ARequestedColumns: Integer; ARenderFrame: TGfxFrameRenderer);

Implementation

Uses
  SysUtils, Math, FPImage, FPWritePNG, FPWriteBMP, ugfxtypes, ugfxmodel;

Function CreatePNGWriter: TFPWriterPNG;
Begin
  Result := TFPWriterPNG.Create;
  Result.UseAlpha := True;
  Result.WordSized := False;
End;

Procedure GfxSheetLayout(AFrameCount, ARequestedColumns: Integer; Out AColumns, ARows: Integer);
Begin
  If (AFrameCount < 1) Or (AFrameCount > GfxMaxAnimationFrames) Then
    Raise EGfxModelError.Create('Invalid animation frame count.');
  If (ARequestedColumns < 0) Or (ARequestedColumns > GfxMaxAnimationFrames) Then
    Raise EGfxModelError.Create('Invalid sprite sheet column count.');
  If ARequestedColumns = 0 Then AColumns := Ceil(Sqrt(AFrameCount))
  Else AColumns := Min(ARequestedColumns, AFrameCount);
  ARows := (AFrameCount + AColumns - 1) Div AColumns;
End;

Procedure WriteGfxSpriteSheet(Const AFileName: String; AStream: TStream;
  ASize, AFrameCount, ARequestedColumns: Integer; ARenderFrame: TGfxFrameRenderer);
Var
  Image: TFPCompactImgRGBA8Bit;
  Writer: TFPWriterPNG;
  Pixels: TGfxPixels;
  Pixel: TGfxColor;
  Columns, Rows, I, Left, Top, X, Y: Integer;
Begin
  If (AStream = Nil) And (LowerCase(ExtractFileExt(AFileName)) <> '.png') Then
    Raise EGfxModelError.Create('Choose a .png file for the sprite sheet.');
  If (ASize < GfxMinImageSize) Or (ASize > GfxMaxImageSize) Then
    Raise EGfxModelError.Create('Invalid sprite sheet frame size.');
  GfxSheetLayout(AFrameCount, ARequestedColumns, Columns, Rows);
  Image := TFPCompactImgRGBA8Bit.Create(Columns * ASize, Rows * ASize);
  Try
    For I := 0 To Columns * Rows - 1 Do Begin
      Left := (I Mod Columns) * ASize;
      Top := (I Div Columns) * ASize;
      If I < AFrameCount Then Begin
        Pixels := ARenderFrame(I + 1, ASize);
        If Length(Pixels) <> ASize * ASize Then
          Raise EGfxModelError.CreateFmt('Rendered frame %d does not match the document size.', [I + 1]);
        For Y := 0 To ASize - 1 Do
          For X := 0 To ASize - 1 Do Begin
            Pixel := Pixels[Y * ASize + X];
            Image.Colors[Left + X, Top + Y] := FPColor(Pixel.R * 257, Pixel.G * 257,
              Pixel.B * 257, Pixel.A * 257);
          End;
      End
      Else
        For Y := 0 To ASize - 1 Do
          For X := 0 To ASize - 1 Do
            Image.Colors[Left + X, Top + Y] := FPColor(0, 0, 0, 0);
    End;
    Writer := CreatePNGWriter;
    Try
      If AStream <> Nil Then
        Image.SaveToStream(AStream, Writer)
      Else
        Image.SaveToFile(AFileName, Writer);
    Finally
      Writer.Free;
    End;
  Finally
    Image.Free;
  End;
End;

Procedure ExportGfxSpriteSheet(Const AFileName: String; ASize, AFrameCount,
  ARequestedColumns: Integer; ARenderFrame: TGfxFrameRenderer);
Begin
  WriteGfxSpriteSheet(AFileName, Nil, ASize, AFrameCount, ARequestedColumns, ARenderFrame);
End;

Procedure WriteGfxSpriteSheetPNG(AStream: TStream; ASize, AFrameCount,
  ARequestedColumns: Integer; ARenderFrame: TGfxFrameRenderer);
Begin
  WriteGfxSpriteSheet('', AStream, ASize, AFrameCount, ARequestedColumns, ARenderFrame);
End;

Procedure WriteGfxImage(Const AFileName: String; AStream: TStream; ASize: Integer;
  Const APixels: TGfxPixels);
Var
  Image: TFPMemoryImage;
  Writer: TFPCustomImageWriter;
  IsBMP: Boolean;
  Ext: String;
  Pixel: TGfxColor;
  X, Y: Integer;
Begin
  If (ASize < GfxMinImageSize) Or (ASize > GfxMaxImageSize) Or
    (Length(APixels) <> ASize * ASize) Then
    Raise EGfxModelError.Create('The rendered image does not match the document size.');
  IsBMP := False;
  If Not Assigned(AStream) Then Begin
    Ext := LowerCase(ExtractFileExt(AFileName));
    IsBMP := Ext = '.bmp';
    If Not IsBMP And (Ext <> '.png') Then
      Raise EGfxModelError.Create('Choose a .png or .bmp file.');
  End;

  Image := TFPMemoryImage.Create(ASize, ASize);
  Try
    For Y := 0 To ASize - 1 Do
      For X := 0 To ASize - 1 Do Begin
        Pixel := APixels[Y * ASize + X];
        If IsBMP Then Begin
          Case Pixel.A Of
            0: Pixel := GfxColor(255, 0, 255, 255);
            255:
              If (Pixel.R = 255) And (Pixel.G = 0) And (Pixel.B = 255) Then
                Raise EGfxModelError.Create(
                  'BMP reserves magenta (#FF00FF) for transparency. Use PNG or change the visible color.');
          Else
            Raise EGfxModelError.Create(
              'BMP cannot export partial transparency. Use PNG, or disable antialiasing and use opaque colors.');
          End;
        End;
        Image.Colors[X, Y] := FPColor(Pixel.R * 257, Pixel.G * 257,
          Pixel.B * 257, Pixel.A * 257);
      End;
    If IsBMP Then
      Writer := TFPWriterBMP.Create
    Else
      Writer := CreatePNGWriter;
    Try
      If IsBMP Then
        TFPWriterBMP(Writer).BitsPerPixel := 24;
      If Assigned(AStream) Then
        Image.SaveToStream(AStream, Writer)
      Else
        Image.SaveToFile(AFileName, Writer);
    Finally
      Writer.Free;
    End;
  Finally
    Image.Free;
  End;
End;

Procedure ExportGfxImage(Const AFileName: String; ASize: Integer;
  Const APixels: TGfxPixels);
Begin
  WriteGfxImage(AFileName, Nil, ASize, APixels);
End;

Procedure WriteGfxPNG(AStream: TStream; ASize: Integer; Const APixels: TGfxPixels);
Begin
  If Not Assigned(AStream) Then
    Raise EGfxModelError.Create('A destination stream is required for PNG export.');
  WriteGfxImage('', AStream, ASize, APixels);
End;

End.

