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
  ugfxraster;

Procedure ExportGfxImage(Const AFileName: String; ASize: Integer;
  Const APixels: TGfxPixels);

Implementation

Uses
  SysUtils, FPImage, FPWritePNG, FPWriteBMP, ugfxtypes;

Procedure ExportGfxImage(Const AFileName: String; ASize: Integer;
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
  Ext := LowerCase(ExtractFileExt(AFileName));
  IsBMP := Ext = '.bmp';
  If Not IsBMP And (Ext <> '.png') Then
    Raise EGfxModelError.Create('Choose a .png or .bmp file.');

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
      Writer := TFPWriterPNG.Create;
    Try
      If IsBMP Then
        TFPWriterBMP(Writer).BitsPerPixel := 24
      Else Begin
        TFPWriterPNG(Writer).UseAlpha := True;
        TFPWriterPNG(Writer).WordSized := False;
      End;
      Image.SaveToFile(AFileName, Writer);
    Finally
      Writer.Free;
    End;
  Finally
    Image.Free;
  End;
End;

End.

