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

unit ugfxexport;

{$mode objfpc}{$H+}

interface

uses
  ugfxraster;

procedure ExportGfxImage(const AFileName: String; ASize: Integer;
  const APixels: TGfxPixels);

implementation

uses
  SysUtils, FPImage, FPWritePNG, FPWriteBMP, ugfxtypes;

procedure ExportGfxImage(const AFileName: String; ASize: Integer;
  const APixels: TGfxPixels);
var
  Image: TFPMemoryImage;
  Writer: TFPCustomImageWriter;
  IsBMP: Boolean;
  Ext: String;
  Pixel: TGfxColor;
  X, Y: Integer;
begin
  if (ASize < GfxMinImageSize) or (ASize > GfxMaxImageSize) or
    (Length(APixels) <> ASize * ASize) then
    raise EGfxModelError.Create('The rendered image does not match the document size.');
  Ext := LowerCase(ExtractFileExt(AFileName));
  IsBMP := Ext = '.bmp';
  if not IsBMP and (Ext <> '.png') then
    raise EGfxModelError.Create('Choose a .png or .bmp file.');

  Image := TFPMemoryImage.Create(ASize, ASize);
  try
    for Y := 0 to ASize - 1 do
      for X := 0 to ASize - 1 do begin
        Pixel := APixels[Y * ASize + X];
        if IsBMP then begin
          case Pixel.A of
            0: Pixel := GfxColor(255, 0, 255, 255);
            255:
              if (Pixel.R = 255) and (Pixel.G = 0) and (Pixel.B = 255) then
                raise EGfxModelError.Create(
                  'BMP reserves magenta (#FF00FF) for transparency. Use PNG or change the visible color.');
            else
              raise EGfxModelError.Create(
                'BMP cannot export partial transparency. Use PNG, or disable antialiasing and use opaque colors.');
          end;
        end;
        Image.Colors[X, Y] := FPColor(Pixel.R * 257, Pixel.G * 257,
          Pixel.B * 257, Pixel.A * 257);
      end;
    if IsBMP then
      Writer := TFPWriterBMP.Create
    else
      Writer := TFPWriterPNG.Create;
    try
      if IsBMP then
        TFPWriterBMP(Writer).BitsPerPixel := 24
      else begin
        TFPWriterPNG(Writer).UseAlpha := True;
        TFPWriterPNG(Writer).WordSized := False;
      end;
      Image.SaveToFile(AFileName, Writer);
    finally
      Writer.Free;
    end;
  finally
    Image.Free;
  end;
end;

end.
