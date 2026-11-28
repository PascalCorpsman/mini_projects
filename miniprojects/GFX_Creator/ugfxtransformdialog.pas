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

unit ugfxtransformdialog;

{$mode objfpc}{$H+}

interface

uses
  Classes, Forms, StdCtrls, ExtCtrls, ComCtrls, Graphics, ugfxmodel, ugfxraster;

type
  TGfxTransformDialog = class(TForm)
    ApplyButton: TButton;
    CancelButton: TButton;
    Preview: TImage;
    TransformSlider: TTrackBar;
    ValueLabel: TLabel;
    StatusLabel: TLabel;
    procedure TransformChange(Sender: TObject);
  private
    FDocument: TGfxDocument;
    FScale: Boolean;
    FBackground: Integer;
    FMaxCoordinate: Double;
    function TransformValue: Double;
  public
    class function ChooseTransform(AOwner: TComponent; ADocument: TGfxDocument;
      AScale: Boolean; ABackground: Integer; out AValue: Double): Boolean;
  end;

procedure LoadGfxPreviewBitmap(ABitmap: TBitmap; ASize, ABackground: Integer;
  const APixels: TGfxPixels);

implementation

uses
  SysUtils, Math, Controls, IntfGraphics, FPImage, ugfxtypes;

{$R *.lfm}

procedure LoadGfxPreviewBitmap(ABitmap: TBitmap; ASize, ABackground: Integer;
  const APixels: TGfxPixels);
var
  Image: TLazIntfImage;
  Pixel: TGfxColor;
  X, Y, Gray, Background: Integer;

  function Blend(Channel: Byte): Byte;
  begin
    Result := (Channel * Pixel.A + Background + 127) div 255;
  end;

begin
  ABitmap.PixelFormat := pf24bit;
  ABitmap.SetSize(ASize, ASize);
  Image := ABitmap.CreateIntfImage;
  try
    for Y := 0 to ASize - 1 do
      for X := 0 to ASize - 1 do begin
        case ABackground of
          1: Gray := 245;
          2: Gray := 48;
        else
          if Odd((X div 8) + (Y div 8)) then Gray := 192 else Gray := 232;
        end;
        Pixel := APixels[Y * ASize + X];
        Background := Gray * (255 - Pixel.A);
        Image.Colors[X, Y] := FPColor(257 * Blend(Pixel.R),
          257 * Blend(Pixel.G), 257 * Blend(Pixel.B), 65535);
      end;
    ABitmap.LoadFromIntfImage(Image);
  finally
    Image.Free;
  end;
end;

class function TGfxTransformDialog.ChooseTransform(AOwner: TComponent;
  ADocument: TGfxDocument; AScale: Boolean; ABackground: Integer; out AValue: Double): Boolean;
var
  Dialog: TGfxTransformDialog;
  PointPosition: TGfxPosition;
  I, J: Integer;
begin
  Dialog := TGfxTransformDialog.Create(AOwner);
  try
    Dialog.FScale := AScale;
    Dialog.FBackground := ABackground;
    if AScale then begin
      Dialog.Caption := 'Scale all geometry';
      Dialog.TransformSlider.SetParams(100, 10, 200);
      for I := 0 to ADocument.LayerCount - 1 do
        for J := 0 to ADocument.Layers[I].PointCount - 1 do begin
          PointPosition := ADocument.Layers[I].Points[J].Position;
          Dialog.FMaxCoordinate := Max(Dialog.FMaxCoordinate,
            Max(Abs(PointPosition.X), Abs(PointPosition.Y)));
        end;
    end
    else begin
      Dialog.Caption := 'Rotate all geometry';
      Dialog.TransformSlider.SetParams(0, 0, 360);
    end;
    Dialog.FDocument := ADocument;
    Dialog.TransformChange(nil);
    Result := Dialog.ShowModal = mrOk;
    if Result then AValue := Dialog.TransformValue;
  finally
    Dialog.Free;
  end;
end;

function TGfxTransformDialog.TransformValue: Double;
begin
  Result := TransformSlider.Position;
  if FScale then Result := Result / 100;
end;

procedure TGfxTransformDialog.TransformChange(Sender: TObject);
const
  MaxPreviewSize = 128;
var
  Candidate: TGfxDocument;
  Value: Double;
begin
  if FDocument = nil then Exit;
  Value := TransformValue;
  StatusLabel.Caption := '';
  if FScale then begin
    ValueLabel.Caption := 'Scale factor: ' + FormatFloat('0.00', Value);
    if FMaxCoordinate * Value > 0.5 then
      StatusLabel.Caption := 'Some points are clamped to the canvas edge.';
  end
  else
    ValueLabel.Caption := Format('Angle: %d degrees counterclockwise', [TransformSlider.Position]);
  Candidate := FDocument.Clone;
  try
    try
      if FScale then Candidate.ScaleGeometry(Value)
      else Candidate.RotateGeometry(Value);
      ApplyButton.Enabled := True;
    except
      on E: EGfxModelError do begin
        StatusLabel.Caption := E.Message;
        ApplyButton.Enabled := False;
      end;
    end;
    Candidate.ImageSize := Min(Candidate.ImageSize, MaxPreviewSize);
    LoadGfxPreviewBitmap(Preview.Picture.Bitmap, Candidate.ImageSize, FBackground,
      RenderGfxDocument(Candidate));
    Preview.Invalidate;
  finally
    Candidate.Free;
  end;
end;

end.
