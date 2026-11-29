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

Unit ugfxtransformdialog;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, Forms, StdCtrls, ExtCtrls, ComCtrls, Graphics, ugfxmodel, ugfxraster;

Type
  TGfxTransformDialog = Class(TForm)
    ApplyButton: TButton;
    CancelButton: TButton;
    Preview: TImage;
    TransformSlider: TTrackBar;
    ValueLabel: TLabel;
    StatusLabel: TLabel;
    Procedure TransformChange(Sender: TObject);
  private
    FDocument: TGfxDocument;
    FScale: Boolean;
    FBackground: Integer;
    FMaxCoordinate: Double;
    Function TransformValue: Double;
  public
    Class Function ChooseTransform(AOwner: TComponent; ADocument: TGfxDocument;
      AScale: Boolean; ABackground: Integer; Out AValue: Double): Boolean;
  End;

Procedure LoadGfxPreviewBitmap(ABitmap: TBitmap; ASize, ABackground: Integer;
  Const APixels: TGfxPixels);

Implementation

Uses
  SysUtils, Math, Controls, IntfGraphics, FPImage, ugfxtypes;

{$R *.lfm}

Procedure LoadGfxPreviewBitmap(ABitmap: TBitmap; ASize, ABackground: Integer;
  Const APixels: TGfxPixels);
Var
  Image: TLazIntfImage;
  Pixel: TGfxColor;
  X, Y, Gray, Background: Integer;

  Function Blend(Channel: Byte): Byte;
  Begin
    Result := (Channel * Pixel.A + Background + 127) Div 255;
  End;

Begin
  ABitmap.PixelFormat := pf24bit;
  ABitmap.SetSize(ASize, ASize);
  Image := ABitmap.CreateIntfImage;
  Try
    For Y := 0 To ASize - 1 Do
      For X := 0 To ASize - 1 Do Begin
        Case ABackground Of
          1: Gray := 245;
          2: Gray := 48;
        Else
          If Odd((X Div 8) + (Y Div 8)) Then
            Gray := 192
          Else
            Gray := 232;
        End;
        Pixel := APixels[Y * ASize + X];
        Background := Gray * (255 - Pixel.A);
        Image.Colors[X, Y] := FPColor(257 * Blend(Pixel.R),
          257 * Blend(Pixel.G), 257 * Blend(Pixel.B), 65535);
      End;
    ABitmap.LoadFromIntfImage(Image);
  Finally
    Image.Free;
  End;
End;

Class Function TGfxTransformDialog.ChooseTransform(AOwner: TComponent;
  ADocument: TGfxDocument; AScale: Boolean; ABackground: Integer; Out AValue: Double): Boolean;
Var
  Dialog: TGfxTransformDialog;
  PointPosition: TGfxPosition;
  I, J: Integer;
Begin
  Dialog := TGfxTransformDialog.Create(AOwner);
  Try
    Dialog.FScale := AScale;
    Dialog.FBackground := ABackground;
    If AScale Then Begin
      Dialog.Caption := 'Scale all geometry';
      Dialog.TransformSlider.SetParams(100, 10, 200);
      For I := 0 To ADocument.LayerCount - 1 Do
        For J := 0 To ADocument.Layers[I].PointCount - 1 Do Begin
          PointPosition := ADocument.Layers[I].Points[J].Position;
          Dialog.FMaxCoordinate := Max(Dialog.FMaxCoordinate,
            Max(Abs(PointPosition.X), Abs(PointPosition.Y)));
        End;
    End
    Else Begin
      Dialog.Caption := 'Rotate all geometry';
      Dialog.TransformSlider.SetParams(0, 0, 360);
    End;
    Dialog.FDocument := ADocument;
    Dialog.TransformChange(Nil);
    Result := Dialog.ShowModal = mrOk;
    If Result Then AValue := Dialog.TransformValue;
  Finally
    Dialog.Free;
  End;
End;

Function TGfxTransformDialog.TransformValue: Double;
Begin
  Result := TransformSlider.Position;
  If FScale Then Result := Result / 100;
End;

Procedure TGfxTransformDialog.TransformChange(Sender: TObject);
Const
  MaxPreviewSize = 128;
Var
  Candidate: TGfxDocument;
  Value: Double;
Begin
  If FDocument = Nil Then Exit;
  Value := TransformValue;
  StatusLabel.Caption := '';
  If FScale Then Begin
    ValueLabel.Caption := 'Scale factor: ' + FormatFloat('0.00', Value);
    If FMaxCoordinate * Value > 0.5 Then
      StatusLabel.Caption := 'Some points are clamped to the canvas edge.';
  End
  Else
    ValueLabel.Caption := Format('Angle: %d degrees counterclockwise', [TransformSlider.Position]);
  Candidate := FDocument.Clone;
  Try
    Try
      If FScale Then
        Candidate.ScaleGeometry(Value)
      Else
        Candidate.RotateGeometry(Value);
      ApplyButton.Enabled := True;
    Except
      On E: EGfxModelError Do Begin
        StatusLabel.Caption := E.Message;
        ApplyButton.Enabled := False;
      End;
    End;
    Candidate.ImageSize := Min(Candidate.ImageSize, MaxPreviewSize);
    LoadGfxPreviewBitmap(Preview.Picture.Bitmap, Candidate.ImageSize, FBackground,
      RenderGfxDocument(Candidate));
    Preview.Invalidate;
  Finally
    Candidate.Free;
  End;
End;

End.

