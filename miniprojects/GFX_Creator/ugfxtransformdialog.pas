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
    FitRotationCheckBox: TCheckBox;
    Procedure TransformChange(Sender: TObject);
  private
    FDocument: TGfxDocument;
    FScale: Boolean;
    FBackground: Integer;
    FMaxCoordinate: Double;
    FFitScale: Double;
    Function TransformValue: Double;
    Function RotationScale: Double;
  public
    Class Function ChooseTransform(AOwner: TComponent; ADocument: TGfxDocument;
      AScale: Boolean; ABackground: Integer; Out AValue, ARotationScale: Double): Boolean;
  End;

Procedure LoadGfxPreviewBitmap(ABitmap: TBitmap; ASize, ABackground: Integer;
  Const APixels: TGfxPixels);
Procedure DrawGfxPreviewBitmap(ACanvas: TCanvas; Const ABounds: TRect;
  ABitmap: TBitmap; Var AScaled: TBitmap);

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

Procedure DrawGfxPreviewBitmap(ACanvas: TCanvas; Const ABounds: TRect;
  ABitmap: TBitmap; Var AScaled: TBitmap);
Var
  W, H, X, Y, SourceY: Integer;
  Source, ScaledImage: TLazIntfImage;
Begin
  W := ABounds.Right - ABounds.Left;
  H := ABounds.Bottom - ABounds.Top;
  If (W <= 0) Or (H <= 0) Then Exit;
  If (W <= ABitmap.Width) And (H <= ABitmap.Height) Then Begin
    If (W = ABitmap.Width) And (H = ABitmap.Height) Then
      ACanvas.Draw(ABounds.Left, ABounds.Top, ABitmap)
    Else
      ACanvas.StretchDraw(ABounds, ABitmap);
    Exit;
  End;

  If AScaled = Nil Then AScaled := TBitmap.Create;
  If (AScaled.Width <> W) Or (AScaled.Height <> H) Then Begin
    Source := ABitmap.CreateIntfImage;
    Try
      ScaledImage := TLazIntfImage.CreateCompatible(Source, W, H);
      Try
        // Sample at pixel centers so integer zooms reproduce equally sized blocks.
        For Y := 0 To H - 1 Do Begin
          SourceY := ((2 * Y + 1) * Source.Height) Div (2 * H);
          For X := 0 To W - 1 Do
            ScaledImage.Colors[X, Y] := Source.Colors[
              ((2 * X + 1) * Source.Width) Div (2 * W), SourceY];
        End;
        AScaled.LoadFromIntfImage(ScaledImage);
      Finally
        ScaledImage.Free;
      End;
    Finally
      Source.Free;
    End;
  End;
  ACanvas.Draw(ABounds.Left, ABounds.Top, AScaled);
End;

Class Function TGfxTransformDialog.ChooseTransform(AOwner: TComponent;
  ADocument: TGfxDocument; AScale: Boolean; ABackground: Integer;
  Out AValue, ARotationScale: Double): Boolean;
Var
  Dialog: TGfxTransformDialog;
  PointPosition: TGfxPosition;
  I, J: Integer;
Begin
  Dialog := TGfxTransformDialog.Create(AOwner);
  Try
    Dialog.FScale := AScale;
    Dialog.FBackground := ABackground;
    Dialog.FitRotationCheckBox.Visible := Not AScale;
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
      Dialog.FFitScale := GfxRotationFitScale(ADocument);
    End;
    Dialog.FDocument := ADocument;
    Dialog.TransformChange(Nil);
    Result := Dialog.ShowModal = mrOk;
    If Result Then Begin
      AValue := Dialog.TransformValue;
      ARotationScale := Dialog.RotationScale;
    End;
  Finally
    Dialog.Free;
  End;
End;

Function TGfxTransformDialog.TransformValue: Double;
Begin
  Result := TransformSlider.Position;
  If FScale Then Result := Result / 100;
End;

Function TGfxTransformDialog.RotationScale: Double;
Begin
  Result := 1;
  If Not FScale And FitRotationCheckBox.Checked Then Result := FFitScale;
End;

Procedure TGfxTransformDialog.TransformChange(Sender: TObject);
Const
  MaxPreviewSize = 128;
Var
  Candidate: TGfxDocument;
  Value, FitScale: Double;
Begin
  If FDocument = Nil Then Exit;
  Value := TransformValue;
  StatusLabel.Caption := '';
  If FScale Then Begin
    ValueLabel.Caption := 'Scale factor: ' + FormatFloat('0.00', Value);
    If FMaxCoordinate * Value > 0.5 Then
      StatusLabel.Caption := 'Some points are clamped to the canvas edge.';
  End
  Else Begin
    ValueLabel.Caption := Format('Angle: %d degrees counterclockwise', [TransformSlider.Position]);
    If FitRotationCheckBox.Checked Then Begin
      FitScale := RotationScale;
      If FitScale < 1 Then
        StatusLabel.Caption := Format('Scale: %.2f%% of the original.', [FitScale * 100])
      Else
        StatusLabel.Caption := 'The drawing already fits at every angle.';
    End;
  End;
  Candidate := FDocument.Clone;
  Try
    Try
      If FScale Then
        Candidate.ScaleGeometry(Value)
      Else Begin
        Candidate.ScaleGeometry(RotationScale);
        Candidate.RotateGeometry(Value);
      End;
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

