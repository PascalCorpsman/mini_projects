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
Unit ugfxformuladialog;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, Forms, Controls, Graphics, StdCtrls, ExtCtrls,
  ugfxtypes, ugfxmodel, ugfxformula;

Type
  TGfxFormulaDialog = Class(TForm)
    XLabel: TLabel;
    XEdit: TEdit;
    YLabel: TLabel;
    YEdit: TEdit;
    NLabel: TLabel;
    NEdit: TEdit;
    ConnectCheck: TCheckBox;
    SyntaxLabel: TLabel;
    CircleExampleMemo: TMemo;
    PreviewLabel: TLabel;
    Preview: TPaintBox;
    StatusLabel: TLabel;
    CreateButton: TButton;
    CancelButton: TButton;
    PreviewTimer: TTimer;
    Procedure InputChange(Sender: TObject);
    Procedure ConnectChange(Sender: TObject);
    Procedure UpdatePreview(Sender: TObject);
    Procedure PreviewPaint(Sender: TObject);
    Procedure CreateClick(Sender: TObject);
  private
    FSource, FCreatedDocument: TGfxDocument;
    FBasePreview: TBitmap;
    FGenerator: TGfxFormulaGenerator;
    FPointIds: TGfxIdArray;
    FValid: Boolean;
    Procedure ShowError(Const AMessage: String);
  public
    Class Function Choose(AOwner: TComponent; ASource: TGfxDocument;
      ABasePreview: TBitmap; Out ADocument: TGfxDocument;
      Out APointIds: TGfxIdArray): Boolean;
  End;

Implementation

Uses
  SysUtils, Math, Types;

{$R *.lfm}

Class Function TGfxFormulaDialog.Choose(AOwner: TComponent; ASource: TGfxDocument;
  ABasePreview: TBitmap; Out ADocument: TGfxDocument; Out APointIds: TGfxIdArray): Boolean;
Var
  Dialog: TGfxFormulaDialog;
Begin
  ADocument := Nil;
  APointIds := Nil;
  Dialog := TGfxFormulaDialog.Create(AOwner);
  Try
    Dialog.FSource := ASource;
    Dialog.FBasePreview := ABasePreview;
    Dialog.FGenerator := TGfxFormulaGenerator.Create;
    Dialog.Caption := 'Formula points - ' + ASource.Layers[ASource.ActiveLayerIndex].Name;
    Dialog.UpdatePreview(Nil);
    Result := Dialog.ShowModal = mrOK;
    If Result Then Begin
      ADocument := Dialog.FCreatedDocument;
      Dialog.FCreatedDocument := Nil;
      APointIds := Dialog.FPointIds;
    End;
  Finally
    Dialog.PreviewTimer.Enabled := False;
    Dialog.FCreatedDocument.Free;
    Dialog.FGenerator.Free;
    Dialog.Free;
  End;
End;

Procedure TGfxFormulaDialog.InputChange(Sender: TObject);
Begin
  If FGenerator = Nil Then Exit;
  FValid := False;
  CreateButton.Enabled := False;
  StatusLabel.Font.Color := clWindowText;
  StatusLabel.Caption := 'Updating preview...';
  Preview.Invalidate;
  PreviewTimer.Enabled := False;
  PreviewTimer.Enabled := True;
End;

Procedure TGfxFormulaDialog.ConnectChange(Sender: TObject);
Begin
  Preview.Invalidate;
End;

Procedure TGfxFormulaDialog.ShowError(Const AMessage: String);
Begin
  FValid := False;
  CreateButton.Enabled := False;
  StatusLabel.Font.Color := clRed;
  StatusLabel.Caption := AMessage;
  Preview.Invalidate;
End;

Procedure TGfxFormulaDialog.UpdatePreview(Sender: TObject);
Var
  N: Integer;
Begin
  PreviewTimer.Enabled := False;
  Try
    If Not TryStrToInt(Trim(NEdit.Text), N) Then
      Raise EGfxModelError.Create('N must be a whole number from 0 to 127.');
    FGenerator.Generate(XEdit.Text, YEdit.Text, N);
    FValid := True;
    CreateButton.Enabled := True;
    StatusLabel.Font.Color := clWindowText;
    StatusLabel.Caption := Format('%d point(s); %d clamped to the canvas.',
      [FGenerator.Count, FGenerator.ClampedCount]);
    Preview.Invalidate;
  Except
    On E: EGfxModelError Do ShowError(E.Message);
  End;
End;

Procedure TGfxFormulaDialog.PreviewPaint(Sender: TObject);
Var
  Bounds: TRect;
  ScreenPoint, PreviousPoint: TPoint;
  ModelPoint: TGfxPosition;
  I, Side: Integer;
Begin
  Preview.Canvas.Brush.Color := clBtnFace;
  Preview.Canvas.FillRect(Preview.ClientRect);
  Side := Max(0, Min(Preview.Width, Preview.Height) - 8);
  Bounds := Rect((Preview.Width - Side) Div 2, (Preview.Height - Side) Div 2,
    (Preview.Width + Side) Div 2, (Preview.Height + Side) Div 2);
  If (FBasePreview <> Nil) And Not FBasePreview.Empty Then
    Preview.Canvas.StretchDraw(Bounds, FBasePreview);
  If Not FValid Then Exit;
  Preview.Canvas.Pen.Color := RGBToColor(35, 75, 120);
  Preview.Canvas.Brush.Color := clHighlight;
  PreviousPoint := Types.Point(0, 0);
  For I := 0 To FGenerator.Count - 1 Do Begin
    ModelPoint := FGenerator.Points[I];
    ScreenPoint := Types.Point(Bounds.Left + Round((ModelPoint.X + 0.5) * (Side - 1)),
      Bounds.Top + Round((0.5 - ModelPoint.Y) * (Side - 1)));
    If ConnectCheck.Checked And (I > 0) Then Begin
      Preview.Canvas.MoveTo(PreviousPoint.X, PreviousPoint.Y);
      Preview.Canvas.LineTo(ScreenPoint.X, ScreenPoint.Y);
    End;
    Preview.Canvas.Ellipse(ScreenPoint.X - 3, ScreenPoint.Y - 3, ScreenPoint.X + 4, ScreenPoint.Y + 4);
    PreviousPoint := ScreenPoint;
  End;
End;

Procedure TGfxFormulaDialog.CreateClick(Sender: TObject);
Begin
  If Not FValid Then UpdatePreview(Nil);
  If Not FValid Then Exit;
  Try
    FCreatedDocument := FGenerator.CreateDocument(FSource, ConnectCheck.Checked, FPointIds);
    ModalResult := mrOK;
  Except
    On E: EGfxModelError Do ShowError(E.Message);
  End;
End;

End.

