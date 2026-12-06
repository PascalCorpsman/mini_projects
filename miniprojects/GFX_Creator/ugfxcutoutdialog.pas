Unit ugfxcutoutdialog;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, Forms, Controls, StdCtrls, CheckLst, ExtCtrls, Graphics, ugfxtypes,
  ugfxmodel;

Type
  TGfxCutoutDialog = Class(TForm)
    ApplyButton: TButton;
    CancelButton: TButton;
    CutoutList: TCheckListBox;
    InstructionsLabel: TLabel;
    Preview: TPaintBox;
    Procedure CutoutListClickCheck(Sender: TObject);
    Procedure PreviewPaint(Sender: TObject);
  private
    FArea: TGfxArea;
    FBitmap: TBitmap;
    Function CheckedIds: TGfxIdArray;
    Procedure UpdatePreview;
  public
    Class Function Choose(AOwner: TComponent; Area: TGfxArea;
      Out CutoutIds: TGfxIdArray): Boolean;
  End;

Implementation

Uses
  IntfGraphics, FPImage, ugfxraster;

{$R *.lfm}

Function TGfxCutoutDialog.CheckedIds: TGfxIdArray;
Var
  I, Count: Integer;
Begin
  Result := Nil;
  SetLength(Result, CutoutList.Count);
  Count := 0;
  For I := 0 To CutoutList.Count - 1 Do
    If CutoutList.Checked[I] Then Begin
      Result[Count] := TGfxObject(CutoutList.Items.Objects[I]).Id;
      Inc(Count);
    End;
  SetLength(Result, Count);
End;

Procedure TGfxCutoutDialog.UpdatePreview;
Const
  PreviewSize = 248;
Var
  Mask: TGfxPickMap;
  Image: TLazIntfImage;
  Colors: Array[0..1] Of TFPColor;
  X, Y: Integer;
Begin
  Mask := RenderGfxCutoutPreview(FArea, PreviewSize, CheckedIds);
  Colors[0] := TColorToFPColor(clWhite);
  Colors[1] := TColorToFPColor($00C0C0C0);
  FBitmap.PixelFormat := pf24bit;
  FBitmap.SetSize(PreviewSize, PreviewSize);
  Image := FBitmap.CreateIntfImage;
  Try
    For Y := 0 To PreviewSize - 1 Do
      For X := 0 To PreviewSize - 1 Do
        Image.Colors[X, Y] := Colors[Mask[Y * PreviewSize + X]];
    FBitmap.LoadFromIntfImage(Image);
  Finally
    Image.Free;
  End;
  Preview.Invalidate;
End;

Procedure TGfxCutoutDialog.CutoutListClickCheck(Sender: TObject);
Begin
  UpdatePreview;
End;

Procedure TGfxCutoutDialog.PreviewPaint(Sender: TObject);
Begin
  If FBitmap <> Nil Then Preview.Canvas.StretchDraw(Preview.ClientRect, FBitmap);
End;

Class Function TGfxCutoutDialog.Choose(AOwner: TComponent; Area: TGfxArea;
  Out CutoutIds: TGfxIdArray): Boolean;
Var
  Dialog: TGfxCutoutDialog;
  Layer: TGfxLayer;
  I: Integer;
  Id: TGfxId;
  Current: TGfxIdArray;

  Procedure AddCandidate(AObject: TGfxObject; Const AKind: String);
  Begin
    If Area.CanUseCutout(AObject) Then
      Dialog.CutoutList.Items.AddObject(AObject.Name + ' (' + AKind + ')', AObject);
  End;

Begin
  CutoutIds := Nil;
  Dialog := TGfxCutoutDialog.Create(AOwner);
  Try
    Dialog.FArea := Area;
    Dialog.FBitmap := TBitmap.Create;
    Dialog.Caption := 'Cutouts for ' + Area.Name;
    Layer := Area.Layer;
    For I := 0 To Layer.AreaCount - 1 Do AddCandidate(Layer.Areas[I], 'area');
    For I := 0 To Layer.SegmentCount - 1 Do AddCandidate(Layer.Segments[I], 'circle');
    Current := Area.CutoutIds;
    For I := 0 To Dialog.CutoutList.Count - 1 Do
      For Id In Current Do
        If TGfxObject(Dialog.CutoutList.Items.Objects[I]).Id = Id Then
          Dialog.CutoutList.Checked[I] := True;
    If Dialog.CutoutList.Count = 0 Then
      Dialog.InstructionsLabel.Caption := 'No eligible areas or circles on this layer.';
    Dialog.UpdatePreview;
    Result := Dialog.ShowModal = mrOK;
    If Result Then CutoutIds := Dialog.CheckedIds;
  Finally
    Dialog.FBitmap.Free;
    Dialog.FBitmap := Nil;
    Dialog.Free;
  End;
End;

End.
