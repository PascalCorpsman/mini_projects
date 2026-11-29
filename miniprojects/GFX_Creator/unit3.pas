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
Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ComCtrls, ExtCtrls,
  Grids, Spin, StdCtrls, ugfxmodel, ugfxraster;

Type
  TApplyAnimationDraft = Procedure(Const ADraft: TGfxAnimationDraft; ASaveAs: Boolean) Of Object;

  TForm3 = Class(TForm)
    AddKeyframeButton: TButton;
    RemoveKeyframeButton: TButton;
    ClearKeyframesButton: TButton;
    ExportButton: TButton;
    SpriteSheetSaveDialog: TSaveDialog;
    SaveAsButton: TButton;
    EditorPanel: TPanel;
    EditorHeader: TPanel;
    EditorFooter: TPanel;
    EditorSplitter: TSplitter;
    FrameCountLabel: TLabel;
    FrameCountEdit: TSpinEdit;
    SheetColumnsLabel: TLabel;
    SheetColumnsEdit: TSpinEdit;
    KeyframeGrid: TStringGrid;
    PrototypeLabel: TLabel;
    PreviewTabs: TPageControl;
    FrameTab: TTabSheet;
    SheetTab: TTabSheet;
    FramePreview: TPaintBox;
    SheetPreview: TPaintBox;
    TimelinePanel: TPanel;
    FrameLabel: TLabel;
    FrameSlider: TTrackBar;
    Procedure AddKeyframeClick(Sender: TObject);
    Procedure RemoveKeyframeClick(Sender: TObject);
    Procedure ClearKeyframesClick(Sender: TObject);
    Procedure TargetCellButtonClick(Sender: TObject; ACol, ARow: Integer);
    Procedure ExportClick(Sender: TObject);
    Procedure SaveAsClick(Sender: TObject);
    Procedure FrameCountChange(Sender: TObject);
    Procedure SheetColumnsChange(Sender: TObject);
    Procedure FrameSliderChange(Sender: TObject);
    Procedure PreviewTabChange(Sender: TObject);
    Procedure FramePreviewPaint(Sender: TObject);
    Procedure SheetPreviewPaint(Sender: TObject);
    Procedure SheetPreviewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
  private
    FSourceDocument: TGfxDocument;
    FDocument: TGfxDocument;
    FBackground: Integer;
    FFrameCount: Integer;
    FAppliedDraft: TGfxAnimationDraft;
    FApplyDraft: TApplyAnimationDraft;
    FTargetColumn, FIndexColumn, FValueColumn: TGridColumn;
    FFrameBitmap, FScaledFrame: TBitmap;
    FSheetFrames: Array Of Record
      Bitmap, Scaled: TBitmap;
    End;
    Function RenderFramePixels(AIndex, ASize: Integer): TGfxPixels;
    Procedure LoadGrid(Const ADraft: TGfxAnimationDraft);
    Procedure ApplyDraft(ASaveAs: Boolean);
    Function RenderFrame(AIndex, ASize: Integer): TBitmap;
    Procedure ClearPreviews;
    Procedure UpdatePreview;
    Function SheetBounds(Out AColumns, ARows, ATileSize: Integer): TRect;
    Function RequestedSheetColumns: Integer;
  public
    Procedure ShowPrototype(ADocument: TGfxDocument; ABackground: Integer;
      AApplyDraft: TApplyAnimationDraft);
  End;

Var
  Form3: TForm3;

Implementation

Uses
  Math, FPImage, ugfxtypes, ugfxexport, ugfxtransformdialog, ugfxtargetdialog;

{$R *.lfm}

Const
  DemoTarget = 'Rotation';

Procedure TForm3.ShowPrototype(ADocument: TGfxDocument; ABackground: Integer;
  AApplyDraft: TApplyAnimationDraft);
Var
  Draft: TGfxAnimationDraft;
Begin
  FDocument := ADocument.Clone;
  Try
    FSourceDocument := ADocument;
    FApplyDraft := AApplyDraft;
    FBackground := ABackground;
    If FTargetColumn = Nil Then Begin
      FTargetColumn := KeyframeGrid.Columns[0];
      FIndexColumn := KeyframeGrid.Columns[1];
      FValueColumn := KeyframeGrid.Columns[2];
    End;
    Draft := ADocument.AnimationDraft;
    If Draft.FrameCount = 0 Then Begin
      Draft.FrameCount := 32;
      Draft.SheetColumns := 8;
      SetLength(Draft.Keyframes, 2);
      Draft.Keyframes[0].Target := DemoTarget;
      Draft.Keyframes[0].Frame := '1';
      Draft.Keyframes[0].Value := '0';
      Draft.Keyframes[1].Target := DemoTarget;
      Draft.Keyframes[1].Frame := IntToStr(Draft.FrameCount + 1);
      Draft.Keyframes[1].Value := '360';
    End;
    FAppliedDraft := Draft;
    LoadGrid(Draft);
    PreviewTabs.ActivePage := FrameTab;
    FrameSlider.Position := 1;
    SheetColumnsEdit.Value := Draft.SheetColumns;
    FrameCountEdit.Value := Draft.FrameCount;
    FrameCountChange(Self);
    ShowModal;
    ApplyDraft(False);
  Finally
    FSourceDocument := Nil;
    FApplyDraft := Nil;
    FAppliedDraft := Default(TGfxAnimationDraft);
    ClearPreviews;
    FreeAndNil(FDocument);
    FFrameCount := 0;
  End;
End;

Procedure TForm3.LoadGrid(Const ADraft: TGfxAnimationDraft);
Var
  I: Integer;
Begin
  KeyframeGrid.RowCount := 2;
  KeyframeGrid.Rows[1].Clear;
  KeyframeGrid.RowCount := Max(2, Length(ADraft.Keyframes) + 1);
  For I := 0 To High(ADraft.Keyframes) Do Begin
    KeyframeGrid.Cells[FTargetColumn.Index, I + 1] := ADraft.Keyframes[I].Target;
    KeyframeGrid.Cells[FIndexColumn.Index, I + 1] := ADraft.Keyframes[I].Frame;
    KeyframeGrid.Cells[FValueColumn.Index, I + 1] := ADraft.Keyframes[I].Value;
  End;
End;

Procedure TForm3.ApplyDraft(ASaveAs: Boolean);
Var
  Draft: TGfxAnimationDraft;
  Keyframe: TGfxKeyframeDraft;
  I, Count: Integer;
Begin
  KeyframeGrid.EditorMode := False;
  Draft.FrameCount := FFrameCount;
  Draft.SheetColumns := RequestedSheetColumns;
  SetLength(Draft.Keyframes, KeyframeGrid.RowCount - KeyframeGrid.FixedRows);
  Count := 0;
  For I := KeyframeGrid.FixedRows To KeyframeGrid.RowCount - 1 Do Begin
    Keyframe.Target := KeyframeGrid.Cells[FTargetColumn.Index, I];
    Keyframe.Frame := KeyframeGrid.Cells[FIndexColumn.Index, I];
    Keyframe.Value := KeyframeGrid.Cells[FValueColumn.Index, I];
    If (Keyframe.Target = '') And (Keyframe.Frame = '') And (Keyframe.Value = '') Then Continue;
    Draft.Keyframes[Count] := Keyframe;
    Inc(Count);
  End;
  SetLength(Draft.Keyframes, Count);
  If ASaveAs Or Not SameAnimationDraft(Draft, FAppliedDraft) Then Begin
    FApplyDraft(Draft, ASaveAs);
    FAppliedDraft := Draft;
  End;
End;

Procedure TForm3.SaveAsClick(Sender: TObject);
Begin
  ApplyDraft(True);
End;

Procedure TForm3.AddKeyframeClick(Sender: TObject);
Begin
  KeyframeGrid.RowCount := KeyframeGrid.RowCount + 1;
  KeyframeGrid.Row := KeyframeGrid.RowCount - 1;
  KeyframeGrid.Cells[FIndexColumn.Index, KeyframeGrid.Row] := IntToStr(FrameSlider.Position);
  KeyframeGrid.Col := FTargetColumn.Index;
  KeyframeGrid.SetFocus;
End;

Procedure TForm3.RemoveKeyframeClick(Sender: TObject);
Begin
  If KeyframeGrid.Row < KeyframeGrid.FixedRows Then Exit;
  If KeyframeGrid.RowCount > KeyframeGrid.FixedRows + 1 Then
    KeyframeGrid.DeleteRow(KeyframeGrid.Row)
  Else
    KeyframeGrid.Rows[KeyframeGrid.Row].Clear;
End;

Procedure TForm3.ClearKeyframesClick(Sender: TObject);
Begin
  KeyframeGrid.EditorMode := False;
  KeyframeGrid.RowCount := KeyframeGrid.FixedRows + 1;
  KeyframeGrid.Rows[KeyframeGrid.FixedRows].Clear;
End;

Procedure TForm3.TargetCellButtonClick(Sender: TObject; ACol, ARow: Integer);
Var
  Path: String;
Begin
  If (ACol <> FTargetColumn.Index) Or (ARow < KeyframeGrid.FixedRows) Then Exit;
  KeyframeGrid.EditorMode := False;
  If TGfxTargetDialog.Choose(Self, FSourceDocument, Path) Then
    KeyframeGrid.Cells[ACol, ARow] := Path;
End;

Procedure TForm3.ExportClick(Sender: TObject);
Var
  FileName: String;
  PreviousCursor: TCursor;
Begin
  If Not SpriteSheetSaveDialog.Execute Then Exit;
  FileName := SpriteSheetSaveDialog.FileName;
  If ExtractFileExt(FileName) = '' Then FileName := FileName + '.png';
  If FileExists(FileName) And
    (MessageDlg('Replace the existing file?' + LineEnding + FileName,
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Exit;
  PreviousCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  Try
    Try
      ExportGfxSpriteSheet(FileName, FDocument.ImageSize, FFrameCount,
        RequestedSheetColumns, @RenderFramePixels);
    Except
      On E: EGfxModelError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
      On E: EStreamError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
      On E: EInOutError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
      On E: FPImageException Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
    End;
  Finally
    Screen.Cursor := PreviousCursor;
  End;
End;

Function TForm3.RenderFramePixels(AIndex, ASize: Integer): TGfxPixels;
Var
  Frame: TGfxDocument;
Begin
  Frame := FDocument.Clone;
  Try
    Frame.ImageSize := ASize;
    Frame.RotateGeometry(360.0 * (AIndex - 1) / FFrameCount, False);
    Result := RenderGfxDocument(Frame);
  Finally
    Frame.Free;
  End;
End;

Function TForm3.RenderFrame(AIndex, ASize: Integer): TBitmap;
Var
  Pixels: TGfxPixels;
Begin
  Pixels := RenderFramePixels(AIndex, ASize);
  Result := TBitmap.Create;
  Try
    LoadGfxPreviewBitmap(Result, ASize, FBackground, Pixels);
  Except
    Result.Free;
    Raise;
  End;
End;

Procedure TForm3.ClearPreviews;
Var
  I: Integer;
Begin
  FreeAndNil(FFrameBitmap);
  FreeAndNil(FScaledFrame);
  For I := 0 To High(FSheetFrames) Do Begin
    FSheetFrames[I].Bitmap.Free;
    FSheetFrames[I].Scaled.Free;
  End;
  SetLength(FSheetFrames, 0);
End;

Procedure TForm3.FrameCountChange(Sender: TObject);
Var
  Count: Integer;
Begin
  If FDocument = Nil Then Exit;
  Count := EnsureRange(FrameCountEdit.Value, FrameCountEdit.MinValue, FrameCountEdit.MaxValue);
  If FFrameCount <> Count Then Begin
    If (FFrameCount > 0) And (KeyframeGrid.RowCount = 3) And
      (KeyframeGrid.Cells[FTargetColumn.Index, 1] = DemoTarget) And
      (KeyframeGrid.Cells[FIndexColumn.Index, 1] = '1') And
      (KeyframeGrid.Cells[FValueColumn.Index, 1] = '0') And
      (KeyframeGrid.Cells[FTargetColumn.Index, 2] = DemoTarget) And
      (KeyframeGrid.Cells[FIndexColumn.Index, 2] = IntToStr(FFrameCount + 1)) And
      (KeyframeGrid.Cells[FValueColumn.Index, 2] = '360') Then
      KeyframeGrid.Cells[FIndexColumn.Index, 2] := IntToStr(Count + 1);
    FFrameCount := Count;
    ClearPreviews;
    FrameSlider.Max := FFrameCount;
  End;
  UpdatePreview;
End;

Procedure TForm3.SheetColumnsChange(Sender: TObject);
Begin
  SheetPreview.Invalidate;
End;

Procedure TForm3.FrameSliderChange(Sender: TObject);
Begin
  FreeAndNil(FFrameBitmap);
  FreeAndNil(FScaledFrame);
  UpdatePreview;
End;

Procedure TForm3.PreviewTabChange(Sender: TObject);
Begin
  UpdatePreview;
End;

Procedure TForm3.UpdatePreview;
Var
  I: Integer;
Begin
  If (FDocument = Nil) Or (FFrameCount = 0) Then Exit;
  FrameLabel.Caption := Format('Frame %d / %d', [FrameSlider.Position, FFrameCount]);
  FrameSlider.Enabled := FFrameCount > 1;
  If PreviewTabs.ActivePage = SheetTab Then Begin
    If Length(FSheetFrames) = 0 Then SetLength(FSheetFrames, FFrameCount);
    For I := 0 To High(FSheetFrames) Do
      If FSheetFrames[I].Bitmap = Nil Then
        FSheetFrames[I].Bitmap := RenderFrame(I + 1, Min(64, FDocument.ImageSize));
    SheetPreview.Invalidate;
  End
  Else Begin
    If FFrameBitmap = Nil Then
      FFrameBitmap := RenderFrame(FrameSlider.Position, FDocument.ImageSize);
    FramePreview.Invalidate;
  End;
End;

Procedure TForm3.FramePreviewPaint(Sender: TObject);
Var
  Size, X, Y: Integer;
Begin
  FramePreview.Canvas.Brush.Color := clBtnFace;
  FramePreview.Canvas.FillRect(FramePreview.ClientRect);
  If FFrameBitmap = Nil Then Exit;
  Size := Min(FramePreview.Width, FramePreview.Height) - 24;
  If Size <= 0 Then Exit;
  X := (FramePreview.Width - Size) Div 2;
  Y := (FramePreview.Height - Size) Div 2;
  DrawGfxPreviewBitmap(FramePreview.Canvas, Rect(X, Y, X + Size, Y + Size),
    FFrameBitmap, FScaledFrame);
End;

Function TForm3.RequestedSheetColumns: Integer;
Begin
  Result := EnsureRange(SheetColumnsEdit.Value, 0, GfxMaxAnimationFrames);
End;

Function TForm3.SheetBounds(Out AColumns, ARows, ATileSize: Integer): TRect;
Var
  X, Y: Integer;
Begin
  GfxSheetLayout(FFrameCount, RequestedSheetColumns, AColumns, ARows);
  ATileSize := Max(0, Min((SheetPreview.Width - 24) Div AColumns,
    (SheetPreview.Height - 24) Div ARows));
  X := (SheetPreview.Width - AColumns * ATileSize) Div 2;
  Y := (SheetPreview.Height - ARows * ATileSize) Div 2;
  Result := Rect(X, Y, X + AColumns * ATileSize, Y + ARows * ATileSize);
End;

Procedure TForm3.SheetPreviewPaint(Sender: TObject);
Var
  Bounds, TileRect, SelectedTile: TRect;
  Columns, Rows, Size, I, X, Y: Integer;
Begin
  SheetPreview.Canvas.Brush.Color := clBtnFace;
  SheetPreview.Canvas.FillRect(SheetPreview.ClientRect);
  If Length(FSheetFrames) = 0 Then Exit;
  Bounds := SheetBounds(Columns, Rows, Size);
  If Size = 0 Then Exit;
  SelectedTile := Rect(0, 0, 0, 0);
  For I := 0 To High(FSheetFrames) Do Begin
    X := Bounds.Left + (I Mod Columns) * Size;
    Y := Bounds.Top + (I Div Columns) * Size;
    TileRect := Rect(X, Y, X + Size, Y + Size);
    If FSheetFrames[I].Bitmap <> Nil Then
      DrawGfxPreviewBitmap(SheetPreview.Canvas, TileRect, FSheetFrames[I].Bitmap,
        FSheetFrames[I].Scaled);
    If I + 1 = FrameSlider.Position Then SelectedTile := TileRect;
  End;
  SheetPreview.Canvas.Brush.Color := clHighlight;
  SheetPreview.Canvas.FrameRect(SelectedTile);
End;

Procedure TForm3.SheetPreviewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  Bounds: TRect;
  Columns, Rows, Size, Index: Integer;
Begin
  If (Button <> mbLeft) Or (FFrameCount = 0) Then Exit;
  Bounds := SheetBounds(Columns, Rows, Size);
  If (Size = 0) Or Not Bounds.Contains(Point(X, Y)) Then Exit;
  Index := 1 + (Y - Bounds.Top) Div Size * Columns + (X - Bounds.Left) Div Size;
  If Index <= FFrameCount Then FrameSlider.Position := Index;
End;

End.

