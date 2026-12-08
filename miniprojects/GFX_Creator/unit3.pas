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
  Grids, Spin, StdCtrls, ugfxmodel, ugfxraster, ugfxanimation;

Type
  TApplyAnimationDraft = Procedure(Const ADraft: TGfxAnimationDraft; ASaveAs: Boolean) Of Object;

  { TForm3 }

  TForm3 = Class(TForm)
    AddKeyframeButton: TButton;
    AutoscrollButton: TButton;
    AutoscrollDelayEdit: TEdit;
    AutoscrollDelayLabel: TLabel;
    AutoscrollLoopCheckBox: TCheckBox;
    RemoveKeyframeButton: TButton;
    ClearKeyframesButton: TButton;
    MoveKeyframeUpButton: TButton;
    MoveKeyframeDownButton: TButton;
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
    AnimationStatus: TLabel;
    PreviewTimer: TTimer;
    PreviewTabs: TPageControl;
    FrameTab: TTabSheet;
    SheetTab: TTabSheet;
    FramePreview: TPaintBox;
    SheetPreview: TPaintBox;
    TimelinePanel: TPanel;
    FrameLabel: TLabel;
    FrameSlider: TTrackBar;
    Autoscroll_timer: TTimer;
    Procedure AddKeyframeClick(Sender: TObject);
    Procedure Button1Click(Sender: TObject);
    Procedure AutoscrollTick(Sender: TObject);
    Procedure RemoveKeyframeClick(Sender: TObject);
    Procedure ClearKeyframesClick(Sender: TObject);
    Procedure MoveKeyframeUpClick(Sender: TObject);
    Procedure MoveKeyframeDownClick(Sender: TObject);
    Procedure KeyframeSelection(Sender: TObject; ACol, ARow: Integer);
    Procedure KeyframeSelectEditor(Sender: TObject; ACol, ARow: Integer;
      Var Editor: TWinControl);
    Procedure KeyframeHeaderClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
    Procedure TargetCellButtonClick(Sender: TObject; ACol, ARow: Integer);
    Procedure KeyframeEdit(Sender: TObject; ACol, ARow: Integer; Const AValue: String);
    Procedure PreviewTimerTick(Sender: TObject);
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
    FDocument: TGfxDocument;
    FAnimation: TGfxAnimation;
    FLoadingGrid: Boolean;
    FBackground: Integer;
    FFrameCount: Integer;
    FAppliedDraft: TGfxAnimationDraft;
    FGridTargets: Array Of TGfxKeyframeDraft;
    FApplyDraft: TApplyAnimationDraft;
    FTargetColumn, FIndexColumn, FValueColumn: TGridColumn;
    FFrameBitmap, FScaledFrame: TBitmap;
    FSheetFrames: Array Of Record
      Bitmap, Scaled: TBitmap;
    End;
    Procedure LoadDraft(Const ADraft: TGfxAnimationDraft; AFrame: Integer);
    Procedure LoadGrid(Const ADraft: TGfxAnimationDraft);
    Procedure MoveKeyframe(ADelta: Integer);
    Procedure MoveKeyframeRow(AFrom, ATo: Integer);
    Procedure UpdateKeyframeMoveButtons;
    Function GridDraft(AKeepBlankRows: Boolean): TGfxAnimationDraft;
    Procedure ApplyDraft(ASaveAs: Boolean);
    Procedure PublishDraft(ASaveAs: Boolean);
    Function RenderFrame(AIndex, ASize: Integer): TBitmap;
    Procedure ClearPreviews;
    Procedure StopAutoscroll;
    Procedure SchedulePreview;
    Procedure RefreshAnimation;
    Procedure ShowAnimationStatus(Const AError: String);
    Procedure UpdatePreview;
    Function SheetBounds(Out AColumns, ARows, ATileSize: Integer): TRect;
    Function RequestedSheetColumns: Integer;
  public
    Procedure ShowPrototype(ADocument: TGfxDocument; ABackground: Integer;
      AApplyDraft: TApplyAnimationDraft);
    Function HasPendingDraft: Boolean;
    Procedure ShowExternalDraft(Const ADraft: TGfxAnimationDraft);
  End;

Var
  Form3: TForm3;

Implementation

Uses
  Math, FPImage, ugfxtypes, ugfxexport, ugfxtransformdialog, ugfxtargetdialog;

{$R *.lfm}

Const
  DemoTarget = 'Rotation';
  AnimationHelp = 'X/Y: -0.5 to 0.5; widths and amplitudes: pixels; angles: degrees. ' +
    'Colors: #RRGGBBAA. Frame N+1 is an end key only.';

Procedure TForm3.ShowPrototype(ADocument: TGfxDocument; ABackground: Integer;
  AApplyDraft: TApplyAnimationDraft);
Var
  Draft: TGfxAnimationDraft;
Begin
  FDocument := ADocument.Clone;
  Try
    FApplyDraft := AApplyDraft;
    FBackground := ABackground;
    If FTargetColumn = Nil Then Begin
      KeyframeGrid.EditorByStyle(cbsAuto).AutoSize := False;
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
    PreviewTabs.ActivePage := FrameTab;
    LoadDraft(Draft, 1);
    Try
      ShowModal;
    Finally
      StopAutoscroll;
    End;
    ApplyDraft(False);
  Finally
    PreviewTimer.Enabled := False;
    FreeAndNil(FAnimation);
    FApplyDraft := Nil;
    FAppliedDraft := Default(TGfxAnimationDraft);
    FGridTargets := Nil;
    ClearPreviews;
    FreeAndNil(FDocument);
    FFrameCount := 0;
  End;
End;

Procedure TForm3.LoadDraft(Const ADraft: TGfxAnimationDraft; AFrame: Integer);
Begin
  FLoadingGrid := True;
  Try
    PreviewTimer.Enabled := False;
    KeyframeGrid.EditorMode := False;
    FreeAndNil(FAnimation);
    FAppliedDraft := ADraft;
    LoadGrid(ADraft);
    SheetColumnsEdit.Value := ADraft.SheetColumns;
    FrameCountEdit.Value := ADraft.FrameCount;
    FFrameCount := ADraft.FrameCount;
    If FFrameCount = 1 Then StopAutoscroll;
    AutoscrollButton.Enabled := FFrameCount > 1;
    FrameSlider.Max := FFrameCount;
    FrameSlider.Position := Min(AFrame, FFrameCount);
  Finally
    FLoadingGrid := False;
  End;
  RefreshAnimation;
End;

Function TForm3.HasPendingDraft: Boolean;
Begin
  Result := Not SameAnimationDraft(GridDraft(False), FAppliedDraft);
End;

Procedure TForm3.ShowExternalDraft(Const ADraft: TGfxAnimationDraft);
Begin
  LoadDraft(ADraft, FrameSlider.Position);
End;

Procedure TForm3.LoadGrid(Const ADraft: TGfxAnimationDraft);
Var
  I: Integer;
Begin
  KeyframeGrid.RowCount := 2;
  KeyframeGrid.Rows[1].Clear;
  KeyframeGrid.RowCount := Max(2, Length(ADraft.Keyframes) + 1);
  FGridTargets := Copy(ADraft.Keyframes);
  SetLength(FGridTargets, KeyframeGrid.RowCount - KeyframeGrid.FixedRows);
  For I := 0 To High(ADraft.Keyframes) Do Begin
    KeyframeGrid.Cells[FTargetColumn.Index, I + 1] := ADraft.Keyframes[I].Target;
    KeyframeGrid.Cells[FIndexColumn.Index, I + 1] := ADraft.Keyframes[I].Frame;
    KeyframeGrid.Cells[FValueColumn.Index, I + 1] := ADraft.Keyframes[I].Value;
  End;
  UpdateKeyframeMoveButtons;
End;

Function TForm3.GridDraft(AKeepBlankRows: Boolean): TGfxAnimationDraft;
Var
  Keyframe: TGfxKeyframeDraft;
  I, Count: Integer;
Begin
  Result := Default(TGfxAnimationDraft);
  Result.FrameCount := FFrameCount;
  Result.SheetColumns := RequestedSheetColumns;
  SetLength(Result.Keyframes, KeyframeGrid.RowCount - KeyframeGrid.FixedRows);
  Count := 0;
  For I := KeyframeGrid.FixedRows To KeyframeGrid.RowCount - 1 Do Begin
    Keyframe := FGridTargets[I - KeyframeGrid.FixedRows];
    If Trim(Keyframe.Target) <> Trim(KeyframeGrid.Cells[FTargetColumn.Index, I]) Then
      Keyframe.HasTargetReference := False;
    Keyframe.Target := KeyframeGrid.Cells[FTargetColumn.Index, I];
    Keyframe.Frame := KeyframeGrid.Cells[FIndexColumn.Index, I];
    Keyframe.Value := KeyframeGrid.Cells[FValueColumn.Index, I];
    If Not AKeepBlankRows And (Trim(Keyframe.Target) = '') And
      (Trim(Keyframe.Frame) = '') And (Trim(Keyframe.Value) = '') Then Continue;
    FDocument.BindAnimationTarget(Keyframe);
    Result.Keyframes[Count] := Keyframe;
    Inc(Count);
  End;
  SetLength(Result.Keyframes, Count);
End;

Procedure TForm3.ApplyDraft(ASaveAs: Boolean);
Begin
  KeyframeGrid.EditorMode := False;
  PublishDraft(ASaveAs);
End;

Procedure TForm3.PublishDraft(ASaveAs: Boolean);
Var
  Draft: TGfxAnimationDraft;
Begin
  Draft := GridDraft(False);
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
Var
  NewRow, I, TargetIndex: Integer;
Begin
  KeyframeGrid.EditorMode := False;
  NewRow := Max(KeyframeGrid.FixedRows, KeyframeGrid.Row + 1);
  KeyframeGrid.InsertColRow(False, NewRow);
  TargetIndex := NewRow - KeyframeGrid.FixedRows;
  SetLength(FGridTargets, Length(FGridTargets) + 1);
  For I := High(FGridTargets) Downto TargetIndex + 1 Do
    FGridTargets[I] := FGridTargets[I - 1];
  FGridTargets[TargetIndex] := Default(TGfxKeyframeDraft);
  KeyframeGrid.Cells[FIndexColumn.Index, NewRow] := IntToStr(FrameSlider.Position);
  KeyframeGrid.Row := NewRow;
  KeyframeGrid.Col := FTargetColumn.Index;
  KeyframeGrid.SetFocus;
  UpdateKeyframeMoveButtons;
  SchedulePreview;
End;

Procedure TForm3.Button1Click(Sender: TObject);
Var
  Delay: Integer;
Begin
  If Autoscroll_timer.Enabled Then Begin
    StopAutoscroll;
    Exit;
  End;
  If Not TryStrToInt(Trim(AutoscrollDelayEdit.Text), Delay) Or (Delay <= 0) Then Begin
    MessageDlg('Invalid delay', 'Enter a positive whole number of milliseconds.',
      mtError, [mbOK], 0);
    AutoscrollDelayEdit.SetFocus;
    AutoscrollDelayEdit.SelectAll;
    Exit;
  End;
  FrameSlider.Position := FrameSlider.Min;
  AutoscrollDelayEdit.Enabled := False;
  AutoscrollButton.Caption := 'Stop';
  Autoscroll_timer.Interval := Delay;
  Autoscroll_timer.Enabled := True;
End;

Procedure TForm3.AutoscrollTick(Sender: TObject);
Begin
  If Not Autoscroll_timer.Enabled Then Exit;
  If FrameSlider.Position < FrameSlider.Max Then
    FrameSlider.Position := FrameSlider.Position + 1
  Else If AutoscrollLoopCheckBox.Checked Then
    FrameSlider.Position := FrameSlider.Min;
  If Not AutoscrollLoopCheckBox.Checked And (FrameSlider.Position = FrameSlider.Max) Then
    StopAutoscroll;
End;

Procedure TForm3.StopAutoscroll;
Begin
  Autoscroll_timer.Enabled := False;
  AutoscrollButton.Caption := 'Autoscroll';
  AutoscrollDelayEdit.Enabled := True;
End;

Procedure TForm3.RemoveKeyframeClick(Sender: TObject);
Var
  I, TargetIndex: Integer;
Begin
  If KeyframeGrid.Row < KeyframeGrid.FixedRows Then Exit;
  KeyframeGrid.EditorMode := False;
  TargetIndex := KeyframeGrid.Row - KeyframeGrid.FixedRows;
  If KeyframeGrid.RowCount > KeyframeGrid.FixedRows + 1 Then Begin
    KeyframeGrid.DeleteRow(KeyframeGrid.Row);
    For I := TargetIndex To High(FGridTargets) - 1 Do
      FGridTargets[I] := FGridTargets[I + 1];
    SetLength(FGridTargets, Length(FGridTargets) - 1);
  End
  Else Begin
    KeyframeGrid.Rows[KeyframeGrid.Row].Clear;
    FGridTargets[TargetIndex] := Default(TGfxKeyframeDraft);
  End;
  UpdateKeyframeMoveButtons;
  SchedulePreview;
End;

Procedure TForm3.ClearKeyframesClick(Sender: TObject);
Begin
  KeyframeGrid.EditorMode := False;
  KeyframeGrid.RowCount := KeyframeGrid.FixedRows + 1;
  KeyframeGrid.Rows[KeyframeGrid.FixedRows].Clear;
  SetLength(FGridTargets, 1);
  FGridTargets[0] := Default(TGfxKeyframeDraft);
  UpdateKeyframeMoveButtons;
  SchedulePreview;
End;

Procedure TForm3.MoveKeyframeUpClick(Sender: TObject);
Begin
  MoveKeyframe(-1);
End;

Procedure TForm3.MoveKeyframeDownClick(Sender: TObject);
Begin
  MoveKeyframe(1);
End;

Procedure TForm3.MoveKeyframe(ADelta: Integer);
Var
  Row, NewRow: Integer;
Begin
  Row := KeyframeGrid.Row;
  NewRow := Row + ADelta;
  If (Row < KeyframeGrid.FixedRows) Or (NewRow < KeyframeGrid.FixedRows) Or
    (NewRow >= KeyframeGrid.RowCount) Then Exit;
  KeyframeGrid.EditorMode := False;
  MoveKeyframeRow(Row, NewRow);
  KeyframeGrid.Row := NewRow;
  KeyframeGrid.SetFocus;
  UpdateKeyframeMoveButtons;
  SchedulePreview;
End;

Procedure TForm3.MoveKeyframeRow(AFrom, ATo: Integer);
Var
  FromIndex, ToIndex, I: Integer;
  Target: TGfxKeyframeDraft;
Begin
  KeyframeGrid.MoveColRow(False, AFrom, ATo);
  FromIndex := AFrom - KeyframeGrid.FixedRows;
  ToIndex := ATo - KeyframeGrid.FixedRows;
  Target := FGridTargets[FromIndex];
  If FromIndex < ToIndex Then
    For I := FromIndex To ToIndex - 1 Do FGridTargets[I] := FGridTargets[I + 1]
  Else
    For I := FromIndex Downto ToIndex + 1 Do FGridTargets[I] := FGridTargets[I - 1];
  FGridTargets[ToIndex] := Target;
End;

Procedure TForm3.KeyframeSelection(Sender: TObject; ACol, ARow: Integer);
Begin
  UpdateKeyframeMoveButtons;
End;

Procedure TForm3.KeyframeSelectEditor(Sender: TObject; ACol, ARow: Integer;
  Var Editor: TWinControl);
Begin
  KeyframeGrid.EditorByStyle(cbsAuto).Constraints.MaxHeight := KeyframeGrid.RowHeights[ARow] - 1;
End;

Procedure TForm3.KeyframeHeaderClick(Sender: TObject; IsColumn: Boolean; Index: Integer);
Var
  I, Destination, SelectedRow: Integer;
  NumberFormat: TFormatSettings;

  Function FrameSortKey(ARow: Integer): Integer;
  Begin
    If Not TryStrToInt(Trim(KeyframeGrid.Cells[Index, ARow]), Result) Or
      (Result < 1) Or (Result > FFrameCount + 1) Then Result := MaxInt;
  End;

  Function TrySortNumber(Const AText: String; Out AValue: Double): Boolean;
  Begin
    Result := TryStrToFloat(StringReplace(AText, ',', '.', [rfReplaceAll]), AValue, NumberFormat)
      And Not IsNan(AValue) And Not IsInfinite(AValue);
  End;

  Function ComesBefore(ARow, AOtherRow: Integer): Boolean;
  Var
    Text, Other: String;
    Value, OtherValue: Double;
    Numeric, OtherNumeric: Boolean;
  Begin
    If Index = FIndexColumn.Index Then Exit(FrameSortKey(ARow) < FrameSortKey(AOtherRow));
    Text := Trim(KeyframeGrid.Cells[Index, ARow]);
    Other := Trim(KeyframeGrid.Cells[Index, AOtherRow]);
    If (Text = '') Or (Other = '') Then Exit((Text <> '') And (Other = ''));
    If Index = FValueColumn.Index Then Begin
      Numeric := TrySortNumber(Text, Value);
      OtherNumeric := TrySortNumber(Other, OtherValue);
      If Numeric <> OtherNumeric Then Exit(Numeric);
      If Numeric Then Exit(Value < OtherValue);
    End;
    Result := CompareText(Text, Other) < 0;
  End;

Begin
  If Not IsColumn Or ((Index <> FTargetColumn.Index) And (Index <> FIndexColumn.Index) And
    (Index <> FValueColumn.Index)) Then Exit;
  NumberFormat := DefaultFormatSettings;
  NumberFormat.DecimalSeparator := '.';
  NumberFormat.ThousandSeparator := #0;
  KeyframeGrid.EditorMode := False;
  SelectedRow := KeyframeGrid.Row;
  KeyframeGrid.BeginUpdate;
  Try
    For I := KeyframeGrid.FixedRows + 1 To KeyframeGrid.RowCount - 1 Do Begin
      Destination := I;
      While (Destination > KeyframeGrid.FixedRows) And ComesBefore(I, Destination - 1) Do
        Dec(Destination);
      If Destination = I Then Continue;
      MoveKeyframeRow(I, Destination);
      If SelectedRow = I Then SelectedRow := Destination
      Else If (SelectedRow >= Destination) And (SelectedRow < I) Then Inc(SelectedRow);
    End;
  Finally
    KeyframeGrid.EndUpdate;
  End;
  KeyframeGrid.Row := SelectedRow;
  UpdateKeyframeMoveButtons;
  SchedulePreview;
End;

Procedure TForm3.UpdateKeyframeMoveButtons;
Begin
  MoveKeyframeUpButton.Enabled := KeyframeGrid.Row > KeyframeGrid.FixedRows;
  MoveKeyframeDownButton.Enabled := (KeyframeGrid.Row >= KeyframeGrid.FixedRows) And
    (KeyframeGrid.Row < KeyframeGrid.RowCount - 1);
End;

Procedure TForm3.TargetCellButtonClick(Sender: TObject; ACol, ARow: Integer);
Var
  Path: String;
  Field: TGfxAnimationProperty;
Begin
  If (ACol <> FTargetColumn.Index) Or (ARow < KeyframeGrid.FixedRows) Then Exit;
  KeyframeGrid.EditorMode := False;
  If TGfxTargetDialog.Choose(Self, FDocument, Path, Field) Then Begin
    If (Field In [apX, apY]) And
      (Not SameText(Trim(KeyframeGrid.Cells[ACol, ARow]), Path) Or
       (Trim(KeyframeGrid.Cells[FValueColumn.Index, ARow]) = '')) Then
      KeyframeGrid.Cells[FValueColumn.Index, ARow] := GfxAnimationModelValue;
    FGridTargets[ARow - KeyframeGrid.FixedRows] := Default(TGfxKeyframeDraft);
    KeyframeGrid.Cells[ACol, ARow] := Path;
    SchedulePreview;
  End;
End;

Procedure TForm3.KeyframeEdit(Sender: TObject; ACol, ARow: Integer; Const AValue: String);
Begin
  SchedulePreview;
End;

Procedure TForm3.SchedulePreview;
Begin
  If FLoadingGrid Or (FFrameCount = 0) Then Exit;
  PreviewTimer.Enabled := False;
  PreviewTimer.Enabled := True;
  ExportButton.Enabled := False;
End;

Procedure TForm3.PreviewTimerTick(Sender: TObject);
Begin
  RefreshAnimation;
  PublishDraft(False);
End;

Procedure TForm3.ShowAnimationStatus(Const AError: String);
Begin
  If AError = '' Then Begin
    AnimationStatus.ParentFont := True;
    AnimationStatus.Caption := AnimationHelp;
  End
  Else Begin
    AnimationStatus.Font.Color := clRed;
    AnimationStatus.Caption := AError;
  End;
  AnimationStatus.Hint := AnimationStatus.Caption;
  ExportButton.Enabled := AError = '';
End;

Procedure TForm3.RefreshAnimation;
Begin
  PreviewTimer.Enabled := False;
  FreeAndNil(FAnimation);
  ClearPreviews;
  FramePreview.Invalidate;
  SheetPreview.Invalidate;
  Try
    FAnimation := TGfxAnimation.Create(FDocument, GridDraft(True));
  Except
    On E: EGfxModelError Do ShowAnimationStatus(E.Message);
  End;
  UpdatePreview;
End;

Procedure TForm3.ExportClick(Sender: TObject);
Var
  FileName: String;
  PreviousCursor: TCursor;
Begin
  KeyframeGrid.EditorMode := False;
  If PreviewTimer.Enabled Then PreviewTimerTick(Self);
  If Not ExportButton.Enabled Then Exit;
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
        RequestedSheetColumns, @FAnimation.RenderFramePixels);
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

Function TForm3.RenderFrame(AIndex, ASize: Integer): TBitmap;
Var
  Pixels: TGfxPixels;
Begin
  Pixels := FAnimation.RenderFramePixels(AIndex, ASize);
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
  Count, LastRow: Integer;

  Function IsDemoKey(ARow: Integer; Const AFrame, AValue: String): Boolean;
  Begin
    Result := (KeyframeGrid.Cells[FTargetColumn.Index, ARow] = DemoTarget) And
      (KeyframeGrid.Cells[FIndexColumn.Index, ARow] = AFrame) And
      (KeyframeGrid.Cells[FValueColumn.Index, ARow] = AValue);
  End;

Begin
  If (FDocument = Nil) Or FLoadingGrid Then Exit;
  Count := EnsureRange(FrameCountEdit.Value, FrameCountEdit.MinValue, FrameCountEdit.MaxValue);
  If FFrameCount <> Count Then Begin
    If (FFrameCount > 0) And (KeyframeGrid.RowCount = 3) Then Begin
      LastRow := 2;
      If IsDemoKey(2, '1', '0') Then LastRow := 1;
      If IsDemoKey(3 - LastRow, '1', '0') And
        IsDemoKey(LastRow, IntToStr(FFrameCount + 1), '360') Then
        KeyframeGrid.Cells[FIndexColumn.Index, LastRow] := IntToStr(Count + 1);
    End;
    FFrameCount := Count;
    If Count = 1 Then StopAutoscroll;
    AutoscrollButton.Enabled := Count > 1;
    FreeAndNil(FAnimation);
    FrameSlider.Max := FFrameCount;
  End;
  SchedulePreview;
End;

Procedure TForm3.SheetColumnsChange(Sender: TObject);
Begin
  SchedulePreview;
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
  Columns, Rows, I: Integer;
Begin
  If (FDocument = Nil) Or (FFrameCount = 0) Then Exit;
  GfxSheetLayout(FFrameCount, RequestedSheetColumns, Columns, Rows);
  FrameLabel.Caption := Format('Frame %d / %d (%d x %d px)',
    [FrameSlider.Position, FFrameCount, Columns * FDocument.ImageSize,
    Rows * FDocument.ImageSize]);
  FrameSlider.Enabled := FFrameCount > 1;
  If (FAnimation = Nil) Or PreviewTimer.Enabled Then Exit;
  Try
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
    ShowAnimationStatus('');
  Except
    On E: EGfxModelError Do Begin
      ClearPreviews;
      FramePreview.Invalidate;
      SheetPreview.Invalidate;
      ShowAnimationStatus(E.Message);
    End;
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

