(******************************************************************************)
(* GFX Creator                                                     21.11.2026 *)
(*                                                                            *)
(* Version     : 0.01                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Editor for layered vector graphics with raster export.       *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               go wrong, use at your own risk.                              *)
(*                                                                            *)
(* Known Issues: Work in progress.                                            *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*                                                                            *)
(******************************************************************************)

Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, Grids, ExtCtrls,
  StdCtrls, PairSplitter, LMessages, lNetComponents, ugfxtypes, ugfxmodel,
  ugfxraster, uradialtreemenu, umcp_server;

Type

  TInspectorProperty = (ipReadOnly, ipImageSize, ipAntialiasing, ipSegmentKind,
    ipSegmentStroke, ipSegmentWidth, ipSegmentPointA, ipSegmentPointB, ipSegmentControlPoint,
    ipSegmentControlPoint2, ipAreaPoint, ipAreaCutouts, ipFill, ipFillStart, ipFillEnd,
    ipGradientOffset, ipStrokeGradientOffset, ipEdgeWidth,
    ipPointX, ipPointY, ipWaveAmplitude,
    ipWaveCycles, ipWavePhase, ipWaveStart, ipWaveEnd, ipScaleGeometry, ipRotateGeometry,
    ipStartCap, ipEndCap, ipName);
  TDocumentSnapshots = Array Of TGfxDocument;
  TPointCopyMode = (pcmNone, pcmMirrorAxis, pcmPointReflection);
  TDraggedPoint = Record
    Point: TGfxPoint;
    Origin: TGfxPosition;
  End;

  { TForm1 }

  TForm1 = Class(TForm, IGfxMcpHost)
    AddLayerButton: TButton;
    LTCPComponent1: TLTCPComponent;
    RenameLayerButton: TButton;
    MoveLayerUpButton: TButton;
    MoveLayerDownButton: TButton;
    DeleteLayerButton: TButton;
    BackGround_ComboBox: TComboBox;
    AntialiasingMenu: TPopupMenu;
    AntialiasingOff: TMenuItem;
    Antialiasing2x2: TMenuItem;
    Antialiasing4x4: TMenuItem;
    Antialiasing8x8: TMenuItem;
    Hint_Memo1: TMemo;
    Objektinspektor_Stringgrid: TStringGrid;
    PairSplitter1: TPairSplitter;
    PairSplitter2: TPairSplitter;
    PairSplitterSide1: TPairSplitterSide;
    PairSplitterSide2: TPairSplitterSide;
    PairSplitterSide3: TPairSplitterSide;
    PairSplitterSide4: TPairSplitterSide;
    Preview_PaintBox: TPaintBox;
    SegmentTypeMenu: TPopupMenu;
    SegmentTypeLine: TMenuItem;
    SegmentTypeArc: TMenuItem;
    SegmentTypeCircle: TMenuItem;
    SegmentTypeBezier: TMenuItem;
    SegmentCapMenu: TPopupMenu;
    SegmentCapRound: TMenuItem;
    SegmentCapFlat: TMenuItem;
    SegmentCapTriangle: TMenuItem;
    AreaPointMenu: TPopupMenu;
    AreaPointReplace: TMenuItem;
    AreaPointInsert: TMenuItem;
    AreaPointRemove: TMenuItem;
    ShowPoints_CheckBox: TCheckBox;
    DocumentOpenDialog: TOpenDialog;
    DocumentSaveDialog: TSaveDialog;
    Export_SaveDialog: TSaveDialog;
    MainMenu1: TMainMenu;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    CopySelectionMenuItem: TMenuItem;
    MirrorPointsMenuItem: TMenuItem;
    ReflectPointsMenuItem: TMenuItem;
    PasteSelectionMenuItem: TMenuItem;
    InspectorColorMenu: TPopupMenu;
    CopyColorMenuItem: TMenuItem;
    PasteColorMenuItem: TMenuItem;
    DeleteSelectionMenuItem: TMenuItem;
    FormulaPointsMenuItem: TMenuItem;
    EditSelectionSeparator: TMenuItem;
    PointPick_Timer: TTimer;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Layer_StringGrid: TStringGrid;
    Procedure AddLayerClick(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure RenameLayerClick(Sender: TObject);
    Procedure MoveLayerClick(Sender: TObject);
    Procedure DeleteLayerClick(Sender: TObject);
    Procedure LayerGridDrawCell(Sender: TObject; ACol, ARow: Integer;
      ARect: TRect; AState: TGridDrawState);
    Procedure LayerGridMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure LayerGridSelection(Sender: TObject; ACol, ARow: Integer);
    Procedure FormCreate(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormDestroy(Sender: TObject);
    Procedure CopySelectionClick(Sender: TObject);
    Procedure ReflectPointsClick(Sender: TObject);
    Procedure PasteSelectionClick(Sender: TObject);
    Procedure DeleteSelectionClick(Sender: TObject);
    Procedure FormulaPointsClick(Sender: TObject);
    Procedure FormDeactivate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure BackgroundChange(Sender: TObject);
    Procedure AntialiasingClick(Sender: TObject);
    Procedure SegmentTypeClick(Sender: TObject);
    Procedure SegmentCapClick(Sender: TObject);
    Procedure AreaPointClick(Sender: TObject);
    Procedure InspectorSelectEditor(Sender: TObject; ACol, ARow: Integer;
      Var Editor: TWinControl);
    Procedure InspectorSelection(Sender: TObject; ACol, ARow: Integer);
    Procedure InspectorContextPopup(Sender: TObject; MousePos: TPoint; Var Handled: Boolean);
    Procedure InspectorColorClick(Sender: TObject);
    Procedure InspectorValidateEntry(Sender: TObject; ACol, ARow: Integer;
      Const OldValue: String; Var NewValue: String);
    Procedure InspectorButtonClick(Sender: TObject; ACol, ARow: Integer);
    Procedure InspectorDrawCell(Sender: TObject; ACol, ARow: Integer;
      ARect: TRect; AState: TGridDrawState);
    Procedure InspectorMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    Procedure InspectorMouseLeave(Sender: TObject);
    Procedure PointPickTimer(Sender: TObject);
    Procedure ShowPointsChange(Sender: TObject);
    Procedure PreviewPaint(Sender: TObject);
    Procedure PreviewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure PreviewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    Procedure PreviewMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
  private
    Defcaption: String;
    FDocument: TGfxDocument;
    FDocumentFileName, FSavedDocumentJSON: String;
    FDocumentPixels: TGfxPixels;
    FPreview, FScaledPreview: TBitmap;
    FInspectorProperties: Array Of TInspectorProperty;
    FInspectorHints: Array Of String;
    FInspectorEntryError: String;
    FInspectorPoints, FColoredPoints: Array Of TGfxPoint;
    FInspectorHover, FPickHover: TGfxPoint;
    FAssignRow: Integer;
    FInsertingAreaPoint: Boolean;
    FAssignSegmentKind: TGfxSegmentKind;
    FHasPendingControl: Boolean;
    FPendingControlId: TGfxId;
    FPendingControlPosition: TGfxPosition;
    FPointCopyMode: TPointCopyMode;
    FPointCopyError: String;
    FUndo, FRedo: TDocumentSnapshots;
    FSelectionMenu: TRadialTreeMenu;
    FMenuTargets: Array Of TGfxObject;
    FMenuCreationPoints: TGfxIdArray;
    FHoveringCreation, FHoveringAllPoints: Boolean;
    FSelectedObject, FHoveredObject: TGfxObject;
    FPickedPoint: TGfxPoint;
    FDragPoint: TGfxPoint;
    FDragObject: TGfxObject;
    FDragMouse: TPoint;
    FDraggedPoints: Array Of TDraggedPoint;
    FDragSnapshot: TGfxDocument;
    FSelectingRect, FSelectionRectVisible, FAddingRect: Boolean;
    FSelectionRect: TRect;
    FRectanglePointIds, FSelectedPointIds: TGfxIdArray;
    FSelectionClipboard: TGfxDocument;
    FHasCopiedColor: Boolean;
    FCopiedColor: TGfxColor;
    Function FocusedPaintProperty: TInspectorProperty;
    Function ReadSolidColor(AProperty: TInspectorProperty; Out AColor: TGfxColor): Boolean;
    Procedure CopyInspectorColor(AProperty: TInspectorProperty);
    Procedure PasteInspectorColor(AProperty: TInspectorProperty);
    Function SelectedPoints: TGfxIdArray;
    Procedure SetPointSelection(Const APoints: TGfxIdArray);
    Function ConfirmPartialSelection(ALayer: TGfxLayer; Const APoints: TGfxIdArray;
      ADeleting: Boolean): Boolean;
    Procedure CreateDemo;
    Procedure MarkDocumentSaved(Const AFileName: String);
    Procedure UpdateCaption(AChanged: Boolean);
    Function ConfirmDiscardChanges: Boolean;
    Procedure ReplaceDocument(Var ADocument: TGfxDocument; Const AFileName: String);
    Procedure LoadProject(Const AFileName: String);
    Procedure SaveDocument(Const AFileName: String);
    Procedure ApplyAnimationDraft(Const ADraft: TGfxAnimationDraft; ASaveAs: Boolean);
    Function LayerIndexAtRow(ARow: Integer): Integer;
    Procedure UpdateLayerGrid(ASelectedIndex: Integer);
    Procedure UpdateObjectInspector;
    Procedure UpdateInspectorHint(ARow: Integer);
    Procedure ShowInspectorEntryError(Data: PtrInt);
    Procedure UpdatePreviewBitmap;
    Procedure LoadDocumentPreview(Const APixels: TGfxPixels);
    Procedure RefreshDocumentPreview;
    Function InspectorProperty(ACol, ARow: Integer): TInspectorProperty;
    Function InspectorPoint(ARow: Integer): TGfxPoint;
    Function PointColorIndex(APoint: TGfxPoint): Integer;
    Procedure StartPointAssignment(ARow: Integer; AInsertAreaPoint: Boolean = False);
    Function PickingPoint: Boolean;
    Procedure BeginPointPicking;
    Procedure CancelPointAssignment;
    Procedure ApplyPointClick(X, Y: Integer);
    Procedure ApplyPointCopy(ALayer: TGfxLayer; Const APosition: TGfxPosition);
    Procedure EditImageSize;
    Procedure EditGlobalGeometry(AProperty: TInspectorProperty);
    Procedure EditAreaCutouts(Area: TGfxArea);
    Procedure ShowInspectorMenu(AMenu: TPopupMenu; ACol, ARow, AChecked: Integer);
    Procedure EditSegmentStroke;
    Procedure EditShapeFill;
    Procedure PositionPaintEditor;
    Procedure PreviewPaintEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
      AKind: TGfxFillKind; AStroke: Boolean);
    Procedure PreviewStrokeEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
      AKind: TGfxFillKind);
    Procedure PreviewFillEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
      AKind: TGfxFillKind);
    Procedure RememberDocument;
    Procedure PushUndoSnapshot(Var Snapshot: TGfxDocument);
    Procedure MoveDragPoint(X, Y: Integer);
    Procedure FinishPointDrag(Commit: Boolean);
    Procedure MoveSelectionRect(X, Y: Integer);
    Procedure FinishRectangleSelection(Commit: Boolean);
    Procedure CancelPreviewGesture;
    Function SelectionRectContains(Const P: TPoint): Boolean;
    Function RestoreSnapshot(Var Source, Dest: TDocumentSnapshots): Boolean;
    Procedure UpdateHistoryActions;
    Function ActiveLayer: TGfxLayer;
    Function PreviewBounds: TRect;
    Function PreviewPoint(Const Bounds: TRect; APoint: TGfxPoint): TPoint;
    Function PreviewPosition(Const Bounds: TRect; Const APosition: TGfxPosition): TPoint;
    Function PickPoint(X, Y: Integer; PreferSelected: Boolean = False): TGfxPoint;
    Procedure DrawPreviewBitmap(Const Bounds: TRect);
    Procedure DrawPointMarkers(Const Bounds: TRect);
    Procedure DrawBezierGuides(Const Bounds: TRect);
    Procedure ShowSelectionMenu(ALayer: TGfxLayer; Const TargetIds: TGfxIdArray;
      Const AtPoint: TPoint; AnchorPoint: TGfxPoint = Nil;
      Const CreationPoints: TGfxIdArray = Nil);
    Procedure SelectionHover(Sender: TObject; Item: TMenuItem);
    Procedure SelectionClick(Sender: TObject);
    Procedure SelectAllPointsClick(Sender: TObject);
    Procedure CreateGeometryClick(Sender: TObject);
    Procedure DeletePointClick(Sender: TObject);
    Procedure SelectObject(AObject: TGfxObject; KeepRectanglePoints: Boolean = False);
  private
    // IGfxMcpHost: access of the MCP tools to the document.
    Function CurrentDocument: TGfxDocument;
    Procedure CurrentSelection(Out ALayer: TGfxLayer; Out AShape: TGfxObject;
      Out APointIds: TGfxIdArray);
    Function HasUnsavedChanges: Boolean;
    Function BeginDocumentChange(Out ARefusal: String): Boolean;
    Function BeginAnimationChange(Out ARefusal: String): Boolean;
    Procedure ApplyAnimationEdit(Const ADraft: TGfxAnimationDraft);
    Procedure ApplyDocumentEdit(Var ADocument: TGfxDocument);
    Procedure SetActiveLayer(AIndex: Integer);
    Function RestoreDocumentHistory(ARedo: Boolean): Boolean;
    Procedure NewDocument;
    Procedure OpenDocument(Var ADocument: TGfxDocument);
  public
    Function IsShortcut(Var Message: TLMKey): Boolean; override;
  End;

Var
  Form1: TForm1;

Implementation

Uses
  Math, Types, FPImage, LCLType, ugraphics, ugfxexport, ugfxtransformdialog,
  ugfxareadialog, ugfxcutoutdialog, ugfxformuladialog, ugfxnames, unit2, unit3;

Const
  PointHitRadius = 7;
  PreviewDragThreshold = 4;
  PointCoordinateFormat = '0.####';
  WaveEndNames: Array[Boolean] Of String = ('Fade', 'Hard');
  CreationMenuTag = -1;
  TwoEdgeAreaMenuTag = -2;
  AllPointsMenuTag = -3;
  PointColors: Array[0..15] Of TColor = (
    $00E8A129, $0064CD44, $00C365E1, $006FD8E8,
    $00EB764E, $006B69F3, $00AECC28, $00D692BC,
    $0025A6EE, $009D59B0, $009A8D28, $00CAAA87,
    $0068A170, $00BA6E63, $007DA9C8, $00CB70A0);

{$R *.lfm}

  { TForm1 }

Procedure ClearSnapshots(Var Snapshots: TDocumentSnapshots);
Var
  I: Integer;
Begin
  For I := 0 To High(Snapshots) Do
    Snapshots[I].Free;
  Snapshots := Nil;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Begin
  // Close
  Close;
End;

Procedure TForm1.MenuItem10Click(Sender: TObject);
Begin
  RestoreDocumentHistory(False);
End;

Procedure TForm1.AddLayerClick(Sender: TObject);
Var
  Index: Integer;
Begin
  CancelPreviewGesture;
  Index := FDocument.LayerCount;
  RememberDocument;
  FDocument.InsertLayer(Index);
  FDocument.ActiveLayerIndex := Index;
  SelectObject(Nil);
  UpdateLayerGrid(Index);
  RefreshDocumentPreview;
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
Begin
  If Length(FileNames) <> 1 Then Begin
    MessageDlg('Load failed', 'Drop exactly one file to open a project.',
      mtError, [mbOK], 0);
    Exit;
  End;
  LoadProject(FileNames[0]);
End;

Procedure TForm1.RenameLayerClick(Sender: TObject);
Var
  Index: Integer;
  Layer: TGfxLayer;
  NewName: String;
  Snapshot: TGfxDocument;
Begin
  Index := LayerIndexAtRow(Layer_StringGrid.Row);
  If Index = GfxNoLayer Then Exit;
  CancelPreviewGesture;
  Layer := FDocument.Layers[Index];
  NewName := Layer.Name;
  If Not InputQuery('Rename Layer', 'Layer name:', NewName) Then Exit;

  Try
    NewName := NormalizeGfxName(NewName);
    If NewName = Layer.Name Then Exit;
    Snapshot := FDocument.Clone;
    Try
      Layer.Name := NewName;
      PushUndoSnapshot(Snapshot);
    Finally
      Snapshot.Free;
    End;
  Except
    On E: EGfxModelError Do Begin
      MessageDlg('Cannot rename layer', E.Message, mtError, [mbOK], 0);
      Exit;
    End;
  End;
  UpdateLayerGrid(Index);
End;

Procedure TForm1.MoveLayerClick(Sender: TObject);
Var
  Index, Target: Integer;
Begin
  Index := LayerIndexAtRow(Layer_StringGrid.Row);
  If Index = GfxNoLayer Then Exit;
  If Sender = MoveLayerUpButton Then
    Target := Index + 1
  Else
    Target := Index - 1;
  If (Target < 0) Or (Target >= FDocument.LayerCount) Then Exit;
  CancelPreviewGesture;
  RememberDocument;
  FDocument.MoveLayer(Index, Target);
  UpdateLayerGrid(Target);
  RefreshDocumentPreview;
End;

Procedure TForm1.DeleteLayerClick(Sender: TObject);
Var
  Index: Integer;
Begin
  Index := LayerIndexAtRow(Layer_StringGrid.Row);
  If (Index = GfxNoLayer) Or (FDocument.LayerCount = 1) Then Exit;
  CancelPreviewGesture;
  RememberDocument;
  If Index = FDocument.ActiveLayerIndex Then Begin
    FSelectedObject := Nil;
    FRectanglePointIds := Nil;
    FSelectedPointIds := Nil;
  End;
  FDocument.DeleteLayer(Index);
  UpdateLayerGrid(FDocument.ActiveLayerIndex);
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.LayerGridSelection(Sender: TObject; ACol, ARow: Integer);
Var
  Index: Integer;
Begin
  If FDocument = Nil Then Exit;
  Index := LayerIndexAtRow(ARow);
  RenameLayerButton.Enabled := Index <> GfxNoLayer;
  If Index = GfxNoLayer Then Begin
    MoveLayerUpButton.Enabled := False;
    MoveLayerDownButton.Enabled := False;
    DeleteLayerButton.Enabled := False;
    Exit;
  End;
  MoveLayerUpButton.Enabled := Index < FDocument.LayerCount - 1;
  MoveLayerDownButton.Enabled := Index > 0;
  DeleteLayerButton.Enabled := FDocument.LayerCount > 1;
End;

Procedure TForm1.LayerGridMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  Cell: TPoint;
  Index, PreviousActive: Integer;
  Layer: TGfxLayer;
Begin
  If Button <> mbLeft Then Exit;
  Cell := Layer_StringGrid.MouseToCell(Point(X, Y));
  Index := LayerIndexAtRow(Cell.Y);
  If (Cell.X < 0) Or (Index = GfxNoLayer) Then Exit;
  Layer := FDocument.Layers[Index];
  PreviousActive := FDocument.ActiveLayerIndex;
  If Cell.X = 1 Then Begin
    CancelPreviewGesture;
    RememberDocument;
    Layer.Visible := Not Layer.Visible;
    If PreviousActive <> FDocument.ActiveLayerIndex Then SelectObject(Nil);
    UpdateLayerGrid(Index);
    RefreshDocumentPreview;
  End
  Else If Layer.Visible And (Index <> PreviousActive) Then Begin
    CancelPreviewGesture;
    SetActiveLayer(Index);
  End;
End;

Procedure TForm1.LayerGridDrawCell(Sender: TObject; ACol, ARow: Integer;
  ARect: TRect; AState: TGridDrawState);
Var
  Index, X, Y: Integer;
Begin
  If ACol <> 1 Then Exit;
  Index := LayerIndexAtRow(ARow);
  If Index = GfxNoLayer Then Exit;
  X := (ARect.Left + ARect.Right) Div 2;
  Y := (ARect.Top + ARect.Bottom) Div 2;
  With Layer_StringGrid.Canvas Do Begin
    Pen.Color := Font.Color;
    Brush.Style := bsClear;
    Ellipse(X - 7, Y - 4, X + 8, Y + 5);
    Ellipse(X - 2, Y - 2, X + 3, Y + 3);
    If Not FDocument.Layers[Index].Visible Then Line(X - 8, Y + 5, X + 9, Y - 6);
    Brush.Style := bsSolid;
  End;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  I, DigitIndex, Port: Integer;
  StartMCP: Boolean;
  PortText, aVersion, MCPError: String;
Begin
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Objektinspektor_Stringgrid.EditorByStyle(cbsAuto).AutoSize := False;
  aVersion := '0.01';
  Defcaption := 'GFX Creator ver. ' + aVersion + ', by Corpsman, www.Corpsman.de';
  FDocument := TGfxDocument.Create;
  FPreview := TBitmap.Create;
  If Not FindCmdLineSwitch('clear', ['-'], False) Then CreateDemo;
  MarkDocumentSaved('');
  BackGround_ComboBox.ItemIndex := 0;
  UpdateLayerGrid(FDocument.ActiveLayerIndex);
  UpdateObjectInspector;
  UpdateHistoryActions;
  RefreshDocumentPreview;
  StartMCP := False;
  Port := GfxDefaultMCPPort;
  I := 1;
  While I <= ParamCount Do Begin
    If ParamStr(I) = '-mcp' Then StartMCP := True
    Else If ParamStr(I) = '-port' Then Begin
      Inc(I);
      PortText := ParamStr(I);
      DigitIndex := 1;
      While (DigitIndex <= Length(PortText)) And (PortText[DigitIndex] In ['0'..'9']) Do
        Inc(DigitIndex);
      If (PortText = '') Or (DigitIndex <= Length(PortText)) Or
        Not TryStrToInt(PortText, Port) Or (Port < 1) Or (Port > High(Word)) Then Begin
        MessageDlg('Invalid command-line option', '-port requires a decimal port number from 1 to 65535.',
          mtError, [mbOK], 0);
        Exit;
      End;
    End;
    Inc(I);
  End;
  If StartMCP And Not InitiateAndStartMCPServer(LTCPComponent1, aVersion, Self, Port, MCPError) Then
    MessageDlg('MCP server not started', MCPError, mtError, [mbOK], 0);
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  CanClose := ConfirmDiscardChanges;
End;

Function TForm1.LayerIndexAtRow(ARow: Integer): Integer;
Begin
  Result := GfxNoLayer;
  If (FDocument <> Nil) And (ARow >= Layer_StringGrid.FixedRows) And
    (ARow < Layer_StringGrid.FixedRows + FDocument.LayerCount) Then
    Result := FDocument.LayerCount - 1 - (ARow - Layer_StringGrid.FixedRows);
End;

Procedure TForm1.UpdateLayerGrid(ASelectedIndex: Integer);
Var
  I, Row: Integer;
Begin
  Layer_StringGrid.RowCount := Layer_StringGrid.FixedRows + FDocument.LayerCount;
  For Row := Layer_StringGrid.FixedRows To Layer_StringGrid.RowCount - 1 Do Begin
    I := LayerIndexAtRow(Row);
    If I = FDocument.ActiveLayerIndex Then
      Layer_StringGrid.Cells[0, Row] := '*'
    Else
      Layer_StringGrid.Cells[0, Row] := '';
    Layer_StringGrid.Cells[2, Row] := FDocument.Layers[I].Name;
  End;
  If ASelectedIndex = GfxNoLayer Then ASelectedIndex := FDocument.LayerCount - 1;
  Layer_StringGrid.Row := Layer_StringGrid.FixedRows + FDocument.LayerCount - 1 - ASelectedIndex;
  LayerGridSelection(Layer_StringGrid, Layer_StringGrid.Col, Layer_StringGrid.Row);
  Layer_StringGrid.Invalidate;
End;

Procedure TForm1.UpdateObjectInspector;
Var
  Row: Integer;
  P: TGfxPoint;
  Segment: TGfxSegment;
  Area: TGfxArea;
  Shape: TGfxFillObject;
  Wave: TGfxWave;
  StrokeText: String;
  Layer: TGfxLayer;
  Ids: TGfxIdArray;
  I: Integer;

  Procedure AddProperty(Const AName, AValue, AHint: String;
    AProperty: TInspectorProperty = ipReadOnly; APoint: TGfxPoint = Nil);
  Begin
    Objektinspektor_Stringgrid.RowCount := Row + 1;
    SetLength(FInspectorProperties, Row + 1);
    SetLength(FInspectorHints, Row + 1);
    SetLength(FInspectorPoints, Row + 1);
    FInspectorProperties[Row] := AProperty;
    FInspectorHints[Row] := AHint;
    FInspectorPoints[Row] := APoint;
    If (APoint <> Nil) And (PointColorIndex(APoint) < 0) Then Begin
      SetLength(FColoredPoints, Length(FColoredPoints) + 1);
      FColoredPoints[High(FColoredPoints)] := APoint;
    End;
    Objektinspektor_Stringgrid.Cells[0, Row] := AName;
    Objektinspektor_Stringgrid.Cells[1, Row] := AValue;
    Inc(Row);
  End;

  Procedure AddPointProperty(Const AName, AHint: String; APoint: TGfxPoint;
    AProperty: TInspectorProperty);
  Begin
    AddProperty(AName, APoint.Name, AHint, AProperty, APoint);
  End;

  Function ColorText(Const C: TGfxColor): String;
  Begin
    Result := '#' + IntToHex(C.R, 2) + IntToHex(C.G, 2) +
      IntToHex(C.B, 2) + IntToHex(C.A, 2);
  End;

Begin
  Objektinspektor_Stringgrid.EditorMode := False;
  FInspectorProperties := Nil;
  FInspectorHints := Nil;
  FInspectorHover := Nil;
  FInspectorPoints := Nil;
  FColoredPoints := Nil;
  Row := Objektinspektor_Stringgrid.FixedRows;
  If FSelectedObject = Nil Then Begin
    AddProperty('Image size', Format('%d x %d', [FDocument.ImageSize,
      FDocument.ImageSize]),
        'Width and height of the square image in pixels. Resizing keeps the composition.',
      ipImageSize);
    Layer := ActiveLayer;
    If Layer <> Nil Then
      AddProperty('Antialiasing', AntialiasingMenu.Items[Ord(Layer.Antialiasing)].Caption,
        'Smooths edges on the active layer in preview and export. Higher settings take longer.',
        ipAntialiasing);
    AddProperty('Scale', 'Apply...', 'Scale all layers around the image center. Stroke widths ' +
      'and wave amplitudes scale too. Points stay inside the image.', ipScaleGeometry);
    AddProperty('Rotate', 'Apply...', 'Rotate all layers around the image center. Positive ' +
      'angles turn counterclockwise. Points stay inside the image.', ipRotateGeometry);
    UpdateInspectorHint(Objektinspektor_Stringgrid.Row);
    Exit;
  End;
  P := Nil;
  If FSelectedObject Is TGfxPoint Then P := TGfxPoint(FSelectedObject);
  AddProperty('Name', FSelectedObject.Name, 'Name of the selected object, unique within its ' +
    'layer. Use letters, digits, spaces, and underscores. Animation targets follow a rename.',
    ipName, P);
  If FSelectedObject Is TGfxPoint Then Begin
    P := TGfxPoint(FSelectedObject);
    AddProperty('Type', 'Point', 'A position that can be shared by segments and areas.');
    AddProperty('X', FormatFloat(PointCoordinateFormat, P.Position.X),
      'Horizontal position: -0.5 is left, 0 is center, and 0.5 is right.', ipPointX, P);
    AddProperty('Y', FormatFloat(PointCoordinateFormat, P.Position.Y),
      'Vertical position: -0.5 is bottom, 0 is center, and 0.5 is top.', ipPointY, P);
  End
  Else If FSelectedObject Is TGfxSegment Then Begin
    Segment := TGfxSegment(FSelectedObject);
    AddProperty('Type', SegmentTypeMenu.Items[Ord(Segment.Kind)].Caption,
      'Choose a line, arc, circle, or Bezier curve. The type determines which points shape it.',
      ipSegmentKind);
    If Segment.Kind = gskCircle Then Begin
      AddPointProperty('Center', 'Point at the center of the circle.', Segment.PointA,
        ipSegmentPointA);
      AddPointProperty('Radius point',
        'Sets the radius and the point where the circular wave starts.',
        Segment.PointB, ipSegmentPointB);
    End
    Else Begin
      AddPointProperty('Start', 'First endpoint. A wave starts here and runs toward the end.',
        Segment.PointA, ipSegmentPointA);
      AddPointProperty('End', 'Last endpoint of the segment.', Segment.PointB, ipSegmentPointB);
      If Segment.Kind = gskArc Then
        AddPointProperty('Control', 'The arc passes through this point between its endpoints.',
          Segment.ControlPoint, ipSegmentControlPoint)
      Else If Segment.Kind = gskBezier Then Begin
        AddPointProperty('Control 1', 'Sets the direction and pull of the curve at the start.',
          Segment.ControlPoint, ipSegmentControlPoint);
        AddPointProperty('Control 2', 'Sets the direction and pull of the curve at the end.',
          Segment.ControlPoint2, ipSegmentControlPoint2);
      End;
    End;
    AddProperty('Width (px)', FloatToStr(Segment.Stroke.Width * FDocument.ImageSize),
      'Stroke thickness in pixels at the current image size. Zero hides the stroke.',
      ipSegmentWidth);
    If Segment.HasGradientStroke Then
      StrokeText := 'Gradient'
    Else
      StrokeText := ColorText(Segment.Stroke.Color);
    AddProperty('Stroke', StrokeText,
      'Edit the solid color or a gradient across the stroke width, including opacity.',
      ipSegmentStroke);
    If Segment.HasGradientStroke Then
      AddProperty('Stroke gradient offset (%)', FloatToStr(Segment.StrokeGradientOffset),
        'Shifts the gradient across the stroke: 0% is original, 50% is reversed, 100% repeats.',
        ipStrokeGradientOffset);
    If Segment.Kind <> gskCircle Then Begin
      AddProperty('Start cap', SegmentCapMenu.Items[Ord(Segment.StartCap)].Caption,
        'Round, flat at the endpoint, or triangular with a half-width tip. Joined corners stay unchanged.',
        ipStartCap);
      AddProperty('End cap', SegmentCapMenu.Items[Ord(Segment.EndCap)].Caption,
        'Choose the end independently of the start. Joined corners stay unchanged.', ipEndCap);
    End;
    Wave := Segment.Wave;
    AddProperty('Wave (px)', FormatFloat(PointCoordinateFormat,
      Wave.Amplitude * FDocument.ImageSize),
      'Maximum displacement in pixels. Zero turns the wave off.', ipWaveAmplitude);
    AddProperty('Wave cycles', IntToStr(Wave.Cycles),
      'Number of complete waves along the segment. More cycles put crests closer together.',
      ipWaveCycles);
    AddProperty('Phase (deg)', FormatFloat(PointCoordinateFormat, Wave.Phase),
      'Shifts where crests and troughs fall. At 90 degrees the wave starts on a crest before fading.',
      ipWavePhase);
    If Segment.Kind <> gskCircle Then Begin
      AddProperty('Wave start', WaveEndNames[Wave.HardStart],
        'Fade starts at the original point and grows smoothly. Hard starts without fading.',
        ipWaveStart);
      AddProperty('Wave end', WaveEndNames[Wave.HardEnd],
        'Fade returns smoothly to the original point. Hard stops without fading.', ipWaveEnd);
    End;
  End
  Else If FSelectedObject Is TGfxArea Then Begin
    Area := TGfxArea(FSelectedObject);
    AddProperty('Type', 'Area', 'A filled shape with a closed boundary.');
    AddProperty('Edges', IntToStr(Area.BoundaryCount),
      'Number of edges around the boundary. An edge can follow a linked segment.');
    If Not Area.Layer.IsCutout(Area.Id) Then
      AddProperty('Cutouts', IntToStr(Length(Area.CutoutIds)),
        'Choose live cutouts from areas or circles on this layer.', ipAreaCutouts);
  End;
  If (FSelectedObject Is TGfxFillObject) And
    FSelectedObject.Layer.IsCutout(FSelectedObject.Id) Then
    AddProperty('Role', 'Cutout', 'This object subtracts from another area instead of drawing its fill.');
  If (FSelectedObject Is TGfxFillObject) And TGfxFillObject(FSelectedObject).SupportsFill Then Begin
    Shape := TGfxFillObject(FSelectedObject);
    Case Shape.FillKind Of
      gfkSolid:
        AddProperty('Fill', ColorText(Shape.Fill.Color), 'Edit the solid RGBA fill or choose a gradient.',
          ipFill);
      gfkLinear: Begin
          AddProperty('Fill', 'Linear gradient', 'Edit the gradient colors and opacity.', ipFill);
          AddPointProperty('Fill start', '0% color. Drag this point or choose a new one.',
            Shape.Layer.RequirePoint(Shape.FillStartId), ipFillStart);
          AddPointProperty('Fill end', '100% color. Drag this point or choose a new one.',
            Shape.Layer.RequirePoint(Shape.FillEndId), ipFillEnd);
        End;
      gfkRadial: Begin
          AddProperty('Fill', 'Radial gradient', 'Edit the gradient colors and opacity.', ipFill);
          AddPointProperty('Fill center', '0% color. Drag this point or choose a new one.',
            Shape.Layer.RequirePoint(Shape.FillStartId), ipFillStart);
          AddPointProperty('Fill radius point', '100% color. Its distance from the center sets the radius.',
            Shape.Layer.RequirePoint(Shape.FillEndId), ipFillEnd);
        End;
      gfkEdge: Begin
          AddProperty('Fill', 'Edge-distance gradient', 'Edit the gradient colors and opacity.', ipFill);
          AddProperty('Edge width (px)', FloatToStr(Shape.EdgeWidth * FDocument.ImageSize),
            'Distance from the nearest contour at which the last color is reached.', ipEdgeWidth);
        End;
    End;
    If Shape.FillKind <> gfkSolid Then
      AddProperty('Gradient offset (%)', FloatToStr(Shape.GradientOffset),
        'Shifts the gradient smoothly: 0% is original, 50% is reversed, 100% repeats.',
        ipGradientOffset);
  End;
  If FSelectedObject Is TGfxArea Then Begin
    Area := TGfxArea(FSelectedObject);
    Ids := Area.PointIds(False);
    For I := 0 To High(Ids) Do
      AddPointProperty(Format('Point %d', [I + 1]),
        'Point in boundary order. The value button shows the available point actions.',
        Area.Layer.RequirePoint(Ids[I]), ipAreaPoint);
  End;
  UpdateInspectorHint(Objektinspektor_Stringgrid.Row);
End;

Procedure TForm1.UpdateInspectorHint(ARow: Integer);
Begin
  If (ARow >= Objektinspektor_Stringgrid.FixedRows) And (ARow < Length(FInspectorHints)) Then
    Hint_Memo1.Text := FInspectorHints[ARow]
  Else
    Hint_Memo1.Clear;
End;

Procedure TForm1.InspectorSelection(Sender: TObject; ACol, ARow: Integer);
Begin
  UpdateInspectorHint(ARow);
End;

Procedure TForm1.InspectorContextPopup(Sender: TObject; MousePos: TPoint; Var Handled: Boolean);
Var
  Cell: TPoint;
  Bounds: TRect;
  Field: TInspectorProperty;
  PaintColor: TGfxColor;
Begin
  If MousePos.X < 0 Then Begin
    Cell := Point(Objektinspektor_Stringgrid.Col, Objektinspektor_Stringgrid.Row);
    Bounds := Objektinspektor_Stringgrid.CellRect(Cell.X, Cell.Y);
    MousePos := Point(Bounds.Left, Bounds.Bottom);
  End
  Else
    Cell := Objektinspektor_Stringgrid.MouseToCell(MousePos);
  Field := InspectorProperty(Cell.X, Cell.Y);
  If Not (Field In [ipSegmentStroke, ipFill]) Then Exit;
  Handled := True;
  InspectorColorMenu.Tag := Ord(Field);
  CopyColorMenuItem.Enabled := ReadSolidColor(Field, PaintColor);
  PasteColorMenuItem.Enabled := FHasCopiedColor;
  MousePos := Objektinspektor_Stringgrid.ClientToScreen(MousePos);
  InspectorColorMenu.PopUp(MousePos.X, MousePos.Y);
End;

Procedure TForm1.InspectorColorClick(Sender: TObject);
Begin
  If Sender = CopyColorMenuItem Then
    CopyInspectorColor(TInspectorProperty(InspectorColorMenu.Tag))
  Else
    PasteInspectorColor(TInspectorProperty(InspectorColorMenu.Tag));
End;

Function TForm1.InspectorProperty(ACol, ARow: Integer): TInspectorProperty;
Begin
  Result := ipReadOnly;
  If (ACol = 1) And (ARow >= Objektinspektor_Stringgrid.FixedRows) And
    (ARow < Length(FInspectorProperties)) Then
    Result := FInspectorProperties[ARow];
End;

Procedure TForm1.InspectorSelectEditor(Sender: TObject; ACol, ARow: Integer;
  Var Editor: TWinControl);
Begin
  Case InspectorProperty(ACol, ARow) Of
    ipReadOnly: Editor := Nil;
    ipName, ipPointX, ipPointY, ipSegmentWidth, ipWaveAmplitude, ipWaveCycles, ipWavePhase,
      ipGradientOffset, ipStrokeGradientOffset, ipEdgeWidth: Begin
        Editor := Objektinspektor_Stringgrid.EditorByStyle(cbsAuto);
        Editor.Constraints.MaxHeight := Objektinspektor_Stringgrid.RowHeights[ARow] - 1;
      End;
  End;
End;

Procedure TForm1.InspectorValidateEntry(Sender: TObject; ACol, ARow: Integer;
  Const OldValue: String; Var NewValue: String);
Var
  Field: TInspectorProperty;
  Value: Double;
  P: TGfxPoint;
  Segment: TGfxSegment;
  Shape: TGfxFillObject;
  Stroke: TGfxStroke;
  Wave: TGfxWave;
  NewPosition: TGfxPosition;
  Snapshot: TGfxDocument;

  Function ReadDecimal(Const ErrorMessage: String): Double;
  Var
    Settings: TFormatSettings;
    Input: String;
  Begin
    Settings := DefaultFormatSettings;
    Settings.DecimalSeparator := '.';
    Settings.ThousandSeparator := #0;
    Input := StringReplace(Trim(NewValue), ',', '.', [rfReplaceAll]);
    If Not TryStrToFloat(Input, Result, Settings) Then
      Raise EGfxModelError.Create(ErrorMessage);
    If IsNan(Result) Or IsInfinite(Result) Then
      Raise EGfxModelError.Create(ErrorMessage);
  End;

Begin
  Field := InspectorProperty(ACol, ARow);
  If NewValue = OldValue Then Exit;
  Try
    Case Field Of
      ipName: Begin
          NewValue := NormalizeGfxName(NewValue);
          If NewValue = FSelectedObject.Name Then Exit;
          Snapshot := FDocument.Clone;
          Try
            FSelectedObject.Name := NewValue;
            PushUndoSnapshot(Snapshot);
          Finally
            Snapshot.Free;
          End;
          // Names are not rendered, so the preview stays valid.
          Exit;
        End;
      ipGradientOffset, ipStrokeGradientOffset, ipEdgeWidth: Begin
          Value := ReadDecimal('Enter a finite number for the gradient setting.');
          NewValue := FloatToStr(Value);
          If Field = ipStrokeGradientOffset Then Begin
            Segment := TGfxSegment(FSelectedObject);
            If Value = Segment.StrokeGradientOffset Then Exit;
            RememberDocument;
            Segment.StrokeGradientOffset := Value;
          End
          Else If Field = ipGradientOffset Then Begin
            Shape := TGfxFillObject(FSelectedObject);
            If Value = Shape.GradientOffset Then Exit;
            RememberDocument;
            Shape.GradientOffset := Value;
          End
          Else Begin
            Shape := TGfxFillObject(FSelectedObject);
            Value := Value / FDocument.ImageSize;
            GfxValidateEdgeWidth(Value);
            If Value = Shape.EdgeWidth Then Exit;
            RememberDocument;
            Shape.EdgeWidth := Value;
          End;
        End;
      ipSegmentWidth: Begin
          Value := ReadDecimal('Enter a nonnegative stroke width in pixels.');
          If Value < 0 Then
            Raise EGfxModelError.Create('Enter a nonnegative stroke width in pixels.');
          Segment := TGfxSegment(FSelectedObject);
          Stroke := Segment.Stroke;
          NewValue := FloatToStr(Value);
          Value := Value / FDocument.ImageSize;
          If Value = Stroke.Width Then Exit;
          RememberDocument;
          Stroke.Width := Value;
          Segment.Stroke := Stroke;
        End;
      ipWaveAmplitude, ipWaveCycles, ipWavePhase: Begin
          Segment := TGfxSegment(FSelectedObject);
          Wave := Segment.Wave;
          If Field = ipWaveCycles Then Begin
            If Not TryStrToInt(Trim(NewValue), Wave.Cycles) Then
              Raise EGfxModelError.Create('Enter a whole number for the wave cycles.');
            NewValue := IntToStr(Wave.Cycles);
          End
          Else Begin
            Value := ReadDecimal('Enter a finite number for the wave setting.');
            If Field = ipWaveAmplitude Then
              Wave.Amplitude := Value / FDocument.ImageSize
            Else
              Wave.Phase := Value;
            NewValue := FormatFloat(PointCoordinateFormat, Value);
          End;
          GfxValidateWave(Wave);
          If GfxSameWave(Wave, Segment.Wave) Then Exit;
          RememberDocument;
          Segment.Wave := Wave;
        End;
      ipPointX, ipPointY: Begin
          Value := ReadDecimal('Enter a finite number for the point coordinate.');
          P := InspectorPoint(ARow);
          NewPosition := P.Position;
          If Field = ipPointX Then
            NewPosition.X := Value
          Else
            NewPosition.Y := Value;
          NewPosition := GfxClampPosition(NewPosition);
          If Field = ipPointX Then
            NewValue := FormatFloat(PointCoordinateFormat, NewPosition.X)
          Else
            NewValue := FormatFloat(PointCoordinateFormat, NewPosition.Y);
          If (NewPosition.X = P.Position.X) And (NewPosition.Y = P.Position.Y) Then Exit;
          RememberDocument;
          P.Position := NewPosition;
        End;
    Else
      Exit;
    End;
  Except
    On E: EGfxModelError Do Begin
      NewValue := OldValue;
      If FInspectorEntryError = '' Then
        Application.QueueAsyncCall(@ShowInspectorEntryError, 0);
      FInspectorEntryError := E.Message;
      Exit;
    End;
  End;
  RefreshDocumentPreview;
End;

Procedure TForm1.ShowInspectorEntryError(Data: PtrInt);
Var
  ErrorMessage: String;
Begin
  ErrorMessage := FInspectorEntryError;
  FInspectorEntryError := '';
  MessageDlg('Invalid value', ErrorMessage, mtError, [mbOK], 0);
End;

Function TForm1.InspectorPoint(ARow: Integer): TGfxPoint;
Begin
  Result := Nil;
  If (ARow >= 0) And (ARow < Length(FInspectorPoints)) Then
    Result := FInspectorPoints[ARow];
End;

Function TForm1.PointColorIndex(APoint: TGfxPoint): Integer;
Var
  I: Integer;
Begin
  For I := 0 To High(FColoredPoints) Do
    If FColoredPoints[I] = APoint Then Exit(I Mod Length(PointColors));
  Result := -1;
End;

Procedure TForm1.InspectorDrawCell(Sender: TObject; ACol, ARow: Integer;
  ARect: TRect; AState: TGridDrawState);
Var
  ColorIndex, Size, X, Y: Integer;
Begin
  If ACol <> 0 Then Exit;
  ColorIndex := PointColorIndex(InspectorPoint(ARow));
  If ColorIndex < 0 Then Exit;
  Size := Min(11, ARect.Bottom - ARect.Top - 4);
  If Size <= 0 Then Exit;
  X := ARect.Right - Size - 4;
  Y := (ARect.Top + ARect.Bottom - Size) Div 2;
  With Objektinspektor_Stringgrid.Canvas Do Begin
    Brush.Color := PointColors[ColorIndex];
    Pen.Color := clBlack;
    Rectangle(X, Y, X + Size, Y + Size);
  End;
End;

Procedure TForm1.InspectorMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
Var
  P: TGfxPoint;
Begin
  P := InspectorPoint(Objektinspektor_Stringgrid.MouseToCell(Point(X, Y)).Y);
  If P = FInspectorHover Then Exit;
  FInspectorHover := P;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.InspectorMouseLeave(Sender: TObject);
Begin
  If FInspectorHover = Nil Then Exit;
  FInspectorHover := Nil;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.StartPointAssignment(ARow: Integer; AInsertAreaPoint: Boolean);
Begin
  If Not ShowPoints_CheckBox.Checked Then Begin
    MessageDlg('Enable Show Control Points to choose a point.',
      mtInformation, [mbOK], 0);
    Exit;
  End;
  FAssignRow := ARow;
  FInsertingAreaPoint := AInsertAreaPoint;
  BeginPointPicking;
End;

Function TForm1.PickingPoint: Boolean;
Begin
  Result := (FAssignRow <> 0) Or (FPointCopyMode <> pcmNone);
End;

Procedure TForm1.BeginPointPicking;
Begin
  FHasPendingControl := False;
  FPointCopyError := '';
  FPickHover := Nil;
  PointPick_Timer.Enabled := True;
  Preview_PaintBox.Cursor := crCross;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.CancelPointAssignment;
Begin
  If Not PickingPoint Then Exit;
  FAssignRow := 0;
  FPointCopyMode := pcmNone;
  FInsertingAreaPoint := False;
  FHasPendingControl := False;
  PointPick_Timer.Enabled := False;
  FPickHover := Nil;
  Preview_PaintBox.Cursor := crDefault;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.ApplyPointClick(X, Y: Integer);
Var
  Layer: TGfxLayer;
  Segment: TGfxSegment;
  Area: TGfxArea;
  Shape: TGfxFillObject;
  Target, OldPoint, OtherFillPoint: TGfxPoint;
  Bounds: TRect;
  Span, InsertRow: Integer;
  PointA, PointB, Control, Control2, FirstControl: TGfxId;
  PositionInImage, FirstPosition: TGfxPosition;
  PendingScreenPoint: TPoint;
  ConvertingBezier, ReuseFirst: Boolean;
  Field: TInspectorProperty;
  Snapshot: TGfxDocument;
Begin
  Layer := ActiveLayer;
  If Layer = Nil Then Exit;
  Field := InspectorProperty(1, FAssignRow);
  OldPoint := InspectorPoint(FAssignRow);
  Target := PickPoint(X, Y);
  Bounds := PreviewBounds;
  Span := Bounds.Right - Bounds.Left - 1;
  If (Target = Nil) And ((Span <= 0) Or Not PtInRect(Bounds, Point(X, Y))) Then Exit;
  If Target <> Nil Then
    PositionInImage := Target.Position
  Else
    PositionInImage := GfxPosition((X - Bounds.Left) / Span - 0.5,
      0.5 - (Y - Bounds.Top) / Span);
  If FPointCopyMode <> pcmNone Then Begin
    ApplyPointCopy(Layer, PositionInImage);
    Exit;
  End;
  ConvertingBezier := (Field = ipSegmentKind) And (FAssignSegmentKind = gskBezier);
  FirstControl := GfxNoId;
  ReuseFirst := False;
  If ConvertingBezier Then Begin
    If Not FHasPendingControl Then Begin
      FPendingControlId := GfxNoId;
      If Target <> Nil Then FPendingControlId := Target.Id;
      FPendingControlPosition := PositionInImage;
      FHasPendingControl := True;
      Preview_PaintBox.Invalidate;
      Exit;
    End;
    FirstControl := FPendingControlId;
    FirstPosition := FPendingControlPosition;
    If (FirstControl = GfxNoId) And (Target = Nil) Then Begin
      PendingScreenPoint := PreviewPosition(Bounds, FPendingControlPosition);
      ReuseFirst := Sqr(X - PendingScreenPoint.X) + Sqr(Y - PendingScreenPoint.Y) <=
        Sqr(PointHitRadius);
    End;
  End;
  InsertRow := 0;
  If FInsertingAreaPoint Then Begin
    InsertRow := FAssignRow;
    Area := TGfxArea(FSelectedObject);
    If (Target <> Nil) And Area.UsesPoint(Target.Id) Then Begin
      MessageDlg('That point is already part of the area. Choose a different point.',
        mtInformation, [mbOK], 0);
      StartPointAssignment(InsertRow, True);
      Exit;
    End;
  End;
  CancelPointAssignment;
  If (Target <> Nil) And (Target = OldPoint) Then Exit;
  Shape := Nil;
  If Field In [ipFillStart, ipFillEnd] Then Begin
    Shape := TGfxFillObject(FSelectedObject);
    If Field = ipFillStart Then
      OtherFillPoint := Layer.RequirePoint(Shape.FillEndId)
    Else
      OtherFillPoint := Layer.RequirePoint(Shape.FillStartId);
    If (PositionInImage.X = OtherFillPoint.Position.X) And
      (PositionInImage.Y = OtherFillPoint.Position.Y) Then Begin
      MessageDlg('Choose a different position for the gradient point.', mtInformation, [mbOK], 0);
      Exit;
    End;
  End;
  Snapshot := FDocument.Clone;
  Try
    If ConvertingBezier And (FirstControl = GfxNoId) Then Begin
      FirstControl := Layer.AddPoint(FirstPosition).Id;
      If ReuseFirst Then Target := Layer.RequirePoint(FirstControl);
    End;
    If Target = Nil Then
      Target := Layer.AddPoint(PositionInImage);
    If InsertRow <> 0 Then
      TGfxArea(FSelectedObject).InsertPointAfter(OldPoint.Id, Target.Id)
    Else If Field = ipAreaPoint Then
      TGfxArea(FSelectedObject).ReplacePoint(OldPoint.Id, Target.Id)
    Else If Field = ipFillStart Then
      Shape.SetGradientFill(Shape.FillKind, Target.Id, Shape.FillEndId, Shape.FillGradient)
    Else If Field = ipFillEnd Then
      Shape.SetGradientFill(Shape.FillKind, Shape.FillStartId, Target.Id, Shape.FillGradient)
    Else If Field = ipSegmentKind Then Begin
      Segment := TGfxSegment(FSelectedObject);
      If ConvertingBezier Then
        Segment.SetGeometry(gskBezier, Segment.PointAId, Segment.PointBId, FirstControl, Target.Id)
      Else
        Segment.SetGeometry(gskArc, Segment.PointAId, Segment.PointBId, Target.Id);
    End
    Else If OldPoint <> Nil Then Begin
      Segment := TGfxSegment(FSelectedObject);
      PointA := Segment.PointAId;
      PointB := Segment.PointBId;
      Control := Segment.ControlPointId;
      Control2 := Segment.ControlPoint2Id;
      Case Field Of
        ipSegmentPointA: PointA := Target.Id;
        ipSegmentPointB: PointB := Target.Id;
        ipSegmentControlPoint: Control := Target.Id;
        ipSegmentControlPoint2: Control2 := Target.Id;
      End;
      Segment.SetPoints(PointA, PointB, Control, Control2);
    End;
    PushUndoSnapshot(Snapshot);
  Finally
    Snapshot.Free;
  End;
  If Field = ipReadOnly Then
    SelectObject(Target)
  Else Begin
    UpdateObjectInspector;
    RefreshDocumentPreview;
  End;
End;

Procedure TForm1.ApplyPointCopy(ALayer: TGfxLayer; Const APosition: TGfxPosition);
Var
  Snapshot: TGfxDocument;
  Points, Copies: TGfxIdArray;
Begin
  If (FPointCopyMode = pcmMirrorAxis) And Not FHasPendingControl Then Begin
    FPendingControlPosition := APosition;
    FHasPendingControl := True;
    Preview_PaintBox.Invalidate;
    Exit;
  End;

  Points := SelectedPoints;
  Snapshot := FDocument.Clone;
  Try
    Try
      If FPointCopyMode = pcmMirrorAxis Then
        Copies := ALayer.ReflectPoints(Points, FPendingControlPosition, APosition)
      Else
        Copies := ALayer.ReflectPoints(Points, APosition);
    Except
      On E: EGfxModelError Do Begin
        FPointCopyError := E.Message;
        Preview_PaintBox.Invalidate;
        Exit;
      End;
    End;
    PushUndoSnapshot(Snapshot);
  Finally
    Snapshot.Free;
  End;
  SetPointSelection(Copies);
  RefreshDocumentPreview;
End;

Procedure TForm1.InspectorButtonClick(Sender: TObject; ACol, ARow: Integer);
Var
  Area: TGfxArea;
  Segment: TGfxSegment;
  Wave: TGfxWave;
  Field: TInspectorProperty;
Begin
  Field := InspectorProperty(ACol, ARow);
  Case Field Of
    ipWaveStart, ipWaveEnd: Begin
        Segment := TGfxSegment(FSelectedObject);
        Wave := Segment.Wave;
        If Field = ipWaveStart Then
          Wave.HardStart := Not Wave.HardStart
        Else
          Wave.HardEnd := Not Wave.HardEnd;
        RememberDocument;
        Segment.Wave := Wave;
        UpdateObjectInspector;
        RefreshDocumentPreview;
      End;
    ipImageSize: EditImageSize;
    ipScaleGeometry, ipRotateGeometry: EditGlobalGeometry(Field);
    ipAntialiasing:
      ShowInspectorMenu(AntialiasingMenu, ACol, ARow, Ord(ActiveLayer.Antialiasing));
    ipSegmentKind: Begin
        CancelPointAssignment;
        ShowInspectorMenu(SegmentTypeMenu, ACol, ARow,
          Ord(TGfxSegment(FSelectedObject).Kind));
      End;
    ipSegmentStroke: Begin
        CancelPointAssignment;
        EditSegmentStroke;
      End;
    ipStartCap, ipEndCap: Begin
        CancelPointAssignment;
        Segment := TGfxSegment(FSelectedObject);
        SegmentCapMenu.Tag := Ord(Field);
        If Field = ipStartCap Then
          ShowInspectorMenu(SegmentCapMenu, ACol, ARow, Ord(Segment.StartCap))
        Else
          ShowInspectorMenu(SegmentCapMenu, ACol, ARow, Ord(Segment.EndCap));
      End;
    ipFill: Begin
        CancelPointAssignment;
        EditShapeFill;
      End;
    ipAreaCutouts: Begin
        CancelPointAssignment;
        EditAreaCutouts(TGfxArea(FSelectedObject));
      End;
    ipAreaPoint: Begin
        CancelPointAssignment;
        Area := TGfxArea(FSelectedObject);
        AreaPointInsert.Enabled := Area.CanEditContourPoints;
        AreaPointRemove.Enabled := AreaPointInsert.Enabled And (Area.BoundaryCount > 3);
        ShowInspectorMenu(AreaPointMenu, ACol, ARow, -1);
      End;
    ipSegmentPointA, ipSegmentPointB, ipSegmentControlPoint, ipSegmentControlPoint2,
      ipFillStart, ipFillEnd:
      StartPointAssignment(ARow);
  End;
End;

Procedure TForm1.EditAreaCutouts(Area: TGfxArea);
Var
  CutoutIds: TGfxIdArray;
  Snapshot: TGfxDocument;
Begin
  If Not TGfxCutoutDialog.Choose(Self, Area, CutoutIds) Then Exit;
  Snapshot := FDocument.Clone;
  Try
    If Not Area.SetCutouts(CutoutIds) Then Exit;
    PushUndoSnapshot(Snapshot);
    UpdateObjectInspector;
    RefreshDocumentPreview;
  Finally
    Snapshot.Free;
  End;
End;

Procedure TForm1.AreaPointClick(Sender: TObject);
Var
  Row: Integer;
Begin
  Row := Objektinspektor_Stringgrid.Row;
  If Sender = AreaPointRemove Then Begin
    RememberDocument;
    TGfxArea(FSelectedObject).RemoveContourPoint(InspectorPoint(Row).Id);
    UpdateObjectInspector;
    RefreshDocumentPreview;
  End
  Else
    StartPointAssignment(Row, Sender = AreaPointInsert);
End;

Procedure TForm1.EditImageSize;
Var
  Input, Prompt: String;
  NewSize: Integer;
Begin
  Input := IntToStr(FDocument.ImageSize);
  Prompt := Format('Square image size in pixels (%d to %d):',
    [GfxMinImageSize, GfxMaxImageSize]);
  Repeat
    If Not InputQuery('Image size', Prompt, Input) Then Exit;
    If TryStrToInt(Trim(Input), NewSize) And
      (NewSize >= GfxMinImageSize) And (NewSize <= GfxMaxImageSize) Then Break;
    MessageDlg(Format('Enter a whole number from %d to %d.',
      [GfxMinImageSize, GfxMaxImageSize]), mtError, [mbOK], 0);
  Until False;
  If NewSize = FDocument.ImageSize Then Exit;
  RememberDocument;
  FDocument.ImageSize := NewSize;
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.EditGlobalGeometry(AProperty: TInspectorProperty);
Var
  Value, RotationScale: Double;
  Snapshot: TGfxDocument;
  Scale, GeometryChanged: Boolean;
Begin
  Scale := AProperty = ipScaleGeometry;
  If Not TGfxTransformDialog.ChooseTransform(Self, FDocument, Scale,
    BackGround_ComboBox.ItemIndex, Value, RotationScale) Then Exit;
  Snapshot := FDocument.Clone;
  Try
    If Scale Then
      GeometryChanged := FDocument.ScaleGeometry(Value)
    Else Begin
      GeometryChanged := FDocument.ScaleGeometry(RotationScale);
      If FDocument.RotateGeometry(Value) Then GeometryChanged := True;
    End;
    If GeometryChanged Then Begin
      PushUndoSnapshot(Snapshot);
      RefreshDocumentPreview;
    End;
  Finally
    Snapshot.Free;
  End;
End;

Procedure ApplyStrokePaint(ASegment: TGfxSegment; Const AColor: TGfxColor;
  Const AStops: TGfxGradient);
Var
  Stroke: TGfxStroke;
Begin
  Stroke := ASegment.Stroke;
  Stroke.Color := AColor;
  ASegment.Stroke := Stroke;
  ASegment.StrokeGradient := AStops;
End;

Procedure TForm1.EditSegmentStroke;
Var
  Segment: TGfxSegment;
  Stroke: TGfxStroke;
  Gradient: TGfxGradient;
Begin
  If Not (FSelectedObject Is TGfxSegment) Then Exit;
  Segment := TGfxSegment(FSelectedObject);
  Stroke := Segment.Stroke;
  Gradient := Segment.StrokeGradient;
  PositionPaintEditor;
  Try
    If Not Form2.EditStroke(Stroke.Color, Gradient, Segment.Kind, @PreviewStrokeEdit) Then Exit;
  Finally
    UpdatePreviewBitmap;
  End;
  If GfxSameColor(Stroke.Color, Segment.Stroke.Color) And
    GfxSameGradient(Gradient, Segment.StrokeGradient) Then Exit;
  RememberDocument;
  ApplyStrokePaint(Segment, Stroke.Color, Gradient);
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure ApplyFillPaint(Shape: TGfxFillObject; Const AColor: TGfxColor;
  Const Gradient: TGfxGradient; Kind: TGfxFillKind);
Var
  Fill: TGfxFill;
  StartId, EndId: TGfxId;
  AxisStart, AxisEnd: TGfxPosition;

  Procedure DefaultAreaAxis(Area: TGfxArea);
  Var
    Ids: TGfxIdArray;
    Id: TGfxId;
    Pos, MinPos, MaxPos, InsidePoint: TGfxPosition;
  Begin
    Ids := Area.PointIds;
    MinPos := Area.Layer.RequirePoint(Ids[0]).Position;
    MaxPos := MinPos;
    For Id In Ids Do Begin
      Pos := Area.Layer.RequirePoint(Id).Position;
      MinPos := GfxPosition(Min(MinPos.X, Pos.X), Min(MinPos.Y, Pos.Y));
      MaxPos := GfxPosition(Max(MaxPos.X, Pos.X), Max(MaxPos.Y, Pos.Y));
    End;
    If MinPos.X < MaxPos.X Then Begin
      AxisStart := GfxPosition(MinPos.X, (MinPos.Y + MaxPos.Y) / 2);
      AxisEnd := GfxPosition(MaxPos.X, AxisStart.Y);
    End
    Else If MinPos.Y < MaxPos.Y Then Begin
      AxisStart := MinPos;
      AxisEnd := MaxPos;
    End
    Else Begin
      AxisStart := GfxPosition(-0.25, MinPos.Y);
      AxisEnd := GfxPosition(0.25, MinPos.Y);
    End;
    If Kind = gfkRadial Then Begin
      If TryAreaInteriorPoint(Area, InsidePoint) Then
        AxisStart := InsidePoint
      Else
        AxisStart := GfxPosition((AxisStart.X + AxisEnd.X) / 2,
          (AxisStart.Y + AxisEnd.Y) / 2);
      If AxisStart.X <> AxisEnd.X Then
        AxisEnd.Y := AxisStart.Y
      Else If AxisStart.Y = AxisEnd.Y Then
        If AxisStart.X < 0 Then
          AxisEnd.X := 0.25
        Else
          AxisEnd.X := -0.25;
    End;
  End;

  Procedure DefaultCircleAxis(Circle: TGfxSegment);
  Var
    Center, RadiusPoint: TGfxPosition;
    Radius: Double;
  Begin
    Center := Circle.PointA.Position;
    RadiusPoint := Circle.PointB.Position;
    Radius := Hypot(RadiusPoint.X - Center.X, RadiusPoint.Y - Center.Y);
    If (Kind = gfkRadial) And (Radius > 0) Then Begin
      AxisStart := Center;
      AxisEnd := RadiusPoint;
    End
    Else Begin
      If Radius = 0 Then Radius := 0.25;
      AxisStart := GfxClampPosition(GfxPosition(Center.X - Radius, Center.Y));
      AxisEnd := GfxClampPosition(GfxPosition(Center.X + Radius, Center.Y));
      If Kind = gfkRadial Then Begin
        If AxisEnd.X = Center.X Then AxisEnd := AxisStart;
        AxisStart := Center;
      End;
    End;
  End;

Begin
  If Kind = gfkSolid Then
    Shape.ClearFillGradient
  Else If Kind = gfkEdge Then
    Shape.SetGradientFill(Kind, GfxNoId, GfxNoId, Gradient)
  Else Begin
    StartId := Shape.FillStartId;
    EndId := Shape.FillEndId;
    If StartId = GfxNoId Then Begin
      If Shape Is TGfxArea Then
        DefaultAreaAxis(TGfxArea(Shape))
      Else
        DefaultCircleAxis(TGfxSegment(Shape));
      StartId := Shape.Layer.AddPoint(AxisStart).Id;
      EndId := Shape.Layer.AddPoint(AxisEnd).Id;
    End;
    Shape.SetGradientFill(Kind, StartId, EndId, Gradient);
  End;
  Fill.Color := AColor;
  Shape.Fill := Fill;
End;

Function TForm1.FocusedPaintProperty: TInspectorProperty;
Begin
  Result := ipReadOnly;
  If Objektinspektor_Stringgrid.Focused Then
    Result := InspectorProperty(Objektinspektor_Stringgrid.Col, Objektinspektor_Stringgrid.Row);
End;

Function TForm1.ReadSolidColor(AProperty: TInspectorProperty; Out AColor: TGfxColor): Boolean;
Begin
  Case AProperty Of
    ipSegmentStroke:
      With TGfxSegment(FSelectedObject) Do Begin
        If HasGradientStroke Then Exit(False);
        AColor := Stroke.Color;
      End;
    ipFill:
      With TGfxFillObject(FSelectedObject) Do Begin
        If FillKind <> gfkSolid Then Exit(False);
        AColor := Fill.Color;
      End;
  Else
    Exit(False);
  End;
  Result := True;
End;

Procedure TForm1.CopyInspectorColor(AProperty: TInspectorProperty);
Var
  PaintColor: TGfxColor;
Begin
  If Not ReadSolidColor(AProperty, PaintColor) Then Begin
    MessageDlg('Copy color', 'Select a solid stroke or fill color, not a gradient.',
      mtInformation, [mbOK], 0);
    Exit;
  End;
  FCopiedColor := PaintColor;
  FHasCopiedColor := True;
End;

Procedure TForm1.PasteInspectorColor(AProperty: TInspectorProperty);
Var
  PaintColor: TGfxColor;
Begin
  If Not FHasCopiedColor Then Begin
    MessageDlg('Paste color', 'Copy a solid stroke or fill color first.',
      mtInformation, [mbOK], 0);
    Exit;
  End;
  If ReadSolidColor(AProperty, PaintColor) Then Begin
    If GfxSameColor(PaintColor, FCopiedColor) Then Exit;
  End
  Else If MessageDlg('Replace gradient', 'Replace this gradient with the copied solid color?',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes Then
    Exit;
  CancelPointAssignment;
  RememberDocument;
  If AProperty = ipSegmentStroke Then
    ApplyStrokePaint(TGfxSegment(FSelectedObject), FCopiedColor, Nil)
  Else
    ApplyFillPaint(TGfxFillObject(FSelectedObject), FCopiedColor, Nil, gfkSolid);
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.PositionPaintEditor;
Const
  Gap = 8;
Var
  Art, Work: TRect;
  X, Y: Integer;
Begin
  Art := PreviewBounds;
  Art.TopLeft := Preview_PaintBox.ClientToScreen(Art.TopLeft);
  Art.BottomRight := Preview_PaintBox.ClientToScreen(Art.BottomRight);
  Work := Monitor.WorkareaRect;
  If Work.Right - Art.Right >= Art.Left - Work.Left Then
    X := Art.Right + Gap
  Else
    X := Art.Left - Form2.Width - Gap;
  Y := Art.Top + (Art.Height - Form2.Height) Div 2;
  Form2.Position := poDesigned;
  Form2.Left := EnsureRange(X, Work.Left, Max(Work.Left, Work.Right - Form2.Width));
  Form2.Top := EnsureRange(Y, Work.Top, Max(Work.Top, Work.Bottom - Form2.Height));
End;

Procedure TForm1.PreviewPaintEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
  AKind: TGfxFillKind; AStroke: Boolean);
Var
  Candidate: TGfxDocument;
  Target: TGfxObject;
  I: Integer;
Begin
  Candidate := FDocument.Clone;
  Try
    For I := 0 To Candidate.LayerCount - 1 Do
      If FDocument.Layers[I] = FSelectedObject.Layer Then Begin
        Target := Candidate.Layers[I].FindObject(FSelectedObject.Id);
        If AStroke And (Target Is TGfxSegment) Then
          ApplyStrokePaint(TGfxSegment(Target), AColor, AStops)
        Else If Not AStroke And (Target Is TGfxFillObject) Then
          ApplyFillPaint(TGfxFillObject(Target), AColor, AStops, AKind)
        Else
          Break;
        LoadDocumentPreview(RenderGfxDocument(Candidate));
        Exit;
      End;
    Raise EGfxModelError.Create('The paint preview target is missing.');
  Finally
    Candidate.Free;
  End;
End;

Procedure TForm1.PreviewStrokeEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
  AKind: TGfxFillKind);
Begin
  PreviewPaintEdit(AColor, AStops, AKind, True);
End;

Procedure TForm1.PreviewFillEdit(Const AColor: TGfxColor; Const AStops: TGfxGradient;
  AKind: TGfxFillKind);
Begin
  PreviewPaintEdit(AColor, AStops, AKind, False);
End;

Procedure TForm1.EditShapeFill;
Var
  Shape: TGfxFillObject;
  Fill: TGfxFill;
  Kind: TGfxFillKind;
  Gradient: TGfxGradient;
  Snapshot: TGfxDocument;
Begin
  Shape := TGfxFillObject(FSelectedObject);
  Fill := Shape.Fill;
  Kind := Shape.FillKind;
  Gradient := Shape.FillGradient;
  PositionPaintEditor;
  Try
    If Not Form2.EditFill(Fill.Color, Gradient, Kind, @PreviewFillEdit) Then Exit;
  Finally
    UpdatePreviewBitmap;
  End;
  If (Kind = Shape.FillKind) And GfxSameColor(Fill.Color, Shape.Fill.Color) And
    GfxSameGradient(Gradient, Shape.FillGradient) Then Exit;

  Snapshot := FDocument.Clone;
  Try
    ApplyFillPaint(Shape, Fill.Color, Gradient, Kind);
    PushUndoSnapshot(Snapshot);
  Finally
    Snapshot.Free;
  End;
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.UpdateHistoryActions;
Begin
  MenuItem10.Enabled := Length(FUndo) > 0;
  MenuItem11.Enabled := Length(FRedo) > 0;
End;

Procedure TForm1.RememberDocument;
Var
  Snapshot: TGfxDocument;
Begin
  Snapshot := FDocument.Clone;
  Try
    PushUndoSnapshot(Snapshot);
  Finally
    Snapshot.Free;
  End;
End;

Procedure TForm1.PushUndoSnapshot(Var Snapshot: TGfxDocument);
Begin
  SetLength(FUndo, Length(FUndo) + 1);
  FUndo[High(FUndo)] := Snapshot;
  Snapshot := Nil;
  ClearSnapshots(FRedo);
  UpdateHistoryActions;
  UpdateCaption(True);
End;

Function TForm1.RestoreSnapshot(Var Source, Dest: TDocumentSnapshots): Boolean;
Var
  SelectedId: TGfxId;
  I: Integer;
  Layer: TGfxLayer;
  LayerName: String;
Begin
  CancelPreviewGesture;
  If Length(Source) = 0 Then Exit(False);
  SelectedId := GfxNoId;
  If FSelectedObject <> Nil Then SelectedId := FSelectedObject.Id;
  Layer := ActiveLayer;
  LayerName := '';
  If Layer <> Nil Then LayerName := Layer.Name;
  SetLength(Dest, Length(Dest) + 1);
  Dest[High(Dest)] := FDocument;
  FDocument := Source[High(Source)];
  SetLength(Source, Length(Source) - 1);
  FRectanglePointIds := Nil;
  FSelectedPointIds := Nil;
  // Keep the active layer across reordering if it still exists and is visible.
  Layer := Nil;
  If LayerName <> '' Then Layer := FDocument.FindLayerByName(LayerName);
  If (Layer <> Nil) And Layer.Visible Then
    For I := 0 To FDocument.LayerCount - 1 Do
      If FDocument.Layers[I] = Layer Then Begin
        FDocument.ActiveLayerIndex := I;
        Break;
      End;
  FSelectedObject := Nil;
  Layer := ActiveLayer;
  If Layer <> Nil Then FSelectedObject := Layer.FindObject(SelectedId);
  UpdateHistoryActions;
  UpdateCaption(HasUnsavedChanges);
  UpdateLayerGrid(FDocument.ActiveLayerIndex);
  UpdateObjectInspector;
  RefreshDocumentPreview;
  Result := True;
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  // The MCP server still needs the form-owned TCP component during shutdown.
  StopMCPServer;
  FSelectionClipboard.Free;
  FreeAndNil(FDragSnapshot);
  ClearSnapshots(FUndo);
  ClearSnapshots(FRedo);
  FreeAndNil(FSelectionMenu);
  FreeAndNil(FScaledPreview);
  FreeAndNil(FPreview);
  FreeAndNil(FDocument);
End;

Procedure TForm1.FormDeactivate(Sender: TObject);
Begin
  CancelPreviewGesture;
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
Var
  Layer: TGfxLayer;
  Points: TGfxIdArray;
  I: Integer;
Begin
  If (Key = VK_ESCAPE) And ((FDragPoint <> Nil) Or FSelectingRect Or
    PickingPoint) Then Begin
    CancelPreviewGesture;
    Key := 0;
  End
  Else If (Key = VK_A) And (Shift = [ssCtrl]) Then Begin
    If (ActiveControl Is TCustomEdit) Or
      (Objektinspektor_Stringgrid.Focused And Objektinspektor_Stringgrid.EditorMode) Then Exit;
    Layer := ActiveLayer;
    If Layer = Nil Then Exit;
    CancelPreviewGesture;
    Points := Nil;
    SetLength(Points, Layer.PointCount);
    For I := 0 To High(Points) Do
      Points[I] := Layer.Points[I].Id;
    SetPointSelection(Points);
    Key := 0;
  End;
End;

Function TForm1.IsShortcut(Var Message: TLMKey): Boolean;
Var
  Key: TShortCut;
Begin
  // A focused text editor keeps its own clipboard and delete keys.
  If ActiveControl Is TCustomEdit Then Begin
    Key := ShortCut(Message.CharCode, KeyDataToShiftState(Message.KeyData));
    If (Key = CopySelectionMenuItem.ShortCut) Or (Key = PasteSelectionMenuItem.ShortCut) Or
      (Key = DeleteSelectionMenuItem.ShortCut) Then Exit(False);
  End;
  Result := Inherited IsShortcut(Message);
End;

Procedure TForm1.CreateDemo;
Var
  Layer: TGfxLayer;
  Points: Array[0..3] Of TGfxPoint;
  Boundary: Array[0..3] Of TGfxBoundaryEdge;
  Stroke: TGfxStroke;
  Fill: TGfxFill;
  I: Integer;
  A, B: TGfxId;
Begin
  Layer := FDocument.Layers[0];
  Layer.Name := 'Arrow';
  Layer.Antialiasing := gaa2x2;
  Points[0] := Layer.AddPoint(GfxPosition(0, 0.5));
  Points[1] := Layer.AddPoint(GfxPosition(-0.5, -0.5));
  Points[2] := Layer.AddPoint(GfxPosition(0, -0.2));
  Points[3] := Layer.AddPoint(GfxPosition(0.5, -0.5));
  Stroke.Width := 2 / FDocument.ImageSize;
  Stroke.Color := GfxColor(153, 99, 0, 255);
  Fill.Color := GfxColor(255, 222, 105, 255);
  For I := Low(Points) To High(Points) Do Begin
    A := Points[I].Id;
    B := Points[(I + 1) Mod Length(Points)].Id;
    Boundary[I] := GfxBoundaryEdge(gskLine, A, B);
    Boundary[I].SegmentId := Layer.AddLine(A, B, Stroke).Id;
  End;
  Layer.AddArea(Boundary, Fill);
End;

Procedure TForm1.UpdatePreviewBitmap;
Begin
  LoadDocumentPreview(FDocumentPixels);
End;

Procedure TForm1.LoadDocumentPreview(Const APixels: TGfxPixels);
Begin
  LoadGfxPreviewBitmap(FPreview, FDocument.ImageSize, BackGround_ComboBox.ItemIndex,
    APixels);
  FreeAndNil(FScaledPreview);
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.BackgroundChange(Sender: TObject);
Begin
  If Length(FDocumentPixels) > 0 Then UpdatePreviewBitmap;
End;

Procedure TForm1.ShowInspectorMenu(AMenu: TPopupMenu; ACol, ARow, AChecked: Integer);
Var
  Cell: TRect;
  MenuPosition: TPoint;
  I: Integer;
Begin
  For I := 0 To AMenu.Items.Count - 1 Do
    AMenu.Items[I].Checked := I = AChecked;
  Cell := Objektinspektor_Stringgrid.CellRect(ACol, ARow);
  MenuPosition := Objektinspektor_Stringgrid.ClientToScreen(Point(Cell.Left, Cell.Bottom));
  AMenu.PopUp(MenuPosition.X, MenuPosition.Y);
End;

Procedure TForm1.AntialiasingClick(Sender: TObject);
Var
  Layer: TGfxLayer;
  Mode: TGfxAntialiasing;
Begin
  Layer := ActiveLayer;
  If Layer = Nil Then Exit;
  Mode := TGfxAntialiasing(TMenuItem(Sender).MenuIndex);
  If Layer.Antialiasing = Mode Then Exit;
  RememberDocument;
  Layer.Antialiasing := Mode;
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.SegmentTypeClick(Sender: TObject);
Var
  Segment: TGfxSegment;
  Kind: TGfxSegmentKind;
Begin
  If Not (FSelectedObject Is TGfxSegment) Then Exit;
  Segment := TGfxSegment(FSelectedObject);
  Kind := TGfxSegmentKind(TMenuItem(Sender).MenuIndex);
  If Kind = Segment.Kind Then Exit;
  If Segment.SupportsFill And ((Segment.FillKind <> gfkSolid) Or
    Not GfxSameColor(Segment.Fill.Color, GfxColor(0, 0, 0, 0))) And
    (MessageDlg('Remove fill', 'The new segment type does not support a fill. Continue?',
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Exit;
  If Kind In [gskArc, gskBezier] Then Begin
    FAssignSegmentKind := Kind;
    StartPointAssignment(Objektinspektor_Stringgrid.Row);
    Exit;
  End;
  RememberDocument;
  Segment.SetGeometry(Kind, Segment.PointAId, Segment.PointBId, GfxNoId);
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.SegmentCapClick(Sender: TObject);
Var
  Segment: TGfxSegment;
  Cap: TGfxCapKind;
  AtStart: Boolean;
Begin
  If Not (FSelectedObject Is TGfxSegment) Then Exit;
  Segment := TGfxSegment(FSelectedObject);
  Cap := TGfxCapKind(TMenuItem(Sender).MenuIndex);
  AtStart := TInspectorProperty(SegmentCapMenu.Tag) = ipStartCap;
  If (AtStart And (Segment.StartCap = Cap)) Or
    (Not AtStart And (Segment.EndCap = Cap)) Then Exit;
  RememberDocument;
  If AtStart Then
    Segment.StartCap := Cap
  Else
    Segment.EndCap := Cap;
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.RefreshDocumentPreview;
Begin
  FDocumentPixels := RenderGfxDocument(FDocument);
  UpdatePreviewBitmap;
End;

Procedure TForm1.ShowPointsChange(Sender: TObject);
Begin
  If Not ShowPoints_CheckBox.Checked Then CancelPreviewGesture;
  Preview_PaintBox.Invalidate;
End;

Function TForm1.ActiveLayer: TGfxLayer;
Begin
  Result := Nil;
  If (FDocument <> Nil) And (FDocument.ActiveLayerIndex <> GfxNoLayer) Then
    Result := FDocument.Layers[FDocument.ActiveLayerIndex];
End;

Function TForm1.PreviewBounds: TRect;
Var
  Size, X, Y: Integer;
Begin
  Size := Min(Preview_PaintBox.ClientWidth, Preview_PaintBox.ClientHeight);
  X := (Preview_PaintBox.ClientWidth - Size) Div 2;
  Y := (Preview_PaintBox.ClientHeight - Size) Div 2;
  Result := Rect(X, Y, X + Size, Y + Size);
End;

Function TForm1.PreviewPoint(Const Bounds: TRect; APoint: TGfxPoint): TPoint;
Begin
  Result := PreviewPosition(Bounds, APoint.Position);
End;

Function TForm1.PreviewPosition(Const Bounds: TRect; Const APosition: TGfxPosition): TPoint;
Begin
  Result.X := Bounds.Left + Round((APosition.X + 0.5) * (Bounds.Right - Bounds.Left - 1));
  Result.Y := Bounds.Top + Round((0.5 - APosition.Y) * (Bounds.Bottom - Bounds.Top - 1));
End;

Function IncludesPoint(Const Ids: TGfxIdArray; AId: TGfxId): Boolean;
Var
  Id: TGfxId;
Begin
  For Id In Ids Do
    If Id = AId Then Exit(True);
  Result := False;
End;

Function TForm1.PickPoint(X, Y: Integer; PreferSelected: Boolean): TGfxPoint;
Var
  Layer: TGfxLayer;
  Shape: TGfxFillObject;
  Bounds: TRect;
  P, BestPoint: TPoint;
  Candidate: TGfxPoint;
  I, Distance, BestDistance: Integer;
Begin
  Result := Nil;
  Layer := ActiveLayer;
  If Layer = Nil Then Exit;
  Shape := Nil;
  If Not PickingPoint And (FSelectedObject Is TGfxFillObject) Then
    Shape := TGfxFillObject(FSelectedObject);
  Bounds := PreviewBounds;
  BestDistance := Sqr(PointHitRadius) + 1;
  BestPoint := Point(0, 0);
  For I := 0 To Layer.PointCount - 1 Do Begin
    Candidate := Layer.Points[I];
    P := PreviewPoint(Bounds, Candidate);
    Distance := Sqr(X - P.X) + Sqr(Y - P.Y);
    If (Distance < BestDistance) Or ((Result <> Nil) And (Distance = BestDistance) And
      (((Shape <> Nil) And Shape.UsesFillPoint(Candidate.Id)) Or
      (PreferSelected And (P = BestPoint) And IncludesPoint(FSelectedPointIds, Candidate.Id) And
      Not IncludesPoint(FSelectedPointIds, Result.Id)))) Then Begin
      BestDistance := Distance;
      BestPoint := P;
      Result := Candidate;
    End;
  End;
End;

Procedure TForm1.DrawPointMarkers(Const Bounds: TRect);
Var
  Layer: TGfxLayer;
  P: TGfxPoint;
  ScreenPoint: TPoint;
  I, Radius, ColorIndex: Integer;
  MarkerColor: TColor;
  MarkerCanvas: TCanvas;

  Function ContainsPoint(AObject: TGfxObject): Boolean;
  Begin
    If (AObject Is TGfxFillObject) And TGfxFillObject(AObject).UsesFillPoint(P.Id) Then
      Exit(True);
    If AObject Is TGfxSegment Then Exit(TGfxSegment(AObject).UsesPoint(P.Id));
    If AObject Is TGfxArea Then Exit(TGfxArea(AObject).UsesPoint(P.Id));
    Result := AObject = P;
  End;

Begin
  Layer := ActiveLayer;
  If Layer = Nil Then Exit;
  MarkerCanvas := Preview_PaintBox.Canvas;
  MarkerCanvas.Brush.Style := bsSolid;
  MarkerCanvas.Pen.Style := psSolid;
  MarkerCanvas.Pen.Color := clBlack;
  For I := 0 To Layer.PointCount - 1 Do Begin
    P := Layer.Points[I];
    ScreenPoint := PreviewPoint(Bounds, P);
    Radius := 3;
    MarkerColor := clWhite;
    ColorIndex := PointColorIndex(P);
    If ContainsPoint(FHoveredObject) Or
      (FHoveringCreation And IncludesPoint(FMenuCreationPoints, P.Id)) Or
      (FHoveringAllPoints And IncludesPoint(FRectanglePointIds, P.Id)) Or
      (P = FPickedPoint) Or (P = FPickHover) Or
      (Not PickingPoint And FSelectionRectVisible And SelectionRectContains(ScreenPoint)) Then Begin
      Radius := 6;
      MarkerColor := RGBToColor(RGB(255, 137, 30));
    End
    Else If IncludesPoint(FSelectedPointIds, P.Id) Then Begin
      Radius := 6;
      MarkerColor := clHighlight;
    End
    Else If ColorIndex >= 0 Then Begin
      Radius := 6;
      MarkerColor := PointColors[ColorIndex];
    End;
    If (P = FInspectorHover) Or (P = FPickHover) Then Begin
      MarkerCanvas.Brush.Color := clWhite;
      MarkerCanvas.Ellipse(ScreenPoint.X - 10, ScreenPoint.Y - 10,
        ScreenPoint.X + 11, ScreenPoint.Y + 11);
      Radius := 6;
    End;
    MarkerCanvas.Brush.Color := MarkerColor;
    MarkerCanvas.Ellipse(ScreenPoint.X - Radius, ScreenPoint.Y - Radius,
      ScreenPoint.X + Radius + 1, ScreenPoint.Y + Radius + 1);
  End;
End;

Procedure TForm1.DrawBezierGuides(Const Bounds: TRect);
Var
  Segment: TGfxSegment;
  Pending: TPoint;
  GuideCanvas: TCanvas;

  Procedure DrawGuide(AEndpoint: TGfxPoint; Const AControl: TPoint);
  Var
    Endpoint: TPoint;
  Begin
    Endpoint := PreviewPoint(Bounds, AEndpoint);
    GuideCanvas.Pen.Color := clBlack;
    GuideCanvas.Pen.Width := 3;
    GuideCanvas.MoveTo(Endpoint.X, Endpoint.Y);
    GuideCanvas.LineTo(AControl.X, AControl.Y);
    GuideCanvas.Pen.Color := clWhite;
    GuideCanvas.Pen.Width := 1;
    GuideCanvas.MoveTo(Endpoint.X, Endpoint.Y);
    GuideCanvas.LineTo(AControl.X, AControl.Y);
  End;

Begin
  If Not (FSelectedObject Is TGfxSegment) Then Exit;
  Segment := TGfxSegment(FSelectedObject);
  If (Segment.Kind <> gskBezier) And Not FHasPendingControl Then Exit;
  GuideCanvas := Preview_PaintBox.Canvas;
  GuideCanvas.Pen.Style := psSolid;
  If FHasPendingControl Then Begin
    Pending := PreviewPosition(Bounds, FPendingControlPosition);
    DrawGuide(Segment.PointA, Pending);
    If FPendingControlId = GfxNoId Then Begin
      GuideCanvas.Pen.Color := clBlack;
      GuideCanvas.Brush.Color := clWhite;
      GuideCanvas.Ellipse(Pending.X - 4, Pending.Y - 4, Pending.X + 5, Pending.Y + 5);
    End;
  End
  Else Begin
    DrawGuide(Segment.PointA, PreviewPoint(Bounds, Segment.ControlPoint));
    DrawGuide(Segment.PointB, PreviewPoint(Bounds, Segment.ControlPoint2));
  End;
End;

Procedure TForm1.DrawPreviewBitmap(Const Bounds: TRect);
Begin
  DrawGfxPreviewBitmap(Preview_PaintBox.Canvas, Bounds, FPreview, FScaledPreview);
End;

Procedure TForm1.PreviewPaint(Sender: TObject);
Var
  Bounds: TRect;
  Pending: TPoint;
  HintText: String;
Begin
  Preview_PaintBox.Canvas.Brush.Color := clBtnFace;
  Preview_PaintBox.Canvas.FillRect(Preview_PaintBox.ClientRect);
  If (FPreview = Nil) Or FPreview.Empty Then Exit;
  Bounds := PreviewBounds;
  DrawPreviewBitmap(Bounds);
  If ShowPoints_CheckBox.Checked Then Begin
    If FPointCopyMode = pcmNone Then DrawBezierGuides(Bounds);
    DrawPointMarkers(Bounds);
  End;
  If FSelectionRectVisible And Not PickingPoint Then
    With Preview_PaintBox.Canvas Do Begin
      Brush.Style := bsClear;
      Pen.Color := clBlack;
      Pen.Style := psDot;
      Rectangle(FSelectionRect.Left, FSelectionRect.Top,
        FSelectionRect.Right + 1, FSelectionRect.Bottom + 1);
      Pen.Style := psSolid;
      Brush.Style := bsSolid;
    End;
  If PickingPoint Then Begin
    If FPointCopyMode <> pcmNone Then Begin
      If FPointCopyMode = pcmPointReflection Then
        HintText := 'Center of rotation'
      Else If Not FHasPendingControl Then
        HintText := 'First axis point'
      Else Begin
        HintText := 'Second axis point';
        Pending := PreviewPosition(Bounds, FPendingControlPosition);
        With Preview_PaintBox.Canvas Do Begin
          Brush.Style := bsClear;
          Pen.Color := clBlack;
          Ellipse(Pending.X - 6, Pending.Y - 6, Pending.X + 7, Pending.Y + 7);
          Brush.Style := bsSolid;
        End;
      End;
      If FPointCopyError <> '' Then
        HintText := FPointCopyError + ' Try again (Esc to cancel).'
      Else If FPickHover <> Nil Then
        HintText := HintText + ': choose ' + FPickHover.Name
      Else
        HintText := HintText + ': click a point or empty space (Esc to cancel)';
    End
    Else If FInsertingAreaPoint Then Begin
      HintText := 'Insert after ' + InspectorPoint(FAssignRow).Name + ': ';
      If FPickHover <> Nil Then
        HintText := HintText + FPickHover.Name
      Else
        HintText := HintText + 'click a point or empty space (Esc to cancel)';
    End
    Else If (InspectorProperty(1, FAssignRow) = ipSegmentKind) And
      (FAssignSegmentKind = gskBezier) Then Begin
      If FHasPendingControl Then
        HintText := 'Control 2: '
      Else
        HintText := 'Control 1: ';
      If FPickHover <> Nil Then
        HintText := HintText + FPickHover.Name
      Else
        HintText := HintText + 'click a point or empty space (Esc to cancel)';
    End
    Else If FPickHover <> Nil Then
      HintText := 'Choose ' + FPickHover.Name
    Else If InspectorProperty(1, FAssignRow) = ipSegmentKind Then
      HintText := 'Choose or place the arc control point (Esc to cancel)'
    Else
      HintText := 'Click a point or empty space (Esc to cancel)';
    With Preview_PaintBox.Canvas Do Begin
      Brush.Color := clInfoBk;
      Font.Color := clInfoText;
      TextOut(4, 4, HintText);
    End;
  End;
End;

Procedure TForm1.ShowSelectionMenu(ALayer: TGfxLayer; Const TargetIds: TGfxIdArray;
  Const AtPoint: TPoint; AnchorPoint: TGfxPoint; Const CreationPoints: TGfxIdArray);
Const
  CategoryNames: Array[gnPoint..gnArea] Of String = ('Point', 'Segment', 'Area');
Var
  Categories: Array[gnPoint..gnArea] Of TRadialTreeMenuItem;
  Kind: TGfxNameKind;
  Id: TGfxId;
  Target: TGfxObject;
  MenuPosition: TPoint;
  CreationItem: TRadialTreeMenuItem;
  CreationCaption: String;

  Function Category(AKind: TGfxNameKind): TRadialTreeMenuItem;
  Begin
    If Categories[AKind] = Nil Then
      Categories[AKind] := FSelectionMenu.Add(CategoryNames[AKind]);
    Result := Categories[AKind];
  End;

  Procedure AddTarget(AMenuItem: TRadialTreeMenuItem; AObject: TGfxObject);
  Begin
    AMenuItem.Tag := Length(FMenuTargets);
    SetLength(FMenuTargets, Length(FMenuTargets) + 1);
    FMenuTargets[AMenuItem.Tag] := AObject;
    AMenuItem.OnClick := @SelectionClick;
  End;

Begin
  If FSelectionMenu = Nil Then Begin
    FSelectionMenu := TRadialTreeMenu.Create(Self);
    FSelectionMenu.PopupComponent := Preview_PaintBox;
    FSelectionMenu.OnItemHover := @SelectionHover;
  End;
  FSelectionMenu.Clear;
  For Kind := gnPoint To gnArea Do
    Categories[Kind] := Nil;
  For Id In TargetIds Do Begin
    Target := ALayer.FindObject(Id);
    If Target = AnchorPoint Then Begin
      AddTarget(Category(gnPoint).Add('Select'), Target);
      With Category(gnPoint).Add('Delete') Do Begin
        Tag := Length(FMenuTargets) - 1;
        OnClick := @DeletePointClick;
      End;
      Continue;
    End;
    If Target Is TGfxPoint Then
      Kind := gnPoint
    Else If Target Is TGfxSegment Then
      Kind := gnSegment
    Else
      Kind := gnArea;
    AddTarget(Category(Kind).Add(Target.Name), Target);
  End;
  If (AnchorPoint = Nil) And (Length(FRectanglePointIds) > 1) And
    (Categories[gnPoint] <> Nil) Then
    With Categories[gnPoint].Add('All') Do Begin
      Tag := AllPointsMenuTag;
      OnClick := @SelectAllPointsClick;
    End;
  FMenuCreationPoints := CreationPoints;
  If Length(CreationPoints) >= 2 Then Begin
    If (AnchorPoint <> Nil) And (Length(CreationPoints) = 2) Then Begin
      CreationItem := Category(gnSegment).Add('New Line');
      If TGfxAreaDialog.CanChooseTwoSegmentBoundary(ALayer, CreationPoints[0],
        CreationPoints[1]) Then Begin
        With Category(gnArea).Add('New Area...') Do Begin
          Tag := TwoEdgeAreaMenuTag;
          OnClick := @CreateGeometryClick;
        End;
      End;
    End
    Else If AnchorPoint <> Nil Then
      CreationItem := Category(gnArea).Add('New Area...')
    Else Begin
      If Length(CreationPoints) = 2 Then
        CreationCaption := 'New Segment'
      Else
        CreationCaption := 'New Area...';
      CreationItem := FSelectionMenu.Add(CreationCaption);
    End;
    CreationItem.Tag := CreationMenuTag;
    CreationItem.OnClick := @CreateGeometryClick;
  End;
  MenuPosition := Preview_PaintBox.ClientToScreen(AtPoint);
  FPickedPoint := AnchorPoint;
  Preview_PaintBox.Invalidate;
  Try
    FSelectionMenu.PopUp(MenuPosition.X, MenuPosition.Y);
  Finally
    FPickedPoint := Nil;
    FHoveredObject := Nil;
    FMenuTargets := Nil;
    FMenuCreationPoints := Nil;
    FHoveringCreation := False;
    FHoveringAllPoints := False;
    Preview_PaintBox.Invalidate;
  End;
End;

Procedure TForm1.SelectionHover(Sender: TObject; Item: TMenuItem);
Begin
  FHoveredObject := Nil;
  FHoveringCreation := Assigned(Item) And
    ((Item.Tag = CreationMenuTag) Or (Item.Tag = TwoEdgeAreaMenuTag));
  FHoveringAllPoints := Assigned(Item) And (Item.Tag = AllPointsMenuTag);
  If Assigned(Item) And Not FHoveringCreation And Not FHoveringAllPoints Then
    FHoveredObject := FMenuTargets[Item.Tag];
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.SelectionClick(Sender: TObject);
Begin
  SelectObject(FMenuTargets[TMenuItem(Sender).Tag], True);
End;

Procedure TForm1.SelectAllPointsClick(Sender: TObject);
Begin
  SelectObject(Nil, True);
  FSelectedPointIds := FRectanglePointIds;
End;

Function TForm1.SelectedPoints: TGfxIdArray;
Begin
  Result := FSelectedPointIds;
  If (Length(Result) = 0) And (FSelectedObject Is TGfxPoint) Then
    Result := TGfxIdArray.Create(FSelectedObject.Id);
End;

Procedure TForm1.SetPointSelection(Const APoints: TGfxIdArray);
Begin
  SelectObject(Nil);
  FSelectedPointIds := APoints;
End;

Function ConfirmWithDefaultNo(Const ATitle, AMessage: String): Boolean;
Var
  I: Integer;
  Confirmation: TForm;
  Button: TCustomButton;
Begin
  // The GTK3 native message dialog can ignore the requested default button.
  Confirmation := CreateMessageDialog(ATitle, AMessage, mtConfirmation, [mbYes, mbNo]);
  Try
    For I := 0 To Confirmation.ComponentCount - 1 Do
      If Confirmation.Components[I] Is TCustomButton Then Begin
        Button := TCustomButton(Confirmation.Components[I]);
        Button.Default := Button.ModalResult = mrNo;
        If Button.Default Then Confirmation.ActiveControl := Button;
      End;
    Result := Confirmation.ShowModal = mrYes;
  Finally
    Confirmation.Free;
  End;
End;

Function TForm1.ConfirmPartialSelection(ALayer: TGfxLayer; Const APoints: TGfxIdArray;
  ADeleting: Boolean): Boolean;
Var
  Segments, Areas: Integer;
  Title, Consequence: String;
Begin
  ALayer.CountPartialSelection(APoints, Segments, Areas);
  If (Segments = 0) And (Areas = 0) Then Exit(True);
  If ADeleting Then Begin
    Title := 'Delete selected points';
    Consequence := 'They will also be deleted. Continue?';
  End
  Else Begin
    Title := 'Copy selected points';
    Consequence := 'They will not be copied. Continue?';
  End;
  Result := ConfirmWithDefaultNo(Title,
    Format('The selection includes only part of %d segment(s) and %d area(s).',
    [Segments, Areas]) + LineEnding + Consequence);
End;

Procedure TForm1.CopySelectionClick(Sender: TObject);
Var
  Field: TInspectorProperty;
  Points: TGfxIdArray;
  ClipboardDocument: TGfxDocument;
  Layer: TGfxLayer;
Begin
  Field := FocusedPaintProperty;
  If Field In [ipSegmentStroke, ipFill] Then Begin
    CopyInspectorColor(Field);
    Exit;
  End;
  CancelPreviewGesture;
  Layer := ActiveLayer;
  Points := SelectedPoints;
  If (Layer = Nil) Or (Length(Points) = 0) Then Exit;
  If Not ConfirmPartialSelection(Layer, Points, False) Then Exit;
  ClipboardDocument := TGfxDocument.Create;
  Try
    Layer.CopySelectionTo(ClipboardDocument.Layers[0], Points);
    FSelectionClipboard.Free;
    FSelectionClipboard := ClipboardDocument;
    ClipboardDocument := Nil;
  Finally
    ClipboardDocument.Free;
  End;
End;

Procedure TForm1.ReflectPointsClick(Sender: TObject);
Begin
  CancelPreviewGesture;
  If (ActiveLayer = Nil) Or (Length(SelectedPoints) = 0) Then Begin
    MessageDlg('Select points in the active layer first.', mtInformation, [mbOK], 0);
    Exit;
  End;
  If Not ShowPoints_CheckBox.Checked Then Begin
    MessageDlg('Enable Show Control Points to choose a point.',
      mtInformation, [mbOK], 0);
    Exit;
  End;
  If Sender = MirrorPointsMenuItem Then
    FPointCopyMode := pcmMirrorAxis
  Else
    FPointCopyMode := pcmPointReflection;
  BeginPointPicking;
End;

Procedure TForm1.PasteSelectionClick(Sender: TObject);
Var
  Field: TInspectorProperty;
  Candidate, PreviousDocument: TGfxDocument;
  Source: TGfxLayer;
  Ids, Pasted: TGfxIdArray;
  I: Integer;
Begin
  Field := FocusedPaintProperty;
  If Field In [ipSegmentStroke, ipFill] Then Begin
    PasteInspectorColor(Field);
    Exit;
  End;
  CancelPreviewGesture;
  If (ActiveLayer = Nil) Or (FSelectionClipboard = Nil) Then Exit;
  Source := FSelectionClipboard.Layers[0];
  Ids := Nil;
  SetLength(Ids, Source.PointCount);
  For I := 0 To High(Ids) Do
    Ids[I] := Source.Points[I].Id;
  Candidate := FDocument.Clone;
  Try
    Pasted := Source.CopySelectionTo(Candidate.Layers[FDocument.ActiveLayerIndex], Ids);
    FPickedPoint := Nil;
    FHoveredObject := Nil;
    PreviousDocument := FDocument;
    FDocument := Candidate;
    Candidate := Nil;
    PushUndoSnapshot(PreviousDocument);
    SetPointSelection(Pasted);
    RefreshDocumentPreview;
  Finally
    Candidate.Free;
  End;
End;

Procedure TForm1.FormulaPointsClick(Sender: TObject);
Var
  Candidate, PreviousDocument: TGfxDocument;
  Ids: TGfxIdArray;
Begin
  CancelPreviewGesture;
  If ActiveLayer = Nil Then Begin
    MessageDlg('Formula points', 'Choose a visible active layer first.', mtError, [mbOK], 0);
    Exit;
  End;
  If Not TGfxFormulaDialog.Choose(Self, FDocument, FPreview, Candidate, Ids) Then Exit;
  FPickedPoint := Nil;
  FHoveredObject := Nil;
  PreviousDocument := FDocument;
  FDocument := Candidate;
  PushUndoSnapshot(PreviousDocument);
  SetPointSelection(Ids);
  RefreshDocumentPreview;
End;

Procedure TForm1.DeleteSelectionClick(Sender: TObject);
Var
  Points: TGfxIdArray;
  Layer: TGfxLayer;
Begin
  CancelPreviewGesture;
  Layer := ActiveLayer;
  Points := SelectedPoints;
  If (Layer = Nil) Or (Length(Points) = 0) Then Exit;
  If Not ConfirmPartialSelection(Layer, Points, True) Then Exit;
  RememberDocument;
  FPickedPoint := Nil;
  FHoveredObject := Nil;
  Layer.DeleteSelection(Points);
  SetPointSelection(Nil);
  RefreshDocumentPreview;
End;

Procedure TForm1.CreateGeometryClick(Sender: TObject);
Var
  Layer: TGfxLayer;
  Boundary: TGfxBoundary;
  Stroke: TGfxStroke;
  Fill: TGfxFill;
  NewObject: TGfxObject;
  Snapshot: TGfxDocument;
Begin
  Layer := ActiveLayer;
  Boundary := Nil;
  If TMenuItem(Sender).Tag = TwoEdgeAreaMenuTag Then Begin
    If Not TGfxAreaDialog.ChooseTwoSegmentBoundary(Self, Layer,
      FMenuCreationPoints[0], FMenuCreationPoints[1], Boundary) Then Exit;
  End
  Else If Length(FMenuCreationPoints) > 2 Then Begin
    If Not TGfxAreaDialog.ChooseBoundary(Self, Layer, FMenuCreationPoints,
      Boundary) Then Exit;
  End;

  Snapshot := FDocument.Clone;
  Try
    If Length(Boundary) > 0 Then Begin
      Fill.Color := GfxColor(80, 155, 225, 160);
      NewObject := Layer.AddArea(Boundary, Fill);
    End
    Else Begin
      Stroke.Width := 2 / FDocument.ImageSize;
      Stroke.Color := GfxColor(35, 75, 120, 255);
      NewObject := Layer.AddLine(FMenuCreationPoints[0], FMenuCreationPoints[1], Stroke);
    End;
    PushUndoSnapshot(Snapshot);
  Finally
    Snapshot.Free;
  End;
  SelectObject(NewObject);
  RefreshDocumentPreview;
End;

Procedure TForm1.DeletePointClick(Sender: TObject);
Var
  P: TGfxPoint;
  Layer: TGfxLayer;
  SelectedId: TGfxId;
  Segments, Areas: TGfxIdArray;
Begin
  P := TGfxPoint(FMenuTargets[TMenuItem(Sender).Tag]);
  Layer := P.Layer;
  Segments := Layer.IncidentSegments(P.Id);
  Areas := Layer.IncidentAreas(P.Id);
  If ((Length(Segments) > 0) Or (Length(Areas) > 0)) And
    Not ConfirmWithDefaultNo('Delete point', Format(
    'Delete "%s" and the %d segment(s) and %d area(s) that use it?',
    [P.Name, Length(Segments), Length(Areas)])) Then Exit;

  SelectedId := GfxNoId;
  If FSelectedObject <> Nil Then SelectedId := FSelectedObject.Id;
  RememberDocument;
  FPickedPoint := Nil;
  FHoveredObject := Nil;
  Layer.DeletePoint(P.Id);
  SelectObject(Layer.FindObject(SelectedId));
  RefreshDocumentPreview;
End;

Procedure TForm1.SelectObject(AObject: TGfxObject; KeepRectanglePoints: Boolean);
Begin
  CancelPointAssignment;
  If Not KeepRectanglePoints Then FRectanglePointIds := Nil;
  FSelectedPointIds := Nil;
  FSelectedObject := AObject;
  UpdateObjectInspector;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.PreviewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  P: TGfxPoint;
  Area: TGfxArea;
  Layer: TGfxLayer;
  CreationPoints, Targets, Points: TGfxIdArray;
  I, SelectedIndex: Integer;
  ExtendingSelection: Boolean;
Begin
  If Button = mbRight Then Begin
    If (FDragPoint <> Nil) Or FSelectingRect Or PickingPoint Then
      CancelPreviewGesture
    Else Begin
      P := Nil;
      If ShowPoints_CheckBox.Checked Then P := PickPoint(X, Y);
      If P = Nil Then
        SelectObject(Nil)
      Else Begin
        Layer := P.Layer;
        CreationPoints := Nil;
        If (Length(FSelectedPointIds) >= 2) And
          IncludesPoint(FSelectedPointIds, P.Id) Then Begin
          CreationPoints := FSelectedPointIds;
          Targets := Layer.SelectionCandidates(CreationPoints, False);
        End
        Else Begin
          If (Length(FRectanglePointIds) = 2) And
            IncludesPoint(FRectanglePointIds, P.Id) Then
            CreationPoints := FRectanglePointIds;
          Targets := Concat(TGfxIdArray.Create(P.Id), Layer.IncidentSegments(P.Id),
            Layer.IncidentAreas(P.Id));
        End;
        ShowSelectionMenu(Layer, Targets, PreviewPoint(PreviewBounds, P), P,
          CreationPoints);
      End;
    End;
    Exit;
  End;
  If (Button <> mbLeft) Or Not ShowPoints_CheckBox.Checked Or (ActiveLayer = Nil) Then Exit;
  ExtendingSelection := (ssCtrl In Shift) Or (ssShift In Shift);
  P := PickPoint(X, Y, Not ExtendingSelection And Not PickingPoint);
  If ExtendingSelection And Not PickingPoint Then Begin
    If P <> Nil Then Begin
      Points := SelectedPoints;
      SelectedIndex := 0;
      While (SelectedIndex < Length(Points)) And (Points[SelectedIndex] <> P.Id) Do
        Inc(SelectedIndex);
      If SelectedIndex = Length(Points) Then
        Points := Concat(Points, TGfxIdArray.Create(P.Id))
      Else If ssCtrl In Shift Then
        System.Delete(Points, SelectedIndex, 1);
      SetPointSelection(Points);
    End;
    // Only Shift drags a frame that adds points; Ctrl remains a toggle click.
    If ssCtrl In Shift Then Exit;
    FAddingRect := True;
    FSelectingRect := True;
    FDragMouse := Point(X, Y);
    SetCaptureControl(Preview_PaintBox);
    Exit;
  End;
  If (P <> Nil) And Not PickingPoint Then Begin
    If IncludesPoint(FSelectedPointIds, P.Id) Then Begin
      SetLength(FDraggedPoints, Length(FSelectedPointIds));
      For I := 0 To High(FDraggedPoints) Do
        FDraggedPoints[I].Point := P.Layer.RequirePoint(FSelectedPointIds[I]);
    End
    Else Begin
      FRectanglePointIds := Nil;
      If FSelectedObject Is TGfxArea Then Begin
        Area := TGfxArea(FSelectedObject);
        If Area.UsesPoint(P.Id) Or Area.UsesFillPoint(P.Id) Then
          FDragObject := Area;
      End
      Else If (FSelectedObject Is TGfxSegment) And
        (TGfxSegment(FSelectedObject).UsesPoint(P.Id) Or
        TGfxSegment(FSelectedObject).UsesFillPoint(P.Id)) Then
        FDragObject := FSelectedObject;
      If (P <> FSelectedObject) And Not
        ((FSelectedObject Is TGfxSegment) And
        (TGfxSegment(FSelectedObject).Kind = gskBezier) And
        TGfxSegment(FSelectedObject).UsesPoint(P.Id)) Then
        SelectObject(P);
      SetLength(FDraggedPoints, 1);
      FDraggedPoints[0].Point := P;
    End;
    For I := 0 To High(FDraggedPoints) Do
      FDraggedPoints[I].Origin := FDraggedPoints[I].Point.Position;
    FDragPoint := P;
  End
  Else
    FSelectingRect := True;
  FDragMouse := Point(X, Y);
  SetCaptureControl(Preview_PaintBox);
End;

Procedure TForm1.MoveDragPoint(X, Y: Integer);
Var
  DeltaX, DeltaY, Span: Integer;
  Bounds: TRect;
  NewPosition, Offset: TGfxPosition;
  Dragged: TDraggedPoint;
  MinX, MinY, MaxX, MaxY: Double;
  PointsMoved: Boolean;
Begin
  DeltaX := X - FDragMouse.X;
  DeltaY := Y - FDragMouse.Y;
  Bounds := PreviewBounds;
  Span := Bounds.Right - Bounds.Left - 1;
  If Span <= 0 Then Exit;
  If FDragSnapshot = Nil Then Begin
    If Sqr(Double(DeltaX)) + Sqr(Double(DeltaY)) < Sqr(PreviewDragThreshold) Then Exit;
    FDragSnapshot := FDocument.Clone;
  End;
  MinX := -1;
  MinY := -1;
  MaxX := 1;
  MaxY := 1;
  For Dragged In FDraggedPoints Do Begin
    MinX := Max(MinX, -0.5 - Dragged.Origin.X);
    MinY := Max(MinY, -0.5 - Dragged.Origin.Y);
    MaxX := Min(MaxX, 0.5 - Dragged.Origin.X);
    MaxY := Min(MaxY, 0.5 - Dragged.Origin.Y);
  End;
  Offset := GfxPosition(EnsureRange(DeltaX / Span, MinX, MaxX),
    EnsureRange(-DeltaY / Span, MinY, MaxY));
  PointsMoved := False;
  For Dragged In FDraggedPoints Do Begin
    NewPosition := GfxClampPosition(GfxPosition(Dragged.Origin.X + Offset.X,
      Dragged.Origin.Y + Offset.Y));
    If (NewPosition.X = Dragged.Point.Position.X) And
      (NewPosition.Y = Dragged.Point.Position.Y) Then Continue;
    Dragged.Point.Position := NewPosition;
    PointsMoved := True;
  End;
  If PointsMoved Then Begin
    UpdateObjectInspector;
    RefreshDocumentPreview;
  End;
End;

Procedure TForm1.FinishPointDrag(Commit: Boolean);
Var
  P: TGfxPoint;
  ObjectToRestore: TGfxObject;
  Dragged: TDraggedPoint;
  PointsMoved: Boolean;
Begin
  If FDragPoint = Nil Then Exit;
  P := FDragPoint;
  FDragPoint := Nil;
  ObjectToRestore := FDragObject;
  FDragObject := Nil;
  If Commit And (FDragSnapshot = Nil) Then ObjectToRestore := Nil;
  If GetCaptureControl = Preview_PaintBox Then SetCaptureControl(Nil);
  Try
    If FDragSnapshot = Nil Then Begin
      If Commit And (Length(FSelectedPointIds) = 0) And (P <> FSelectedObject) Then
        SelectObject(P);
      Exit;
    End;
    PointsMoved := False;
    For Dragged In FDraggedPoints Do
      If (Dragged.Point.Position.X <> Dragged.Origin.X) Or
        (Dragged.Point.Position.Y <> Dragged.Origin.Y) Then Begin
        PointsMoved := True;
        If Not Commit Then Dragged.Point.Position := Dragged.Origin;
      End;
    If Not PointsMoved Then Exit;
    If Commit Then
      PushUndoSnapshot(FDragSnapshot)
    Else Begin
      If ObjectToRestore = Nil Then UpdateObjectInspector;
      RefreshDocumentPreview;
    End;
  Finally
    FDraggedPoints := Nil;
    FreeAndNil(FDragSnapshot);
    If ObjectToRestore <> Nil Then SelectObject(ObjectToRestore);
  End;
End;

Function TForm1.SelectionRectContains(Const P: TPoint): Boolean;
Begin
  Result := (P.X >= FSelectionRect.Left) And (P.X <= FSelectionRect.Right) And
    (P.Y >= FSelectionRect.Top) And (P.Y <= FSelectionRect.Bottom);
End;

Procedure TForm1.MoveSelectionRect(X, Y: Integer);
Begin
  If Not FSelectionRectVisible And
    (Sqr(Double(X - FDragMouse.X)) + Sqr(Double(Y - FDragMouse.Y)) <
    Sqr(PreviewDragThreshold)) Then Exit;
  FSelectionRectVisible := True;
  FSelectionRect := Rect(Min(FDragMouse.X, X), Min(FDragMouse.Y, Y),
    Max(FDragMouse.X, X), Max(FDragMouse.Y, Y));
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.FinishRectangleSelection(Commit: Boolean);
Var
  Layer: TGfxLayer;
  Bounds: TRect;
  PointIds, Candidates, Selected: TGfxIdArray;
  I, Count: Integer;
  WasVisible, OfferCreation, Adding: Boolean;
Begin
  If Not FSelectingRect Then Exit;
  FSelectingRect := False;
  Adding := FAddingRect;
  FAddingRect := False;
  WasVisible := FSelectionRectVisible;
  FSelectionRectVisible := False;
  If GetCaptureControl = Preview_PaintBox Then SetCaptureControl(Nil);
  If Not WasVisible Then Exit;
  Preview_PaintBox.Invalidate;
  If Not Commit Then Exit;

  Layer := ActiveLayer;
  If Layer = Nil Then Exit;
  Bounds := PreviewBounds;
  PointIds := Nil;
  SetLength(PointIds, Layer.PointCount);
  Count := 0;
  For I := 0 To Layer.PointCount - 1 Do
    If SelectionRectContains(PreviewPoint(Bounds, Layer.Points[I])) Then Begin
      PointIds[Count] := Layer.Points[I].Id;
      Inc(Count);
    End;
  SetLength(PointIds, Count);
  If Adding Then Begin
    If Count = 0 Then Exit;
    Selected := SelectedPoints;
    For I := 0 To Count - 1 Do
      If Not IncludesPoint(Selected, PointIds[I]) Then
        Selected := Concat(Selected, TGfxIdArray.Create(PointIds[I]));
    SetPointSelection(Selected);
    Exit;
  End;
  FRectanglePointIds := PointIds;
  OfferCreation := (Count >= 3) Or
    ((Count = 2) And Not Layer.HasOpenSegmentBetween(PointIds[0], PointIds[1]));
  Candidates := Layer.SelectionCandidates(PointIds, Not OfferCreation);
  If OfferCreation Then Begin
    ShowSelectionMenu(Layer, Candidates, FSelectionRect.CenterPoint, Nil, PointIds);
    Exit;
  End;
  Case Length(Candidates) Of
    0: Exit;
    1: SelectObject(Layer.FindObject(Candidates[0]), True);
  Else
    ShowSelectionMenu(Layer, Candidates, FSelectionRect.CenterPoint);
  End;
End;

Procedure TForm1.CancelPreviewGesture;
Begin
  FinishPointDrag(False);
  FinishRectangleSelection(False);
  CancelPointAssignment;
End;

Procedure TForm1.PreviewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
Begin
  If ssLeft In Shift Then Begin
    If FSelectingRect Then
      MoveSelectionRect(X, Y)
    Else If FDragPoint <> Nil Then
      MoveDragPoint(X, Y);
  End
  Else Begin
    FinishPointDrag(False);
    FinishRectangleSelection(False);
  End;
End;

Procedure TForm1.PointPickTimer(Sender: TObject);
Var
  CursorPoint: TPoint;
  P: TGfxPoint;
Begin
  // GTK3 can miss uncaptured motion over the paint box.
  CursorPoint := Preview_PaintBox.ScreenToClient(Mouse.CursorPos);
  P := Nil;
  If PtInRect(Preview_PaintBox.ClientRect, CursorPoint) Then
    P := PickPoint(CursorPoint.X, CursorPoint.Y);
  If P = FPickHover Then Exit;
  FPickHover := P;
  Preview_PaintBox.Invalidate;
End;

Procedure TForm1.PreviewMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  PlainClick: Boolean;
Begin
  If Button <> mbLeft Then Exit;
  If FSelectingRect Then Begin
    MoveSelectionRect(X, Y);
    If FSelectionRectVisible Then
      FinishRectangleSelection(Not PickingPoint)
    Else Begin
      // A Shift-click that never became a frame must not place a point.
      PlainClick := Not FAddingRect;
      FinishRectangleSelection(False);
      If PlainClick And (PickingPoint Or (PickPoint(X, Y) = Nil)) Then
        ApplyPointClick(X, Y);
    End;
  End
  Else If FDragPoint <> Nil Then Begin
    MoveDragPoint(X, Y);
    FinishPointDrag(True);
  End;
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Begin
  RestoreDocumentHistory(True);
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  CancelPreviewGesture;
  Form3.ShowPrototype(FDocument, BackGround_ComboBox.ItemIndex, @ApplyAnimationDraft);
End;

Procedure TForm1.ApplyAnimationDraft(Const ADraft: TGfxAnimationDraft; ASaveAs: Boolean);
Begin
  If Not SameAnimationDraft(ADraft, FDocument.AnimationDraft) Then Begin
    RememberDocument;
    FDocument.AnimationDraft := ADraft;
  End;
  If ASaveAs Then MenuItem6Click(Self);
End;

Procedure TForm1.MarkDocumentSaved(Const AFileName: String);
Begin
  FSavedDocumentJSON := FDocument.ToJSON;
  FDocumentFileName := AFileName;
  UpdateCaption(False);
End;

Procedure TForm1.UpdateCaption(AChanged: Boolean);
Var
  Title: String;
Begin
  Title := Defcaption;
  If FDocumentFileName <> '' Then
    Title := ExtractFileName(FDocumentFileName) + ' - ' + Defcaption;
  If AChanged Then Title := '*' + Title;
  Caption := Title;
End;

Function TForm1.HasUnsavedChanges: Boolean;
Begin
  Result := (FDocument <> Nil) And (FDocument.ToJSON <> FSavedDocumentJSON);
End;

Function TForm1.ConfirmDiscardChanges: Boolean;
Begin
  CancelPreviewGesture;
  Result := Not HasUnsavedChanges Or
    (MessageDlg('Discard unsaved changes?', mtConfirmation, [mbYes, mbNo], 0) = mrYes);
End;

Procedure TForm1.ReplaceDocument(Var ADocument: TGfxDocument; Const AFileName: String);
Var
  Pixels: TGfxPixels;
Begin
  Pixels := RenderGfxDocument(ADocument);
  FSelectedObject := Nil;
  FRectanglePointIds := Nil;
  FSelectedPointIds := Nil;
  FDocument.Free;
  FDocument := ADocument;
  ADocument := Nil;
  FDocumentPixels := Pixels;
  ClearSnapshots(FUndo);
  ClearSnapshots(FRedo);
  MarkDocumentSaved(AFileName);
  UpdateHistoryActions;
  UpdateLayerGrid(FDocument.ActiveLayerIndex);
  UpdateObjectInspector;
  UpdatePreviewBitmap;
End;

Function TForm1.CurrentDocument: TGfxDocument;
Begin
  Result := FDocument;
End;

Procedure TForm1.CurrentSelection(Out ALayer: TGfxLayer; Out AShape: TGfxObject;
  Out APointIds: TGfxIdArray);
Begin
  ALayer := ActiveLayer;
  AShape := Nil;
  APointIds := Nil;
  If ALayer = Nil Then Exit;
  APointIds := SelectedPoints;
  If Not (FSelectedObject Is TGfxPoint) Then AShape := FSelectedObject;
End;

Function TForm1.BeginDocumentChange(Out ARefusal: String): Boolean;
Begin
  ARefusal := '';
  // Dialogs and the selection menu keep references into the current document.
  Result := Application.ModalLevel = 0;
  If Result Then
    CancelPreviewGesture
  Else
    ARefusal := 'GFX Creator is showing a dialog or menu. Ask the user to close it and try again.';
End;

Function TForm1.BeginAnimationChange(Out ARefusal: String): Boolean;
Begin
  If (Application.ModalLevel <> 1) Or Not Form3.Visible Then
    Exit(BeginDocumentChange(ARefusal));
  Result := Not Form3.HasPendingDraft;
  If Result Then
    ARefusal := ''
  Else
    ARefusal := 'The Animation Editor has pending edits. Wait for the preview, read the current draft, and try again.';
End;

Procedure TForm1.ApplyAnimationEdit(Const ADraft: TGfxAnimationDraft);
Begin
  ApplyAnimationDraft(ADraft, False);
  If Form3.Visible Then Form3.ShowExternalDraft(ADraft);
End;

Procedure TForm1.ApplyDocumentEdit(Var ADocument: TGfxDocument);
Var
  PreviousDocument: TGfxDocument;
  SelectedId: TGfxId;
  Layer: TGfxLayer;
Begin
  SelectedId := GfxNoId;
  If FSelectedObject <> Nil Then SelectedId := FSelectedObject.Id;
  FPickedPoint := Nil;
  FHoveredObject := Nil;
  PreviousDocument := FDocument;
  FDocument := ADocument;
  ADocument := Nil;
  PushUndoSnapshot(PreviousDocument);
  // Ids stay valid in the edited copy, object references do not.
  FRectanglePointIds := Nil;
  FSelectedPointIds := Nil;
  FSelectedObject := Nil;
  Layer := ActiveLayer;
  If Layer <> Nil Then FSelectedObject := Layer.FindObject(SelectedId);
  UpdateLayerGrid(FDocument.ActiveLayerIndex);
  UpdateObjectInspector;
  RefreshDocumentPreview;
End;

Procedure TForm1.NewDocument;
Var
  Document: TGfxDocument;
Begin
  Document := TGfxDocument.Create;
  Try
    ReplaceDocument(Document, '');
  Finally
    Document.Free;
  End;
End;

Procedure TForm1.OpenDocument(Var ADocument: TGfxDocument);
Begin
  ReplaceDocument(ADocument, '');
End;

Procedure TForm1.SetActiveLayer(AIndex: Integer);
Begin
  If AIndex = FDocument.ActiveLayerIndex Then Exit;
  FDocument.ActiveLayerIndex := AIndex;
  SelectObject(Nil);
  UpdateLayerGrid(AIndex);
End;

Function TForm1.RestoreDocumentHistory(ARedo: Boolean): Boolean;
Begin
  If ARedo Then
    Result := RestoreSnapshot(FRedo, FUndo)
  Else
    Result := RestoreSnapshot(FUndo, FRedo);
End;

Procedure TForm1.SaveDocument(Const AFileName: String);
Begin
  CancelPreviewGesture;
  Try
    FDocument.SaveToFile(AFileName);
    MarkDocumentSaved(AFileName);
  Except
    On E: EGfxModelError Do MessageDlg('Save failed', E.Message, mtError, [mbOK], 0);
    On E: EStreamError Do MessageDlg('Save failed', E.Message, mtError, [mbOK], 0);
    On E: EInOutError Do MessageDlg('Save failed', E.Message, mtError, [mbOK], 0);
    On E: EOSError Do MessageDlg('Save failed', E.Message, mtError, [mbOK], 0);
  End;
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  If ConfirmDiscardChanges Then NewDocument;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  If FDocumentFileName = '' Then
    MenuItem6Click(Sender)
  Else
    SaveDocument(FDocumentFileName);
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Var
  FileName: String;
Begin
  DocumentSaveDialog.FileName := FDocumentFileName;
  If Not DocumentSaveDialog.Execute Then Exit;
  FileName := DocumentSaveDialog.FileName;
  If ExtractFileExt(FileName) = '' Then FileName := FileName + '.gfx';
  If FileExists(FileName) And
    (MessageDlg('Replace the existing file?' + LineEnding + FileName,
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Exit;
  SaveDocument(FileName);
End;

Procedure TForm1.MenuItem7Click(Sender: TObject);
Begin
  DocumentOpenDialog.FileName := FDocumentFileName;
  If DocumentOpenDialog.Execute Then
    LoadProject(DocumentOpenDialog.FileName);
End;

Procedure TForm1.LoadProject(Const AFileName: String);
Var
  Document: TGfxDocument;
Begin
  If Not ConfirmDiscardChanges Then Exit;
  Try
    Document := TGfxDocument.LoadFromFile(AFileName);
    Try
      ReplaceDocument(Document, AFileName);
    Finally
      Document.Free;
    End;
  Except
    On E: EGfxModelError Do MessageDlg('Load failed', E.Message, mtError, [mbOK], 0);
    On E: EStreamError Do MessageDlg('Load failed', E.Message, mtError, [mbOK], 0);
    On E: EInOutError Do MessageDlg('Load failed', E.Message, mtError, [mbOK], 0);
    On E: EOSError Do MessageDlg('Load failed', E.Message, mtError, [mbOK], 0);
  End;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Var
  FileName: String;
Begin
  If (Export_SaveDialog.FileName = '') And (FDocumentFileName <> '') Then
    Export_SaveDialog.FileName := ChangeFileExt(FDocumentFileName, '.png');
  If Not Export_SaveDialog.Execute Then Exit;
  FileName := Export_SaveDialog.FileName;
  If ExtractFileExt(FileName) = '' Then Begin
    If Export_SaveDialog.FilterIndex = 2 Then
      FileName := FileName + '.bmp'
    Else
      FileName := FileName + '.png';
  End;
  If FileExists(FileName) And
    (MessageDlg('Replace the existing file?' + LineEnding + FileName,
    mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Exit;
  Try
    ExportGfxImage(FileName, FDocument.ImageSize, FDocumentPixels);
  Except
    On E: EGfxModelError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
    On E: EStreamError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
    On E: EInOutError Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
    On E: FPImageException Do MessageDlg('Export failed', E.Message, mtError, [mbOK], 0);
  End;
End;

End.

