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

unit ugfxmodel;

{$mode objfpc}{$H+}

interface

uses
  ugfxtypes;

type
  TGfxDocument = class;
  TGfxLayer = class;

  // Instances belong to their layer; create them through the layer's Add methods.
  TGfxObject = class
  private
    FLayer: TGfxLayer;
    FId: TGfxId;
    FName: String;
    procedure SetName(const AValue: String);
    constructor Create(ALayer: TGfxLayer; AId: TGfxId; const AName: String);
  public
    property Layer: TGfxLayer read FLayer;
    property Id: TGfxId read FId;
    property Name: String read FName write SetName;
  end;

  TGfxPoint = class(TGfxObject)
  private
    FPosition: TGfxPosition;
    procedure SetPosition(const AValue: TGfxPosition);
  public
    property Position: TGfxPosition read FPosition write SetPosition;
  end;

  TGfxSegment = class(TGfxObject)
  private
    FKind: TGfxSegmentKind;
    FPointAId, FPointBId, FControlPointId, FControlPoint2Id: TGfxId;
    FStroke: TGfxStroke;
    FStrokeGradient: TGfxGradient;
    FWave: TGfxWave;
    function GetPointA: TGfxPoint;
    function GetPointB: TGfxPoint;
    function GetControlPoint: TGfxPoint;
    function GetControlPoint2: TGfxPoint;
    procedure SetStroke(const AValue: TGfxStroke);
    function GetStrokeGradient: TGfxGradient;
    procedure SetStrokeGradient(const AValue: TGfxGradient);
    procedure SetWave(const AValue: TGfxWave);
  public
    function UsesPoint(AId: TGfxId): Boolean;
    procedure SetPoints(APointA, APointB, AControlPoint: TGfxId;
      AControlPoint2: TGfxId = GfxNoId);
    procedure SetGeometry(AKind: TGfxSegmentKind; APointA, APointB,
      AControlPoint: TGfxId; AControlPoint2: TGfxId = GfxNoId);
    property Kind: TGfxSegmentKind read FKind;
    // For circles, A is the center and B is the radius point.
    property PointAId: TGfxId read FPointAId;
    property PointBId: TGfxId read FPointBId;
    property ControlPointId: TGfxId read FControlPointId;
    property ControlPoint2Id: TGfxId read FControlPoint2Id;
    property PointA: TGfxPoint read GetPointA;
    property PointB: TGfxPoint read GetPointB;
    property ControlPoint: TGfxPoint read GetControlPoint;
    property ControlPoint2: TGfxPoint read GetControlPoint2;
    property Stroke: TGfxStroke read FStroke write SetStroke;
    property StrokeGradient: TGfxGradient read GetStrokeGradient write SetStrokeGradient;
    property Wave: TGfxWave read FWave write SetWave;
  end;

  TGfxArea = class(TGfxObject)
  private
    FBoundary: TGfxBoundary;
    FFill: TGfxFill;
    FFillKind: TGfxFillKind;
    FFillGradient: TGfxGradient;
    FFillStartId, FFillEndId: TGfxId;
    function GetBoundaryCount: Integer;
    function GetBoundary(AIndex: Integer): TGfxBoundaryEdge;
    function RequireContourPointIndex(AId: TGfxId): Integer;
    function GetFillGradient: TGfxGradient;
  public
    procedure Reverse;
    procedure ReplacePoint(AOldId, ANewId: TGfxId);
    function CanEditContourPoints: Boolean;
    procedure InsertPointAfter(AAfterId, ANewId: TGfxId);
    procedure RemoveContourPoint(AId: TGfxId);
    function UsesPoint(AId: TGfxId; AIncludeLinkedControls: Boolean = True): Boolean;
    function PointIds(AIncludeLinkedControls: Boolean = True): TGfxIdArray;
    function BoundarySegment(AIndex: Integer): TGfxSegment;
    procedure SetGradientFill(AKind: TGfxFillKind; AStartId, AEndId: TGfxId;
      const AStops: TGfxGradient);
    procedure ClearFillGradient;
    property BoundaryCount: Integer read GetBoundaryCount;
    property Boundary[AIndex: Integer]: TGfxBoundaryEdge read GetBoundary;
    property Fill: TGfxFill read FFill write FFill;
    property FillKind: TGfxFillKind read FFillKind;
    property FillGradient: TGfxGradient read GetFillGradient;
    property FillStartId: TGfxId read FFillStartId;
    property FillEndId: TGfxId read FFillEndId;
  end;

  // Layers belong to the document. List indices are bottom-to-top render order.
  TGfxLayer = class
  private
    FDocument: TGfxDocument;
    FName: String;
    FVisible: Boolean;
    FAntialiasing: TGfxAntialiasing;
    FPoints: array of TGfxPoint;
    FSegments: array of TGfxSegment;
    FAreas: array of TGfxArea;
    constructor Create(ADocument: TGfxDocument; const AName: String);
    function CloneFor(ADocument: TGfxDocument): TGfxLayer;
    procedure SetName(const AValue: String);
    procedure SetVisible(AValue: Boolean);
    function GetPointCount: Integer;
    function GetSegmentCount: Integer;
    function GetAreaCount: Integer;
    function GetPoint(AIndex: Integer): TGfxPoint;
    function GetSegment(AIndex: Integer): TGfxSegment;
    function GetArea(AIndex: Integer): TGfxArea;
    procedure CheckName(const AName: String; AExcept: TGfxObject);
    function AddSegment(AKind: TGfxSegmentKind;
      APointA, APointB, AControlPoint, AControlPoint2: TGfxId; const AStroke: TGfxStroke;
      const AName: String): TGfxSegment;
    procedure CheckGeometryPoints(AKind: TGfxSegmentKind;
      APointA, APointB, AControlPoint: TGfxId; AControlPoint2: TGfxId = GfxNoId);
    procedure CheckBoundary(const ABoundary: array of TGfxBoundaryEdge);
  public
    destructor Destroy; override;
    // An omitted/empty creation name requests a generated name; renaming to empty is invalid.
    function AddPoint(const APosition: TGfxPosition;
      const AName: String = ''): TGfxPoint;
    procedure DeletePoint(AId: TGfxId);
    function AddLine(APointA, APointB: TGfxId; const AStroke: TGfxStroke;
      const AName: String = ''): TGfxSegment;
    function AddArc(APointA, APointB, AControlPoint: TGfxId;
      const AStroke: TGfxStroke; const AName: String = ''): TGfxSegment;
    function AddCircle(ACenter, ARadiusPoint: TGfxId; const AStroke: TGfxStroke;
      const AName: String = ''): TGfxSegment;
    function AddArea(const ABoundary: array of TGfxBoundaryEdge;
      const AFill: TGfxFill; const AName: String = ''): TGfxArea;
    function AddBezier(APointA, APointB, AControlPoint, AControlPoint2: TGfxId;
      const AStroke: TGfxStroke; const AName: String = ''): TGfxSegment;
    function HasOpenSegmentBetween(APointA, APointB: TGfxId): Boolean;
    function OpenSegmentsBetween(APointA, APointB: TGfxId): TGfxIdArray;
    function TwoSegmentBoundary(AFirstId, ASecondId: TGfxId): TGfxBoundary;
    function PolygonBoundary(const APointIds: array of TGfxId;
      ALinkSegments: Boolean = False): TGfxBoundary;
    function FindObject(AId: TGfxId): TGfxObject;
    function FindObjectByName(const AName: String): TGfxObject;
    function RequirePoint(AId: TGfxId): TGfxPoint;
    function RequireSegment(AId: TGfxId): TGfxSegment;
    function IncidentSegments(APointId: TGfxId): TGfxIdArray;
    function IncidentAreas(APointId: TGfxId): TGfxIdArray;
    function SelectionCandidates(const APointIds: array of TGfxId;
      APreferExact: Boolean = True): TGfxIdArray;
    property Document: TGfxDocument read FDocument;
    property Name: String read FName write SetName;
    property Visible: Boolean read FVisible write SetVisible;
    property Antialiasing: TGfxAntialiasing read FAntialiasing write FAntialiasing;
    property PointCount: Integer read GetPointCount;
    property SegmentCount: Integer read GetSegmentCount;
    property AreaCount: Integer read GetAreaCount;
    property Points[AIndex: Integer]: TGfxPoint read GetPoint;
    property Segments[AIndex: Integer]: TGfxSegment read GetSegment;
    property Areas[AIndex: Integer]: TGfxArea read GetArea;
  end;

  TGfxDocument = class
  private
    FImageSize: Integer;
    FNextId: TGfxId;
    FNameCounters: array[TGfxNameKind] of Int64;
    FLayers: array of TGfxLayer;
    FActiveLayerIndex: Integer;
    FReferences: array of TGfxReference;
    constructor CreateEmpty;
    function AllocateId: TGfxId;
    function PrepareName(AKind: TGfxNameKind; ALayer: TGfxLayer;
      const AName: String): String;
    procedure CheckLayerName(const AName: String; AExcept: TGfxLayer);
    function IndexOfLayer(ALayer: TGfxLayer): Integer;
    function VisibleNeighbor(AIndex: Integer): Integer;
    procedure SetImageSize(AValue: Integer);
    procedure SetActiveLayerIndex(AValue: Integer);
    function GetLayerCount: Integer;
    function GetLayer(AIndex: Integer): TGfxLayer;
    function GetNameCounter(AKind: TGfxNameKind): Int64;
    function GetReferenceCount: Integer;
    function GetReference(AIndex: Integer): TGfxReference;
  public
    constructor Create;
    destructor Destroy; override;
    function ToJSON: String;
    // Returns a new document owned by the caller, or raises without returning data.
    class function FromJSON(const AJSON: String): TGfxDocument; static;
    procedure SaveToFile(const AFileName: String);
    class function LoadFromFile(const AFileName: String): TGfxDocument; static;
    // Deep data copy, not a history operation. History must preserve live active-layer state.
    function Clone: TGfxDocument;
    function ScaleGeometry(AFactor: Double): Boolean;
    function RotateGeometry(ADegrees: Double): Boolean;
    function InsertLayer(AIndex: Integer; const AName: String = ''): TGfxLayer;
    procedure DeleteLayer(AIndex: Integer);
    procedure MoveLayer(AFromIndex, AToIndex: Integer);
    function FindLayerByName(const AName: String): TGfxLayer;
    function ResolvePath(const APath: String): TGfxReference;
    // Only references stored in this document are remapped by layer operations.
    function AddReference(const APath: String): Integer;
    function FindReferenceTarget(AIndex: Integer): TGfxObject;
    function ReferencePath(AIndex: Integer): String;
    property ImageSize: Integer read FImageSize write SetImageSize;
    property NextId: TGfxId read FNextId;
    // Each counter holds the next candidate suffix, including after deletions.
    property NameCounters[AKind: TGfxNameKind]: Int64 read GetNameCounter;
    property ActiveLayerIndex: Integer read FActiveLayerIndex write SetActiveLayerIndex;
    property LayerCount: Integer read GetLayerCount;
    property Layers[AIndex: Integer]: TGfxLayer read GetLayer;
    property ReferenceCount: Integer read GetReferenceCount;
    property References[AIndex: Integer]: TGfxReference read GetReference;
  end;

implementation

uses
  Classes, SysUtils, Math, uJSON, ugfxnames, uvectormath
  {$IFDEF Windows}, Windows{$ENDIF};

{$I ugfxdocumentjson.inc}

procedure CheckIndex(AIndex, ACount: Integer);
begin
  if (AIndex < 0) or (AIndex >= ACount) then
    raise EGfxModelError.CreateFmt('Index %d is outside a list of %d items.',
      [AIndex, ACount]);
end;

procedure AppendId(var AIds: TGfxIdArray; AId: TGfxId);
begin
  SetLength(AIds, Length(AIds) + 1);
  AIds[High(AIds)] := AId;
end;

procedure AppendUniqueId(var AIds: TGfxIdArray; AId: TGfxId);
var
  I: Integer;
begin
  for I := 0 to High(AIds) do
    if AIds[I] = AId then Exit;
  AppendId(AIds, AId);
end;

procedure AppendGeometryPointIds(var AIds: TGfxIdArray; AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId);
begin
  AppendUniqueId(AIds, APointA);
  AppendUniqueId(AIds, APointB);
  if AKind in [gskArc, gskBezier] then AppendUniqueId(AIds, AControlPoint);
  if AKind = gskBezier then AppendUniqueId(AIds, AControlPoint2);
end;

function MovedIndex(AIndex, AFrom, ATo: Integer): Integer;
begin
  Result := AIndex;
  if AIndex = AFrom then
    Result := ATo
  else if (AFrom < ATo) and (AIndex > AFrom) and (AIndex <= ATo) then
    Dec(Result)
  else if (ATo < AFrom) and (AIndex >= ATo) and (AIndex < AFrom) then
    Inc(Result);
end;

constructor TGfxObject.Create(ALayer: TGfxLayer; AId: TGfxId; const AName: String);
begin
  inherited Create;
  FLayer := ALayer;
  FId := AId;
  FName := AName;
end;

procedure TGfxObject.SetName(const AValue: String);
var
  NewName: String;
begin
  NewName := NormalizeGfxName(AValue);
  FLayer.CheckName(NewName, Self);
  FName := NewName;
end;

procedure TGfxPoint.SetPosition(const AValue: TGfxPosition);
begin
  FPosition := GfxClampPosition(AValue);
end;

function TGfxSegment.GetPointA: TGfxPoint;
begin
  Result := Layer.RequirePoint(FPointAId);
end;

function TGfxSegment.GetPointB: TGfxPoint;
begin
  Result := Layer.RequirePoint(FPointBId);
end;

function TGfxSegment.GetControlPoint: TGfxPoint;
begin
  if FKind in [gskArc, gskBezier] then
    Result := Layer.RequirePoint(FControlPointId)
  else
    Result := nil;
end;

function TGfxSegment.GetControlPoint2: TGfxPoint;
begin
  if FKind = gskBezier then Result := Layer.RequirePoint(FControlPoint2Id)
  else Result := nil;
end;

procedure TGfxSegment.SetStroke(const AValue: TGfxStroke);
begin
  FStroke := GfxNormalizeStroke(AValue);
end;

function TGfxSegment.GetStrokeGradient: TGfxGradient;
begin
  Result := Copy(FStrokeGradient);
end;

procedure TGfxSegment.SetStrokeGradient(const AValue: TGfxGradient);
begin
  GfxValidateGradient(AValue);
  FStrokeGradient := Copy(AValue);
end;

procedure TGfxSegment.SetWave(const AValue: TGfxWave);
begin
  GfxValidateWave(AValue);
  FWave := AValue;
end;

function TGfxSegment.UsesPoint(AId: TGfxId): Boolean;
begin
  Result := (FPointAId = AId) or (FPointBId = AId) or
    ((FKind in [gskArc, gskBezier]) and (FControlPointId = AId)) or
    ((FKind = gskBezier) and (FControlPoint2Id = AId));
end;

procedure TGfxSegment.SetPoints(APointA, APointB, AControlPoint: TGfxId;
  AControlPoint2: TGfxId);
begin
  SetGeometry(Kind, APointA, APointB, AControlPoint, AControlPoint2);
end;

function ConnectsPoints(ASegment: TGfxSegment; A, B: TGfxId): Boolean;
begin
  Result := (ASegment.Kind <> gskCircle) and
    (((ASegment.PointAId = A) and (ASegment.PointBId = B)) or
     ((ASegment.PointAId = B) and (ASegment.PointBId = A)));
end;

procedure TGfxSegment.SetGeometry(AKind: TGfxSegmentKind; APointA, APointB,
  AControlPoint: TGfxId; AControlPoint2: TGfxId);
var
  Area: TGfxArea;
  I: Integer;
begin
  Layer.CheckGeometryPoints(AKind, APointA, APointB, AControlPoint, AControlPoint2);
  FKind := AKind;
  FPointAId := APointA;
  FPointBId := APointB;
  FControlPointId := AControlPoint;
  FControlPoint2Id := AControlPoint2;
  for Area in Layer.FAreas do
    for I := 0 to High(Area.FBoundary) do
      with Area.FBoundary[I] do
        if (SegmentId = Id) and not ConnectsPoints(Self, PointAId, PointBId) then
          SegmentId := GfxNoId;
end;

function TGfxArea.GetFillGradient: TGfxGradient;
begin
  Result := Copy(FFillGradient);
end;

procedure TGfxArea.SetGradientFill(AKind: TGfxFillKind; AStartId, AEndId: TGfxId;
  const AStops: TGfxGradient);
begin
  if AKind = gfkSolid then
    raise EGfxModelError.Create('Solid fills do not accept color stops.');
  if AStartId = AEndId then
    raise EGfxModelError.Create('The fill gradient requires two distinct points.');
  Layer.RequirePoint(AStartId);
  Layer.RequirePoint(AEndId);
  if Length(AStops) = 0 then
    raise EGfxModelError.Create('A gradient fill requires color stops.');
  GfxValidateGradient(AStops);
  FFillGradient := Copy(AStops);
  FFillKind := AKind;
  FFillStartId := AStartId;
  FFillEndId := AEndId;
end;

procedure TGfxArea.ClearFillGradient;
begin
  FFillGradient := nil;
  FFillKind := gfkSolid;
  FFillStartId := GfxNoId;
  FFillEndId := GfxNoId;
end;

function TGfxArea.GetBoundaryCount: Integer;
begin
  Result := Length(FBoundary);
end;

function TGfxArea.GetBoundary(AIndex: Integer): TGfxBoundaryEdge;
begin
  CheckIndex(AIndex, BoundaryCount);
  Result := FBoundary[AIndex];
end;

function TGfxArea.BoundarySegment(AIndex: Integer): TGfxSegment;
var
  Edge: TGfxBoundaryEdge;
begin
  Result := nil;
  Edge := Boundary[AIndex];
  if Edge.SegmentId = GfxNoId then Exit;
  Result := Layer.RequireSegment(Edge.SegmentId);
end;

procedure TGfxArea.Reverse;
var
  I, J: Integer;
  Temp: TGfxBoundaryEdge;
begin
  for I := 0 to (BoundaryCount div 2) - 1 do begin
    J := High(FBoundary) - I;
    Temp := FBoundary[I];
    FBoundary[I] := FBoundary[J];
    FBoundary[J] := Temp;
  end;
  for I := 0 to High(FBoundary) do
    FBoundary[I].Reversed := not FBoundary[I].Reversed;
end;

function TGfxArea.UsesPoint(AId: TGfxId; AIncludeLinkedControls: Boolean): Boolean;
var
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  I: Integer;
begin
  for I := 0 to High(FBoundary) do begin
    Edge := FBoundary[I];
    if (AId = Edge.PointAId) or (AId = Edge.PointBId) or
      ((Edge.Kind = gskArc) and (AId = Edge.ControlPointId)) then
      Exit(True);
    if AIncludeLinkedControls then begin
      Segment := BoundarySegment(I);
      if (Segment <> nil) and Segment.UsesPoint(AId) then Exit(True);
    end;
  end;
  Result := False;
end;

function TGfxArea.PointIds(AIncludeLinkedControls: Boolean): TGfxIdArray;
var
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  I: Integer;
begin
  Result := nil;
  for Edge in FBoundary do begin
    AppendUniqueId(Result, GfxEdgeStartId(Edge));
    if Edge.Kind = gskArc then AppendUniqueId(Result, Edge.ControlPointId);
    if Edge.Kind = gskCircle then AppendUniqueId(Result, Edge.PointBId);
  end;
  if AIncludeLinkedControls then
    for I := 0 to High(FBoundary) do begin
      Segment := BoundarySegment(I);
      if Segment = nil then Continue;
      if Segment.Kind in [gskArc, gskBezier] then
        AppendUniqueId(Result, Segment.ControlPointId);
      if Segment.Kind = gskBezier then
        AppendUniqueId(Result, Segment.ControlPoint2Id);
    end;
end;

procedure TGfxArea.ReplacePoint(AOldId, ANewId: TGfxId);
var
  I: Integer;
begin
  if not UsesPoint(AOldId, False) then
    raise EGfxModelError.CreateFmt('Area "%s" does not use point %d.', [Name, AOldId]);
  Layer.RequirePoint(ANewId);
  if AOldId = ANewId then Exit;
  for I := 0 to High(FBoundary) do begin
    if (FBoundary[I].PointAId = AOldId) or (FBoundary[I].PointBId = AOldId) then
      FBoundary[I].SegmentId := GfxNoId;
    if FBoundary[I].PointAId = AOldId then FBoundary[I].PointAId := ANewId;
    if FBoundary[I].PointBId = AOldId then FBoundary[I].PointBId := ANewId;
    if FBoundary[I].ControlPointId = AOldId then FBoundary[I].ControlPointId := ANewId;
  end;
end;

function TGfxArea.CanEditContourPoints: Boolean;
var
  I: Integer;
  Segment: TGfxSegment;
begin
  if BoundaryCount < 3 then Exit(False);
  for I := 0 to High(FBoundary) do begin
    if FBoundary[I].Kind <> gskLine then Exit(False);
    Segment := BoundarySegment(I);
    if (Segment <> nil) and (Segment.Kind <> gskLine) then Exit(False);
  end;
  Result := Length(PointIds(False)) = BoundaryCount;
end;

function TGfxArea.RequireContourPointIndex(AId: TGfxId): Integer;
var
  I: Integer;
begin
  if not CanEditContourPoints then
    raise EGfxModelError.Create('Point insertion and removal require a straight contour with distinct points.');
  for I := 0 to High(FBoundary) do
    if GfxEdgeStartId(FBoundary[I]) = AId then Exit(I);
  raise EGfxModelError.CreateFmt('Area "%s" does not use point %d.', [Name, AId]);
end;

procedure TGfxArea.InsertPointAfter(AAfterId, ANewId: TGfxId);
var
  Index, I: Integer;
  NextId: TGfxId;
begin
  Index := RequireContourPointIndex(AAfterId);
  Layer.RequirePoint(ANewId);
  if UsesPoint(ANewId) then
    raise EGfxModelError.Create('That point is already part of the area.');
  NextId := GfxEdgeStartId(FBoundary[(Index + 1) mod BoundaryCount]);
  SetLength(FBoundary, BoundaryCount + 1);
  for I := High(FBoundary) downto Index + 2 do
    FBoundary[I] := FBoundary[I - 1];
  FBoundary[Index] := GfxBoundaryEdge(gskLine, AAfterId, ANewId);
  FBoundary[Index + 1] := GfxBoundaryEdge(gskLine, ANewId, NextId);
end;

procedure TGfxArea.RemoveContourPoint(AId: TGfxId);
var
  Index, Previous, Next, I: Integer;
begin
  Index := RequireContourPointIndex(AId);
  if BoundaryCount <= 3 then
    raise EGfxModelError.Create('An area must keep at least three contour points.');
  Previous := (Index + BoundaryCount - 1) mod BoundaryCount;
  Next := (Index + 1) mod BoundaryCount;
  FBoundary[Previous] := GfxBoundaryEdge(gskLine, GfxEdgeStartId(FBoundary[Previous]),
    GfxEdgeStartId(FBoundary[Next]));
  for I := Index to High(FBoundary) - 1 do
    FBoundary[I] := FBoundary[I + 1];
  SetLength(FBoundary, BoundaryCount - 1);
end;

constructor TGfxLayer.Create(ADocument: TGfxDocument; const AName: String);
begin
  inherited Create;
  FDocument := ADocument;
  FName := AName;
  FVisible := True;
  FAntialiasing := gaaNone;
end;

destructor TGfxLayer.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FAreas) do FAreas[I].Free;
  for I := 0 to High(FSegments) do FSegments[I].Free;
  for I := 0 to High(FPoints) do FPoints[I].Free;
  inherited Destroy;
end;

procedure TGfxLayer.SetName(const AValue: String);
var
  NewName: String;
begin
  NewName := NormalizeGfxName(AValue);
  FDocument.CheckLayerName(NewName, Self);
  FName := NewName;
end;

procedure TGfxLayer.SetVisible(AValue: Boolean);
var
  Index: Integer;
begin
  if FVisible = AValue then Exit;
  Index := FDocument.IndexOfLayer(Self);
  FVisible := AValue;
  if not AValue and (FDocument.FActiveLayerIndex = Index) then
    FDocument.FActiveLayerIndex := FDocument.VisibleNeighbor(Index)
  else if AValue and (FDocument.FActiveLayerIndex = GfxNoLayer) then
    FDocument.FActiveLayerIndex := Index;
end;

function TGfxLayer.GetPointCount: Integer;
begin
  Result := Length(FPoints);
end;

function TGfxLayer.GetSegmentCount: Integer;
begin
  Result := Length(FSegments);
end;

function TGfxLayer.GetAreaCount: Integer;
begin
  Result := Length(FAreas);
end;

function TGfxLayer.GetPoint(AIndex: Integer): TGfxPoint;
begin
  CheckIndex(AIndex, PointCount);
  Result := FPoints[AIndex];
end;

function TGfxLayer.GetSegment(AIndex: Integer): TGfxSegment;
begin
  CheckIndex(AIndex, SegmentCount);
  Result := FSegments[AIndex];
end;

function TGfxLayer.GetArea(AIndex: Integer): TGfxArea;
begin
  CheckIndex(AIndex, AreaCount);
  Result := FAreas[AIndex];
end;

function TGfxLayer.FindObject(AId: TGfxId): TGfxObject;
var
  I: Integer;
begin
  for I := 0 to High(FPoints) do
    if FPoints[I].Id = AId then Exit(FPoints[I]);
  for I := 0 to High(FSegments) do
    if FSegments[I].Id = AId then Exit(FSegments[I]);
  for I := 0 to High(FAreas) do
    if FAreas[I].Id = AId then Exit(FAreas[I]);
  Result := nil;
end;

function TGfxLayer.FindObjectByName(const AName: String): TGfxObject;
var
  I: Integer;
  Key: String;
begin
  Key := GfxNameKey(AName);
  for I := 0 to High(FPoints) do
    if GfxNameKey(FPoints[I].Name) = Key then Exit(FPoints[I]);
  for I := 0 to High(FSegments) do
    if GfxNameKey(FSegments[I].Name) = Key then Exit(FSegments[I]);
  for I := 0 to High(FAreas) do
    if GfxNameKey(FAreas[I].Name) = Key then Exit(FAreas[I]);
  Result := nil;
end;

procedure TGfxLayer.CheckName(const AName: String; AExcept: TGfxObject);
var
  Existing: TGfxObject;
begin
  Existing := FindObjectByName(AName);
  if (Existing <> nil) and (Existing <> AExcept) then
    raise EGfxModelError.CreateFmt('Name "%s" already exists in layer "%s".',
      [AName, Name]);
end;

function TGfxLayer.RequirePoint(AId: TGfxId): TGfxPoint;
var
  Item: TGfxObject;
begin
  Item := FindObject(AId);
  if not (Item is TGfxPoint) then
    raise EGfxModelError.CreateFmt('Point %d does not exist in layer "%s".',
      [AId, Name]);
  Result := TGfxPoint(Item);
end;

function TGfxLayer.RequireSegment(AId: TGfxId): TGfxSegment;
var
  Item: TGfxObject;
begin
  Item := FindObject(AId);
  if not (Item is TGfxSegment) then
    raise EGfxModelError.CreateFmt('Segment %d does not exist in layer "%s".',
      [AId, Name]);
  Result := TGfxSegment(Item);
end;

function TGfxLayer.AddPoint(const APosition: TGfxPosition;
  const AName: String): TGfxPoint;
var
  Position: TGfxPosition;
  NewName: String;
  NewId: TGfxId;
begin
  Position := GfxClampPosition(APosition);
  NewName := FDocument.PrepareName(gnPoint, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxPoint.Create(Self, NewId, NewName);
  try
    Result.FPosition := Position;
    SetLength(FPoints, PointCount + 1);
    FPoints[High(FPoints)] := Result;
  except
    Result.Free;
    raise;
  end;
end;

procedure TGfxLayer.DeletePoint(AId: TGfxId);
var
  P: TGfxPoint;
  I, Kept, Index: Integer;
begin
  P := RequirePoint(AId);
  Kept := 0;
  for I := 0 to High(FAreas) do
    if FAreas[I].UsesPoint(AId) then
      FAreas[I].Free
    else begin
      if (FAreas[I].FillStartId = AId) or (FAreas[I].FillEndId = AId) then
        FAreas[I].ClearFillGradient;
      FAreas[Kept] := FAreas[I];
      Inc(Kept);
    end;
  SetLength(FAreas, Kept);
  Kept := 0;
  for I := 0 to High(FSegments) do
    if FSegments[I].UsesPoint(AId) then
      FSegments[I].Free
    else begin
      FSegments[Kept] := FSegments[I];
      Inc(Kept);
    end;
  SetLength(FSegments, Kept);
  Index := 0;
  while FPoints[Index] <> P do Inc(Index);
  for I := Index to High(FPoints) - 1 do FPoints[I] := FPoints[I + 1];
  SetLength(FPoints, Length(FPoints) - 1);
  P.Free;
end;

function TGfxLayer.AddSegment(AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId; const AStroke: TGfxStroke;
  const AName: String): TGfxSegment;
var
  Stroke: TGfxStroke;
  NewName: String;
  NewId: TGfxId;
begin
  CheckGeometryPoints(AKind, APointA, APointB, AControlPoint, AControlPoint2);
  Stroke := GfxNormalizeStroke(AStroke);
  NewName := FDocument.PrepareName(gnSegment, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxSegment.Create(Self, NewId, NewName);
  try
    Result.FKind := AKind;
    Result.FPointAId := APointA;
    Result.FPointBId := APointB;
    Result.FControlPointId := AControlPoint;
    Result.FControlPoint2Id := AControlPoint2;
    Result.FStroke := Stroke;
    Result.FWave := GfxDefaultWave;
    SetLength(FSegments, SegmentCount + 1);
    FSegments[High(FSegments)] := Result;
  except
    Result.Free;
    raise;
  end;
end;

function TGfxLayer.AddLine(APointA, APointB: TGfxId; const AStroke: TGfxStroke;
  const AName: String): TGfxSegment;
begin
  Result := AddSegment(gskLine, APointA, APointB, GfxNoId, GfxNoId, AStroke, AName);
end;

function TGfxLayer.AddArc(APointA, APointB, AControlPoint: TGfxId;
  const AStroke: TGfxStroke; const AName: String): TGfxSegment;
begin
  Result := AddSegment(gskArc, APointA, APointB, AControlPoint, GfxNoId, AStroke, AName);
end;

function TGfxLayer.AddCircle(ACenter, ARadiusPoint: TGfxId;
  const AStroke: TGfxStroke; const AName: String): TGfxSegment;
begin
  Result := AddSegment(gskCircle, ACenter, ARadiusPoint, GfxNoId, GfxNoId, AStroke, AName);
end;

function TGfxLayer.AddBezier(APointA, APointB, AControlPoint, AControlPoint2: TGfxId;
  const AStroke: TGfxStroke; const AName: String): TGfxSegment;
begin
  Result := AddSegment(gskBezier, APointA, APointB, AControlPoint, AControlPoint2, AStroke, AName);
end;

procedure TGfxLayer.CheckGeometryPoints(AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId);
begin
  RequirePoint(APointA);
  RequirePoint(APointB);
  if AKind in [gskArc, gskBezier] then
    RequirePoint(AControlPoint)
  else if AControlPoint <> GfxNoId then
    raise EGfxModelError.Create('Only an arc or Bezier segment has a control point.');
  if AKind = gskBezier then
    RequirePoint(AControlPoint2)
  else if AControlPoint2 <> GfxNoId then
    raise EGfxModelError.Create('Only a Bezier segment has a second control point.');
end;

procedure TGfxLayer.CheckBoundary(const ABoundary: array of TGfxBoundaryEdge);
var
  I: Integer;
  Edge: TGfxBoundaryEdge;
  FirstId, PreviousId, StartId: TGfxId;
begin
  if Length(ABoundary) = 0 then
    raise EGfxModelError.Create('An area needs a closed boundary.');
  FirstId := GfxNoId;
  PreviousId := GfxNoId;
  for I := 0 to High(ABoundary) do begin
    Edge := ABoundary[I];
    if Edge.Kind = gskBezier then
      raise EGfxModelError.Create('Bezier segments are not supported in area boundaries.');
    if Edge.SegmentId <> GfxNoId then begin
      if Edge.Kind <> gskLine then
        raise EGfxModelError.Create('A linked boundary edge must have a straight fallback.');
      if not ConnectsPoints(RequireSegment(Edge.SegmentId), Edge.PointAId, Edge.PointBId) then
        raise EGfxModelError.Create('A linked segment must connect the boundary endpoints.');
    end;
    CheckGeometryPoints(Edge.Kind, Edge.PointAId, Edge.PointBId, Edge.ControlPointId);
    if Edge.Kind = gskCircle then begin
      if Length(ABoundary) <> 1 then
        raise EGfxModelError.Create('A circle must be the only edge in an area.');
      Exit;
    end;
    StartId := GfxEdgeStartId(Edge);
    if I = 0 then
      FirstId := StartId
    else if StartId <> PreviousId then
      raise EGfxModelError.Create('Area edges must share their endpoint IDs.');
    if Edge.Reversed then PreviousId := Edge.PointAId
    else PreviousId := Edge.PointBId;
  end;
  if PreviousId <> FirstId then
    raise EGfxModelError.Create('The area boundary is not closed.');
end;

function TGfxLayer.AddArea(const ABoundary: array of TGfxBoundaryEdge;
  const AFill: TGfxFill; const AName: String): TGfxArea;
var
  I: Integer;
  NewName: String;
  NewId: TGfxId;
begin
  CheckBoundary(ABoundary);
  NewName := FDocument.PrepareName(gnArea, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxArea.Create(Self, NewId, NewName);
  try
    SetLength(Result.FBoundary, Length(ABoundary));
    for I := 0 to High(ABoundary) do
      Result.FBoundary[I] := ABoundary[I];
    Result.FFill := AFill;
    SetLength(FAreas, AreaCount + 1);
    FAreas[High(FAreas)] := Result;
  except
    Result.Free;
    raise;
  end;
end;

function TGfxLayer.HasOpenSegmentBetween(APointA, APointB: TGfxId): Boolean;
var
  Segment: TGfxSegment;
begin
  for Segment in FSegments do
    if ConnectsPoints(Segment, APointA, APointB) then Exit(True);
  Result := False;
end;

function TGfxLayer.OpenSegmentsBetween(APointA, APointB: TGfxId): TGfxIdArray;
var
  Segment: TGfxSegment;
begin
  Result := nil;
  for Segment in FSegments do
    if ConnectsPoints(Segment, APointA, APointB) then AppendId(Result, Segment.Id);
end;

function TGfxLayer.TwoSegmentBoundary(AFirstId, ASecondId: TGfxId): TGfxBoundary;
var
  First, Second: TGfxSegment;
  A, B: TGfxId;
begin
  First := RequireSegment(AFirstId);
  Second := RequireSegment(ASecondId);
  A := First.PointAId;
  B := First.PointBId;
  if (First = Second) or (First.Kind = gskCircle) or (A = B) or
    not ConnectsPoints(Second, A, B) then
    raise EGfxModelError.Create('Choose two different segments with the same distinct endpoints.');
  if (First.Kind = gskLine) and (Second.Kind = gskLine) then
    raise EGfxModelError.Create('At least one boundary segment must be curved.');
  Result := nil;
  SetLength(Result, 2);
  Result[0] := GfxBoundaryEdge(gskLine, A, B);
  Result[0].SegmentId := First.Id;
  Result[1] := GfxBoundaryEdge(gskLine, B, A);
  Result[1].SegmentId := Second.Id;
end;

function TGfxLayer.PolygonBoundary(const APointIds: array of TGfxId;
  ALinkSegments: Boolean): TGfxBoundary;
var
  I, J: Integer;
  Segment: TGfxSegment;
begin
  if Length(APointIds) < 3 then
    raise EGfxModelError.Create('A polygon needs at least three points.');
  Result := nil;
  SetLength(Result, Length(APointIds));
  for I := 0 to High(APointIds) do begin
    RequirePoint(APointIds[I]);
    for J := 0 to I - 1 do
      if APointIds[J] = APointIds[I] then
        raise EGfxModelError.Create('Each polygon point must occur only once.');
    Result[I] := GfxBoundaryEdge(gskLine, APointIds[I],
      APointIds[(I + 1) mod Length(APointIds)]);
    if ALinkSegments then
      for Segment in FSegments do
        if ConnectsPoints(Segment, Result[I].PointAId, Result[I].PointBId) then begin
          if Result[I].SegmentId <> GfxNoId then begin
            Result[I].SegmentId := GfxNoId;
            Break;
          end;
          Result[I].SegmentId := Segment.Id;
        end;
  end;
end;

function TGfxLayer.IncidentSegments(APointId: TGfxId): TGfxIdArray;
var
  I: Integer;
begin
  RequirePoint(APointId);
  Result := nil;
  for I := 0 to High(FSegments) do
    if FSegments[I].UsesPoint(APointId) then AppendId(Result, FSegments[I].Id);
end;

function TGfxLayer.IncidentAreas(APointId: TGfxId): TGfxIdArray;
var
  I: Integer;
begin
  RequirePoint(APointId);
  Result := nil;
  for I := 0 to High(FAreas) do
    if FAreas[I].UsesPoint(APointId) then AppendId(Result, FAreas[I].Id);
end;

function TGfxLayer.SelectionCandidates(const APointIds: array of TGfxId;
  APreferExact: Boolean): TGfxIdArray;
var
  SelectedIds, SegmentIds: TGfxIdArray;
  Id, ExactId: TGfxId;
  Segment: TGfxSegment;
  Area: TGfxArea;
  ExactCount: Integer;

  function IsContained(const ARequiredIds: array of TGfxId): Boolean;
  var
    RequiredId: TGfxId;
    I: Integer;
  begin
    if Length(ARequiredIds) > Length(SelectedIds) then Exit(False);
    for RequiredId in ARequiredIds do begin
      I := 0;
      while (I < Length(SelectedIds)) and (SelectedIds[I] <> RequiredId) do Inc(I);
      if I = Length(SelectedIds) then Exit(False);
    end;
    Result := True;
  end;

  procedure Consider(AId: TGfxId; const ARequiredIds: array of TGfxId);
  begin
    if not IsContained(ARequiredIds) then Exit;
    AppendId(Result, AId);
    if Length(ARequiredIds) = Length(SelectedIds) then begin
      ExactId := AId;
      Inc(ExactCount);
    end;
  end;

begin
  Result := nil;
  if Length(APointIds) = 0 then Exit;
  SelectedIds := nil;
  for Id in APointIds do begin
    RequirePoint(Id);
    AppendUniqueId(SelectedIds, Id);
  end;

  ExactCount := 0;
  ExactId := GfxNoId;
  for Id in SelectedIds do Consider(Id, [Id]);
  for Segment in FSegments do begin
    SegmentIds := nil;
    AppendGeometryPointIds(SegmentIds, Segment.Kind, Segment.PointAId,
      Segment.PointBId, Segment.ControlPointId, Segment.ControlPoint2Id);
    if (Segment.Kind in [gskArc, gskBezier]) and not IsContained(SegmentIds) then begin
      SegmentIds := nil;
      AppendUniqueId(SegmentIds, Segment.PointAId);
      AppendUniqueId(SegmentIds, Segment.PointBId);
    end;
    Consider(Segment.Id, SegmentIds);
  end;
  for Area in FAreas do Consider(Area.Id, Area.PointIds);
  if APreferExact and (ExactCount = 1) then begin
    SetLength(Result, 1);
    Result[0] := ExactId;
  end;
end;

function TGfxLayer.CloneFor(ADocument: TGfxDocument): TGfxLayer;
var
  I: Integer;
begin
  Result := TGfxLayer.Create(ADocument, FName);
  try
    Result.FVisible := FVisible;
    Result.FAntialiasing := FAntialiasing;
    SetLength(Result.FPoints, PointCount);
    for I := 0 to High(FPoints) do begin
      Result.FPoints[I] := TGfxPoint.Create(Result, FPoints[I].Id, FPoints[I].Name);
      Result.FPoints[I].FPosition := FPoints[I].FPosition;
    end;
    SetLength(Result.FSegments, SegmentCount);
    for I := 0 to High(FSegments) do begin
      Result.FSegments[I] := TGfxSegment.Create(Result, FSegments[I].Id,
        FSegments[I].Name);
      Result.FSegments[I].FKind := FSegments[I].FKind;
      Result.FSegments[I].FPointAId := FSegments[I].FPointAId;
      Result.FSegments[I].FPointBId := FSegments[I].FPointBId;
      Result.FSegments[I].FControlPointId := FSegments[I].FControlPointId;
      Result.FSegments[I].FControlPoint2Id := FSegments[I].FControlPoint2Id;
      Result.FSegments[I].FStroke := FSegments[I].FStroke;
      Result.FSegments[I].FStrokeGradient := Copy(FSegments[I].FStrokeGradient);
      Result.FSegments[I].FWave := FSegments[I].FWave;
    end;
    SetLength(Result.FAreas, AreaCount);
    for I := 0 to High(FAreas) do begin
      Result.FAreas[I] := TGfxArea.Create(Result, FAreas[I].Id, FAreas[I].Name);
      Result.FAreas[I].FBoundary := Copy(FAreas[I].FBoundary, 0,
        FAreas[I].BoundaryCount);
      Result.FAreas[I].FFill := FAreas[I].FFill;
      Result.FAreas[I].FFillKind := FAreas[I].FFillKind;
      Result.FAreas[I].FFillGradient := Copy(FAreas[I].FFillGradient);
      Result.FAreas[I].FFillStartId := FAreas[I].FFillStartId;
      Result.FAreas[I].FFillEndId := FAreas[I].FFillEndId;
    end;
  except
    Result.Free;
    raise;
  end;
end;

constructor TGfxDocument.CreateEmpty;
var
  Kind: TGfxNameKind;
begin
  inherited Create;
  FImageSize := GfxDefaultImageSize;
  FNextId := 1;
  for Kind := Low(TGfxNameKind) to High(TGfxNameKind) do
    FNameCounters[Kind] := 1;
  FActiveLayerIndex := GfxNoLayer;
end;

constructor TGfxDocument.Create;
begin
  CreateEmpty;
  InsertLayer(0);
end;

destructor TGfxDocument.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FLayers) do FLayers[I].Free;
  inherited Destroy;
end;

function TGfxDocument.Clone: TGfxDocument;
var
  I: Integer;
begin
  Result := TGfxDocument.CreateEmpty;
  try
    Result.FImageSize := FImageSize;
    Result.FNextId := FNextId;
    Result.FNameCounters := FNameCounters;
    Result.FActiveLayerIndex := FActiveLayerIndex;
    Result.FReferences := Copy(FReferences, 0, Length(FReferences));
    SetLength(Result.FLayers, LayerCount);
    for I := 0 to High(FLayers) do
      Result.FLayers[I] := FLayers[I].CloneFor(Result);
  except
    Result.Free;
    raise;
  end;
end;

function TGfxDocument.ScaleGeometry(AFactor: Double): Boolean;
var
  Layer: TGfxLayer;
  P: TGfxPoint;
  Segment: TGfxSegment;
  Position: TGfxPosition;
  Stroke: TGfxStroke;
  Wave: TGfxWave;
begin
  GfxRequireFinite(AFactor, 'Scale factor');
  if AFactor <= 0 then
    raise EGfxModelError.Create('Scale factor must be greater than zero.');
  Result := False;
  if AFactor = 1 then Exit;

  // Validate all lengths before changing any geometry.
  if AFactor > 1 then
    for Layer in FLayers do
      for Segment in Layer.FSegments do begin
        if Segment.Wave.Amplitude * AFactor > 1 then
          raise EGfxModelError.CreateFmt(
            'Scaling would make the wave on "%s" exceed the image width.', [Segment.Name]);
        if Segment.Stroke.Width >= MaxDouble / AFactor then
          raise EGfxModelError.CreateFmt(
            'Scaling would make the stroke on "%s" too wide.', [Segment.Name]);
      end;

  for Layer in FLayers do begin
    for P in Layer.FPoints do begin
      Position := GfxClampPosition(GfxPosition(P.Position.X * AFactor, P.Position.Y * AFactor));
      Result := Result or (Position.X <> P.Position.X) or (Position.Y <> P.Position.Y);
      P.Position := Position;
    end;
    for Segment in Layer.FSegments do begin
      Stroke := Segment.Stroke;
      Wave := Segment.Wave;
      Stroke.Width := Stroke.Width * AFactor;
      Wave.Amplitude := Wave.Amplitude * AFactor;
      Result := Result or (Stroke.Width <> Segment.Stroke.Width) or
        (Wave.Amplitude <> Segment.Wave.Amplitude);
      Segment.Stroke := Stroke;
      Segment.Wave := Wave;
    end;
  end;
end;

function TGfxDocument.RotateGeometry(ADegrees: Double): Boolean;
var
  Layer: TGfxLayer;
  P: TGfxPoint;
  Rotation: TMatrix2x2;
  V: TVector2;
  Position: TGfxPosition;
begin
  GfxRequireFinite(ADegrees, 'Rotation angle');
  Result := False;
  ADegrees := FMod(ADegrees, 360.0);
  if ADegrees = 0 then Exit;

  // The library matrix turns clockwise when applied to a Y-up vector.
  Rotation := CalculateRotationMatrix(-ADegrees);
  for Layer in FLayers do
    for P in Layer.FPoints do begin
      V := Rotation * V2(P.Position.X, P.Position.Y);
      Position := GfxClampPosition(GfxPosition(V.X, V.Y));
      Result := Result or (Position.X <> P.Position.X) or (Position.Y <> P.Position.Y);
      P.Position := Position;
    end;
end;

function TGfxDocument.AllocateId: TGfxId;
begin
  if FNextId = High(TGfxId) then
    raise EGfxModelError.Create('The document ID counter is exhausted.');
  Result := FNextId;
  Inc(FNextId);
end;

function TGfxDocument.PrepareName(AKind: TGfxNameKind; ALayer: TGfxLayer;
  const AName: String): String;
const
  Prefixes: array[TGfxNameKind] of String = ('Layer', 'Point', 'Segment', 'Area');
var
  Taken: Boolean;
begin
  if AName <> '' then begin
    Result := NormalizeGfxName(AName);
    if AKind = gnLayer then
      CheckLayerName(Result, nil)
    else
      ALayer.CheckName(Result, nil);
    Exit;
  end;
  repeat
    if FNameCounters[AKind] = High(Int64) then
      raise EGfxModelError.Create('The document name counter is exhausted.');
    Result := Prefixes[AKind] + ' ' + IntToStr(FNameCounters[AKind]);
    Inc(FNameCounters[AKind]);
    if AKind = gnLayer then
      Taken := FindLayerByName(Result) <> nil
    else
      Taken := ALayer.FindObjectByName(Result) <> nil;
  until not Taken;
end;

procedure TGfxDocument.CheckLayerName(const AName: String; AExcept: TGfxLayer);
var
  Existing: TGfxLayer;
begin
  Existing := FindLayerByName(AName);
  if (Existing <> nil) and (Existing <> AExcept) then
    raise EGfxModelError.CreateFmt('Layer name "%s" already exists.', [AName]);
end;

function TGfxDocument.IndexOfLayer(ALayer: TGfxLayer): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FLayers) do
    if FLayers[I] = ALayer then Exit(I);
  raise EGfxModelError.Create('The layer does not belong to this document.');
end;

function TGfxDocument.VisibleNeighbor(AIndex: Integer): Integer;
var
  I: Integer;
begin
  for I := AIndex - 1 downto 0 do
    if FLayers[I].Visible then Exit(I);
  for I := AIndex + 1 to High(FLayers) do
    if FLayers[I].Visible then Exit(I);
  Result := GfxNoLayer;
end;

procedure TGfxDocument.SetImageSize(AValue: Integer);
begin
  if (AValue < GfxMinImageSize) or (AValue > GfxMaxImageSize) then
    raise EGfxModelError.CreateFmt('Image size must be between %d and %d.',
      [GfxMinImageSize, GfxMaxImageSize]);
  FImageSize := AValue;
end;

procedure TGfxDocument.SetActiveLayerIndex(AValue: Integer);
begin
  if (AValue = GfxNoLayer) and (VisibleNeighbor(GfxNoLayer) = GfxNoLayer) then begin
    FActiveLayerIndex := GfxNoLayer;
    Exit;
  end;
  CheckIndex(AValue, LayerCount);
  if not FLayers[AValue].Visible then
    raise EGfxModelError.Create('A hidden layer cannot become active.');
  FActiveLayerIndex := AValue;
end;

function TGfxDocument.GetLayerCount: Integer;
begin
  Result := Length(FLayers);
end;

function TGfxDocument.GetLayer(AIndex: Integer): TGfxLayer;
begin
  CheckIndex(AIndex, LayerCount);
  Result := FLayers[AIndex];
end;

function TGfxDocument.GetNameCounter(AKind: TGfxNameKind): Int64;
begin
  Result := FNameCounters[AKind];
end;

function TGfxDocument.InsertLayer(AIndex: Integer; const AName: String): TGfxLayer;
var
  I: Integer;
  NewName: String;
begin
  CheckIndex(AIndex, LayerCount + 1);
  NewName := PrepareName(gnLayer, nil, AName);
  Result := TGfxLayer.Create(Self, NewName);
  try
    SetLength(FLayers, LayerCount + 1);
  except
    Result.Free;
    raise;
  end;
  for I := High(FLayers) downto AIndex + 1 do
    FLayers[I] := FLayers[I - 1];
  FLayers[AIndex] := Result;
  for I := 0 to High(FReferences) do
    if FReferences[I].LayerIndex >= AIndex then Inc(FReferences[I].LayerIndex);
  if FActiveLayerIndex = GfxNoLayer then
    FActiveLayerIndex := AIndex
  else if FActiveLayerIndex >= AIndex then
    Inc(FActiveLayerIndex);
end;

procedure TGfxDocument.DeleteLayer(AIndex: Integer);
var
  I: Integer;
begin
  CheckIndex(AIndex, LayerCount);
  if LayerCount = 1 then
    raise EGfxModelError.Create('The last layer cannot be deleted.');
  if FActiveLayerIndex = AIndex then
    FActiveLayerIndex := VisibleNeighbor(AIndex);
  if FActiveLayerIndex > AIndex then Dec(FActiveLayerIndex);
  for I := 0 to High(FReferences) do
    if FReferences[I].LayerIndex = AIndex then
      FReferences[I].LayerIndex := GfxNoLayer
    else if FReferences[I].LayerIndex > AIndex then
      Dec(FReferences[I].LayerIndex);
  FLayers[AIndex].Free;
  for I := AIndex to High(FLayers) - 1 do
    FLayers[I] := FLayers[I + 1];
  SetLength(FLayers, LayerCount - 1);
end;

procedure TGfxDocument.MoveLayer(AFromIndex, AToIndex: Integer);
var
  I: Integer;
  Layer: TGfxLayer;
begin
  CheckIndex(AFromIndex, LayerCount);
  CheckIndex(AToIndex, LayerCount);
  Layer := FLayers[AFromIndex];
  if AFromIndex < AToIndex then
    for I := AFromIndex to AToIndex - 1 do FLayers[I] := FLayers[I + 1]
  else
    for I := AFromIndex downto AToIndex + 1 do FLayers[I] := FLayers[I - 1];
  FLayers[AToIndex] := Layer;
  FActiveLayerIndex := MovedIndex(FActiveLayerIndex, AFromIndex, AToIndex);
  for I := 0 to High(FReferences) do
    FReferences[I].LayerIndex := MovedIndex(FReferences[I].LayerIndex,
      AFromIndex, AToIndex);
end;

function TGfxDocument.FindLayerByName(const AName: String): TGfxLayer;
var
  I: Integer;
  Key: String;
begin
  Key := GfxNameKey(AName);
  for I := 0 to High(FLayers) do
    if GfxNameKey(FLayers[I].Name) = Key then Exit(FLayers[I]);
  Result := nil;
end;

function TGfxDocument.ResolvePath(const APath: String): TGfxReference;
var
  LayerName, ObjectName: String;
  Layer: TGfxLayer;
  Item: TGfxObject;
begin
  SplitGfxPath(APath, LayerName, ObjectName);
  Layer := FindLayerByName(LayerName);
  if Layer = nil then
    raise EGfxModelError.CreateFmt('Unknown layer "%s".', [LayerName]);
  Item := Layer.FindObjectByName(ObjectName);
  if Item = nil then
    raise EGfxModelError.CreateFmt('Unknown object "%s" in layer "%s".',
      [ObjectName, LayerName]);
  Result.LayerIndex := IndexOfLayer(Layer);
  Result.ObjectId := Item.Id;
end;

function TGfxDocument.AddReference(const APath: String): Integer;
var
  Reference: TGfxReference;
begin
  Reference := ResolvePath(APath);
  Result := Length(FReferences);
  SetLength(FReferences, Result + 1);
  FReferences[Result] := Reference;
end;

function TGfxDocument.GetReferenceCount: Integer;
begin
  Result := Length(FReferences);
end;

function TGfxDocument.GetReference(AIndex: Integer): TGfxReference;
begin
  CheckIndex(AIndex, ReferenceCount);
  Result := FReferences[AIndex];
end;

function TGfxDocument.FindReferenceTarget(AIndex: Integer): TGfxObject;
var
  Reference: TGfxReference;
begin
  Reference := GetReference(AIndex);
  if Reference.LayerIndex = GfxNoLayer then Exit(nil);
  Result := GetLayer(Reference.LayerIndex).FindObject(Reference.ObjectId);
end;

function TGfxDocument.ReferencePath(AIndex: Integer): String;
var
  Item: TGfxObject;
begin
  Item := FindReferenceTarget(AIndex);
  if Item = nil then
    raise EGfxModelError.Create('The reference target is missing.');
  Result := Item.Layer.Name + '.' + Item.Name;
end;

end.
