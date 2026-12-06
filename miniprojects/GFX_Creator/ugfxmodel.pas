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

Unit ugfxmodel;

{$MODE objfpc}{$H+}

Interface

Uses
  ugfxtypes;

Const
  GfxMaxAnimationFrames = 256;
  GfxMaxAnimationScale = 512;
  GfxDefaultEdgeWidth = 0.125;

Type
  TGfxDocument = Class;
  TGfxLayer = Class;

  TGfxKeyframeDraft = Record
    Target, Frame, Value: String;
    HasTargetReference: Boolean;
    TargetReference: TGfxReference;
  End;

  TGfxAnimationDraft = Record
    FrameCount, SheetColumns: Integer; // Zero means no draft or automatic columns, respectively.
    Keyframes: Array Of TGfxKeyframeDraft;
  End;

  // Instances belong to their layer; create them through the layer's Add methods.
  TGfxObject = Class
  private
    FLayer: TGfxLayer;
    FId: TGfxId;
    FName: String;
    Procedure SetName(Const AValue: String);
    Constructor Create(ALayer: TGfxLayer; AId: TGfxId; Const AName: String);
  public
    Property Layer: TGfxLayer read FLayer;
    Property Id: TGfxId read FId;
    Property Name: String read FName write SetName;
  End;

  TGfxPoint = Class(TGfxObject)
  private
    FPosition: TGfxPosition;
    Procedure SetPosition(Const AValue: TGfxPosition);
  public
    Property Position: TGfxPosition read FPosition write SetPosition;
  End;

  TGfxFillObject = Class(TGfxObject)
  private
    FFill: TGfxFill;
    FFillKind: TGfxFillKind;
    FFillGradient: TGfxGradient;
    FFillStartId, FFillEndId: TGfxId;
    FGradientOffset, FEdgeWidth: Double;
    Function GetFillGradient: TGfxGradient;
    Procedure RequireFill;
    Procedure SetFill(Const AValue: TGfxFill);
    Procedure SetGradientOffset(AValue: Double);
    Procedure SetEdgeWidth(AValue: Double);
    Procedure CopyFillTo(ATarget: TGfxFillObject; AStartId, AEndId: TGfxId);
  public
    Function SupportsFill: Boolean; virtual;
    Function UsesFillPoint(AId: TGfxId): Boolean;
    Procedure SetGradientFill(AKind: TGfxFillKind; AStartId, AEndId: TGfxId;
      Const AStops: TGfxGradient);
    Procedure ClearFillGradient;
    Property Fill: TGfxFill read FFill write SetFill;
    Property FillKind: TGfxFillKind read FFillKind;
    Property FillGradient: TGfxGradient read GetFillGradient;
    Property FillStartId: TGfxId read FFillStartId;
    Property FillEndId: TGfxId read FFillEndId;
    Property GradientOffset: Double read FGradientOffset write SetGradientOffset;
    Property EdgeWidth: Double read FEdgeWidth write SetEdgeWidth;
  End;

  TGfxSegment = Class(TGfxFillObject)
  private
    FKind: TGfxSegmentKind;
    FPointAId, FPointBId, FControlPointId, FControlPoint2Id: TGfxId;
    FStroke: TGfxStroke;
    FStartCap, FEndCap: TGfxCapKind;
    FStrokeGradient: TGfxGradient;
    FStrokeGradientOffset: Double;
    FWave: TGfxWave;
    Function GetPointA: TGfxPoint;
    Function GetPointB: TGfxPoint;
    Function GetControlPoint: TGfxPoint;
    Function GetControlPoint2: TGfxPoint;
    Procedure SetStroke(Const AValue: TGfxStroke);
    Function GetStrokeGradient: TGfxGradient;
    Function HasStrokeGradient: Boolean;
    Procedure SetStrokeGradient(Const AValue: TGfxGradient);
    Procedure SetStrokeGradientOffset(AValue: Double);
    Procedure SetWave(Const AValue: TGfxWave);
  public
    Function SupportsFill: Boolean; override;
    Function UsesPoint(AId: TGfxId): Boolean;
    Procedure SetPoints(APointA, APointB, AControlPoint: TGfxId;
      AControlPoint2: TGfxId = GfxNoId);
    Procedure SetGeometry(AKind: TGfxSegmentKind; APointA, APointB,
      AControlPoint: TGfxId; AControlPoint2: TGfxId = GfxNoId);
    Property Kind: TGfxSegmentKind read FKind;
    // For circles, A is the center and B is the radius point.
    Property PointAId: TGfxId read FPointAId;
    Property PointBId: TGfxId read FPointBId;
    Property ControlPointId: TGfxId read FControlPointId;
    Property ControlPoint2Id: TGfxId read FControlPoint2Id;
    Property PointA: TGfxPoint read GetPointA;
    Property PointB: TGfxPoint read GetPointB;
    Property ControlPoint: TGfxPoint read GetControlPoint;
    Property ControlPoint2: TGfxPoint read GetControlPoint2;
    Property Stroke: TGfxStroke read FStroke write SetStroke;
    Property StartCap: TGfxCapKind read FStartCap write FStartCap;
    Property EndCap: TGfxCapKind read FEndCap write FEndCap;
    Property StrokeGradient: TGfxGradient read GetStrokeGradient write SetStrokeGradient;
    Property HasGradientStroke: Boolean read HasStrokeGradient;
    Property StrokeGradientOffset: Double read FStrokeGradientOffset write SetStrokeGradientOffset;
    Property Wave: TGfxWave read FWave write SetWave;
  End;

  TGfxArea = Class(TGfxFillObject)
  private
    FBoundary: TGfxBoundary;
    FCutoutIds: TGfxIdArray;
    Function GetBoundaryCount: Integer;
    Function GetBoundary(AIndex: Integer): TGfxBoundaryEdge;
    Function RequireContourPointIndex(AId: TGfxId): Integer;
  public
    Procedure Reverse;
    Procedure ReplacePoint(AOldId, ANewId: TGfxId);
    Function CanEditContourPoints: Boolean;
    Procedure InsertPointAfter(AAfterId, ANewId: TGfxId);
    Procedure RemoveContourPoint(AId: TGfxId);
    Function UsesPoint(AId: TGfxId; AIncludeLinkedControls: Boolean = True): Boolean;
    Function PointIds(AIncludeLinkedControls: Boolean = True): TGfxIdArray;
    Function BoundarySegment(AIndex: Integer): TGfxSegment;
    Function CutoutIds: TGfxIdArray;
    Function CanUseCutout(AObject: TGfxObject): Boolean;
    Function SetCutouts(Const AIds: TGfxIdArray): Boolean;
    Property BoundaryCount: Integer read GetBoundaryCount;
    Property Boundary[AIndex: Integer]: TGfxBoundaryEdge read GetBoundary;
  End;

  // Layers belong to the document. List indices are bottom-to-top render order.
  TGfxLayer = Class
  private
    FDocument: TGfxDocument;
    FName: String;
    FVisible: Boolean;
    FAntialiasing: TGfxAntialiasing;
    FPoints: Array Of TGfxPoint;
    FSegments: Array Of TGfxSegment;
    FAreas: Array Of TGfxArea;
    Constructor Create(ADocument: TGfxDocument; Const AName: String);
    Function CloneFor(ADocument: TGfxDocument): TGfxLayer;
    Procedure SetName(Const AValue: String);
    Procedure SetVisible(AValue: Boolean);
    Function GetPointCount: Integer;
    Function GetSegmentCount: Integer;
    Function GetAreaCount: Integer;
    Function GetPoint(AIndex: Integer): TGfxPoint;
    Function GetSegment(AIndex: Integer): TGfxSegment;
    Function GetArea(AIndex: Integer): TGfxArea;
    Function CopyReflectedPoints(Const APoints: TGfxIdArray; Const AOrigin, AAxisPoint: TGfxPosition;
      AAcrossAxis: Boolean): TGfxIdArray;
    Procedure CheckName(Const AName: String; AExcept: TGfxObject);
    Function AddSegment(AKind: TGfxSegmentKind;
      APointA, APointB, AControlPoint, AControlPoint2: TGfxId; Const AStroke: TGfxStroke;
      Const AName: String): TGfxSegment;
    Procedure CheckGeometryPoints(AKind: TGfxSegmentKind;
      APointA, APointB, AControlPoint: TGfxId; AControlPoint2: TGfxId = GfxNoId);
    Procedure CheckBoundary(Const ABoundary: Array Of TGfxBoundaryEdge);
    Procedure PruneCutouts;
    Procedure CheckScale(AFactor: Double);
    Function ScaleGeometry(AFactor: Double; AClampToCanvas: Boolean): Boolean;
    Function RotateGeometry(ADegrees: Double; AClampToCanvas: Boolean): Boolean;
  public
    Destructor Destroy; override;
    // An omitted/empty creation name requests a generated name; renaming to empty is invalid.
    Function AddPoint(Const APosition: TGfxPosition;
      Const AName: String = ''): TGfxPoint;
    Procedure DeletePoint(AId: TGfxId);
    Procedure CountPartialSelection(Const APoints: TGfxIdArray; Out ASegments, AAreas: Integer);
    Function CopySelectionTo(ADestination: TGfxLayer; Const APoints: TGfxIdArray): TGfxIdArray;
    Function ReflectPoints(Const APoints: TGfxIdArray; Const ACenter: TGfxPosition): TGfxIdArray; overload;
    Function ReflectPoints(Const APoints: TGfxIdArray; Const AAxisStart, AAxisEnd: TGfxPosition): TGfxIdArray; overload;
    Procedure DeleteSelection(Const APoints: TGfxIdArray);
    Function AddLine(APointA, APointB: TGfxId; Const AStroke: TGfxStroke;
      Const AName: String = ''): TGfxSegment;
    Function AddArc(APointA, APointB, AControlPoint: TGfxId;
      Const AStroke: TGfxStroke; Const AName: String = ''): TGfxSegment;
    Function AddCircle(ACenter, ARadiusPoint: TGfxId; Const AStroke: TGfxStroke;
      Const AName: String = ''): TGfxSegment;
    Function AddArea(Const ABoundary: Array Of TGfxBoundaryEdge;
      Const AFill: TGfxFill; Const AName: String = ''): TGfxArea;
    Function AddBezier(APointA, APointB, AControlPoint, AControlPoint2: TGfxId;
      Const AStroke: TGfxStroke; Const AName: String = ''): TGfxSegment;
    Function HasOpenSegmentBetween(APointA, APointB: TGfxId): Boolean;
    Function OpenSegmentsBetween(APointA, APointB: TGfxId): TGfxIdArray;
    Function TwoSegmentBoundary(AFirstId, ASecondId: TGfxId): TGfxBoundary;
    Function PolygonBoundary(Const APointIds: Array Of TGfxId;
      ALinkSegments: Boolean = False): TGfxBoundary;
    Function FindObject(AId: TGfxId): TGfxObject;
    Function IsCutout(AId: TGfxId): Boolean;
    Function FindObjectByName(Const AName: String): TGfxObject;
    Procedure TransformAnimationGeometry(AScale, ARotation: Double);
    Function RequirePoint(AId: TGfxId): TGfxPoint;
    Function RequireSegment(AId: TGfxId): TGfxSegment;
    Function IncidentSegments(APointId: TGfxId): TGfxIdArray;
    Function IncidentAreas(APointId: TGfxId): TGfxIdArray;
    Function SelectionCandidates(Const APointIds: Array Of TGfxId;
      APreferExact: Boolean = True): TGfxIdArray;
    Property Document: TGfxDocument read FDocument;
    Property Name: String read FName write SetName;
    Property Visible: Boolean read FVisible write SetVisible;
    Property Antialiasing: TGfxAntialiasing read FAntialiasing write FAntialiasing;
    Property PointCount: Integer read GetPointCount;
    Property SegmentCount: Integer read GetSegmentCount;
    Property AreaCount: Integer read GetAreaCount;
    Property Points[AIndex: Integer]: TGfxPoint read GetPoint;
    Property Segments[AIndex: Integer]: TGfxSegment read GetSegment;
    Property Areas[AIndex: Integer]: TGfxArea read GetArea;
  End;

  TGfxDocument = Class
  private
    FImageSize: Integer;
    FNextId: TGfxId;
    FNameCounters: Array[TGfxNameKind] Of Int64;
    FLayers: Array Of TGfxLayer;
    FActiveLayerIndex: Integer;
    FReferences: Array Of TGfxReference;
    FAnimationDraft: TGfxAnimationDraft;
    Function GetAnimationDraft: TGfxAnimationDraft;
    Procedure SetAnimationDraft(Const AValue: TGfxAnimationDraft);
    // Rewrites draft targets (Layer[.Object].Property) after a rename.
    // An empty AOldObject renames the layer part, otherwise the object part.
    Procedure RenameAnimationTargets(ALayer: TGfxLayer; AObjectId: TGfxId;
      Const ANewName: String);
    Procedure RemapReferenceLayers(AFromIndex, AToIndex: Integer);
    Constructor CreateEmpty;
    Function AllocateId: TGfxId;
    Function PrepareName(AKind: TGfxNameKind; ALayer: TGfxLayer;
      Const AName: String): String;
    Procedure CheckLayerName(Const AName: String; AExcept: TGfxLayer);
    Function IndexOfLayer(ALayer: TGfxLayer): Integer;
    Function VisibleNeighbor(AIndex: Integer): Integer;
    Procedure SetImageSize(AValue: Integer);
    Procedure SetActiveLayerIndex(AValue: Integer);
    Function GetLayerCount: Integer;
    Function GetLayer(AIndex: Integer): TGfxLayer;
    Function GetNameCounter(AKind: TGfxNameKind): Int64;
    Function GetReferenceCount: Integer;
    Function GetReference(AIndex: Integer): TGfxReference;
  public
    Constructor Create;
    Destructor Destroy; override;
    Function ToJSON: String;
    // Returns a new document owned by the caller, or raises without returning data.
    Class Function FromJSON(Const AJSON: String): TGfxDocument;
    static;
    Procedure SaveToFile(Const AFileName: String);
    Class Function LoadFromFile(Const AFileName: String): TGfxDocument;
    static;
    // Deep data copy, not a history operation. History must preserve live active-layer state.
    Function Clone: TGfxDocument;
    Function ScaleGeometry(AFactor: Double): Boolean;
    Function RotateGeometry(ADegrees: Double; AClampToCanvas: Boolean = True): Boolean;
    Function InsertLayer(AIndex: Integer; Const AName: String = ''): TGfxLayer;
    Procedure DeleteLayer(AIndex: Integer);
    Procedure MoveLayer(AFromIndex, AToIndex: Integer);
    Function FindLayerByName(Const AName: String): TGfxLayer;
    Function ResolvePath(Const APath: String): TGfxReference;
    // Only references stored in this document are remapped by layer operations.
    Function AddReference(Const APath: String): Integer;
    Function FindReferenceTarget(AIndex: Integer): TGfxObject;
    Function ReferencePath(AIndex: Integer): String;
    Property ImageSize: Integer read FImageSize write SetImageSize;
    Property NextId: TGfxId read FNextId;
    // Each counter holds the next candidate suffix, including after deletions.
    Property NameCounters[AKind: TGfxNameKind]: Int64 read GetNameCounter;
    Property ActiveLayerIndex: Integer read FActiveLayerIndex write SetActiveLayerIndex;
    Property LayerCount: Integer read GetLayerCount;
    Property Layers[AIndex: Integer]: TGfxLayer read GetLayer;
    Property ReferenceCount: Integer read GetReferenceCount;
    Property AnimationDraft: TGfxAnimationDraft read GetAnimationDraft write SetAnimationDraft;
    Function ResolveAnimationPath(Const APath: String): TGfxReference;
    Procedure BindAnimationTarget(Var AKeyframe: TGfxKeyframeDraft);
    Property References[AIndex: Integer]: TGfxReference read GetReference;
  End;

Function SameAnimationDraft(Const A, B: TGfxAnimationDraft): Boolean;

Implementation

Uses
  Classes, SysUtils, Math, uJSON, ugfxnames, uvectormath
{$IFDEF Windows}, Windows{$ENDIF};

{$I ugfxdocumentjson.inc}

Procedure CheckIndex(AIndex, ACount: Integer);
Begin
  If (AIndex < 0) Or (AIndex >= ACount) Then
    Raise EGfxModelError.CreateFmt('Index %d is outside a list of %d items.',
      [AIndex, ACount]);
End;

Procedure AppendId(Var AIds: TGfxIdArray; AId: TGfxId);
Begin
  SetLength(AIds, Length(AIds) + 1);
  AIds[High(AIds)] := AId;
End;

Procedure AppendUniqueId(Var AIds: TGfxIdArray; AId: TGfxId);
Var
  I: Integer;
Begin
  For I := 0 To High(AIds) Do
    If AIds[I] = AId Then Exit;
  AppendId(AIds, AId);
End;

Procedure AppendGeometryPointIds(Var AIds: TGfxIdArray; AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId);
Begin
  AppendUniqueId(AIds, APointA);
  AppendUniqueId(AIds, APointB);
  If AKind In [gskArc, gskBezier] Then AppendUniqueId(AIds, AControlPoint);
  If AKind = gskBezier Then AppendUniqueId(AIds, AControlPoint2);
End;

Function MovedIndex(AIndex, AFrom, ATo: Integer): Integer;
Begin
  Result := AIndex;
  If AIndex = AFrom Then
    Result := ATo
  Else If (AFrom < ATo) And (AIndex > AFrom) And (AIndex <= ATo) Then
    Dec(Result)
  Else If (ATo < AFrom) And (AIndex >= ATo) And (AIndex < AFrom) Then
    Inc(Result);
End;

Constructor TGfxObject.Create(ALayer: TGfxLayer; AId: TGfxId; Const AName: String);
Begin
  Inherited Create;
  FLayer := ALayer;
  FId := AId;
  FName := AName;
End;

Procedure TGfxObject.SetName(Const AValue: String);
Var
  NewName: String;
Begin
  NewName := NormalizeGfxName(AValue);
  FLayer.CheckName(NewName, Self);
  FLayer.FDocument.RenameAnimationTargets(FLayer, Id, NewName);
  FName := NewName;
End;

Procedure TGfxPoint.SetPosition(Const AValue: TGfxPosition);
Begin
  FPosition := GfxClampPosition(AValue);
End;

Function TGfxSegment.GetPointA: TGfxPoint;
Begin
  Result := Layer.RequirePoint(FPointAId);
End;

Function TGfxSegment.GetPointB: TGfxPoint;
Begin
  Result := Layer.RequirePoint(FPointBId);
End;

Function TGfxSegment.GetControlPoint: TGfxPoint;
Begin
  If FKind In [gskArc, gskBezier] Then
    Result := Layer.RequirePoint(FControlPointId)
  Else
    Result := Nil;
End;

Function TGfxSegment.GetControlPoint2: TGfxPoint;
Begin
  If FKind = gskBezier Then
    Result := Layer.RequirePoint(FControlPoint2Id)
  Else
    Result := Nil;
End;

Procedure TGfxSegment.SetStroke(Const AValue: TGfxStroke);
Begin
  FStroke := GfxNormalizeStroke(AValue);
End;

Function TGfxSegment.GetStrokeGradient: TGfxGradient;
Begin
  Result := Copy(FStrokeGradient);
End;

Function TGfxSegment.HasStrokeGradient: Boolean;
Begin
  Result := Length(FStrokeGradient) > 0;
End;

Procedure TGfxSegment.SetStrokeGradient(Const AValue: TGfxGradient);
Begin
  GfxValidateGradient(AValue);
  FStrokeGradient := Copy(AValue);
  If Length(AValue) = 0 Then FStrokeGradientOffset := 0;
End;

Procedure TGfxSegment.SetStrokeGradientOffset(AValue: Double);
Begin
  GfxRequireFinite(AValue, 'Stroke gradient offset');
  FStrokeGradientOffset := AValue;
End;

Procedure TGfxSegment.SetWave(Const AValue: TGfxWave);
Begin
  GfxValidateWave(AValue);
  FWave := AValue;
End;

Function TGfxSegment.UsesPoint(AId: TGfxId): Boolean;
Begin
  Result := (FPointAId = AId) Or (FPointBId = AId) Or
    ((FKind In [gskArc, gskBezier]) And (FControlPointId = AId)) Or
    ((FKind = gskBezier) And (FControlPoint2Id = AId));
End;

Function TGfxSegment.SupportsFill: Boolean;
Begin
  Result := Kind = gskCircle;
End;

Procedure TGfxSegment.SetPoints(APointA, APointB, AControlPoint: TGfxId;
  AControlPoint2: TGfxId);
Begin
  SetGeometry(Kind, APointA, APointB, AControlPoint, AControlPoint2);
End;

Function ConnectsPoints(ASegment: TGfxSegment; A, B: TGfxId): Boolean;
Begin
  Result := (ASegment.Kind <> gskCircle) And
    (((ASegment.PointAId = A) And (ASegment.PointBId = B)) Or
    ((ASegment.PointAId = B) And (ASegment.PointBId = A)));
End;

Procedure TGfxSegment.SetGeometry(AKind: TGfxSegmentKind; APointA, APointB,
  AControlPoint: TGfxId; AControlPoint2: TGfxId);
Var
  Area: TGfxArea;
  I: Integer;
  StopsBeingCircle: Boolean;
Begin
  Layer.CheckGeometryPoints(AKind, APointA, APointB, AControlPoint, AControlPoint2);
  StopsBeingCircle := (FKind = gskCircle) And (AKind <> gskCircle);
  If StopsBeingCircle Then Begin
    ClearFillGradient;
    FFill := Default(TGfxFill);
  End;
  FKind := AKind;
  FPointAId := APointA;
  FPointBId := APointB;
  FControlPointId := AControlPoint;
  FControlPoint2Id := AControlPoint2;
  For Area In Layer.FAreas Do
    For I := 0 To High(Area.FBoundary) Do
      With Area.FBoundary[I] Do
        If (SegmentId = Id) And Not ConnectsPoints(Self, PointAId, PointBId) Then
          SegmentId := GfxNoId;
  If StopsBeingCircle Then Layer.PruneCutouts;
End;

Function TGfxFillObject.SupportsFill: Boolean;
Begin
  Result := True;
End;

Function TGfxFillObject.UsesFillPoint(AId: TGfxId): Boolean;
Begin
  Result := (AId <> GfxNoId) And ((AId = FFillStartId) Or (AId = FFillEndId));
End;

Procedure TGfxFillObject.RequireFill;
Begin
  If Not SupportsFill Then
    Raise EGfxModelError.Create('Only areas and circle segments support fills.');
End;

Procedure TGfxFillObject.SetFill(Const AValue: TGfxFill);
Begin
  RequireFill;
  FFill := AValue;
End;

Procedure TGfxFillObject.CopyFillTo(ATarget: TGfxFillObject; AStartId, AEndId: TGfxId);
Begin
  ATarget.FFill := FFill;
  ATarget.FFillKind := FFillKind;
  ATarget.FFillGradient := Copy(FFillGradient);
  ATarget.FFillStartId := AStartId;
  ATarget.FFillEndId := AEndId;
  ATarget.FGradientOffset := FGradientOffset;
  ATarget.FEdgeWidth := FEdgeWidth;
End;

Function TGfxFillObject.GetFillGradient: TGfxGradient;
Begin
  Result := Copy(FFillGradient);
End;

Procedure TGfxFillObject.SetGradientFill(AKind: TGfxFillKind; AStartId, AEndId: TGfxId;
  Const AStops: TGfxGradient);
Begin
  RequireFill;
  If AKind = gfkSolid Then
    Raise EGfxModelError.Create('Solid fills do not accept color stops.');
  If AKind = gfkEdge Then Begin
    If (AStartId <> GfxNoId) Or (AEndId <> GfxNoId) Then
      Raise EGfxModelError.Create('Edge-distance gradients do not use control points.');
  End
  Else Begin
    If AStartId = AEndId Then
      Raise EGfxModelError.Create('The fill gradient requires two distinct points.');
    Layer.RequirePoint(AStartId);
    Layer.RequirePoint(AEndId);
  End;
  If Length(AStops) = 0 Then
    Raise EGfxModelError.Create('A gradient fill requires color stops.');
  GfxValidateGradient(AStops);
  FFillGradient := Copy(AStops);
  FFillKind := AKind;
  FFillStartId := AStartId;
  FFillEndId := AEndId;
  If AKind <> gfkEdge Then FEdgeWidth := GfxDefaultEdgeWidth;
End;

Procedure TGfxFillObject.ClearFillGradient;
Begin
  FFillGradient := Nil;
  FFillKind := gfkSolid;
  FFillStartId := GfxNoId;
  FFillEndId := GfxNoId;
  FGradientOffset := 0;
  FEdgeWidth := GfxDefaultEdgeWidth;
End;

Procedure TGfxFillObject.SetGradientOffset(AValue: Double);
Begin
  RequireFill;
  GfxRequireFinite(AValue, 'Gradient offset');
  FGradientOffset := AValue;
End;

Procedure TGfxFillObject.SetEdgeWidth(AValue: Double);
Begin
  RequireFill;
  GfxValidateEdgeWidth(AValue);
  FEdgeWidth := AValue;
End;

Function TGfxArea.GetBoundaryCount: Integer;
Begin
  Result := Length(FBoundary);
End;

Function TGfxArea.GetBoundary(AIndex: Integer): TGfxBoundaryEdge;
Begin
  CheckIndex(AIndex, BoundaryCount);
  Result := FBoundary[AIndex];
End;

Function TGfxArea.BoundarySegment(AIndex: Integer): TGfxSegment;
Var
  Edge: TGfxBoundaryEdge;
Begin
  Result := Nil;
  Edge := Boundary[AIndex];
  If Edge.SegmentId = GfxNoId Then Exit;
  Result := Layer.RequireSegment(Edge.SegmentId);
End;

Procedure TGfxArea.Reverse;
Var
  I, J: Integer;
  Temp: TGfxBoundaryEdge;
Begin
  For I := 0 To (BoundaryCount Div 2) - 1 Do Begin
    J := High(FBoundary) - I;
    Temp := FBoundary[I];
    FBoundary[I] := FBoundary[J];
    FBoundary[J] := Temp;
  End;
  For I := 0 To High(FBoundary) Do
    FBoundary[I].Reversed := Not FBoundary[I].Reversed;
End;

Function TGfxArea.UsesPoint(AId: TGfxId; AIncludeLinkedControls: Boolean): Boolean;
Var
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  I: Integer;
Begin
  For I := 0 To High(FBoundary) Do Begin
    Edge := FBoundary[I];
    If (AId = Edge.PointAId) Or (AId = Edge.PointBId) Or
      ((Edge.Kind = gskArc) And (AId = Edge.ControlPointId)) Then
      Exit(True);
    If AIncludeLinkedControls Then Begin
      Segment := BoundarySegment(I);
      If (Segment <> Nil) And Segment.UsesPoint(AId) Then Exit(True);
    End;
  End;
  Result := False;
End;

Function TGfxArea.PointIds(AIncludeLinkedControls: Boolean): TGfxIdArray;
Var
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  I: Integer;
Begin
  Result := Nil;
  For Edge In FBoundary Do Begin
    AppendUniqueId(Result, GfxEdgeStartId(Edge));
    If Edge.Kind = gskArc Then AppendUniqueId(Result, Edge.ControlPointId);
    If Edge.Kind = gskCircle Then AppendUniqueId(Result, Edge.PointBId);
  End;
  If AIncludeLinkedControls Then
    For I := 0 To High(FBoundary) Do Begin
      Segment := BoundarySegment(I);
      If Segment = Nil Then Continue;
      If Segment.Kind In [gskArc, gskBezier] Then
        AppendUniqueId(Result, Segment.ControlPointId);
      If Segment.Kind = gskBezier Then
        AppendUniqueId(Result, Segment.ControlPoint2Id);
    End;
End;

Procedure TGfxArea.ReplacePoint(AOldId, ANewId: TGfxId);
Var
  I: Integer;
Begin
  If Not UsesPoint(AOldId, False) Then
    Raise EGfxModelError.CreateFmt('Area "%s" does not use point %d.', [Name, AOldId]);
  Layer.RequirePoint(ANewId);
  If AOldId = ANewId Then Exit;
  For I := 0 To High(FBoundary) Do Begin
    If (FBoundary[I].PointAId = AOldId) Or (FBoundary[I].PointBId = AOldId) Then
      FBoundary[I].SegmentId := GfxNoId;
    If FBoundary[I].PointAId = AOldId Then FBoundary[I].PointAId := ANewId;
    If FBoundary[I].PointBId = AOldId Then FBoundary[I].PointBId := ANewId;
    If FBoundary[I].ControlPointId = AOldId Then FBoundary[I].ControlPointId := ANewId;
  End;
End;

Function TGfxArea.CanEditContourPoints: Boolean;
Var
  I: Integer;
  Segment: TGfxSegment;
Begin
  If BoundaryCount < 3 Then Exit(False);
  For I := 0 To High(FBoundary) Do Begin
    If FBoundary[I].Kind <> gskLine Then Exit(False);
    Segment := BoundarySegment(I);
    If (Segment <> Nil) And (Segment.Kind <> gskLine) Then Exit(False);
  End;
  Result := Length(PointIds(False)) = BoundaryCount;
End;

Function TGfxArea.RequireContourPointIndex(AId: TGfxId): Integer;
Var
  I: Integer;
Begin
  If Not CanEditContourPoints Then
    Raise EGfxModelError.Create('Point insertion and removal require a straight contour with distinct points.');
  For I := 0 To High(FBoundary) Do
    If GfxEdgeStartId(FBoundary[I]) = AId Then Exit(I);
  Raise EGfxModelError.CreateFmt('Area "%s" does not use point %d.', [Name, AId]);
End;

Procedure TGfxArea.InsertPointAfter(AAfterId, ANewId: TGfxId);
Var
  Index, I: Integer;
  NextId: TGfxId;
Begin
  Index := RequireContourPointIndex(AAfterId);
  Layer.RequirePoint(ANewId);
  If UsesPoint(ANewId) Then
    Raise EGfxModelError.Create('That point is already part of the area.');
  NextId := GfxEdgeStartId(FBoundary[(Index + 1) Mod BoundaryCount]);
  SetLength(FBoundary, BoundaryCount + 1);
  For I := High(FBoundary) Downto Index + 2 Do
    FBoundary[I] := FBoundary[I - 1];
  FBoundary[Index] := GfxBoundaryEdge(gskLine, AAfterId, ANewId);
  FBoundary[Index + 1] := GfxBoundaryEdge(gskLine, ANewId, NextId);
End;

Procedure TGfxArea.RemoveContourPoint(AId: TGfxId);
Var
  Index, Previous, Next, I: Integer;
Begin
  Index := RequireContourPointIndex(AId);
  If BoundaryCount <= 3 Then
    Raise EGfxModelError.Create('An area must keep at least three contour points.');
  Previous := (Index + BoundaryCount - 1) Mod BoundaryCount;
  Next := (Index + 1) Mod BoundaryCount;
  FBoundary[Previous] := GfxBoundaryEdge(gskLine, GfxEdgeStartId(FBoundary[Previous]),
    GfxEdgeStartId(FBoundary[Next]));
  For I := Index To High(FBoundary) - 1 Do
    FBoundary[I] := FBoundary[I + 1];
  SetLength(FBoundary, BoundaryCount - 1);
End;

Constructor TGfxLayer.Create(ADocument: TGfxDocument; Const AName: String);
Begin
  Inherited Create;
  FDocument := ADocument;
  FName := AName;
  FVisible := True;
  FAntialiasing := gaaNone;
End;

Destructor TGfxLayer.Destroy;
Var
  I: Integer;
Begin
  For I := 0 To High(FAreas) Do
    FAreas[I].Free;
  For I := 0 To High(FSegments) Do
    FSegments[I].Free;
  For I := 0 To High(FPoints) Do
    FPoints[I].Free;
  Inherited Destroy;
End;

Procedure TGfxLayer.SetName(Const AValue: String);
Var
  NewName: String;
Begin
  NewName := NormalizeGfxName(AValue);
  FDocument.CheckLayerName(NewName, Self);
  FDocument.RenameAnimationTargets(Self, GfxNoId, NewName);
  FName := NewName;
End;

Procedure TGfxLayer.SetVisible(AValue: Boolean);
Var
  Index: Integer;
Begin
  If FVisible = AValue Then Exit;
  Index := FDocument.IndexOfLayer(Self);
  FVisible := AValue;
  If Not AValue And (FDocument.FActiveLayerIndex = Index) Then
    FDocument.FActiveLayerIndex := FDocument.VisibleNeighbor(Index)
  Else If AValue And (FDocument.FActiveLayerIndex = GfxNoLayer) Then
    FDocument.FActiveLayerIndex := Index;
End;

Function TGfxLayer.GetPointCount: Integer;
Begin
  Result := Length(FPoints);
End;

Function TGfxLayer.GetSegmentCount: Integer;
Begin
  Result := Length(FSegments);
End;

Function TGfxLayer.GetAreaCount: Integer;
Begin
  Result := Length(FAreas);
End;

Function TGfxLayer.GetPoint(AIndex: Integer): TGfxPoint;
Begin
  CheckIndex(AIndex, PointCount);
  Result := FPoints[AIndex];
End;

Function TGfxLayer.GetSegment(AIndex: Integer): TGfxSegment;
Begin
  CheckIndex(AIndex, SegmentCount);
  Result := FSegments[AIndex];
End;

Function TGfxLayer.GetArea(AIndex: Integer): TGfxArea;
Begin
  CheckIndex(AIndex, AreaCount);
  Result := FAreas[AIndex];
End;

Function TGfxLayer.FindObject(AId: TGfxId): TGfxObject;
Var
  I: Integer;
Begin
  For I := 0 To High(FPoints) Do
    If FPoints[I].Id = AId Then Exit(FPoints[I]);
  For I := 0 To High(FSegments) Do
    If FSegments[I].Id = AId Then Exit(FSegments[I]);
  For I := 0 To High(FAreas) Do
    If FAreas[I].Id = AId Then Exit(FAreas[I]);
  Result := Nil;
End;

Function TGfxLayer.FindObjectByName(Const AName: String): TGfxObject;
Var
  I: Integer;
  Key: String;
Begin
  Key := GfxNameKey(AName);
  For I := 0 To High(FPoints) Do
    If GfxNameKey(FPoints[I].Name) = Key Then Exit(FPoints[I]);
  For I := 0 To High(FSegments) Do
    If GfxNameKey(FSegments[I].Name) = Key Then Exit(FSegments[I]);
  For I := 0 To High(FAreas) Do
    If GfxNameKey(FAreas[I].Name) = Key Then Exit(FAreas[I]);
  Result := Nil;
End;

Procedure TGfxLayer.CheckName(Const AName: String; AExcept: TGfxObject);
Var
  Existing: TGfxObject;
Begin
  Existing := FindObjectByName(AName);
  If (Existing <> Nil) And (Existing <> AExcept) Then
    Raise EGfxModelError.CreateFmt('Name "%s" already exists in layer "%s".',
      [AName, Name]);
End;

Function TGfxLayer.RequirePoint(AId: TGfxId): TGfxPoint;
Var
  Item: TGfxObject;
Begin
  Item := FindObject(AId);
  If Not (Item Is TGfxPoint) Then
    Raise EGfxModelError.CreateFmt('Point %d does not exist in layer "%s".',
      [AId, Name]);
  Result := TGfxPoint(Item);
End;

Function TGfxLayer.RequireSegment(AId: TGfxId): TGfxSegment;
Var
  Item: TGfxObject;
Begin
  Item := FindObject(AId);
  If Not (Item Is TGfxSegment) Then
    Raise EGfxModelError.CreateFmt('Segment %d does not exist in layer "%s".',
      [AId, Name]);
  Result := TGfxSegment(Item);
End;

Function TGfxLayer.AddPoint(Const APosition: TGfxPosition;
  Const AName: String): TGfxPoint;
Var
  Position: TGfxPosition;
  NewName: String;
  NewId: TGfxId;
Begin
  Position := GfxClampPosition(APosition);
  NewName := FDocument.PrepareName(gnPoint, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxPoint.Create(Self, NewId, NewName);
  Try
    Result.FPosition := Position;
    SetLength(FPoints, PointCount + 1);
    FPoints[High(FPoints)] := Result;
  Except
    Result.Free;
    Raise;
  End;
End;

Procedure TGfxLayer.DeletePoint(AId: TGfxId);
Var
  P: TGfxPoint;
  I, Kept, Index: Integer;
Begin
  P := RequirePoint(AId);
  Kept := 0;
  For I := 0 To High(FAreas) Do
    If FAreas[I].UsesPoint(AId) Then
      FAreas[I].Free
    Else Begin
      If FAreas[I].UsesFillPoint(AId) Then
        FAreas[I].ClearFillGradient;
      FAreas[Kept] := FAreas[I];
      Inc(Kept);
    End;
  SetLength(FAreas, Kept);
  Kept := 0;
  For I := 0 To High(FSegments) Do
    If FSegments[I].UsesPoint(AId) Then
      FSegments[I].Free
    Else Begin
      If FSegments[I].UsesFillPoint(AId) Then FSegments[I].ClearFillGradient;
      FSegments[Kept] := FSegments[I];
      Inc(Kept);
    End;
  SetLength(FSegments, Kept);
  PruneCutouts;
  Index := 0;
  While FPoints[Index] <> P Do
    Inc(Index);
  For I := Index To High(FPoints) - 1 Do
    FPoints[I] := FPoints[I + 1];
  SetLength(FPoints, Length(FPoints) - 1);
  P.Free;
End;

Type
  TSelectionCoverage = (scNone, scPartial, scComplete);

Function TGfxLayer.ReflectPoints(Const APoints: TGfxIdArray;
  Const ACenter: TGfxPosition): TGfxIdArray;
Begin
  Result := CopyReflectedPoints(APoints, ACenter, ACenter, False);
End;

Function TGfxLayer.ReflectPoints(Const APoints: TGfxIdArray;
  Const AAxisStart, AAxisEnd: TGfxPosition): TGfxIdArray;
Begin
  Result := CopyReflectedPoints(APoints, AAxisStart, AAxisEnd, True);
End;

Function TGfxLayer.CopyReflectedPoints(Const APoints: TGfxIdArray;
  Const AOrigin, AAxisPoint: TGfxPosition; AAcrossAxis: Boolean): TGfxIdArray;
Var
  Copies: Array Of TGfxPosition;
  P: TGfxPosition;
  Direction, Projection: TVector2;
  DX, DY, Distance: Double;
  I: Integer;
Begin
  GfxRequireFinite(AOrigin.X, 'Reflection origin X');
  GfxRequireFinite(AOrigin.Y, 'Reflection origin Y');
  Direction := V2(0, 0);
  If AAcrossAxis Then Begin
    DX := AAxisPoint.X - AOrigin.X;
    DY := AAxisPoint.Y - AOrigin.Y;
    GfxRequireFinite(DX, 'Reflection axis X');
    GfxRequireFinite(DY, 'Reflection axis Y');
    Distance := Hypot(DX, DY);
    If Distance = 0 Then
      Raise EGfxModelError.Create('The reflection axis needs two distinct positions.');
    Direction := V2(DX / Distance, DY / Distance);
  End;
  Copies := Nil;
  SetLength(Copies, Length(APoints));
  For I := 0 To High(APoints) Do Begin
    P := RequirePoint(APoints[I]).Position;
    If AAcrossAxis Then Begin
      Projection := CalculatePlumbFootPoint(V2(P.X - AOrigin.X, P.Y - AOrigin.Y),
        V2(0, 0), Direction);
      Copies[I] := GfxClampPosition(GfxPosition(
        2 * (AOrigin.X + Projection.X) - P.X, 2 * (AOrigin.Y + Projection.Y) - P.Y));
    End
    Else
      Copies[I] := GfxClampPosition(GfxPosition(2 * AOrigin.X - P.X, 2 * AOrigin.Y - P.Y));
  End;
  Result := Nil;
  SetLength(Result, Length(Copies));
  For I := 0 To High(Copies) Do Result[I] := AddPoint(Copies[I]).Id;
End;

Function IndexOfId(Const AIds: TGfxIdArray; AId: TGfxId): Integer;
Var
  I: Integer;
Begin
  For I := 0 To High(AIds) Do
    If AIds[I] = AId Then Exit(I);
  Result := -1;
End;

Function TGfxArea.CutoutIds: TGfxIdArray;
Begin
  Result := Copy(FCutoutIds);
End;

Function TGfxArea.CanUseCutout(AObject: TGfxObject): Boolean;
Begin
  Result := (AObject Is TGfxFillObject) And (AObject <> Self) And
    (AObject.Layer = Layer) And TGfxFillObject(AObject).SupportsFill And
    (Not (AObject Is TGfxArea) Or (Length(TGfxArea(AObject).FCutoutIds) = 0));
End;

Function TGfxArea.SetCutouts(Const AIds: TGfxIdArray): Boolean;
Var
  I: Integer;
  CutoutId: TGfxId;
  Same: Boolean;
Begin
  If (Length(AIds) > 0) And Layer.IsCutout(Self.Id) Then
    Raise EGfxModelError.CreateFmt('Cutout area "%s" cannot have cutouts of its own.', [Name]);
  Same := Length(AIds) = Length(FCutoutIds);
  For I := 0 To High(AIds) Do Begin
    CutoutId := AIds[I];
    If Not CanUseCutout(Layer.FindObject(CutoutId)) Then
      Raise EGfxModelError.CreateFmt('Object %d cannot cut area "%s". Select an area without cutouts or a circle on the same layer.', [CutoutId, Name]);
    If IndexOfId(AIds, CutoutId) <> I Then
      Raise EGfxModelError.CreateFmt('Duplicate cutout ID %d.', [CutoutId]);
    If Same Then Same := IndexOfId(FCutoutIds, CutoutId) >= 0;
  End;
  Result := Not Same;
  If Result Then FCutoutIds := Copy(AIds);
End;

Function TGfxLayer.IsCutout(AId: TGfxId): Boolean;
Var
  Area: TGfxArea;
Begin
  For Area In FAreas Do
    If IndexOfId(Area.FCutoutIds, AId) >= 0 Then Exit(True);
  Result := False;
End;

Procedure TGfxLayer.PruneCutouts;
Var
  Area: TGfxArea;
  I, Kept: Integer;
Begin
  For Area In FAreas Do Begin
    Kept := 0;
    For I := 0 To High(Area.FCutoutIds) Do
      If Area.CanUseCutout(FindObject(Area.FCutoutIds[I])) Then Begin
        Area.FCutoutIds[Kept] := Area.FCutoutIds[I];
        Inc(Kept);
      End;
    SetLength(Area.FCutoutIds, Kept);
  End;
End;

Function SelectionCoverage(Const ASelected, ARequired: TGfxIdArray): TSelectionCoverage;
Var
  Id: TGfxId;
  Selected, Missing: Boolean;
Begin
  Selected := False;
  Missing := False;
  For Id In ARequired Do
    If Id <> GfxNoId Then Begin
      If IndexOfId(ASelected, Id) >= 0 Then Selected := True
      Else Missing := True;
    End;
  If Not Selected Then Exit(scNone);
  If Missing Then Exit(scPartial);
  Result := scComplete;
End;

Function SegmentSelection(S: TGfxSegment; Const APoints: TGfxIdArray): TSelectionCoverage;
Begin
  Result := SelectionCoverage(APoints, TGfxIdArray.Create(S.PointAId, S.PointBId,
    S.ControlPointId, S.ControlPoint2Id, S.FillStartId, S.FillEndId));
End;

Function AreaSelection(A: TGfxArea; Const APoints: TGfxIdArray): TSelectionCoverage;
Begin
  Result := SelectionCoverage(APoints, Concat(A.PointIds,
    TGfxIdArray.Create(A.FillStartId, A.FillEndId)));
End;

Procedure TGfxLayer.CountPartialSelection(Const APoints: TGfxIdArray; Out ASegments, AAreas: Integer);
Var
  S: TGfxSegment;
  A: TGfxArea;
Begin
  ASegments := 0;
  AAreas := 0;
  For S In FSegments Do
    If SegmentSelection(S, APoints) = scPartial Then Inc(ASegments);
  For A In FAreas Do
    If AreaSelection(A, APoints) = scPartial Then Inc(AAreas);
End;

Function TGfxLayer.CopySelectionTo(ADestination: TGfxLayer; Const APoints: TGfxIdArray): TGfxIdArray;
Var
  OldSegments, NewSegments, OldAreas, NewAreas, Cutouts, ResultIds: TGfxIdArray;
  P: TGfxPoint;
  S, NewSegment: TGfxSegment;
  A, NewArea: TGfxArea;
  Boundary: TGfxBoundary;
  I, J: Integer;
  Id: TGfxId;

  Function AvailableName(AObject: TGfxObject): String;
  Begin
    Result := AObject.Name;
    If ADestination.FindObjectByName(Result) <> Nil Then Result := '';
  End;

  Function Remap(AId: TGfxId; Const AOld, ANew: TGfxIdArray): TGfxId;
  Var
    Index: Integer;
  Begin
    If AId = GfxNoId Then Exit(GfxNoId);
    Index := IndexOfId(AOld, AId);
    If Index < 0 Then Raise EGfxModelError.CreateFmt('Missing copied object %d.', [AId]);
    Result := ANew[Index];
  End;

  Function NewPoint(AId: TGfxId): TGfxId;
  Begin
    Result := Remap(AId, APoints, ResultIds);
  End;

Begin
  If ADestination = Self Then
    Raise EGfxModelError.Create('Copy selection requires a separate destination layer.');
  ResultIds := Nil;
  SetLength(ResultIds, Length(APoints));
  For I := 0 To High(APoints) Do Begin
    P := RequirePoint(APoints[I]);
    ResultIds[I] := ADestination.AddPoint(P.Position, AvailableName(P)).Id;
  End;
  OldSegments := Nil;
  NewSegments := Nil;
  For S In FSegments Do
    If SegmentSelection(S, APoints) = scComplete Then Begin
      NewSegment := ADestination.AddSegment(S.Kind, NewPoint(S.PointAId), NewPoint(S.PointBId),
        NewPoint(S.ControlPointId), NewPoint(S.ControlPoint2Id), S.Stroke, AvailableName(S));
      NewSegment.StrokeGradient := S.StrokeGradient;
      NewSegment.StrokeGradientOffset := S.StrokeGradientOffset;
      NewSegment.StartCap := S.StartCap;
      NewSegment.EndCap := S.EndCap;
      NewSegment.Wave := S.Wave;
      S.CopyFillTo(NewSegment, NewPoint(S.FillStartId), NewPoint(S.FillEndId));
      AppendId(OldSegments, S.Id);
      AppendId(NewSegments, NewSegment.Id);
    End;
  Boundary := Nil;
  OldAreas := Nil;
  NewAreas := Nil;
  For A In FAreas Do
    If AreaSelection(A, APoints) = scComplete Then Begin
      SetLength(Boundary, A.BoundaryCount);
      For J := 0 To High(Boundary) Do Begin
        Boundary[J] := A.Boundary[J];
        Boundary[J].PointAId := NewPoint(Boundary[J].PointAId);
        Boundary[J].PointBId := NewPoint(Boundary[J].PointBId);
        Boundary[J].ControlPointId := NewPoint(Boundary[J].ControlPointId);
        Boundary[J].SegmentId := Remap(Boundary[J].SegmentId, OldSegments, NewSegments);
      End;
      NewArea := ADestination.AddArea(Boundary, A.Fill, AvailableName(A));
      A.CopyFillTo(NewArea, NewPoint(A.FillStartId), NewPoint(A.FillEndId));
      AppendId(OldAreas, A.Id);
      AppendId(NewAreas, NewArea.Id);
    End;
  For I := 0 To High(OldAreas) Do Begin
    A := TGfxArea(FindObject(OldAreas[I]));
    NewArea := TGfxArea(ADestination.FindObject(NewAreas[I]));
    Cutouts := Nil;
    For Id In A.FCutoutIds Do Begin
      J := IndexOfId(OldAreas, Id);
      If J >= 0 Then AppendId(Cutouts, NewAreas[J])
      Else Begin
        J := IndexOfId(OldSegments, Id);
        If J >= 0 Then AppendId(Cutouts, NewSegments[J]);
      End;
    End;
    NewArea.SetCutouts(Cutouts);
  End;
  Result := ResultIds;
End;

Procedure TGfxLayer.DeleteSelection(Const APoints: TGfxIdArray);
Var
  Id: TGfxId;
  I, Kept, LayerIndex: Integer;
Begin
  For Id In APoints Do RequirePoint(Id);
  Kept := 0;
  For I := 0 To High(FAreas) Do
    If AreaSelection(FAreas[I], APoints) <> scNone Then FAreas[I].Free
    Else Begin
      FAreas[Kept] := FAreas[I];
      Inc(Kept);
    End;
  SetLength(FAreas, Kept);
  PruneCutouts;
  For Id In APoints Do DeletePoint(Id);
  LayerIndex := FDocument.IndexOfLayer(Self);
  For I := 0 To High(FDocument.FReferences) Do
    If (FDocument.FReferences[I].LayerIndex = LayerIndex) And
      (FindObject(FDocument.FReferences[I].ObjectId) = Nil) Then
      FDocument.FReferences[I].LayerIndex := GfxNoLayer;
End;

Function TGfxLayer.AddSegment(AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId; Const AStroke: TGfxStroke;
  Const AName: String): TGfxSegment;
Var
  Stroke: TGfxStroke;
  NewName: String;
  NewId: TGfxId;
Begin
  CheckGeometryPoints(AKind, APointA, APointB, AControlPoint, AControlPoint2);
  Stroke := GfxNormalizeStroke(AStroke);
  NewName := FDocument.PrepareName(gnSegment, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxSegment.Create(Self, NewId, NewName);
  Try
    Result.FKind := AKind;
    Result.FPointAId := APointA;
    Result.FPointBId := APointB;
    Result.FControlPointId := AControlPoint;
    Result.FControlPoint2Id := AControlPoint2;
    Result.FStroke := Stroke;
    Result.FStartCap := gckRound;
    Result.FEndCap := gckRound;
    Result.FWave := GfxDefaultWave;
    Result.FEdgeWidth := GfxDefaultEdgeWidth;
    SetLength(FSegments, SegmentCount + 1);
    FSegments[High(FSegments)] := Result;
  Except
    Result.Free;
    Raise;
  End;
End;

Function TGfxLayer.AddLine(APointA, APointB: TGfxId; Const AStroke: TGfxStroke;
  Const AName: String): TGfxSegment;
Begin
  Result := AddSegment(gskLine, APointA, APointB, GfxNoId, GfxNoId, AStroke, AName);
End;

Function TGfxLayer.AddArc(APointA, APointB, AControlPoint: TGfxId;
  Const AStroke: TGfxStroke; Const AName: String): TGfxSegment;
Begin
  Result := AddSegment(gskArc, APointA, APointB, AControlPoint, GfxNoId, AStroke, AName);
End;

Function TGfxLayer.AddCircle(ACenter, ARadiusPoint: TGfxId;
  Const AStroke: TGfxStroke; Const AName: String): TGfxSegment;
Begin
  Result := AddSegment(gskCircle, ACenter, ARadiusPoint, GfxNoId, GfxNoId, AStroke, AName);
End;

Function TGfxLayer.AddBezier(APointA, APointB, AControlPoint, AControlPoint2: TGfxId;
  Const AStroke: TGfxStroke; Const AName: String): TGfxSegment;
Begin
  Result := AddSegment(gskBezier, APointA, APointB, AControlPoint, AControlPoint2, AStroke, AName);
End;

Procedure TGfxLayer.CheckGeometryPoints(AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint, AControlPoint2: TGfxId);
Begin
  RequirePoint(APointA);
  RequirePoint(APointB);
  If AKind In [gskArc, gskBezier] Then
    RequirePoint(AControlPoint)
  Else If AControlPoint <> GfxNoId Then
    Raise EGfxModelError.Create('Only an arc or Bezier segment has a control point.');
  If AKind = gskBezier Then
    RequirePoint(AControlPoint2)
  Else If AControlPoint2 <> GfxNoId Then
    Raise EGfxModelError.Create('Only a Bezier segment has a second control point.');
End;

Procedure TGfxLayer.CheckBoundary(Const ABoundary: Array Of TGfxBoundaryEdge);
Var
  I: Integer;
  Edge: TGfxBoundaryEdge;
  FirstId, PreviousId, StartId: TGfxId;
Begin
  If Length(ABoundary) = 0 Then
    Raise EGfxModelError.Create('An area needs a closed boundary.');
  FirstId := GfxNoId;
  PreviousId := GfxNoId;
  For I := 0 To High(ABoundary) Do Begin
    Edge := ABoundary[I];
    If Edge.Kind = gskBezier Then
      Raise EGfxModelError.Create('Bezier segments are not supported in area boundaries.');
    If Edge.SegmentId <> GfxNoId Then Begin
      If Edge.Kind <> gskLine Then
        Raise EGfxModelError.Create('A linked boundary edge must have a straight fallback.');
      If Not ConnectsPoints(RequireSegment(Edge.SegmentId), Edge.PointAId, Edge.PointBId) Then
        Raise EGfxModelError.Create('A linked segment must connect the boundary endpoints.');
    End;
    CheckGeometryPoints(Edge.Kind, Edge.PointAId, Edge.PointBId, Edge.ControlPointId);
    If Edge.Kind = gskCircle Then Begin
      If Length(ABoundary) <> 1 Then
        Raise EGfxModelError.Create('A circle must be the only edge in an area.');
      Exit;
    End;
    StartId := GfxEdgeStartId(Edge);
    If I = 0 Then
      FirstId := StartId
    Else If StartId <> PreviousId Then
      Raise EGfxModelError.Create('Area edges must share their endpoint IDs.');
    If Edge.Reversed Then
      PreviousId := Edge.PointAId
    Else
      PreviousId := Edge.PointBId;
  End;
  If PreviousId <> FirstId Then
    Raise EGfxModelError.Create('The area boundary is not closed.');
End;

Function TGfxLayer.AddArea(Const ABoundary: Array Of TGfxBoundaryEdge;
  Const AFill: TGfxFill; Const AName: String): TGfxArea;
Var
  I: Integer;
  NewName: String;
  NewId: TGfxId;
Begin
  CheckBoundary(ABoundary);
  NewName := FDocument.PrepareName(gnArea, Self, AName);
  NewId := FDocument.AllocateId;
  Result := TGfxArea.Create(Self, NewId, NewName);
  Try
    SetLength(Result.FBoundary, Length(ABoundary));
    For I := 0 To High(ABoundary) Do
      Result.FBoundary[I] := ABoundary[I];
    Result.FFill := AFill;
    Result.FEdgeWidth := GfxDefaultEdgeWidth;
    SetLength(FAreas, AreaCount + 1);
    FAreas[High(FAreas)] := Result;
  Except
    Result.Free;
    Raise;
  End;
End;

Function TGfxLayer.HasOpenSegmentBetween(APointA, APointB: TGfxId): Boolean;
Var
  Segment: TGfxSegment;
Begin
  For Segment In FSegments Do
    If ConnectsPoints(Segment, APointA, APointB) Then Exit(True);
  Result := False;
End;

Function TGfxLayer.OpenSegmentsBetween(APointA, APointB: TGfxId): TGfxIdArray;
Var
  Segment: TGfxSegment;
Begin
  Result := Nil;
  For Segment In FSegments Do
    If ConnectsPoints(Segment, APointA, APointB) Then AppendId(Result, Segment.Id);
End;

Function TGfxLayer.TwoSegmentBoundary(AFirstId, ASecondId: TGfxId): TGfxBoundary;
Var
  First, Second: TGfxSegment;
  A, B: TGfxId;
Begin
  First := RequireSegment(AFirstId);
  Second := RequireSegment(ASecondId);
  A := First.PointAId;
  B := First.PointBId;
  If (First = Second) Or (First.Kind = gskCircle) Or (A = B) Or
    Not ConnectsPoints(Second, A, B) Then
    Raise EGfxModelError.Create('Choose two different segments with the same distinct endpoints.');
  If (First.Kind = gskLine) And (Second.Kind = gskLine) Then
    Raise EGfxModelError.Create('At least one boundary segment must be curved.');
  Result := Nil;
  SetLength(Result, 2);
  Result[0] := GfxBoundaryEdge(gskLine, A, B);
  Result[0].SegmentId := First.Id;
  Result[1] := GfxBoundaryEdge(gskLine, B, A);
  Result[1].SegmentId := Second.Id;
End;

Function TGfxLayer.PolygonBoundary(Const APointIds: Array Of TGfxId;
  ALinkSegments: Boolean): TGfxBoundary;
Var
  I, J: Integer;
  Segment: TGfxSegment;
Begin
  If Length(APointIds) < 3 Then
    Raise EGfxModelError.Create('A polygon needs at least three points.');
  Result := Nil;
  SetLength(Result, Length(APointIds));
  For I := 0 To High(APointIds) Do Begin
    RequirePoint(APointIds[I]);
    For J := 0 To I - 1 Do
      If APointIds[J] = APointIds[I] Then
        Raise EGfxModelError.Create('Each polygon point must occur only once.');
    Result[I] := GfxBoundaryEdge(gskLine, APointIds[I],
      APointIds[(I + 1) Mod Length(APointIds)]);
    If ALinkSegments Then
      For Segment In FSegments Do
        If ConnectsPoints(Segment, Result[I].PointAId, Result[I].PointBId) Then Begin
          If Result[I].SegmentId <> GfxNoId Then Begin
            Result[I].SegmentId := GfxNoId;
            Break;
          End;
          Result[I].SegmentId := Segment.Id;
        End;
  End;
End;

Function TGfxLayer.IncidentSegments(APointId: TGfxId): TGfxIdArray;
Var
  I: Integer;
Begin
  RequirePoint(APointId);
  Result := Nil;
  For I := 0 To High(FSegments) Do
    If FSegments[I].UsesPoint(APointId) Or FSegments[I].UsesFillPoint(APointId) Then
      AppendId(Result, FSegments[I].Id);
End;

Function TGfxLayer.IncidentAreas(APointId: TGfxId): TGfxIdArray;
Var
  I: Integer;
Begin
  RequirePoint(APointId);
  Result := Nil;
  For I := 0 To High(FAreas) Do
    If FAreas[I].UsesPoint(APointId) Then AppendId(Result, FAreas[I].Id);
End;

Function TGfxLayer.SelectionCandidates(Const APointIds: Array Of TGfxId;
  APreferExact: Boolean): TGfxIdArray;
Var
  SelectedIds, SegmentIds: TGfxIdArray;
  Id, ExactId: TGfxId;
  Segment: TGfxSegment;
  Area: TGfxArea;
  ExactCount: Integer;

  Function IsContained(Const ARequiredIds: Array Of TGfxId): Boolean;
  Var
    RequiredId: TGfxId;
    I: Integer;
  Begin
    If Length(ARequiredIds) > Length(SelectedIds) Then Exit(False);
    For RequiredId In ARequiredIds Do Begin
      I := 0;
      While (I < Length(SelectedIds)) And (SelectedIds[I] <> RequiredId) Do
        Inc(I);
      If I = Length(SelectedIds) Then Exit(False);
    End;
    Result := True;
  End;

  Procedure Consider(AId: TGfxId; Const ARequiredIds: Array Of TGfxId);
  Begin
    If Not IsContained(ARequiredIds) Then Exit;
    AppendId(Result, AId);
    If Length(ARequiredIds) = Length(SelectedIds) Then Begin
      ExactId := AId;
      Inc(ExactCount);
    End;
  End;

Begin
  Result := Nil;
  If Length(APointIds) = 0 Then Exit;
  SelectedIds := Nil;
  For Id In APointIds Do Begin
    RequirePoint(Id);
    AppendUniqueId(SelectedIds, Id);
  End;

  ExactCount := 0;
  ExactId := GfxNoId;
  For Id In SelectedIds Do
    Consider(Id, [Id]);
  For Segment In FSegments Do Begin
    SegmentIds := Nil;
    AppendGeometryPointIds(SegmentIds, Segment.Kind, Segment.PointAId,
      Segment.PointBId, Segment.ControlPointId, Segment.ControlPoint2Id);
    If (Segment.Kind In [gskArc, gskBezier]) And Not IsContained(SegmentIds) Then Begin
      SegmentIds := Nil;
      AppendUniqueId(SegmentIds, Segment.PointAId);
      AppendUniqueId(SegmentIds, Segment.PointBId);
    End;
    Consider(Segment.Id, SegmentIds);
  End;
  For Area In FAreas Do
    Consider(Area.Id, Area.PointIds);
  If APreferExact And (ExactCount = 1) Then Begin
    SetLength(Result, 1);
    Result[0] := ExactId;
  End;
End;

Function TGfxLayer.CloneFor(ADocument: TGfxDocument): TGfxLayer;
Var
  I: Integer;
Begin
  Result := TGfxLayer.Create(ADocument, FName);
  Try
    Result.FVisible := FVisible;
    Result.FAntialiasing := FAntialiasing;
    SetLength(Result.FPoints, PointCount);
    For I := 0 To High(FPoints) Do Begin
      Result.FPoints[I] := TGfxPoint.Create(Result, FPoints[I].Id, FPoints[I].Name);
      Result.FPoints[I].FPosition := FPoints[I].FPosition;
    End;
    SetLength(Result.FSegments, SegmentCount);
    For I := 0 To High(FSegments) Do Begin
      Result.FSegments[I] := TGfxSegment.Create(Result, FSegments[I].Id,
        FSegments[I].Name);
      Result.FSegments[I].FKind := FSegments[I].FKind;
      Result.FSegments[I].FPointAId := FSegments[I].FPointAId;
      Result.FSegments[I].FPointBId := FSegments[I].FPointBId;
      Result.FSegments[I].FControlPointId := FSegments[I].FControlPointId;
      Result.FSegments[I].FControlPoint2Id := FSegments[I].FControlPoint2Id;
      Result.FSegments[I].FStroke := FSegments[I].FStroke;
      Result.FSegments[I].FStartCap := FSegments[I].FStartCap;
      Result.FSegments[I].FEndCap := FSegments[I].FEndCap;
      Result.FSegments[I].FStrokeGradient := Copy(FSegments[I].FStrokeGradient);
      Result.FSegments[I].FStrokeGradientOffset := FSegments[I].FStrokeGradientOffset;
      Result.FSegments[I].FWave := FSegments[I].FWave;
      FSegments[I].CopyFillTo(Result.FSegments[I], FSegments[I].FillStartId,
        FSegments[I].FillEndId);
    End;
    SetLength(Result.FAreas, AreaCount);
    For I := 0 To High(FAreas) Do Begin
      Result.FAreas[I] := TGfxArea.Create(Result, FAreas[I].Id, FAreas[I].Name);
      Result.FAreas[I].FBoundary := Copy(FAreas[I].FBoundary, 0,
        FAreas[I].BoundaryCount);
      Result.FAreas[I].FCutoutIds := Copy(FAreas[I].FCutoutIds);
      FAreas[I].CopyFillTo(Result.FAreas[I], FAreas[I].FillStartId, FAreas[I].FillEndId);
    End;
  Except
    Result.Free;
    Raise;
  End;
End;

Constructor TGfxDocument.CreateEmpty;
Var
  Kind: TGfxNameKind;
Begin
  Inherited Create;
  FImageSize := GfxDefaultImageSize;
  FNextId := 1;
  For Kind := Low(TGfxNameKind) To High(TGfxNameKind) Do
    FNameCounters[Kind] := 1;
  FActiveLayerIndex := GfxNoLayer;
End;

Constructor TGfxDocument.Create;
Begin
  CreateEmpty;
  InsertLayer(0);
End;

Destructor TGfxDocument.Destroy;
Var
  I: Integer;
Begin
  For I := 0 To High(FLayers) Do
    FLayers[I].Free;
  Inherited Destroy;
End;

Function TGfxDocument.Clone: TGfxDocument;
Var
  I: Integer;
Begin
  Result := TGfxDocument.CreateEmpty;
  Try
    Result.FImageSize := FImageSize;
    Result.FNextId := FNextId;
    Result.FNameCounters := FNameCounters;
    Result.FActiveLayerIndex := FActiveLayerIndex;
    Result.FReferences := Copy(FReferences, 0, Length(FReferences));
    Result.FAnimationDraft := GetAnimationDraft;
    SetLength(Result.FLayers, LayerCount);
    For I := 0 To High(FLayers) Do
      Result.FLayers[I] := FLayers[I].CloneFor(Result);
  Except
    Result.Free;
    Raise;
  End;
End;

Function TGfxDocument.GetAnimationDraft: TGfxAnimationDraft;
Begin
  Result := FAnimationDraft;
  Result.Keyframes := Copy(FAnimationDraft.Keyframes);
End;

Procedure TGfxDocument.SetAnimationDraft(Const AValue: TGfxAnimationDraft);
Var
  I: Integer;
Begin
  If (AValue.FrameCount < 0) Or (AValue.FrameCount > GfxMaxAnimationFrames) Then
    Raise EGfxModelError.Create('Invalid animation frame count.');
  If (AValue.SheetColumns < 0) Or (AValue.SheetColumns > GfxMaxAnimationFrames) Then
    Raise EGfxModelError.Create('Invalid sprite sheet column count.');
  If (AValue.FrameCount = 0) And
    ((AValue.SheetColumns <> 0) Or (Length(AValue.Keyframes) <> 0)) Then
    Raise EGfxModelError.Create('Animation settings require a frame count.');
  FAnimationDraft := AValue;
  FAnimationDraft.Keyframes := Copy(AValue.Keyframes);
  For I := 0 To High(FAnimationDraft.Keyframes) Do
    BindAnimationTarget(FAnimationDraft.Keyframes[I]);
End;

Procedure TGfxDocument.BindAnimationTarget(Var AKeyframe: TGfxKeyframeDraft);
Var
  Dot: SizeInt;
Begin
  If AKeyframe.HasTargetReference Then Exit;
  Dot := LastDelimiter('.', AKeyframe.Target);
  If Dot = 0 Then Exit;
  Try
    AKeyframe.TargetReference := ResolveAnimationPath(Trim(Copy(AKeyframe.Target, 1, Dot - 1)));
    AKeyframe.HasTargetReference := True;
  Except
    // Incomplete or invalid draft text is allowed; evaluation reports its row error.
    On EGfxModelError Do Exit;
  End;
End;

Procedure TGfxDocument.RenameAnimationTargets(ALayer: TGfxLayer; AObjectId: TGfxId;
  Const ANewName: String);

Var
  I, LayerIndex: Integer;
  LayerEnd, ObjectEnd: SizeInt;
Begin
  LayerIndex := IndexOfLayer(ALayer);
  For I := 0 To High(FAnimationDraft.Keyframes) Do
    With FAnimationDraft.Keyframes[I] Do Begin
      If Not HasTargetReference Or (TargetReference.LayerIndex <> LayerIndex) Then Continue;
      LayerEnd := Pos('.', Target);
      If AObjectId = GfxNoId Then Begin
        If (TargetReference.ObjectId <> GfxNoId) And
          (ALayer.FindObject(TargetReference.ObjectId) = Nil) Then Continue;
        Target := ANewName + Copy(Target, LayerEnd, MaxInt);
      End
      Else If TargetReference.ObjectId = AObjectId Then Begin
        ObjectEnd := LastDelimiter('.', Target);
        Target := Copy(Target, 1, LayerEnd) + ANewName + Copy(Target, ObjectEnd, MaxInt);
      End;
    End;
End;

Function SameAnimationDraft(Const A, B: TGfxAnimationDraft): Boolean;
Var
  I: Integer;
Begin
  If (A.FrameCount <> B.FrameCount) Or (A.SheetColumns <> B.SheetColumns) Or
    (Length(A.Keyframes) <> Length(B.Keyframes)) Then Exit(False);
  For I := 0 To High(A.Keyframes) Do
    If (A.Keyframes[I].Target <> B.Keyframes[I].Target) Or
      (A.Keyframes[I].Frame <> B.Keyframes[I].Frame) Or
      (A.Keyframes[I].Value <> B.Keyframes[I].Value) Or
      (A.Keyframes[I].HasTargetReference <> B.Keyframes[I].HasTargetReference) Or
      (A.Keyframes[I].HasTargetReference And
      ((A.Keyframes[I].TargetReference.LayerIndex <> B.Keyframes[I].TargetReference.LayerIndex) Or
      (A.Keyframes[I].TargetReference.ObjectId <> B.Keyframes[I].TargetReference.ObjectId))) Then
      Exit(False);
  Result := True;
End;

Procedure TGfxLayer.CheckScale(AFactor: Double);
Var
  Segment: TGfxSegment;
Begin
  If AFactor <= 1 Then Exit;
  For Segment In FSegments Do Begin
    If Segment.Wave.Amplitude * AFactor > 1 Then
      Raise EGfxModelError.CreateFmt(
        'Scaling would make the wave on "%s" exceed the image width.', [Segment.Name]);
    If Segment.Stroke.Width >= MaxDouble / AFactor Then
      Raise EGfxModelError.CreateFmt(
        'Scaling would make the stroke on "%s" too wide.', [Segment.Name]);
  End;
End;

Function TGfxLayer.ScaleGeometry(AFactor: Double; AClampToCanvas: Boolean): Boolean;
Var
  P: TGfxPoint;
  Segment: TGfxSegment;
  Position: TGfxPosition;
  Stroke: TGfxStroke;
  Wave: TGfxWave;
Begin
  Result := False;
  If AFactor = 1 Then Exit;
  For P In FPoints Do Begin
    Position := GfxPosition(P.Position.X * AFactor, P.Position.Y * AFactor);
    If AClampToCanvas Then Position := GfxClampPosition(Position);
    Result := Result Or (Position.X <> P.Position.X) Or (Position.Y <> P.Position.Y);
    P.FPosition := Position;
  End;
  For Segment In FSegments Do Begin
    Stroke := Segment.Stroke;
    Wave := Segment.Wave;
    Stroke.Width := Stroke.Width * AFactor;
    Wave.Amplitude := Wave.Amplitude * AFactor;
    Result := Result Or (Stroke.Width <> Segment.Stroke.Width) Or
      (Wave.Amplitude <> Segment.Wave.Amplitude);
    Segment.Stroke := Stroke;
    Segment.Wave := Wave;
  End;
End;

Function TGfxDocument.ScaleGeometry(AFactor: Double): Boolean;
Var
  Layer: TGfxLayer;
Begin
  GfxRequireFinite(AFactor, 'Scale factor');
  If AFactor <= 0 Then
    Raise EGfxModelError.Create('Scale factor must be greater than zero.');
  For Layer In FLayers Do Layer.CheckScale(AFactor);
  Result := False;
  For Layer In FLayers Do
    If Layer.ScaleGeometry(AFactor, True) Then Result := True;
End;

Function TGfxLayer.RotateGeometry(ADegrees: Double; AClampToCanvas: Boolean): Boolean;
Var
  P: TGfxPoint;
  Rotation: TMatrix2x2;
  V: TVector2;
  Position: TGfxPosition;
Begin
  GfxRequireFinite(ADegrees, 'Rotation angle');
  Result := False;
  ADegrees := FMod(ADegrees, 360.0);
  If ADegrees = 0 Then Exit;

  // The library matrix turns clockwise when applied to a Y-up vector.
  Rotation := CalculateRotationMatrix(-ADegrees);
  For P In FPoints Do Begin
    V := Rotation * V2(P.Position.X, P.Position.Y);
    Position := GfxPosition(V.X, V.Y);
    If AClampToCanvas Then Position := GfxClampPosition(Position);
    Result := Result Or (Position.X <> P.Position.X) Or (Position.Y <> P.Position.Y);
    P.FPosition := Position;
  End;
End;

Function TGfxDocument.RotateGeometry(ADegrees: Double; AClampToCanvas: Boolean): Boolean;
Var
  Layer: TGfxLayer;
Begin
  Result := False;
  For Layer In FLayers Do
    If Layer.RotateGeometry(ADegrees, AClampToCanvas) Then Result := True;
End;

Procedure TGfxLayer.TransformAnimationGeometry(AScale, ARotation: Double);
Begin
  GfxRequireFinite(AScale, 'Scale factor');
  GfxRequireFinite(ARotation, 'Rotation angle');
  If (AScale <= 0) Or (AScale > GfxMaxAnimationScale) Then
    Raise EGfxModelError.CreateFmt('Combined scale must be greater than zero and at most %d.',
      [GfxMaxAnimationScale]);
  CheckScale(AScale);
  ScaleGeometry(AScale, False);
  RotateGeometry(ARotation, False);
End;

Function TGfxDocument.AllocateId: TGfxId;
Begin
  If FNextId = High(TGfxId) Then
    Raise EGfxModelError.Create('The document ID counter is exhausted.');
  Result := FNextId;
  Inc(FNextId);
End;

Function TGfxDocument.PrepareName(AKind: TGfxNameKind; ALayer: TGfxLayer;
  Const AName: String): String;
Const
  Prefixes: Array[TGfxNameKind] Of String = ('Layer', 'Point', 'Segment', 'Area');
Var
  Taken: Boolean;
Begin
  If AName <> '' Then Begin
    Result := NormalizeGfxName(AName);
    If AKind = gnLayer Then
      CheckLayerName(Result, Nil)
    Else
      ALayer.CheckName(Result, Nil);
    Exit;
  End;
  Repeat
    If FNameCounters[AKind] = High(Int64) Then
      Raise EGfxModelError.Create('The document name counter is exhausted.');
    Result := Prefixes[AKind] + ' ' + IntToStr(FNameCounters[AKind]);
    Inc(FNameCounters[AKind]);
    If AKind = gnLayer Then
      Taken := FindLayerByName(Result) <> Nil
    Else
      Taken := ALayer.FindObjectByName(Result) <> Nil;
  Until Not Taken;
End;

Procedure TGfxDocument.CheckLayerName(Const AName: String; AExcept: TGfxLayer);
Var
  Existing: TGfxLayer;
Begin
  Existing := FindLayerByName(AName);
  If (Existing <> Nil) And (Existing <> AExcept) Then
    Raise EGfxModelError.CreateFmt('Layer name "%s" already exists.', [AName]);
End;

Function TGfxDocument.IndexOfLayer(ALayer: TGfxLayer): Integer;
Var
  I: Integer;
Begin
  For I := 0 To High(FLayers) Do
    If FLayers[I] = ALayer Then Exit(I);
  Raise EGfxModelError.Create('The layer does not belong to this document.');
End;

Function TGfxDocument.VisibleNeighbor(AIndex: Integer): Integer;
Var
  I: Integer;
Begin
  For I := AIndex - 1 Downto 0 Do
    If FLayers[I].Visible Then Exit(I);
  For I := AIndex + 1 To High(FLayers) Do
    If FLayers[I].Visible Then Exit(I);
  Result := GfxNoLayer;
End;

Procedure TGfxDocument.SetImageSize(AValue: Integer);
Begin
  If (AValue < GfxMinImageSize) Or (AValue > GfxMaxImageSize) Then
    Raise EGfxModelError.CreateFmt('Image size must be between %d and %d.',
      [GfxMinImageSize, GfxMaxImageSize]);
  FImageSize := AValue;
End;

Procedure TGfxDocument.SetActiveLayerIndex(AValue: Integer);
Begin
  If (AValue = GfxNoLayer) And (VisibleNeighbor(GfxNoLayer) = GfxNoLayer) Then Begin
    FActiveLayerIndex := GfxNoLayer;
    Exit;
  End;
  CheckIndex(AValue, LayerCount);
  If Not FLayers[AValue].Visible Then
    Raise EGfxModelError.Create('A hidden layer cannot become active.');
  FActiveLayerIndex := AValue;
End;

Function TGfxDocument.GetLayerCount: Integer;
Begin
  Result := Length(FLayers);
End;

Function TGfxDocument.GetLayer(AIndex: Integer): TGfxLayer;
Begin
  CheckIndex(AIndex, LayerCount);
  Result := FLayers[AIndex];
End;

Function TGfxDocument.GetNameCounter(AKind: TGfxNameKind): Int64;
Begin
  Result := FNameCounters[AKind];
End;

Procedure TGfxDocument.RemapReferenceLayers(AFromIndex, AToIndex: Integer);
Var
  I: Integer;

  Function Remap(AIndex: Integer): Integer;
  Begin
    Result := AIndex;
    If AIndex = GfxNoLayer Then Exit;
    If AFromIndex = GfxNoLayer Then Begin
      If AIndex >= AToIndex Then Inc(Result);
    End
    Else If AToIndex = GfxNoLayer Then Begin
      If AIndex = AFromIndex Then Result := GfxNoLayer
      Else If AIndex > AFromIndex Then Dec(Result);
    End
    Else
      Result := MovedIndex(AIndex, AFromIndex, AToIndex);
  End;

Begin
  For I := 0 To High(FReferences) Do
    FReferences[I].LayerIndex := Remap(FReferences[I].LayerIndex);
  For I := 0 To High(FAnimationDraft.Keyframes) Do
    With FAnimationDraft.Keyframes[I] Do
      If HasTargetReference Then TargetReference.LayerIndex := Remap(TargetReference.LayerIndex);
End;

Function TGfxDocument.InsertLayer(AIndex: Integer; Const AName: String): TGfxLayer;
Var
  I: Integer;
  NewName: String;
Begin
  CheckIndex(AIndex, LayerCount + 1);
  NewName := PrepareName(gnLayer, Nil, AName);
  Result := TGfxLayer.Create(Self, NewName);
  Try
    SetLength(FLayers, LayerCount + 1);
  Except
    Result.Free;
    Raise;
  End;
  For I := High(FLayers) Downto AIndex + 1 Do
    FLayers[I] := FLayers[I - 1];
  FLayers[AIndex] := Result;
  RemapReferenceLayers(GfxNoLayer, AIndex);
  If FActiveLayerIndex = GfxNoLayer Then
    FActiveLayerIndex := AIndex
  Else If FActiveLayerIndex >= AIndex Then
    Inc(FActiveLayerIndex);
End;

Procedure TGfxDocument.DeleteLayer(AIndex: Integer);
Var
  I: Integer;
Begin
  CheckIndex(AIndex, LayerCount);
  If LayerCount = 1 Then
    Raise EGfxModelError.Create('The last layer cannot be deleted.');
  If FActiveLayerIndex = AIndex Then
    FActiveLayerIndex := VisibleNeighbor(AIndex);
  If FActiveLayerIndex > AIndex Then Dec(FActiveLayerIndex);
  RemapReferenceLayers(AIndex, GfxNoLayer);
  FLayers[AIndex].Free;
  For I := AIndex To High(FLayers) - 1 Do
    FLayers[I] := FLayers[I + 1];
  SetLength(FLayers, LayerCount - 1);
End;

Procedure TGfxDocument.MoveLayer(AFromIndex, AToIndex: Integer);
Var
  I: Integer;
  Layer: TGfxLayer;
Begin
  CheckIndex(AFromIndex, LayerCount);
  CheckIndex(AToIndex, LayerCount);
  Layer := FLayers[AFromIndex];
  If AFromIndex < AToIndex Then
    For I := AFromIndex To AToIndex - 1 Do
      FLayers[I] := FLayers[I + 1]
  Else
    For I := AFromIndex Downto AToIndex + 1 Do
      FLayers[I] := FLayers[I - 1];
  FLayers[AToIndex] := Layer;
  FActiveLayerIndex := MovedIndex(FActiveLayerIndex, AFromIndex, AToIndex);
  RemapReferenceLayers(AFromIndex, AToIndex);
End;

Function TGfxDocument.FindLayerByName(Const AName: String): TGfxLayer;
Var
  I: Integer;
  Key: String;
Begin
  Key := GfxNameKey(AName);
  For I := 0 To High(FLayers) Do
    If GfxNameKey(FLayers[I].Name) = Key Then Exit(FLayers[I]);
  Result := Nil;
End;

Function TGfxDocument.ResolvePath(Const APath: String): TGfxReference;
Var
  LayerName, ObjectName: String;
  Layer: TGfxLayer;
  Item: TGfxObject;
Begin
  SplitGfxPath(APath, LayerName, ObjectName);
  Layer := FindLayerByName(LayerName);
  If Layer = Nil Then
    Raise EGfxModelError.CreateFmt('Unknown layer "%s".', [LayerName]);
  Item := Layer.FindObjectByName(ObjectName);
  If Item = Nil Then
    Raise EGfxModelError.CreateFmt('Unknown object "%s" in layer "%s".',
      [ObjectName, LayerName]);
  Result.LayerIndex := IndexOfLayer(Layer);
  Result.ObjectId := Item.Id;
End;

Function TGfxDocument.ResolveAnimationPath(Const APath: String): TGfxReference;
Var
  Layer: TGfxLayer;
Begin
  If Pos('.', APath) > 0 Then Exit(ResolvePath(APath));
  Layer := FindLayerByName(APath);
  If Layer = Nil Then Raise EGfxModelError.CreateFmt('Unknown layer "%s".', [APath]);
  Result.LayerIndex := IndexOfLayer(Layer);
  Result.ObjectId := GfxNoId;
End;

Function TGfxDocument.AddReference(Const APath: String): Integer;
Var
  Reference: TGfxReference;
Begin
  Reference := ResolvePath(APath);
  Result := Length(FReferences);
  SetLength(FReferences, Result + 1);
  FReferences[Result] := Reference;
End;

Function TGfxDocument.GetReferenceCount: Integer;
Begin
  Result := Length(FReferences);
End;

Function TGfxDocument.GetReference(AIndex: Integer): TGfxReference;
Begin
  CheckIndex(AIndex, ReferenceCount);
  Result := FReferences[AIndex];
End;

Function TGfxDocument.FindReferenceTarget(AIndex: Integer): TGfxObject;
Var
  Reference: TGfxReference;
Begin
  Reference := GetReference(AIndex);
  If Reference.LayerIndex = GfxNoLayer Then Exit(Nil);
  Result := GetLayer(Reference.LayerIndex).FindObject(Reference.ObjectId);
End;

Function TGfxDocument.ReferencePath(AIndex: Integer): String;
Var
  Item: TGfxObject;
Begin
  Item := FindReferenceTarget(AIndex);
  If Item = Nil Then
    Raise EGfxModelError.Create('The reference target is missing.');
  Result := Item.Layer.Name + '.' + Item.Name;
End;

End.

