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

const
  GfxJSONVersion = 6;
  CounterKeys: array[TGfxNameKind] of String = ('layer', 'point', 'segment', 'area');
  SegmentKeys: array[TGfxSegmentKind] of String = ('line', 'arc', 'circle', 'bezier');
  AntialiasingKeys: array[TGfxAntialiasing] of String = ('none', '2x2', '4x4', '8x8');
  BooleanTokens: array[Boolean] of String = ('false', 'true');

function JSONNumberFormat: TFormatSettings;
begin
  Result := DefaultFormatSettings;
  Result.DecimalSeparator := '.';
  Result.ThousandSeparator := #0;
end;

procedure AddJSONValue(ANode: TJSONNode; const AKey, AValue: String;
  AIsString: Boolean = False);
begin
  ANode.AddObj(TJSONValue.Create(AKey, AValue, AIsString));
end;

procedure AddJSONInteger(ANode: TJSONNode; const AKey: String; AValue: Int64);
begin
  AddJSONValue(ANode, AKey, IntToStr(AValue));
end;

procedure AddJSONDouble(ANode: TJSONNode; const AKey: String; AValue: Double);
begin
  AddJSONValue(ANode, AKey, FloatToStrF(AValue, ffGeneral, 17, 0,
    JSONNumberFormat));
end;

procedure AddJSONColor(ANode: TJSONNode; const AKey: String; const AColor: TGfxColor);
begin
  AddJSONValue(ANode, AKey, '#' + IntToHex(AColor.R, 2) + IntToHex(AColor.G, 2) +
    IntToHex(AColor.B, 2) + IntToHex(AColor.A, 2), True);
end;

function AddJSONArray(ANode: TJSONNode; const AKey: String): TJSONArray;
begin
  Result := TJSONArray.Create;
  ANode.AddObj(TJSONNodeObj.Create(AKey, Result));
end;

function AddJSONItem(AArray: TJSONArray): TJSONNode;
begin
  Result := TJSONNode.Create;
  AArray.AddObj(Result);
end;

procedure WriteJSONIdentity(ANode: TJSONNode; AObject: TGfxObject);
begin
  AddJSONInteger(ANode, 'id', AObject.Id);
  AddJSONValue(ANode, 'name', AObject.Name, True);
end;

procedure WriteJSONGeometry(ANode: TJSONNode; AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint: TGfxId);
begin
  AddJSONValue(ANode, 'kind', SegmentKeys[AKind], True);
  AddJSONInteger(ANode, 'pointA', APointA);
  AddJSONInteger(ANode, 'pointB', APointB);
  if AKind in [gskArc, gskBezier] then AddJSONInteger(ANode, 'controlPoint', AControlPoint);
end;

procedure WriteJSONGradient(ANode: TJSONNode; const AKey: String;
  const AGradient: TGfxGradient);
var
  Stops: TJSONArray;
  StopNode: TJSONNode;
  Stop: TGfxGradientStop;
begin
  Stops := AddJSONArray(ANode, AKey);
  for Stop in AGradient do begin
    StopNode := AddJSONItem(Stops);
    AddJSONInteger(StopNode, 'percent', Stop.Percent);
    AddJSONColor(StopNode, 'color', Stop.Color);
  end;
end;

procedure WriteJSONLayer(ANode: TJSONNode; ALayer: TGfxLayer);
var
  Items, Boundary: TJSONArray;
  Item, Edge, WaveNode, FillNode: TJSONNode;
  I, J: Integer;
  Point: TGfxPoint;
  Segment: TGfxSegment;
  Area: TGfxArea;
  Geometry: TGfxBoundaryEdge;
  Wave: TGfxWave;
  Gradient: TGfxGradient;
begin
  AddJSONValue(ANode, 'name', ALayer.Name, True);
  AddJSONValue(ANode, 'visible', BooleanTokens[ALayer.Visible]);
  AddJSONValue(ANode, 'antialiasing', AntialiasingKeys[ALayer.Antialiasing], True);
  Items := AddJSONArray(ANode, 'points');
  for I := 0 to ALayer.PointCount - 1 do begin
    Point := ALayer.Points[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Point);
    AddJSONDouble(Item, 'x', Point.Position.X);
    AddJSONDouble(Item, 'y', Point.Position.Y);
  end;
  Items := AddJSONArray(ANode, 'segments');
  for I := 0 to ALayer.SegmentCount - 1 do begin
    Segment := ALayer.Segments[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Segment);
    WriteJSONGeometry(Item, Segment.Kind, Segment.PointAId, Segment.PointBId,
      Segment.ControlPointId);
    if Segment.Kind = gskBezier then
      AddJSONInteger(Item, 'controlPoint2', Segment.ControlPoint2Id);
    AddJSONDouble(Item, 'strokeWidth', Segment.Stroke.Width);
    AddJSONColor(Item, 'strokeColor', Segment.Stroke.Color);
    Gradient := Segment.StrokeGradient;
    if Length(Gradient) > 0 then WriteJSONGradient(Item, 'strokeGradient', Gradient);
    Wave := Segment.Wave;
    if not GfxSameWave(Wave, GfxDefaultWave) then begin
      WaveNode := TJSONNode.Create;
      // Keep the v3 field name used by the original straight-segment waves.
      Item.AddObj(TJSONNodeObj.Create('lineWave', WaveNode));
      AddJSONDouble(WaveNode, 'amplitude', Wave.Amplitude);
      AddJSONInteger(WaveNode, 'cycles', Wave.Cycles);
      AddJSONDouble(WaveNode, 'phase', Wave.Phase);
      AddJSONValue(WaveNode, 'hardStart', BooleanTokens[Wave.HardStart]);
      AddJSONValue(WaveNode, 'hardEnd', BooleanTokens[Wave.HardEnd]);
    end;
  end;
  Items := AddJSONArray(ANode, 'areas');
  for I := 0 to ALayer.AreaCount - 1 do begin
    Area := ALayer.Areas[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Area);
    AddJSONColor(Item, 'fillColor', Area.Fill.Color);
    if Area.FillKind <> gfkSolid then begin
      FillNode := TJSONNode.Create;
      if Area.FillKind = gfkRadial then begin
        Item.AddObj(TJSONNodeObj.Create('radialFill', FillNode));
        AddJSONInteger(FillNode, 'centerPoint', Area.FillStartId);
        AddJSONInteger(FillNode, 'radiusPoint', Area.FillEndId);
      end
      else begin
        Item.AddObj(TJSONNodeObj.Create('linearFill', FillNode));
        AddJSONInteger(FillNode, 'startPoint', Area.FillStartId);
        AddJSONInteger(FillNode, 'endPoint', Area.FillEndId);
      end;
      WriteJSONGradient(FillNode, 'stops', Area.FillGradient);
    end;
    Boundary := AddJSONArray(Item, 'boundary');
    for J := 0 to Area.BoundaryCount - 1 do begin
      Edge := AddJSONItem(Boundary);
      Geometry := Area.Boundary[J];
      WriteJSONGeometry(Edge, Geometry.Kind, Geometry.PointAId,
        Geometry.PointBId, Geometry.ControlPointId);
      if Geometry.SegmentId <> GfxNoId then
        AddJSONInteger(Edge, 'segment', Geometry.SegmentId);
      AddJSONValue(Edge, 'reversed', BooleanTokens[Geometry.Reversed]);
    end;
  end;
end;

function TGfxDocument.ToJSON: String;
var
  Root, Counters, Item: TJSONNode;
  Items: TJSONArray;
  Kind: TGfxNameKind;
  I: Integer;
begin
  Root := TJSONNode.Create;
  try
    AddJSONInteger(Root, 'version', GfxJSONVersion);
    AddJSONInteger(Root, 'imageSize', ImageSize);
    AddJSONInteger(Root, 'nextId', NextId);
    AddJSONInteger(Root, 'activeLayer', ActiveLayerIndex);
    Counters := TJSONNode.Create;
    Root.AddObj(TJSONNodeObj.Create('nameCounters', Counters));
    for Kind := Low(TGfxNameKind) to High(TGfxNameKind) do
      AddJSONInteger(Counters, CounterKeys[Kind], NameCounters[Kind]);
    Items := AddJSONArray(Root, 'layers');
    for I := 0 to LayerCount - 1 do
      WriteJSONLayer(AddJSONItem(Items), Layers[I]);
    Items := AddJSONArray(Root, 'references');
    for I := 0 to ReferenceCount - 1 do begin
      Item := AddJSONItem(Items);
      AddJSONInteger(Item, 'layer', References[I].LayerIndex);
      AddJSONInteger(Item, 'object', References[I].ObjectId);
    end;
    Result := Root.ToString;
  finally
    Root.Free;
  end;
end;

function RequireJSONField(ANode: TJSONNode; const AKey: String;
  AOptional: Boolean = False): TJSONObj;
var
  I: Integer;
  Item: TJSONObj;
  Key: String;
begin
  Result := nil;
  for I := 0 to ANode.ObjCount - 1 do begin
    Item := ANode.Obj[I];
    if Item is TJSONValue then
      Key := TJSONValue(Item).Name
    else if Item is TJSONNodeObj then
      Key := TJSONNodeObj(Item).Name
    else
      Continue;
    if Key <> AKey then Continue;
    if Result <> nil then
      raise EGfxModelError.CreateFmt('Duplicate JSON field "%s".', [AKey]);
    Result := Item;
  end;
  if (Result = nil) and not AOptional then
    raise EGfxModelError.CreateFmt('Missing JSON field "%s".', [AKey]);
end;

function RequireJSONNode(AValue: TJSONObj; const AContext: String): TJSONNode;
begin
  if not (AValue is TJSONNode) then
    raise EGfxModelError.CreateFmt('"%s" must be a JSON object.', [AContext]);
  Result := TJSONNode(AValue);
end;

function ReadJSONObject(ANode: TJSONNode; const AKey: String): TJSONNode;
var
  Item: TJSONObj;
begin
  Item := RequireJSONField(ANode, AKey);
  if not (Item is TJSONNodeObj) then
    raise EGfxModelError.CreateFmt('"%s" must be a JSON object.', [AKey]);
  Result := RequireJSONNode(TJSONNodeObj(Item).Value, AKey);
end;

function ReadJSONArray(ANode: TJSONNode; const AKey: String): TJSONArray;
var
  Item: TJSONObj;
begin
  Item := RequireJSONField(ANode, AKey);
  if Item is TJSONNodeObj then begin
    Item := TJSONNodeObj(Item).Value;
    if Item is TJSONArray then Exit(TJSONArray(Item));
  end;
  raise EGfxModelError.CreateFmt('"%s" must be a JSON array.', [AKey]);
end;

function IsJSONString(AValue: TJSONValue): Boolean;
var
  Encoded: String;
begin
  // uJSON does not expose TJSONValue's scalar type; its own output retains it.
  Encoded := AValue.ToString('', True);
  Result := (Encoded <> '') and (Encoded[Length(Encoded)] = '"');
end;

function ReadJSONScalar(ANode: TJSONNode; const AKey: String;
  AIsString: Boolean): String;
var
  Item: TJSONObj;
begin
  Item := RequireJSONField(ANode, AKey);
  if not (Item is TJSONValue) or (IsJSONString(TJSONValue(Item)) <> AIsString) then
    raise EGfxModelError.CreateFmt('Unexpected JSON type for "%s".', [AKey]);
  Result := TJSONValue(Item).Value;
end;

function IsJSONNumber(const S: String; AIntegerOnly: Boolean): Boolean;
var
  I, N: SizeInt;

  function Digit: Boolean;
  begin
    Result := (I <= N) and (S[I] in ['0'..'9']);
  end;

begin
  Result := False;
  N := Length(S);
  if N = 0 then Exit;
  I := 1;
  if S[I] = '-' then Inc(I);
  if not Digit then Exit;
  if S[I] = '0' then
    Inc(I)
  else
    while Digit do Inc(I);
  if not AIntegerOnly then begin
    if (I <= N) and (S[I] = '.') then begin
      Inc(I);
      if not Digit then Exit;
      while Digit do Inc(I);
    end;
    if (I <= N) and (S[I] in ['e', 'E']) then begin
      Inc(I);
      if (I <= N) and (S[I] in ['+', '-']) then Inc(I);
      if not Digit then Exit;
      while Digit do Inc(I);
    end;
  end;
  Result := I > N;
end;

function TryJSONInteger(AValue: TJSONObj; out AInteger: Int64): Boolean;
var
  S: String;
begin
  Result := False;
  if not (AValue is TJSONValue) or IsJSONString(TJSONValue(AValue)) then Exit;
  S := TJSONValue(AValue).Value;
  Result := IsJSONNumber(S, True) and TryStrToInt64(S, AInteger);
end;

function ReadJSONInteger(ANode: TJSONNode; const AKey: String;
  AMin, AMax: Int64): Int64;
begin
  if not TryJSONInteger(RequireJSONField(ANode, AKey), Result) or
    (Result < AMin) or (Result > AMax) then
    raise EGfxModelError.CreateFmt('"%s" must be an integer in %d..%d.',
      [AKey, AMin, AMax]);
end;

function ReadJSONDouble(ANode: TJSONNode; const AKey: String): Double;
var
  S: String;
begin
  S := ReadJSONScalar(ANode, AKey, False);
  if not IsJSONNumber(S, False) or
    not TryStrToFloat(S, Result, JSONNumberFormat) then
    raise EGfxModelError.CreateFmt('"%s" must be a number.', [AKey]);
  GfxRequireFinite(Result, AKey);
end;

function ReadJSONCoordinate(ANode: TJSONNode; const AKey: String): Double;
begin
  Result := ReadJSONDouble(ANode, AKey);
  if (Result < -0.5) or (Result > 0.5) then
    raise EGfxModelError.CreateFmt('"%s" must be in -0.5..0.5.', [AKey]);
end;

function ReadJSONBoolean(ANode: TJSONNode; const AKey: String): Boolean;
var
  S: String;
begin
  S := ReadJSONScalar(ANode, AKey, False);
  if S = 'true' then Exit(True);
  if S = 'false' then Exit(False);
  raise EGfxModelError.CreateFmt('"%s" must be a boolean.', [AKey]);
end;

function ReadJSONColor(ANode: TJSONNode; const AKey: String): TGfxColor;
var
  S: String;
  I: Integer;
begin
  S := ReadJSONScalar(ANode, AKey, True);
  if (Length(S) <> 9) or (S[1] <> '#') then
    raise EGfxModelError.CreateFmt('"%s" must be a #RRGGBBAA color.', [AKey]);
  for I := 2 to 9 do
    if not (S[I] in ['0'..'9', 'a'..'f', 'A'..'F']) then
      raise EGfxModelError.CreateFmt('"%s" must be a #RRGGBBAA color.', [AKey]);
  Result := GfxColor(StrToInt('$' + Copy(S, 2, 2)), StrToInt('$' + Copy(S, 4, 2)),
    StrToInt('$' + Copy(S, 6, 2)), StrToInt('$' + Copy(S, 8, 2)));
end;

function ReadJSONChoice(ANode: TJSONNode; const AKey: String;
  const AChoices: array of String): Integer;
var
  I: Integer;
  S: String;
begin
  S := ReadJSONScalar(ANode, AKey, True);
  for I := Low(AChoices) to High(AChoices) do
    if S = AChoices[I] then Exit(I);
  raise EGfxModelError.CreateFmt('Unknown value "%s" for "%s".', [S, AKey]);
end;

function ReadJSONGradient(ANode: TJSONNode; const AKey: String): TGfxGradient;
var
  Stops: TJSONArray;
  StopNode: TJSONNode;
  I: Integer;
begin
  Stops := ReadJSONArray(ANode, AKey);
  if (Stops.ObjCount < 2) or (Stops.ObjCount > 101) then
    raise EGfxModelError.CreateFmt('"%s" requires two to 101 color stops.', [AKey]);
  Result := nil;
  SetLength(Result, Stops.ObjCount);
  for I := 0 to High(Result) do begin
    StopNode := RequireJSONNode(Stops[I], 'gradient stop');
    Result[I].Percent := ReadJSONInteger(StopNode, 'percent', 0, 100);
    Result[I].Color := ReadJSONColor(StopNode, 'color');
  end;
end;

class function TGfxDocument.FromJSON(const AJSON: String): TGfxDocument;
var
  Parser: TJSONParser;
  Tree: TJSONObj;
  Root, Counters, Item: TJSONNode;
  Items: TJSONArray;
  Document: TGfxDocument;
  StoredActive, StoredNextId, Version: Int64;
  Kind: TGfxNameKind;
  I, LayerIndex: Integer;
  Ref: TGfxReference;

  function ReadObjectId(ANode: TJSONNode): TGfxId;
  var
    L: Integer;
  begin
    Result := ReadJSONInteger(ANode, 'id', 1, StoredNextId - 1);
    for L := 0 to Document.LayerCount - 1 do
      if Document.Layers[L].FindObject(Result) <> nil then
        raise EGfxModelError.CreateFmt('Duplicate object ID %d.', [Result]);
  end;

  function ReadGeometry(ANode: TJSONNode): TGfxBoundaryEdge;
  begin
    Result.Kind := TGfxSegmentKind(ReadJSONChoice(ANode, 'kind', SegmentKeys));
    Result.PointAId := ReadJSONInteger(ANode, 'pointA', 1, StoredNextId - 1);
    Result.PointBId := ReadJSONInteger(ANode, 'pointB', 1, StoredNextId - 1);
    Result.ControlPointId := GfxNoId;
    Result.SegmentId := GfxNoId;
    if Result.Kind in [gskArc, gskBezier] then
      Result.ControlPointId := ReadJSONInteger(ANode, 'controlPoint', 1, StoredNextId - 1);
    Result.Reversed := False;
  end;

  procedure ReadLayer(ANode: TJSONNode);
  var
    Layer: TGfxLayer;
    Entries, Edges: TJSONArray;
    Entry, Edge, WaveNode, FillNode: TJSONNode;
    EdgeRefs: TGfxBoundary;
    Stroke: TGfxStroke;
    Segment: TGfxSegment;
    Wave: TGfxWave;
    Fill: TGfxFill;
    Area: TGfxArea;
    Geometry: TGfxBoundaryEdge;
    Id, ControlPoint2: TGfxId;
    Name: String;
    J, K: Integer;
  begin
    Layer := Document.InsertLayer(Document.LayerCount,
      NormalizeGfxName(ReadJSONScalar(ANode, 'name', True)));
    Layer.Visible := ReadJSONBoolean(ANode, 'visible');
    Layer.Antialiasing := TGfxAntialiasing(ReadJSONChoice(ANode, 'antialiasing',
      AntialiasingKeys));
    Entries := ReadJSONArray(ANode, 'points');
    for J := 0 to Entries.ObjCount - 1 do begin
      Entry := RequireJSONNode(Entries[J], 'points item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Layer.AddPoint(GfxPosition(ReadJSONCoordinate(Entry, 'x'),
        ReadJSONCoordinate(Entry, 'y')), Name).FId := Id;
    end;
    Entries := ReadJSONArray(ANode, 'segments');
    for J := 0 to Entries.ObjCount - 1 do begin
      Entry := RequireJSONNode(Entries[J], 'segments item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Geometry := ReadGeometry(Entry);
      Stroke.Width := ReadJSONDouble(Entry, 'strokeWidth');
      if Stroke.Width < 0 then
        raise EGfxModelError.Create('Stored stroke width cannot be negative.');
      Stroke.Color := ReadJSONColor(Entry, 'strokeColor');
      ControlPoint2 := GfxNoId;
      if Geometry.Kind = gskBezier then
        ControlPoint2 := ReadJSONInteger(Entry, 'controlPoint2', 1, StoredNextId - 1);
      Segment := Layer.AddSegment(Geometry.Kind, Geometry.PointAId, Geometry.PointBId,
        Geometry.ControlPointId, ControlPoint2, Stroke, Name);
      Segment.FId := Id;
      if RequireJSONField(Entry, 'strokeGradient', True) <> nil then
        Segment.StrokeGradient := ReadJSONGradient(Entry, 'strokeGradient');
      if RequireJSONField(Entry, 'lineWave', True) <> nil then begin
        WaveNode := ReadJSONObject(Entry, 'lineWave');
        Wave.Amplitude := ReadJSONDouble(WaveNode, 'amplitude');
        Wave.Cycles := ReadJSONInteger(WaveNode, 'cycles', 1, GfxMaxWaveCycles);
        Wave.Phase := ReadJSONDouble(WaveNode, 'phase');
        Wave.HardStart := ReadJSONBoolean(WaveNode, 'hardStart');
        Wave.HardEnd := ReadJSONBoolean(WaveNode, 'hardEnd');
        Segment.Wave := Wave;
      end;
    end;
    Entries := ReadJSONArray(ANode, 'areas');
    for J := 0 to Entries.ObjCount - 1 do begin
      Entry := RequireJSONNode(Entries[J], 'areas item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Fill.Color := ReadJSONColor(Entry, 'fillColor');
      Edges := ReadJSONArray(Entry, 'boundary');
      EdgeRefs := nil;
      SetLength(EdgeRefs, Edges.ObjCount);
      for K := 0 to High(EdgeRefs) do begin
        Edge := RequireJSONNode(Edges[K], 'boundary item');
        EdgeRefs[K] := ReadGeometry(Edge);
        if RequireJSONField(Edge, 'segment', True) <> nil then
          EdgeRefs[K].SegmentId := ReadJSONInteger(Edge, 'segment', 1, StoredNextId - 1);
        EdgeRefs[K].Reversed := ReadJSONBoolean(Edge, 'reversed');
      end;
      Area := Layer.AddArea(EdgeRefs, Fill, Name);
      Area.FId := Id;
      if (Version >= 6) and (RequireJSONField(Entry, 'radialFill', True) <> nil) then begin
        if RequireJSONField(Entry, 'linearFill', True) <> nil then
          raise EGfxModelError.Create('An area cannot have both linear and radial fills.');
        FillNode := ReadJSONObject(Entry, 'radialFill');
        Area.SetGradientFill(gfkRadial, ReadJSONInteger(FillNode, 'centerPoint', 1, StoredNextId - 1),
          ReadJSONInteger(FillNode, 'radiusPoint', 1, StoredNextId - 1),
          ReadJSONGradient(FillNode, 'stops'));
      end
      else if (Version >= 5) and (RequireJSONField(Entry, 'linearFill', True) <> nil) then begin
        FillNode := ReadJSONObject(Entry, 'linearFill');
        Area.SetGradientFill(gfkLinear, ReadJSONInteger(FillNode, 'startPoint', 1, StoredNextId - 1),
          ReadJSONInteger(FillNode, 'endPoint', 1, StoredNextId - 1),
          ReadJSONGradient(FillNode, 'stops'));
      end;
    end;
  end;

begin
  Parser := TJSONParser.Create;
  try
    try
      Tree := Parser.Parse(AJSON);
    except
      on E: Exception do
        if E.ClassType = Exception then
          raise EGfxModelError.Create(E.Message)
        else
          raise;
    end;
  finally
    Parser.Free;
  end;
  try
    Root := RequireJSONNode(Tree, 'document');
    Version := ReadJSONInteger(Root, 'version', 1, High(Int64));
    if (Version < 2) or (Version > GfxJSONVersion) then
      raise EGfxModelError.Create('Unsupported GFX document version.');
    StoredNextId := ReadJSONInteger(Root, 'nextId', 1, High(TGfxId));
    Document := TGfxDocument.CreateEmpty;
    try
      Document.ImageSize := ReadJSONInteger(Root, 'imageSize',
        GfxMinImageSize, GfxMaxImageSize);
      Counters := ReadJSONObject(Root, 'nameCounters');
      for Kind := Low(TGfxNameKind) to High(TGfxNameKind) do
        Document.FNameCounters[Kind] := ReadJSONInteger(Counters,
          CounterKeys[Kind], 1, High(Int64));
      Items := ReadJSONArray(Root, 'layers');
      if Items.ObjCount = 0 then
        raise EGfxModelError.Create('A document must contain at least one layer.');
      // Factories validate the graph; restore each persisted ID before reading dependents.
      for I := 0 to Items.ObjCount - 1 do
        ReadLayer(RequireJSONNode(Items[I], 'layers item'));
      Document.FNextId := StoredNextId;
      if not TryJSONInteger(RequireJSONField(Root, 'activeLayer'), StoredActive) then
        StoredActive := GfxNoLayer;
      if StoredActive < 0 then
        LayerIndex := GfxNoLayer
      else if StoredActive >= Document.LayerCount then
        LayerIndex := Document.LayerCount
      else
        LayerIndex := StoredActive;
      if (LayerIndex >= 0) and (LayerIndex < Document.LayerCount) and
        Document.Layers[LayerIndex].Visible then
        Document.FActiveLayerIndex := LayerIndex
      else
        Document.FActiveLayerIndex := Document.VisibleNeighbor(LayerIndex);
      Items := ReadJSONArray(Root, 'references');
      SetLength(Document.FReferences, Items.ObjCount);
      for I := 0 to Items.ObjCount - 1 do begin
        Item := RequireJSONNode(Items[I], 'references item');
        Ref.LayerIndex := ReadJSONInteger(Item, 'layer', GfxNoLayer,
          Document.LayerCount - 1);
        Ref.ObjectId := ReadJSONInteger(Item, 'object', 1, StoredNextId - 1);
        if (Ref.LayerIndex <> GfxNoLayer) and
          (Document.Layers[Ref.LayerIndex].FindObject(Ref.ObjectId) = nil) then
          raise EGfxModelError.CreateFmt('Reference %d targets a missing object.', [I]);
        Document.FReferences[I] := Ref;
      end;
      Result := Document;
    except
      Document.Free;
      raise;
    end;
  finally
    Tree.Free;
  end;
end;

procedure TGfxDocument.SaveToFile(const AFileName: String);
var
  JSON, TempName: String;
  TempId: TGUID;
  Stream: TFileStream;
begin
  JSON := ToJSON;
  if CreateGUID(TempId) <> 0 then
    raise EInOutError.Create('Cannot generate a temporary document file name.');
  TempName := ExtractFilePath(AFileName) + 'gfx-' + GUIDToString(TempId) + '.tmp';
  try
    Stream := TFileStream.Create(TempName, fmCreate);
    try
      Stream.WriteBuffer(JSON[1], Length(JSON));
    finally
      Stream.Free;
    end;
    {$IFDEF Windows}
    if not Windows.MoveFileExW(PWideChar(UTF8Decode(TempName)),
      PWideChar(UTF8Decode(AFileName)), MOVEFILE_REPLACE_EXISTING) then
    {$ELSE}
    if not SysUtils.RenameFile(TempName, AFileName) then
    {$ENDIF}
      RaiseLastOSError;
  finally
    if FileExists(TempName) and not SysUtils.DeleteFile(TempName) then
      RaiseLastOSError;
  end;
end;

class function TGfxDocument.LoadFromFile(const AFileName: String): TGfxDocument;
var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create('');
  try
    Stream.LoadFromFile(AFileName);
    Result := FromJSON(Stream.DataString);
  finally
    Stream.Free;
  end;
end;
