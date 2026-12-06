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

Const
  GfxStaticJSONVersion = 6;
  GfxAnimationJSONVersion = 7;
  GfxCapJSONVersion = 8;
  GfxAreaGradientJSONVersion = 9;
  GfxStrokeOffsetJSONVersion = 10;
  GfxCircleFillJSONVersion = 11;
  GfxTargetReferenceJSONVersion = 12;
  GfxCutoutJSONVersion = 13;
  GfxJSONVersion = GfxCutoutJSONVersion;
  CounterKeys: Array[TGfxNameKind] Of String = ('layer', 'point', 'segment', 'area');
  BooleanTokens: Array[Boolean] Of String = ('false', 'true');

Function JSONNumberFormat: TFormatSettings;
Begin
  Result := DefaultFormatSettings;
  Result.DecimalSeparator := '.';
  Result.ThousandSeparator := #0;
End;

Procedure AddJSONValue(ANode: TJSONNode; Const AKey, AValue: String;
  AIsString: Boolean = False);
Begin
  ANode.AddObj(TJSONValue.Create(AKey, AValue, AIsString));
End;

Procedure AddJSONInteger(ANode: TJSONNode; Const AKey: String; AValue: Int64);
Begin
  AddJSONValue(ANode, AKey, IntToStr(AValue));
End;

Procedure AddJSONDouble(ANode: TJSONNode; Const AKey: String; AValue: Double);
Begin
  AddJSONValue(ANode, AKey, FloatToStrF(AValue, ffGeneral, 17, 0,
    JSONNumberFormat));
End;

Procedure AddJSONColor(ANode: TJSONNode; Const AKey: String; Const AColor: TGfxColor);
Begin
  AddJSONValue(ANode, AKey, '#' + IntToHex(AColor.R, 2) + IntToHex(AColor.G, 2) +
    IntToHex(AColor.B, 2) + IntToHex(AColor.A, 2), True);
End;

Function AddJSONArray(ANode: TJSONNode; Const AKey: String): TJSONArray;
Begin
  Result := TJSONArray.Create;
  ANode.AddObj(TJSONNodeObj.Create(AKey, Result));
End;

Function AddJSONItem(AArray: TJSONArray): TJSONNode;
Begin
  Result := TJSONNode.Create;
  AArray.AddObj(Result);
End;

Procedure WriteJSONIdentity(ANode: TJSONNode; AObject: TGfxObject);
Begin
  AddJSONInteger(ANode, 'id', AObject.Id);
  AddJSONValue(ANode, 'name', AObject.Name, True);
End;

Procedure WriteJSONGeometry(ANode: TJSONNode; AKind: TGfxSegmentKind;
  APointA, APointB, AControlPoint: TGfxId);
Begin
  AddJSONValue(ANode, 'kind', SegmentKeys[AKind], True);
  AddJSONInteger(ANode, 'pointA', APointA);
  AddJSONInteger(ANode, 'pointB', APointB);
  If AKind In [gskArc, gskBezier] Then AddJSONInteger(ANode, 'controlPoint', AControlPoint);
End;

Procedure WriteJSONGradient(ANode: TJSONNode; Const AKey: String;
  Const AGradient: TGfxGradient);
Var
  Stops: TJSONArray;
  StopNode: TJSONNode;
  Stop: TGfxGradientStop;
Begin
  Stops := AddJSONArray(ANode, AKey);
  For Stop In AGradient Do Begin
    StopNode := AddJSONItem(Stops);
    AddJSONInteger(StopNode, 'percent', Stop.Percent);
    AddJSONColor(StopNode, 'color', Stop.Color);
  End;
End;

Function HasStoredCircleFill(ASegment: TGfxSegment): Boolean;
Begin
  Result := ASegment.SupportsFill And ((ASegment.FillKind <> gfkSolid) Or
    Not GfxSameColor(ASegment.Fill.Color, GfxColor(0, 0, 0, 0)));
End;

Procedure WriteJSONFill(Item: TJSONNode; Shape: TGfxFillObject);
Var
  FillNode: TJSONNode;
Begin
  AddJSONColor(Item, 'fillColor', Shape.Fill.Color);
  If Shape.FillKind = gfkSolid Then Exit;
  FillNode := TJSONNode.Create;
  Case Shape.FillKind Of
    gfkEdge: Begin
      Item.AddObj(TJSONNodeObj.Create('edgeFill', FillNode));
      AddJSONDouble(FillNode, 'width', Shape.EdgeWidth);
    End;
    gfkRadial: Begin
      Item.AddObj(TJSONNodeObj.Create('radialFill', FillNode));
      AddJSONInteger(FillNode, 'centerPoint', Shape.FillStartId);
      AddJSONInteger(FillNode, 'radiusPoint', Shape.FillEndId);
    End;
    gfkLinear: Begin
      Item.AddObj(TJSONNodeObj.Create('linearFill', FillNode));
      AddJSONInteger(FillNode, 'startPoint', Shape.FillStartId);
      AddJSONInteger(FillNode, 'endPoint', Shape.FillEndId);
    End;
  End;
  WriteJSONGradient(FillNode, 'stops', Shape.FillGradient);
  If Shape.GradientOffset <> 0 Then
    AddJSONDouble(FillNode, 'offset', Shape.GradientOffset);
End;

Procedure WriteJSONLayer(ANode: TJSONNode; ALayer: TGfxLayer);
Var
  Items, Boundary, Cutouts: TJSONArray;
  Item, Edge, WaveNode: TJSONNode;
  I, J: Integer;
  Point: TGfxPoint;
  Segment: TGfxSegment;
  Area: TGfxArea;
  Id: TGfxId;
  Geometry: TGfxBoundaryEdge;
  Wave: TGfxWave;
  Gradient: TGfxGradient;
Begin
  AddJSONValue(ANode, 'name', ALayer.Name, True);
  AddJSONValue(ANode, 'visible', BooleanTokens[ALayer.Visible]);
  AddJSONValue(ANode, 'antialiasing', AntialiasingKeys[ALayer.Antialiasing], True);
  Items := AddJSONArray(ANode, 'points');
  For I := 0 To ALayer.PointCount - 1 Do Begin
    Point := ALayer.Points[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Point);
    AddJSONDouble(Item, 'x', Point.Position.X);
    AddJSONDouble(Item, 'y', Point.Position.Y);
  End;
  Items := AddJSONArray(ANode, 'segments');
  For I := 0 To ALayer.SegmentCount - 1 Do Begin
    Segment := ALayer.Segments[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Segment);
    WriteJSONGeometry(Item, Segment.Kind, Segment.PointAId, Segment.PointBId,
      Segment.ControlPointId);
    If Segment.Kind = gskBezier Then
      AddJSONInteger(Item, 'controlPoint2', Segment.ControlPoint2Id);
    AddJSONDouble(Item, 'strokeWidth', Segment.Stroke.Width);
    AddJSONColor(Item, 'strokeColor', Segment.Stroke.Color);
    If HasStoredCircleFill(Segment) Then WriteJSONFill(Item, Segment);
    If Segment.StartCap <> gckRound Then
      AddJSONValue(Item, 'startCap', CapKeys[Segment.StartCap], True);
    If Segment.EndCap <> gckRound Then
      AddJSONValue(Item, 'endCap', CapKeys[Segment.EndCap], True);
    Gradient := Segment.StrokeGradient;
    If Length(Gradient) > 0 Then Begin
      WriteJSONGradient(Item, 'strokeGradient', Gradient);
      If Segment.StrokeGradientOffset <> 0 Then
        AddJSONDouble(Item, 'strokeGradientOffset', Segment.StrokeGradientOffset);
    End;
    Wave := Segment.Wave;
    If Not GfxSameWave(Wave, GfxDefaultWave) Then Begin
      WaveNode := TJSONNode.Create;
      // Keep the v3 field name used by the original straight-segment waves.
      Item.AddObj(TJSONNodeObj.Create('lineWave', WaveNode));
      AddJSONDouble(WaveNode, 'amplitude', Wave.Amplitude);
      AddJSONInteger(WaveNode, 'cycles', Wave.Cycles);
      AddJSONDouble(WaveNode, 'phase', Wave.Phase);
      AddJSONValue(WaveNode, 'hardStart', BooleanTokens[Wave.HardStart]);
      AddJSONValue(WaveNode, 'hardEnd', BooleanTokens[Wave.HardEnd]);
    End;
  End;
  Items := AddJSONArray(ANode, 'areas');
  For I := 0 To ALayer.AreaCount - 1 Do Begin
    Area := ALayer.Areas[I];
    Item := AddJSONItem(Items);
    WriteJSONIdentity(Item, Area);
    WriteJSONFill(Item, Area);
    If Length(Area.FCutoutIds) > 0 Then Begin
      Cutouts := AddJSONArray(Item, 'cutoutIds');
      For Id In Area.FCutoutIds Do Cutouts.AddObj(TJSONTerminal.Create(IntToStr(Id)));
    End;
    Boundary := AddJSONArray(Item, 'boundary');
    For J := 0 To Area.BoundaryCount - 1 Do Begin
      Edge := AddJSONItem(Boundary);
      Geometry := Area.Boundary[J];
      WriteJSONGeometry(Edge, Geometry.Kind, Geometry.PointAId,
        Geometry.PointBId, Geometry.ControlPointId);
      If Geometry.SegmentId <> GfxNoId Then
        AddJSONInteger(Edge, 'segment', Geometry.SegmentId);
      AddJSONValue(Edge, 'reversed', BooleanTokens[Geometry.Reversed]);
    End;
  End;
End;

Function TGfxDocument.ToJSON: String;
Var
  Root, Counters, Item, Animation, TargetRef: TJSONNode;
  Items: TJSONArray;
  Kind: TGfxNameKind;
  Keyframe: TGfxKeyframeDraft;
  I, J, Version: Integer;
Begin
  Root := TJSONNode.Create;
  Try
    If FAnimationDraft.FrameCount = 0 Then
      Version := GfxStaticJSONVersion
    Else
      Version := GfxAnimationJSONVersion;
    For I := 0 To LayerCount - 1 Do Begin
      For J := 0 To Layers[I].SegmentCount - 1 Do Begin
        If HasStoredCircleFill(Layers[I].Segments[J]) Then
          Version := Max(Version, GfxCircleFillJSONVersion);
        If Layers[I].Segments[J].HasGradientStroke And
          (Layers[I].Segments[J].StrokeGradientOffset <> 0) Then
          Version := Max(Version, GfxStrokeOffsetJSONVersion)
        Else If (Layers[I].Segments[J].StartCap <> gckRound) Or
          (Layers[I].Segments[J].EndCap <> gckRound) Then
          Version := Max(Version, GfxCapJSONVersion);
      End;
      For J := 0 To Layers[I].AreaCount - 1 Do Begin
        If Length(Layers[I].Areas[J].FCutoutIds) > 0 Then
          Version := Max(Version, GfxCutoutJSONVersion);
        If (Layers[I].Areas[J].FillKind = gfkEdge) Or
          ((Layers[I].Areas[J].FillKind <> gfkSolid) And
          (Layers[I].Areas[J].GradientOffset <> 0)) Then
          Version := Max(Version, GfxAreaGradientJSONVersion);
      End;
    End;
    For Keyframe In FAnimationDraft.Keyframes Do
      If Keyframe.HasTargetReference Then Begin
        Version := Max(Version, GfxTargetReferenceJSONVersion);
        Break;
      End;
    AddJSONInteger(Root, 'version', Version);
    AddJSONInteger(Root, 'imageSize', ImageSize);
    AddJSONInteger(Root, 'nextId', NextId);
    AddJSONInteger(Root, 'activeLayer', ActiveLayerIndex);
    Counters := TJSONNode.Create;
    Root.AddObj(TJSONNodeObj.Create('nameCounters', Counters));
    For Kind := Low(TGfxNameKind) To High(TGfxNameKind) Do
      AddJSONInteger(Counters, CounterKeys[Kind], NameCounters[Kind]);
    Items := AddJSONArray(Root, 'layers');
    For I := 0 To LayerCount - 1 Do
      WriteJSONLayer(AddJSONItem(Items), Layers[I]);
    Items := AddJSONArray(Root, 'references');
    For I := 0 To ReferenceCount - 1 Do Begin
      Item := AddJSONItem(Items);
      AddJSONInteger(Item, 'layer', References[I].LayerIndex);
      AddJSONInteger(Item, 'object', References[I].ObjectId);
    End;
    If FAnimationDraft.FrameCount <> 0 Then Begin
      Animation := TJSONNode.Create;
      Root.AddObj(TJSONNodeObj.Create('animationDraft', Animation));
      AddJSONInteger(Animation, 'frameCount', FAnimationDraft.FrameCount);
      AddJSONInteger(Animation, 'sheetColumns', FAnimationDraft.SheetColumns);
      Items := AddJSONArray(Animation, 'keyframes');
      For Keyframe In FAnimationDraft.Keyframes Do Begin
        Item := AddJSONItem(Items);
        AddJSONValue(Item, 'target', Keyframe.Target, True);
        AddJSONValue(Item, 'frame', Keyframe.Frame, True);
        AddJSONValue(Item, 'value', Keyframe.Value, True);
        If Keyframe.HasTargetReference Then Begin
          TargetRef := TJSONNode.Create;
          Item.AddObj(TJSONNodeObj.Create('targetReference', TargetRef));
          AddJSONInteger(TargetRef, 'layer', Keyframe.TargetReference.LayerIndex);
          AddJSONInteger(TargetRef, 'object', Keyframe.TargetReference.ObjectId);
        End;
      End;
    End;
    Result := Root.ToString;
  Finally
    Root.Free;
  End;
End;

Function RequireJSONField(ANode: TJSONNode; Const AKey: String;
  AOptional: Boolean = False): TJSONObj;
Var
  I: Integer;
  Item: TJSONObj;
  Key: String;
Begin
  Result := Nil;
  For I := 0 To ANode.ObjCount - 1 Do Begin
    Item := ANode.Obj[I];
    If Item Is TJSONValue Then
      Key := TJSONValue(Item).Name
    Else If Item Is TJSONNodeObj Then
      Key := TJSONNodeObj(Item).Name
    Else
      Continue;
    If Key <> AKey Then Continue;
    If Result <> Nil Then
      Raise EGfxModelError.CreateFmt('Duplicate JSON field "%s".', [AKey]);
    Result := Item;
  End;
  If (Result = Nil) And Not AOptional Then
    Raise EGfxModelError.CreateFmt('Missing JSON field "%s".', [AKey]);
End;

Function RequireJSONNode(AValue: TJSONObj; Const AContext: String): TJSONNode;
Begin
  If Not (AValue Is TJSONNode) Then
    Raise EGfxModelError.CreateFmt('"%s" must be a JSON object.', [AContext]);
  Result := TJSONNode(AValue);
End;

Function ReadJSONObject(ANode: TJSONNode; Const AKey: String): TJSONNode;
Var
  Item: TJSONObj;
Begin
  Item := RequireJSONField(ANode, AKey);
  If Not (Item Is TJSONNodeObj) Then
    Raise EGfxModelError.CreateFmt('"%s" must be a JSON object.', [AKey]);
  Result := RequireJSONNode(TJSONNodeObj(Item).Value, AKey);
End;

Function ReadJSONArray(ANode: TJSONNode; Const AKey: String): TJSONArray;
Var
  Item: TJSONObj;
Begin
  Item := RequireJSONField(ANode, AKey);
  If Item Is TJSONNodeObj Then Begin
    Item := TJSONNodeObj(Item).Value;
    If Item Is TJSONArray Then Exit(TJSONArray(Item));
  End;
  Raise EGfxModelError.CreateFmt('"%s" must be a JSON array.', [AKey]);
End;

Function IsJSONString(AValue: TJSONValue): Boolean;
Var
  Encoded: String;
Begin
  // uJSON does not expose TJSONValue's scalar type; its own output retains it.
  Encoded := AValue.ToString('', True);
  Result := (Encoded <> '') And (Encoded[Length(Encoded)] = '"');
End;

Function ReadJSONScalar(ANode: TJSONNode; Const AKey: String;
  AIsString: Boolean): String;
Var
  Item: TJSONObj;
Begin
  Item := RequireJSONField(ANode, AKey);
  If Not (Item Is TJSONValue) Or (IsJSONString(TJSONValue(Item)) <> AIsString) Then
    Raise EGfxModelError.CreateFmt('Unexpected JSON type for "%s".', [AKey]);
  Result := TJSONValue(Item).Value;
End;

Function IsJSONNumber(Const S: String; AIntegerOnly: Boolean): Boolean;
Var
  I, N: SizeInt;

  Function Digit: Boolean;
  Begin
    Result := (I <= N) And (S[I] In ['0'..'9']);
  End;

Begin
  Result := False;
  N := Length(S);
  If N = 0 Then Exit;
  I := 1;
  If S[I] = '-' Then Inc(I);
  If Not Digit Then Exit;
  If S[I] = '0' Then
    Inc(I)
  Else
    While Digit Do
      Inc(I);
  If Not AIntegerOnly Then Begin
    If (I <= N) And (S[I] = '.') Then Begin
      Inc(I);
      If Not Digit Then Exit;
      While Digit Do
        Inc(I);
    End;
    If (I <= N) And (S[I] In ['e', 'E']) Then Begin
      Inc(I);
      If (I <= N) And (S[I] In ['+', '-']) Then Inc(I);
      If Not Digit Then Exit;
      While Digit Do
        Inc(I);
    End;
  End;
  Result := I > N;
End;

Function TryJSONInteger(AValue: TJSONObj; Out AInteger: Int64): Boolean;
Var
  S: String;
Begin
  Result := False;
  If Not (AValue Is TJSONValue) Or IsJSONString(TJSONValue(AValue)) Then Exit;
  S := TJSONValue(AValue).Value;
  Result := IsJSONNumber(S, True) And TryStrToInt64(S, AInteger);
End;

Function ReadJSONInteger(ANode: TJSONNode; Const AKey: String;
  AMin, AMax: Int64): Int64;
Begin
  If Not TryJSONInteger(RequireJSONField(ANode, AKey), Result) Or
    (Result < AMin) Or (Result > AMax) Then
    Raise EGfxModelError.CreateFmt('"%s" must be an integer in %d..%d.',
      [AKey, AMin, AMax]);
End;

Function ReadJSONDouble(ANode: TJSONNode; Const AKey: String): Double;
Var
  S: String;
Begin
  S := ReadJSONScalar(ANode, AKey, False);
  If Not IsJSONNumber(S, False) Or
    Not TryStrToFloat(S, Result, JSONNumberFormat) Then
    Raise EGfxModelError.CreateFmt('"%s" must be a number.', [AKey]);
  GfxRequireFinite(Result, AKey);
End;

Function ReadJSONCoordinate(ANode: TJSONNode; Const AKey: String): Double;
Begin
  Result := ReadJSONDouble(ANode, AKey);
  If (Result < -0.5) Or (Result > 0.5) Then
    Raise EGfxModelError.CreateFmt('"%s" must be in -0.5..0.5.', [AKey]);
End;

Function ReadJSONBoolean(ANode: TJSONNode; Const AKey: String): Boolean;
Var
  S: String;
Begin
  S := ReadJSONScalar(ANode, AKey, False);
  If S = 'true' Then Exit(True);
  If S = 'false' Then Exit(False);
  Raise EGfxModelError.CreateFmt('"%s" must be a boolean.', [AKey]);
End;

Function ReadJSONColor(ANode: TJSONNode; Const AKey: String): TGfxColor;
Begin
  If Not TryGfxHexColor(ReadJSONScalar(ANode, AKey, True), Result) Then
    Raise EGfxModelError.CreateFmt('"%s" must be a #RRGGBBAA color.', [AKey]);
End;

Function ReadJSONChoice(ANode: TJSONNode; Const AKey: String;
  Const AChoices: Array Of String): Integer;
Var
  I: Integer;
  S: String;
Begin
  S := ReadJSONScalar(ANode, AKey, True);
  For I := Low(AChoices) To High(AChoices) Do
    If S = AChoices[I] Then Exit(I);
  Raise EGfxModelError.CreateFmt('Unknown value "%s" for "%s".', [S, AKey]);
End;

Function ReadJSONGradient(ANode: TJSONNode; Const AKey: String): TGfxGradient;
Var
  Stops: TJSONArray;
  StopNode: TJSONNode;
  I: Integer;
Begin
  Stops := ReadJSONArray(ANode, AKey);
  If (Stops.ObjCount < 2) Or (Stops.ObjCount > 101) Then
    Raise EGfxModelError.CreateFmt('"%s" requires two to 101 color stops.', [AKey]);
  Result := Nil;
  SetLength(Result, Stops.ObjCount);
  For I := 0 To High(Result) Do Begin
    StopNode := RequireJSONNode(Stops[I], 'gradient stop');
    Result[I].Percent := ReadJSONInteger(StopNode, 'percent', 0, 100);
    Result[I].Color := ReadJSONColor(StopNode, 'color');
  End;
End;

Class Function TGfxDocument.FromJSON(Const AJSON: String): TGfxDocument;
Var
  Parser: TJSONParser;
  Tree: TJSONObj;
  Root, Counters, Item, Animation, TargetRef: TJSONNode;
  Items: TJSONArray;
  Document: TGfxDocument;
  Draft: TGfxAnimationDraft;
  StoredActive, StoredNextId, Version: Int64;
  Kind: TGfxNameKind;
  I, LayerIndex: Integer;
  Ref: TGfxReference;

  Function ReadObjectId(ANode: TJSONNode): TGfxId;
  Var
    L: Integer;
  Begin
    Result := ReadJSONInteger(ANode, 'id', 1, StoredNextId - 1);
    For L := 0 To Document.LayerCount - 1 Do
      If Document.Layers[L].FindObject(Result) <> Nil Then
        Raise EGfxModelError.CreateFmt('Duplicate object ID %d.', [Result]);
  End;

  Function ReadGeometry(ANode: TJSONNode): TGfxBoundaryEdge;
  Begin
    Result.Kind := TGfxSegmentKind(ReadJSONChoice(ANode, 'kind', SegmentKeys));
    Result.PointAId := ReadJSONInteger(ANode, 'pointA', 1, StoredNextId - 1);
    Result.PointBId := ReadJSONInteger(ANode, 'pointB', 1, StoredNextId - 1);
    Result.ControlPointId := GfxNoId;
    Result.SegmentId := GfxNoId;
    If Result.Kind In [gskArc, gskBezier] Then
      Result.ControlPointId := ReadJSONInteger(ANode, 'controlPoint', 1, StoredNextId - 1);
    Result.Reversed := False;
  End;

  Procedure ReadFillGradient(Entry: TJSONNode; Shape: TGfxFillObject);
  Var
    FillNode: TJSONNode;
  Begin
    FillNode := Nil;
    If (Version >= 9) And (RequireJSONField(Entry, 'edgeFill', True) <> Nil) Then Begin
      If (RequireJSONField(Entry, 'linearFill', True) <> Nil) Or
        (RequireJSONField(Entry, 'radialFill', True) <> Nil) Then
        Raise EGfxModelError.Create('An object cannot have more than one gradient fill.');
      FillNode := ReadJSONObject(Entry, 'edgeFill');
      Shape.SetGradientFill(gfkEdge, GfxNoId, GfxNoId, ReadJSONGradient(FillNode, 'stops'));
      Shape.EdgeWidth := ReadJSONDouble(FillNode, 'width');
    End
    Else If (Version >= 6) And (RequireJSONField(Entry, 'radialFill', True) <> Nil) Then Begin
      If RequireJSONField(Entry, 'linearFill', True) <> Nil Then
        Raise EGfxModelError.Create('An object cannot have both linear and radial fills.');
      FillNode := ReadJSONObject(Entry, 'radialFill');
      Shape.SetGradientFill(gfkRadial, ReadJSONInteger(FillNode, 'centerPoint', 1, StoredNextId - 1),
        ReadJSONInteger(FillNode, 'radiusPoint', 1, StoredNextId - 1),
        ReadJSONGradient(FillNode, 'stops'));
    End
    Else If (Version >= 5) And (RequireJSONField(Entry, 'linearFill', True) <> Nil) Then Begin
      FillNode := ReadJSONObject(Entry, 'linearFill');
      Shape.SetGradientFill(gfkLinear, ReadJSONInteger(FillNode, 'startPoint', 1, StoredNextId - 1),
        ReadJSONInteger(FillNode, 'endPoint', 1, StoredNextId - 1),
        ReadJSONGradient(FillNode, 'stops'));
    End;
    If (Version >= 9) And (FillNode <> Nil) And
      (RequireJSONField(FillNode, 'offset', True) <> Nil) Then
      Shape.GradientOffset := ReadJSONDouble(FillNode, 'offset');
  End;

  Procedure ReadLayer(ANode: TJSONNode);
  Var
    Layer: TGfxLayer;
    Entries, Edges, Cutouts: TJSONArray;
    Entry, Edge, WaveNode: TJSONNode;
    EdgeRefs: TGfxBoundary;
    Stroke: TGfxStroke;
    Segment: TGfxSegment;
    Wave: TGfxWave;
    Fill: TGfxFill;
    Area: TGfxArea;
    Geometry: TGfxBoundaryEdge;
    Id, ControlPoint2: TGfxId;
    CutoutIds: TGfxIdArray;
    CutoutId: Int64;
    Name: String;
    J, K: Integer;
  Begin
    Layer := Document.InsertLayer(Document.LayerCount,
      NormalizeGfxName(ReadJSONScalar(ANode, 'name', True)));
    Layer.Visible := ReadJSONBoolean(ANode, 'visible');
    Layer.Antialiasing := TGfxAntialiasing(ReadJSONChoice(ANode, 'antialiasing',
      AntialiasingKeys));
    Entries := ReadJSONArray(ANode, 'points');
    For J := 0 To Entries.ObjCount - 1 Do Begin
      Entry := RequireJSONNode(Entries[J], 'points item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Layer.AddPoint(GfxPosition(ReadJSONCoordinate(Entry, 'x'),
        ReadJSONCoordinate(Entry, 'y')), Name).FId := Id;
    End;
    Entries := ReadJSONArray(ANode, 'segments');
    For J := 0 To Entries.ObjCount - 1 Do Begin
      Entry := RequireJSONNode(Entries[J], 'segments item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Geometry := ReadGeometry(Entry);
      Stroke.Width := ReadJSONDouble(Entry, 'strokeWidth');
      If Stroke.Width < 0 Then
        Raise EGfxModelError.Create('Stored stroke width cannot be negative.');
      Stroke.Color := ReadJSONColor(Entry, 'strokeColor');
      ControlPoint2 := GfxNoId;
      If Geometry.Kind = gskBezier Then
        ControlPoint2 := ReadJSONInteger(Entry, 'controlPoint2', 1, StoredNextId - 1);
      Segment := Layer.AddSegment(Geometry.Kind, Geometry.PointAId, Geometry.PointBId,
        Geometry.ControlPointId, ControlPoint2, Stroke, Name);
      Segment.FId := Id;
      If Version >= GfxCircleFillJSONVersion Then Begin
        If RequireJSONField(Entry, 'fillColor', True) <> Nil Then Begin
          Fill.Color := ReadJSONColor(Entry, 'fillColor');
          Segment.Fill := Fill;
        End;
        ReadFillGradient(Entry, Segment);
      End;
      If Version >= 8 Then Begin
        If RequireJSONField(Entry, 'startCap', True) <> Nil Then
          Segment.StartCap := TGfxCapKind(ReadJSONChoice(Entry, 'startCap', CapKeys));
        If RequireJSONField(Entry, 'endCap', True) <> Nil Then
          Segment.EndCap := TGfxCapKind(ReadJSONChoice(Entry, 'endCap', CapKeys));
      End;
      If RequireJSONField(Entry, 'strokeGradient', True) <> Nil Then
        Segment.StrokeGradient := ReadJSONGradient(Entry, 'strokeGradient');
      If (Version >= GfxStrokeOffsetJSONVersion) And
        (RequireJSONField(Entry, 'strokeGradientOffset', True) <> Nil) Then Begin
        If Not Segment.HasGradientStroke Then
          Raise EGfxModelError.Create('A stroke gradient offset requires color stops.');
        Segment.StrokeGradientOffset := ReadJSONDouble(Entry, 'strokeGradientOffset');
      End;
      If RequireJSONField(Entry, 'lineWave', True) <> Nil Then Begin
        WaveNode := ReadJSONObject(Entry, 'lineWave');
        Wave.Amplitude := ReadJSONDouble(WaveNode, 'amplitude');
        Wave.Cycles := ReadJSONInteger(WaveNode, 'cycles', 1, GfxMaxWaveCycles);
        Wave.Phase := ReadJSONDouble(WaveNode, 'phase');
        Wave.HardStart := ReadJSONBoolean(WaveNode, 'hardStart');
        Wave.HardEnd := ReadJSONBoolean(WaveNode, 'hardEnd');
        Segment.Wave := Wave;
      End;
    End;
    Entries := ReadJSONArray(ANode, 'areas');
    For J := 0 To Entries.ObjCount - 1 Do Begin
      Entry := RequireJSONNode(Entries[J], 'areas item');
      Id := ReadObjectId(Entry);
      Name := NormalizeGfxName(ReadJSONScalar(Entry, 'name', True));
      Fill.Color := ReadJSONColor(Entry, 'fillColor');
      Edges := ReadJSONArray(Entry, 'boundary');
      EdgeRefs := Nil;
      SetLength(EdgeRefs, Edges.ObjCount);
      For K := 0 To High(EdgeRefs) Do Begin
        Edge := RequireJSONNode(Edges[K], 'boundary item');
        EdgeRefs[K] := ReadGeometry(Edge);
        If RequireJSONField(Edge, 'segment', True) <> Nil Then
          EdgeRefs[K].SegmentId := ReadJSONInteger(Edge, 'segment', 1, StoredNextId - 1);
        EdgeRefs[K].Reversed := ReadJSONBoolean(Edge, 'reversed');
      End;
      Area := Layer.AddArea(EdgeRefs, Fill, Name);
      Area.FId := Id;
      ReadFillGradient(Entry, Area);
    End;
    If Version >= GfxCutoutJSONVersion Then
      For J := 0 To Entries.ObjCount - 1 Do Begin
        Entry := RequireJSONNode(Entries[J], 'areas item');
        If RequireJSONField(Entry, 'cutoutIds', True) = Nil Then Continue;
        Cutouts := ReadJSONArray(Entry, 'cutoutIds');
        CutoutIds := Nil;
        SetLength(CutoutIds, Cutouts.ObjCount);
        For K := 0 To High(CutoutIds) Do Begin
          If Not (Cutouts[K] Is TJSONTerminal) Or TJSONTerminal(Cutouts[K]).IsString Or
            Not IsJSONNumber(TJSONTerminal(Cutouts[K]).Value, True) Or
            Not TryStrToInt64(TJSONTerminal(Cutouts[K]).Value, CutoutId) Or
            (CutoutId < 1) Or (CutoutId >= StoredNextId) Then
            Raise EGfxModelError.Create('Cutout IDs must be positive object IDs.');
          CutoutIds[K] := CutoutId;
        End;
        Layer.Areas[J].SetCutouts(CutoutIds);
      End;
  End;

Begin
  Parser := TJSONParser.Create;
  Try
    Try
      Tree := Parser.Parse(AJSON);
    Except
      On E: Exception Do
        If E.ClassType = Exception Then
          Raise EGfxModelError.Create(E.Message)
        Else
          Raise;
    End;
  Finally
    Parser.Free;
  End;
  Try
    Root := RequireJSONNode(Tree, 'document');
    Version := ReadJSONInteger(Root, 'version', 1, High(Int64));
    If (Version < 2) Or (Version > GfxJSONVersion) Then
      Raise EGfxModelError.Create('Unsupported GFX document version.');
    StoredNextId := ReadJSONInteger(Root, 'nextId', 1, High(TGfxId));
    Document := TGfxDocument.CreateEmpty;
    Try
      Document.ImageSize := ReadJSONInteger(Root, 'imageSize',
        GfxMinImageSize, GfxMaxImageSize);
      Counters := ReadJSONObject(Root, 'nameCounters');
      For Kind := Low(TGfxNameKind) To High(TGfxNameKind) Do
        Document.FNameCounters[Kind] := ReadJSONInteger(Counters,
          CounterKeys[Kind], 1, High(Int64));
      Items := ReadJSONArray(Root, 'layers');
      If Items.ObjCount = 0 Then
        Raise EGfxModelError.Create('A document must contain at least one layer.');
      // Factories validate the graph; restore each persisted ID before reading dependents.
      For I := 0 To Items.ObjCount - 1 Do
        ReadLayer(RequireJSONNode(Items[I], 'layers item'));
      Document.FNextId := StoredNextId;
      If Not TryJSONInteger(RequireJSONField(Root, 'activeLayer'), StoredActive) Then
        StoredActive := GfxNoLayer;
      If StoredActive < 0 Then
        LayerIndex := GfxNoLayer
      Else If StoredActive >= Document.LayerCount Then
        LayerIndex := Document.LayerCount
      Else
        LayerIndex := StoredActive;
      If (LayerIndex >= 0) And (LayerIndex < Document.LayerCount) And
        Document.Layers[LayerIndex].Visible Then
        Document.FActiveLayerIndex := LayerIndex
      Else
        Document.FActiveLayerIndex := Document.VisibleNeighbor(LayerIndex);
      Items := ReadJSONArray(Root, 'references');
      SetLength(Document.FReferences, Items.ObjCount);
      For I := 0 To Items.ObjCount - 1 Do Begin
        Item := RequireJSONNode(Items[I], 'references item');
        Ref.LayerIndex := ReadJSONInteger(Item, 'layer', GfxNoLayer,
          Document.LayerCount - 1);
        Ref.ObjectId := ReadJSONInteger(Item, 'object', 1, StoredNextId - 1);
        If (Ref.LayerIndex <> GfxNoLayer) And
          (Document.Layers[Ref.LayerIndex].FindObject(Ref.ObjectId) = Nil) Then
          Raise EGfxModelError.CreateFmt('Reference %d targets a missing object.', [I]);
        Document.FReferences[I] := Ref;
      End;
      If (Version = GfxAnimationJSONVersion) Or
        ((Version >= 8) And (RequireJSONField(Root, 'animationDraft', True) <> Nil)) Then Begin
        Animation := ReadJSONObject(Root, 'animationDraft');
        Draft.FrameCount := ReadJSONInteger(Animation, 'frameCount', 1, GfxMaxAnimationFrames);
        Draft.SheetColumns := ReadJSONInteger(Animation, 'sheetColumns', 0, GfxMaxAnimationFrames);
        Items := ReadJSONArray(Animation, 'keyframes');
        SetLength(Draft.Keyframes, Items.ObjCount);
        For I := 0 To Items.ObjCount - 1 Do Begin
          Item := RequireJSONNode(Items[I], 'keyframes item');
          Draft.Keyframes[I].Target := ReadJSONScalar(Item, 'target', True);
          Draft.Keyframes[I].Frame := ReadJSONScalar(Item, 'frame', True);
          Draft.Keyframes[I].Value := ReadJSONScalar(Item, 'value', True);
          If (Version >= GfxTargetReferenceJSONVersion) And
            (RequireJSONField(Item, 'targetReference', True) <> Nil) Then Begin
            TargetRef := ReadJSONObject(Item, 'targetReference');
            Draft.Keyframes[I].HasTargetReference := True;
            Draft.Keyframes[I].TargetReference.LayerIndex := ReadJSONInteger(TargetRef, 'layer',
              GfxNoLayer, Document.LayerCount - 1);
            Draft.Keyframes[I].TargetReference.ObjectId := ReadJSONInteger(TargetRef, 'object',
              GfxNoId, StoredNextId - 1);
          End;
        End;
        Document.AnimationDraft := Draft;
      End;
      Result := Document;
    Except
      Document.Free;
      Raise;
    End;
  Finally
    Tree.Free;
  End;
End;

Procedure TGfxDocument.SaveToFile(Const AFileName: String);
Var
  JSON, TempName: String;
  TempId: TGUID;
  Stream: TFileStream;
Begin
  JSON := ToJSON;
  If CreateGUID(TempId) <> 0 Then
    Raise EInOutError.Create('Cannot generate a temporary document file name.');
  TempName := ExtractFilePath(AFileName) + 'gfx-' + GUIDToString(TempId) + '.tmp';
  Try
    Stream := TFileStream.Create(TempName, fmCreate);
    Try
      Stream.WriteBuffer(JSON[1], Length(JSON));
    Finally
      Stream.Free;
    End;
{$IFDEF Windows}
    If Not Windows.MoveFileExW(PWideChar(UTF8Decode(TempName)),
      PWideChar(UTF8Decode(AFileName)), MOVEFILE_REPLACE_EXISTING) Then
{$ELSE}
    If Not SysUtils.RenameFile(TempName, AFileName) Then
{$ENDIF}
      RaiseLastOSError;
  Finally
    If FileExists(TempName) And Not SysUtils.DeleteFile(TempName) Then
      RaiseLastOSError;
  End;
End;

Class Function TGfxDocument.LoadFromFile(Const AFileName: String): TGfxDocument;
Var
  Stream: TStringStream;
Begin
  Stream := TStringStream.Create('');
  Try
    Stream.LoadFromFile(AFileName);
    Result := FromJSON(Stream.DataString);
  Finally
    Stream.Free;
  End;
End;

