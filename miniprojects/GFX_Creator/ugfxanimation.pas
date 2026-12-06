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

Unit ugfxanimation;

{$MODE ObjFPC}{$H+}

Interface

Uses
  ugfxmodel, ugfxtypes, ugfxraster;

Type
  TGfxAnimationScope = (asDocument, asLayer, asPoint, asSegment, asArea);
  TGfxAnimationProperty = (apRotation, apScale, apVisible, apAntialiasing,
    apX, apY, apStrokeWidth, apStroke, apStartCap, apEndCap, apWaveAmplitude,
    apWaveCycles, apWavePhase, apWaveStart, apWaveEnd, apFill, apGradientOffset, apEdgeWidth,
    apStrokeGradientOffset);

Const
  GfxAnimationModelValue = 'model';
  GfxAnimationPropertyName: Array[TGfxAnimationProperty] Of String = (
    'Rotation', 'Scale', 'Visible', 'Antialiasing', 'X', 'Y', 'StrokeWidth',
    'Stroke', 'StartCap', 'EndCap', 'WaveAmplitude', 'WaveCycles', 'WavePhase',
    'WaveStart', 'WaveEnd', 'Fill', 'GradientOffset', 'EdgeWidth', 'StrokeGradientOffset');

Function GfxCanAnimate(AScope: TGfxAnimationScope; AProperty: TGfxAnimationProperty;
  AObject: TGfxObject = Nil): Boolean;

Type
  TGfxAnimation = Class
  private Type
    TValue = Record
      Number: Double;
      Choice: Integer;
      Color: TGfxColor;
      Gradient: TGfxGradient;
    End;
    TKey = Record
      Frame: Integer;
      Value: TValue;
    End;
    TTrack = Record
      Layer: Integer;
      ObjectId: TGfxId;
      Field: TGfxAnimationProperty;
      Keys: Array Of TKey;
    End;
  private
    FSource: TGfxDocument;
    FFrameCount: Integer;
    FTracks: Array Of TTrack;
    Procedure AddKey(Const ARow: TGfxKeyframeDraft);
    Function ReadValue(Const AText: String; AProperty: TGfxAnimationProperty;
      AObject: TGfxObject): TValue;
    Class Function Sample(Const ATrack: TTrack; AFrame: Integer; Out AValue: TValue): Boolean; static;
    Class Procedure ApplyValue(ALayer: TGfxLayer; AObjectId: TGfxId;
      AProperty: TGfxAnimationProperty; Const AValue: TValue); static;
  public
    // The source must remain unchanged and outlive the compiled animation.
    Constructor Create(ASource: TGfxDocument; Const ADraft: TGfxAnimationDraft);
    Function CreateFrame(AFrame: Integer): TGfxDocument;
    Function RenderFramePixels(AFrame, ASize: Integer): TGfxPixels;
  End;

Implementation

Uses
  SysUtils, Math;

Function GfxCanAnimate(AScope: TGfxAnimationScope; AProperty: TGfxAnimationProperty;
  AObject: TGfxObject): Boolean;
Begin
  If (AScope In [asArea, asSegment]) And (AProperty In [apFill, apGradientOffset, apEdgeWidth]) Then Begin
    If AObject = Nil Then Exit(True);
    If Not (AObject Is TGfxFillObject) Or Not TGfxFillObject(AObject).SupportsFill Then
      Exit(False);
    Case AProperty Of
      apGradientOffset: Exit(TGfxFillObject(AObject).FillKind <> gfkSolid);
      apEdgeWidth: Exit(TGfxFillObject(AObject).FillKind = gfkEdge);
    End;
    Exit(True);
  End;
  Case AScope Of
    asDocument: Result := AProperty In [apRotation, apScale];
    asLayer: Result := AProperty In [apRotation, apScale, apVisible, apAntialiasing];
    asPoint: Result := AProperty In [apX, apY];
    asSegment: Begin
        Result := AProperty In [apStrokeWidth..apWaveEnd, apStrokeGradientOffset];
        If (AProperty = apStrokeGradientOffset) And (AObject Is TGfxSegment) Then
          Result := TGfxSegment(AObject).HasGradientStroke;
        If (AObject Is TGfxSegment) And (TGfxSegment(AObject).Kind = gskCircle) Then
          Result := Result And Not (AProperty In [apStartCap, apEndCap, apWaveStart, apWaveEnd]);
      End;
    asArea: Result := False;
  End;
End;

Function ReadNumber(Const AText: String): Double;
Var
  Settings: TFormatSettings;
Begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  If Not TryStrToFloat(StringReplace(AText, ',', '.', [rfReplaceAll]), Result, Settings) Then
    Raise EGfxModelError.Create('Enter a number.');
  GfxRequireFinite(Result, 'Keyframe value');
End;

Function ReadChoice(Const AText: String; Const AChoices: Array Of String): Integer;
Var
  I: Integer;
  Choices: String;
Begin
  Choices := '';
  For I := 0 To High(AChoices) Do Begin
    If SameText(AText, AChoices[I]) Then Exit(I);
    If I > 0 Then Choices := Choices + ', ';
    Choices := Choices + AChoices[I];
  End;
  Raise EGfxModelError.CreateFmt('Use one of: %s.', [Choices]);
End;

Function ReadColor(Const AText: String): TGfxColor;
Var
  I: Integer;
  Value: Int64;
Begin
  If (Length(AText) <> 9) Or (AText[1] <> '#') Then
    Raise EGfxModelError.Create('Enter an RGBA color as #RRGGBBAA.');
  For I := 2 To 9 Do
    If Not (AText[I] In ['0'..'9', 'a'..'f', 'A'..'F']) Then
      Raise EGfxModelError.Create('Enter an RGBA color as #RRGGBBAA.');
  Value := StrToInt64('$' + Copy(AText, 2, 8));
  Result := GfxColor(Value Shr 24, (Value Shr 16) And $FF, (Value Shr 8) And $FF,
    Value And $FF);
End;

Function ReadGradient(Const AText: String): TGfxGradient;
Var
  Rest, Stop: String;
  Separator, Colon, Percent, I: Integer;
Begin
  Result := Nil;
  Rest := AText;
  Repeat
    Separator := Pos(';', Rest);
    If Separator = 0 Then Stop := Rest
    Else Stop := Copy(Rest, 1, Separator - 1);
    Colon := Pos(':', Stop);
    If (Colon = 0) Or Not TryStrToInt(Trim(Copy(Stop, 1, Colon - 1)), Percent) Or
      (Percent < 0) Or (Percent > 100) Then
      Raise EGfxModelError.Create('Enter gradient stops as 0:#RRGGBBAA;100:#RRGGBBAA.');
    I := Length(Result);
    SetLength(Result, I + 1);
    Result[I].Percent := Percent;
    Result[I].Color := ReadColor(Trim(Copy(Stop, Colon + 1, MaxInt)));
    If Separator = 0 Then Break;
    Delete(Rest, 1, Separator);
  Until False;
  GfxValidateGradient(Result);
End;

Function TGfxAnimation.ReadValue(Const AText: String; AProperty: TGfxAnimationProperty;
  AObject: TGfxObject): TValue;
Var
  Text: String;
Begin
  Result := Default(TValue);
  Text := Trim(AText);
  If SameText(Text, GfxAnimationModelValue) Then Begin
    If Not (AProperty In [apX, apY]) Then
      Raise EGfxModelError.CreateFmt('"%s" is only available for point X and Y.',
        [GfxAnimationModelValue]);
    If AProperty = apX Then Result.Number := TGfxPoint(AObject).Position.X
    Else Result.Number := TGfxPoint(AObject).Position.Y;
    Exit;
  End;
  Case AProperty Of
    apRotation, apScale, apX, apY, apStrokeWidth, apWaveAmplitude, apWavePhase,
    apGradientOffset, apEdgeWidth, apStrokeGradientOffset: Begin
        Result.Number := ReadNumber(Text);
        Case AProperty Of
          apScale:
            If (Result.Number <= 0) Or (Result.Number > GfxMaxAnimationScale) Then
              Raise EGfxModelError.CreateFmt('Scale must be greater than zero and at most %d.',
                [GfxMaxAnimationScale]);
          apX, apY:
            If Abs(Result.Number) > 0.5 Then
              Raise EGfxModelError.Create('Point coordinates must be between -0.5 and 0.5.');
          apStrokeWidth:
            If Result.Number < 0 Then
              Raise EGfxModelError.Create('Stroke width cannot be negative.');
          apWaveAmplitude:
            If (Result.Number < 0) Or (Result.Number > FSource.ImageSize) Then
              Raise EGfxModelError.Create('Wave amplitude must be between zero and the image width.');
          apWavePhase:
            If Abs(Result.Number) > 360 Then
              Raise EGfxModelError.Create('Wave phase must be between -360 and 360 degrees.');
        End;
        If AProperty In [apStrokeWidth, apWaveAmplitude, apEdgeWidth] Then
          Result.Number := Result.Number / FSource.ImageSize;
        If AProperty = apEdgeWidth Then GfxValidateEdgeWidth(Result.Number);
      End;
    apWaveCycles:
      If Not TryStrToInt(Text, Result.Choice) Or (Result.Choice < 1) Or
        (Result.Choice > GfxMaxWaveCycles) Then
        Raise EGfxModelError.CreateFmt('Use a whole wave cycle count from 1 to %d.', [GfxMaxWaveCycles]);
    apVisible: Result.Choice := ReadChoice(Text, ['False', 'True']);
    apAntialiasing: Result.Choice := ReadChoice(Text, ['Off', '2x2', '4x4', '8x8']);
    apStartCap, apEndCap: Result.Choice := ReadChoice(Text, ['Round', 'Flat', 'Triangle']);
    apWaveStart, apWaveEnd: Result.Choice := ReadChoice(Text, ['Fade', 'Hard']);
    apStroke, apFill:
      If Pos(':', Text) > 0 Then Begin
        If (AProperty = apFill) And (TGfxFillObject(AObject).FillKind = gfkSolid) Then
          Raise EGfxModelError.Create('Set up a gradient fill in the main editor first.');
        Result.Gradient := ReadGradient(Text);
      End
      Else
        Result.Color := ReadColor(Text);
  End;
End;

Procedure TGfxAnimation.AddKey(Const ARow: TGfxKeyframeDraft);
Var
  Path, Name: String;
  Dot, I, J: Integer;
  Field, Candidate: TGfxAnimationProperty;
  Scope: TGfxAnimationScope;
  Ref: TGfxReference;
  Obj: TGfxObject;
  Key: TKey;
Begin
  If Not TryStrToInt(Trim(ARow.Frame), Key.Frame) Or (Key.Frame < 1) Or
    (Key.Frame > FFrameCount + 1) Then
    Raise EGfxModelError.CreateFmt('Frame must be from 1 to %d.', [FFrameCount + 1]);
  Path := Trim(ARow.Target);
  Dot := LastDelimiter('.', Path);
  Name := Trim(Copy(Path, Dot + 1, MaxInt));
  If SameText(Name, 'StrokeColor') Then Name := GfxAnimationPropertyName[apStroke];
  If SameText(Name, 'FillColor') Then Name := GfxAnimationPropertyName[apFill];
  I := -1;
  For Candidate := Low(Candidate) To High(Candidate) Do
    If SameText(Name, GfxAnimationPropertyName[Candidate]) Then Begin
      I := Ord(Candidate);
      Break;
    End;
  If I < 0 Then
    Raise EGfxModelError.CreateFmt('Unknown animation property "%s".', [Name]);
  Field := TGfxAnimationProperty(I);

  Ref.LayerIndex := GfxNoLayer;
  Ref.ObjectId := GfxNoId;
  Obj := Nil;
  Scope := asDocument;
  If ARow.HasTargetReference Or (Dot > 0) Then Begin
    If ARow.HasTargetReference Then
      Ref := ARow.TargetReference
    Else
      Ref := FSource.ResolveAnimationPath(Trim(Copy(Path, 1, Dot - 1)));
    If (Ref.LayerIndex < 0) Or (Ref.LayerIndex >= FSource.LayerCount) Then
      Raise EGfxModelError.CreateFmt('Missing animation target "%s".', [ARow.Target]);
    If Ref.ObjectId <> GfxNoId Then Begin
      Obj := FSource.Layers[Ref.LayerIndex].FindObject(Ref.ObjectId);
      If Obj = Nil Then
        Raise EGfxModelError.CreateFmt('Missing animation target "%s".', [ARow.Target]);
      If Obj Is TGfxPoint Then Scope := asPoint
      Else If Obj Is TGfxSegment Then Scope := asSegment
      Else Scope := asArea;
    End
    Else Scope := asLayer;
  End;
  If Not GfxCanAnimate(Scope, Field, Obj) Then
    Raise EGfxModelError.CreateFmt('Property "%s" does not apply to this target.', [Name]);
  Key.Value := ReadValue(ARow.Value, Field, Obj);
  I := 0;
  While I < Length(FTracks) Do Begin
    If (FTracks[I].Layer = Ref.LayerIndex) And (FTracks[I].ObjectId = Ref.ObjectId) And
      (FTracks[I].Field = Field) Then Break;
    Inc(I);
  End;
  If I = Length(FTracks) Then Begin
    SetLength(FTracks, I + 1);
    FTracks[I].Layer := Ref.LayerIndex;
    FTracks[I].ObjectId := Ref.ObjectId;
    FTracks[I].Field := Field;
  End;
  With FTracks[I] Do Begin
    J := 0;
    While (J < Length(Keys)) And (Keys[J].Frame < Key.Frame) Do Inc(J);
    If (J < Length(Keys)) And (Keys[J].Frame = Key.Frame) Then
      Raise EGfxModelError.Create('This target already has a key at that frame.');
    SetLength(Keys, Length(Keys) + 1);
    For I := High(Keys) Downto J + 1 Do Keys[I] := Keys[I - 1];
    Keys[J] := Key;
  End;
End;

Constructor TGfxAnimation.Create(ASource: TGfxDocument; Const ADraft: TGfxAnimationDraft);
Var
  I: Integer;
Begin
  Inherited Create;
  FSource := ASource;
  FFrameCount := ADraft.FrameCount;
  If (FFrameCount < 1) Or (FFrameCount > GfxMaxAnimationFrames) Then
    Raise EGfxModelError.Create('Invalid animation frame count.');
  For I := 0 To High(ADraft.Keyframes) Do
    With ADraft.Keyframes[I] Do Begin
      If (Trim(Target) = '') And (Trim(Frame) = '') And (Trim(Value) = '') Then Continue;
      Try
        AddKey(ADraft.Keyframes[I]);
      Except
        On E: EGfxModelError Do
          Raise EGfxModelError.CreateFmt('Row %d: %s', [I + 1, E.Message]);
      End;
    End;
End;

Class Function TGfxAnimation.Sample(Const ATrack: TTrack; AFrame: Integer;
  Out AValue: TValue): Boolean;
Var
  I: Integer;
  T: Double;
  A, B: TGfxColor;
Begin
  If AFrame < ATrack.Keys[0].Frame Then Exit(False);
  I := High(ATrack.Keys);
  While ATrack.Keys[I].Frame > AFrame Do Dec(I);
  AValue := ATrack.Keys[I].Value;
  If (I < High(ATrack.Keys)) And (AFrame <> ATrack.Keys[I].Frame) Then Begin
    T := (AFrame - ATrack.Keys[I].Frame) / (ATrack.Keys[I + 1].Frame - ATrack.Keys[I].Frame);
    Case ATrack.Field Of
      apRotation, apScale, apX, apY, apStrokeWidth, apWaveAmplitude, apWavePhase,
      apGradientOffset, apEdgeWidth, apStrokeGradientOffset:
        AValue.Number := (1 - T) * AValue.Number + T * ATrack.Keys[I + 1].Value.Number;
      apStroke, apFill:
        If (Length(AValue.Gradient) = 0) And (Length(ATrack.Keys[I + 1].Value.Gradient) = 0) Then Begin
          A := AValue.Color;
          B := ATrack.Keys[I + 1].Value.Color;
          AValue.Color := GfxColor(Round((1 - T) * A.R + T * B.R),
            Round((1 - T) * A.G + T * B.G), Round((1 - T) * A.B + T * B.B),
            Round((1 - T) * A.A + T * B.A));
        End;
    End;
  End;
  Result := True;
End;

Class Procedure TGfxAnimation.ApplyValue(ALayer: TGfxLayer; AObjectId: TGfxId;
  AProperty: TGfxAnimationProperty; Const AValue: TValue);
Var
  Obj: TGfxObject;
  Position: TGfxPosition;
  Segment: TGfxSegment;
  Stroke: TGfxStroke;
  Wave: TGfxWave;
  Shape: TGfxFillObject;
  Fill: TGfxFill;
Begin
  Obj := ALayer.FindObject(AObjectId);
  Case AProperty Of
    apVisible: ALayer.Visible := AValue.Choice <> 0;
    apAntialiasing: ALayer.Antialiasing := TGfxAntialiasing(AValue.Choice);
    apX, apY: Begin
        Position := TGfxPoint(Obj).Position;
        If AProperty = apX Then Position.X := AValue.Number
        Else Position.Y := AValue.Number;
        TGfxPoint(Obj).Position := Position;
      End;
    apStrokeWidth, apStroke: Begin
        Segment := TGfxSegment(Obj);
        Stroke := Segment.Stroke;
        If AProperty = apStrokeWidth Then Stroke.Width := AValue.Number
        Else Begin
          Segment.StrokeGradient := AValue.Gradient;
          If Length(AValue.Gradient) = 0 Then Stroke.Color := AValue.Color;
        End;
        Segment.Stroke := Stroke;
      End;
    apStartCap: TGfxSegment(Obj).StartCap := TGfxCapKind(AValue.Choice);
    apEndCap: TGfxSegment(Obj).EndCap := TGfxCapKind(AValue.Choice);
    apGradientOffset: TGfxFillObject(Obj).GradientOffset := AValue.Number;
    apStrokeGradientOffset: TGfxSegment(Obj).StrokeGradientOffset := AValue.Number;
    apEdgeWidth: TGfxFillObject(Obj).EdgeWidth := AValue.Number;
    apWaveAmplitude..apWaveEnd: Begin
        Segment := TGfxSegment(Obj);
        Wave := Segment.Wave;
        Case AProperty Of
          apWaveAmplitude: Wave.Amplitude := AValue.Number;
          apWaveCycles: Wave.Cycles := AValue.Choice;
          apWavePhase: Wave.Phase := AValue.Number;
          apWaveStart: Wave.HardStart := AValue.Choice <> 0;
          apWaveEnd: Wave.HardEnd := AValue.Choice <> 0;
        End;
        Segment.Wave := Wave;
      End;
    apFill: Begin
        Shape := TGfxFillObject(Obj);
        If Length(AValue.Gradient) > 0 Then
          Shape.SetGradientFill(Shape.FillKind, Shape.FillStartId, Shape.FillEndId, AValue.Gradient)
        Else Begin
          Fill.Color := AValue.Color;
          Shape.ClearFillGradient;
          Shape.Fill := Fill;
        End;
      End;
  End;
End;

Function TGfxAnimation.CreateFrame(AFrame: Integer): TGfxDocument;
Var
  Frame: TGfxDocument;
  Transforms: Array Of Record
    Scale, Rotation: Double;
  End;
  Value: TValue;
  I: Integer;
  Scale, Rotation: Double;
Begin
  If (AFrame < 1) Or (AFrame > FFrameCount) Then
    Raise EGfxModelError.CreateFmt('Output frame must be from 1 to %d.', [FFrameCount]);
  Frame := FSource.Clone;
  Try
    Transforms := Nil;
    SetLength(Transforms, Frame.LayerCount);
    For I := 0 To High(Transforms) Do Transforms[I].Scale := 1;
    Scale := 1;
    Rotation := 0;
    For I := 0 To High(FTracks) Do
      With FTracks[I] Do
        If Sample(FTracks[I], AFrame, Value) Then
          Case Field Of
            apScale:
              If Layer = GfxNoLayer Then Scale := Value.Number
              Else Transforms[Layer].Scale := Value.Number;
            apRotation:
              If Layer = GfxNoLayer Then Rotation := FMod(Value.Number, 360)
              Else Transforms[Layer].Rotation := FMod(Value.Number, 360);
            Else
              ApplyValue(Frame.Layers[Layer], ObjectId, Field, Value);
          End;
    For I := 0 To High(Transforms) Do
      Try
        Frame.Layers[I].TransformAnimationGeometry(Scale * Transforms[I].Scale,
          Rotation + Transforms[I].Rotation);
      Except
        On E: EGfxModelError Do
          Raise EGfxModelError.CreateFmt('Frame %d, layer "%s": %s',
            [AFrame, Frame.Layers[I].Name, E.Message]);
      End;
    Result := Frame;
  Except
    Frame.Free;
    Raise;
  End;
End;

Function TGfxAnimation.RenderFramePixels(AFrame, ASize: Integer): TGfxPixels;
Var
  Frame: TGfxDocument;
Begin
  Frame := CreateFrame(AFrame);
  Try
    Frame.ImageSize := ASize;
    Result := RenderGfxDocument(Frame);
  Finally
    Frame.Free;
  End;
End;

End.
