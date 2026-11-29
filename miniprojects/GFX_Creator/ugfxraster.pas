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

Unit ugfxraster;

{$MODE objfpc}{$H+}

Interface

Uses
  ugfxtypes, ugfxmodel;

Type
  TGfxPixels = Array Of TGfxColor;

  // Row-major straight RGBA, top row first. Area boundaries still use straight edges.
Function RenderGfxDocument(ADocument: TGfxDocument): TGfxPixels;
Function TryAreaInteriorPoint(Area: TGfxArea; Out Position: TGfxPosition): Boolean;

Implementation

Uses
  Math;

Type
  TPremultiplied = Record
    R, G, B, A: Single;
  End;
  TSampleBuffer = Array Of TPremultiplied;
  TContour = Array Of TGfxPosition;
  TBounds = Record
    Left, Top, Right, Bottom: Integer;
  End;
  TStrokeMask = Record
    Bounds: TBounds;
    Stride: Integer;
    Covered: Array Of Boolean;
    Nearest: Array Of Record
      DistanceSquared, Normal: Single;
    End;
  End;
  PStrokeMask = ^TStrokeMask;
  TStrokeJoin = Record
    Active, OwnsSeam: Boolean;
    Split, Bevel: TGfxPosition;
    BevelOffset, Extent: Double;
  End;
  TStrokeJoins = Array Of TStrokeJoin;

Function ToSample(Const P: TGfxPosition; ASize: Integer): TGfxPosition;
Begin
  Result := GfxPosition((P.X + 0.5) * ASize, (0.5 - P.Y) * ASize);
End;

Function Premultiply(Const C: TGfxColor): TPremultiplied;
Begin
  Result.A := C.A / 255;
  Result.R := C.R * Result.A;
  Result.G := C.G * Result.A;
  Result.B := C.B * Result.A;
End;

Procedure Over(Var Dest: TPremultiplied; Const Source: TPremultiplied);
Var
  Remaining: Single;
Begin
  Remaining := 1 - Source.A;
  Dest.R := Source.R + Dest.R * Remaining;
  Dest.G := Source.G + Dest.G * Remaining;
  Dest.B := Source.B + Dest.B * Remaining;
  Dest.A := Source.A + Dest.A * Remaining;
End;

Function SampleBounds(AX1, AY1, AX2, AY2: Double; ASize: Integer): TBounds;
Begin
  Result.Left := Floor(Max(0.0, AX1));
  Result.Top := Floor(Max(0.0, AY1));
  Result.Right := Ceil(Min(ASize, AX2)) - 1;
  Result.Bottom := Ceil(Min(ASize, AY2)) - 1;
End;

Function TryArcCenter(Const A, B, Control: TGfxPosition;
  Out Center: TGfxPosition; Out ControlSide: Double): Boolean; forward;

Procedure AppendContourPoint(Var Contour: TContour; Var Count: Integer;
  Const P: TGfxPosition);
Begin
  If Count = Length(Contour) Then SetLength(Contour, Max(8, Count * 2));
  Contour[Count] := P;
  Inc(Count);
End;

Procedure AppendBezier(Var Contour: TContour; Var Count: Integer;
  Const A, C1, C2, B: TGfxPosition); forward;

Function ArcSweep(Const A, B, Center: TGfxPosition; Side: Double): Double;
Begin
  Result := ArcTan2(B.Y - Center.Y, B.X - Center.X) -
    ArcTan2(A.Y - Center.Y, A.X - Center.X);
  If (Side < 0) And (Result < 0) Then Result := Result + 2 * Pi;
  If (Side > 0) And (Result > 0) Then Result := Result - 2 * Pi;
End;

Function MakeWavePath(Segment: TGfxSegment; ASize: Integer): TContour;
Const
  LookupSteps = 1024;
  TangentTolerance = 1E-8;
Var
  Wave: TGfxWave;
  Kind: TGfxSegmentKind;
  A, B, C1, C2, Center, P, Tangent: TGfxPosition;
  StartAngle, Sweep, Radius, Side, Angle, DX, DY, L, Amplitude, Phase,
    T, U, Fraction, Fade, Offset, Distance, TangentLength: Double;
  LengthAt: Array Of Double;
  Cusps: Array[0..1] Of Double;
  I, J, Steps, LookupIndex, CuspCount: Integer;

  Function BezierPoint(T: Double): TGfxPosition;
  Var
    U, W0, W1, W2, W3: Double;
  Begin
    U := 1 - T;
    W0 := U * U * U;
    W1 := 3 * U * U * T;
    W2 := 3 * U * T * T;
    W3 := T * T * T;
    Result := GfxPosition(W0 * A.X + W1 * C1.X + W2 * C2.X + W3 * B.X,
      W0 * A.Y + W1 * C1.Y + W2 * C2.Y + W3 * B.Y);
  End;

  Function BezierTangent(T: Double): TGfxPosition;
  Var
    U: Double;
  Begin
    U := 1 - T;
    Result := GfxPosition(Sqr(U) * (C1.X - A.X) + 2 * U * T * (C2.X - C1.X) +
      Sqr(T) * (B.X - C2.X), Sqr(U) * (C1.Y - A.Y) +
      2 * U * T * (C2.Y - C1.Y) + Sqr(T) * (B.Y - C2.Y));
  End;

  Procedure FindCusps;
  Var
    QA, QB, QC, Scale, Discriminant, Root, D0, D1, D2: Double;

    Procedure CheckRoot(Root: Double);
    Var
      V: TGfxPosition;
      Index: Integer;
      Position: Double;
    Begin
      If (Root <= 0) Or (Root >= 1) Then Exit;
      V := BezierTangent(Root);
      If Hypot(V.X, V.Y) > L * TangentTolerance Then Exit;
      Position := Root * LookupSteps;
      Index := Min(LookupSteps - 1, Floor(Position));
      Cusps[CuspCount] := LengthAt[Index] + (Position - Index) *
        (LengthAt[Index + 1] - LengthAt[Index]);
      Inc(CuspCount);
    End;

  Begin
    If Max(Max(Abs(C1.X - A.X), Abs(C2.X - C1.X)), Abs(B.X - C2.X)) >=
      Max(Max(Abs(C1.Y - A.Y), Abs(C2.Y - C1.Y)), Abs(B.Y - C2.Y)) Then Begin
      D0 := C1.X - A.X;
      D1 := C2.X - C1.X;
      D2 := B.X - C2.X;
    End
    Else Begin
      D0 := C1.Y - A.Y;
      D1 := C2.Y - C1.Y;
      D2 := B.Y - C2.Y;
    End;
    QA := D0 - 2 * D1 + D2;
    QB := 2 * (D1 - D0);
    QC := D0;
    Scale := Max(Max(Abs(QA), Abs(QB)), Abs(QC));
    If Abs(QA) <= Scale * TangentTolerance Then Begin
      If Abs(QB) > Scale * TangentTolerance Then CheckRoot(-QC / QB);
      Exit;
    End;
    Discriminant := Sqr(QB) - 4 * QA * QC;
    If Discriminant < -Sqr(Scale * TangentTolerance) Then Exit;
    Root := Sqrt(Max(0.0, Discriminant));
    CheckRoot((-QB - Root) / (2 * QA));
    If Root > 0 Then CheckRoot((-QB + Root) / (2 * QA));
  End;

Begin
  Result := Nil;
  Wave := Segment.Wave;
  If Wave.Amplitude = 0 Then Exit;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  Kind := Segment.Kind;
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L := Hypot(DX, DY);
  Amplitude := Wave.Amplitude * ASize;
  Phase := DegToRad(Wave.Phase);
  Steps := Wave.Cycles * Max(32, Ceil(8 * Sqrt(Amplitude)));
  CuspCount := 0;
  LookupIndex := 0;
  Radius := 0;
  Sweep := 0;
  StartAngle := 0;
  Center := A;
  If Kind = gskArc Then Begin
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    If TryArcCenter(A, B, C1, Center, Side) Then Begin
      Radius := Hypot(A.X - Center.X, A.Y - Center.Y);
      StartAngle := ArcTan2(A.Y - Center.Y, A.X - Center.X);
      Sweep := ArcSweep(A, B, Center, Side);
    End
    Else
      Kind := gskLine;
  End;
  If Kind = gskCircle Then Begin
    Radius := L;
    If Radius = 0 Then Exit;
    StartAngle := ArcTan2(DY, DX);
    Sweep := -2 * Pi;
  End;
  If Kind In [gskArc, gskCircle] Then
    Steps := Max(Steps, Ceil(Min(4096, Abs(Sweep) * Sqrt(Radius + Amplitude))));
  If Kind = gskBezier Then Begin
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    C2 := ToSample(Segment.ControlPoint2.Position, ASize);
    LengthAt := Nil;
    SetLength(LengthAt, LookupSteps + 1);
    P := A;
    For I := 1 To LookupSteps Do Begin
      Tangent := BezierPoint(I / LookupSteps);
      LengthAt[I] := LengthAt[I - 1] + Hypot(Tangent.X - P.X, Tangent.Y - P.Y);
      P := Tangent;
    End;
    L := LengthAt[LookupSteps];
    If L = 0 Then Exit;
    FindCusps;
    Steps := Max(Steps, LookupSteps);
  End;
  If (Kind = gskLine) And (L = 0) Then Exit;
  SetLength(Result, Steps + 1);
  For I := 0 To Steps Do Begin
    T := I / Steps;
    Fade := 1;
    If Kind <> gskCircle Then Begin
      If Not Wave.HardStart Then Fade := Min(Fade, 2 * Wave.Cycles * T);
      If Not Wave.HardEnd Then Fade := Min(Fade, 2 * Wave.Cycles * (1 - T));
    End;
    Distance := L * T;
    For J := 0 To CuspCount - 1 Do
      Fade := Min(Fade, 2 * Wave.Cycles * Abs(Distance - Cusps[J]) / L);
    If (I = 0) Or (I = Steps) Then
      Offset := Sin(Phase)
    Else
      Offset := Sin(Phase + 2 * Pi * Wave.Cycles * T);
    Offset := Amplitude * Offset * Sqr(Fade) * (3 - 2 * Fade);
    Case Kind Of
      gskLine:
        Result[I] := GfxPosition(A.X + DX * T + DY / L * Offset,
          A.Y + DY * T - DX / L * Offset);
      gskArc, gskCircle: Begin
          Angle := StartAngle + Sweep * T;
          U := Max(0.0, Radius + Offset);
          If (Kind = gskArc) And ((I = 0) Or (I = Steps)) Then Begin
            If I = 0 Then
              P := A
            Else
              P := B;
            Result[I] := GfxPosition(P.X + (P.X - Center.X) / Radius * (U - Radius),
              P.Y + (P.Y - Center.Y) / Radius * (U - Radius));
          End
          Else
            Result[I] := GfxPosition(Center.X + U * Cos(Angle), Center.Y + U * Sin(Angle));
        End;
      gskBezier: Begin
          While (LookupIndex < LookupSteps - 1) And (LengthAt[LookupIndex + 1] < Distance) Do
            Inc(LookupIndex);
          U := LengthAt[LookupIndex + 1] - LengthAt[LookupIndex];
          Fraction := 0;
          If U > 0 Then Fraction := (Distance - LengthAt[LookupIndex]) / U;
          U := (LookupIndex + Fraction) / LookupSteps;
          If I = Steps Then U := 1;
          P := BezierPoint(U);
          Tangent := BezierTangent(U);
          TangentLength := Hypot(Tangent.X, Tangent.Y);
          If (TangentLength <= L * TangentTolerance) And ((I = 0) Or (I = Steps)) Then Begin
            If I = 0 Then
              Tangent := BezierTangent(1 / LookupSteps)
            Else
              Tangent := BezierTangent(1 - 1 / LookupSteps);
            TangentLength := Hypot(Tangent.X, Tangent.Y);
          End;
          If TangentLength > L * TangentTolerance Then
            P := GfxPosition(P.X + Tangent.Y / TangentLength * Offset,
              P.Y - Tangent.X / TangentLength * Offset);
          Result[I] := P;
        End;
    End;
  End;
  If Kind = gskCircle Then Result[Steps] := Result[0];
End;

Procedure AppendArc(Var Contour: TContour; Var Count: Integer;
  Const A, Control, B: TGfxPosition);
Var
  Center: TGfxPosition;
  Side, Radius, StartAngle, Sweep, Angle: Double;
  I, Steps: Integer;
Begin
  AppendContourPoint(Contour, Count, A);
  If Not TryArcCenter(A, B, Control, Center, Side) Then Exit;
  Radius := Hypot(A.X - Center.X, A.Y - Center.Y);
  StartAngle := ArcTan2(A.Y - Center.Y, A.X - Center.X);
  Sweep := ArcSweep(A, B, Center, Side);
  Steps := Max(1, Ceil(Min(4096, Abs(Sweep) * Sqrt(Radius))));
  For I := 1 To Steps - 1 Do Begin
    Angle := StartAngle + Sweep * (I / Steps);
    AppendContourPoint(Contour, Count,
      GfxPosition(Center.X + Radius * Cos(Angle), Center.Y + Radius * Sin(Angle)));
  End;
End;

Function BuildAreaContour(Area: TGfxArea; ASize: Integer): TContour;
Var
  WavePath: TContour;
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  A, B, C1, C2: TGfxPosition;
  StartId, EndId: TGfxId;
  I, J, Count: Integer;
Begin
  Result := Nil;
  Count := 0;
  For I := 0 To Area.BoundaryCount - 1 Do Begin
    Edge := Area.Boundary[I];
    If Edge.Kind <> gskLine Then
      Raise EGfxModelError.CreateFmt('The preview does not support standalone curved edges in area "%s" yet.',
        [Area.Name]);
    StartId := GfxEdgeStartId(Edge);
    If Edge.Reversed Then
      EndId := Edge.PointAId
    Else
      EndId := Edge.PointBId;
    A := ToSample(Area.Layer.RequirePoint(StartId).Position, ASize);
    Segment := Area.BoundarySegment(I);
    If Segment = Nil Then Begin
      AppendContourPoint(Result, Count, A);
      Continue;
    End;
    B := ToSample(Area.Layer.RequirePoint(EndId).Position, ASize);
    WavePath := MakeWavePath(Segment, ASize);
    If (Length(WavePath) > 0) Or (Segment.Kind = gskLine) Then Begin
      AppendContourPoint(Result, Count, A);
      If Length(WavePath) > 0 Then Begin
        If StartId = Segment.PointAId Then
          For J := 0 To High(WavePath) Do
            AppendContourPoint(Result, Count, WavePath[J])
        Else
          For J := High(WavePath) Downto 0 Do
            AppendContourPoint(Result, Count, WavePath[J]);
        AppendContourPoint(Result, Count, B);
      End;
      Continue;
    End;
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    If Segment.Kind = gskArc Then
      AppendArc(Result, Count, A, C1, B)
    Else Begin
      C2 := ToSample(Segment.ControlPoint2.Position, ASize);
      If StartId = Segment.PointAId Then
        AppendBezier(Result, Count, A, C1, C2, B)
      Else
        AppendBezier(Result, Count, A, C2, C1, B);
    End;
  End;
  SetLength(Result, Count);
End;

Function TryContourCrossing(Const A, B: TGfxPosition; Y: Double; Out X: Double): Boolean;
Inline;
Begin
  Result := (A.Y > Y) <> (B.Y > Y);
  If Result Then X := A.X + (Y - A.Y) * (B.X - A.X) / (B.Y - A.Y);
End;

Function TryAreaInteriorPoint(Area: TGfxArea; Out Position: TGfxPosition): Boolean;
Var
  Contour: TContour;
  Crossings: Array Of Double;
  Vertex: TGfxPosition;
  Size: Integer;
  MinY, MaxY, MidY, Lo, Hi: Double;

  Function FindInterval(Y: Double; Out Point: TGfxPosition): Boolean;
  Var
    I, J, K, Count: Integer;
    X, LeftX, RightX, BestWidth: Double;
  Begin
    Count := 0;
    J := High(Contour);
    For I := 0 To High(Contour) Do Begin
      If TryContourCrossing(Contour[I], Contour[J], Y, X) Then Begin
        K := Count;
        While (K > 0) And (Crossings[K - 1] > X) Do Begin
          Crossings[K] := Crossings[K - 1];
          Dec(K);
        End;
        Crossings[K] := X;
        Inc(Count);
      End;
      J := I;
    End;
    BestWidth := 0;
    I := 0;
    While I + 1 < Count Do Begin
      LeftX := Max(0, Crossings[I]);
      RightX := Min(Size, Crossings[I + 1]);
      If RightX - LeftX > BestWidth Then Begin
        BestWidth := RightX - LeftX;
        Point := GfxPosition((LeftX + RightX) / (2 * Size) - 0.5, 0.5 - Y / Size);
      End;
      Inc(I, 2);
    End;
    Result := BestWidth > 0;
  End;

Begin
  Size := Area.Layer.Document.ImageSize;
  Contour := BuildAreaContour(Area, Size);
  Crossings := Nil;
  SetLength(Crossings, Length(Contour));
  MinY := Size;
  MaxY := 0;
  For Vertex In Contour Do Begin
    MinY := Min(MinY, Vertex.Y);
    MaxY := Max(MaxY, Vertex.Y);
  End;
  MinY := Max(0, MinY);
  MaxY := Min(Size, MaxY);
  If MinY >= MaxY Then Exit(False);

  // Sample between vertex heights to avoid choosing a point on a horizontal edge.
  MidY := (MinY + MaxY) / 2;
  Lo := MinY;
  Hi := MaxY;
  For Vertex In Contour Do
    If Vertex.Y <= MidY Then
      Lo := Max(Lo, Vertex.Y)
    Else
      Hi := Min(Hi, Vertex.Y);
  If FindInterval((Lo + Hi) / 2, Position) Then Exit(True);

  Lo := MinY;
  While Lo < MaxY Do Begin
    Hi := MaxY;
    For Vertex In Contour Do
      If Vertex.Y > Lo Then Hi := Min(Hi, Vertex.Y);
    If FindInterval((Lo + Hi) / 2, Position) Then Exit(True);
    Lo := Hi;
  End;
  Result := False;
End;

Procedure RasterArea(Var Samples: TSampleBuffer; ASize: Integer; Area: TGfxArea);
Var
  Contour: TContour;
  Bounds: TBounds;
  FillStart, FillEnd: TGfxPosition;
  Source: TPremultiplied;
  Toggles: Array Of Boolean;
  MinX, MinY, MaxX, MaxY, Crossing, PY, FillDX, FillDY, AxisSquared, Percent, DX, DY: Double;
  I, J, X, Y: Integer;
  Inside: Boolean;
  Gradient: TGfxGradient;
  Kind: TGfxFillKind;
Begin
  Source := Premultiply(Area.Fill.Color);
  Kind := Area.FillKind;
  FillStart := GfxPosition(0, 0);
  FillDX := 0;
  FillDY := 0;
  AxisSquared := 0;
  If Kind <> gfkSolid Then Begin
    Gradient := Area.FillGradient;
    FillStart := ToSample(Area.Layer.RequirePoint(Area.FillStartId).Position, ASize);
    FillEnd := ToSample(Area.Layer.RequirePoint(Area.FillEndId).Position, ASize);
    FillDX := FillEnd.X - FillStart.X;
    FillDY := FillEnd.Y - FillStart.Y;
    AxisSquared := Sqr(FillDX) + Sqr(FillDY);
    // Dragging or transforming points can make both handles coincide.
    If AxisSquared = 0 Then Source := Premultiply(Gradient[0].Color);
  End;
  If (AxisSquared = 0) And (Source.A = 0) Then Exit;
  Contour := BuildAreaContour(Area, ASize);
  MinX := ASize;
  MinY := ASize;
  MaxX := 0;
  MaxY := 0;
  For I := 0 To High(Contour) Do Begin
    MinX := Min(MinX, Contour[I].X);
    MinY := Min(MinY, Contour[I].Y);
    MaxX := Max(MaxX, Contour[I].X);
    MaxY := Max(MaxY, Contour[I].Y);
  End;
  Bounds := SampleBounds(MinX, MinY, MaxX, MaxY, ASize);
  If (Bounds.Right < Bounds.Left) Or (Bounds.Bottom < Bounds.Top) Then Exit;
  Toggles := Nil;
  SetLength(Toggles, Bounds.Right - Bounds.Left + 1);
  For Y := Bounds.Top To Bounds.Bottom Do Begin
    PY := Y + 0.5;
    FillChar(Toggles[0], Length(Toggles) * SizeOf(Boolean), 0);
    J := High(Contour);
    For I := 0 To High(Contour) Do Begin
      If TryContourCrossing(Contour[I], Contour[J], PY, Crossing) Then Begin
        If Crossing > Bounds.Left + 0.5 Then Begin
          // The last sample strictly left of the crossing toggles the fill.
          X := Ceil(Min(Bounds.Right + 1.5, Crossing) - 0.5) - 1 - Bounds.Left;
          Toggles[X] := Not Toggles[X];
        End;
      End;
      J := I;
    End;
    Inside := False;
    For X := Bounds.Right Downto Bounds.Left Do Begin
      Inside := Inside Xor Toggles[X - Bounds.Left];
      If Inside Then Begin
        If AxisSquared > 0 Then Begin
          DX := X + 0.5 - FillStart.X;
          DY := PY - FillStart.Y;
          If Kind = gfkRadial Then
            Percent := 100 * Sqrt(Min(1, (Sqr(DX) + Sqr(DY)) / AxisSquared))
          Else
            Percent := 100 * ((DX * FillDX + DY * FillDY) / AxisSquared);
          Source := Premultiply(GfxGradientColor(Gradient, Percent));
        End;
        Over(Samples[Y * ASize + X], Source);
      End;
    End;
  End;
End;

Function TryArcCenter(Const A, B, Control: TGfxPosition;
  Out Center: TGfxPosition; Out ControlSide: Double): Boolean;
Const
  RelativeAreaTolerance = 1E-8;
Var
  BX, BY, CX, CY, BLengthSquared, CLengthSquared, ScaleSquared: Double;
Begin
  BX := B.X - A.X;
  BY := B.Y - A.Y;
  CX := Control.X - A.X;
  CY := Control.Y - A.Y;
  BLengthSquared := Sqr(BX) + Sqr(BY);
  CLengthSquared := Sqr(CX) + Sqr(CY);
  ScaleSquared := Max(Max(BLengthSquared, CLengthSquared),
    Sqr(BX - CX) + Sqr(BY - CY));
  ControlSide := BX * CY - BY * CX;
  Result := Abs(ControlSide) > RelativeAreaTolerance * ScaleSquared;
  If Result Then
    Center := GfxPosition(A.X + (BLengthSquared * CY - CLengthSquared * BY) / (2 * ControlSide),
      A.Y + (BX * CLengthSquared - CX * BLengthSquared) / (2 * ControlSide));
End;

Function StrokeSample(Const AGradient: TGfxGradient; Const Solid: TPremultiplied;
  Normal, Radius: Double): TPremultiplied;
Begin
  If Length(AGradient) = 0 Then Exit(Solid);
  Result := Premultiply(GfxGradientColor(AGradient, 50 * (1 + Normal / Radius)));
End;

Function BuildStrokeJoins(ALayer: TGfxLayer; ASize: Integer): TStrokeJoins;
Const
  NoNeighbor = -1;
  Ambiguous = -2;
  MiterLimit = 4.0;
Var
  Neighbors: Array Of Integer;
  I, J, Previous, Next, A, B: Integer;
  Area: TGfxArea;
  Edge: TGfxBoundaryEdge;
  S, T: TGfxSegment;
  U, V, Split, Bevel: TGfxPosition;
  SplitLength, BevelLength, Radius, Extent, Offset: Double;

  Function EndpointIndex(Const AEdge: TGfxBoundaryEdge; PointId: TGfxId): Integer;
  Var
    K: Integer;
  Begin
    If AEdge.SegmentId <> GfxNoId Then
      For K := 0 To ALayer.SegmentCount - 1 Do
        If ALayer.Segments[K].Id = AEdge.SegmentId Then Begin
          If ALayer.Segments[K].PointAId = PointId Then Exit(2 * K);
          Exit(2 * K + 1);
        End;
    Result := NoNeighbor;
  End;

  Procedure RegisterNeighbor(FromIndex, ToIndex: Integer);
  Begin
    If Neighbors[FromIndex] = NoNeighbor Then
      Neighbors[FromIndex] := ToIndex
    Else If Neighbors[FromIndex] <> ToIndex Then
      Neighbors[FromIndex] := Ambiguous;
  End;

  Function Eligible(Segment: TGfxSegment): Boolean;
  Begin
    Result := (Segment.Kind = gskLine) And (Segment.Wave.Amplitude = 0) And
      (Segment.Stroke.Width > 0) And
      ((Segment.Stroke.Color.A > 0) Or (Length(Segment.StrokeGradient) > 0));
  End;

  Function Outgoing(Segment: TGfxSegment; Index: Integer; Out V: TGfxPosition): Boolean;
  Var
    P, Q: TGfxPosition;
    L: Double;
  Begin
    P := Segment.PointA.Position;
    Q := Segment.PointB.Position;
    V := GfxPosition(Q.X - P.X, P.Y - Q.Y);
    L := Hypot(V.X, V.Y);
    Result := L > 0;
    If Not Result Then Exit;
    If Odd(Index) Then L := -L;
    V := GfxPosition(V.X / L, V.Y / L);
  End;

Begin
  Result := Nil;
  Neighbors := Nil;
  SetLength(Result, 2 * ALayer.SegmentCount);
  SetLength(Neighbors, Length(Result));
  For I := 0 To High(Neighbors) Do
    Neighbors[I] := NoNeighbor;
  For I := 0 To ALayer.AreaCount - 1 Do Begin
    Area := ALayer.Areas[I];
    Previous := Area.BoundaryCount - 1;
    For Next := 0 To Area.BoundaryCount - 1 Do Begin
      Edge := Area.Boundary[Next];
      A := EndpointIndex(Area.Boundary[Previous], GfxEdgeStartId(Edge));
      B := EndpointIndex(Edge, GfxEdgeStartId(Edge));
      If (A >= 0) And (B >= 0) And (A Div 2 <> B Div 2) Then Begin
        RegisterNeighbor(A, B);
        RegisterNeighbor(B, A);
      End;
      Previous := Next;
    End;
  End;
  For I := 0 To High(Neighbors) Do Begin
    J := Neighbors[I];
    If (J <= I) Or (Neighbors[J] <> I) Then Continue;
    S := ALayer.Segments[I Div 2];
    T := ALayer.Segments[J Div 2];
    If Not Eligible(S) Or Not Eligible(T) Or (S.Stroke.Width <> T.Stroke.Width) Then Continue;
    If Not Outgoing(S, I, U) Or Not Outgoing(T, J, V) Then Continue;
    Split := GfxPosition(U.X - V.X, U.Y - V.Y);
    SplitLength := Hypot(Split.X, Split.Y);
    If SplitLength < 1E-8 Then Continue; // A reversal has no unique join.
    Radius := Min(S.Stroke.Width, 4.0) * (ASize / 2);
    Extent := 2 * Radius / SplitLength;
    Bevel := GfxPosition(0, 0);
    Offset := 0;
    If Extent > Radius * MiterLimit Then Begin
      Bevel := GfxPosition(-U.X - V.X, -U.Y - V.Y);
      BevelLength := Hypot(Bevel.X, Bevel.Y);
      Bevel := GfxPosition(Bevel.X / BevelLength, Bevel.Y / BevelLength);
      Offset := Radius * SplitLength / 2;
      Extent := Radius;
    End;
    Result[I].Active := True;
    Result[I].Split := Split;
    Result[I].Bevel := Bevel;
    Result[I].BevelOffset := Offset;
    Result[I].Extent := Extent;
    Result[J] := Result[I];
    Result[J].OwnsSeam := True;
    Result[J].Split := GfxPosition(-Split.X, -Split.Y);
  End;
End;

Procedure RasterJoinedLine(Var Samples: TSampleBuffer; ASize: Integer;
  Const A, B: TGfxPosition; Radius: Double; Const Source: TPremultiplied;
  Const Gradient: TGfxGradient; Const JoinA, JoinB: TStrokeJoin);
Var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, DX, DY, L, PX, PY, QX, QY, Normal, Projection, RadiusSquared: Double;

  Function OutsideEnd(Const Join: TStrokeJoin; PX, PY, Along: Double): Boolean;
  Var
    Side: Double;
  Begin
    If Not Join.Active Then
      Exit((Along < 0) And (Sqr(PX) + Sqr(PY) > RadiusSquared));
    // Both strips meet on the angle bisector without blending the seam twice.
    Side := PX * Join.Split.X + PY * Join.Split.Y;
    Result := (Side < 0) Or ((Side = 0) And Not Join.OwnsSeam) Or
      (PX * Join.Bevel.X + PY * Join.Bevel.Y > Join.BevelOffset);
  End;

Begin
  Extent := Max(Radius, Max(JoinA.Extent, JoinB.Extent));
  Bounds := SampleBounds(Min(A.X, B.X) - Extent, Min(A.Y, B.Y) - Extent,
    Max(A.X, B.X) + Extent, Max(A.Y, B.Y) + Extent, ASize);
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L := Hypot(DX, DY);
  DX := DX / L;
  DY := DY / L;
  RadiusSquared := Sqr(Radius);
  For Y := Bounds.Top To Bounds.Bottom Do
    For X := Bounds.Left To Bounds.Right Do Begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Normal := DY * PX - DX * PY;
      If Abs(Normal) > Radius Then Continue;
      Projection := DX * PX + DY * PY;
      QX := X + 0.5 - B.X;
      QY := Y + 0.5 - B.Y;
      If OutsideEnd(JoinA, PX, PY, Projection) Or
        OutsideEnd(JoinB, QX, QY, L - Projection) Then Continue;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    End;
End;

Procedure RasterRoundStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Const A, B, Center: TGfxPosition; CircleRadius, StrokeRadius, ControlSide: Double;
  IsArc: Boolean; Const Source: TPremultiplied; Const Gradient: TGfxGradient);
Var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, PX, PY, CX, CY, Distance, ChordX, ChordY, CenterSide,
    StrokeSquared, Normal: Double;
  OnArc: Boolean;
Begin
  Extent := CircleRadius + StrokeRadius;
  Bounds := SampleBounds(Center.X - Extent, Center.Y - Extent,
    Center.X + Extent, Center.Y + Extent, ASize);
  ChordX := B.X - A.X;
  ChordY := B.Y - A.Y;
  CenterSide := ChordX * (Center.Y - A.Y) - ChordY * (Center.X - A.X);
  StrokeSquared := Sqr(StrokeRadius);
  For Y := Bounds.Top To Bounds.Bottom Do
    For X := Bounds.Left To Bounds.Right Do Begin
      PX := X + 0.5;
      PY := Y + 0.5;
      CX := PX - Center.X;
      CY := PY - Center.Y;
      Distance := Sqrt(Sqr(CX) + Sqr(CY));
      OnArc := True;
      // The radial projection must lie on the control point's side of chord AB.
      If IsArc And (Distance > 0) Then
        OnArc := (CenterSide * Distance + CircleRadius *
          (ChordX * CY - ChordY * CX)) * ControlSide >= 0;
      If OnArc Then Begin
        If Abs(Distance - CircleRadius) > StrokeRadius Then Continue;
      End
      Else If (Sqr(PX - A.X) + Sqr(PY - A.Y) > StrokeSquared) And
        (Sqr(PX - B.X) + Sqr(PY - B.Y) > StrokeSquared) Then
        Continue;
      Normal := CircleRadius - Distance;
      If IsArc And (ControlSide < 0) Then Normal := -Normal;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, StrokeRadius));
    End;
End;

Function ChordDistanceSquared(PX, PY, DX, DY, LengthSquared: Double): Double;
Inline;
Var
  Projection: Double;
Begin
  Projection := 0;
  If LengthSquared > 0 Then
    Projection := EnsureRange((PX * DX + PY * DY) / LengthSquared, 0.0, 1.0);
  Result := Sqr(PX - Projection * DX) + Sqr(PY - Projection * DY);
End;

Procedure RasterLineStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Const A, B: TGfxPosition; Radius: Double; Const Source: TPremultiplied;
  Const Gradient: TGfxGradient; AMask: PStrokeMask);
Var
  Bounds: TBounds;
  DX, DY, LengthSquared, RadiusSquared, InverseLength, PX, PY, Distance, Normal: Double;
  X, Y, Index: Integer;
Begin
  Bounds := SampleBounds(Min(A.X, B.X) - Radius, Min(A.Y, B.Y) - Radius,
    Max(A.X, B.X) + Radius, Max(A.Y, B.Y) + Radius, ASize);
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  LengthSquared := Sqr(DX) + Sqr(DY);
  InverseLength := 0;
  If (Length(Gradient) > 0) And (LengthSquared > 0) Then
    InverseLength := 1 / Sqrt(LengthSquared);
  RadiusSquared := Sqr(Radius);
  For Y := Bounds.Top To Bounds.Bottom Do
    For X := Bounds.Left To Bounds.Right Do Begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Distance := ChordDistanceSquared(PX, PY, DX, DY, LengthSquared);
      If Distance > RadiusSquared Then Continue;
      Normal := (DY * PX - DX * PY) * InverseLength;
      If AMask = Nil Then
        Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius))
      Else Begin
        Index := (Y - AMask^.Bounds.Top) * AMask^.Stride + X - AMask^.Bounds.Left;
        If (Length(Gradient) > 0) And (Not AMask^.Covered[Index] Or
          (Distance < AMask^.Nearest[Index].DistanceSquared)) Then Begin
          AMask^.Nearest[Index].DistanceSquared := Distance;
          AMask^.Nearest[Index].Normal := Normal;
        End;
        AMask^.Covered[Index] := True;
      End;
    End;
End;

Procedure AppendBezier(Var Contour: TContour; Var Count: Integer;
  Const A, C1, C2, B: TGfxPosition);
Const
  FlatnessSquared = 0.125 * 0.125;

  Function Midpoint(Const P, Q: TGfxPosition): TGfxPosition;
  Begin
    Result := GfxPosition((P.X + Q.X) * 0.5, (P.Y + Q.Y) * 0.5);
  End;

  Procedure Subdivide(Const P, U, V, Q: TGfxPosition);
  Var
    PU, UV, VQ, LeftControl, RightControl, Middle: TGfxPosition;
    DX, DY, LengthSquared: Double;
  Begin
    DX := Q.X - P.X;
    DY := Q.Y - P.Y;
    LengthSquared := Sqr(DX) + Sqr(DY);
    If (ChordDistanceSquared(U.X - P.X, U.Y - P.Y, DX, DY, LengthSquared) <= FlatnessSquared) And
      (ChordDistanceSquared(V.X - P.X, V.Y - P.Y, DX, DY, LengthSquared) <= FlatnessSquared) Then Begin
      AppendContourPoint(Contour, Count, P);
      Exit;
    End;
    PU := Midpoint(P, U);
    UV := Midpoint(U, V);
    VQ := Midpoint(V, Q);
    LeftControl := Midpoint(PU, UV);
    RightControl := Midpoint(UV, VQ);
    Middle := Midpoint(LeftControl, RightControl);
    Subdivide(P, PU, LeftControl, Middle);
    Subdivide(Middle, RightControl, VQ, Q);
  End;

Begin
  Subdivide(A, C1, C2, B);
End;

Procedure RasterPathStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Const Chords: TContour; Radius: Double; Const Source: TPremultiplied;
  Const Gradient: TGfxGradient);
Var
  Mask: TStrokeMask;
  I, X, Y, Index: Integer;
  MinX, MinY, MaxX, MaxY, Normal: Double;
Begin
  MinX := Chords[0].X;
  MaxX := MinX;
  MinY := Chords[0].Y;
  MaxY := MinY;
  For I := 1 To High(Chords) Do Begin
    MinX := Min(MinX, Chords[I].X);
    MinY := Min(MinY, Chords[I].Y);
    MaxX := Max(MaxX, Chords[I].X);
    MaxY := Max(MaxY, Chords[I].Y);
  End;
  Mask.Bounds := SampleBounds(MinX - Radius, MinY - Radius,
    MaxX + Radius, MaxY + Radius, ASize);
  If (Mask.Bounds.Right < Mask.Bounds.Left) Or
    (Mask.Bounds.Bottom < Mask.Bounds.Top) Then Exit;
  Mask.Stride := Mask.Bounds.Right - Mask.Bounds.Left + 1;
  Mask.Covered := Nil;
  SetLength(Mask.Covered, Mask.Stride * (Mask.Bounds.Bottom - Mask.Bounds.Top + 1));
  If Length(Gradient) > 0 Then SetLength(Mask.Nearest, Length(Mask.Covered));
  For I := 1 To High(Chords) Do
    RasterLineStroke(Samples, ASize, Chords[I - 1], Chords[I], Radius, Source, Gradient, @Mask);
  // Blend once per sample even where adjacent chords or the curve overlap.
  For Y := Mask.Bounds.Top To Mask.Bounds.Bottom Do
    For X := Mask.Bounds.Left To Mask.Bounds.Right Do Begin
      Index := (Y - Mask.Bounds.Top) * Mask.Stride + X - Mask.Bounds.Left;
      If Not Mask.Covered[Index] Then Continue;
      Normal := 0;
      If Length(Gradient) > 0 Then Normal := Mask.Nearest[Index].Normal;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    End;
End;

Procedure RasterStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Segment: TGfxSegment; Const JoinA, JoinB: TStrokeJoin);
Var
  A, B, Center: TGfxPosition;
  Chords: TContour;
  Gradient: TGfxGradient;
  Count: Integer;
  Source: TPremultiplied;
  Radius, ControlSide: Double;
Begin
  Source := Premultiply(Segment.Stroke.Color);
  Gradient := Segment.StrokeGradient;
  If ((Source.A = 0) And (Length(Gradient) = 0)) Or (Segment.Stroke.Width = 0) Then Exit;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  Radius := Min(Segment.Stroke.Width, 4.0) * (ASize / 2);
  If Radius = 0 Then Exit;
  If JoinA.Active Or JoinB.Active Then Begin
    RasterJoinedLine(Samples, ASize, A, B, Radius, Source, Gradient, JoinA, JoinB);
    Exit;
  End;
  Chords := MakeWavePath(Segment, ASize);
  If Length(Chords) > 0 Then Begin
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient);
    Exit;
  End;
  If Segment.Kind = gskBezier Then Begin
    Chords := Nil;
    Count := 0;
    AppendBezier(Chords, Count, A, ToSample(Segment.ControlPoint.Position, ASize),
      ToSample(Segment.ControlPoint2.Position, ASize), B);
    AppendContourPoint(Chords, Count, B);
    SetLength(Chords, Count);
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient);
    Exit;
  End;
  If Segment.Kind = gskCircle Then Begin
    RasterRoundStroke(Samples, ASize, A, B, A, Hypot(B.X - A.X, B.Y - A.Y),
      Radius, 0, False, Source, Gradient);
    Exit;
  End;
  If (Segment.Kind = gskArc) And TryArcCenter(A, B,
    ToSample(Segment.ControlPoint.Position, ASize), Center, ControlSide) Then Begin
    RasterRoundStroke(Samples, ASize, A, B, Center,
      Hypot(A.X - Center.X, A.Y - Center.Y), Radius, ControlSide, True, Source, Gradient);
    Exit;
  End;
  RasterLineStroke(Samples, ASize, A, B, Radius, Source, Gradient, Nil);
End;

Procedure CompositeLayer(Var Dest: TSampleBuffer; ASize: Integer;
  ALayer: TGfxLayer);
Const
  SampleFactors: Array[TGfxAntialiasing] Of Integer = (1, 2, 4, 8);
Var
  Samples: TSampleBuffer;
  Joins: TStrokeJoins;
  Pixel, Sample: TPremultiplied;
  I, X, Y, SX, SY, Factor, SampleSize: Integer;
  Weight: Single;
Begin
  Factor := SampleFactors[ALayer.Antialiasing];
  SampleSize := ASize * Factor;
  Weight := 1 / Sqr(Factor);
  Samples := Nil;
  SetLength(Samples, Sqr(SampleSize));
  For I := 0 To ALayer.AreaCount - 1 Do
    RasterArea(Samples, SampleSize, ALayer.Areas[I]);
  Joins := BuildStrokeJoins(ALayer, SampleSize);
  For I := 0 To ALayer.SegmentCount - 1 Do
    RasterStroke(Samples, SampleSize, ALayer.Segments[I], Joins[2 * I], Joins[2 * I + 1]);
  For Y := 0 To ASize - 1 Do
    For X := 0 To ASize - 1 Do Begin
      Pixel := Default(TPremultiplied);
      For SY := 0 To Factor - 1 Do
        For SX := 0 To Factor - 1 Do Begin
          Sample := Samples[(Y * Factor + SY) * SampleSize + X * Factor + SX];
          Pixel.R := Pixel.R + Sample.R * Weight;
          Pixel.G := Pixel.G + Sample.G * Weight;
          Pixel.B := Pixel.B + Sample.B * Weight;
          Pixel.A := Pixel.A + Sample.A * Weight;
        End;
      Over(Dest[Y * ASize + X], Pixel);
    End;
End;

Function RenderGfxDocument(ADocument: TGfxDocument): TGfxPixels;
Var
  Pixels: TSampleBuffer;
  I, Size: Integer;
  P: TPremultiplied;
Begin
  Size := ADocument.ImageSize;
  Pixels := Nil;
  SetLength(Pixels, Sqr(Size));
  For I := 0 To ADocument.LayerCount - 1 Do
    If ADocument.Layers[I].Visible Then
      CompositeLayer(Pixels, Size, ADocument.Layers[I]);
  Result := Nil;
  SetLength(Result, Length(Pixels));
  For I := 0 To High(Pixels) Do Begin
    P := Pixels[I];
    If Round(P.A * 255) > 0 Then
      Result[I] := GfxColor(Round(P.R / P.A), Round(P.G / P.A),
        Round(P.B / P.A), Round(P.A * 255));
  End;
End;

End.

