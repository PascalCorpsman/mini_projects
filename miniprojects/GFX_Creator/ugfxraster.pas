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
  TGfxPickKind = (gpkPoint, gpkSegment, gpkArea);
  TGfxPickMap = Array Of Integer;

  // Row-major straight RGBA, top row first. Area boundaries still use straight edges.
Function RenderGfxDocument(ADocument: TGfxDocument): TGfxPixels;
Function GfxRotationFitScale(ADocument: TGfxDocument): Double;
// Row-major coverage map: zero is background; positive values are object indices + 1.
Function RenderGfxPickMap(ALayer: TGfxLayer; ASize: Integer; AKind: TGfxPickKind): TGfxPickMap;
Function RenderGfxCutoutPreview(Area: TGfxArea; ASize: Integer;
  Const ACutoutIds: TGfxIdArray): TGfxPickMap;
Function TryAreaInteriorPoint(Area: TGfxArea; Out Position: TGfxPosition): Boolean;

Implementation

Uses
  Math;

Type
  TPremultiplied = Record
    R, G, B, A: Single;
  End;
  TSampleBuffer = Array Of TPremultiplied;
  TStrokeGradient = Record
    Stops: TGfxGradient;
    Phase: Double;
  End;
  TContour = Array Of TGfxPosition;
  TCutoutContours = Array Of TContour;
  TFillEdge = Record
    A, B: TGfxPosition;
  End;
  TFillEdges = Array Of TFillEdge;
  TContourDistanceNode = Record
    MinX, MinY, MaxX, MaxY: Double;
    First, Last, Left, Right: Integer;
  End;
  PGfxPosition = ^TGfxPosition;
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

Function PickSample(AIndex: Integer): TPremultiplied;
Begin
  Result := Premultiply(GfxColor(AIndex And $FF, (AIndex Shr 8) And $FF,
    (AIndex Shr 16) And $FF, 255));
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

Function MakeWavePath(Segment: TGfxSegment; ASize: Integer;
  AIncludePlainCircle: Boolean = False): TContour;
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
  If (Wave.Amplitude = 0) And Not AIncludePlainCircle Then Exit;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  Kind := Segment.Kind;
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L := Hypot(DX, DY);
  Amplitude := Wave.Amplitude * ASize;
  Phase := DegToRad(Wave.Phase);
  If Amplitude > 0 Then
    Steps := Wave.Cycles * Max(32, Ceil(8 * Sqrt(Amplitude)))
  Else
    Steps := 32;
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

Function BuildFillContour(Shape: TGfxFillObject; ASize: Integer): TContour;
Begin
  If Shape Is TGfxArea Then Exit(BuildAreaContour(TGfxArea(Shape), ASize));
  Result := MakeWavePath(TGfxSegment(Shape), ASize, True);
  If Length(Result) > 0 Then SetLength(Result, Length(Result) - 1);
End;

Function BuildCutoutContours(Area: TGfxArea; ASize: Integer;
  Const Ids: TGfxIdArray): TCutoutContours;
Var
  Cutter: TGfxObject;
  I: Integer;
Begin
  Result := Nil;
  SetLength(Result, Length(Ids));
  For I := 0 To High(Ids) Do Begin
    Cutter := Area.Layer.FindObject(Ids[I]);
    If Not Area.CanUseCutout(Cutter) Then
      Raise EGfxModelError.CreateFmt('Invalid cutout ID %d for area "%s".', [Ids[I], Area.Name]);
    Result[I] := BuildFillContour(TGfxFillObject(Cutter), ASize);
  End;
End;

Function VisibleFillEdges(Const Outer: TContour; Const Cutouts: TCutoutContours): TFillEdges;
Const
  OnLineTolerance = 1E-9;
  ParameterTolerance = 1E-12;
Type
  TCrossing = Record
    T: Double;
    ContourIndex: Integer;
    Toggle: Array[Boolean] Of Boolean;
  End;
Var
  Edges: TFillEdges;
  Events: Array Of TCrossing;
  Inside: Array[Boolean] Of Array Of Boolean;
  EventCount, EdgeCount, K, I: Integer;

  Procedure AddEdge(Const A, B: TGfxPosition);
  Begin
    If EdgeCount = Length(Edges) Then SetLength(Edges, Max(16, 2 * EdgeCount));
    Edges[EdgeCount].A := A;
    Edges[EdgeCount].B := B;
    Inc(EdgeCount);
  End;

  Procedure ClipEdge(Const A, B: TGfxPosition);
  Var
    DX, DY, L, StartT, NextT: Double;
    ActiveCutouts: Array[Boolean] Of Integer;
    EventIndex, ContourIndex: Integer;
    Side: Boolean;

    Function AtT(T: Double): TGfxPosition;
    Begin
      Result := GfxPosition(A.X + T * DX, A.Y + T * DY);
    End;

    Procedure Project(Const P: TGfxPosition; Out X, Y: Double);
    Var
      PX, PY: Double;
    Begin
      PX := P.X - A.X;
      PY := P.Y - A.Y;
      X := ((PX * DX + PY * DY) / L) / L;
      Y := (PY * DX - PX * DY) / L;
      If Abs(Y) < OnLineTolerance Then Y := 0;
    End;

    Procedure AddCrossings(Const Path: TContour; Index: Integer);
    Var
      P: TGfxPosition;
      PrevX, PrevY, X, Y: Double;
      Crossing: TCrossing;
      N: Integer;
    Begin
      If Length(Path) = 0 Then Exit;
      Project(Path[High(Path)], PrevX, PrevY);
      For P In Path Do Begin
        Project(P, X, Y);
        Crossing.Toggle[False] := (PrevY > 0) <> (Y > 0);
        Crossing.Toggle[True] := (PrevY >= 0) <> (Y >= 0);
        If Crossing.Toggle[False] Or Crossing.Toggle[True] Then Begin
          Crossing.T := PrevX + (X - PrevX) * (-PrevY / (Y - PrevY));
          If Crossing.T < 1 Then Begin
            Crossing.ContourIndex := Index;
            N := EventCount;
            While (N > 0) And (Events[N - 1].T > Crossing.T) Do Begin
              Events[N] := Events[N - 1];
              Dec(N);
            End;
            Events[N] := Crossing;
            Inc(EventCount);
          End;
        End;
        PrevX := X;
        PrevY := Y;
      End;
    End;

    Procedure EmitUntil(T: Double);
    Begin
      If (T - StartT > ParameterTolerance) And
        ((Inside[False][0] And (ActiveCutouts[False] = 0)) <>
         (Inside[True][0] And (ActiveCutouts[True] = 0))) Then
        AddEdge(AtT(StartT), AtT(T));
      StartT := T;
    End;

  Begin
    DX := B.X - A.X;
    DY := B.Y - A.Y;
    L := Hypot(DX, DY);
    If L <= OnLineTolerance Then Exit;
    EventCount := 0;
    AddCrossings(Outer, 0);
    For ContourIndex := 0 To High(Cutouts) Do
      AddCrossings(Cutouts[ContourIndex], ContourIndex + 1);
    For Side := False To True Do Begin
      FillChar(Inside[Side][0], Length(Inside[Side]) * SizeOf(Boolean), 0);
      ActiveCutouts[Side] := 0;
    End;
    // Sweep just to either side of this chord; keep only intervals separating fill from empty space.
    StartT := 0;
    EventIndex := 0;
    While EventIndex < EventCount Do Begin
      NextT := Events[EventIndex].T;
      EmitUntil(Max(0, NextT));
      Repeat
        ContourIndex := Events[EventIndex].ContourIndex;
        For Side := False To True Do
          If Events[EventIndex].Toggle[Side] Then Begin
            Inside[Side][ContourIndex] := Not Inside[Side][ContourIndex];
            If ContourIndex <> 0 Then
              If Inside[Side][ContourIndex] Then Inc(ActiveCutouts[Side])
              Else Dec(ActiveCutouts[Side]);
          End;
        Inc(EventIndex);
      Until (EventIndex >= EventCount) Or (Events[EventIndex].T - NextT > ParameterTolerance);
    End;
    EmitUntil(1);
  End;

  Procedure AddContour(Const Path: TContour);
  Var
    I, J: Integer;
  Begin
    J := High(Path);
    For I := 0 To High(Path) Do Begin
      If Length(Cutouts) = 0 Then AddEdge(Path[J], Path[I])
      Else ClipEdge(Path[J], Path[I]);
      J := I;
    End;
  End;

Begin
  Edges := Nil;
  EdgeCount := 0;
  If Length(Cutouts) > 0 Then Begin
    K := Length(Outer);
    For I := 0 To High(Cutouts) Do Inc(K, Length(Cutouts[I]));
    Events := Nil;
    SetLength(Events, K);
    SetLength(Inside[False], Length(Cutouts) + 1);
    SetLength(Inside[True], Length(Cutouts) + 1);
  End;
  AddContour(Outer);
  For K := 0 To High(Cutouts) Do AddContour(Cutouts[K]);
  SetLength(Edges, EdgeCount);
  Result := Edges;
End;

Function InsideContour(Const Contour: TContour; X, Y: Double): Boolean;
Var
  I, J: Integer;
  Crossing: Double;
Begin
  Result := False;
  J := High(Contour);
  For I := 0 To High(Contour) Do Begin
    If TryContourCrossing(Contour[J], Contour[I], Y, Crossing) And (Crossing > X) Then
      Result := Not Result;
    J := I;
  End;
End;

Function TryAreaInteriorPoint(Area: TGfxArea; Out Position: TGfxPosition): Boolean;
Var
  Contour: TContour;
  Cutouts: TCutoutContours;
  Edges: TFillEdges;
  Crossings: Array Of Double;
  Heights: Array Of Double;
  Edge: TFillEdge;
  Height: Double;
  Size, I: Integer;
  MinY, MaxY, MidY, Lo, Hi: Double;

  Function IsFilled(X, Y: Double): Boolean;
  Var
    Cutout: TContour;
  Begin
    If Not InsideContour(Contour, X, Y) Then Exit(False);
    For Cutout In Cutouts Do
      If InsideContour(Cutout, X, Y) Then Exit(False);
    Result := True;
  End;

  Function FindInterval(Y: Double; Out Point: TGfxPosition): Boolean;
  Var
    I, K, Count: Integer;
    X, LeftX, RightX, BestWidth: Double;
    Edge: TFillEdge;
  Begin
    Count := 0;
    For Edge In Edges Do Begin
      If TryContourCrossing(Edge.A, Edge.B, Y, X) Then Begin
        K := Count;
        While (K > 0) And (Crossings[K - 1] > X) Do Begin
          Crossings[K] := Crossings[K - 1];
          Dec(K);
        End;
        Crossings[K] := X;
        Inc(Count);
      End;
    End;
    BestWidth := 0;
    I := 0;
    While I + 1 < Count Do Begin
      LeftX := Max(0, Crossings[I]);
      RightX := Min(Size, Crossings[I + 1]);
      If (RightX - LeftX > BestWidth) And
        ((Length(Cutouts) = 0) Or IsFilled((LeftX + RightX) / 2, Y)) Then Begin
        BestWidth := RightX - LeftX;
        Point := GfxPosition((LeftX + RightX) / (2 * Size) - 0.5, 0.5 - Y / Size);
      End;
      If Length(Cutouts) = 0 Then Inc(I, 2) Else Inc(I);
    End;
    Result := BestWidth > 0;
  End;

Begin
  Size := Area.Layer.Document.ImageSize;
  Contour := BuildAreaContour(Area, Size);
  Cutouts := BuildCutoutContours(Area, Size, Area.CutoutIds);
  Edges := VisibleFillEdges(Contour, Cutouts);
  Crossings := Nil;
  Heights := Nil;
  SetLength(Crossings, Length(Edges));
  SetLength(Heights, 2 * Length(Edges));
  I := 0;
  For Edge In Edges Do Begin
    Heights[I] := Edge.A.Y;
    Heights[I + 1] := Edge.B.Y;
    Inc(I, 2);
  End;
  MinY := Size;
  MaxY := 0;
  For Height In Heights Do Begin
    MinY := Min(MinY, Height);
    MaxY := Max(MaxY, Height);
  End;
  MinY := Max(0, MinY);
  MaxY := Min(Size, MaxY);
  If MinY >= MaxY Then Exit(False);

  // Sample between vertex heights to avoid choosing a point on a horizontal edge.
  MidY := (MinY + MaxY) / 2;
  Lo := MinY;
  Hi := MaxY;
  For Height In Heights Do
    If Height <= MidY Then
      Lo := Max(Lo, Height)
    Else
      Hi := Min(Hi, Height);
  If FindInterval((Lo + Hi) / 2, Position) Then Exit(True);

  Lo := MinY;
  While Lo < MaxY Do Begin
    Hi := MaxY;
    For Height In Heights Do
      If Height > Lo Then Hi := Min(Hi, Height);
    If FindInterval((Lo + Hi) / 2, Position) Then Exit(True);
    Lo := Hi;
  End;
  Result := False;
End;

Function ChordDistanceSquared(PX, PY, DX, DY, LengthSquared: Double): Double; forward;

Function HasVisibleColor(Const AColor: TGfxColor; Const AGradient: TGfxGradient): Boolean;
Var
  Stop: TGfxGradientStop;
Begin
  If Length(AGradient) = 0 Then Exit(AColor.A > 0);
  For Stop In AGradient Do
    If Stop.Color.A > 0 Then Exit(True);
  Result := False;
End;

Procedure RasterFillContours(Var Samples: TSampleBuffer; ASize: Integer; Shape: TGfxFillObject;
  Const Cutouts: TCutoutContours; APickIndex: Integer);
Var
  Contour: TContour;
  Cutout: TContour;
  Edges: TFillEdges;
  Bounds: TBounds;
  FillStart, FillEnd: TGfxPosition;
  Source: TPremultiplied;
  Toggles, CutoutToggles, Blocked: Array Of Boolean;
  MinX, MinY, MaxX, MaxY, PY, FillDX, FillDY, AxisSquared, Percent, DX, DY: Double;
  Phase, Width, Distance: Double;
  I, X, Y: Integer;
  Inside: Boolean;
  Gradient: TGfxGradient;
  Kind: TGfxFillKind;
  DistanceNodes: Array Of TContourDistanceNode;
  NodeCount, Root: Integer;

  Function BuildDistanceTree(AFirst, ALast: Integer): Integer;
  Var
    I, ChildLeft, ChildRight: Integer;
  Begin
    Result := NodeCount;
    Inc(NodeCount);
    With DistanceNodes[Result] Do Begin
      First := AFirst;
      Last := ALast;
      If ALast - AFirst < 8 Then Begin
        MinX := Edges[AFirst].A.X;
        MinY := Edges[AFirst].A.Y;
        MaxX := MinX;
        MaxY := MinY;
        For I := AFirst To ALast Do Begin
          MinX := Min(MinX, Min(Edges[I].A.X, Edges[I].B.X));
          MinY := Min(MinY, Min(Edges[I].A.Y, Edges[I].B.Y));
          MaxX := Max(MaxX, Max(Edges[I].A.X, Edges[I].B.X));
          MaxY := Max(MaxY, Max(Edges[I].A.Y, Edges[I].B.Y));
        End;
      End
      Else Begin
        ChildLeft := BuildDistanceTree(AFirst, (AFirst + ALast) Div 2);
        ChildRight := BuildDistanceTree((AFirst + ALast) Div 2 + 1, ALast);
        Left := ChildLeft;
        Right := ChildRight;
        MinX := Min(DistanceNodes[Left].MinX, DistanceNodes[Right].MinX);
        MaxX := Max(DistanceNodes[Left].MaxX, DistanceNodes[Right].MaxX);
        MinY := Min(DistanceNodes[Left].MinY, DistanceNodes[Right].MinY);
        MaxY := Max(DistanceNodes[Left].MaxY, DistanceNodes[Right].MaxY);
      End;
    End;
  End;

  Function BoxDistance(ANode: Integer; PX, PY: Double): Double;
  Begin
    With DistanceNodes[ANode] Do
      Result := Sqr(Max(0.0, Max(MinX - PX, PX - MaxX))) +
        Sqr(Max(0.0, Max(MinY - PY, PY - MaxY)));
  End;

  Procedure FindDistance(ANode: Integer; PX, PY: Double; Var ABest: Double);
  Var
    I: Integer;
    DX, DY, LeftDistance, RightDistance: Double;
  Begin
    With DistanceNodes[ANode] Do
      If Last - First < 8 Then Begin
        For I := First To Last Do Begin
          DX := Edges[I].B.X - Edges[I].A.X;
          DY := Edges[I].B.Y - Edges[I].A.Y;
          ABest := Min(ABest, ChordDistanceSquared(PX - Edges[I].A.X,
            PY - Edges[I].A.Y, DX, DY, Sqr(DX) + Sqr(DY)));
        End;
      End
      Else Begin
        LeftDistance := BoxDistance(Left, PX, PY);
        RightDistance := BoxDistance(Right, PX, PY);
        If LeftDistance <= RightDistance Then Begin
          If LeftDistance < ABest Then FindDistance(Left, PX, PY, ABest);
          If RightDistance < ABest Then FindDistance(Right, PX, PY, ABest);
        End
        Else Begin
          If RightDistance < ABest Then FindDistance(Right, PX, PY, ABest);
          If LeftDistance < ABest Then FindDistance(Left, PX, PY, ABest);
        End;
      End;
  End;

  Function GradientColorAt(APercent: Double): TPremultiplied;
  Begin
    Result := Premultiply(GfxGradientColor(Gradient, APercent, Phase));
  End;

  Function ScanContour(Const Path: TContour; Var Row: Array Of Boolean): Boolean;
  Var
    I, J, Index: Integer;
    Crossing: Double;
  Begin
    Result := False;
    FillChar(Row[0], Length(Row) * SizeOf(Boolean), 0);
    J := High(Path);
    For I := 0 To High(Path) Do Begin
      If TryContourCrossing(Path[I], Path[J], PY, Crossing) Then
        If Crossing > Bounds.Left + 0.5 Then Begin
          // The last sample strictly left of the crossing toggles the fill.
          Index := Ceil(Min(Bounds.Right + 1.5, Crossing) - 0.5) - 1 - Bounds.Left;
          Row[Index] := Not Row[Index];
          Result := True;
        End;
      J := I;
    End;
  End;

Begin
  If APickIndex > 0 Then Begin
    If (Shape Is TGfxSegment) And
      Not HasVisibleColor(Shape.Fill.Color, Shape.FillGradient) And
      Not Shape.Layer.IsCutout(Shape.Id) Then Exit;
    Source := PickSample(APickIndex);
    Kind := gfkSolid;
  End
  Else Begin
    Source := Premultiply(Shape.Fill.Color);
    Kind := Shape.FillKind;
  End;
  FillStart := GfxPosition(0, 0);
  FillDX := 0;
  FillDY := 0;
  AxisSquared := 0;
  Phase := 0;
  Width := 0;
  Root := -1;
  If Kind <> gfkSolid Then Begin
    Gradient := Shape.FillGradient;
    Phase := FMod(Shape.GradientOffset, 100);
    If Kind = gfkEdge Then
      Width := Shape.EdgeWidth * ASize
    Else Begin
      FillStart := ToSample(Shape.Layer.RequirePoint(Shape.FillStartId).Position, ASize);
      FillEnd := ToSample(Shape.Layer.RequirePoint(Shape.FillEndId).Position, ASize);
      FillDX := FillEnd.X - FillStart.X;
      FillDY := FillEnd.Y - FillStart.Y;
      AxisSquared := Sqr(FillDX) + Sqr(FillDY);
      // Dragging or transforming points can make both handles coincide.
      If AxisSquared = 0 Then Source := GradientColorAt(0);
    End;
  End;
  If (Kind <> gfkEdge) And (AxisSquared = 0) And (Source.A = 0) Then Exit;
  Contour := BuildFillContour(Shape, ASize);
  If Length(Contour) = 0 Then Exit;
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
  If Kind = gfkEdge Then Begin
    Edges := VisibleFillEdges(Contour, Cutouts);
    If Length(Edges) = 0 Then Exit;
    DistanceNodes := Nil;
    SetLength(DistanceNodes, 2 * Length(Edges));
    NodeCount := 0;
    Root := BuildDistanceTree(0, High(Edges));
  End;
  Toggles := Nil;
  SetLength(Toggles, Bounds.Right - Bounds.Left + 1);
  If Length(Cutouts) > 0 Then Begin
    CutoutToggles := Nil;
    Blocked := Nil;
    SetLength(CutoutToggles, Length(Toggles));
    SetLength(Blocked, Length(Toggles));
  End;
  For Y := Bounds.Top To Bounds.Bottom Do Begin
    PY := Y + 0.5;
    If Not ScanContour(Contour, Toggles) Then Continue;
    If Length(Cutouts) > 0 Then Begin
      FillChar(Blocked[0], Length(Blocked) * SizeOf(Boolean), 0);
      For Cutout In Cutouts Do Begin
        If Not ScanContour(Cutout, CutoutToggles) Then Continue;
        Inside := False;
        For I := High(Blocked) DownTo 0 Do Begin
          Inside := Inside Xor CutoutToggles[I];
          Blocked[I] := Blocked[I] Or Inside;
        End;
      End;
    End;
    Inside := False;
    For X := Bounds.Right Downto Bounds.Left Do Begin
      Inside := Inside Xor Toggles[X - Bounds.Left];
      If Inside And ((Length(Cutouts) = 0) Or Not Blocked[X - Bounds.Left]) Then Begin
        If Root >= 0 Then Begin
          Distance := Sqr(Width);
          If Distance = 0 Then Distance := MaxDouble;
          If BoxDistance(Root, X + 0.5, PY) < Distance Then
            FindDistance(Root, X + 0.5, PY, Distance);
          Distance := Sqrt(Distance);
          If Distance < Width Then Percent := 100 * (Distance / Width)
          Else Percent := 100;
          Source := GradientColorAt(Percent);
        End
        Else If AxisSquared > 0 Then Begin
          DX := X + 0.5 - FillStart.X;
          DY := PY - FillStart.Y;
          If Kind = gfkRadial Then
            Percent := 100 * Sqrt(Min(1, (Sqr(DX) + Sqr(DY)) / AxisSquared))
          Else
            Percent := 100 * ((DX * FillDX + DY * FillDY) / AxisSquared);
          Source := GradientColorAt(Percent);
        End;
        Over(Samples[Y * ASize + X], Source);
      End;
    End;
  End;
End;

Procedure RasterFill(Var Samples: TSampleBuffer; ASize: Integer; Shape: TGfxFillObject;
  APickIndex: Integer = 0);
Var
  Cutouts: TCutoutContours;
Begin
  If (APickIndex = 0) And Shape.Layer.IsCutout(Shape.Id) Then Exit;
  Cutouts := Nil;
  If Shape Is TGfxArea Then
    Cutouts := BuildCutoutContours(TGfxArea(Shape), ASize, TGfxArea(Shape).CutoutIds);
  RasterFillContours(Samples, ASize, Shape, Cutouts, APickIndex);
End;

Function RenderGfxCutoutPreview(Area: TGfxArea; ASize: Integer;
  Const ACutoutIds: TGfxIdArray): TGfxPickMap;
Var
  Samples: TSampleBuffer;
  I: Integer;
Begin
  Samples := Nil;
  SetLength(Samples, Sqr(ASize));
  RasterFillContours(Samples, ASize, Area, BuildCutoutContours(Area, ASize, ACutoutIds), 1);
  Result := Nil;
  SetLength(Result, Length(Samples));
  For I := 0 To High(Samples) Do
    If Samples[I].A > 0 Then Result[I] := 1;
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

Function StrokeSample(Const AGradient: TStrokeGradient; Const Solid: TPremultiplied;
  Normal, Radius: Double): TPremultiplied;
Begin
  If Length(AGradient.Stops) = 0 Then Exit(Solid);
  Result := Premultiply(GfxGradientColor(AGradient.Stops, 50 * (1 + Normal / Radius),
    AGradient.Phase));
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

Function OutsideCap(Cap: TGfxCapKind; Along, Normal, Radius: Double): Boolean;
Begin
  If Along >= 0 Then Exit(False);
  Case Cap Of
    gckRound: Result := Sqr(Along) + Sqr(Normal) > Sqr(Radius);
    gckFlat: Result := True;
    gckTriangle: Result := Abs(Normal) - Along > Radius;
  End;
End;

Procedure RasterJoinedLine(Var Samples: TSampleBuffer; ASize: Integer;
  Const A, B: TGfxPosition; Radius: Double; Const Source: TPremultiplied;
  Const Gradient: TStrokeGradient; Const JoinA, JoinB: TStrokeJoin;
  StartCap, EndCap: TGfxCapKind);
Var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, DX, DY, L, PX, PY, QX, QY, Normal, Projection: Double;

  Function OutsideEnd(Const Join: TStrokeJoin; Cap: TGfxCapKind;
    PX, PY, Along: Double): Boolean;
  Var
    Side: Double;
  Begin
    If Not Join.Active Then
      Exit(OutsideCap(Cap, Along, Normal, Radius));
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
  For Y := Bounds.Top To Bounds.Bottom Do
    For X := Bounds.Left To Bounds.Right Do Begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Normal := DY * PX - DX * PY;
      If Abs(Normal) > Radius Then Continue;
      Projection := DX * PX + DY * PY;
      QX := X + 0.5 - B.X;
      QY := Y + 0.5 - B.Y;
      If OutsideEnd(JoinA, StartCap, PX, PY, Projection) Or
        OutsideEnd(JoinB, EndCap, QX, QY, L - Projection) Then Continue;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    End;
End;

Procedure RasterRoundStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Const A, B, Center: TGfxPosition; CircleRadius, StrokeRadius, ControlSide: Double;
  IsArc: Boolean; Const Source: TPremultiplied; Const Gradient: TStrokeGradient;
  StartCap, EndCap: TGfxCapKind);
Var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, PX, PY, CX, CY, Distance, ChordX, ChordY, CenterSide,
    StrokeSquared, Normal: Double;
  OnArc: Boolean;

  Function InCap(Const Endpoint: TGfxPosition; Cap: TGfxCapKind;
    AtStart: Boolean): Boolean;
  Var
    TX, TY, EX, EY, Along, Across: Double;
  Begin
    EX := PX - Endpoint.X;
    EY := PY - Endpoint.Y;
    If Sqr(EX) + Sqr(EY) > StrokeSquared Then Exit(False);
    If Cap = gckRound Then Exit(True);
    If Cap = gckFlat Then Exit(False);
    TX := (Center.Y - Endpoint.Y) / CircleRadius;
    TY := (Endpoint.X - Center.X) / CircleRadius;
    If (ControlSide > 0) = AtStart Then Begin
      TX := -TX;
      TY := -TY;
    End;
    Along := EX * TX + EY * TY;
    Across := EX * TY - EY * TX;
    Result := (Along <= 0) And (Abs(Across) - Along <= StrokeRadius);
  End;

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
      Else If Not InCap(A, StartCap, True) And Not InCap(B, EndCap, False) Then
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
  Const Gradient: TStrokeGradient; AMask: PStrokeMask;
  StartCap: TGfxCapKind = gckRound; EndCap: TGfxCapKind = gckRound;
  Previous: PGfxPosition = Nil);
Var
  Bounds: TBounds;
  DX, DY, LengthSquared, RadiusSquared, InverseLength, PX, PY, Distance, Normal,
    Projection: Double;
  X, Y, Index: Integer;
Begin
  Bounds := SampleBounds(Min(A.X, B.X) - Radius, Min(A.Y, B.Y) - Radius,
    Max(A.X, B.X) + Radius, Max(A.Y, B.Y) + Radius, ASize);
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  LengthSquared := Sqr(DX) + Sqr(DY);
  If (LengthSquared = 0) And (StartCap <> gckRound) And (EndCap <> gckRound) Then Exit;
  InverseLength := 0;
  If (LengthSquared > 0) And ((Length(Gradient.Stops) > 0) Or
    (StartCap <> gckRound) Or (EndCap <> gckRound) Or (Previous <> Nil)) Then
    InverseLength := 1 / Sqrt(LengthSquared);
  RadiusSquared := Sqr(Radius);
  For Y := Bounds.Top To Bounds.Bottom Do
    For X := Bounds.Left To Bounds.Right Do Begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Distance := ChordDistanceSquared(PX, PY, DX, DY, LengthSquared);
      If Distance > RadiusSquared Then Continue;
      Normal := (DY * PX - DX * PY) * InverseLength;
      If LengthSquared > 0 Then Begin
        Projection := (PX * DX + PY * DY) * InverseLength;
        If OutsideCap(StartCap, Projection, Normal, Radius) Or
          OutsideCap(EndCap, LengthSquared * InverseLength - Projection, Normal, Radius) Then Continue;
        // An internal round join adds only the sector beyond the preceding strip.
        If (Previous <> Nil) And (Projection < 0) And
          (PX * (A.X - Previous^.X) + PY * (A.Y - Previous^.Y) <= 0) Then Continue;
      End;
      If AMask = Nil Then
        Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius))
      Else Begin
        Index := (Y - AMask^.Bounds.Top) * AMask^.Stride + X - AMask^.Bounds.Left;
        If (Length(Gradient.Stops) > 0) And (Not AMask^.Covered[Index] Or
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
  Const Gradient: TStrokeGradient; StartCap, EndCap: TGfxCapKind);
Var
  Mask: TStrokeMask;
  I, X, Y, Index, Last, Current, PreviousIndex: Integer;
  MinX, MinY, MaxX, MaxY, Normal: Double;
  HasCaps: Boolean;
  CapA, CapB: TGfxCapKind;
  Previous: PGfxPosition;

  Function SamePoint(A, B: Integer): Boolean;
  Begin
    Result := (Chords[A].X = Chords[B].X) And (Chords[A].Y = Chords[B].Y);
  End;

Begin
  HasCaps := (StartCap <> gckRound) Or (EndCap <> gckRound);
  Last := High(Chords);
  If HasCaps Then Begin
    While (Last > 0) And SamePoint(Last, Last - 1) Do Dec(Last);
    If Last = 0 Then Begin
      RasterLineStroke(Samples, ASize, Chords[0], Chords[0], Radius, Source,
        Gradient, Nil, StartCap, EndCap);
      Exit;
    End;
  End;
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
  If Length(Gradient.Stops) > 0 Then SetLength(Mask.Nearest, Length(Mask.Covered));
  If HasCaps Then Begin
    Current := 0;
    PreviousIndex := -1;
    For I := 1 To Last Do Begin
      If SamePoint(Current, I) Then Continue;
      Previous := Nil;
      CapA := StartCap;
      If PreviousIndex >= 0 Then Begin
        Previous := @Chords[PreviousIndex];
        CapA := gckRound;
      End;
      CapB := gckFlat;
      If I = Last Then CapB := EndCap;
      RasterLineStroke(Samples, ASize, Chords[Current], Chords[I], Radius, Source,
        Gradient, @Mask, CapA, CapB, Previous);
      PreviousIndex := Current;
      Current := I;
    End;
  End
  Else
    For I := 1 To High(Chords) Do
      RasterLineStroke(Samples, ASize, Chords[I - 1], Chords[I], Radius, Source, Gradient, @Mask);
  // Blend once per sample even where adjacent chords or the curve overlap.
  For Y := Mask.Bounds.Top To Mask.Bounds.Bottom Do
    For X := Mask.Bounds.Left To Mask.Bounds.Right Do Begin
      Index := (Y - Mask.Bounds.Top) * Mask.Stride + X - Mask.Bounds.Left;
      If Not Mask.Covered[Index] Then Continue;
      Normal := 0;
      If Length(Gradient.Stops) > 0 Then Normal := Mask.Nearest[Index].Normal;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    End;
End;

Procedure RasterStroke(Var Samples: TSampleBuffer; ASize: Integer;
  Segment: TGfxSegment; Const JoinA, JoinB: TStrokeJoin; APickIndex: Integer = 0);
Var
  A, B, Center: TGfxPosition;
  Chords: TContour;
  Gradient: TStrokeGradient;
  Count: Integer;
  Source: TPremultiplied;
  Radius, ControlSide: Double;
  StartCap, EndCap: TGfxCapKind;
Begin
  StartCap := gckRound;
  EndCap := gckRound;
  If APickIndex > 0 Then Begin
    Source := PickSample(APickIndex);
    Gradient := Default(TStrokeGradient);
    Radius := 4;
  End
  Else Begin
    If Segment.Kind <> gskCircle Then Begin
      StartCap := Segment.StartCap;
      EndCap := Segment.EndCap;
    End;
    Source := Premultiply(Segment.Stroke.Color);
    Gradient.Stops := Segment.StrokeGradient;
    Gradient.Phase := FMod(Segment.StrokeGradientOffset, 100);
    If ((Source.A = 0) And (Length(Gradient.Stops) = 0)) Or (Segment.Stroke.Width = 0) Then Exit;
    Radius := Min(Segment.Stroke.Width, 4.0) * (ASize / 2);
  End;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  If Radius = 0 Then Exit;
  If JoinA.Active Or JoinB.Active Then Begin
    RasterJoinedLine(Samples, ASize, A, B, Radius, Source, Gradient, JoinA, JoinB,
      StartCap, EndCap);
    Exit;
  End;
  Chords := MakeWavePath(Segment, ASize);
  If Length(Chords) > 0 Then Begin
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient, StartCap, EndCap);
    Exit;
  End;
  If Segment.Kind = gskBezier Then Begin
    Chords := Nil;
    Count := 0;
    AppendBezier(Chords, Count, A, ToSample(Segment.ControlPoint.Position, ASize),
      ToSample(Segment.ControlPoint2.Position, ASize), B);
    AppendContourPoint(Chords, Count, B);
    SetLength(Chords, Count);
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient, StartCap, EndCap);
    Exit;
  End;
  If Segment.Kind = gskCircle Then Begin
    RasterRoundStroke(Samples, ASize, A, B, A, Hypot(B.X - A.X, B.Y - A.Y),
      Radius, 0, False, Source, Gradient, gckRound, gckRound);
    Exit;
  End;
  If (Segment.Kind = gskArc) And TryArcCenter(A, B,
    ToSample(Segment.ControlPoint.Position, ASize), Center, ControlSide) Then Begin
    RasterRoundStroke(Samples, ASize, A, B, Center,
      Hypot(A.X - Center.X, A.Y - Center.Y), Radius, ControlSide, True, Source, Gradient,
      StartCap, EndCap);
    Exit;
  End;
  RasterLineStroke(Samples, ASize, A, B, Radius, Source, Gradient, Nil, StartCap, EndCap);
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
    RasterFill(Samples, SampleSize, ALayer.Areas[I]);
  For I := 0 To ALayer.SegmentCount - 1 Do
    If ALayer.Segments[I].SupportsFill Then
      RasterFill(Samples, SampleSize, ALayer.Segments[I]);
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

Function GfxRotationFitScale(ADocument: TGfxDocument): Double;
Var
  Layer: TGfxLayer;
  Segment: TGfxSegment;
  Area: TGfxArea;
  Joins: TStrokeJoins;
  I, J, K: Integer;
  Extent, Radius, StrokeExtent: Double;

  Function PointRadius(P: TGfxPoint): Double;
  Begin
    Result := Hypot(P.Position.X, P.Position.Y);
  End;

  Function PathRadius(S: TGfxSegment): Double;
  Var
    A, B, Control, Center: TGfxPosition;
    Side, StartAngle, Sweep, Delta: Double;
  Begin
    A := S.PointA.Position;
    B := S.PointB.Position;
    Result := Max(PointRadius(S.PointA), PointRadius(S.PointB));
    Case S.Kind Of
      gskBezier:
        // The entire Bezier lies within its control polygon.
        Result := Max(Result, Max(PointRadius(S.ControlPoint), PointRadius(S.ControlPoint2)));
      gskCircle: Result := PointRadius(S.PointA) + Hypot(B.X - A.X, B.Y - A.Y);
      gskArc: Begin
        Control := S.ControlPoint.Position;
        If TryArcCenter(A, B, Control, Center, Side) Then Begin
          StartAngle := ArcTan2(A.Y - Center.Y, A.X - Center.X);
          Sweep := ArcSweep(A, B, Center, Side);
          Delta := ArcTan2(Center.Y, Center.X) - StartAngle;
          If Sweep < 0 Then Delta := -Delta;
          If Delta < 0 Then Delta := Delta + 2 * Pi;
          If Delta <= Abs(Sweep) Then
            Result := Max(Result, Hypot(Center.X, Center.Y) + Hypot(A.X - Center.X, A.Y - Center.Y));
        End;
      End;
    End;
    Result := Result + S.Wave.Amplitude;
  End;

Begin
  Extent := 0;
  For I := 0 To ADocument.LayerCount - 1 Do Begin
    Layer := ADocument.Layers[I];
    If Not Layer.Visible Then Continue;
    Joins := BuildStrokeJoins(Layer, 1);
    For J := 0 To Layer.SegmentCount - 1 Do Begin
      Segment := Layer.Segments[J];
      If Segment.SupportsFill And Not Layer.IsCutout(Segment.Id) And
        HasVisibleColor(Segment.Fill.Color, Segment.FillGradient) Then
        Extent := Max(Extent, PathRadius(Segment));
      If (Segment.Stroke.Width = 0) Or
        Not HasVisibleColor(Segment.Stroke.Color, Segment.StrokeGradient) Then Continue;
      Radius := Segment.Stroke.Width / 2;
      StrokeExtent := Max(Radius, Max(Joins[2 * J].Extent, Joins[2 * J + 1].Extent) *
        Max(1, Segment.Stroke.Width / 4));
      Extent := Max(Extent, PathRadius(Segment) + StrokeExtent);
    End;
    For J := 0 To Layer.AreaCount - 1 Do Begin
      Area := Layer.Areas[J];
      If Layer.IsCutout(Area.Id) Then Continue;
      If Not HasVisibleColor(Area.Fill.Color, Area.FillGradient) Then Continue;
      For K := 0 To Area.BoundaryCount - 1 Do Begin
        Segment := Area.BoundarySegment(K);
        If Segment <> Nil Then Extent := Max(Extent, PathRadius(Segment))
        Else Extent := Max(Extent, PointRadius(Layer.RequirePoint(GfxEdgeStartId(Area.Boundary[K]))));
      End;
    End;
  End;
  Result := 1;
  If Extent > 0.5 Then Result := 0.5 / Extent;
End;

Function RenderGfxPickMap(ALayer: TGfxLayer; ASize: Integer; AKind: TGfxPickKind): TGfxPickMap;
Const
  PointRadius = 7;
Var
  Samples: TSampleBuffer;
  NoJoin: TStrokeJoin;
  Bounds: TBounds;
  Center: TGfxPosition;
  Sample: TPremultiplied;
  I, X, Y: Integer;
Begin
  Result := Nil;
  SetLength(Result, Sqr(ASize));
  If AKind = gpkPoint Then Begin
    For I := 0 To ALayer.PointCount - 1 Do Begin
      Center := ToSample(ALayer.Points[I].Position, ASize);
      Bounds := SampleBounds(Center.X - PointRadius, Center.Y - PointRadius,
        Center.X + PointRadius, Center.Y + PointRadius, ASize);
      For Y := Bounds.Top To Bounds.Bottom Do
        For X := Bounds.Left To Bounds.Right Do
          If Sqr(X + 0.5 - Center.X) + Sqr(Y + 0.5 - Center.Y) <= Sqr(PointRadius) Then
            Result[Y * ASize + X] := I + 1;
    End;
    Exit;
  End;
  Samples := Nil;
  SetLength(Samples, Length(Result));
  Case AKind Of
    gpkSegment: Begin
      NoJoin := Default(TStrokeJoin);
      For I := 0 To ALayer.SegmentCount - 1 Do
        If ALayer.Segments[I].SupportsFill Then
          RasterFill(Samples, ASize, ALayer.Segments[I], I + 1);
      For I := 0 To ALayer.SegmentCount - 1 Do
        RasterStroke(Samples, ASize, ALayer.Segments[I], NoJoin, NoJoin, I + 1);
    End;
    gpkArea: Begin
      For I := 0 To ALayer.AreaCount - 1 Do
        If ALayer.IsCutout(ALayer.Areas[I].Id) Then
          RasterFill(Samples, ASize, ALayer.Areas[I], I + 1);
      For I := 0 To ALayer.AreaCount - 1 Do
        If Not ALayer.IsCutout(ALayer.Areas[I].Id) Then
          RasterFill(Samples, ASize, ALayer.Areas[I], I + 1);
    End;
  End;
  For I := 0 To High(Samples) Do Begin
    Sample := Samples[I];
    Result[I] := Round(Sample.R) Or (Round(Sample.G) Shl 8) Or (Round(Sample.B) Shl 16);
  End;
End;

End.

