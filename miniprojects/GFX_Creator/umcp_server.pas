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
Unit umcp_server;

{$MODE ObjFPC}{$H+}

{$INTERFACES CORBA}

Interface

Uses
  Classes, SysUtils, umcp, lNet, uJSON, ugfxmodel;

Type

  EGfxMcpError = Class(Exception);

  (*
   * Access of the MCP tools to the running application. The main form
   * implements it, so the tools stay independent of the GUI.
   *)
  IGfxMcpHost = Interface
    // The document shown by the application, it stays owned by the host.
    Function CurrentDocument: TGfxDocument;
    Function HasUnsavedChanges: Boolean;
    // Has to be called before every change. Returns False and the reason
    // while the application cannot take over a changed document.
    Function BeginDocumentChange(Out aRefusal: String): Boolean;
    // Shows the edited copy of the current document as one undo step and
    // refreshes the GUI. Takes ownership, aDocument is Nil afterwards.
    Procedure ApplyDocumentEdit(Var aDocument: TGfxDocument);
    // Changes the active layer and updates the editor without an undo step.
    Procedure SetActiveLayer(aIndex: Integer);
    // Moves one step through the editor's history. Returns False if no step exists.
    Function RestoreDocumentHistory(aRedo: Boolean): Boolean;
    // Starts an empty document without asking and clears the undo history.
    Procedure NewDocument;
    // Opens a validated client document without a server-side file path.
    // Takes ownership, aDocument is Nil afterwards.
    Procedure OpenDocument(Var aDocument: TGfxDocument);
  End;

  // Edits aDocument as requested by aArguments and returns the answer for the client.
  TGfxMcpEdit = Function(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;

  { TGfxMcpTools }

  TGfxMcpTools = Class
  private
    fHost: IGfxMcpHost;
    Function EditDocument(aEdit: TGfxMcpEdit; Const aArguments: TJSONObj): TTollCallbackResult;
    Function StepHistory(Const aArguments: TJSONObj; aRedo: Boolean): TTollCallbackResult;
  public
    Constructor Create(Const aHost: IGfxMcpHost);
    Procedure RegisterTools(Const aServer: TMCPServer);

    (*
     * Tool callbacks, they must not raise: umcp would not answer the request
     * and the exception would end up in the event handler of lNet.
     *)
    Function GetDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function GetImage(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function SetImageSize(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function NewDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function SaveDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function OpenDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function Undo(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function Redo(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function AddLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function UpdateLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function MoveLayer(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function SetActiveLayer(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function DeleteLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function AddPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function UpdatePoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function DeletePoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function CopyPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
    Function MirrorPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
  End;

Procedure InitiateAndStartMCPServer(Const aTCPConnection: TLTcp; Const aVersion: String; Const aHost: IGfxMcpHost);
Procedure StopMCPServer;

Implementation

Uses base64, ugfxtypes, ugfxraster, ugfxexport;

Const
  MCPPort = 8000;
  MCPInterface = '127.0.0.1'; // Only the own computer may connect

  CoordinateHint =
    'Coordinates: (0,0) is the image center, x grows to the right, y grows upward, ' +
    'both range from -0.5 to 0.5.';

  GetDocumentDescription =
    'Returns the complete document of GFX Creator as JSON: image size, the layers from ' +
    'bottom to top with their points, segments and areas, and the animation draft. ' +
    'Objects are referenced by their numeric "id", layers by their "name". ' + CoordinateHint;

  GetImageDescription =
    'Returns the current drawing at its document size as a PNG image for visual inspection. ' +
    'Includes visible layers and transparency, without editor overlays or the preview background. ' +
    'Takes no arguments and does not change the document.';

  SetImageSizeDescription =
    'Sets the width and height of the square image in pixels, without changing drawing coordinates. ' +
    'A changed size is one undo step. Returns the resulting image size.';

  NewDocumentDescription =
    'Replaces the current document by a new empty one, like File > New: default image size ' +
    'and one empty layer. The undo history is cleared, so this cannot be undone. If the ' +
    'current document has unsaved changes, the call fails unless discard_unsaved_changes is ' +
    'true. Never set that on your own: the user has to confirm explicitly beforehand that ' +
    'the unsaved changes may be lost. Returns the new document like get_document.';

  SaveDocumentDescription =
    'Returns the exact .gfx file contents as text. Takes no arguments. The client must write ' +
    'the returned text to a user-selected .gfx file to save it. No file is written by the ' +
    'server and the document is not marked as saved.';

  OpenDocumentDescription =
    'Opens a .gfx document from file contents read by the client, not a server-side path. ' +
    'Clears the undo history on success. If there are unsaved changes, the user must ' +
    'explicitly confirm their loss before discard_unsaved_changes may be set to true.';

  UndoDescription =
    'Undoes one step using the editor''s shared history. Takes no arguments. ' +
    'Returns the resulting document like get_document, or an error if there is nothing to undo.';

  RedoDescription =
    'Redoes one step using the editor''s shared history. Takes no arguments. ' +
    'Returns the resulting document like get_document, or an error if there is nothing to redo.';

  LayerStateHint =
    ' Returns the layer names from bottom to top and the active layer name (null if none).';

  AddLayersDescription =
    'Adds layers in list order. Omit name to generate it. Omit index to add on top; ' +
    'index 0 is the bottom, and indices refer to the stack at the time of each insertion. ' +
    'The last added layer becomes active. All or nothing, one undo step.' + LayerStateHint;

  UpdateLayersDescription =
    'Updates layer names, visibility, or antialiasing in list order. Refer to each layer by ' +
    'its current name and pass at least one of name, visible, or antialiasing. ' +
    'Omitted fields stay unchanged. ' +
    'If the active layer is hidden, the editor selects a visible neighbor or none. ' +
    'All or nothing, one undo step.' + LayerStateHint;

  MoveLayerDescription =
    'Moves a named layer to its final zero-based index in the render order, with 0 at the ' +
    'bottom. Keeps the active layer. A changed order is one undo step.' + LayerStateHint;

  SetActiveLayerDescription =
    'Selects an existing visible layer by name, like clicking it in the editor. ' +
    'Does not add an undo step.' + LayerStateHint;

  DeleteLayersDescription =
    'Deletes the named layers and all their contents. Only delete layers the user has ' +
    'asked to delete. The last remaining layer cannot be deleted. All or nothing, one undo step.' +
    LayerStateHint;

  AddPointsDescription =
    'Adds points to one layer. Pass all points in a single call instead of one call per ' +
    'point, the number of points is not limited. ' + CoordinateHint + ' The call is all or ' +
    'nothing: if one point is invalid, no point is added. It is one undo step. Returns the ' +
    'layer name and, in the given order, "id" and "name" of every new point.';

  UpdatePointsDescription =
    'Moves or renames points on one layer by id. Each entry needs at least one of x, y or ' +
    'name; omitted values stay unchanged. Changes are applied in list order. ' +
    CoordinateHint + ' All or nothing, one undo step. Returns the layer and the updated point ids and names.';

  DeletePointsDescription =
    'Deletes the listed points and cascades to affected geometry using the editor''s ' +
    'Delete Selection behavior. Includes dependent segments and areas; ask the user ' +
    'before deleting geometry they have not requested to delete. All or nothing, one undo step. ' +
    'Returns the layer and the deleted point ids.';

  CopyPointsDescription =
    'Copies the selected points at their original positions. Copies segments and areas only ' +
    'when all their required points are selected. Defaults to copying within the same layer. ' +
    'Names that are already taken in the destination are generated. All or nothing, one undo ' +
    'step. Returns the destination layer and the new point ids and names in input order.';

  MirrorPointsDescription =
    'Creates copies of the listed points on the same layer, without copying segments or areas. ' +
    'Pass either center for point reflection, or axis_start and axis_end for axis reflection. ' +
    CoordinateHint + ' Like the editor, reflected points outside the canvas are clamped. ' +
    'All or nothing, one undo step. Returns the layer and the new point ids and names in input order.';

  UnsavedChangesRefusal =
    'The current document has unsaved changes. Ask the user to save it in GFX Creator or to ' +
    'confirm that the changes may be lost. Only after that confirmation call %s ' +
    'again with discard_unsaved_changes set to true.';

  NoArgumentsSchema =
    '{"type":"object","properties":{},"additionalProperties":false}';

  SetImageSizeSchema =
    '{"type":"object","properties":{"size":{"type":"integer","minimum":%d,"maximum":%d}},' +
    '"required":["size"],"additionalProperties":false}';

  DiscardChangesProperty =
    '"discard_unsaved_changes":{"type":"boolean","description":' +
    '"Set to true only after the user explicitly confirmed that unsaved changes may be lost."}';

  NewDocumentSchema =
    '{"type":"object","properties":{' + DiscardChangesProperty + '},"additionalProperties":false}';

  OpenDocumentSchema =
    '{"type":"object","properties":{"contents":{"type":"string","minLength":1,"description":' +
    '"The complete text read from the client .gfx file."},' + DiscardChangesProperty +
    '},"required":["contents"],"additionalProperties":false}';

  LayerNameSchema = '{"type":"string","minLength":1}';

  AddLayersSchema =
    '{"type":"object","properties":{"layers":{"type":"array","minItems":1,' +
    '"items":{"type":"object","properties":{"name":' + LayerNameSchema +
    ',"index":{"type":"integer","minimum":0}},"additionalProperties":false}}},' +
    '"required":["layers"],"additionalProperties":false}';

  UpdateLayersSchema =
    '{"type":"object","properties":{"layers":{"type":"array","minItems":1,' +
    '"items":{"type":"object","properties":{"layer":' + LayerNameSchema +
    ',"name":' + LayerNameSchema + ',"visible":{"type":"boolean"},' +
    '"antialiasing":{"type":"string","enum":["none","2x2","4x4","8x8"]}},"required":["layer"],' +
    '"anyOf":[{"required":["name"]},{"required":["visible"]},{"required":["antialiasing"]}],' +
    '"additionalProperties":false}}},' +
    '"required":["layers"],"additionalProperties":false}';

  MoveLayerSchema =
    '{"type":"object","properties":{"layer":' + LayerNameSchema +
    ',"index":{"type":"integer","minimum":0}},"required":["layer","index"],"additionalProperties":false}';

  SetActiveLayerSchema =
    '{"type":"object","properties":{"layer":' + LayerNameSchema +
    '},"required":["layer"],"additionalProperties":false}';

  DeleteLayersSchema =
    '{"type":"object","properties":{"layers":{"type":"array","minItems":1,"uniqueItems":true,' +
    '"items":' + LayerNameSchema + '}},"required":["layers"],"additionalProperties":false}';

  AddPointsSchema =
    '{"type":"object","properties":{' +
    '"layer":{"type":"string","description":' +
    '"Name of the layer that receives the points. Defaults to the active layer."},' +
    '"points":{"type":"array","minItems":1,"description":"The points to add.",' +
    '"items":{"type":"object","properties":{' +
    '"x":{"type":"number","minimum":-0.5,"maximum":0.5},' +
    '"y":{"type":"number","minimum":-0.5,"maximum":0.5},' +
    '"name":{"type":"string","description":' +
    '"Optional name, unique within the layer. Generated when omitted."}' +
    '},"required":["x","y"],"additionalProperties":false}}' +
    '},"required":["points"],"additionalProperties":false}';

  LayerProperty =
    '"layer":{"type":"string","minLength":1,"description":"Source layer name. Defaults to the active layer."}';
  PointIdSchema = '{"type":"integer","minimum":1}';
  PointIdsProperty =
    '"point_ids":{"type":"array","minItems":1,"uniqueItems":true,"items":' + PointIdSchema + '}';
  CoordinateSchema = '{"type":"number","minimum":-0.5,"maximum":0.5}';
  PositionSchema =
    '{"type":"object","properties":{"x":' + CoordinateSchema + ',"y":' + CoordinateSchema +
    '},"required":["x","y"],"additionalProperties":false}';

  UpdatePointsSchema =
    '{"type":"object","properties":{' + LayerProperty +
    ',"points":{"type":"array","minItems":1,"items":{"type":"object","properties":{' +
    '"id":' + PointIdSchema + ',"x":' + CoordinateSchema + ',"y":' + CoordinateSchema +
    ',"name":{"type":"string","minLength":1}},"required":["id"],' +
    '"anyOf":[{"required":["x"]},{"required":["y"]},{"required":["name"]}],' +
    '"additionalProperties":false}}},"required":["points"],"additionalProperties":false}';

  DeletePointsSchema =
    '{"type":"object","properties":{' + LayerProperty + ',' + PointIdsProperty +
    '},"required":["point_ids"],"additionalProperties":false}';

  CopyPointsSchema =
    '{"type":"object","properties":{' + LayerProperty + ',' + PointIdsProperty +
    ',"destination_layer":{"type":"string","minLength":1,"description":' +
    '"Existing destination layer. Defaults to the source layer."}}' +
    ',"required":["point_ids"],"additionalProperties":false}';

  MirrorPointsSchema =
    '{"type":"object","properties":{' + LayerProperty + ',' + PointIdsProperty +
    ',"center":' + PositionSchema + ',"axis_start":' + PositionSchema + ',"axis_end":' + PositionSchema +
    '},"required":["point_ids"],"oneOf":[' +
    '{"required":["center"],"not":{"anyOf":[{"required":["axis_start"]},{"required":["axis_end"]}]}},' +
    '{"required":["axis_start","axis_end"],"not":{"required":["center"]}}],' +
    '"additionalProperties":false}';

Var
  mcp: TMCPServer = Nil;
  Tools: TGfxMcpTools = Nil;


Function TextResult(Const aText: String; aSuccessfully: Boolean = True): TTollCallbackResult;
Var
  Item: TJSONNode;
Begin
  Item := TJSONNode.Create;
  Item.AddObj(TJSONValue.Create('type', 'text', True));
  Item.AddObj(TJSONValue.Create('text', aText, True));
  Result.Content := TJSONArray.Create;
  Result.Content.AddObj(Item);
  Result.structuredContent := Nil;
  Result.Successfully := aSuccessfully;
End;

Function ErrorResult(Const aMessage: String): TTollCallbackResult;
Begin
  Result := TextResult(aMessage, False);
End;

Procedure RequireNoArguments(Const aArguments: TJSONObj; Const aToolName: String);
Begin
  If Not (aArguments Is TJSONNode) Or (TJSONNode(aArguments).ObjCount <> 0) Then
    Raise EGfxMcpError.CreateFmt('%s takes no arguments.', [aToolName]);
End;

Function DocumentText(aDocument: TGfxDocument): String;
Var
  Tree: TJSONObj;
Begin
  // ToJSON is indented for files, the compact form costs the client far fewer tokens.
  Tree := StringToJSONObject(aDocument.ToJSON, False);
  Try
    Result := Tree.ToString('', True);
  Finally
    Tree.Free;
  End;
End;

Procedure ArgumentError(Const aName, aExpected: String);
Begin
  Raise EGfxMcpError.CreateFmt('"%s" must be %s.', [aName, aExpected]);
End;

// Returns the text of a scalar argument, '' when it is omitted or null.
Function ArgumentText(Const aNode: TJSONObj; Const aName, aExpected: String): String;
Var
  Value: TJSONObj;
Begin
  Result := '';
  Value := aNode.FindPath(aName);
  If Value = Nil Then Exit;
  If Not (Value Is TJSONValue) Then ArgumentError(aName, aExpected);
  Result := TJSONValue(Value).Value;
End;

Function ScalarText(Const aValue: TJSONObj; Const aName, aExpected: String;
  aIsString: Boolean): String;
Var
  Serialized: String;
Begin
  If Not (aValue Is TJSONValue) Then ArgumentError(aName, aExpected);
  // uJSON exposes the scalar's value but not its string flag on named values.
  Serialized := aValue.ToString('', True);
  If (Serialized[Length(Serialized)] = '"') <> aIsString Then
    ArgumentError(aName, aExpected);
  Result := TJSONValue(aValue).Value;
End;

Function CoordinateArgument(Const aNode: TJSONObj; Const aName: String): Double;
Var
  Settings: TFormatSettings;
Begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  If Not TryStrToFloat(ScalarText(aNode.FindPath(aName), aName, 'a number', False),
    Result, Settings) Then
    ArgumentError(aName, 'a number');
  If Not ((Result >= -0.5) And (Result <= 0.5)) Then
    ArgumentError(aName, 'between -0.5 and 0.5');
End;

// False when the argument is omitted.
Function FlagArgument(Const aNode: TJSONObj; Const aName: String): Boolean;
Var
  Field: TJSONObj;
  Value: String;
Begin
  Field := aNode.FindPath(aName);
  If Field = Nil Then Exit(False);
  Value := ScalarText(Field, aName, 'true or false', False);
  Result := Value = 'true';
  If (Not Result) And (Value <> 'false') Then
    ArgumentError(aName, 'true or false');
End;

Function PointPosition(Const aPoint: TJSONObj): TGfxPosition;
Begin
  Result := GfxPosition(CoordinateArgument(aPoint, 'x'), CoordinateArgument(aPoint, 'y'));
End;

Function LayerByName(aDocument: TGfxDocument; Const aName: String): TGfxLayer;
Begin
  Result := aDocument.FindLayerByName(aName);
  If Result = Nil Then
    Raise EGfxMcpError.CreateFmt('Layer "%s" does not exist.', [aName]);
End;

// The layer named by the optional argument "layer", otherwise the active layer.
Function TargetLayer(aDocument: TGfxDocument; Const aArguments: TJSONObj): TGfxLayer;
Var
  Value: TJSONObj;
Begin
  Value := aArguments.FindPath('layer');
  If Value <> Nil Then
    Exit(LayerByName(aDocument, ScalarText(Value, 'layer', 'a string', True)));
  If aDocument.ActiveLayerIndex = GfxNoLayer Then
    Raise EGfxMcpError.Create('The document has no active layer, pass "layer".');
  Result := aDocument.Layers[aDocument.ActiveLayerIndex];
End;

Function ArrayArgument(Const aArguments: TJSONObj; Const aName: String): TJSONArray;
Var
  Value: TJSONObj;
Begin
  Value := aArguments.FindPath(aName);
  If (Not (Value Is TJSONArray)) Or (TJSONArray(Value).ObjCount = 0) Then
    ArgumentError(aName, 'a non-empty array');
  Result := TJSONArray(Value);
End;

Function LayerIndexByName(aDocument: TGfxDocument; Const aName: String): Integer;
Var
  Layer: TGfxLayer;
Begin
  Layer := LayerByName(aDocument, aName);
  For Result := 0 To aDocument.LayerCount - 1 Do
    If aDocument.Layers[Result] = Layer Then Exit;
  Raise EGfxMcpError.CreateFmt('Layer "%s" has no index.', [aName]);
End;

Function LayerStateText(aDocument: TGfxDocument): String;
Var
  Answer: TJSONNode;
  Layers: TJSONArray;
  Name: TJSONTerminal;
  i: Integer;
Begin
  Answer := TJSONNode.Create;
  Try
    Layers := TJSONArray.Create;
    Answer.AddObj(TJSONNodeObj.Create('layers', Layers));
    For i := 0 To aDocument.LayerCount - 1 Do Begin
      Name := TJSONTerminal.Create('');
      Name.Value := aDocument.Layers[i].Name;
      Name.IsString := True;
      Layers.AddObj(Name);
    End;
    i := aDocument.ActiveLayerIndex;
    If i = GfxNoLayer Then
      Answer.AddObj(TJSONValue.Create('active_layer', '', False))
    Else
      Answer.AddObj(TJSONValue.Create('active_layer', aDocument.Layers[i].Name, True));
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function AddLayersTo(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  List: TJSONArray;
  Item, Value: TJSONObj;
  Name: String;
  i, Index: Integer;
Begin
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    If Not (Item Is TJSONNode) Then ArgumentError(Format('layers[%d]', [i]), 'an object');
    Value := Item.FindPath('name');
    Name := '';
    If Value <> Nil Then Begin
      Name := ScalarText(Value, 'name', 'a non-empty string', True);
      If Trim(Name) = '' Then ArgumentError('name', 'a non-empty string');
    End;
    Value := Item.FindPath('index');
    Index := aDocument.LayerCount;
    If Value <> Nil Then
      If Not TryStrToInt(ScalarText(Value, 'index', 'a non-negative integer', False), Index)
        Or (Index < 0) Or (Index > aDocument.LayerCount) Then
        ArgumentError('index', Format('an integer from 0 to %d', [aDocument.LayerCount]));
    aDocument.InsertLayer(Index, Name);
    aDocument.ActiveLayerIndex := Index;
  End;
  Result := LayerStateText(aDocument);
End;

Function AntialiasingArgument(Const aValue: TJSONObj): TGfxAntialiasing;
Const
  Expected = 'one of "none", "2x2", "4x4", or "8x8"';
Var
  Mode: TGfxAntialiasing;
  Key: String;
Begin
  Key := ScalarText(aValue, 'antialiasing', Expected, True);
  For Mode := Low(TGfxAntialiasing) To High(TGfxAntialiasing) Do
    If Key = AntialiasingKeys[Mode] Then Exit(Mode);
  ArgumentError('antialiasing', Expected);
End;

Function UpdateLayersIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  List: TJSONArray;
  Item, Name, Visible, Antialiasing: TJSONObj;
  Layer: TGfxLayer;
  Value: String;
  i: Integer;
Begin
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    If Not (Item Is TJSONNode) Then ArgumentError(Format('layers[%d]', [i]), 'an object');
    Layer := LayerByName(aDocument, ScalarText(Item.FindPath('layer'), 'layer', 'a string', True));
    Name := Item.FindPath('name');
    Visible := Item.FindPath('visible');
    Antialiasing := Item.FindPath('antialiasing');
    If (Name = Nil) And (Visible = Nil) And (Antialiasing = Nil) Then
      Raise EGfxMcpError.CreateFmt('Layer "%s" needs "name", "visible", or "antialiasing".', [Layer.Name]);
    If Name <> Nil Then Layer.Name := ScalarText(Name, 'name', 'a non-empty string', True);
    If Antialiasing <> Nil Then Layer.Antialiasing := AntialiasingArgument(Antialiasing);
    If Visible <> Nil Then Begin
      Value := ScalarText(Visible, 'visible', 'true or false', False);
      If (Value <> 'true') And (Value <> 'false') Then
        ArgumentError('visible', 'true or false');
      Layer.Visible := Value = 'true';
    End;
  End;
  Result := LayerStateText(aDocument);
End;

Function DeleteLayersFrom(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  List: TJSONArray;
  i: Integer;
Begin
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    If Not (List[i] Is TJSONTerminal) Or Not TJSONTerminal(List[i]).IsString Then
      ArgumentError(Format('layers[%d]', [i]), 'a layer name');
    aDocument.DeleteLayer(LayerIndexByName(aDocument, TJSONTerminal(List[i]).Value));
  End;
  Result := LayerStateText(aDocument);
End;

Function PointId(Const aText, aName: String): TGfxId;
Var
  Ch: Char;
Begin
  For Ch In aText Do
    If Not (Ch In ['0'..'9']) Then ArgumentError(aName, 'a positive integer');
  If Not TryStrToInt64(aText, Result) Or (Result <= GfxNoId) Then
    ArgumentError(aName, 'a positive integer');
End;

Procedure CheckUniquePointId(Const aIds: TGfxIdArray; aIndex: Integer);
Var
  i: Integer;
Begin
  For i := 0 To aIndex - 1 Do
    If aIds[i] = aIds[aIndex] Then
      Raise EGfxMcpError.CreateFmt('Point id %d is repeated.', [aIds[aIndex]]);
End;

Function PointIds(Const aArguments: TJSONObj; aLayer: TGfxLayer): TGfxIdArray;
Var
  List: TJSONArray;
  i: Integer;
  Field: String;
Begin
  List := ArrayArgument(aArguments, 'point_ids');
  Result := Nil;
  SetLength(Result, List.ObjCount);
  For i := 0 To List.ObjCount - 1 Do Begin
    Field := Format('point_ids[%d]', [i]);
    If Not (List[i] Is TJSONTerminal) Or TJSONTerminal(List[i]).IsString Then
      ArgumentError(Field, 'a positive integer');
    Result[i] := PointId(TJSONTerminal(List[i]).Value, Field);
    CheckUniquePointId(Result, i);
    aLayer.RequirePoint(Result[i]);
  End;
End;

Procedure AddPointResult(aList: TJSONArray; aPoint: TGfxPoint);
Var
  Item: TJSONNode;
Begin
  Item := TJSONNode.Create;
  aList.AddObj(Item);
  Item.AddObj(TJSONValue.Create('id', IntToStr(aPoint.Id), False));
  Item.AddObj(TJSONValue.Create('name', aPoint.Name, True));
End;

Function PointsText(aLayer: TGfxLayer; Const aIds: TGfxIdArray;
  aDeleted: Boolean = False): String;
Var
  List: TJSONArray;
  Answer: TJSONNode;
  Id: TGfxId;
Begin
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', aLayer.Name, True));
    List := TJSONArray.Create;
    If aDeleted Then Begin
      Answer.AddObj(TJSONNodeObj.Create('deleted_point_ids', List));
      For Id In aIds Do
        List.AddObj(TJSONTerminal.Create(IntToStr(Id)));
    End
    Else Begin
      Answer.AddObj(TJSONNodeObj.Create('points', List));
      For Id In aIds Do
        AddPointResult(List, aLayer.RequirePoint(Id));
    End;
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function AddPointsTo(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer: TGfxLayer;
  List, Created: TJSONArray;
  Answer: TJSONNode;
  Point: TGfxPoint;
  i: Integer;
Begin
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, 'points');
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
    Created := TJSONArray.Create;
    Answer.AddObj(TJSONNodeObj.Create('points', Created));
    For i := 0 To List.ObjCount - 1 Do Begin
      Try
        Point := Layer.AddPoint(PointPosition(List[i]), ArgumentText(List[i], 'name', 'a string'));
      Except
        On E: EGfxMcpError Do Raise EGfxMcpError.CreateFmt('points[%d]: %s', [i, E.Message]);
        On E: EGfxModelError Do Raise EGfxMcpError.CreateFmt('points[%d]: %s', [i, E.Message]);
      End;
      AddPointResult(Created, Point);
    End;
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function UpdatePointsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer: TGfxLayer;
  List: TJSONArray;
  Ids: TGfxIdArray;
  Item, Name: TJSONObj;
  Point: TGfxPoint;
  Position: TGfxPosition;
  HasX, HasY: Boolean;
  i: Integer;
Begin
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, 'points');
  Ids := Nil;
  SetLength(Ids, List.ObjCount);
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    If Not (Item Is TJSONNode) Then ArgumentError(Format('points[%d]', [i]), 'an object');
    Ids[i] := PointId(ScalarText(Item.FindPath('id'), 'id', 'a positive integer', False), 'id');
    CheckUniquePointId(Ids, i);
    Point := Layer.RequirePoint(Ids[i]);
    HasX := Item.FindPath('x') <> Nil;
    HasY := Item.FindPath('y') <> Nil;
    Name := Item.FindPath('name');
    If Not (HasX Or HasY Or (Name <> Nil)) Then
      Raise EGfxMcpError.CreateFmt('Point %d needs at least one of "x", "y" or "name".', [Point.Id]);
    If HasX Or HasY Then Begin
      Position := Point.Position;
      If HasX Then Position.X := CoordinateArgument(Item, 'x');
      If HasY Then Position.Y := CoordinateArgument(Item, 'y');
      Point.Position := Position;
    End;
    If Name <> Nil Then Point.Name := ScalarText(Name, 'name', 'a string', True);
  End;
  Result := PointsText(Layer, Ids);
End;

Function DeletePointsFrom(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer: TGfxLayer;
  Ids: TGfxIdArray;
Begin
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  Layer.DeleteSelection(Ids);
  Result := PointsText(Layer, Ids, True);
End;

Function CopyPointsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer, Destination, ClipboardLayer: TGfxLayer;
  Value: TJSONObj;
  Ids, Copied: TGfxIdArray;
  ClipboardDocument: TGfxDocument;
Begin
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  Destination := Layer;
  Value := aArguments.FindPath('destination_layer');
  If Value <> Nil Then
    Destination := LayerByName(aDocument, ScalarText(Value, 'destination_layer', 'a string', True));
  If Destination <> Layer Then
    Copied := Layer.CopySelectionTo(Destination, Ids)
  Else Begin
    // Like in the editor, copy via a separate clipboard document for same-layer copies.
    ClipboardDocument := TGfxDocument.Create;
    Try
      ClipboardLayer := ClipboardDocument.Layers[0];
      Copied := ClipboardLayer.CopySelectionTo(Layer, Layer.CopySelectionTo(ClipboardLayer, Ids));
    Finally
      ClipboardDocument.Free;
    End;
  End;
  Result := PointsText(Destination, Copied);
End;

Function MirrorPointsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer: TGfxLayer;
  Ids, Copied: TGfxIdArray;
  Center, AxisStart, AxisEnd: TJSONObj;
Begin
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  Center := aArguments.FindPath('center');
  AxisStart := aArguments.FindPath('axis_start');
  AxisEnd := aArguments.FindPath('axis_end');
  If (Center Is TJSONNode) And (AxisStart = Nil) And (AxisEnd = Nil) Then
    Copied := Layer.ReflectPoints(Ids, PointPosition(Center))
  Else If (Center = Nil) And (AxisStart Is TJSONNode) And (AxisEnd Is TJSONNode) Then
    Copied := Layer.ReflectPoints(Ids, PointPosition(AxisStart), PointPosition(AxisEnd))
  Else
    Raise EGfxMcpError.Create('Pass either a "center" position or both "axis_start" and "axis_end" positions.');
  Result := PointsText(Layer, Copied);
End;

{ TGfxMcpTools }

Constructor TGfxMcpTools.Create(Const aHost: IGfxMcpHost);
Begin
  Inherited Create;
  fHost := aHost;
End;

Procedure TGfxMcpTools.RegisterTools(Const aServer: TMCPServer);
Begin
  (*
   * Registerieren von im Prinzip allen Methoden von TGfxDocument (und TGfxLayer)
   * + New (Clear)
   * + get whole document
   * Ziel die beiden Tutorials Auto und Sunshine sollen complett via MCP umsetzbar sein.
   *)
  aServer.RegisterTool('get_document', GetDocumentDescription,
    StringToJSONObject(NoArgumentsSchema, False), @GetDocument);
  aServer.RegisterTool('get_image', GetImageDescription,
    StringToJSONObject(NoArgumentsSchema, False), @GetImage);
  aServer.RegisterTool('set_image_size', SetImageSizeDescription,
    StringToJSONObject(Format(SetImageSizeSchema, [GfxMinImageSize, GfxMaxImageSize]), False),
    @SetImageSize);
  aServer.RegisterTool('new_document', NewDocumentDescription,
    StringToJSONObject(NewDocumentSchema, False), @NewDocument);
  aServer.RegisterTool('save_document', SaveDocumentDescription,
    StringToJSONObject(NoArgumentsSchema, False), @SaveDocument);
  aServer.RegisterTool('open_document', OpenDocumentDescription,
    StringToJSONObject(OpenDocumentSchema, False), @OpenDocument);
  aServer.RegisterTool('undo', UndoDescription,
    StringToJSONObject(NoArgumentsSchema, False), @Undo);
  aServer.RegisterTool('redo', RedoDescription,
    StringToJSONObject(NoArgumentsSchema, False), @Redo);
  aServer.RegisterTool('add_layers', AddLayersDescription,
    StringToJSONObject(AddLayersSchema, False), @AddLayers);
  aServer.RegisterTool('update_layers', UpdateLayersDescription,
    StringToJSONObject(UpdateLayersSchema, False), @UpdateLayers);
  aServer.RegisterTool('move_layer', MoveLayerDescription,
    StringToJSONObject(MoveLayerSchema, False), @MoveLayer);
  aServer.RegisterTool('set_active_layer', SetActiveLayerDescription,
    StringToJSONObject(SetActiveLayerSchema, False), @SetActiveLayer);
  aServer.RegisterTool('delete_layers', DeleteLayersDescription,
    StringToJSONObject(DeleteLayersSchema, False), @DeleteLayers);
  aServer.RegisterTool('add_points', AddPointsDescription,
    StringToJSONObject(AddPointsSchema, False), @AddPoints);
  aServer.RegisterTool('update_points', UpdatePointsDescription,
    StringToJSONObject(UpdatePointsSchema, False), @UpdatePoints);
  aServer.RegisterTool('delete_points', DeletePointsDescription,
    StringToJSONObject(DeletePointsSchema, False), @DeletePoints);
  aServer.RegisterTool('copy_points', CopyPointsDescription,
    StringToJSONObject(CopyPointsSchema, False), @CopyPoints);
  aServer.RegisterTool('mirror_points', MirrorPointsDescription,
    StringToJSONObject(MirrorPointsSchema, False), @MirrorPoints);
End;

Function TGfxMcpTools.EditDocument(aEdit: TGfxMcpEdit; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Candidate: TGfxDocument;
  Refusal, Answer: String;
Begin
  Try
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    // The edit runs on a copy, so a failing edit leaves the document untouched.
    Candidate := fHost.CurrentDocument.Clone;
    Try
      Answer := aEdit(Candidate, aArguments);
      fHost.ApplyDocumentEdit(Candidate);
    Finally
      Candidate.Free;
    End;
    Result := TextResult(Answer);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.GetDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Try
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.GetImage(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Document: TGfxDocument;
  PNG: TMemoryStream;
  PNGBytes, ImageData: String;
  Item: TJSONNode;
Begin
  Try
    RequireNoArguments(aArguments, 'get_image');
    Document := fHost.CurrentDocument;
    PNG := TMemoryStream.Create;
    Try
      WriteGfxPNG(PNG, Document.ImageSize, RenderGfxDocument(Document));
      SetString(PNGBytes, PAnsiChar(PNG.Memory), PNG.Size);
      ImageData := EncodeStringBase64(PNGBytes);
    Finally
      PNG.Free;
    End;
    Item := TJSONNode.Create;
    Item.AddObj(TJSONValue.Create('type', 'image', True));
    Item.AddObj(TJSONValue.Create('data', ImageData, True));
    Item.AddObj(TJSONValue.Create('mimeType', 'image/png', True));
    Result.Content := TJSONArray.Create;
    Result.Content.AddObj(Item);
    Result.structuredContent := Nil;
    Result.Successfully := True;
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.SetImageSize(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Size: Integer;
  Refusal: String;
  Candidate: TGfxDocument;
Begin
  Try
    If Not (aArguments Is TJSONNode) Or (TJSONNode(aArguments).ObjCount <> 1) Then
      Raise EGfxMcpError.Create('set_image_size takes exactly one argument: size.');
    If Not TryStrToInt(ScalarText(aArguments.FindPath('size'), 'size', 'an integer', False), Size) Then
      ArgumentError('size', 'an integer');
    If Size <> fHost.CurrentDocument.ImageSize Then Begin
      If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
      Candidate := fHost.CurrentDocument.Clone;
      Try
        Candidate.ImageSize := Size;
        fHost.ApplyDocumentEdit(Candidate);
      Finally
        Candidate.Free;
      End;
    End;
    Result := TextResult(Format('{"imageSize":%d}', [Size]));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.NewDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Refusal: String;
Begin
  Try
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    If fHost.HasUnsavedChanges And (Not FlagArgument(aArguments, 'discard_unsaved_changes')) Then
      Exit(ErrorResult(Format(UnsavedChangesRefusal, ['new_document'])));
    fHost.NewDocument;
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.AddPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@AddPointsTo, aArguments);
End;

Function TGfxMcpTools.SaveDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Try
    RequireNoArguments(aArguments, 'save_document');
    Result := TextResult(fHost.CurrentDocument.ToJSON);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.OpenDocument(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Refusal, Contents: String;
  ExpectedCount: Integer;
  DiscardChanges: Boolean;
  Document: TGfxDocument;
Begin
  Try
    If Not (aArguments Is TJSONNode) Then
      Raise EGfxMcpError.Create('open_document expects an arguments object.');
    ExpectedCount := 1;
    If aArguments.FindPath('discard_unsaved_changes') <> Nil Then Inc(ExpectedCount);
    If TJSONNode(aArguments).ObjCount <> ExpectedCount Then
      Raise EGfxMcpError.Create('open_document takes contents and optional discard_unsaved_changes.');
    Contents := ScalarText(aArguments.FindPath('contents'), 'contents', 'a .gfx file string', True);
    DiscardChanges := FlagArgument(aArguments, 'discard_unsaved_changes');
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    If fHost.HasUnsavedChanges And Not DiscardChanges Then
      Exit(ErrorResult(Format(UnsavedChangesRefusal, ['open_document'])));
    Document := TGfxDocument.FromJSON(Contents);
    Try
      fHost.OpenDocument(Document);
    Finally
      Document.Free;
    End;
    Result := TextResult('Document opened.');
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.StepHistory(Const aArguments: TJSONObj; aRedo: Boolean): TTollCallbackResult;
Var
  ToolName, Refusal: String;
Begin
  Try
    If aRedo Then ToolName := 'redo' Else ToolName := 'undo';
    RequireNoArguments(aArguments, ToolName);
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    If Not fHost.RestoreDocumentHistory(aRedo) Then
      Exit(ErrorResult('There is nothing to ' + ToolName + '.'));
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.Undo(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := StepHistory(aArguments, False);
End;

Function TGfxMcpTools.Redo(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := StepHistory(aArguments, True);
End;

Function TGfxMcpTools.AddLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@AddLayersTo, aArguments);
End;

Function TGfxMcpTools.UpdateLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@UpdateLayersIn, aArguments);
End;

Function TGfxMcpTools.MoveLayer(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Refusal, Expected, Answer: String;
  FromIndex, ToIndex: Integer;
  Document, Candidate: TGfxDocument;
Begin
  Try
    If Not (aArguments Is TJSONNode) Or (TJSONNode(aArguments).ObjCount <> 2) Then
      Raise EGfxMcpError.Create('move_layer takes exactly two arguments: layer and index.');
    Document := fHost.CurrentDocument;
    FromIndex := LayerIndexByName(Document, ScalarText(aArguments.FindPath('layer'), 'layer', 'a string', True));
    Expected := Format('an integer from 0 to %d', [Document.LayerCount - 1]);
    If Not TryStrToInt(ScalarText(aArguments.FindPath('index'), 'index', Expected, False), ToIndex)
      Or (ToIndex < 0) Or (ToIndex >= Document.LayerCount) Then
      ArgumentError('index', Expected);
    If FromIndex = ToIndex Then Exit(TextResult(LayerStateText(Document)));
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    Candidate := Document.Clone;
    Try
      Candidate.MoveLayer(FromIndex, ToIndex);
      Answer := LayerStateText(Candidate);
      fHost.ApplyDocumentEdit(Candidate);
    Finally
      Candidate.Free;
    End;
    Result := TextResult(Answer);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.SetActiveLayer(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Var
  Refusal, Name: String;
  Document: TGfxDocument;
Begin
  Try
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    Name := ScalarText(aArguments.FindPath('layer'), 'layer', 'a string', True);
    Document := fHost.CurrentDocument;
    fHost.SetActiveLayer(LayerIndexByName(Document, Name));
    Result := TextResult(LayerStateText(Document));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.DeleteLayers(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@DeleteLayersFrom, aArguments);
End;

Function TGfxMcpTools.UpdatePoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@UpdatePointsIn, aArguments);
End;

Function TGfxMcpTools.DeletePoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@DeletePointsFrom, aArguments);
End;

Function TGfxMcpTools.CopyPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@CopyPointsIn, aArguments);
End;

Function TGfxMcpTools.MirrorPoints(Sender: TObject; Const aArguments: TJSONObj): TTollCallbackResult;
Begin
  Result := EditDocument(@MirrorPointsIn, aArguments);
End;

Procedure InitiateAndStartMCPServer(Const aTCPConnection: TLTcp;
  Const aVersion: String; Const aHost: IGfxMcpHost);
Var
  Info: TServerInfo;
Begin
  Tools := TGfxMcpTools.Create(aHost);
  mcp := TMCPServer.Create(aTCPConnection);
  Tools.RegisterTools(mcp);

  info.Name := 'gfx_creator';
  info.Title := 'GFX Creator';
  info.Version := aVersion;
  mcp.Listen(MCPPort, info, MCPInterface);
End;

Procedure StopMCPServer;
Begin
  FreeAndNil(mcp);
  FreeAndNil(Tools);
End;

End.

