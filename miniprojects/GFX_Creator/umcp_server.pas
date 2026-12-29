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
  Classes, SysUtils, umcp, lNet, uJSON, ugfxmodel, ugfxtypes;

Type

  EGfxMcpError = Class(Exception);

  (*
   * Access of the MCP tools to the running application. The main form
   * implements it, so the tools stay independent of the GUI.
   *)
  IGfxMcpHost = Interface
    // The document shown by the application, it stays owned by the host.
    Function CurrentDocument: TGfxDocument;
    Procedure CurrentSelection(Out aLayer: TGfxLayer; Out aShape: TGfxObject;
      Out aPointIds: TGfxIdArray);
    Function HasUnsavedChanges: Boolean;
    // Has to be called before every change. Returns False and the reason
    // while the application cannot take over a changed document.
    Function BeginDocumentChange(Out aRefusal: String): Boolean;
    Function BeginAnimationChange(Out aRefusal: String): Boolean;
    Procedure ApplyAnimationEdit(Const aDraft: TGfxAnimationDraft);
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
    Function EditDocument(aEdit: TGfxMcpEdit; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function TransformDrawing(Const aArguments: TJSONObj; aRotate: Boolean): TMCPToolCallbackResult;
    Function StepHistory(Const aArguments: TJSONObj; aRedo: Boolean): TMCPToolCallbackResult;
  public
    Constructor Create(Const aHost: IGfxMcpHost);
    Procedure RegisterTools(Const aServer: TMCPServer);

    (*
     * Tool callbacks, they must not raise: umcp would not answer the request
     * and the exception would end up in the event handler of lNet.
     *)
    Function GetDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function GetSelection(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function GetImage(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function SetImageSize(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function NewDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function SaveDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function OpenDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function Undo(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function Redo(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function AddLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function UpdateLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function MoveLayer(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function SetActiveLayer(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function DeleteLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function AddPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function UpdatePoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function DeletePoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function CopyPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function MirrorPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function AddSegments(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function UpdateSegments(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function AddAreas(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function UpdateAreas(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function SetFills(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function ScaleDrawing(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function RotateDrawing(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function SetAnimation(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function ExportSpriteSheet(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
  End;

Const
  GfxDefaultMCPPort = 8000;

Function InitiateAndStartMCPServer(Const aTCPConnection: TLTcp; Const aVersion: String;
  Const aHost: IGfxMcpHost; aPort: Word; Out aError: String): Boolean;
Procedure StopMCPServer;

Implementation

Uses base64, ugfxraster, ugfxanimation, ugfxexport;

Const
  MCPInterface = '127.0.0.1'; // Only the own computer may connect

  CoordinateHint =
    'Coordinates: (0,0) is the image center, x grows to the right, y grows upward, ' +
    'both range from -0.5 to 0.5.';

  ServerInstructions =
    'Use IDs and layer names returned by the editor; point, segment, and area IDs are not interchangeable. ' +
    'After opening or creating a document, undoing, or redoing, use the returned document or get_document ' +
    'instead of reusing old IDs. Read the applied values in successful edit results; ' +
    'use get_document for full geometry and get_image to check the rendered artwork. ' +
    'Points define geometry and have no artwork color. Set the interior of an area or circle with set_fills.';

  GetDocumentDescription =
    'Returns the complete document of GFX Creator as JSON: image size, the layers from ' +
    'bottom to top with their points, segments and areas, and the animation draft. ' +
    'An area with live cutouts reports their IDs in "cutoutIds". ' +
    'Objects are referenced by numeric "id", layers by "name"; "activeLayer" is a zero-based index ' +
    'into "layers" (-1 means none). Convert animation keyframe "frame" strings to integers for set_animation. ' +
    CoordinateHint;

  GetSelectionDescription =
    'Returns the confirmed editor selection as JSON: "layer" is the active layer name ' +
    'or null, and "points", "segments" and "areas" are arrays of objects with numeric ' +
    '"id" and string "name". Empty arrays mean nothing of that type is selected. ' +
    'Does not include hover or pending selection candidates. Takes no arguments and changes nothing.';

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
    'explicitly confirm their loss before discard_unsaved_changes may be set to true. ' +
    'Read get_document for the opened document and use its IDs, not IDs from the previous document.';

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
    'layer name and each new point''s id, name, and coordinates in input order. ' +
    'Points have no artwork color; use strokes or fills on shapes.';

  UpdatePointsDescription =
    'Moves or renames points on one layer by id. Each entry needs at least one of x, y or ' +
    'name; omitted values stay unchanged. Changes are applied in list order. ' +
    CoordinateHint + ' All or nothing, one undo step. Returns the layer and the updated points with coordinates.';

  DeletePointsDescription =
    'Deletes the listed points and cascades to affected geometry using the editor''s ' +
    'Delete Selection behavior. This can remove areas that use a deleted point only for their fill gradient. ' +
    'Ask the user ' +
    'before deleting geometry they have not requested to delete. All or nothing, one undo step. ' +
    'Returns the layer, deleted point, segment, and area IDs, and IDs of surviving shapes whose fill gradients were cleared.';

  CopyPointsDescription =
    'Copies the selected points at their original positions. Copies segments and areas only ' +
    'when all their required points are selected. Defaults to copying within the same layer. ' +
    'Names that are already taken in the destination are generated. All or nothing, one undo ' +
    'step. Returns the destination layer, new points in input order, and separately the copied segments and areas.';

  MirrorPointsDescription =
    'Creates copies of the listed points on the same layer, without copying segments or areas. ' +
    'Pass either center for point reflection, or axis_start and axis_end for axis reflection. ' +
    CoordinateHint + ' Like the editor, reflected points outside the canvas are clamped. ' +
    'All or nothing, one undo step. Returns the layer and the new points with their actual coordinates in input order.';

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

  ColorFormatHint =
    'Use #RRGGBBAA: red, green, blue, then alpha (two hex digits each). ' +
    'Alpha FF is fully opaque; 00 is fully transparent. ' +
    'Opaque yellow is #FFFF00FF; opaque blue is #0000FFFF.';
  GradientStopsHint =
    'Gradient stops must start at 0, end at 100, and increase strictly. ';
  SegmentGeometryHint =
    'Geometry uses existing point IDs on the target layer. For a circle, point_a is the center ' +
    'and point_b is a point on the circumference. An arc passes through control_point; a Bezier ' +
    'uses control_point and control_point_2 in start-to-end order. ';
  SegmentStyleHint =
    'Stroke width and wave amplitude are in pixels at the current image size, ' +
    'gradient offsets are percent and wave phase is in degrees. ' + ColorFormatHint + ' ' +
    'An active stroke gradient overrides stroke.color. Pass gradient: [] to use the solid color. ' +
    GradientStopsHint + 'For circles, omit stroke.start_cap, ' +
    'stroke.end_cap, wave.hard_start, and wave.hard_end entirely, even when a wave-end flag is false. ';
  SegmentBatchHint =
    'Defaults to the active layer. Returns segment IDs, names, geometry, and applied stroke and wave in input order. ' +
    'All or nothing, one undo step.';
  AddSegmentsDescription =
    'Adds lines, arcs, circles, or Bezier curves. Default stroke: 2 px, #234B78FF, round caps. ' +
    'To color the inside of a circle, call set_fills with its returned ID. ' +
    SegmentGeometryHint + SegmentStyleHint + SegmentBatchHint;
  UpdateSegmentsDescription =
    'Updates existing segments by ID. Omitted fields stay unchanged. If provided, geometry ' +
    'replaces the entire geometry, including its kind. Moving an endpoint can detach linked ' +
    'area edges, and changing away from a circle clears its fill, just as in the editor. ' +
    SegmentGeometryHint + SegmentStyleHint + SegmentBatchHint;

  SegmentIdSchema = '{"type":"integer","minimum":1}';
  ColorSchema = '{"type":"string","pattern":"^#[0-9a-fA-F]{8}$","description":"' +
    ColorFormatHint + '","examples":["#FFFF00FF","#0000FFFF"]}';
  GradientStopSchema =
    '{"type":"object","properties":{"percent":{"type":"integer","minimum":0,"maximum":100},' +
    '"color":' + ColorSchema + '},"required":["percent","color"],"additionalProperties":false}';
  SegmentCapSchema = '{"type":"string","enum":["round","flat","triangle"]}';
  SegmentGeometrySchema =
    '{"type":"object","properties":{"kind":{"type":"string","enum":["line","arc","circle","bezier"]},' +
    '"point_a":' + SegmentIdSchema + ',"point_b":' + SegmentIdSchema +
    ',"control_point":' + SegmentIdSchema + ',"control_point_2":' + SegmentIdSchema +
    '},"required":["kind","point_a","point_b"],"additionalProperties":false,' +
    '"oneOf":[{"properties":{"kind":{"enum":["line","circle"]}},' +
    '"not":{"anyOf":[{"required":["control_point"]},{"required":["control_point_2"]}]}},' +
    '{"properties":{"kind":{"const":"arc"}},"required":["control_point"],' +
    '"not":{"required":["control_point_2"]}},' +
    '{"properties":{"kind":{"const":"bezier"}},"required":["control_point","control_point_2"]}]}';
  SegmentStrokeSchema =
    '{"type":"object","minProperties":1,"properties":{"width_px":{"type":"number","minimum":0},' +
    '"color":' + ColorSchema + ',"start_cap":' + SegmentCapSchema + ',"end_cap":' + SegmentCapSchema +
    ',"gradient":{"type":"array","maxItems":101,"items":' + GradientStopSchema + '},' +
    '"gradient_offset":{"type":"number"}},"additionalProperties":false}';
  SegmentWaveSchema =
    '{"type":"object","minProperties":1,"properties":{"amplitude_px":{"type":"number","minimum":0},' +
    '"cycles":{"type":"integer","minimum":1,"maximum":%d},"phase":{"type":"number","minimum":-360,"maximum":360},' +
    '"hard_start":{"type":"boolean"},"hard_end":{"type":"boolean"}},"additionalProperties":false}';
  SegmentBatchStart =
    '{"type":"object","properties":{"layer":' + LayerNameSchema +
    ',"segments":{"type":"array","minItems":1,"items":{"type":"object","properties":{';
  SegmentItemProperties =
    '"name":' + LayerNameSchema + ',"geometry":' + SegmentGeometrySchema +
    ',"stroke":' + SegmentStrokeSchema + ',"wave":' + SegmentWaveSchema + '}';
  CircleSegmentStyleConstraint =
    ',"if":{"required":["geometry"],"properties":{"geometry":{"properties":{"kind":{"const":"circle"}}}}},' +
    '"then":{"properties":{' +
    '"stroke":{"not":{"anyOf":[{"required":["start_cap"]},{"required":["end_cap"]}]}},' +
    '"wave":{"not":{"anyOf":[{"required":["hard_start"]},{"required":["hard_end"]}]}}}}';
  SegmentBatchEnd = ',"additionalProperties":false}}},"required":["segments"],"additionalProperties":false}';
  AddSegmentsSchema = SegmentBatchStart + SegmentItemProperties + ',"required":["geometry"]' +
    CircleSegmentStyleConstraint + SegmentBatchEnd;
  UpdateSegmentsSchema =
    SegmentBatchStart + '"id":' + SegmentIdSchema + ',' + SegmentItemProperties +
    ',"required":["id"],"minProperties":2' + CircleSegmentStyleConstraint + SegmentBatchEnd;

  AreaBatchHint = 'Defaults to the active layer. All or nothing, one undo step.';
  AddAreasDescription =
    'Creates areas from a closed polygon (point_ids in contour order, without repeating ' +
    'the first point) or two curved/straight segments sharing both endpoints (at least ' +
    'one curved). With link_segments enabled on a polygon, only edges with one matching ' +
    'segment are linked. Optional cutout_ids links existing areas or circles on the same layer as live cutouts. ' +
    'The initial fill is translucent blue (#509BE1A0). To change it, call set_fills with the returned area ID. ' +
    'Returns area IDs, names, and applied fills in input order; use get_document for full contours. ' + AreaBatchHint;
  UpdateAreasDescription =
    'Renames areas or applies ordered contour operations by area ID. Inserting and removing ' +
    'points requires a straight contour with distinct points; replacing a point can detach ' +
    'linked edges. cutout_ids replaces the live cutout list (empty clears it). ' +
    'Cutouts are same-layer areas without cutouts of their own or circles; their fills are hidden, not their strokes. ' +
    'Returns area IDs, names, and applied fills in input order; use get_document for full contours. ' + AreaBatchHint;
  SetFillsDescription =
    'Sets fills on areas or circle segments by their returned object IDs, not point IDs. ' +
    'For solid fills and gradient stops: ' +
    ColorFormatHint + ' ' +
    'Linear and radial gradients require two distinct point IDs on the target layer ' +
    '(center and radius point for radial). Edge-distance gradients require a width in ' +
    'pixels at the current image size. ' + GradientStopsHint +
    'A new gradient defaults to zero offset; omit kind to change only the percent offset ' +
    'of an existing gradient. Returns each object ID, name, and its applied fill (kind and color or gradient). ' +
    AreaBatchHint;

  AreaBatchStart =
    '{"type":"object","properties":{"layer":' + LayerNameSchema +
    ',"areas":{"type":"array","minItems":1,"items":{"type":"object","properties":{';
  AreaBatchEnd = ',"additionalProperties":false}}},"required":["areas"],"additionalProperties":false}';
  CutoutIdsSchema = ',"cutout_ids":{"type":"array","uniqueItems":true,"items":' +
    SegmentIdSchema + '}';
  AddAreasSchema =
    AreaBatchStart + '"name":' + LayerNameSchema + ',"point_ids":{"type":"array","minItems":3,' +
    '"uniqueItems":true,"items":' + SegmentIdSchema + '},"segment_ids":{"type":"array","minItems":2,' +
    '"maxItems":2,"uniqueItems":true,"items":' + SegmentIdSchema + '},"link_segments":{"type":"boolean"}' +
    CutoutIdsSchema + '},' +
    '"dependentRequired":{"link_segments":["point_ids"]},' +
    '"oneOf":[{"required":["point_ids"]},{"required":["segment_ids"]}]' + AreaBatchEnd;
  ContourOperationSchema =
    '{"type":"object","properties":{"op":{"enum":["insert","remove","replace","reverse"]},' +
    '"after_id":' + SegmentIdSchema + ',"point_id":' + SegmentIdSchema +
    ',"new_point_id":' + SegmentIdSchema + '},"required":["op"],"additionalProperties":false,' +
    '"oneOf":[{"properties":{"op":{"const":"insert"}},"required":["after_id","new_point_id"],"maxProperties":3},' +
    '{"properties":{"op":{"const":"remove"}},"required":["point_id"],"maxProperties":2},' +
    '{"properties":{"op":{"const":"replace"}},"required":["point_id","new_point_id"],"maxProperties":3},' +
    '{"properties":{"op":{"const":"reverse"}},"maxProperties":1}]}';
  UpdateAreasSchema =
    AreaBatchStart + '"id":' + SegmentIdSchema + ',"name":' + LayerNameSchema +
    ',"contour":{"type":"array","minItems":1,"items":' + ContourOperationSchema +
    '}' + CutoutIdsSchema + '},"required":["id"],"minProperties":2' + AreaBatchEnd;
  SetFillsSchema =
    '{"type":"object","properties":{"layer":' + LayerNameSchema +
    ',"fills":{"type":"array","minItems":1,"items":{"type":"object","properties":{' +
    '"id":' + SegmentIdSchema + ',"kind":{"enum":["solid","linear","radial","edge"]},' +
    '"color":' + ColorSchema + ',"gradient":{"type":"array","minItems":2,"maxItems":101,"items":' +
    GradientStopSchema + '},"start_point":' + SegmentIdSchema + ',"end_point":' + SegmentIdSchema +
    ',"edge_width_px":{"type":"number","exclusiveMinimum":0},"gradient_offset":{"type":"number"}},' +
    '"required":["id"],"additionalProperties":false,"oneOf":[' +
    '{"properties":{"kind":{"const":"solid"}},"required":["kind","color"],"maxProperties":3},' +
    '{"properties":{"kind":{"enum":["linear","radial"]}},"required":["kind","gradient","start_point","end_point"],' +
    '"not":{"anyOf":[{"required":["color"]},{"required":["edge_width_px"]}]}},' +
    '{"properties":{"kind":{"const":"edge"}},"required":["kind","gradient","edge_width_px"],' +
    '"not":{"anyOf":[{"required":["color"]},{"required":["start_point"]},{"required":["end_point"]}]}},' +
    '{"required":["gradient_offset"],"maxProperties":2}]} }},"required":["fills"],"additionalProperties":false}';

  ScaleDrawingDescription =
    'Scales all layers about the canvas center by a positive factor (1 leaves the drawing unchanged). ' +
    'Scales positions, stroke widths and wave amplitudes. Points outside the canvas are clamped. ' +
    'Leaves the image size unchanged. Returns changed and scale_factor. A change is one undo step.';
  RotateDrawingDescription =
    'Rotates all layers about the canvas center in degrees, counterclockwise for positive angles. ' +
    'Set fit_all_angles to shrink before rotating so the visible drawing fits at every angle, ' +
    'even with degrees set to 0. Points outside the canvas are clamped. Leaves image size unchanged. ' +
    'Returns changed and scale_factor. A change is one undo step.';
  ScaleDrawingSchema =
    '{"type":"object","properties":{"factor":{"type":"number","exclusiveMinimum":0}},' +
    '"required":["factor"],"additionalProperties":false}';
  RotateDrawingSchema =
    '{"type":"object","properties":{"degrees":{"type":"number"},"fit_all_angles":{"type":"boolean","default":false}},' +
    '"required":["degrees"],"additionalProperties":false}';

  SetAnimationDescription =
    'Replaces the animation draft, without changing the drawing. Use 0 sheet columns for automatic layout. ' +
    'Keyframes use Animation Editor targets (such as Rotation or Wheels.Segment 1.StrokeGradientOffset) ' +
    'and values as text (such as "90" or "True"). For color values: ' + ColorFormatHint + ' ' +
    'An empty list removes the keys. ' +
    'For point X and Y, use "model" to key the coordinate from the source drawing. ' +
    'Frames are one-based; frame_count + 1 may be an end key but is not exported. ' +
    'An invalid draft is rejected. Updates the Animation Editor if open. ' +
    'Returns changed; a change is one undo step.';
  SetAnimationSchema =
    '{"type":"object","properties":{"frame_count":{"type":"integer","minimum":1,"maximum":%0:d},' +
    '"sheet_columns":{"type":"integer","minimum":0,"maximum":%0:d},' +
    '"keyframes":{"type":"array","items":{"type":"object","properties":{' +
    '"target":{"type":"string","minLength":1},"frame":{"type":"integer","minimum":1,"maximum":%1:d},' +
    '"value":{"type":"string","minLength":1}},"required":["target","frame","value"],"additionalProperties":false}}},' +
    '"required":["frame_count","sheet_columns","keyframes"],"additionalProperties":false}';
  ExportSpriteSheetDescription =
    'Renders the current animation draft to one transparent PNG MCP image block in frame order, ' +
    'left to right then down, at the document image size. Does not change the document or write a file.';

Var
  mcp: TMCPServer = Nil;
  Tools: TGfxMcpTools = Nil;


Function TextResult(Const aText: String; aSuccessfully: Boolean = True): TMCPToolCallbackResult;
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

Function ErrorResult(Const aMessage: String): TMCPToolCallbackResult;
Begin
  Result := TextResult(aMessage, False);
End;

Function JSONResult(Const aText: String): TMCPToolCallbackResult;
Var
  Data: TJSONObj;
Begin
  Data := StringToJSONObject(aText, False);
  Try
    If Not (Data Is TJSONNode) Then
      Raise EGfxMcpError.Create('Internal error: expected a JSON result object.');
    Result := TextResult(aText);
    Result.structuredContent := Data;
    Data := Nil;
  Finally
    Data.Free;
  End;
End;

Function PNGResult(aPNG: TMemoryStream): TMCPToolCallbackResult;
Var
  PNGBytes: String;
  Item: TJSONNode;
Begin
  SetString(PNGBytes, PAnsiChar(aPNG.Memory), aPNG.Size);
  Item := TJSONNode.Create;
  Item.AddObj(TJSONValue.Create('type', 'image', True));
  Item.AddObj(TJSONValue.Create('data', EncodeStringBase64(PNGBytes), True));
  Item.AddObj(TJSONValue.Create('mimeType', 'image/png', True));
  Result.Content := TJSONArray.Create;
  Result.Content.AddObj(Item);
  Result.structuredContent := Nil;
  Result.Successfully := True;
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

Function NumberArgument(Const aNode: TJSONObj; Const aName: String): Double;
Var
  Settings: TFormatSettings;
Begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  Settings.ThousandSeparator := #0;
  If Not TryStrToFloat(ScalarText(aNode.FindPath(aName), aName, 'a number', False),
    Result, Settings) Then
    ArgumentError(aName, 'a number');
  GfxRequireFinite(Result, aName);
End;

Function CoordinateArgument(Const aNode: TJSONObj; Const aName: String): Double;
Begin
  Result := NumberArgument(aNode, aName);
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

Function ArrayArgument(Const aArguments: TJSONObj; Const aName: String;
  aAllowEmpty: Boolean = False): TJSONArray;
Var
  Value: TJSONObj;
Begin
  Value := aArguments.FindPath(aName);
  If aAllowEmpty Then Begin
    If Not (Value Is TJSONArray) Then ArgumentError(aName, 'an array');
  End
  Else If (Not (Value Is TJSONArray)) Or (TJSONArray(Value).ObjCount = 0) Then
    ArgumentError(aName, 'a non-empty array');
  Result := TJSONArray(Value);
End;

Procedure CheckObjectFields(Const aNode: TJSONObj; Const aName: String;
  Const aFields: Array Of String; aAllowEmpty: Boolean = False); forward;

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
      Answer.AddObj(TJSONValue.Create('active_layer', 'null', False))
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
  CheckObjectFields(aArguments, 'arguments', ['layers']);
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    CheckObjectFields(Item, Format('layers[%d]', [i]), ['name', 'index'], True);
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
  CheckObjectFields(aArguments, 'arguments', ['layers']);
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    CheckObjectFields(Item, Format('layers[%d]', [i]), ['layer', 'name', 'visible', 'antialiasing']);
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
  CheckObjectFields(aArguments, 'arguments', ['layers']);
  List := ArrayArgument(aArguments, 'layers');
  For i := 0 To List.ObjCount - 1 Do Begin
    If Not (List[i] Is TJSONTerminal) Or Not TJSONTerminal(List[i]).IsString Then
      ArgumentError(Format('layers[%d]', [i]), 'a layer name');
    aDocument.DeleteLayer(LayerIndexByName(aDocument, TJSONTerminal(List[i]).Value));
  End;
  Result := LayerStateText(aDocument);
End;

Function ObjectId(Const aText, aName: String): TGfxId;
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
    Result[i] := ObjectId(TJSONTerminal(List[i]).Value, Field);
    CheckUniquePointId(Result, i);
    aLayer.RequirePoint(Result[i]);
  End;
End;

Function AddResultArray(aResult: TJSONNode; Const aName: String): TJSONArray;
Begin
  Result := TJSONArray.Create;
  aResult.AddObj(TJSONNodeObj.Create(aName, Result));
End;

Function AddObjectResult(aList: TJSONArray; aObject: TGfxObject): TJSONNode;
Begin
  Result := TJSONNode.Create;
  aList.AddObj(Result);
  Result.AddObj(TJSONValue.Create('id', IntToStr(aObject.Id), False));
  Result.AddObj(TJSONValue.Create('name', aObject.Name, True));
End;

Procedure AddResultNumber(aResult: TJSONNode; Const aName: String; aValue: Double);
Var
  Settings: TFormatSettings;
Begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator := '.';
  aResult.AddObj(TJSONValue.Create(aName, FloatToStrF(aValue, ffGeneral, 17, 0, Settings), False));
End;

Procedure AddPointResult(aList: TJSONArray; aPoint: TGfxPoint);
Var
  Item: TJSONNode;
Begin
  Item := AddObjectResult(aList, aPoint);
  AddResultNumber(Item, 'x', aPoint.Position.X);
  AddResultNumber(Item, 'y', aPoint.Position.Y);
End;

Function PointsText(aLayer: TGfxLayer; Const aIds: TGfxIdArray;
  aFirstCopiedId: TGfxId = GfxNoId): String;
Var
  List: TJSONArray;
  Answer: TJSONNode;
  Id: TGfxId;
  I: Integer;
Begin
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', aLayer.Name, True));
    List := AddResultArray(Answer, 'points');
    For Id In aIds Do AddPointResult(List, aLayer.RequirePoint(Id));
    If aFirstCopiedId <> GfxNoId Then Begin
      List := AddResultArray(Answer, 'segments');
      For I := 0 To aLayer.SegmentCount - 1 Do
        If aLayer.Segments[I].Id >= aFirstCopiedId Then AddObjectResult(List, aLayer.Segments[I]);
      List := AddResultArray(Answer, 'areas');
      For I := 0 To aLayer.AreaCount - 1 Do
        If aLayer.Areas[I].Id >= aFirstCopiedId Then AddObjectResult(List, aLayer.Areas[I]);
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
  CheckObjectFields(aArguments, 'arguments', ['layer', 'points']);
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, 'points');
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
    Created := TJSONArray.Create;
    Answer.AddObj(TJSONNodeObj.Create('points', Created));
    For i := 0 To List.ObjCount - 1 Do Begin
      Try
        CheckObjectFields(List[i], 'point', ['x', 'y', 'name']);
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
  CheckObjectFields(aArguments, 'arguments', ['layer', 'points']);
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, 'points');
  Ids := Nil;
  SetLength(Ids, List.ObjCount);
  For i := 0 To List.ObjCount - 1 Do Begin
    Item := List[i];
    CheckObjectFields(Item, Format('points[%d]', [i]), ['id', 'name', 'x', 'y']);
    Ids[i] := ObjectId(ScalarText(Item.FindPath('id'), 'id', 'a positive integer', False), 'id');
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
Type
  TPreviousShape = Record
    Id: TGfxId;
    HadGradient: Boolean;
  End;
Var
  Layer: TGfxLayer;
  Answer: TJSONNode;
  Segments, Areas, Points, Cleared: TJSONArray;
  Previous: Array Of TPreviousShape;
  Ids: TGfxIdArray;
  Id: TGfxId;
  I, SegmentCount: Integer;

  Procedure Remember(aIndex: Integer; aShape: TGfxFillObject);
  Begin
    Previous[aIndex].Id := aShape.Id;
    Previous[aIndex].HadGradient := aShape.FillKind <> gfkSolid;
  End;

  Procedure AddEffects(Const aPrevious: TPreviousShape; aDeleted: TJSONArray);
  Var
    Current: TGfxObject;
  Begin
    Current := Layer.FindObject(aPrevious.Id);
    If Current = Nil Then
      aDeleted.AddObj(TJSONTerminal.Create(IntToStr(aPrevious.Id)))
    Else If aPrevious.HadGradient And
      (TGfxFillObject(Current).FillKind = gfkSolid) Then
      Cleared.AddObj(TJSONTerminal.Create(IntToStr(aPrevious.Id)));
  End;

Begin
  CheckObjectFields(aArguments, 'arguments', ['layer', 'point_ids']);
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  SegmentCount := Layer.SegmentCount;
  Previous := Nil;
  SetLength(Previous, SegmentCount + Layer.AreaCount);
  For I := 0 To SegmentCount - 1 Do Remember(I, Layer.Segments[I]);
  For I := 0 To Layer.AreaCount - 1 Do Remember(SegmentCount + I, Layer.Areas[I]);
  Layer.DeleteSelection(Ids);
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
    Points := AddResultArray(Answer, 'deleted_point_ids');
    For Id In Ids Do Points.AddObj(TJSONTerminal.Create(IntToStr(Id)));
    Segments := AddResultArray(Answer, 'deleted_segment_ids');
    Areas := AddResultArray(Answer, 'deleted_area_ids');
    Cleared := AddResultArray(Answer, 'cleared_fill_gradient_ids');
    For I := 0 To SegmentCount - 1 Do AddEffects(Previous[I], Segments);
    For I := SegmentCount To High(Previous) Do AddEffects(Previous[I], Areas);
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function CopyPointsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer, Destination, ClipboardLayer: TGfxLayer;
  Value: TJSONObj;
  Ids, Copied: TGfxIdArray;
  FirstCopiedId: TGfxId;
  ClipboardDocument: TGfxDocument;
Begin
  CheckObjectFields(aArguments, 'arguments', ['layer', 'point_ids', 'destination_layer']);
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  Destination := Layer;
  Value := aArguments.FindPath('destination_layer');
  If Value <> Nil Then
    Destination := LayerByName(aDocument, ScalarText(Value, 'destination_layer', 'a string', True));
  FirstCopiedId := aDocument.NextId;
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
  Result := PointsText(Destination, Copied, FirstCopiedId);
End;

Function MirrorPointsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Var
  Layer: TGfxLayer;
  Ids, Copied: TGfxIdArray;
  Center, AxisStart, AxisEnd: TJSONObj;
Begin
  CheckObjectFields(aArguments, 'arguments', ['layer', 'point_ids', 'center', 'axis_start', 'axis_end']);
  Layer := TargetLayer(aDocument, aArguments);
  Ids := PointIds(aArguments, Layer);
  Center := aArguments.FindPath('center');
  AxisStart := aArguments.FindPath('axis_start');
  AxisEnd := aArguments.FindPath('axis_end');
  If (Center Is TJSONNode) And (AxisStart = Nil) And (AxisEnd = Nil) Then Begin
    CheckObjectFields(Center, 'center', ['x', 'y']);
    Copied := Layer.ReflectPoints(Ids, PointPosition(Center));
  End
  Else If (Center = Nil) And (AxisStart Is TJSONNode) And (AxisEnd Is TJSONNode) Then Begin
    CheckObjectFields(AxisStart, 'axis_start', ['x', 'y']);
    CheckObjectFields(AxisEnd, 'axis_end', ['x', 'y']);
    Copied := Layer.ReflectPoints(Ids, PointPosition(AxisStart), PointPosition(AxisEnd));
  End
  Else
    Raise EGfxMcpError.Create('Pass either a "center" position or both "axis_start" and "axis_end" positions.');
  Result := PointsText(Layer, Copied);
End;

{ TGfxMcpTools }

Procedure CheckObjectFields(Const aNode: TJSONObj; Const aName: String;
  Const aFields: Array Of String; aAllowEmpty: Boolean);
Var
  Field, Allowed: String;
  Item: TJSONObj;
  I, J: Integer;
  Known: Boolean;
Begin
  If Not (aNode Is TJSONNode) Then ArgumentError(aName, 'an object');
  If (TJSONNode(aNode).ObjCount = 0) And Not aAllowEmpty Then
    ArgumentError(aName, 'a non-empty object');
  For I := 0 To TJSONNode(aNode).ObjCount - 1 Do Begin
    Item := TJSONNode(aNode).Obj[I];
    If Item Is TJSONValue Then Field := TJSONValue(Item).Name
    Else If Item Is TJSONNodeObj Then Field := TJSONNodeObj(Item).Name
    Else ArgumentError(aName, 'an object with named fields');
    Known := False;
    For Allowed In aFields Do
      If Field = Allowed Then Begin
        Known := True;
        Break;
      End;
    If Not Known Then
      Raise EGfxMcpError.CreateFmt('Unknown field "%s" in "%s".', [Field, aName]);
    For J := 0 To I - 1 Do Begin
      Item := TJSONNode(aNode).Obj[J];
      If ((Item Is TJSONValue) And (TJSONValue(Item).Name = Field)) Or
        ((Item Is TJSONNodeObj) And (TJSONNodeObj(Item).Name = Field)) Then
        Raise EGfxMcpError.CreateFmt('Repeated field "%s" in "%s".', [Field, aName]);
    End;
  End;
End;

Function IdArgument(Const aNode: TJSONObj; Const aName: String): TGfxId;
Begin
  Result := ObjectId(ScalarText(aNode.FindPath(aName), aName, 'a positive integer', False), aName);
End;

Function IntegerArgument(Const aNode: TJSONObj; Const aName: String;
  aMin, aMax: Integer): Integer;
Var
  Expected: String;
Begin
  Expected := Format('an integer from %d to %d', [aMin, aMax]);
  If Not TryStrToInt(ScalarText(aNode.FindPath(aName), aName, Expected, False), Result)
    Or (Result < aMin) Or (Result > aMax) Then
    ArgumentError(aName, Expected);
End;

Function ChoiceArgument(Const aNode: TJSONObj; Const aName: String;
  Const aChoices: Array Of String): Integer;
Var
  Value: String;
  I: Integer;
Begin
  Value := ScalarText(aNode.FindPath(aName), aName, 'a string', True);
  For I := Low(aChoices) To High(aChoices) Do
    If Value = aChoices[I] Then Exit(I);
  Raise EGfxMcpError.CreateFmt('Unknown value "%s" for "%s".', [Value, aName]);
End;

Function ColorArgument(Const aNode: TJSONObj; Const aName: String): TGfxColor;
Const
  Expected = 'a #RRGGBBAA color';
Begin
  If Not TryGfxHexColor(ScalarText(aNode.FindPath(aName), aName, Expected, True), Result) Then
    ArgumentError(aName, Expected);
End;

Function GradientArgument(Const aValue: TJSONObj): TGfxGradient;
Var
  Stops: TJSONArray;
  Stop: TJSONObj;
  I: Integer;
Begin
  If Not (aValue Is TJSONArray) Then ArgumentError('gradient', 'an array of color stops');
  Stops := TJSONArray(aValue);
  If Stops.ObjCount > 101 Then ArgumentError('gradient', 'at most 101 color stops');
  Result := Nil;
  SetLength(Result, Stops.ObjCount);
  For I := 0 To High(Result) Do Begin
    Stop := Stops[I];
    CheckObjectFields(Stop, 'gradient stop', ['percent', 'color']);
    Result[I].Percent := IntegerArgument(Stop, 'percent', 0, 100);
    Result[I].Color := ColorArgument(Stop, 'color');
  End;
End;

Procedure ReadSegmentGeometry(Const aNode: TJSONObj; Out aKind: TGfxSegmentKind;
  Out aPointA, aPointB, aControl, aControl2: TGfxId);
Begin
  CheckObjectFields(aNode, 'geometry', ['kind', 'point_a', 'point_b', 'control_point', 'control_point_2']);
  aKind := TGfxSegmentKind(ChoiceArgument(aNode, 'kind', SegmentKeys));
  aPointA := IdArgument(aNode, 'point_a');
  aPointB := IdArgument(aNode, 'point_b');
  aControl := GfxNoId;
  aControl2 := GfxNoId;
  If aKind In [gskArc, gskBezier] Then
    aControl := IdArgument(aNode, 'control_point')
  Else If aNode.FindPath('control_point') <> Nil Then
    Raise EGfxMcpError.Create('Only an arc or Bezier segment has a control point.');
  If aKind = gskBezier Then
    aControl2 := IdArgument(aNode, 'control_point_2')
  Else If aNode.FindPath('control_point_2') <> Nil Then
    Raise EGfxMcpError.Create('Only a Bezier segment has a second control point.');
End;

Procedure UpdateSegmentStroke(aSegment: TGfxSegment; Const aNode: TJSONObj; aSize: Integer);
Var
  Stroke: TGfxStroke;
  Field: TJSONObj;
  Width, Offset: Double;
Begin
  CheckObjectFields(aNode, 'stroke', ['width_px', 'color', 'start_cap', 'end_cap', 'gradient', 'gradient_offset']);
  Stroke := aSegment.Stroke;
  If aNode.FindPath('width_px') <> Nil Then Begin
    Width := NumberArgument(aNode, 'width_px');
    If Width < 0 Then ArgumentError('width_px', 'a nonnegative number');
    Stroke.Width := Width / aSize;
  End;
  If aNode.FindPath('color') <> Nil Then Stroke.Color := ColorArgument(aNode, 'color');
  aSegment.Stroke := Stroke;
  If (aSegment.Kind = gskCircle) And
    ((aNode.FindPath('start_cap') <> Nil) Or (aNode.FindPath('end_cap') <> Nil)) Then
    Raise EGfxMcpError.Create('A circle has no stroke caps.');
  If aNode.FindPath('start_cap') <> Nil Then
    aSegment.StartCap := TGfxCapKind(ChoiceArgument(aNode, 'start_cap', CapKeys));
  If aNode.FindPath('end_cap') <> Nil Then
    aSegment.EndCap := TGfxCapKind(ChoiceArgument(aNode, 'end_cap', CapKeys));
  Field := aNode.FindPath('gradient');
  If Field <> Nil Then aSegment.StrokeGradient := GradientArgument(Field);
  If aNode.FindPath('gradient_offset') <> Nil Then Begin
    Offset := NumberArgument(aNode, 'gradient_offset');
    If (Offset <> 0) And Not aSegment.HasGradientStroke Then
      Raise EGfxMcpError.Create('A nonzero stroke gradient offset requires a gradient.');
    aSegment.StrokeGradientOffset := Offset;
  End;
End;

Procedure UpdateSegmentWave(aSegment: TGfxSegment; Const aNode: TJSONObj; aSize: Integer);
Var
  Wave: TGfxWave;
Begin
  CheckObjectFields(aNode, 'wave', ['amplitude_px', 'cycles', 'phase', 'hard_start', 'hard_end']);
  Wave := aSegment.Wave;
  If aNode.FindPath('amplitude_px') <> Nil Then Wave.Amplitude := NumberArgument(aNode, 'amplitude_px') / aSize;
  If aNode.FindPath('cycles') <> Nil Then Wave.Cycles := IntegerArgument(aNode, 'cycles', 1, GfxMaxWaveCycles);
  If aNode.FindPath('phase') <> Nil Then Wave.Phase := NumberArgument(aNode, 'phase');
  If (aSegment.Kind = gskCircle) And
    ((aNode.FindPath('hard_start') <> Nil) Or (aNode.FindPath('hard_end') <> Nil)) Then
    Raise EGfxMcpError.Create('A circle has no wave ends.');
  If aNode.FindPath('hard_start') <> Nil Then Wave.HardStart := FlagArgument(aNode, 'hard_start');
  If aNode.FindPath('hard_end') <> Nil Then Wave.HardEnd := FlagArgument(aNode, 'hard_end');
  aSegment.Wave := Wave;
End;

Procedure AddResultGradient(aNode: TJSONNode; Const aGradient: TGfxGradient);
Var
  List: TJSONArray;
  Stop: TGfxGradientStop;
  Item: TJSONNode;
Begin
  List := AddResultArray(aNode, 'gradient');
  For Stop In aGradient Do Begin
    Item := TJSONNode.Create;
    List.AddObj(Item);
    Item.AddObj(TJSONValue.Create('percent', IntToStr(Stop.Percent), False));
    Item.AddObj(TJSONValue.Create('color', GfxHexColor(Stop.Color), True));
  End;
End;

Procedure AddResultFlag(aNode: TJSONNode; Const aName: String; aValue: Boolean);
Begin
  aNode.AddObj(TJSONValue.Create(aName, LowerCase(BoolToStr(aValue, True)), False));
End;

Procedure AddSegmentResult(aList: TJSONArray; aSegment: TGfxSegment; aSize: Integer);
Var
  Item, Geometry, Stroke, Wave: TJSONNode;
Begin
  Item := AddObjectResult(aList, aSegment);
  Geometry := TJSONNode.Create;
  Item.AddObj(TJSONNodeObj.Create('geometry', Geometry));
  Geometry.AddObj(TJSONValue.Create('kind', SegmentKeys[aSegment.Kind], True));
  Geometry.AddObj(TJSONValue.Create('point_a', IntToStr(aSegment.PointAId), False));
  Geometry.AddObj(TJSONValue.Create('point_b', IntToStr(aSegment.PointBId), False));
  If aSegment.Kind In [gskArc, gskBezier] Then
    Geometry.AddObj(TJSONValue.Create('control_point', IntToStr(aSegment.ControlPointId), False));
  If aSegment.Kind = gskBezier Then
    Geometry.AddObj(TJSONValue.Create('control_point_2', IntToStr(aSegment.ControlPoint2Id), False));
  Stroke := TJSONNode.Create;
  Item.AddObj(TJSONNodeObj.Create('stroke', Stroke));
  AddResultNumber(Stroke, 'width_px', aSegment.Stroke.Width * aSize);
  Stroke.AddObj(TJSONValue.Create('color', GfxHexColor(aSegment.Stroke.Color), True));
  AddResultGradient(Stroke, aSegment.StrokeGradient);
  AddResultNumber(Stroke, 'gradient_offset', aSegment.StrokeGradientOffset);
  Wave := TJSONNode.Create;
  Item.AddObj(TJSONNodeObj.Create('wave', Wave));
  AddResultNumber(Wave, 'amplitude_px', aSegment.Wave.Amplitude * aSize);
  Wave.AddObj(TJSONValue.Create('cycles', IntToStr(aSegment.Wave.Cycles), False));
  AddResultNumber(Wave, 'phase', aSegment.Wave.Phase);
  If aSegment.Kind <> gskCircle Then Begin
    Stroke.AddObj(TJSONValue.Create('start_cap', CapKeys[aSegment.StartCap], True));
    Stroke.AddObj(TJSONValue.Create('end_cap', CapKeys[aSegment.EndCap], True));
    AddResultFlag(Wave, 'hard_start', aSegment.Wave.HardStart);
    AddResultFlag(Wave, 'hard_end', aSegment.Wave.HardEnd);
  End;
End;

Function EditSegments(aDocument: TGfxDocument; Const aArguments: TJSONObj; aAdd: Boolean): String;
Var
  Layer: TGfxLayer;
  Segment: TGfxSegment;
  List, Results: TJSONArray;
  Answer: TJSONNode;
  Item, Field: TJSONObj;
  I, J: Integer;
  Name: String;
  Kind: TGfxSegmentKind;
  Id, PointA, PointB, Control, Control2: TGfxId;
  Ids: TGfxIdArray;
  Stroke: TGfxStroke;
Begin
  CheckObjectFields(aArguments, 'arguments', ['layer', 'segments']);
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, 'segments');
  Ids := Nil;
  SetLength(Ids, List.ObjCount);
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
    Results := TJSONArray.Create;
    Answer.AddObj(TJSONNodeObj.Create('segments', Results));
    For I := 0 To List.ObjCount - 1 Do Begin
      Item := List[I];
      If aAdd Then
        CheckObjectFields(Item, 'segment', ['name', 'geometry', 'stroke', 'wave'])
      Else
        CheckObjectFields(Item, 'segment', ['id', 'name', 'geometry', 'stroke', 'wave']);
      Name := '';
      Field := Item.FindPath('name');
      If Field <> Nil Then Begin
        Name := ScalarText(Field, 'name', 'a non-empty string', True);
        If Trim(Name) = '' Then ArgumentError('name', 'a non-empty string');
      End;
      Field := Item.FindPath('geometry');
      If aAdd Then Begin
        ReadSegmentGeometry(Field, Kind, PointA, PointB, Control, Control2);
        Stroke.Width := 2 / aDocument.ImageSize;
        Stroke.Color := GfxColor(35, 75, 120, 255);
        Case Kind Of
          gskLine: Segment := Layer.AddLine(PointA, PointB, Stroke, Name);
          gskArc: Segment := Layer.AddArc(PointA, PointB, Control, Stroke, Name);
          gskCircle: Segment := Layer.AddCircle(PointA, PointB, Stroke, Name);
          gskBezier: Segment := Layer.AddBezier(PointA, PointB, Control, Control2, Stroke, Name);
        End;
      End
      Else Begin
        Id := IdArgument(Item, 'id');
        If TJSONNode(Item).ObjCount = 1 Then
          Raise EGfxMcpError.CreateFmt('Segment %d needs at least one change.', [Id]);
        For J := 0 To I - 1 Do
          If Ids[J] = Id Then Raise EGfxMcpError.CreateFmt('Segment id %d is repeated.', [Id]);
        Ids[I] := Id;
        Segment := Layer.RequireSegment(Id);
        If Name <> '' Then Segment.Name := Name;
        If Field <> Nil Then Begin
          ReadSegmentGeometry(Field, Kind, PointA, PointB, Control, Control2);
          Segment.SetGeometry(Kind, PointA, PointB, Control, Control2);
        End;
      End;
      Field := Item.FindPath('stroke');
      If Field <> Nil Then UpdateSegmentStroke(Segment, Field, aDocument.ImageSize);
      Field := Item.FindPath('wave');
      If Field <> Nil Then UpdateSegmentWave(Segment, Field, aDocument.ImageSize);
      AddSegmentResult(Results, Segment, aDocument.ImageSize);
    End;
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function AddSegmentsTo(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Begin
  Result := EditSegments(aDocument, aArguments, True);
End;

Function UpdateSegmentsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Begin
  Result := EditSegments(aDocument, aArguments, False);
End;

Procedure SetAreaCutouts(aArea: TGfxArea; Const aItem: TJSONObj);
Var
  List: TJSONArray;
  Ids: TGfxIdArray;
  I: Integer;
Begin
  If aItem.FindPath('cutout_ids') = Nil Then Exit;
  List := ArrayArgument(aItem, 'cutout_ids', True);
  Ids := Nil;
  SetLength(Ids, List.ObjCount);
  For I := 0 To High(Ids) Do Begin
    If Not (List[I] Is TJSONTerminal) Or TJSONTerminal(List[I]).IsString Then
      ArgumentError('cutout_ids item', 'a positive integer');
    Ids[I] := ObjectId(TJSONTerminal(List[I]).Value, 'cutout_ids item');
  End;
  aArea.SetCutouts(Ids);
End;

Function AddAreaItem(aLayer: TGfxLayer; Const aItem: TJSONObj): TGfxObject;
Var
  Boundary: TGfxBoundary;
  Points, Segments: TJSONObj;
  List: TJSONArray;
  Ids: TGfxIdArray;
  I: Integer;
  Name: String;
  Fill: TGfxFill;
Begin
  CheckObjectFields(aItem, 'area', ['name', 'point_ids', 'segment_ids', 'link_segments', 'cutout_ids']);
  Points := aItem.FindPath('point_ids');
  Segments := aItem.FindPath('segment_ids');
  If Assigned(Points) = Assigned(Segments) Then
    Raise EGfxMcpError.Create('An area needs either point_ids or segment_ids.');
  If Assigned(Points) Then
    List := ArrayArgument(aItem, 'point_ids')
  Else Begin
    If aItem.FindPath('link_segments') <> Nil Then
      Raise EGfxMcpError.Create('link_segments is only supported with point_ids.');
    List := ArrayArgument(aItem, 'segment_ids');
    If List.ObjCount <> 2 Then ArgumentError('segment_ids', 'an array of exactly two segment IDs');
  End;
  Ids := Nil;
  SetLength(Ids, List.ObjCount);
  For I := 0 To High(Ids) Do Begin
    If Not (List[I] Is TJSONTerminal) Or TJSONTerminal(List[I]).IsString Then
      ArgumentError('boundary ID', 'a positive integer');
    Ids[I] := ObjectId(TJSONTerminal(List[I]).Value, 'boundary ID');
  End;
  If Assigned(Points) Then
    Boundary := aLayer.PolygonBoundary(Ids, FlagArgument(aItem, 'link_segments'))
  Else
    Boundary := aLayer.TwoSegmentBoundary(Ids[0], Ids[1]);
  Name := '';
  If aItem.FindPath('name') <> Nil Then Begin
    Name := ScalarText(aItem.FindPath('name'), 'name', 'a non-empty string', True);
    If Trim(Name) = '' Then ArgumentError('name', 'a non-empty string');
  End;
  Fill.Color := GfxColor(80, 155, 225, 160);
  Result := aLayer.AddArea(Boundary, Fill, Name);
  SetAreaCutouts(TGfxArea(Result), aItem);
End;

Procedure ApplyContourOperation(aArea: TGfxArea; Const aOperation: TJSONObj);
Var
  Op: String;
Begin
  CheckObjectFields(aOperation, 'contour operation', ['op', 'after_id', 'point_id', 'new_point_id']);
  Op := ScalarText(aOperation.FindPath('op'), 'op', 'a string', True);
  Case Op Of
    'insert': Begin
        CheckObjectFields(aOperation, 'insert', ['op', 'after_id', 'new_point_id']);
        aArea.InsertPointAfter(IdArgument(aOperation, 'after_id'), IdArgument(aOperation, 'new_point_id'));
      End;
    'remove': Begin
        CheckObjectFields(aOperation, 'remove', ['op', 'point_id']);
        aArea.RemoveContourPoint(IdArgument(aOperation, 'point_id'));
      End;
    'replace': Begin
        CheckObjectFields(aOperation, 'replace', ['op', 'point_id', 'new_point_id']);
        aArea.ReplacePoint(IdArgument(aOperation, 'point_id'), IdArgument(aOperation, 'new_point_id'));
      End;
    'reverse': Begin
        CheckObjectFields(aOperation, 'reverse', ['op']);
        aArea.Reverse;
      End;
  Else
    Raise EGfxMcpError.CreateFmt('Unknown contour operation "%s".', [Op]);
  End;
End;

Function UpdateAreaItem(aLayer: TGfxLayer; Const aItem: TJSONObj): TGfxObject;
Var
  Area: TGfxArea;
  Id: TGfxId;
  Operations: TJSONArray;
  Name: String;
  I: Integer;
Begin
  CheckObjectFields(aItem, 'area', ['id', 'name', 'contour', 'cutout_ids']);
  Id := IdArgument(aItem, 'id');
  Result := aLayer.FindObject(Id);
  If Not (Result Is TGfxArea) Then
    Raise EGfxMcpError.CreateFmt('Area %d does not exist on layer "%s".', [Id, aLayer.Name]);
  Area := TGfxArea(Result);
  If TJSONNode(aItem).ObjCount = 1 Then
    Raise EGfxMcpError.CreateFmt('Area %d needs at least one change.', [Id]);
  If aItem.FindPath('name') <> Nil Then Begin
    Name := ScalarText(aItem.FindPath('name'), 'name', 'a non-empty string', True);
    If Trim(Name) = '' Then ArgumentError('name', 'a non-empty string');
    Area.Name := Name;
  End;
  If aItem.FindPath('contour') <> Nil Then Begin
    Operations := ArrayArgument(aItem, 'contour');
    For I := 0 To Operations.ObjCount - 1 Do
      ApplyContourOperation(Area, Operations[I]);
  End;
  SetAreaCutouts(Area, aItem);
End;

Function SetFillItem(aLayer: TGfxLayer; Const aItem: TJSONObj): TGfxObject;
Var
  Shape: TGfxFillObject;
  Fill: TGfxFill;
  Kind: TGfxFillKind;
  Id, StartId, EndId: TGfxId;
Begin
  CheckObjectFields(aItem, 'fill', ['id', 'kind', 'color', 'gradient', 'start_point',
    'end_point', 'edge_width_px', 'gradient_offset']);
  Id := IdArgument(aItem, 'id');
  Result := aLayer.FindObject(Id);
  If Not (Result Is TGfxFillObject) Or Not TGfxFillObject(Result).SupportsFill Then
    Raise EGfxMcpError.CreateFmt('Object %d on layer "%s" is not an area or circle segment.', [Id, aLayer.Name]);
  Shape := TGfxFillObject(Result);
  If aItem.FindPath('kind') = Nil Then Begin
    CheckObjectFields(aItem, 'offset change', ['id', 'gradient_offset']);
    If Shape.FillKind = gfkSolid Then
      Raise EGfxMcpError.Create('A gradient offset requires an existing gradient.');
    Shape.GradientOffset := NumberArgument(aItem, 'gradient_offset');
    Exit;
  End;
  Kind := TGfxFillKind(ChoiceArgument(aItem, 'kind', ['solid', 'linear', 'radial', 'edge']));
  If Kind = gfkSolid Then Begin
    CheckObjectFields(aItem, 'solid fill', ['id', 'kind', 'color']);
    Fill.Color := ColorArgument(aItem, 'color');
    Shape.ClearFillGradient;
    Shape.Fill := Fill;
    Exit;
  End;
  If Kind = gfkEdge Then Begin
    CheckObjectFields(aItem, 'edge fill', ['id', 'kind', 'gradient', 'edge_width_px', 'gradient_offset']);
    StartId := GfxNoId;
    EndId := GfxNoId;
  End
  Else Begin
    CheckObjectFields(aItem, 'axis fill', ['id', 'kind', 'gradient', 'start_point', 'end_point', 'gradient_offset']);
    StartId := IdArgument(aItem, 'start_point');
    EndId := IdArgument(aItem, 'end_point');
  End;
  Shape.SetGradientFill(Kind, StartId, EndId, GradientArgument(aItem.FindPath('gradient')));
  If Kind = gfkEdge Then
    Shape.EdgeWidth := NumberArgument(aItem, 'edge_width_px') / aLayer.Document.ImageSize;
  If aItem.FindPath('gradient_offset') <> Nil Then
    Shape.GradientOffset := NumberArgument(aItem, 'gradient_offset')
  Else
    Shape.GradientOffset := 0;
End;

Type
  TGfxAreaItemEdit = Function(aLayer: TGfxLayer; Const aItem: TJSONObj): TGfxObject;

Procedure AddFillResult(aList: TJSONArray; aShape: TGfxFillObject; aSize: Integer);
Const
  FillKinds: Array[TGfxFillKind] Of String = ('solid', 'linear', 'radial', 'edge');
Var
  Item, Fill: TJSONNode;
  Cutouts: TJSONArray;
  Id: TGfxId;
Begin
  Item := AddObjectResult(aList, aShape);
  If aShape Is TGfxArea Then Begin
    Item.AddObj(TJSONValue.Create('object_type', 'area', True));
    Cutouts := AddResultArray(Item, 'cutout_ids');
    For Id In TGfxArea(aShape).CutoutIds Do Cutouts.AddObj(TJSONTerminal.Create(IntToStr(Id)));
  End
  Else
    Item.AddObj(TJSONValue.Create('object_type', 'circle', True));
  Fill := TJSONNode.Create;
  Item.AddObj(TJSONNodeObj.Create('fill', Fill));
  Fill.AddObj(TJSONValue.Create('kind', FillKinds[aShape.FillKind], True));
  If aShape.FillKind = gfkSolid Then
    Fill.AddObj(TJSONValue.Create('color', GfxHexColor(aShape.Fill.Color), True))
  Else Begin
    AddResultGradient(Fill, aShape.FillGradient);
    AddResultNumber(Fill, 'gradient_offset', aShape.GradientOffset);
    If aShape.FillKind = gfkEdge Then
      AddResultNumber(Fill, 'edge_width_px', aShape.EdgeWidth * aSize)
    Else Begin
      Fill.AddObj(TJSONValue.Create('start_point', IntToStr(aShape.FillStartId), False));
      Fill.AddObj(TJSONValue.Create('end_point', IntToStr(aShape.FillEndId), False));
    End;
  End;
End;

Function EditAreaItems(aDocument: TGfxDocument; Const aArguments: TJSONObj;
  Const aListName: String; aEdit: TGfxAreaItemEdit): String;
Var
  Layer: TGfxLayer;
  List, Results: TJSONArray;
  Answer: TJSONNode;
  I: Integer;
  Objects: Array Of TGfxFillObject;
Begin
  CheckObjectFields(aArguments, 'arguments', ['layer', aListName]);
  Layer := TargetLayer(aDocument, aArguments);
  List := ArrayArgument(aArguments, aListName);
  Answer := TJSONNode.Create;
  Try
    Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
    Results := TJSONArray.Create;
    Answer.AddObj(TJSONNodeObj.Create(aListName, Results));
    Objects := Nil;
    SetLength(Objects, List.ObjCount);
    For I := 0 To High(Objects) Do
      Objects[I] := aEdit(Layer, List[I]) As TGfxFillObject;
    For I := 0 To High(Objects) Do
      AddFillResult(Results, Objects[I], aDocument.ImageSize);
    Result := Answer.ToString('', True);
  Finally
    Answer.Free;
  End;
End;

Function AddAreasTo(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Begin
  Result := EditAreaItems(aDocument, aArguments, 'areas', @AddAreaItem);
End;

Function UpdateAreasIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Begin
  Result := EditAreaItems(aDocument, aArguments, 'areas', @UpdateAreaItem);
End;

Function SetFillsIn(aDocument: TGfxDocument; Const aArguments: TJSONObj): String;
Begin
  Result := EditAreaItems(aDocument, aArguments, 'fills', @SetFillItem);
End;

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
  aServer.RegisterTool('get_selection', GetSelectionDescription,
    StringToJSONObject(NoArgumentsSchema, False), @GetSelection);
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
  aServer.RegisterTool('add_segments', AddSegmentsDescription,
    StringToJSONObject(Format(AddSegmentsSchema, [GfxMaxWaveCycles]), False), @AddSegments);
  aServer.RegisterTool('update_segments', UpdateSegmentsDescription,
    StringToJSONObject(Format(UpdateSegmentsSchema, [GfxMaxWaveCycles]), False), @UpdateSegments);
  aServer.RegisterTool('add_areas', AddAreasDescription,
    StringToJSONObject(AddAreasSchema, False), @AddAreas);
  aServer.RegisterTool('update_areas', UpdateAreasDescription,
    StringToJSONObject(UpdateAreasSchema, False), @UpdateAreas);
  aServer.RegisterTool('set_fills', SetFillsDescription,
    StringToJSONObject(SetFillsSchema, False), @SetFills);
  aServer.RegisterTool('scale_drawing', ScaleDrawingDescription,
    StringToJSONObject(ScaleDrawingSchema, False), @ScaleDrawing);
  aServer.RegisterTool('rotate_drawing', RotateDrawingDescription,
    StringToJSONObject(RotateDrawingSchema, False), @RotateDrawing);
  aServer.RegisterTool('set_animation', SetAnimationDescription,
    StringToJSONObject(Format(SetAnimationSchema, [GfxMaxAnimationFrames, GfxMaxAnimationFrames + 1]), False),
    @SetAnimation);
  aServer.RegisterTool('export_sprite_sheet', ExportSpriteSheetDescription,
    StringToJSONObject(NoArgumentsSchema, False), @ExportSpriteSheet);
End;

Function TGfxMcpTools.EditDocument(aEdit: TGfxMcpEdit; Const aArguments: TJSONObj): TMCPToolCallbackResult;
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
    Result := JSONResult(Answer);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.TransformDrawing(Const aArguments: TJSONObj; aRotate: Boolean): TMCPToolCallbackResult;
Var
  Candidate: TGfxDocument;
  Refusal: String;
  Factor, Degrees: Double;
  Fit, Changed: Boolean;
  Settings: TFormatSettings;
Begin
  Try
    Factor := 1;
    Degrees := 0;
    Fit := False;
    If aRotate Then Begin
      CheckObjectFields(aArguments, 'arguments', ['degrees', 'fit_all_angles']);
      Degrees := NumberArgument(aArguments, 'degrees');
      Fit := FlagArgument(aArguments, 'fit_all_angles');
    End
    Else Begin
      CheckObjectFields(aArguments, 'arguments', ['factor']);
      Factor := NumberArgument(aArguments, 'factor');
    End;
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    Candidate := fHost.CurrentDocument.Clone;
    Try
      If Fit Then Factor := GfxRotationFitScale(Candidate);
      Changed := Candidate.ScaleGeometry(Factor);
      If aRotate Then
        If Candidate.RotateGeometry(Degrees) Then Changed := True;
      If Changed Then fHost.ApplyDocumentEdit(Candidate);
    Finally
      Candidate.Free;
    End;
    Settings := DefaultFormatSettings;
    Settings.DecimalSeparator := '.';
    Result := JSONResult(Format('{"changed":%s,"scale_factor":%s}',
      [LowerCase(BoolToStr(Changed, True)), FloatToStr(Factor, Settings)]));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.GetDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Try
    RequireNoArguments(aArguments, 'get_document');
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.GetSelection(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Layer: TGfxLayer;
  Shape: TGfxObject;
  PointIds: TGfxIdArray;
  Id: TGfxId;
  Answer: TJSONNode;
  Points, Segments, Areas: TJSONArray;
Begin
  Try
    RequireNoArguments(aArguments, 'get_selection');
    fHost.CurrentSelection(Layer, Shape, PointIds);
    Answer := TJSONNode.Create;
    Try
      If Layer = Nil Then
        Answer.AddObj(TJSONValue.Create('layer', 'null', False))
      Else
        Answer.AddObj(TJSONValue.Create('layer', Layer.Name, True));
      Points := TJSONArray.Create;
      Answer.AddObj(TJSONNodeObj.Create('points', Points));
      Segments := TJSONArray.Create;
      Answer.AddObj(TJSONNodeObj.Create('segments', Segments));
      Areas := TJSONArray.Create;
      Answer.AddObj(TJSONNodeObj.Create('areas', Areas));
      If Layer <> Nil Then
        For Id In PointIds Do
          AddObjectResult(Points, Layer.RequirePoint(Id));
      If Shape Is TGfxSegment Then
        AddObjectResult(Segments, Shape)
      Else If Shape Is TGfxArea Then
        AddObjectResult(Areas, Shape);
      Result := TextResult(Answer.ToString('', True));
    Finally
      Answer.Free;
    End;
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.GetImage(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Document: TGfxDocument;
  PNG: TMemoryStream;
Begin
  Try
    RequireNoArguments(aArguments, 'get_image');
    Document := fHost.CurrentDocument;
    PNG := TMemoryStream.Create;
    Try
      WriteGfxPNG(PNG, Document.ImageSize, RenderGfxDocument(Document));
      Result := PNGResult(PNG);
    Finally
      PNG.Free;
    End;
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.SetAnimation(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Candidate: TGfxDocument;
  Draft, PreviousDraft: TGfxAnimationDraft;
  Keys: TJSONArray;
  Item: TJSONObj;
  Refusal: String;
  I: Integer;
  Changed: Boolean;
Begin
  Try
    CheckObjectFields(aArguments, 'arguments', ['frame_count', 'sheet_columns', 'keyframes']);
    Draft := Default(TGfxAnimationDraft);
    Draft.FrameCount := IntegerArgument(aArguments, 'frame_count', 1, GfxMaxAnimationFrames);
    Draft.SheetColumns := IntegerArgument(aArguments, 'sheet_columns', 0, GfxMaxAnimationFrames);
    Keys := ArrayArgument(aArguments, 'keyframes', True);
    SetLength(Draft.Keyframes, Keys.ObjCount);
    For I := 0 To Keys.ObjCount - 1 Do Begin
      Item := Keys.Obj[I];
      Try
        CheckObjectFields(Item, 'keyframe', ['target', 'frame', 'value']);
        Draft.Keyframes[I].Target := ScalarText(Item.FindPath('target'), 'target', 'a string', True);
        Draft.Keyframes[I].Frame := IntToStr(IntegerArgument(Item, 'frame', 1, Draft.FrameCount + 1));
        Draft.Keyframes[I].Value := ScalarText(Item.FindPath('value'), 'value', 'a string', True);
      Except
        On E: EGfxMcpError Do
          Raise EGfxMcpError.CreateFmt('Row %d: %s', [I + 1, E.Message]);
      End;
    End;
    If Not fHost.BeginAnimationChange(Refusal) Then Exit(ErrorResult(Refusal));
    Candidate := fHost.CurrentDocument.Clone;
    Try
      PreviousDraft := Candidate.AnimationDraft;
      Candidate.AnimationDraft := Draft;
      Draft := Candidate.AnimationDraft;
      TGfxAnimation.Create(Candidate, Draft).Free;
      Changed := Not SameAnimationDraft(PreviousDraft, Draft);
    Finally
      Candidate.Free;
    End;
    If Changed Then fHost.ApplyAnimationEdit(Draft);
    Result := JSONResult(Format('{"changed":%s}', [LowerCase(BoolToStr(Changed, True))]));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.ExportSpriteSheet(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Document: TGfxDocument;
  Draft: TGfxAnimationDraft;
  Animation: TGfxAnimation;
  PNG: TMemoryStream;
Begin
  Try
    RequireNoArguments(aArguments, 'export_sprite_sheet');
    Document := fHost.CurrentDocument;
    Draft := Document.AnimationDraft;
    If Draft.FrameCount = 0 Then
      Raise EGfxMcpError.Create('The document has no animation draft.');
    Animation := TGfxAnimation.Create(Document, Draft);
    Try
      PNG := TMemoryStream.Create;
      Try
        WriteGfxSpriteSheetPNG(PNG, Document.ImageSize, Draft.FrameCount,
          Draft.SheetColumns, @Animation.RenderFramePixels);
        Result := PNGResult(PNG);
      Finally
        PNG.Free;
      End;
    Finally
      Animation.Free;
    End;
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.SetImageSize(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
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
    Result := JSONResult(Format('{"imageSize":%d}', [Size]));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.NewDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Refusal: String;
  DiscardChanges: Boolean;
Begin
  Try
    CheckObjectFields(aArguments, 'arguments', ['discard_unsaved_changes'], True);
    DiscardChanges := FlagArgument(aArguments, 'discard_unsaved_changes');
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    If fHost.HasUnsavedChanges And Not DiscardChanges Then
      Exit(ErrorResult(Format(UnsavedChangesRefusal, ['new_document'])));
    fHost.NewDocument;
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.AddPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@AddPointsTo, aArguments);
End;

Function TGfxMcpTools.SaveDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Try
    RequireNoArguments(aArguments, 'save_document');
    Result := TextResult(fHost.CurrentDocument.ToJSON);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.OpenDocument(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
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

Function TGfxMcpTools.StepHistory(Const aArguments: TJSONObj; aRedo: Boolean): TMCPToolCallbackResult;
Var
  ToolName, Refusal: String;
Begin
  Try
    If aRedo Then
      ToolName := 'redo'
    Else
      ToolName := 'undo';
    RequireNoArguments(aArguments, ToolName);
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    If Not fHost.RestoreDocumentHistory(aRedo) Then
      Exit(ErrorResult('There is nothing to ' + ToolName + '.'));
    Result := TextResult(DocumentText(fHost.CurrentDocument));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.Undo(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := StepHistory(aArguments, False);
End;

Function TGfxMcpTools.Redo(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := StepHistory(aArguments, True);
End;

Function TGfxMcpTools.AddLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@AddLayersTo, aArguments);
End;

Function TGfxMcpTools.UpdateLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@UpdateLayersIn, aArguments);
End;

Function TGfxMcpTools.MoveLayer(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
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
    If FromIndex = ToIndex Then Exit(JSONResult(LayerStateText(Document)));
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    Candidate := Document.Clone;
    Try
      Candidate.MoveLayer(FromIndex, ToIndex);
      Answer := LayerStateText(Candidate);
      fHost.ApplyDocumentEdit(Candidate);
    Finally
      Candidate.Free;
    End;
    Result := JSONResult(Answer);
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.SetActiveLayer(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Refusal, Name: String;
  Document: TGfxDocument;
Begin
  Try
    CheckObjectFields(aArguments, 'arguments', ['layer']);
    If Not fHost.BeginDocumentChange(Refusal) Then Exit(ErrorResult(Refusal));
    Name := ScalarText(aArguments.FindPath('layer'), 'layer', 'a string', True);
    Document := fHost.CurrentDocument;
    fHost.SetActiveLayer(LayerIndexByName(Document, Name));
    Result := JSONResult(LayerStateText(Document));
  Except
    On E: Exception Do Result := ErrorResult(E.Message);
  End;
End;

Function TGfxMcpTools.DeleteLayers(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@DeleteLayersFrom, aArguments);
End;

Function TGfxMcpTools.UpdatePoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@UpdatePointsIn, aArguments);
End;

Function TGfxMcpTools.DeletePoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@DeletePointsFrom, aArguments);
End;

Function TGfxMcpTools.CopyPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@CopyPointsIn, aArguments);
End;

Function TGfxMcpTools.MirrorPoints(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@MirrorPointsIn, aArguments);
End;

Function TGfxMcpTools.AddSegments(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@AddSegmentsTo, aArguments);
End;

Function TGfxMcpTools.UpdateSegments(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@UpdateSegmentsIn, aArguments);
End;

Function TGfxMcpTools.AddAreas(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@AddAreasTo, aArguments);
End;

Function TGfxMcpTools.UpdateAreas(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@UpdateAreasIn, aArguments);
End;

Function TGfxMcpTools.SetFills(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := EditDocument(@SetFillsIn, aArguments);
End;

Function TGfxMcpTools.ScaleDrawing(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := TransformDrawing(aArguments, False);
End;

Function TGfxMcpTools.RotateDrawing(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
Begin
  Result := TransformDrawing(aArguments, True);
End;

Function InitiateAndStartMCPServer(Const aTCPConnection: TLTcp;
  Const aVersion: String; Const aHost: IGfxMcpHost; aPort: Word; Out aError: String): Boolean;
Var
  Info: TServerInfo;
Begin
  Result := False;
  aError := '';
  Try
    Tools := TGfxMcpTools.Create(aHost);
    mcp := TMCPServer.Create(aTCPConnection);
    mcp.AllowedOrigin := Format('http://%s:%d', [MCPInterface, aPort]);
    Tools.RegisterTools(mcp);

    info.Name := 'gfx_creator';
    info.Title := 'GFX Creator';
    info.Version := aVersion;
    info.Instructions := ServerInstructions;
    Result := mcp.Listen(aPort, info, MCPInterface);
    If Not Result Then
      aError := Format('Could not start the MCP server on %s:%d. Check whether the port is already in use.',
        [MCPInterface, aPort]);
  Finally
    If Not Result Then StopMCPServer;
  End;
End;

Procedure StopMCPServer;
Begin
  FreeAndNil(mcp);
  FreeAndNil(Tools);
End;

End.

