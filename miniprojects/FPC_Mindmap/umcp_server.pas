(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of FPC Mindmap                                           *)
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

Interface

Uses
  Classes, SysUtils, lNet, uJSON, umcp, ufpc_mindmap;

Type

  { TMindmapMCPServer }

  TMindmapMCPServer = Class
  private
    fTCP: TLTcp;
    fDB: TMindmapDB;
    fMCP: TMCPServer;
    fListeningPort: Word;
    fIsListening: Boolean;

    Procedure RegisterTools;

    Function GetStringArg(Const aArgs: TJSONObj; Const aName: String;
      Out aValue: String): Boolean;
    Function GetInt64Arg(Const aArgs: TJSONObj; Const aName: String;
      Out aValue: Int64): Boolean;
    Function GetBoolArg(Const aArgs: TJSONObj; Const aName: String;
      Out aValue: Boolean): Boolean;

    Function MakeTextContent(Const aText: String): TJSONArray;
    Function MakeErrorResult(Const aMessage: String): TMCPToolCallbackResult;
    Function FactToJSON(Const aFact: TFactRecord): TJSONNode;
    Function LinkToJSON(Const aLink: TFactLinkRecord): TJSONNode;

    Function HandleSearchFacts(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleGetFact(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleGetStats(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleAddFact(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleUpdateFact(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleMarkOutdated(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function HandleLinkFacts(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;

    Function GetBearerToken: String;
    Procedure SetBearerToken(Const aValue: String);
  public
    Property IsListening: Boolean read fIsListening;
    Property ListeningPort: Word read fListeningPort;
    Property BearerToken: String read GetBearerToken write SetBearerToken;

    Constructor Create(aTCPConnection: TLTcp; aDB: TMindmapDB);
    Destructor Destroy; override;

    Function Start(aPort: Word; Const aBearerToken: String;
      Const aInterface: String = '127.0.0.1'): Boolean;
    Procedure Stop;
  End;

Implementation

{ TMindmapMCPServer }

Constructor TMindmapMCPServer.Create(aTCPConnection: TLTcp; aDB: TMindmapDB);
Begin
  Inherited Create;
  fTCP := aTCPConnection;
  fDB := aDB;
  fListeningPort := 0;
  fIsListening := False;
  fMCP := TMCPServer.Create(fTCP);
  RegisterTools;
End;

Destructor TMindmapMCPServer.Destroy;
Begin
  Stop;
  FreeAndNil(fMCP);
  Inherited Destroy;
End;

Function TMindmapMCPServer.GetBearerToken: String;
Begin
  Result := fMCP.BearerToken;
End;

Procedure TMindmapMCPServer.SetBearerToken(Const aValue: String);
Begin
  fMCP.BearerToken := aValue;
End;

Procedure TMindmapMCPServer.RegisterTools;
Begin
  // Read tools (no auth required)
  fMCP.RegisterTool(
    'search_facts',
    'Search facts in the mindmap database by full-text query, keyword, kind, or creation date range.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "query": {"type": "string", "description": "Full-text search query across content, keywords, and source"},' +
    '    "keyword": {"type": "string", "description": "Filter by keyword"},' +
    '    "kind": {"type": "string", "enum": ["fact", "idea", "decision", "quote"], "description": "Filter by entry kind"},' +
    '    "created_from": {"type": "string", "description": "Lower creation date bound (ISO-8601, e.g. YYYY-MM-DD or YYYY-MM-DDTHH:MM:SSZ)"},' +
    '    "created_to": {"type": "string", "description": "Upper creation date bound (ISO-8601, e.g. YYYY-MM-DD or YYYY-MM-DDTHH:MM:SSZ)"},' +
    '    "include_outdated": {"type": "boolean", "description": "Include entries marked as outdated (default: false)"},' +
    '    "limit": {"type": "integer", "description": "Maximum number of results to return (default: 50)"}' +
    '  },' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleSearchFacts,
    False
    );

  fMCP.RegisterTool(
    'get_fact',
    'Retrieve a single fact by ID together with all its links in the mindmap graph.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "id": {"type": "integer", "description": "ID of the fact"}' +
    '  },' +
    '  "required": ["id"],' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleGetFact,
    False
    );

  fMCP.RegisterTool(
    'get_stats',
    'Return database statistics including total facts, links, counts per kind, and all existing keywords with usage counts.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {},' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleGetStats,
    False
    );

  // Write tools (Bearer token required)
  fMCP.RegisterTool(
    'add_fact',
    'Add a new fact, idea, decision, or quote to the mindmap database.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "content": {"type": "string", "description": "The fact or note text"},' +
    '    "kind": {"type": "string", "enum": ["fact", "idea", "decision", "quote"], "description": "Kind of entry (default: fact)"},' +
    '    "keywords": {"type": "string", "description": "Comma-separated keywords/topics"},' +
    '    "source": {"type": "string", "description": "Origin or reference (URL, book, person, context)"}' +
    '  },' +
    '  "required": ["content"],' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleAddFact,
    True
    );

  fMCP.RegisterTool(
    'update_fact',
    'Update an existing fact by ID. Omitted fields keep their current values.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "id": {"type": "integer", "description": "ID of the fact to update"},' +
    '    "content": {"type": "string", "description": "Updated fact text"},' +
    '    "kind": {"type": "string", "enum": ["fact", "idea", "decision", "quote"], "description": "Updated kind"},' +
    '    "keywords": {"type": "string", "description": "Updated comma-separated keywords"},' +
    '    "source": {"type": "string", "description": "Updated source"},' +
    '    "is_outdated": {"type": "boolean", "description": "Updated outdated flag"}' +
    '  },' +
    '  "required": ["id"],' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleUpdateFact,
    True
    );

  fMCP.RegisterTool(
    'mark_outdated',
    'Mark a fact as outdated (or restore it as current).',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "id": {"type": "integer", "description": "ID of the fact"},' +
    '    "is_outdated": {"type": "boolean", "description": "true to mark outdated, false to clear flag (default: true)"}' +
    '  },' +
    '  "required": ["id"],' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleMarkOutdated,
    True
    );

  fMCP.RegisterTool(
    'link_facts',
    'Create a directed link between two facts with an optional reason.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "id_1": {"type": "integer", "description": "Source fact ID"},' +
    '    "id_2": {"type": "integer", "description": "Target fact ID"},' +
    '    "reason": {"type": "string", "description": "Why these two facts are related"}' +
    '  },' +
    '  "required": ["id_1", "id_2"],' +
    '  "additionalProperties": false' +
    '}'
    ),
    @HandleLinkFacts,
    True
    );
End;

Function TMindmapMCPServer.Start(aPort: Word; Const aBearerToken: String;
  Const aInterface: String): Boolean;
Var
  Info: TServerInfo;
Begin
  fMCP.BearerToken := aBearerToken;
  If fIsListening And (fListeningPort = aPort) Then
    Exit(True);

  Stop;
  Info.Name := 'fpc-mindmap';
  Info.Title := 'FPC Mindmap Knowledge Base';
  Info.Version := '0.01';

  Result := fMCP.Listen(aPort, Info, aInterface);
  fIsListening := Result;
  If Result Then
    fListeningPort := aPort
  Else
    fListeningPort := 0;
End;

Procedure TMindmapMCPServer.Stop;
Begin
  If fIsListening And Assigned(fTCP) Then
    fTCP.Disconnect(True);
  fIsListening := False;
  fListeningPort := 0;
End;

Function TMindmapMCPServer.GetStringArg(Const aArgs: TJSONObj;
  Const aName: String; Out aValue: String): Boolean;
Var
  Obj: TJSONObj;
Begin
  Result := False;
  aValue := '';
  If Not Assigned(aArgs) Then Exit;
  Obj := aArgs.FindPath(aName);
  If Assigned(Obj) And (Obj Is TJSONValue) Then Begin
    aValue := TJSONValue(Obj).Value;
    Result := True;
  End;
End;

Function TMindmapMCPServer.GetInt64Arg(Const aArgs: TJSONObj;
  Const aName: String; Out aValue: Int64): Boolean;
Var
  S: String;
Begin
  Result := False;
  aValue := 0;
  If GetStringArg(aArgs, aName, S) Then
    Result := TryStrToInt64(Trim(S), aValue);
End;

Function TMindmapMCPServer.GetBoolArg(Const aArgs: TJSONObj;
  Const aName: String; Out aValue: Boolean): Boolean;
Var
  S: String;
Begin
  Result := False;
  aValue := False;
  If GetStringArg(aArgs, aName, S) Then Begin
    S := LowerCase(Trim(S));
    If (S = 'true') Or (S = '1') Then Begin
      aValue := True;
      Result := True;
    End
    Else If (S = 'false') Or (S = '0') Then Begin
      aValue := False;
      Result := True;
    End;
  End;
End;

Function TMindmapMCPServer.MakeTextContent(Const aText: String): TJSONArray;
Var
  Item: TJSONNode;
Begin
  Result := TJSONArray.Create;
  Item := TJSONNode.Create;
  Item.AddObj(TJSONValue.Create('type', 'text', True));
  Item.AddObj(TJSONValue.Create('text', aText, True));
  Result.AddObj(Item);
End;

Function TMindmapMCPServer.MakeErrorResult(Const aMessage: String): TMCPToolCallbackResult;
Begin
  Result.Successfully := False;
  Result.Content := MakeTextContent(aMessage);
  Result.structuredContent := Nil;
End;

Function TMindmapMCPServer.FactToJSON(Const aFact: TFactRecord): TJSONNode;
Begin
  Result := TJSONNode.Create;
  Result.AddObj(TJSONValue.Create('id', IntToStr(aFact.ID), False));
  Result.AddObj(TJSONValue.Create('uuid', aFact.UUID, True));
  Result.AddObj(TJSONValue.Create('created_at', aFact.CreatedAt, True));
  Result.AddObj(TJSONValue.Create('updated_at', aFact.UpdatedAt, True));
  Result.AddObj(TJSONValue.Create('kind', aFact.Kind, True));
  Result.AddObj(TJSONValue.Create('keywords', aFact.Keywords, True));
  Result.AddObj(TJSONValue.Create('source', aFact.Source, True));
  Result.AddObj(TJSONValue.Create('content', aFact.Content, True));
  If aFact.IsOutdated Then
    Result.AddObj(TJSONValue.Create('is_outdated', 'true', False))
  Else
    Result.AddObj(TJSONValue.Create('is_outdated', 'false', False));
End;

Function TMindmapMCPServer.LinkToJSON(Const aLink: TFactLinkRecord): TJSONNode;
Begin
  Result := TJSONNode.Create;
  Result.AddObj(TJSONValue.Create('id', IntToStr(aLink.ID), False));
  Result.AddObj(TJSONValue.Create('id_1', IntToStr(aLink.ID1), False));
  Result.AddObj(TJSONValue.Create('id_2', IntToStr(aLink.ID2), False));
  Result.AddObj(TJSONValue.Create('reason', aLink.Reason, True));
  Result.AddObj(TJSONValue.Create('created_at', aLink.CreatedAt, True));
End;

Function TMindmapMCPServer.HandleSearchFacts(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  QueryStr, KeywordStr, KindStr, CreatedFromStr, CreatedToStr: String;
  IncludeOutdated: Boolean;
  LimitVal: Int64;
  Facts: TFactArray;
  Root: TJSONNode;
  Arr: TJSONArray;
  I: Integer;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  GetStringArg(aArguments, 'query', QueryStr);
  GetStringArg(aArguments, 'keyword', KeywordStr);
  GetStringArg(aArguments, 'kind', KindStr);
  GetStringArg(aArguments, 'created_from', CreatedFromStr);
  GetStringArg(aArguments, 'created_to', CreatedToStr);
  If Not GetBoolArg(aArguments, 'include_outdated', IncludeOutdated) Then
    IncludeOutdated := False;
  If Not GetInt64Arg(aArguments, 'limit', LimitVal) Then
    LimitVal := 50;

  If Not fDB.SearchFacts(QueryStr, KeywordStr, KindStr, IncludeOutdated,
    Integer(LimitVal), Facts, CreatedFromStr, CreatedToStr) Then
    Exit(MakeErrorResult('Search failed: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONValue.Create('count', IntToStr(Length(Facts)), False));
  Arr := TJSONArray.Create;
  For I := 0 To High(Facts) Do
    Arr.AddObj(FactToJSON(Facts[I]));
  Root.AddObj(TJSONNodeObj.Create('facts', Arr));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleGetFact(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  FactID: Int64;
  Fact: TFactRecord;
  Links: TFactLinkArray;
  Root: TJSONNode;
  Arr: TJSONArray;
  I: Integer;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not GetInt64Arg(aArguments, 'id', FactID) Then
    Exit(MakeErrorResult('Missing or invalid integer parameter "id".'));

  If Not fDB.GetFactByID(FactID, Fact) Then Begin
    If fDB.LastError <> '' Then
      Exit(MakeErrorResult('Database error: ' + fDB.LastError))
    Else
      Exit(MakeErrorResult('Fact not found: ' + IntToStr(FactID)));
  End;

  If Not fDB.GetLinksForFact(FactID, Links) Then
    Exit(MakeErrorResult('Failed to load links: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONNodeObj.Create('fact', FactToJSON(Fact)));
  Arr := TJSONArray.Create;
  For I := 0 To High(Links) Do
    Arr.AddObj(LinkToJSON(Links[I]));
  Root.AddObj(TJSONNodeObj.Create('links', Arr));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleGetStats(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  Stats: TMindmapStats;
  Root, Item: TJSONNode;
  KindsArr, KeywordsArr: TJSONArray;
  I: Integer;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not fDB.GetStats(Stats) Then
    Exit(MakeErrorResult('Failed to read stats: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONValue.Create('total_facts', IntToStr(Stats.TotalFacts), False));
  Root.AddObj(TJSONValue.Create('outdated_facts', IntToStr(Stats.OutdatedFacts), False));
  Root.AddObj(TJSONValue.Create('total_links', IntToStr(Stats.TotalLinks), False));
  If Stats.HasFTS5 Then
    Root.AddObj(TJSONValue.Create('fts5_enabled', 'true', False))
  Else
    Root.AddObj(TJSONValue.Create('fts5_enabled', 'false', False));

  KindsArr := TJSONArray.Create;
  For I := 0 To High(Stats.Kinds) Do Begin
    Item := TJSONNode.Create;
    Item.AddObj(TJSONValue.Create('kind', Stats.Kinds[I].Name, True));
    Item.AddObj(TJSONValue.Create('count', IntToStr(Stats.Kinds[I].Count), False));
    KindsArr.AddObj(Item);
  End;
  Root.AddObj(TJSONNodeObj.Create('kinds', KindsArr));

  KeywordsArr := TJSONArray.Create;
  For I := 0 To High(Stats.Keywords) Do Begin
    Item := TJSONNode.Create;
    Item.AddObj(TJSONValue.Create('keyword', Stats.Keywords[I].Name, True));
    Item.AddObj(TJSONValue.Create('count', IntToStr(Stats.Keywords[I].Count), False));
    KeywordsArr.AddObj(Item);
  End;
  Root.AddObj(TJSONNodeObj.Create('keywords', KeywordsArr));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleAddFact(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  ContentStr, KindStr, KeywordsStr, SourceStr: String;
  NewID: Int64;
  Fact: TFactRecord;
  Root: TJSONNode;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not GetStringArg(aArguments, 'content', ContentStr) Or (Trim(ContentStr) = '') Then
    Exit(MakeErrorResult('Missing required parameter "content".'));

  If Not GetStringArg(aArguments, 'kind', KindStr) Then
    KindStr := 'fact';
  GetStringArg(aArguments, 'keywords', KeywordsStr);
  GetStringArg(aArguments, 'source', SourceStr);

  If Not fDB.AddFact(KindStr, KeywordsStr, SourceStr, ContentStr, NewID) Then
    Exit(MakeErrorResult('Failed to add fact: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONValue.Create('id', IntToStr(NewID), False));
  If fDB.GetFactByID(NewID, Fact) Then
    Root.AddObj(TJSONNodeObj.Create('fact', FactToJSON(Fact)));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleUpdateFact(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  FactID: Int64;
  Fact: TFactRecord;
  S: String;
  B: Boolean;
  Root: TJSONNode;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not GetInt64Arg(aArguments, 'id', FactID) Then
    Exit(MakeErrorResult('Missing or invalid integer parameter "id".'));

  If Not fDB.GetFactByID(FactID, Fact) Then
    Exit(MakeErrorResult('Fact not found: ' + IntToStr(FactID)));

  If GetStringArg(aArguments, 'content', S) Then Fact.Content := S;
  If GetStringArg(aArguments, 'kind', S) Then Fact.Kind := S;
  If GetStringArg(aArguments, 'keywords', S) Then Fact.Keywords := S;
  If GetStringArg(aArguments, 'source', S) Then Fact.Source := S;
  If GetBoolArg(aArguments, 'is_outdated', B) Then Fact.IsOutdated := B;

  If Not fDB.UpdateFact(FactID, Fact.Kind, Fact.Keywords, Fact.Source, Fact.Content, Fact.IsOutdated) Then
    Exit(MakeErrorResult('Failed to update fact: ' + fDB.LastError));

  Root := TJSONNode.Create;
  If fDB.GetFactByID(FactID, Fact) Then
    Root.AddObj(TJSONNodeObj.Create('fact', FactToJSON(Fact)));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleMarkOutdated(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  FactID: Int64;
  IsOutdated: Boolean;
  Root: TJSONNode;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not GetInt64Arg(aArguments, 'id', FactID) Then
    Exit(MakeErrorResult('Missing or invalid integer parameter "id".'));

  If Not GetBoolArg(aArguments, 'is_outdated', IsOutdated) Then
    IsOutdated := True;

  If Not fDB.MarkOutdated(FactID, IsOutdated) Then
    Exit(MakeErrorResult('Failed to mark fact: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONValue.Create('id', IntToStr(FactID), False));
  If IsOutdated Then
    Root.AddObj(TJSONValue.Create('is_outdated', 'true', False))
  Else
    Root.AddObj(TJSONValue.Create('is_outdated', 'false', False));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

Function TMindmapMCPServer.HandleLinkFacts(Sender: TObject;
  Const aArguments: TJSONObj): TMCPToolCallbackResult;
Var
  ID1, ID2, NewLinkID: Int64;
  ReasonStr: String;
  Root: TJSONNode;
Begin
  If Not Assigned(fDB) Or Not fDB.IsConnected Then
    Exit(MakeErrorResult('Database is not connected.'));

  If Not GetInt64Arg(aArguments, 'id_1', ID1) Then
    Exit(MakeErrorResult('Missing or invalid integer parameter "id_1".'));
  If Not GetInt64Arg(aArguments, 'id_2', ID2) Then
    Exit(MakeErrorResult('Missing or invalid integer parameter "id_2".'));
  GetStringArg(aArguments, 'reason', ReasonStr);

  If Not fDB.LinkFacts(ID1, ID2, ReasonStr, NewLinkID) Then
    Exit(MakeErrorResult('Failed to link facts: ' + fDB.LastError));

  Root := TJSONNode.Create;
  Root.AddObj(TJSONValue.Create('link_id', IntToStr(NewLinkID), False));
  Root.AddObj(TJSONValue.Create('id_1', IntToStr(ID1), False));
  Root.AddObj(TJSONValue.Create('id_2', IntToStr(ID2), False));
  Root.AddObj(TJSONValue.Create('reason', Trim(ReasonStr), True));

  Result.Successfully := True;
  Result.Content := MakeTextContent(Root.ToString('', True));
  Result.structuredContent := Root;
End;

End.

