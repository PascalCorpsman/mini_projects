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
Unit ufpc_mindmap;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, DB, SQLDB, SQLite3Conn, usqlite_helper;

Type
  TFactRecord = Record
    ID: Int64;
    UUID: String;
    CreatedAt: String;
    UpdatedAt: String;
    Kind: String;
    Keywords: String;
    Source: String;
    Content: String;
    IsOutdated: Boolean;
  End;

  TFactArray = Array Of TFactRecord;

  TFactLinkRecord = Record
    ID: Int64;
    ID1: Int64;
    ID2: Int64;
    Reason: String;
    CreatedAt: String;
  End;

  TFactLinkArray = Array Of TFactLinkRecord;

  TNameCount = Record
    Name: String;
    Count: Int64;
  End;

  TNameCountArray = Array Of TNameCount;

  TMindmapStats = Record
    TotalFacts: Int64;
    OutdatedFacts: Int64;
    TotalLinks: Int64;
    HasFTS5: Boolean;
    Kinds: TNameCountArray;
    Keywords: TNameCountArray;
  End;

  TFactFields = Record
    ID: TField;
    UUID: TField;
    CreatedAt: TField;
    UpdatedAt: TField;
    Kind: TField;
    Keywords: TField;
    Source: TField;
    Content: TField;
    IsOutdated: TField;
  End;

  { TMindmapDB }

  TMindmapDB = Class
  private
    fConnection: TSQLite3Connection;
    fTransaction: TSQLTransaction;
    fQuery: TSQLQuery;
    fLastError: String;
    fHasFTS5: Boolean;
    fOnFactsChanged: TNotifyEvent;

    Procedure DoFactsChanged;
    Procedure EndRead;
    Function EnsureSchema: Boolean;
    Procedure EnsureFTS5;
    Function GenerateUUID: String;
    Function GetUTCTimestamp: String;
    Function NormalizeKeywords(Const aKeywords: String): String;
    Function NormalizeKind(Const aKind: String): String;
    Function LikePattern(Const aText: String): String;
    Function BuildFTS5Query(Const aQuery: String): String;
    Function BindFactFields: TFactFields;
    Function ReadFactFromFields(Const aFields: TFactFields): TFactRecord;
    Function SearchFactsInternal(Const aQuery, aKeyword, aKind,
      aCreatedFrom, aCreatedTo: String; aIncludeOutdated, aUseFTS5: Boolean;
      aLimit: Integer; Out aFacts: TFactArray): Boolean;
  public
    Property LastError: String read fLastError;
    Property HasFTS5: Boolean read fHasFTS5;
    Property OnFactsChanged: TNotifyEvent read fOnFactsChanged write fOnFactsChanged;

    Constructor Create(aConnection: TSQLite3Connection;
      aTransaction: TSQLTransaction; aQuery: TSQLQuery);
    Destructor Destroy; override;

    Function Open(Const aDatabasePath: String): Boolean;
    Procedure Close;
    Function IsConnected: Boolean;

    Function AddFact(Const aKind, aKeywords, aSource, aContent: String;
      Out aNewID: Int64): Boolean;
    Function UpdateFact(aID: Int64; Const aKind, aKeywords, aSource, aContent: String;
      aIsOutdated: Boolean): Boolean;
    Function MarkOutdated(aID: Int64; aIsOutdated: Boolean = True): Boolean;
    Function LinkFacts(aID1, aID2: Int64; Const aReason: String;
      Out aNewLinkID: Int64): Boolean;
    Function GetFactByID(aID: Int64; Out aFact: TFactRecord): Boolean;
    Function GetLinksForFact(aFactID: Int64; Out aLinks: TFactLinkArray): Boolean;
    Function SearchFacts(Const aQuery, aKeyword, aKind: String;
      aIncludeOutdated: Boolean; aLimit: Integer; Out aFacts: TFactArray;
      Const aCreatedFrom: String = ''; Const aCreatedTo: String = ''): Boolean;
    Function GetFactCount: Int64;
    Function GetStats(Out aStats: TMindmapStats): Boolean;
  End;

Implementation

Uses
  DateUtils{$IFDEF LINUX}, sqlite3dyn{$ENDIF};

{ TMindmapDB }

Constructor TMindmapDB.Create(aConnection: TSQLite3Connection;
  aTransaction: TSQLTransaction; aQuery: TSQLQuery);
Begin
  Inherited Create;
  fConnection := aConnection;
  fTransaction := aTransaction;
  fQuery := aQuery;
  fLastError := '';
End;

Destructor TMindmapDB.Destroy;
Begin
  fOnFactsChanged := Nil;
  Close;
  Inherited Destroy;
End;

Procedure TMindmapDB.DoFactsChanged;
Begin
  If Assigned(fOnFactsChanged) Then
    fOnFactsChanged(Self);
End;

// An open read transaction would block every other program instance from writing

Procedure TMindmapDB.EndRead;
Begin
  If fTransaction.Active Then
    fTransaction.Commit;
End;

Function TMindmapDB.GenerateUUID: String;
Var
  G: TGuid;
  S: String;
Begin
  CreateGUID(G);
  S := GUIDToString(G);
  S := StringReplace(S, '{', '', [rfReplaceAll]);
  S := StringReplace(S, '}', '', [rfReplaceAll]);
  Result := LowerCase(S);
End;

Function TMindmapDB.GetUTCTimestamp: String;
Begin
  Result := FormatDateTime('yyyy-mm-dd"T"hh:nn:ss"Z"', LocalTimeToUniversal(Now));
End;

Function TMindmapDB.NormalizeKeywords(Const aKeywords: String): String;
Var
  Parts: TStringList;
  I: Integer;
  Item: String;
Begin
  Result := '';
  If Trim(aKeywords) = '' Then Exit;
  Parts := TStringList.Create;
  Try
    Parts.Delimiter := ',';
    Parts.StrictDelimiter := True;
    Parts.DelimitedText := aKeywords;
    For I := 0 To Parts.Count - 1 Do Begin
      Item := Trim(Parts[I]);
      If Item = '' Then Continue;
      If Result <> '' Then
        Result := Result + ', ';
      Result := Result + Item;
    End;
  Finally
    Parts.Free;
  End;
End;

Function TMindmapDB.NormalizeKind(Const aKind: String): String;
Var
  K: String;
Begin
  K := LowerCase(Trim(aKind));
  If (K = 'fact') Or (K = 'idea') Or (K = 'decision') Or (K = 'quote') Then
    Result := K
  Else
    Result := 'fact';
End;

// Use with ESCAPE '!'

Function TMindmapDB.LikePattern(Const aText: String): String;
Begin
  Result := StringReplace(Trim(aText), '!', '!!', [rfReplaceAll]);
  Result := StringReplace(Result, '%', '!%', [rfReplaceAll]);
  Result := StringReplace(Result, '_', '!_', [rfReplaceAll]);
  Result := '%' + Result + '%';
End;

Function TMindmapDB.BindFactFields: TFactFields;
Begin
  Result.ID := fQuery.FieldByName('id');
  Result.UUID := fQuery.FieldByName('uuid');
  Result.CreatedAt := fQuery.FieldByName('created_at');
  Result.UpdatedAt := fQuery.FieldByName('updated_at');
  Result.Kind := fQuery.FieldByName('kind');
  Result.Keywords := fQuery.FieldByName('keywords');
  Result.Source := fQuery.FieldByName('source');
  Result.Content := fQuery.FieldByName('content');
  Result.IsOutdated := fQuery.FieldByName('is_outdated');
End;

Function TMindmapDB.ReadFactFromFields(Const aFields: TFactFields): TFactRecord;
Begin
  Result.ID := aFields.ID.AsLargeInt;
  Result.UUID := aFields.UUID.AsString;
  Result.CreatedAt := aFields.CreatedAt.AsString;
  Result.UpdatedAt := aFields.UpdatedAt.AsString;
  Result.Kind := aFields.Kind.AsString;
  Result.Keywords := aFields.Keywords.AsString;
  Result.Source := aFields.Source.AsString;
  Result.Content := aFields.Content.AsString;
  Result.IsOutdated := aFields.IsOutdated.AsInteger <> 0;
End;

Function TMindmapDB.EnsureSchema: Boolean;
Const
  SQL_CREATE_FACTS =
    'CREATE TABLE IF NOT EXISTS facts (' +
    '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
    '  uuid TEXT UNIQUE NOT NULL,' +
    '  created_at TEXT NOT NULL,' +
    '  updated_at TEXT NOT NULL,' +
    '  kind TEXT NOT NULL DEFAULT ''fact'',' +
    '  keywords TEXT NOT NULL DEFAULT '''',' +
    '  source TEXT NOT NULL DEFAULT '''',' +
    '  content TEXT NOT NULL,' +
    '  is_outdated INTEGER NOT NULL DEFAULT 0' +
    ');' +
    'CREATE INDEX IF NOT EXISTS idx_facts_kind ON facts(kind);' +
    'CREATE INDEX IF NOT EXISTS idx_facts_created_at ON facts(created_at);';

  SQL_CREATE_FACT_LINKS =
    'CREATE TABLE IF NOT EXISTS fact_links (' +
    '  id INTEGER PRIMARY KEY AUTOINCREMENT,' +
    '  id_1 INTEGER NOT NULL,' +
    '  id_2 INTEGER NOT NULL,' +
    '  reason TEXT NOT NULL DEFAULT '''',' +
    '  created_at TEXT NOT NULL,' +
    '  UNIQUE (id_1, id_2),' +
    '  FOREIGN KEY (id_1) REFERENCES facts(id) ON DELETE CASCADE,' +
    '  FOREIGN KEY (id_2) REFERENCES facts(id) ON DELETE CASCADE' +
    ');' +
    'CREATE INDEX IF NOT EXISTS idx_fact_links_id1 ON fact_links(id_1);' +
    'CREATE INDEX IF NOT EXISTS idx_fact_links_id2 ON fact_links(id_2);';
Begin
  Result := False;
  If Not TableExists(fQuery, 'facts') Then Begin
    If Not CommitSQLTransactionQuery(fQuery, SQL_CREATE_FACTS, fTransaction) Then Begin
      fLastError := 'Failed to create table "facts".';
      Exit;
    End;
  End;
  If Not TableExists(fQuery, 'fact_links') Then Begin
    If Not CommitSQLTransactionQuery(fQuery, SQL_CREATE_FACT_LINKS, fTransaction) Then Begin
      fLastError := 'Failed to create table "fact_links".';
      Exit;
    End;
  End;
  fQuery.Close;
  EnsureFTS5;
  EndRead;
  Result := True;
End;

Procedure TMindmapDB.EnsureFTS5;
Var
  Existed: Boolean;
Begin
  fHasFTS5 := False;
  Try
    Existed := TableExists(fQuery, 'facts_fts');
    fQuery.Close;

    If Not Existed Then Begin
      fConnection.ExecuteDirect(
        'CREATE VIRTUAL TABLE IF NOT EXISTS facts_fts USING fts5(' +
        '  content, keywords, source, content=''facts'', content_rowid=''id''' +
        ');'
      );
      fConnection.ExecuteDirect(
        'CREATE TRIGGER IF NOT EXISTS facts_ai AFTER INSERT ON facts BEGIN ' +
        '  INSERT INTO facts_fts(rowid, content, keywords, source) ' +
        '  VALUES (new.id, new.content, new.keywords, new.source); ' +
        'END;'
      );
      fConnection.ExecuteDirect(
        'CREATE TRIGGER IF NOT EXISTS facts_ad AFTER DELETE ON facts BEGIN ' +
        '  INSERT INTO facts_fts(facts_fts, rowid, content, keywords, source) ' +
        '  VALUES (''delete'', old.id, old.content, old.keywords, old.source); ' +
        'END;'
      );
      fConnection.ExecuteDirect(
        'CREATE TRIGGER IF NOT EXISTS facts_au AFTER UPDATE ON facts BEGIN ' +
        '  INSERT INTO facts_fts(facts_fts, rowid, content, keywords, source) ' +
        '  VALUES (''delete'', old.id, old.content, old.keywords, old.source); ' +
        '  INSERT INTO facts_fts(rowid, content, keywords, source) ' +
        '  VALUES (new.id, new.content, new.keywords, new.source); ' +
        'END;'
      );
      fConnection.ExecuteDirect('INSERT INTO facts_fts(facts_fts) VALUES(''rebuild'');');
      If fTransaction.Active Then
        fTransaction.Commit;
    End;
    fHasFTS5 := True;
  Except
    If fTransaction.Active Then
      fTransaction.Rollback;
    fHasFTS5 := False;
  End;
End;

Function TMindmapDB.BuildFTS5Query(Const aQuery: String): String;
Var
  I, Len: Integer;
  Token: String;
Begin
  Result := '';
  I := 1;
  Len := Length(aQuery);
  While I <= Len Do Begin
    While (I <= Len) And (aQuery[I] <= ' ') Do
      Inc(I);
    Token := '';
    While (I <= Len) And (aQuery[I] > ' ') Do Begin
      Token := Token + aQuery[I];
      Inc(I);
    End;
    If Token <> '' Then Begin
      Token := StringReplace(Token, '"', '""', [rfReplaceAll]);
      If Result <> '' Then
        Result := Result + ' ';
      Result := Result + '"' + Token + '"*'; // * = also find the beginning of a word
    End;
  End;
End;

Function TMindmapDB.Open(Const aDatabasePath: String): Boolean;
Var
  Dir: String;
Begin
  Result := False;
  fLastError := '';
  Close;

  If Trim(aDatabasePath) = '' Then Begin
    fLastError := 'Database path is empty.';
    Exit;
  End;

  Dir := ExtractFileDir(aDatabasePath);
  If (Dir <> '') And Not DirectoryExists(Dir) Then Begin
    If Not ForceDirectories(Dir) Then Begin
      fLastError := 'Could not create directory: ' + Dir;
      Exit;
    End;
  End;

  Try
{$IFDEF LINUX}
    SQLiteDefaultLibrary := 'libsqlite3.so.0'; // libsqlite3.so is only part of the -dev package
{$ENDIF}
    fConnection.DatabaseName := aDatabasePath;
    fConnection.Params.Values['foreign_keys'] := 'ON'; // Has no effect if set inside a transaction
    fConnection.Connected := True;
    fConnection.ExecuteDirect('PRAGMA busy_timeout = 2000;');
    If Not EnsureSchema Then Begin
      Close;
      Exit;
    End;
    Result := True;
    DoFactsChanged;
  Except
    On E: Exception Do Begin
      fLastError := E.Message;
      Close;
    End;
  End;
End;

Procedure TMindmapDB.Close;
Begin
  If Assigned(fQuery) And fQuery.Active Then
    fQuery.Close;
  If Assigned(fTransaction) And fTransaction.Active Then
    fTransaction.Rollback;
  If Assigned(fConnection) And fConnection.Connected Then
    fConnection.Connected := False;
End;

Function TMindmapDB.IsConnected: Boolean;
Begin
  Result := Assigned(fConnection) And fConnection.Connected;
End;

Function TMindmapDB.AddFact(Const aKind, aKeywords, aSource, aContent: String;
  Out aNewID: Int64): Boolean;
Var
  NowStr: String;
Begin
  Result := False;
  aNewID := 0;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;
  If Trim(aContent) = '' Then Begin
    fLastError := 'Fact content must not be empty.';
    Exit;
  End;

  NowStr := GetUTCTimestamp;
  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'INSERT INTO facts (uuid, created_at, updated_at, kind, keywords, source, content, is_outdated) ' +
      'VALUES (:uuid, :created_at, :updated_at, :kind, :keywords, :source, :content, 0)';
    fQuery.Params.ParamByName('uuid').AsString := GenerateUUID;
    fQuery.Params.ParamByName('created_at').AsString := NowStr;
    fQuery.Params.ParamByName('updated_at').AsString := NowStr;
    fQuery.Params.ParamByName('kind').AsString := NormalizeKind(aKind);
    fQuery.Params.ParamByName('keywords').AsString := NormalizeKeywords(aKeywords);
    fQuery.Params.ParamByName('source').AsString := Trim(aSource);
    fQuery.Params.ParamByName('content').AsString := Trim(aContent);
    fQuery.ExecSQL;

    fQuery.SQL.Text := 'SELECT last_insert_rowid() AS new_id';
    fQuery.Open;
    If Not fQuery.EOF Then
      aNewID := fQuery.FieldByName('new_id').AsLargeInt;
    fQuery.Close;

    fTransaction.Commit;
    Result := True;
    DoFactsChanged;
  Except
    On E: Exception Do Begin
      fLastError := E.Message;
      If fTransaction.Active Then
        fTransaction.Rollback;
    End;
  End;
End;

Function TMindmapDB.UpdateFact(aID: Int64; Const aKind, aKeywords, aSource,
  aContent: String; aIsOutdated: Boolean): Boolean;
Begin
  Result := False;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;
  If Trim(aContent) = '' Then Begin
    fLastError := 'Fact content must not be empty.';
    Exit;
  End;
  If NormalizeKind(aKind) <> LowerCase(Trim(aKind)) Then Begin
    fLastError := 'Unknown kind: ' + aKind;
    Exit;
  End;

  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'UPDATE facts SET updated_at = :updated_at, kind = :kind, keywords = :keywords, ' +
      'source = :source, content = :content, is_outdated = :is_outdated ' +
      'WHERE id = :id';
    fQuery.Params.ParamByName('updated_at').AsString := GetUTCTimestamp;
    fQuery.Params.ParamByName('kind').AsString := NormalizeKind(aKind);
    fQuery.Params.ParamByName('keywords').AsString := NormalizeKeywords(aKeywords);
    fQuery.Params.ParamByName('source').AsString := Trim(aSource);
    fQuery.Params.ParamByName('content').AsString := Trim(aContent);
    If aIsOutdated Then
      fQuery.Params.ParamByName('is_outdated').AsInteger := 1
    Else
      fQuery.Params.ParamByName('is_outdated').AsInteger := 0;
    fQuery.Params.ParamByName('id').AsLargeInt := aID;
    fQuery.ExecSQL;
    Result := fQuery.RowsAffected > 0;
    fTransaction.Commit;
    If Not Result Then
      fLastError := 'Fact not found: ' + IntToStr(aID);
  Except
    On E: Exception Do Begin
      fLastError := E.Message;
      If fTransaction.Active Then
        fTransaction.Rollback;
    End;
  End;
End;

Function TMindmapDB.MarkOutdated(aID: Int64; aIsOutdated: Boolean): Boolean;
Begin
  Result := False;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;

  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'UPDATE facts SET updated_at = :updated_at, is_outdated = :is_outdated WHERE id = :id';
    fQuery.Params.ParamByName('updated_at').AsString := GetUTCTimestamp;
    If aIsOutdated Then
      fQuery.Params.ParamByName('is_outdated').AsInteger := 1
    Else
      fQuery.Params.ParamByName('is_outdated').AsInteger := 0;
    fQuery.Params.ParamByName('id').AsLargeInt := aID;
    fQuery.ExecSQL;
    Result := fQuery.RowsAffected > 0;
    fTransaction.Commit;
    If Not Result Then
      fLastError := 'Fact not found: ' + IntToStr(aID);
  Except
    On E: Exception Do Begin
      fLastError := E.Message;
      If fTransaction.Active Then
        fTransaction.Rollback;
    End;
  End;
End;

Function TMindmapDB.LinkFacts(aID1, aID2: Int64; Const aReason: String;
  Out aNewLinkID: Int64): Boolean;
Var
  Fact: TFactRecord;
Begin
  Result := False;
  aNewLinkID := 0;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;
  If aID1 = aID2 Then Begin
    fLastError := 'Cannot link a fact to itself.';
    Exit;
  End;
  If Not GetFactByID(aID1, Fact) Or Not GetFactByID(aID2, Fact) Then Begin
    If fLastError = '' Then
      fLastError := Format('Fact %d or %d not found.', [aID1, aID2]);
    Exit;
  End;

  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'SELECT id FROM fact_links WHERE id_1 = :id_1 AND id_2 = :id_2';
    fQuery.Params.ParamByName('id_1').AsLargeInt := aID1;
    fQuery.Params.ParamByName('id_2').AsLargeInt := aID2;
    fQuery.Open;
    If Not fQuery.EOF Then Begin
      fLastError := Format('Link between %d and %d already exists (link id %d).',
        [aID1, aID2, fQuery.FieldByName('id').AsLargeInt]);
      fQuery.Close;
      EndRead;
      Exit;
    End;
    fQuery.Close;

    fQuery.SQL.Text :=
      'INSERT INTO fact_links (id_1, id_2, reason, created_at) ' +
      'VALUES (:id_1, :id_2, :reason, :created_at)';
    fQuery.Params.ParamByName('id_1').AsLargeInt := aID1;
    fQuery.Params.ParamByName('id_2').AsLargeInt := aID2;
    fQuery.Params.ParamByName('reason').AsString := Trim(aReason);
    fQuery.Params.ParamByName('created_at').AsString := GetUTCTimestamp;
    fQuery.ExecSQL;

    fQuery.SQL.Text := 'SELECT last_insert_rowid() AS new_id';
    fQuery.Open;
    If Not fQuery.EOF Then
      aNewLinkID := fQuery.FieldByName('new_id').AsLargeInt;
    fQuery.Close;

    fTransaction.Commit;
    Result := True;
  Except
    On E: Exception Do Begin
      fLastError := E.Message;
      If fTransaction.Active Then
        fTransaction.Rollback;
    End;
  End;
End;

Function TMindmapDB.GetFactByID(aID: Int64; Out aFact: TFactRecord): Boolean;
Var
  Fields: TFactFields;
Begin
  Result := False;
  aFact := Default(TFactRecord);
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;

  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'SELECT id, uuid, created_at, updated_at, kind, keywords, source, content, is_outdated ' +
      'FROM facts WHERE id = :id';
    fQuery.Params.ParamByName('id').AsLargeInt := aID;
    fQuery.Open;
    If Not fQuery.EOF Then Begin
      Fields := BindFactFields;
      aFact := ReadFactFromFields(Fields);
      Result := True;
    End;
    fQuery.Close;
    EndRead;
  Except
    On E: Exception Do
      fLastError := E.Message;
  End;
End;

Function TMindmapDB.GetLinksForFact(aFactID: Int64;
  Out aLinks: TFactLinkArray): Boolean;
Var
  fID, fID1, fID2, fReason, fCreatedAt: TField;
  Count: Integer;
Begin
  Result := False;
  aLinks := Nil;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;

  Try
    fQuery.Close;
    fQuery.SQL.Text :=
      'SELECT id, id_1, id_2, reason, created_at FROM fact_links ' +
      'WHERE id_1 = :fid OR id_2 = :fid ORDER BY id ASC';
    fQuery.Params.ParamByName('fid').AsLargeInt := aFactID;
    fQuery.Open;

    fID := fQuery.FieldByName('id');
    fID1 := fQuery.FieldByName('id_1');
    fID2 := fQuery.FieldByName('id_2');
    fReason := fQuery.FieldByName('reason');
    fCreatedAt := fQuery.FieldByName('created_at');

    Count := 0;
    While Not fQuery.EOF Do Begin
      SetLength(aLinks, Count + 1);
      aLinks[Count].ID := fID.AsLargeInt;
      aLinks[Count].ID1 := fID1.AsLargeInt;
      aLinks[Count].ID2 := fID2.AsLargeInt;
      aLinks[Count].Reason := fReason.AsString;
      aLinks[Count].CreatedAt := fCreatedAt.AsString;
      Inc(Count);
      fQuery.Next;
    End;
    fQuery.Close;
    EndRead;
    Result := True;
  Except
    On E: Exception Do
      fLastError := E.Message;
  End;
End;

Function TMindmapDB.SearchFactsInternal(Const aQuery, aKeyword, aKind,
  aCreatedFrom, aCreatedTo: String; aIncludeOutdated, aUseFTS5: Boolean;
  aLimit: Integer; Out aFacts: TFactArray): Boolean;
Var
  SQL, FromClause, WhereClause, OrderClause: String;
  CreatedFrom, CreatedTo, FTSQuery: String;
  Count: Integer;
  Fields: TFactFields;
Begin
  Result := False;
  aFacts := Nil;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;

  If aLimit <= 0 Then
    aLimit := 50;

  CreatedFrom := Trim(aCreatedFrom);
  CreatedTo := Trim(aCreatedTo);
  // Expand date-only upper bound (YYYY-MM-DD) to include the whole day.
  If Length(CreatedTo) = 10 Then
    CreatedTo := CreatedTo + 'T23:59:59Z';

  FTSQuery := '';
  If aUseFTS5 And (Trim(aQuery) <> '') Then
    FTSQuery := BuildFTS5Query(aQuery);

  If FTSQuery <> '' Then Begin
    FromClause := 'FROM facts f JOIN facts_fts ON facts_fts.rowid = f.id';
    OrderClause := 'ORDER BY bm25(facts_fts), f.created_at DESC';
  End
  Else Begin
    FromClause := 'FROM facts f';
    OrderClause := 'ORDER BY f.created_at DESC';
  End;

  WhereClause := 'WHERE 1 = 1';
  If Not aIncludeOutdated Then
    WhereClause := WhereClause + ' AND f.is_outdated = 0';
  If Trim(aKind) <> '' Then
    WhereClause := WhereClause + ' AND lower(f.kind) = lower(:kind)';
  If Trim(aKeyword) <> '' Then
    WhereClause := WhereClause + ' AND lower(f.keywords) LIKE lower(:keyword) ESCAPE ''!''';
  If CreatedFrom <> '' Then
    WhereClause := WhereClause + ' AND f.created_at >= :created_from';
  If CreatedTo <> '' Then
    WhereClause := WhereClause + ' AND f.created_at <= :created_to';
  If FTSQuery <> '' Then
    WhereClause := WhereClause + ' AND facts_fts MATCH :fts_q'
  Else If Trim(aQuery) <> '' Then
    WhereClause := WhereClause +
      ' AND (lower(f.content) LIKE lower(:q) ESCAPE ''!'' OR lower(f.keywords) LIKE lower(:q) ESCAPE ''!''' +
      ' OR lower(f.source) LIKE lower(:q) ESCAPE ''!'')';

  SQL :=
    'SELECT f.id, f.uuid, f.created_at, f.updated_at, f.kind, f.keywords, f.source, f.content, f.is_outdated ' +
    FromClause + ' ' + WhereClause + ' ' + OrderClause + ' LIMIT :lim';

  Try
    fQuery.Close;
    fQuery.SQL.Text := SQL;
    If Trim(aKind) <> '' Then
      fQuery.Params.ParamByName('kind').AsString := Trim(aKind);
    If Trim(aKeyword) <> '' Then
      fQuery.Params.ParamByName('keyword').AsString := LikePattern(aKeyword);
    If CreatedFrom <> '' Then
      fQuery.Params.ParamByName('created_from').AsString := CreatedFrom;
    If CreatedTo <> '' Then
      fQuery.Params.ParamByName('created_to').AsString := CreatedTo;
    If FTSQuery <> '' Then
      fQuery.Params.ParamByName('fts_q').AsString := FTSQuery
    Else If Trim(aQuery) <> '' Then
      fQuery.Params.ParamByName('q').AsString := LikePattern(aQuery);
    fQuery.Params.ParamByName('lim').AsInteger := aLimit;
    fQuery.Open;

    Fields := BindFactFields;
    Count := 0;
    While Not fQuery.EOF Do Begin
      SetLength(aFacts, Count + 1);
      aFacts[Count] := ReadFactFromFields(Fields);
      Inc(Count);
      fQuery.Next;
    End;
    fQuery.Close;
    EndRead;
    Result := True;
  Except
    On E: Exception Do
      fLastError := E.Message;
  End;
End;

Function TMindmapDB.SearchFacts(Const aQuery, aKeyword, aKind: String;
  aIncludeOutdated: Boolean; aLimit: Integer; Out aFacts: TFactArray;
  Const aCreatedFrom: String; Const aCreatedTo: String): Boolean;
Begin
  If fHasFTS5 And (Trim(aQuery) <> '') Then Begin
    Result := SearchFactsInternal(aQuery, aKeyword, aKind, aCreatedFrom, aCreatedTo,
      aIncludeOutdated, True, aLimit, aFacts);
    If Result Then Exit;
  End;
  Result := SearchFactsInternal(aQuery, aKeyword, aKind, aCreatedFrom, aCreatedTo,
    aIncludeOutdated, False, aLimit, aFacts);
End;

Function TMindmapDB.GetFactCount: Int64;
Begin
  Result := 0;
  fLastError := '';

  If Not IsConnected Then
    Exit;

  Try
    fQuery.Close;
    fQuery.SQL.Text := 'SELECT COUNT(*) AS cnt FROM facts';
    fQuery.Open;
    If Not fQuery.EOF Then
      Result := fQuery.FieldByName('cnt').AsLargeInt;
    fQuery.Close;
    EndRead;
  Except
    On E: Exception Do
      fLastError := E.Message;
  End;
End;

Function TMindmapDB.GetStats(Out aStats: TMindmapStats): Boolean;
Var
  fName, fCnt, fKw: TField;
  Parts: TStringList;
  I, J, Idx: Integer;
  Item, LowItem: String;
  Tmp: TNameCount;
Begin
  Result := False;
  aStats := Default(TMindmapStats);
  aStats.HasFTS5 := fHasFTS5;
  fLastError := '';

  If Not IsConnected Then Begin
    fLastError := 'Database is not connected.';
    Exit;
  End;

  Try
    // Totals
    fQuery.Close;
    fQuery.SQL.Text :=
      'SELECT COUNT(*) AS total, COALESCE(SUM(CASE WHEN is_outdated <> 0 THEN 1 ELSE 0 END), 0) AS outdated ' +
      'FROM facts';
    fQuery.Open;
    If Not fQuery.EOF Then Begin
      aStats.TotalFacts := fQuery.FieldByName('total').AsLargeInt;
      aStats.OutdatedFacts := fQuery.FieldByName('outdated').AsLargeInt;
    End;
    fQuery.Close;

    fQuery.SQL.Text := 'SELECT COUNT(*) AS total FROM fact_links';
    fQuery.Open;
    If Not fQuery.EOF Then
      aStats.TotalLinks := fQuery.FieldByName('total').AsLargeInt;
    fQuery.Close;

    // Counts per kind
    fQuery.SQL.Text :=
      'SELECT kind, COUNT(*) AS cnt FROM facts GROUP BY kind ORDER BY cnt DESC, kind ASC';
    fQuery.Open;
    fName := fQuery.FieldByName('kind');
    fCnt := fQuery.FieldByName('cnt');
    While Not fQuery.EOF Do Begin
      Idx := Length(aStats.Kinds);
      SetLength(aStats.Kinds, Idx + 1);
      aStats.Kinds[Idx].Name := fName.AsString;
      aStats.Kinds[Idx].Count := fCnt.AsLargeInt;
      fQuery.Next;
    End;
    fQuery.Close;

    // Unique keywords with counts
    fQuery.SQL.Text := 'SELECT keywords FROM facts WHERE keywords <> ''''';
    fQuery.Open;
    fKw := fQuery.FieldByName('keywords');
    Parts := TStringList.Create;
    Try
      Parts.Delimiter := ',';
      Parts.StrictDelimiter := True;
      While Not fQuery.EOF Do Begin
        Parts.DelimitedText := fKw.AsString;
        For I := 0 To Parts.Count - 1 Do Begin
          Item := Trim(Parts[I]);
          If Item = '' Then Continue;
          LowItem := LowerCase(Item);
          Idx := -1;
          For J := 0 To High(aStats.Keywords) Do Begin
            If LowerCase(aStats.Keywords[J].Name) = LowItem Then Begin
              Idx := J;
              Break;
            End;
          End;
          If Idx >= 0 Then
            Inc(aStats.Keywords[Idx].Count)
          Else Begin
            Idx := Length(aStats.Keywords);
            SetLength(aStats.Keywords, Idx + 1);
            aStats.Keywords[Idx].Name := Item;
            aStats.Keywords[Idx].Count := 1;
          End;
        End;
        fQuery.Next;
      End;
    Finally
      Parts.Free;
    End;
    fQuery.Close;
    EndRead;

    // Sort keywords by count DESC, then name ASC
    For I := 0 To High(aStats.Keywords) - 1 Do
      For J := I + 1 To High(aStats.Keywords) Do
        If (aStats.Keywords[J].Count > aStats.Keywords[I].Count) Or
           ((aStats.Keywords[J].Count = aStats.Keywords[I].Count) And
            (CompareText(aStats.Keywords[J].Name, aStats.Keywords[I].Name) < 0)) Then Begin
          Tmp := aStats.Keywords[I];
          aStats.Keywords[I] := aStats.Keywords[J];
          aStats.Keywords[J] := Tmp;
        End;

    Result := True;
  Except
    On E: Exception Do
      fLastError := E.Message;
  End;
End;

End.

