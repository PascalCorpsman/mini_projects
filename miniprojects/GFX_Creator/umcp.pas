(******************************************************************************)
(* TMCPServer                                                      26.11.2026 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Implementation of a Model Context Protocol (MCP) server      *)
(*               that provides tools to LLM clients via JSON-RPC over HTTP.   *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: Resources, prompts and tool list change notifications        *)
(*               are not implemented yet.                                     *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - FIX: JSON-RPC error member was named "Error"          *)
(*                      Use local format settings instead of global ones      *)
(*                      Report protocol version 2025-11-25 on initialize      *)
(*                      Optional interface parameter for Listen               *)
(*               0.03 - Optional static Bearer token authentication per tool  *)
(*                                                                            *)
(******************************************************************************)
(*
 * Online Spec: https://modelcontextprotocol.io/specification/2025-11-25
 *
 * Implemented is the lifecycle with the initialize handshake, see
 * MCP_PROTOCOL_VERSION for the reported protocol revision.
 *)
Unit umcp;

(*
 * Offene Fragen:
 * - angeblich gibt es auch Get Anfragen
 * - resources / Prompts sind noch gar nicht implementiert, genauso Tool listChanged
 *)

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, lNet, urest, uJSON;

Const
  (*
   * Protocol revision reported as answer to "initialize".
   *
   * This server implements the lifecycle with the initialize handshake:
   *   initialize -> notifications/initialized -> tools/list, tools/call
   * 2025-11-25 is the latest revision that uses this handshake.
   *
   * Revision 2026-07-28 is stateless: it has no initialize, uses
   * server/discover and sends the version as _meta with every request.
   * That is not implemented, so 2026-07-28 must not be reported here.
   *
   * The version requested by the client is not evaluated, a client that
   * does not support 2025-11-25 will disconnect.
   *)
  MCP_PROTOCOL_VERSION = '2025-11-25';

  JSONRPC_PARSE_ERROR = -32700;
  JSONRPC_INVALID_REQUEST = -32600;
  JSONRPC_METHOD_NOT_FOUND = -32601;
  JSONRPC_INVALID_PARAMS = -32602;
  JSONRPC_INTERNAL_ERROR = -32603;
  JSONRPC_UNAUTHORIZED = -32001;
  JSONRPC_FORBIDDEN = -32003;

Type

  TMCPToolCallbackResult = Record
    Content: TJSONArray; // Wenn NIL -> Fehler, das Tool konnte nicht ausgeführt werden
    structuredContent: TJSONObj; // Darf NIL sein, ist quasi redundant zu Content und leichter Lesbar für viele LLM's
    Successfully: Boolean; // Wenn false, dann markiert der MCP Server die Antwort als "Fehlermeldung"
  End;

  TMCPToolCallback = Function(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult Of Object;

  TMCPTool = Record
    Name: String;
    Description: String;
    Shema: TJSONObj;
    Callback: TMCPToolCallback;
    RequiresAuth: Boolean;
  End;

  TMCPPrompt = Record
    Name: String;
    Title: String;
    Description: String;
    Arguments: TJSONArray; // Optional, is allowed to be Nil
    Messages: TJSONArray;
  End;

  (*
  Die drei MCP-Säulen kurz erklärt:

  - tools (Werkzeuge):
      Das sind ausführbare Funktionen. Die KI kann deinen Server anweisen,
      etwas zu tun (z. B. "Licht im Wohnzimmer einschalten" oder "Datei speichern").
      Wenn dein Home-Assistant-Demo-Server Schalter umlegen soll, ist das ein Tool.
  - resources (Ressourcen):
      Das sind reine Datenquellen (wie read-only Dateien, API-Antworten oder Logs),
      die die KI als Kontext lesen darf.
  - prompts (Vorlagen):
      Das sind vordefinierte Text-Templates, die du der KI anbietest (z. B. ein
      Prompt wie: „Analysiere diesen Smart-Home-Status“).

  1. Was bedeutet listChanged: true?

  Dieses Feld steht für dynamische Benachrichtigungen.
  - Wenn du hier true angibst, versprichst du dem Client:
    "Hey, wenn sich im laufenden Betrieb meine Werkzeuge/Ressourcen/Prompts ändern
    (z. B. weil ein neues Smart-Home-Gerät per WLAN dazukommt), schicke ich dir
     unaufgefordert eine Nachricht (notifications/tools/list_changed),
     damit du deine Liste aktualisierst."
  - Wenn deine Tools fest im Code verdrahtet sind und sich nie ändern, kannst du
    listChanged auch auf false setzen oder ganz weglassen.



  2. Was bedeutet subscribe: true bei Ressourcen?
    Dieses Feld ist exakt für dein Home-Assistant-Szenario genial!
  Ressourcen sind Datenquellen – im Smart-Home-Kontext wäre eine Ressource zum
  Beispiel der aktuelle Zustand eines Temperatursensors im Wohnzimmer.
  - Ohne Subscribe (false oder weggelassen):
     Die KI liest den Wert des Sensors nur einmalig aus, wenn sie danach gefragt
     wird (Polling).
  - Mit "subscribe": true:
     Du erlaubst dem Client, diese Ressource zu abonnieren. Der Client schickt
     dir dann eine Nachricht (resources/subscribe), dass er ab jetzt Updates will.
     Wenn sich die Temperatur im Raum ändert, schickt dein Server eine
     Benachrichtigung (notifications/resources/updated) an den Client.
     Die KI (oder das Interface) hat damit quasi einen Live
  *)
  tCapabilities = Record
    tools: Boolean;
    tools_listChanged: Boolean;
    resources: Boolean;
    resources_subscribe: Boolean;
    resources_listChanged: Boolean;
    prompts: Boolean;
    prompts_listChanged: Boolean;
  End;

  TServerInfo = Record
    Name: String; // Eindeutige, maschinenlesbare Identifikation
    Title: String; // Menschenfreundliche Bezeichnung [Optional]
    Version: String;
    Instructions: String; // Optional client guidance in initialize
  End;

  { TMCPServer }

  TMCPServer = Class
  private
    fTools: Array Of TMCPTool;
    fPrompts: Array Of TMCPPrompt;
    fServerInfo: TServerInfo;
    fCapabilities: tCapabilities;
    fParser: TJSONParser;
    fServer: TRestServer;
    fisInitialized: Boolean;
    fAllowedOrigin: String;
    fBearerToken: String;
    fCurrentRequestToken: String;

    Function CheckMCPRequest(Const aMethod: String; Const aHeader: TStrings): Integer;
    Function OnMCPRequest(Sender: TObject; Const aPath: String; Const aContent: TJSONObj): TPostResult;
    Function IsCurrentRequestAuthorized: Boolean;

    Function HandleMCPInitialize(Const aContent: TJSONObj): TPostResult;
    Function HandleNotificationInitialized(Const aContent: TJSONObj): TPostResult;
    Function HandleToolsList(Const aContent: TJSONObj): TPostResult;
    Function HandleToolCall(Const aContent: TJSONObj): TPostResult;

    Function HandlePromptsList(Const aContent: TJSONObj): TPostResult;
    Function HandlePromptsGet(Const aContent: TJSONObj): TPostResult;

    Function CloneIDFromContent(Const aContent: TJSONObj): TJSONValue; // NIL, wenn keine ID gefunden werden kann
    Function StrToJSON(aString: String): TJSONObj;
    Procedure CheckConfiguration;
    Function CheckinputSchema(Const aContent: TJSONObj): Boolean;
    Function CreateErrorResponce(aMessage: String; aCode: Integer; Const aID: TJSONValue): TJSONObj;
  public
    Property IsInitialized: Boolean read fisInitialized;
    // An empty setting accepts only requests without an Origin header.
    Property AllowedOrigin: String read fAllowedOrigin write fAllowedOrigin;
    // Static bearer token required by tools registered with aRequiresAuth = True.
    // When empty, tools requiring auth are rejected with HTTP 403 Forbidden.
    Property BearerToken: String read fBearerToken write fBearerToken;
    Constructor Create(Const aTCPConnection: TLTcp); virtual;
    Destructor Destroy; override;

    Procedure CallAction; // Ruft die Callaction der TCP-Komponente auf (nur notwendig, wenn keine LCL variante verwendet wird.)

    (*
     * TODO: die anderen Fehlen noch
     *)
    Function RegisterTool(aName, aDescription: String; aShema: TJSONObj;
      aCallback: TMCPToolCallback; aRequiresAuth: Boolean = False): Boolean;

    Function RegisterPrompt(Const aMCPPrompt: TMCPPrompt): Boolean;

    (*
     * aInterface is the local address to listen on, use '127.0.0.1' to
     * accept only connections from the own computer.
     *)
    Function Listen(aPort: Word; aServerInfo: TServerInfo; Const aInterface: String = LADDR_ANY): Boolean;
  End;

Implementation

{ TMCPServer }

Function TMCPServer.CheckMCPRequest(Const aMethod: String;
  Const aHeader: TStrings): Integer;
Var
  I, Separator: Integer;
  Line, HeaderName, HeaderValue: String;
  HasOrigin, HasAuth: Boolean;
Begin
  fCurrentRequestToken := '';
  HasOrigin := False;
  HasAuth := False;
  For I := 1 To aHeader.Count - 1 Do Begin
    Line := aHeader[I];
    Separator := Pos(':', Line);
    If Separator = 0 Then Continue;
    HeaderName := Trim(Copy(Line, 1, Separator - 1));
    HeaderValue := Trim(Copy(Line, Separator + 1, MaxInt));
    If SameText(HeaderName, 'Origin') Then Begin
      If HasOrigin Or (fAllowedOrigin = '') Or (HeaderValue <> fAllowedOrigin) Then
        Exit(HTTP_Forbidden);
      HasOrigin := True;
    End
    Else If SameText(HeaderName, 'Authorization') Then Begin
      If HasAuth Then Begin
        fCurrentRequestToken := '';
      End
      Else If SameText(Copy(HeaderValue, 1, 7), 'Bearer ') Then Begin
        fCurrentRequestToken := Trim(Copy(HeaderValue, 8, MaxInt));
      End;
      HasAuth := True;
    End;
  End;
  If aMethod <> 'POST' Then Begin
    fCurrentRequestToken := '';
    Exit(HTTP_Method_Not_Allowed);
  End;
  Result := 0;
End;

Function TMCPServer.IsCurrentRequestAuthorized: Boolean;
Var
  I: Integer;
  Diff: Byte;
Begin
  If (fBearerToken = '') Or (Length(fCurrentRequestToken) <> Length(fBearerToken)) Then
    Exit(False);
  Diff := 0;
  For I := 1 To Length(fBearerToken) Do
    Diff := Diff Or (Ord(fCurrentRequestToken[I]) Xor Ord(fBearerToken[I]));
  Result := Diff = 0;
End;

Function TMCPServer.OnMCPRequest(Sender: TObject; Const aPath: String;
  Const aContent: TJSONObj): TPostResult;
Var
  jo: TJSONObj;
  value: String;
  fs: TFormatSettings;
Begin
  Try
    // Default
    Result.HTTPCode := HTTP_Bad_Request;
    Result.Content := Nil;
    If Not Assigned(aContent) Then Begin
      Result.Content := StrToJSON('{"error":"Missing JSON request body"}');
      Exit;
    End;
    // 1. Genereller Protocol Test
    jo := aContent.FindPath('jsonrpc');
    If (Not Assigned(jo)) Or (Not (jo Is TJSONValue)) Then Begin
      Result.Content := StrToJSON('{}');
      exit;
    End;
    value := TJSONValue(jo).Value;
    fs := DefaultFormatSettings; // Local copy, the settings of the application stay untouched
    fs.DecimalSeparator := '.';
    If StrToFloat(value, fs) < 2.0 Then Begin
      Result.Content := StrToJSON('{}');
      exit;
    End;
    // 2. Auslesen der Methode
    jo := aContent.FindPath('method');
    If (Not Assigned(jo)) Or (Not (jo Is TJSONValue)) Then Begin
      Result.Content := StrToJSON('{}');
      exit;
    End;
    value := lowercase(TJSONValue(jo).Value);
    Case value Of
      'initialize': result := HandleMCPInitialize(aContent);
      'notifications/initialized': result := HandleNotificationInitialized(aContent);
      'tools/list': result := HandleToolsList(aContent);
      'tools/call': result := HandleToolCall(aContent);
      'prompts/list': result := HandlePromptsList(aContent);
    End;
    (*
     * das ist der 400, das verstehen wir nicht
     *)
    If Result.HTTPCode = HTTP_Bad_Request Then Begin
      Result.Content := StrToJSON('{}');
    End;
  Finally
    fCurrentRequestToken := '';
  End;
End;

Function TMCPServer.HandleMCPInitialize(Const aContent: TJSONObj): TPostResult;
(*
  Eine Typische Anfrage sieht so aus:
  {
    "jsonrpc": "2.0",
    "id":1,
    "method": "initialize"
  }
*)

Var
  s: String;
  id: TJSONValue;
  jn, jn2: TJSONNode;
  jo: TJSONObj;
Begin
  Result.HTTPCode := HTTP_Bad_Request;
  Result.Content := Nil;
  s := '{' +
    '"jsonrpc": "2.0",' +
    '"result": {' +
    '  "protocolVersion": "' + MCP_PROTOCOL_VERSION + '",' +
    '  "capabilities": {' +
    '  },' +
    '  "serverInfo": {' +
    '    "name": "' + fServerInfo.Name + '",';
  If fServerInfo.Title <> '' Then Begin
    s := s + '    "title":"' + fServerInfo.Title + '",';
  End;
  s := s + '    "version": "' + fServerInfo.Version + '"' +
    '  }' +
    '}' +
    '}';
  Result.Content := StrToJSON(s);
  If Not assigned(Result.Content) Then Begin // Das tritt nur auf, wenn der User nen "scheiß" mit den Strings gemacht hat.
    Result.Content := StrToJSON('{}');
    exit;
  End;
  jn := result.Content.FindPath('result.capabilities') As TJSONNode;
  If fServerInfo.Instructions <> '' Then
    (result.Content.FindPath('result') As TJSONNode).AddObj(
      TJSONValue.Create('instructions', fServerInfo.Instructions, True));
  If fCapabilities.tools Then Begin
    jn2 := TJSONNode.Create;
    jo := TJSONNodeObj.Create('tools', jn2);
    If fCapabilities.tools_listChanged Then Begin
      jn2.AddObj(TJSONValue.Create('listChanged', 'true', false));
    End;
    jn.AddObj(jo);
  End;

  If fCapabilities.resources Then Begin
    jn2 := TJSONNode.Create;
    jo := TJSONNodeObj.Create('resources', jn2);
    If fCapabilities.resources_subscribe Then Begin
      jn2.AddObj(TJSONValue.Create('subscribe', 'true', false));
    End;
    If fCapabilities.resources_listChanged Then Begin
      jn2.AddObj(TJSONValue.Create('listChanged', 'true', false));
    End;
    jn.AddObj(jo);
  End;

  If fCapabilities.prompts Then Begin
    jn2 := TJSONNode.Create;
    jo := TJSONNodeObj.Create('prompts', jn2);
    If fCapabilities.prompts_listChanged Then Begin
      jn2.AddObj(TJSONValue.Create('listChanged', 'true', false));
    End;
    jn.AddObj(jo);
  End;

  id := CloneIDFromContent(aContent);
  Result.HTTPCode := HTTP_OK;
  If Assigned(id) Then
    (result.Content As TJSONNode).AddObj(id);
End;

Function TMCPServer.HandleNotificationInitialized(Const aContent: TJSONObj
  ): TPostResult;
(*
  Eine Typische Anfrage sieht so aus:
  {
    "jsonrpc": "2.0",
    "method": "notifications/initialized"
  }
*)
Begin
  (*
   * Minimalantwort, dass das zugrunde liegende HTTP happy ist.
   * -> Wichtig ID's gibts hier nicht!
   *)
  result.HTTPCode := HTTP_Accepted;
  result.Content := Nil;
  fisInitialized := true;
End;

Function TMCPServer.HandleToolsList(Const aContent: TJSONObj): TPostResult;
(*
  Eine Typische Anfrage sieht so aus:
  {
    "jsonrpc": "2.0",
    "id": 2,
    "method": "tools/list"
  }
*)
Var
  id: TJSONValue;
  jn, jn2: TJSONNode;
  ja: TJSONArray;
  i: Integer;
Begin
  result.HTTPCode := HTTP_OK;
  jn := TJSONNode.Create;
  result.Content := jn;
  jn.AddObj(TJSONValue.Create('jsonrpc', '2.0', true));
  ja := TJSONArray.Create;
  jn2 := TJSONNode.create;
  jn.AddObj(TJSONNodeObj.Create('result', jn2));
  jn2.AddObj(TJSONNodeObj.Create('tools', ja));
  For i := 0 To high(fTools) Do Begin
    jn := TJSONNode.Create;
    jn.AddObj(TJSONValue.Create('name', fTools[i].Name, true));
    jn.AddObj(TJSONValue.Create('description', fTools[i].Description, true));
    jn.AddObj(TJSONNodeObj.Create('inputSchema', fTools[i].Shema.Clone));
    ja.AddObj(jn);
  End;
  (* -- Eine Mögliche Antwort

  {
  "jsonrpc": "2.0",
  "id": 2,
  "result": {
   "tools": [
     {
       "name": "get_home_devices",
       "description": "Listet alle verfügbaren Räume, Lampen und Geräte im Smart Home inklusive ihrer IDs und aktuellen Zustände auf. Nutze dieses Tool immer zuerst, wenn du nicht weißt, welche Geräte oder Räume existieren.",
       "inputSchema": {
         "type": "object",
         "properties": {}
       }
     },
     {
       "name": "set_light_state",
       "description": "Schaltet eine bestimmte Lampe anhand ihrer Geräte-ID ein oder aus.",
       "inputSchema": {
         "type": "object",
         "properties": {
           "device_id": {
             "type": "string",
             "description": "Die eindeutige ID der Lampe (z.B. 'light_livingroom_1')"
           },
           "state": {
             "type": "boolean",
             "description": "true zum Einschalten, false zum Ausschalten"
           }
         },
         "required": ["device_id", "state"]
       }
     }
   ]
  }
  }
  *)

  id := CloneIDFromContent(aContent);
  Result.HTTPCode := HTTP_OK;
  If Assigned(id) Then
    (result.Content As TJSONNode).AddObj(id);
End;

Function TMCPServer.HandleToolCall(Const aContent: TJSONObj): TPostResult;
(*
{
"jsonrpc":"2.0",
"id":3,
"method":"tools/call",
"params":
{
 "name":"get_home_devices",
 "arguments":{}
}
}
*)
Var
  id: TJSONValue;
  res: TMCPToolCallbackResult;
  name, arguments, EmptyArguments: TJSONObj;
  sname: String;
  i: Integer;
  jn2, jn: TJSONNode;
Begin
  Result.HTTPCode := HTTP_OK; // Auch ein Fehler ist HTTP_OK, RPC "tickt" da anders ;)
  id := CloneIDFromContent(aContent);
  name := aContent.FindPath('params.name');
  arguments := aContent.FindPath('params.arguments');
  If Not (name Is TJSONValue) Or (Assigned(arguments) And Not (arguments Is TJSONNode)) Then Begin
    result.Content := CreateErrorResponce('PARSE_ERROR', JSONRPC_PARSE_ERROR, id);
    exit;
  End;
  sname := lowercase(TJSONValue(name).Value);
  For i := 0 To high(fTools) Do Begin
    If fTools[i].Name = sname Then Begin
      If fTools[i].RequiresAuth Then Begin
        If fBearerToken = '' Then Begin
          Result.HTTPCode := HTTP_Forbidden;
          Result.Content := CreateErrorResponce('Forbidden: no Bearer token configured', JSONRPC_FORBIDDEN, id);
          exit;
        End;
        If Not IsCurrentRequestAuthorized Then Begin
          Result.HTTPCode := HTTP_Unauthorized;
          Result.Content := CreateErrorResponce('Unauthorized: valid Bearer token required', JSONRPC_UNAUTHORIZED, id);
          exit;
        End;
      End;
      EmptyArguments := Nil;
      If Not Assigned(Arguments) Then Begin
        EmptyArguments := TJSONNode.Create;
        Arguments := EmptyArguments;
      End;
      Try
        res := fTools[i].Callback(self, Arguments);
      Finally
        EmptyArguments.Free;
      End;
      If assigned(res.Content) Then Begin
        jn := TJSONNode.Create;
        result.Content := jn;
        jn.AddObj(TJSONValue.Create('jsonrpc', '2.0', true));
        If Assigned(id) Then
          (result.Content As TJSONNode).AddObj(id);
        jn2 := TJSONNode.create;
        jn.AddObj(TJSONNodeObj.Create('result', jn2));
        If Not res.Successfully Then Begin
          jn2.AddObj(TJSONValue.Create('isError', 'true', false));
        End;
        jn2.AddObj(TJSONNodeObj.Create('content', res.Content));
        If assigned(res.structuredContent) Then Begin
          jn2.AddObj(TJSONNodeObj.Create('structuredContent', res.structuredContent));
        End;
      End
      Else Begin
        result.Content := CreateErrorResponce('Method can not handle arguments', JSONRPC_INVALID_PARAMS, id);
      End;
      exit;
    End;
  End;
  // Fehler gar nichts gefunden was das bearbeiten kann
  result.Content := CreateErrorResponce('Unknown tool ' + sname, JSONRPC_INVALID_PARAMS, id);
End;

(*
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "prompts/list"
}
*)

Function TMCPServer.HandlePromptsList(Const aContent: TJSONObj): TPostResult;
Var
  s: String;
  id: TJSONValue;
  i: Integer;
Begin
  Result.HTTPCode := HTTP_OK; // Auch ein Fehler ist HTTP_OK, RPC "tickt" da anders ;)
  id := CloneIDFromContent(aContent);
  If Not fCapabilities.prompts Then Begin
    // TODO: die Fehlermeldung und der Code stimmen noch nicht -> KI fragen
    result.Content := CreateErrorResponce('Prompts not supported', JSONRPC_INVALID_REQUEST, id);
    exit;
  End;
  s :=
    '{' +
    '  "jsonrpc": "2.0",' +
    '  "result": {' +
    '    "prompts": [';
  For i := 0 To high(fPrompts) Do Begin
    s := s +
      '{' +
      '"name": ' + StringToJsonString(fPrompts[i].Name) + ',' +
      '"title": ' + StringToJsonString(fPrompts[i].Title) + ',' +
      '"description": ' + StringToJsonString(fPrompts[i].Description) +
      '}';
    If i <> high(fPrompts) Then s := s + ',';
  End;
  s := s + '    ]' +
    '  }' +
    '}';
  result.Content := StringToJSONObject(s);
  If Assigned(id) Then
    (result.Content As TJSONNode).AddObj(id);

  //  Das müsste schon stimmen als nächstes der Prompt
End;


(*
{
  "jsonrpc": "2.0",
  "id": 2,
  "method": "prompts/get",
  "params": {
    "name": "analyze_home"
  }
}
*)

Function TMCPServer.HandlePromptsGet(Const aContent: TJSONObj): TPostResult;
Begin
  Result.HTTPCode := HTTP_Bad_Request; //HTTP_OK; // Auch ein Fehler ist HTTP_OK, RPC "tickt" da anders ;)


  (*
  {
    "jsonrpc": "2.0",
    "id": 2,
    "result": {
      "description": "Smart Home Analyse",
      "messages": [
        {
          "role": "user",
          "content": {
            "type": "text",
            "text": "Analysiere den aktuellen Zustand meines Smart Homes. Verwende die verfügbaren Tools, um die Geräte abzufragen, und weise mich auf ungewöhnliche Zustände hin."
          }
        }
      ]
    }
  }
  *)
End;

Function TMCPServer.CloneIDFromContent(Const aContent: TJSONObj): TJSONValue;
Var
  id: TJSONObj;
Begin
  result := Nil;
  id := aContent.FindPath('id');
  If assigned(id) And (id Is TJSONValue) Then Begin
    result := id.Clone As TJSONValue;
  End;
End;

Function TMCPServer.StrToJSON(aString: String): TJSONObj;
Begin
  Result := fParser.Parse(aString);
End;

Procedure TMCPServer.CheckConfiguration;
Begin
  (*
   * Prüft fCapabilities auf gültigkeit und wirft ggf eine exception.
   *)
  If length(fTools) = 0 Then Begin
    Raise exception.create('TMCPServer: Error, no Register* functions called, server will not work.');
  End;
End;

Function TMCPServer.CheckinputSchema(Const aContent: TJSONObj): Boolean;
Begin
  result := false;
  (*
  Pflichtfelder und Aufbau von inputSchema:

  Jedes Tool-Objekt in result.tools benötigt name, description und inputSchema.
  Innerhalb von inputSchema gelten folgende Regeln:

  Feld                    Pflicht?                        Beschreibung
  "type": "object"	  Ja (Pflicht)	                  Die oberste Ebene von inputSchema muss immer
                                                          "object" sein – auch wenn das Tool
                                                          (wie get_home_devices) gar keine Parameter
                                                          entgegennimmt.

  "properties"            Empfohlen (faktisch Pflicht)    Ein Objekt, das alle erlaubten Parameter als
                                                          Key-Value-Paare definiert. Bei Tools ohne Parameter
                                                          übergibst du hier ein leeres Objekt {}
                                                          (manche Clients werfen Fehler, wenn properties komplett fehlt).

  "required"              Optional                        Ein Array von Strings mit den Namen der Pflichtparameter
                                                          (z. B. ["device_id", "state"]). Alles, was nicht darin steht, ist für die KI optional.

  "additionalProperties"  Optional (Empfohlen: false)     Setze dies auf false, um der KI zu signalisieren, dass sie keine eigenen,
                                                          nicht definierten Parameter erfinden darf. (Wird z. B. für OpenAI Strict
                                                          Mode zwingend vorausgesetzt).




  Unterstützte Datentypen & Best Practices:

  Für die einzelnen Felder innerhalb von properties solltest du ausschließlich
  die primitiven JSON-Datentypen verwenden:
  - "string": Für IDs, Namen, Texte.
    - Tipp: Nutze "enum" (z. B. ["on", "off"]), wenn nur feste Werte erlaubt sind. Das verhindert Halluzinationen bei der KI.
  - "boolean": Für Wahrheitswerte (true / false), z. B. für einen An/Aus-Schalter.
  - "integer" / "number": Für Ganzzahlen (z. B. Helligkeit 0 bis 100) bzw. Fließkommazahlen (z. B. Zieltemperatur 21.5). Unterstützt minimum und maximum.
  - "array": Für Listen, immer kombiniert mit "items": { "type": "..." }.
  - "object": Für verschachtelte Strukturen (möglichst vermeiden, wenn flache Parameter reichen).
  Wichtig für die KI-Steuerung: Gib jedem einzelnen Property eine präzise description. Die KI liest diese Beschreibungen, um zu verstehen, welches Format (z. B. "light_livingroom_1") erwartet wird.
    *)



  result := true;
End;

Function TMCPServer.CreateErrorResponce(aMessage: String; aCode: Integer;
  Const aID: TJSONValue): TJSONObj;
Var
  jn: TJSONNode;
Begin
  result := TJSONNode.Create;
  TJSONNode(result).AddObj(TJSONValue.Create('jsonrpc', '2.0', true));
  If assigned(aID) Then
    TJSONNode(result).AddObj(aID);
  jn := TJSONNode.Create;
  TJSONNode(result).AddObj(TJSONNodeObj.Create('error', jn));
  jn.AddObj(TJSONValue.Create('code', inttostr(aCode), false));
  jn.AddObj(TJSONValue.Create('message', aMessage, True));
End;

Constructor TMCPServer.Create(Const aTCPConnection: TLTcp);
Begin
  Inherited Create;
  FillChar(fCapabilities, sizeof(fCapabilities), False);
  fisInitialized := false;
  fServer := TRestServer.Create(aTCPConnection);
  fServer.RegisterPostHandler('/mcp', @OnMCPRequest, @CheckMCPRequest);
  fParser := TJSONParser.Create;
  fTools := Nil;
  fPrompts := Nil;
End;

Destructor TMCPServer.Destroy;
Var
  i: Integer;
Begin
  fServer.free;
  fServer := Nil;
  fParser.free;
  fParser := Nil;
  For i := 0 To high(fTools) Do Begin
    fTools[i].Shema.Free;
  End;
  setlength(fTools, 0);
  For i := 0 To high(fPrompts) Do Begin
    If assigned(fPrompts[i].Arguments) Then
      fPrompts[i].Arguments.free;
    fPrompts[i].Messages.free;
  End;
  setlength(fPrompts, 0);
End;

Procedure TMCPServer.CallAction;
Begin
  fServer.CallAction;
End;

Function TMCPServer.RegisterTool(aName, aDescription: String; aShema: TJSONObj;
  aCallback: TMCPToolCallback; aRequiresAuth: Boolean): Boolean;
Begin
  result := false;

  // TODO: checken ob das shema überhaupt gültig ist ggf ein Fehler erzeugen.

  result := true;
  fCapabilities.tools := true;

  setlength(fTools, high(fTools) + 2);
  fTools[high(fTools)].Name := lowercase(aName);
  fTools[high(fTools)].Description := aDescription;
  fTools[high(fTools)].Shema := aShema;
  fTools[high(fTools)].Callback := aCallback;
  fTools[high(fTools)].RequiresAuth := aRequiresAuth;
End;

Function TMCPServer.RegisterPrompt(Const aMCPPrompt: TMCPPrompt): Boolean;
Begin
  result := false;
  // 1. Prüfen auf Gültigkeit
  // 2. Verhindern dass Doppelte eingefügt werden können
  fCapabilities.prompts := true;
  setlength(fPrompts, high(fPrompts) + 2);
  fPrompts[high(fPrompts)] := aMCPPrompt;
End;

Function TMCPServer.Listen(aPort: Word; aServerInfo: TServerInfo;
  Const aInterface: String): Boolean;
Begin
  CheckConfiguration;
  fServerInfo := aServerInfo;
  result := fServer.Listen(aPort, aInterface);
End;

End.

