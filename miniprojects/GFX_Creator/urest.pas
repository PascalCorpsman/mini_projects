(******************************************************************************)
(* uRest.pas                                                       11.08.2025 *)
(*                                                                            *)
(* Version     : 0.08                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Implementation of a REST server  and client                  *)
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
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : 0.01 - Initial version (server)                              *)
(*               0.02 - Initial version (client)                              *)
(*               0.03 - ADD HTTPHeader to getHandler                          *)
(*               0.04 - support more detailed post results                    *)
(*               0.05 - support post with no params                           *)
(*               0.06 - connected property for TRestClient                    *)
(*               0.07 - Cleanup and add 202                                   *)
(*               0.08 - Optional interface parameter for TRestServer.Listen   *)
(*               0.09 - Decode chunked HTTP message bodies                    *)
(*                                                                            *)
(******************************************************************************)

Unit urest;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, lnet, uJSON;

Const
  // All codes supported by "CodetoHTTPString", new codes must be added there too.
  HTTP_OK = 200;
  HTTP_Created = 201;
  HTTP_Accepted = 202;
  HTTP_No_Content = 204;
  HTTP_Not_Modified = 304;
  HTTP_Bad_Request = 400;
  HTTP_Unauthorized = 401;
  HTTP_Forbidden = 403;
  HTTP_Not_Found = 404;
  HTTP_Method_Not_Allowed = 405;
  HTTP_Conflict = 409;
  HTTP_Unprocessable_Entity = 422;
  HTTP_Internal_Server_Error = 500;
  HTTP_Not_Implemented = 501;

Type

  TPostResult = Record
    HTTPCode: Integer; // Supported are all in "CodetoHTTPString", if you need more you need to adjust that function !
    Content: TJSONObj; // If Nil HTTP-Code needs to be 202, 204 or 304 !
  End;

  TOnReceiveHTTPDocument = Procedure(Sender: TObject; Const Header: TStrings; Body: TStrings) Of Object;

  (*
   * Theoretisch könnte man die HTTP Header mit durchreichen, das gäbe dann die Möglichkeit "Cookies" zu setzen
   * -> Dann wäre das ganze nicht Stateless, aber die bisherige Anforderung hat dies nicht benötigt.
   *)
  TGetHandler = Function(Sender: TObject; Const aPath: String; Const HTTPHeader: tstrings): TJSONobj Of Object;
  TPostHandler = Function(Sender: TObject; Const aPath: String; Const aContent: TJSONObj): TPostResult Of Object;
  // Return zero to proceed, or an HTTP error before JSON parsing.
  TPostRequestCheck = Function(Const aMethod: String; Const aHeader: TStrings): Integer Of Object;

  TOnGetResultCallback = Procedure(Sender: TObject; Const aPath: String; Const aContent: TJSONObj) Of Object;
  TOnPostResultCallback = Procedure(Sender: TObject; Const aPath: String; aResult: TJSONObj) Of Object;

  THTTPReceivingState = (
    rsHeader,
    rsBody,
    rsChunkSize,
    rsChunkData,
    rsChunkDataCR,
    rsChunkDataLF,
    rsChunkTrailers
    );

  { THTTPReceiver }

  THTTPReceiver = Class // Simple HTTP Decoder Class // TODO: Auslagern in eine Eigene File
  private
    fHTTPReceivingState: THTTPReceivingState;
    fHeader: TStringList;
    fBody: TStringList; // TODO: Das wäre als TMemoryStream wahrscheinlich Sinnvoller !
    fBodyByteCount: integer;
    fChunkBytesRemaining: Integer;
    fBodyBuffer: String;
    fActualReceivedLine: String;
    fHasFramingError: Boolean;
    Procedure Reset;
    Procedure EvaluateReceivedHeader;
    Procedure ReceiveChunkLine(aData: Byte);
    Procedure CompleteDocument;
  public
    UserData: Pointer;
    OnReceiveHTTPDocument: TOnReceiveHTTPDocument;
    Property HasFramingError: Boolean read fHasFramingError;

    Constructor Create; virtual;
    Destructor Destroy; override;

    Procedure ReceiveByte(aData: Byte);
  End;

  (*
   * Daten, welche an den Socket gebunden werden (REST Server)
   *)
  TUserData = Record
    HTTPReceiver: THTTPReceiver; // Aktueller Empfangspuffer
    Socket: TLSocket; // Pointer auf den Besitzer Socket
    // Sende / Out Buffer
    OutBuffer: TMemoryStream;
    OutBuffPos: Int64;
    UseCount: Integer;
    Detached: Boolean;
    CloseAfterSend: Boolean;
  End;

  PUserData = ^TUserData;

  TGetPath = Record
    Path: String;
    Handler: TGetHandler;
  End;

  TPostPath = Record
    Path: String;
    Handler: TPostHandler;
    Check: TPostRequestCheck;
  End;

  { TRestServer }

  TRestServer = Class
  private
    fTCPConnection: TLTcp;
    (*
     * Captured Events
     *)
    FOnAccept_Captured: TLSocketEvent;
    FOnDisconnect_Captured: TLSocketEvent;
    FOnError_Captured: TLSocketErrorEvent;
    FOnReceive_Captured: TLSocketEvent;
    FOnCanSend_Captured: TLSocketEvent;

    fGetPaths: Array Of TGetPath;
    fPostPaths: Array Of TPostPath;

    Procedure OnAccept(aSocket: TLSocket);
    Procedure OnDisconnect(aSocket: TLSocket);
    Procedure OnError(Const msg: String; aSocket: TLSocket);

    Procedure OnCanSend(aSocket: TLSocket);
    Procedure OnReceive(aSocket: TLSocket);

    Procedure OnReceiveHTTPDocument(Sender: TObject; Const Header: TStrings; Body: TStrings);
    Function CheckPostRequest(Const aMethod: String; Const aHeader: TStrings;
      Const aSocket: TLSocket): Boolean;

    Procedure RegisterSocket(aSocket: TLSocket);
    Procedure UnRegisterSocket(aSocket: TLSocket);
    Procedure FinishSocketUse(aData: PUserData);
    Procedure FreeSocketData(aData: PUserData);

    Procedure HandleGetCommand(Const Header: TStrings; Const aSocket: TLSocket);
    Procedure HandlePostCommand(Const Header, Body: TStrings; Const aSocket: TLSocket);

    Procedure SendResponce(HTTPCode: Integer; Const Body: String; Const aSocket: TLSocket;
      Const aAllowedMethods: String = '');
  public
    (*
     * OnAccept, OnDisconnect, OnError, dürfen von "außen" genutzt werden (indem sie vorher initialisiert werden)
     * aTCPConnection wird nicht freigegeben !
     *)
    Constructor Create(Const aTCPConnection: TLTcp); virtual;
    Destructor Destroy(); override;

    Procedure CallAction; // Ruft die Callaction der TCP-Komponente auf (nur notwendig, wenn keine LCL variante verwendet wird.)

    Procedure RegisterGetHandler(Const aGetPath: String; Const aHandler: TGetHandler);
    Procedure RegisterPostHandler(Const aPostPath: String; Const aHandler: TPostHandler;
      Const aCheck: TPostRequestCheck = Nil);

    // aInterface is the local address to listen on, use '127.0.0.1' to accept only connections from the own computer.
    Function Listen(aPort: integer; Const aInterface: String = LADDR_ANY): Boolean;
    Procedure DisConnect(Const Forced: Boolean);
  End;

  TStatus = (sIdle, sGet, sPost); // Für den Client, könnte auch Private sein ..

  { TRestClient }

  TRestClient = Class
  private
    fConnected: Boolean;
    fhttpReceiver: THTTPReceiver;
    fStatus: TStatus;
    fTCPConnection: TLTcp;

    FOnConnect_Captured: TLSocketEvent;
    FOnDisconnect_Captured: TLSocketEvent;
    FOnError_Captured: TLSocketErrorEvent;

    Procedure OnConnect(aSocket: TLSocket);
    Procedure OnDisconnect(aSocket: TLSocket);
    Procedure OnError(Const msg: String; aSocket: TLSocket);
    //Procedure OnCanSend(aSocket: TLSocket); -- Eigentlich können wir uns das sparen, weil die Lnet Komponente einen 64K Puffer hat und der Reichen müsste, sonst muss das rein wie beim Server
    Procedure OnReceive(aSocket: TLSocket);

    Procedure OnReceiveHTTPDocument(Sender: TObject; Const Header: TStrings; Body: TStrings);
    // Schaut ob noch Callbacks offen sind und Sendet an diese die msg
    Procedure HandleMessage(Const msg: String);
  private
    (*
     * Get
     *)
    fGetCallback: TOnGetResultCallback;
    fGetPath: String;
    Procedure HandleGetCommand(Const Header, Body: TStrings);
  private
    (*
     * Post
     *)
    fPostCallback: TOnPostResultCallback;
    fPostPath: String;
    Procedure HandlePostCommand(Const Header, Body: TStrings);
  public
    Property Connected: Boolean read fConnected;
    (*
     * OnConnect, OnDisconnect, OnError, dürfen von "außen" genutzt werden (indem sie vorher initialisiert werden)
     * aTCPConnection wird nicht freigegeben !
     *)
    Constructor Create(Const aTCPConnection: TLTcp); virtual;
    Destructor Destroy(); override;

    Procedure CallAction; // Ruft die Callaction der TCP-Komponente auf (nur notwendig, wenn keine LCL variante verwendet wird.)

    Function Get(Const Path: String; Const Callback: TOnGetResultCallback): Boolean;
    Function Post(Const Path: String; Const Data: TJSONObj; Const Callback: TOnPostResultCallback): Boolean;

    Function Connect(IP: String; Port: integer): Boolean;
    Procedure DisConnect(Const Forced: Boolean);
  End;

  TUriParameter = Record
    Name: String;
    Value: String;
  End;

  TUriParameters = Array Of TUriParameter;

  (*
   * In: "param1=value&param2=Value%20with%20Spaces
   *
   * Out:
   * Array of parsed Uri Parameters
   *)
Function ParseQueryParams(Const Query: String): TUriParameters;

Implementation

Uses math;

Const
  CRT = #13#10;

Procedure Nop; // Debug Only ..
Begin

End;

Function DecodeURLElement(Const S: String): String; // Created by Microsoft Copilot
Var
  I: Integer;
  Hex: String;
  Code: Integer;
Begin
  Result := '';
  I := 1;
  While I <= Length(S) Do Begin
    Case S[I] Of
      '+':
        Result := Result + ' '; // plus becomes space
      '%': Begin
          If (I + 2 <= Length(S)) Then Begin
            Hex := Copy(S, I + 1, 2);
            If TryStrToInt('$' + Hex, Code) Then
              Result := Result + Chr(Code)
            Else
              Result := Result + '%' + Hex; // invalid hex, keep as-is
            Inc(I, 2); // skip hex chars
          End
          Else
            Result := Result + '%'; // lone '%' at end
        End;
    Else
      Result := Result + S[I];
    End;
    Inc(I);
  End;
End;

Function ParseQueryParams(Const Query: String): TUriParameters;
Var
  Pair, Pairs: TStringArray;
  i: Integer;
Begin
  result := Nil;
  pairs := query.Split('&');
  setlength(result, length(Pairs));
  For i := 0 To high(Pairs) Do Begin
    pair := pairs[i].Split('=');
    result[i].Name := DecodeURLElement(pair[0]);
    If length(pair) > 1 Then Begin
      result[i].Value := DecodeURLElement(pair[1]);
    End
    Else Begin
      result[i].Value := '';
    End;
  End;
End;

Function CodetoHTTPString(code: Integer): String;
Begin
  result := '';
  Case code Of
    HTTP_OK: result := '200 OK';
    HTTP_Created: result := '201 Created';
    HTTP_Accepted: result := '202 Accepted';
    HTTP_No_Content: result := '204 No Content';

    HTTP_Not_Modified: result := '304 Not Modified';

    HTTP_Bad_Request: result := '400 Bad Request';
    HTTP_Unauthorized: result := '401 Unauthorized';
    HTTP_Forbidden: result := '403 Forbidden';
    HTTP_Not_Found: result := '404 Not Found';
    HTTP_Method_Not_Allowed: result := '405 Method Not Allowed';
    HTTP_Conflict: result := '409 Conflict';
    HTTP_Unprocessable_Entity: result := '422 Unprocessable Entity';

    HTTP_Internal_Server_Error: result := '500 Internal Server Error';
    HTTP_Not_Implemented: result := '501 Not Implemented';
  Else Begin
      Raise exception.create('CodetoHTTP: Error, unknown code: ' + inttostr(code));
    End;
  End;
End;

(*
 * Prüft ab, ob der zugehörige HTTPCpde pasend zum "Content" ist, ..
 *)

Function CheckHTTPCodeAndResultContent(HTTPCode: Integer; Const Content: Boolean): Boolean;
Begin
  result := true;
  (*
   * Liste aller HTTP-Codes die keinen Content haben dürfen!
   *)
  If (
    (HTTPCode = HTTP_Accepted)
    Or (HTTPCode = HTTP_No_Content)
    Or (HTTPCode = HTTP_Not_Modified)
    ) And (Content) Then Begin
    result := false;
  End;
  (*
   * Liste aller HTTP-Codes die einen Content haben müssen !
   * Gemäß HTTP-Spec. sind die eigentlich alle Optional, aber
   * der hier liegende Code wurde mit VS-Code Thunder Client
   * gegen geprüft und zumindest Thunder Client, hat bei den
   * folgenden einen Body "verlangt".
   *)
  If (
    (HTTPCode = HTTP_OK)
    Or (HTTPCode = HTTP_Bad_Request)
    Or (HTTPCode = HTTP_Not_Found)
    Or (HTTPCode = HTTP_Method_Not_Allowed)
    Or (HTTPCode = HTTP_Unprocessable_Entity)
    Or (HTTPCode = HTTP_Not_Implemented)
    ) And (Not Content) Then Begin
    result := false;
  End;
End;

{ THTTPReceiver }

Function TryParseBodySize(Const Value: String; Radix: Integer; Out Size: Integer): Boolean;
Var
  C: Char;
  Digit: Integer;
Begin
  Size := 0;
  If Value = '' Then Exit(False);
  For C In Value Do Begin
    Case C Of
      '0'..'9': Digit := Ord(C) - Ord('0');
      'a'..'f': Digit := Ord(C) - Ord('a') + 10;
      'A'..'F': Digit := Ord(C) - Ord('A') + 10;
    Else
      Exit(False);
    End;
    If (Digit >= Radix) Or (Size > (MaxInt - Digit) Div Radix) Then Exit(False);
    Size := Size * Radix + Digit;
  End;
  Result := True;
End;

Constructor THTTPReceiver.Create;
Begin
  Inherited Create;
  OnReceiveHTTPDocument := Nil;
  fHeader := TStringList.create;
  fBody := TStringList.create;
  UserData := Nil;
  Reset;
End;

Destructor THTTPReceiver.Destroy;
Begin
  fHeader.Free;
  fBody.Free;
End;

Procedure THTTPReceiver.Reset;
Begin
  fHTTPReceivingState := rsHeader;
  fHeader.Clear;
  fBody.Clear;
  fActualReceivedLine := '';
  fBodyByteCount := 0;
  fChunkBytesRemaining := 0;
  fBodyBuffer := '';
  fHasFramingError := False;
End;

Procedure THTTPReceiver.EvaluateReceivedHeader;
Var
  I, Colon, ContentLength: Integer;
  Name, Value: String;
  HasContentLength, Chunked: Boolean;
Begin
  If fHeader.Count = 0 Then Begin
    fHasFramingError := True;
    Exit;
  End;
  ContentLength := 0;
  HasContentLength := False;
  Chunked := False;
  fActualReceivedLine := '';
  For I := 1 To fHeader.Count - 1 Do Begin
    Colon := Pos(':', fHeader[I]);
    If Colon = 0 Then Continue;
    Name := Trim(Copy(fHeader[I], 1, Colon - 1));
    Value := Trim(Copy(fHeader[I], Colon + 1, MaxInt));
    If SameText(Name, 'Content-Length') Then Begin
      If HasContentLength Or Not TryParseBodySize(Value, 10, ContentLength) Then Begin
        fHasFramingError := True;
        Exit;
      End;
      HasContentLength := True;
    End
    Else If SameText(Name, 'Transfer-Encoding') Then Begin
      If Chunked Or Not SameText(Value, 'chunked') Then Begin
        fHasFramingError := True;
        Exit;
      End;
      Chunked := True;
    End;
  End;
  If Chunked And HasContentLength Then Begin
    fHasFramingError := True;
    Exit;
  End;
  If Chunked Then
    fHTTPReceivingState := rsChunkSize
  Else If ContentLength = 0 Then
    CompleteDocument
  Else Begin
    fHTTPReceivingState := rsBody;
    SetLength(fBodyBuffer, ContentLength);
  End;
End;

Procedure THTTPReceiver.CompleteDocument;
Begin
  If Assigned(OnReceiveHTTPDocument) Then Begin
    fBody.Text := Copy(fBodyBuffer, 1, fBodyByteCount);
    OnReceiveHTTPDocument(Self, fHeader, fBody);
  End;
  Reset;
End;

Procedure THTTPReceiver.ReceiveChunkLine(aData: Byte);
Const
  MaxChunkLineLength = 8192;
Var
  Extension, LineLength: Integer;
Begin
  fActualReceivedLine := fActualReceivedLine + Chr(aData);
  LineLength := Length(fActualReceivedLine);
  If LineLength > MaxChunkLineLength Then Begin
    fHasFramingError := True;
    Exit;
  End;
  If aData <> 10 Then Exit;
  If (LineLength < 2) Or (fActualReceivedLine[LineLength - 1] <> #13) Then Begin
    fHasFramingError := True;
    Exit;
  End;
  SetLength(fActualReceivedLine, LineLength - 2);
  If fHTTPReceivingState = rsChunkTrailers Then Begin
    // Trailers are consumed, not merged into the original request headers.
    If fActualReceivedLine = '' Then CompleteDocument
    Else If Pos(':', fActualReceivedLine) <= 1 Then fHasFramingError := True;
  End
  Else Begin
    Extension := Pos(';', fActualReceivedLine);
    If Extension > 0 Then
      fActualReceivedLine := TrimRight(Copy(fActualReceivedLine, 1, Extension - 1));
    If Not TryParseBodySize(fActualReceivedLine, 16, fChunkBytesRemaining) Or
      (fChunkBytesRemaining > MaxInt - fBodyByteCount) Then
      fHasFramingError := True
    Else If fChunkBytesRemaining = 0 Then
      fHTTPReceivingState := rsChunkTrailers
    Else
      fHTTPReceivingState := rsChunkData;
  End;
  fActualReceivedLine := '';
End;

Procedure THTTPReceiver.ReceiveByte(aData: Byte);
Begin
  If fHasFramingError Then Exit;
  Case fHTTPReceivingState Of
    rsHeader: Begin
        fActualReceivedLine := fActualReceivedLine + chr(aData);
        If length(fActualReceivedLine) >= 2 Then Begin
          // Gemäß Spec ist der Header Vollständig empfangen, sobald eine "Leerzeile" empfangen wurde
          If fActualReceivedLine = CRT Then Begin
            EvaluateReceivedHeader;
            exit;
          End;
          // Jede Empfangene Zeile wird dem Header angefügt
          If (fActualReceivedLine[length(fActualReceivedLine) - 1] = #13) And
          (fActualReceivedLine[length(fActualReceivedLine)] = #10) Then Begin
            fHeader.Add(trim(fActualReceivedLine));
            fActualReceivedLine := '';
          End;
        End;
      End;
    rsBody: Begin
        Inc(fBodyByteCount);
        fBodyBuffer[fBodyByteCount] := Chr(aData);
        If fBodyByteCount = Length(fBodyBuffer) Then CompleteDocument;
      End;
    rsChunkSize, rsChunkTrailers: ReceiveChunkLine(aData);
    rsChunkData: Begin
        If fBodyByteCount = Length(fBodyBuffer) Then
          SetLength(fBodyBuffer, Min(Int64(MaxInt), Max(Int64(1024), Int64(fBodyByteCount) * 2)));
        Inc(fBodyByteCount);
        fBodyBuffer[fBodyByteCount] := Chr(aData);
        Dec(fChunkBytesRemaining);
        If fChunkBytesRemaining = 0 Then fHTTPReceivingState := rsChunkDataCR;
      End;
    rsChunkDataCR: Begin
        If aData = 13 Then fHTTPReceivingState := rsChunkDataLF
        Else fHasFramingError := True;
      End;
    rsChunkDataLF: Begin
        If aData = 10 Then fHTTPReceivingState := rsChunkSize
        Else fHasFramingError := True;
      End;
  End;
End;

{ TRestServer }

Constructor TRestServer.Create(Const aTCPConnection: TLTcp);
Begin
  fTCPConnection := aTCPConnection;
  // Retten der alten Events
  FOnAccept_Captured := fTCPConnection.OnAccept;
  FOnDisconnect_Captured := fTCPConnection.OnDisconnect;
  FOnError_Captured := fTCPConnection.OnError;
  FOnReceive_Captured := fTCPConnection.OnReceive;
  FOnCanSend_Captured := fTCPConnection.OnCanSend;

  // Einhängen unserer Komponente
  fTCPConnection.OnAccept := @OnAccept;
  fTCPConnection.OnDisconnect := @OnDisconnect;
  fTCPConnection.OnReceive := @OnReceive;
  fTCPConnection.OnCanSend := @OnCanSend;
  fTCPConnection.OnError := @OnError;
  fGetPaths := Nil;
  fPostPaths := Nil;
End;

Destructor TRestServer.Destroy;
Begin
  DisConnect(true);

  fTCPConnection.OnAccept := FOnAccept_Captured;
  fTCPConnection.OnDisconnect := FOnDisconnect_Captured;
  fTCPConnection.OnError := FOnError_Captured;
  fTCPConnection.OnReceive := FOnReceive_Captured;
  fTCPConnection.OnCanSend := FOnCanSend_Captured;
  fTCPConnection := Nil;
End;

Procedure TRestServer.OnAccept(aSocket: TLSocket);
Begin
  RegisterSocket(aSocket);
  If assigned(FOnAccept_Captured) Then FOnAccept_Captured(aSocket);
End;

Procedure TRestServer.OnDisconnect(aSocket: TLSocket);
Begin
  UnRegisterSocket(aSocket);
  If assigned(FOnDisconnect_Captured) Then FOnDisconnect_Captured(aSocket);
End;

Procedure TRestServer.OnError(Const msg: String; aSocket: TLSocket);
Begin
  UnRegisterSocket(aSocket);
  If assigned(FOnError_Captured) Then FOnError_Captured(msg, aSocket);
End;

Procedure TRestServer.OnCanSend(aSocket: TLSocket);
Var
  pu: PUserData;
  Data: Array[0..1023] Of byte;
  send, cnt: Integer;
Begin
  If aSocket.ConnectionStatus <> scConnected Then Exit;
  data[0] := 0; // Totaler Quatsch, aber beruhigt den Compiler ;)
  pu := aSocket.UserData;
  If Not Assigned(pu) Then Exit;
  Inc(pu^.UseCount);
  Try
    pu^.OutBuffer.Position := pu^.OutBuffPos;
    While Not pu^.Detached And (pu^.OutBuffPos < pu^.OutBuffer.Size) Do Begin
      cnt := pu^.OutBuffer.Read(data, min(1024, pu^.OutBuffer.Size - pu^.OutBuffPos));
      If cnt <= 0 Then Break;
      send := fTCPConnection.Send(data, cnt, aSocket);
      If send <= 0 Then Break;
      Inc(pu^.OutBuffPos, send);
    End;
    If Not pu^.Detached And pu^.CloseAfterSend And
      (pu^.OutBuffPos = pu^.OutBuffer.Size) Then Begin
      UnRegisterSocket(aSocket);
      aSocket.Disconnect(True);
    End;
  Finally
    FinishSocketUse(pu);
  End;
End;

Procedure TRestServer.OnReceive(aSocket: TLSocket);
Var
  buffer: Array[0..1023] Of byte;
  pu: PUserData;
  cnt, i: Integer;
Begin
  If Not assigned(aSocket.UserData) Then Begin
    OnError('Error, no userdata pointer set.', aSocket);
    aSocket.Disconnect(true);
    exit;
  End;
  pu := aSocket.UserData;
  Inc(pu^.UseCount);
  Try
    While Not pu^.Detached And Not pu^.CloseAfterSend Do Begin
      cnt := aSocket.Get(buffer[0], length(buffer));
      If (cnt <= 0) Or pu^.Detached Then Break;
      For i := 0 To cnt - 1 Do Begin
        pu^.HTTPReceiver.ReceiveByte(buffer[i]);
        If pu^.Detached Then Break;
        If pu^.HTTPReceiver.HasFramingError Then Begin
          pu^.CloseAfterSend := True;
          SendResponce(HTTP_Bad_Request, '{"error":"Invalid HTTP message framing"}', aSocket);
          Break;
        End;
      End;
    End;
  Finally
    FinishSocketUse(pu);
  End;
End;

Procedure TRestServer.OnReceiveHTTPDocument(Sender: TObject;
  Const Header: TStrings; Body: TStrings);
Var
  Pu: PUserData;
  CMD: String;
Begin
  pu := THTTPReceiver(Sender).UserData;
  // Auslesen des "Commands" aus der 1. Header Zeile
  cmd := uppercase(copy(Header[0], 1, pos(' ', header[0]) - 1));
  If Not CheckPostRequest(cmd, Header, pu^.Socket) Then Exit;
  Case cmd Of
    'GET': HandleGetCommand(Header, pu^.Socket);
    'POST': HandlePostCommand(Header, Body, pu^.Socket);
  Else Begin
      // Error, unknown CMD
      // TODO: der Allow Tag ist nun verloren gegangen :/
      SendResponce(
        HTTP_Method_Not_Allowed,
        '{"error": ' + StringToJsonString('Method ' + cmd + ' is not supported for this resource') + '}',
        pu^.Socket
        );
      //SendResponceString(
      //  // HTTP Header
      //  'HTTP/1.1 ' + CodetoHTTP(405) + CRT +
      //  'Content-Type: application/json' + CRT +
      //  'Content-Length: ' + inttostr(length(js)) + CRT +
      //  // TODO: hier müssen mit weiteren Kommas, die 'Cases' von oben mit angefügt werden ;)
      //  'Allow: GET, POST' + CRT +
      //  CRT +
      //  // HTTP Body
      //  js
      //  , pu^.Socket);
    End;
  End;
End;

Function TRestServer.CheckPostRequest(Const aMethod: String; Const aHeader: TStrings;
  Const aSocket: TLSocket): Boolean;
Var
  Route: TPostPath;
  Path, Allowed: String;
  Separator, Code: Integer;
Begin
  Result := True;
  Path := Trim(Copy(aHeader[0], Length(aMethod) + 1, MaxInt));
  Separator := Pos(' ', Path);
  If Separator > 0 Then SetLength(Path, Separator - 1);
  Separator := Pos('?', Path);
  If Separator > 0 Then SetLength(Path, Separator - 1);
  For Route In fPostPaths Do Begin
    If Not Assigned(Route.Check) Or Not SameText(Route.Path, Path) Then Continue;
    Code := Route.Check(aMethod, aHeader);
    If Code = 0 Then Exit;
    Allowed := '';
    If Code = HTTP_Method_Not_Allowed Then Allowed := 'POST';
    SendResponce(Code, '{"error":' + StringToJsonString(CodetoHTTPString(Code)) + '}',
      aSocket, Allowed);
    Exit(False);
  End;
End;

Procedure TRestServer.RegisterSocket(aSocket: TLSocket);
Var
  pu: PUserData;
Begin
  new(pu);
  pu^.Socket := aSocket;
  pu^.HTTPReceiver := THTTPReceiver.Create;
  pu^.HTTPReceiver.UserData := pu;
  pu^.HTTPReceiver.OnReceiveHTTPDocument := @OnReceiveHTTPDocument;
  pu^.OutBuffer := TMemoryStream.Create;
  pu^.OutBuffPos := 0;
  pu^.UseCount := 0;
  pu^.Detached := False;
  pu^.CloseAfterSend := False;
  aSocket.UserData := pu;
End;

Procedure TRestServer.UnRegisterSocket(aSocket: TLSocket);
Var
  pu: PUserData;
Begin
  If Assigned(aSocket) And Assigned(aSocket.UserData) Then Begin
    pu := aSocket.UserData;
    aSocket.UserData := Nil;
    // lNet can call OnError synchronously from Send or Get.
    pu^.Detached := True;
    If pu^.UseCount = 0 Then FreeSocketData(pu);
  End;
End;

Procedure TRestServer.FinishSocketUse(aData: PUserData);
Begin
  Dec(aData^.UseCount);
  If aData^.Detached And (aData^.UseCount = 0) Then FreeSocketData(aData);
End;

Procedure TRestServer.FreeSocketData(aData: PUserData);
Begin
  aData^.HTTPReceiver.Free;
  aData^.OutBuffer.Free;
  Dispose(aData);
End;

Procedure TRestServer.HandleGetCommand(Const Header: TStrings;
  Const aSocket: TLSocket);
Var
  Path: String;
  i: Integer;
  j: TJSONobj;
Begin
  // 1. Extrahieren der Path
  Path := Uppercase(header[0]);
  Path := trim(copy(Path, 4, length(Path))); // "Get " abschneiden
  If pos(' ', Path) <> 0 Then Begin // einen ggf. Suffix abschneiden (typisch "HTTP/1.1")
    Path := copy(Path, 1, pos(' ', Path) - 1);
  End;
  // Abschneiden aller ggf mit übergebenen Parameter
  If pos('?', path) <> 0 Then Begin
    path := copy(path, 1, pos('?', path) - 1);
  End;
  // 2. Suchen ob der Pfad registriert ist
  For i := 0 To high(fGetPaths) Do Begin
    If fGetPaths[i].path = Path Then Begin
      j := fGetPaths[i].Handler(self, Path, Header);
      SendResponce(HTTP_OK, j.ToString(), aSocket);
      j.free;
      exit;
    End;
  End;
  // Fehler code unknown Path ..
  SendResponce(
    HTTP_Not_Found,
    '{"error":' + StringToJsonString('Path ' + Path + ' not found') + '}',
    aSocket
    );
End;

Procedure TRestServer.HandlePostCommand(Const Header, Body: TStrings;
  Const aSocket: TLSocket);
Var
  jp: TJSONParser;
  j: TJSONObj;
  jn: TJSONNode;
  Path, URI: String;
  i: Integer;
  IsURLEncoded: Boolean;
  params: TUriParameters;
  PostRes: TPostResult;
Begin
  // 1. Extrahieren der Path
  Path := Uppercase(header[0]);
  Path := trim(copy(Path, 5, length(Path))); // "POST " abschneiden
  If pos(' ', Path) <> 0 Then Begin // einen ggf. Suffix abschneiden (typisch "HTTP/1.1")
    Path := copy(Path, 1, pos(' ', Path) - 1);
  End;
  If pos('?', path) <> 0 Then Begin
    IsURLEncoded := true;
    // Die URI ist Case Sensitive -> Deswegen wird sie hier noch mal neu vom Header gelesen..
    URI := copy(header[0], pos('?', header[0]) + 1, length(header[0]));
    If pos(' ', URI) <> 0 Then Begin // einen ggf. Suffix abschneiden (typisch "HTTP/1.1")
      URI := copy(URI, 1, pos(' ', URI) - 1);
    End;
    path := copy(path, 1, pos('?', Path) - 1);
  End
  Else Begin
    IsURLEncoded := false;
  End;
  // Erstellen der Parameter als JSON
  If IsURLEncoded Then Begin
    params := ParseQueryParams(URI);
    // Umwandeln der URi in ein Json Ding, so dass das nach außen Einheitlich ist ;)
    jn := TJSONNode.Create;
    For i := 0 To high(params) Do Begin
      jn.AddObj(TJSONValue.Create(params[i].Name, params[i].Value, true));
    End;
    j := jn;
  End
  Else Begin
    jp := TJSONParser.Create;
    jp.SupportJSON5Comments := true; // Ka ob das Sinnvoll ist, aber so ist es auf jeden Fall "Robuster"
    j := Nil;
    Try
      j := jp.Parse(Body.Text);
    Except
      // Fehler Anfrage nicht Parsbar
      SendResponce(
        HTTP_Bad_Request, '{"error":' + StringToJsonString('Post ' + Path + ' without valid data') + '}',
        aSocket
        );
      exit;
    End;
    jp.Free;
  End;
  // Suchen eines Passenden Handlers für den Pfad
  For i := 0 To high(fPostPaths) Do Begin
    If fPostPaths[i].Path = path Then Begin
      PostRes := fPostPaths[i].Handler(self, Path, j);
      If assigned(PostRes.Content) Then Begin
        SendResponce(PostRes.HTTPCode, PostRes.Content.ToString(), aSocket);
        PostRes.Content.Free;
      End
      Else Begin
        SendResponce(PostRes.HTTPCode, '', aSocket);
      End;
      If assigned(j) Then j.free;
      exit;
    End;
  End;
  If assigned(j) Then j.free;
  // Fehler kein Handler definiert
  SendResponce(
    HTTP_Not_Implemented,
    '{"error":' + StringToJsonString('No handler for path ' + Path) + '}',
    aSocket
    );
End;

Procedure TRestServer.SendResponce(HTTPCode: Integer; Const Body: String;
  Const aSocket: TLSocket; Const aAllowedMethods: String);
Var
  Pu: PUserData;
  Header, res: String;
Begin
  pu := aSocket.UserData;
  If Not Assigned(pu) Then Exit;
  Header := 'HTTP/1.1 ' + CodetoHTTPString(HTTPCode) + CRT;
  If pu^.CloseAfterSend Then Header := Header + 'Connection: close' + CRT;
  If aAllowedMethods <> '' Then Header := Header + 'Allow: ' + aAllowedMethods + CRT;
  If Not CheckHTTPCodeAndResultContent(HTTPCode, Body <> '') Then Begin
    Raise exception.create('Error, HTTPCode and body are not compatible, see "CheckHTTPCodeAndResultContent" for more details.');
  End;
  If Body <> '' Then Begin
    Header := Header +
      'Content-Type: application/json' + CRT +
      'Content-Length: ' + inttostr(length(Body)) + CRT;
    res :=
      Header + CRT +
      Body
      ;
  End
  Else Begin
    // Bodyless responce
    (*
     * The connection stays open, so without Content-Length a client would
     * read the body until the connection closes (RFC 9112, section 6.3).
     * 204 and 304 never have a body and must not send Content-Length: 0.
     *)
    If (HTTPCode <> HTTP_No_Content) And (HTTPCode <> HTTP_Not_Modified) Then Begin
      Header := Header + 'Content-Length: 0' + CRT;
    End;
    res :=
      Header + CRT
      ;
  End;
  pu^.OutBuffer.Clear;
  pu^.OutBuffer.Write(res[1], length(res));
  pu^.OutBuffPos := 0;
  OnCanSend(aSocket);
End;

Procedure TRestServer.CallAction;
Begin
  fTCPConnection.CallAction;
End;

Procedure TRestServer.RegisterGetHandler(Const aGetPath: String;
  Const aHandler: TGetHandler);
Begin
  // TODO: Doppelte Pfade via exception verhindern
  setlength(fGetPaths, high(fGetPaths) + 2);
  fGetPaths[high(fGetPaths)].path := Uppercase(aGetPath);
  fGetPaths[high(fGetPaths)].Handler := aHandler;
End;

Procedure TRestServer.RegisterPostHandler(Const aPostPath: String;
  Const aHandler: TPostHandler; Const aCheck: TPostRequestCheck);
Begin
  // TODO: Doppelte Pfade via exception verhindern
  setlength(fPostPaths, high(fPostPaths) + 2);
  fPostPaths[high(fPostPaths)].path := Uppercase(aPostPath);
  fPostPaths[high(fPostPaths)].Handler := aHandler;
  fPostPaths[high(fPostPaths)].Check := aCheck;
End;

Function TRestServer.Listen(aPort: integer; Const aInterface: String): Boolean;
Begin
  result := false;
  If (fPostPaths = Nil) And (fGetPaths = Nil) Then Begin
    Raise Exception.Create('Error, no path handler set.');
  End;
  result := fTCPConnection.Listen(aPort, aInterface);
End;

Procedure TRestServer.DisConnect(Const Forced: Boolean);
Begin
  If Not fTCPConnection.Connected Then exit;
  fTCPConnection.IterReset;
  While fTCPConnection.IterNext Do Begin
    If assigned(fTCPConnection.Iterator) Then Begin
      OnDisconnect(fTCPConnection.Iterator);
    End;
  End;
  fTCPConnection.Disconnect(Forced);
End;

{ TRestClient }

Constructor TRestClient.Create(Const aTCPConnection: TLTcp);
Begin
  Inherited create;
  fConnected := false;
  fTCPConnection := aTCPConnection;

  FOnConnect_Captured := fTCPConnection.OnConnect;
  FOnDisconnect_Captured := fTCPConnection.OnDisconnect;
  FOnError_Captured := fTCPConnection.OnError;

  // Einhängen unserer Komponente
  fTCPConnection.OnConnect := @OnConnect;
  fTCPConnection.OnDisconnect := @OnDisconnect;
  fTCPConnection.OnReceive := @OnReceive;
  //fTCPConnection.OnCanSend := @OnCanSend;
  fTCPConnection.OnError := @OnError;

  fStatus := sIdle;
  fhttpReceiver := THTTPReceiver.Create;
  fhttpReceiver.OnReceiveHTTPDocument := @OnReceiveHTTPDocument;
End;

Destructor TRestClient.Destroy;
Begin
  DisConnect(true);

  fTCPConnection.OnConnect := FOnConnect_Captured;
  fTCPConnection.OnDisconnect := FOnDisconnect_Captured;
  fTCPConnection.OnError := FOnError_Captured;

  fhttpReceiver.free;
  fhttpReceiver := Nil;
  fTCPConnection := Nil;
End;

Procedure TRestClient.CallAction;
Begin
  fTCPConnection.CallAction;
End;

Procedure TRestClient.OnReceiveHTTPDocument(Sender: TObject;
  Const Header: TStrings; Body: TStrings);
Begin
  Case fStatus Of
    sGet: HandleGetCommand(header, body);
    sPost: HandlePostCommand(header, body);
  End;
  fStatus := sIdle;
End;

Procedure TRestClient.HandleMessage(Const msg: String);
Var
  jn: TJSONNode;
Begin
  jn := TJSONNode.Create;
  jn.AddObj(TJSONValue.Create('msg', msg, true));
  If assigned(fGetCallback) Then Begin
    fGetCallback(self, fGetPath, jn);
  End;
  fGetCallback := Nil;
  If assigned(fPostCallback) Then Begin
    fPostCallback(self, fPostPath, jn);
  End;
  fPostCallback := Nil;
  jn.free;
  fStatus := sIdle;
End;

Procedure TRestClient.OnConnect(aSocket: TLSocket);
Begin
  fHTTPReceiver.Reset;
  fStatus := sIdle;
  fConnected := true;
  If assigned(FOnConnect_Captured) Then FOnConnect_Captured(aSocket);
End;

Procedure TRestClient.OnDisconnect(aSocket: TLSocket);
Begin
  fConnected := false;
  HandleMessage('lost connection');
  If assigned(FOnDisconnect_Captured) Then FOnDisconnect_Captured(aSocket);
End;

Procedure TRestClient.OnError(Const msg: String; aSocket: TLSocket);
Begin
  fConnected := false;
  HandleMessage(msg);
  If assigned(FOnError_Captured) Then FOnError_Captured(msg, aSocket);
End;

Procedure TRestClient.OnReceive(aSocket: TLSocket);
Var
  buffer: Array[0..1023] Of byte;
  cnt, i: Integer;
Begin
  // Weiter Reichen der Empfangenen Daten an den HTTP Empfänger ..
  cnt := aSocket.Get(buffer[0], length(buffer));
  While cnt <> 0 Do Begin
    For i := 0 To cnt - 1 Do Begin
      fHTTPReceiver.ReceiveByte(buffer[i]);
      If fHTTPReceiver.HasFramingError Then Begin
        HandleMessage('Invalid HTTP response framing');
        aSocket.Disconnect(True);
        Exit;
      End;
    End;
    cnt := aSocket.Get(buffer[0], length(buffer));
  End;
End;

Procedure TRestClient.HandleGetCommand(Const Header, Body: TStrings);
Var
  j: TJSONObj;
  jp: TJSONParser;
Begin
  jp := TJSONParser.Create;
  Try
    j := jp.Parse(Body.Text);
  Except
    j := Nil;
  End;
  jp.free;
  If Not assigned(j) Then Begin
    HandleMessage('Error, got invalid data.');
    exit;
  End;
  fGetCallback(self, fGetPath, j);
  fGetCallback := Nil;
  j.free;
End;

Procedure TRestClient.HandlePostCommand(Const Header, Body: TStrings);
Var
  j: TJSONObj;
  jp: TJSONParser;
  sa: TStringArray;
  HTTPCode: Integer;
Begin
  sa := Header[0].Split(' ');
  HTTPCode := 0;
  If length(sa) > 1 Then HTTPCode := StrToIntDef(sa[1], 0);
  If HTTPCode = HTTP_Not_Modified Then Begin
    HandleMessage('Not Modified');
    exit;
  End;
  // Successful responses without body (e.g. 202 Accepted) have nothing to parse
  If (HTTPCode = HTTP_No_Content) Or
    ((HTTPCode >= 200) And (HTTPCode <= 299) And (trim(Body.Text) = '')) Then Begin
    HandleMessage('OK');
    exit;
  End;
  jp := TJSONParser.Create;
  Try
    j := jp.Parse(Body.Text);
  Except
    j := Nil;
  End;
  jp.free;
  If Not assigned(j) Then Begin
    HandleMessage('Error, got invalid data.');
    exit;
  End;
  fPostCallback(self, fPostPath, j);
  fPostCallback := Nil;
  j.free;
End;

Function TRestClient.Get(Const Path: String;
  Const Callback: TOnGetResultCallback): Boolean;
Begin
  result := false;
  If (Not fTCPConnection.Connected) Or
    (fStatus <> sIdle) Or
    (Not Assigned(Callback)) Then exit;
  fStatus := sGet;
  fGetCallback := Callback;
  fGetPath := Path;
  // Sollte der User Parameter mit gegeben haben, schneiden wir diese mal ab !
  If pos('?', fGetPath) <> 0 Then Begin
    fGetPath := copy(fGetPath, 1, pos('?', fGetPath) - 1);
  End;
  fhttpReceiver.Reset;
  fTCPConnection.SendMessage(
    'GET ' + Path + ' HTTP/1.1' + CRT +
    'Content-Type: application/json' + CRT +
    CRT
    );
  result := true;
End;

Function TRestClient.Post(Const Path: String; Const Data: TJSONObj;
  Const Callback: TOnPostResultCallback): Boolean;
Var
  s: String;
Begin
  result := false;
  If (Not fTCPConnection.Connected) Or
    (fStatus <> sIdle) Or
    (Not assigned(Data)) Or
    (Not Assigned(Callback)) Then exit;
  fStatus := sPost;
  fPostCallback := Callback;
  fPostPath := Path;
  // Sollte der User Parameter mit gegeben haben, schneiden wir diese mal ab !
  If pos('?', fPostPath) <> 0 Then Begin
    fPostPath := copy(fPostPath, 1, pos('?', fPostPath) - 1);
  End;
  fhttpReceiver.Reset;
  s := Data.ToString();
  fTCPConnection.SendMessage(
    'POST ' + Path + ' HTTP/1.1' + CRT +
    'Content-Type: application/json' + CRT +
    'Content-Length: ' + inttostr(length(s)) + CRT +
    CRT +
    // HTTP Body
    s);
  result := true;
End;

Function TRestClient.Connect(IP: String; Port: integer): Boolean;
Begin
  result := fTCPConnection.Connect(IP, Port);
  fhttpReceiver.Reset;
  fStatus := sIdle;
  fGetCallback := Nil;
  fPostCallback := Nil;
End;

Procedure TRestClient.DisConnect(Const Forced: Boolean);
Begin
  fTCPConnection.Disconnect(Forced);
End;

End.

