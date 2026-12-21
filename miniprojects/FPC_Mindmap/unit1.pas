(******************************************************************************)
(* FPC Mindmap                                                     18.12.2026 *)
(*                                                                            *)
(* Version     : 0.01                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Local SQLite3 mindgraph and knowledge base with MCP server.  *)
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
(* History     : 0.01 - Initial version                                       *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Buttons,
  IniPropStorage, SQLDB, SQLite3Conn, lNetComponents, Unit2, ufpc_mindmap,
  umcp_server;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    CheckBox1: TCheckBox;
    ComboBox1: TComboBox;
    Edit1: TEdit;
    Edit2: TEdit;
    ImageList1: TImageList;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    MCP_Server: TLTCPComponent;
    Memo1: TMemo;
    SpeedButton1: TSpeedButton;
    SpeedButton2: TSpeedButton;
    SQLite3Connection1: TSQLite3Connection;
    SQLQuery1: TSQLQuery;
    SQLTransaction1: TSQLTransaction;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure SpeedButton1Click(Sender: TObject);
    Procedure SpeedButton2Click(Sender: TObject);
  private
    fSettings: TAppSettings;
    fNeedInitialSetup: Boolean;
    fDB: TMindmapDB;
    fMCPServer: TMindmapMCPServer;
    Procedure LoadSettings;
    Procedure SaveSettings;
    Procedure ApplySettings;
    Procedure UpdateFactCount;
    Procedure DBFactsChanged(Sender: TObject);
  public

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

{ TForm1 }

Procedure TForm1.LoadSettings;
Var
  DefaultDB: String;
  PortVal: LongInt;
Begin
  DefaultDB := IncludeTrailingPathDelimiter(GetAppConfigDir(False)) + 'mindmap.db';
  fNeedInitialSetup := Not FileExists(IniPropStorage1.IniFileName);

  PortVal := IniPropStorage1.ReadInteger('MCPPort', DEFAULT_MCP_PORT);
  If (PortVal < 1) Or (PortVal > 65535) Then
    PortVal := DEFAULT_MCP_PORT;
  fSettings.MCPPort := Word(PortVal);
  fSettings.DatabasePath := Trim(IniPropStorage1.ReadString('DatabasePath', ''));
  If fSettings.DatabasePath = '' Then Begin
    fSettings.DatabasePath := DefaultDB;
    fNeedInitialSetup := True;
  End;
  fSettings.MCPBearerToken := Trim(IniPropStorage1.ReadString('MCPBearerToken', ''));
End;

Procedure TForm1.SaveSettings;
Var
  CfgDir: String;
Begin
  CfgDir := ExtractFileDir(IniPropStorage1.IniFileName);
  If (CfgDir <> '') And Not DirectoryExists(CfgDir) Then
    ForceDirectories(CfgDir);
  IniPropStorage1.WriteInteger('MCPPort', fSettings.MCPPort);
  IniPropStorage1.WriteString('DatabasePath', fSettings.DatabasePath);
  IniPropStorage1.WriteString('MCPBearerToken', fSettings.MCPBearerToken);
End;

Procedure TForm1.ApplySettings;
Begin
  If Assigned(fDB) And (fSettings.DatabasePath <> '') Then Begin
    If Not fDB.Open(fSettings.DatabasePath) Then
      ShowMessage('Could not open database:' + LineEnding + fDB.LastError);
  End;
  UpdateFactCount;
  If Assigned(fMCPServer) And (fSettings.MCPPort > 0) Then Begin
    If Not fMCPServer.Start(fSettings.MCPPort, fSettings.MCPBearerToken) Then
      ShowMessage('Could not start MCP server on port ' + IntToStr(fSettings.MCPPort) + '.');
  End;
End;

Procedure TForm1.UpdateFactCount;
Begin
  If Assigned(fDB) Then
    Label5.Caption := Format('%d facts', [fDB.GetFactCount])
  Else
    Label5.Caption := '0 facts';
End;

Procedure TForm1.DBFactsChanged(Sender: TObject);
Begin
  UpdateFactCount;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  s: String;
Begin
  caption := 'FPC Mindmap ver. 0.01 by Corpsman';
  s := GetAppConfigFile(false);
  IniPropStorage1.IniFileName := s;
  IniPropStorage1.IniSection := 'Settings';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Edit1.text := '';
  Edit2.text := '';
  Memo1.Text := '';
  fDB := TMindmapDB.Create(SQLite3Connection1, SQLTransaction1, SQLQuery1);
  fDB.OnFactsChanged := @DBFactsChanged;
  fMCPServer := TMindmapMCPServer.Create(MCP_Server, fDB);
  LoadSettings;
  If Not fNeedInitialSetup Then
    ApplySettings
  Else
    UpdateFactCount;
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  FreeAndNil(fMCPServer);
  If Assigned(fDB) Then
    fDB.OnFactsChanged := Nil;
  FreeAndNil(fDB);
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  If fNeedInitialSetup Then Begin
    fNeedInitialSetup := False;
    SpeedButton1Click(Nil);
  End;
End;

Procedure TForm1.SpeedButton1Click(Sender: TObject);
Begin
  Form2.LoadSettings(fSettings);
  Form2.ModalResult := mrNone;
  If Form2.ShowModal = mrOK Then Begin
    fSettings := Form2.GetSettings;
    SaveSettings;
    ApplySettings;
  End;
End;

Procedure TForm1.SpeedButton2Click(Sender: TObject);
Begin
  // Open Chat window
  showmessage('In app chat not yet available, use a different harness.');
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Var
  NewID: Int64;
  KindStr: String;
Begin
  If Not fDB.IsConnected Then Begin
    If Not fDB.Open(fSettings.DatabasePath) Then Begin
      ShowMessage('Database is not connected:' + LineEnding + fDB.LastError);
      Exit;
    End;
  End;

  If Trim(Memo1.Text) = '' Then Begin
    ShowMessage('Please enter a fact.');
    Memo1.SetFocus;
    Exit;
  End;

  If ComboBox1.ItemIndex >= 0 Then
    KindStr := ComboBox1.Items[ComboBox1.ItemIndex]
  Else
    KindStr := 'fact';

  If Not fDB.AddFact(KindStr, Edit1.Text, edit2.text, Memo1.Text, NewID) Then Begin
    ShowMessage('Could not save fact:' + LineEnding + fDB.LastError);
    Exit;
  End;

  // Teardown
  If CheckBox1.Checked Then Begin
    button2.Click; // Close
  End
  Else Begin
    // Enter new data
    edit1.SetFocus;
    Edit1.text := '';
    Edit2.text := '';
    ComboBox1.ItemIndex := 0; // fact
    Memo1.Text := '';
  End;
End;

End.

