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
Unit Unit2;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin;

Const
  DEFAULT_MCP_PORT = 8000;

Type
  TAppSettings = Record
    MCPPort: Word;
    DatabasePath: String;
    MCPBearerToken: String;
  End;

  { TForm2 }

  TForm2 = Class(TForm)
    ButtonBrowseDB: TButton;
    ButtonCancel: TButton;
    ButtonGenerateToken: TButton;
    ButtonOK: TButton;
    EditBearerToken: TEdit;
    EditDatabasePath: TEdit;
    LabelBearerToken: TLabel;
    LabelDatabase: TLabel;
    LabelPort: TLabel;
    SaveDialogDB: TSaveDialog;
    SpinEditPort: TSpinEdit;
    Procedure ButtonBrowseDBClick(Sender: TObject);
    Procedure ButtonGenerateTokenClick(Sender: TObject);
    Procedure ButtonOKClick(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private

  public
    Procedure LoadSettings(Const aSettings: TAppSettings);
    Function GetSettings: TAppSettings;
  End;

Function GenerateBearerToken: String;

Var
  Form2: TForm2;

Implementation

{$R *.lfm}

Function GenerateBearerToken: String;
Var
  G1, G2: TGuid;
  S: String;
Begin
  CreateGUID(G1);
  CreateGUID(G2);
  S := GUIDToString(G1) + GUIDToString(G2);
  S := StringReplace(S, '{', '', [rfReplaceAll]);
  S := StringReplace(S, '}', '', [rfReplaceAll]);
  S := StringReplace(S, '-', '', [rfReplaceAll]);
  Result := LowerCase(S);
End;

{ TForm2 }

Procedure TForm2.FormCreate(Sender: TObject);
Begin
  Caption := 'Settings';
  SpinEditPort.Value := DEFAULT_MCP_PORT;
  Constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
  Constraints.MaxHeight := Height;
End;

Procedure TForm2.ButtonBrowseDBClick(Sender: TObject);
Var
  Dir: String;
Begin
  SaveDialogDB.FileName := Trim(EditDatabasePath.Text);
  Dir := ExtractFileDir(SaveDialogDB.FileName);
  If (Dir <> '') And DirectoryExists(Dir) Then
    SaveDialogDB.InitialDir := Dir;
  If SaveDialogDB.Execute Then
    EditDatabasePath.Text := SaveDialogDB.FileName;
End;

Procedure TForm2.ButtonGenerateTokenClick(Sender: TObject);
Begin
  EditBearerToken.Text := GenerateBearerToken;
End;

Procedure TForm2.ButtonOKClick(Sender: TObject);
Begin
  If Trim(EditDatabasePath.Text) = '' Then Begin
    ShowMessage('Please specify a SQLite database file.');
    EditDatabasePath.SetFocus;
    ModalResult := mrNone;
    Exit;
  End;
End;

Procedure TForm2.LoadSettings(Const aSettings: TAppSettings);
Begin
  If aSettings.MCPPort > 0 Then
    SpinEditPort.Value := aSettings.MCPPort
  Else
    SpinEditPort.Value := DEFAULT_MCP_PORT;
  EditDatabasePath.Text := aSettings.DatabasePath;
  EditBearerToken.Text := aSettings.MCPBearerToken;
End;

Function TForm2.GetSettings: TAppSettings;
Begin
  Result.MCPPort := Word(SpinEditPort.Value);
  Result.DatabasePath := Trim(EditDatabasePath.Text);
  Result.MCPBearerToken := Trim(EditBearerToken.Text);
End;

End.

