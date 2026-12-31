(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GIT gui                                               *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls;

Const
  (*
   * History: 0.01 = Initialversion (28.11.2023)
   *)
  DefCaption = ' - Push - CorpsmanGit ver. 0.01';

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    CheckBox4: TCheckBox;
    CheckBox5: TCheckBox;
    CheckBox6: TCheckBox;
    CheckBox7: TCheckBox;
    CheckBox8: TCheckBox;
    ComboBox1: TComboBox;
    ComboBox2: TComboBox;
    ComboBox3: TComboBox;
    ComboBox4: TComboBox;
    ComboBox5: TComboBox;
    ComboBox6: TComboBox;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    GroupBox3: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure RadioButton1Click(Sender: TObject);
  private
    ProjectRoot: String;
    Procedure LoadLCL();
  public

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses uGITOptions, ugit_common, LazFileUtils, LazUTF8, ugitprogress;

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Var
  aDir: String;
  i: Integer;
Begin
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
  (*
   * Known Bugs:
   *)
  aDir := '';
  For i := 1 To Paramcount Do Begin
    If DirectoryExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      aDir := IncludeTrailingPathDelimiter(trim(ParamStrUTF8(i)));
      break;
    End;
    If FileExistsUTF8(trim(ParamStrUTF8(i))) Then Begin
      aDir := trim(ParamStrUTF8(i));
      break;
    End;
  End;
  ProjectRoot := GetRepoRoot(aDir);
  If ProjectRoot = '' Then ProjectRoot := AskForRepoRoot(aDir);
  If ProjectRoot = '' Then halt;
  LoadLCL();
End;

Procedure TForm1.RadioButton1Click(Sender: TObject);
Begin
  // Remote / Arbiture URL
  ComboBox3.Enabled := RadioButton1.Checked;
  Button3.Enabled := RadioButton1.Checked;
  ComboBox4.Enabled := RadioButton2.Checked;
End;

Procedure TForm1.LoadLCL();
Var
  bi: TBranchInfo;
  i: Integer;
Begin
  caption := ProjectRoot + DefCaption;
  bi := GetBrancheInfo(ProjectRoot);
  ComboBox1.Clear;
  ComboBox2.Clear;
  For i := 0 To high(bi.Locals) Do Begin
    ComboBox1.Items.Add(bi.Locals[i]);
    ComboBox2.Items.Add(bi.Locals[i]);
  End;
  ComboBox1.Text := bi.ActualLocal;
  ComboBox2.Text := bi.ActualLocal;
  If (bi.Upstream <> '') And (pos(bi.ActualDestination + '/', bi.Upstream) = 1) Then Begin
    // Der Branch kann auf dem Remote anders heißen
    ComboBox2.Text := copy(bi.Upstream, length(bi.ActualDestination) + 2, length(bi.Upstream));
  End;
  RadioButton1.Checked := true;
  ComboBox3.Clear;
  For i := 0 To high(bi.Destinations) Do Begin
    ComboBox3.Items.Add(bi.Destinations[i]);
  End;
  ComboBox3.text := bi.ActualDestination; // Leer, wenn es noch gar kein Remote gibt
  CheckBox5.Checked := bi.Upstream = ''; // Sonst weis ein späterer Pull nicht woher
  ComboBox4.Clear;
  ComboBox4.Text := '';
  ComboBox6.Text := '';
End;

Procedure TForm1.Button7Click(Sender: TObject);
Begin
  // Options
  GitOptions.LoadOptions(ProjectRoot);
  GitOptions.Showmodal;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  // Cancel
  close;
End;

Procedure TForm1.Button4Click(Sender: TObject);
Var
  params: Array Of String;
  s, Destination: String;
  i: Integer;

  Procedure AddParam(Const aParam: String);
  Begin
    setlength(params, high(params) + 2);
    params[high(params)] := aParam;
  End;

Begin
  // OK
  If RadioButton1.Checked Then
    Destination := trim(ComboBox3.Text)
  Else
    Destination := trim(ComboBox4.Text);
  If Destination = '' Then Begin
    showmessage('Error, no destination selected.');
    exit;
  End;
  If (Not CheckBox1.Checked) And ((trim(ComboBox1.Text) = '') Or (trim(ComboBox2.Text) = '')) Then Begin
    showmessage('Error, please select a local and a remote branch.'); // ":" würde Branches auf dem Remote löschen
    exit;
  End;
  GitProgress.InitProgressbar(100);
  GitProgress.Memo1.Clear;
  GitProgress.ModalResult := mrNone;
  GitProgress.SetContinueButtonTo('Create pull request');
  GitProgress.Show;
  Application.ProcessMessages;
  params := Nil;
  AddParam('push');
  AddParam('--progress');
  If CheckBox3.Checked Then AddParam('--tags');
  If CheckBox8.Checked Then AddParam('--force');
  If CheckBox2.Checked And (Not CheckBox8.Checked) Then AddParam('--force-with-lease');
  If CheckBox5.Checked And RadioButton1.Checked Then AddParam('--set-upstream');
  Case ComboBox5.ItemIndex Of
    1: AddParam('--recurse-submodules=check');
    2: AddParam('--recurse-submodules=on-demand');
  End;
  If trim(ComboBox6.Text) <> '' Then AddParam('--push-option=' + trim(ComboBox6.Text));
  // Git lehnt "--all" zusammen mit "--tags" ab, dann alle Branches über eine Refspec angeben
  If CheckBox1.Checked And (Not CheckBox3.Checked) Then AddParam('--all');
  AddParam(Destination);
  If CheckBox1.Checked And CheckBox3.Checked Then AddParam('refs/heads/*:refs/heads/*');
  If Not CheckBox1.Checked Then AddParam(trim(ComboBox1.Text) + ':' + trim(ComboBox2.Text));
  // Preview des Commands
  s := 'git';
  For i := 0 To high(params) Do Begin
    s := s + ' ' + params[i];
  End;
  GitProgress.Memo1.Append(s);
  If GitProgress.RunVisualCommand(ProjectRoot, 'git', params) Then Begin
    Close;
  End
  Else Begin
  End;
End;

End.

