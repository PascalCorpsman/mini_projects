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
  DefCaption = ' - Pull - CorpsmanGit ver. 0.01';

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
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
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure RadioButton1Click(Sender: TObject);
  private
    ProjectRoot: String;
    Upstream: String;
  public

    Procedure LoadLCL;

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses uGITOptions, ugit_common, LazFileUtils, LazUTF8, ugitprogress;

{ TForm1 }

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button2Click(Sender: TObject);
Var
  params: Array Of String;
  s, Destination, Branch: String;
  i: Integer;

  Procedure AddParam(Const aParam: String);
  Begin
    setlength(params, high(params) + 2);
    params[high(params)] := aParam;
  End;

Begin
  // OK
  If RadioButton1.Checked Then
    Destination := trim(ComboBox1.Text)
  Else
    Destination := trim(ComboBox2.Text);
  If Destination = '' Then Begin
    showmessage('Error, no remote selected.');
    exit;
  End;
  // In der Auswahl steht "origin/main", Git will "origin" und "main"
  Branch := trim(ComboBox3.Text);
  If pos(Destination + '/', Branch) = 1 Then delete(Branch, 1, length(Destination) + 1);
  GitProgress.InitProgressbar(100);
  GitProgress.Memo1.Clear;
  GitProgress.ModalResult := mrNone;
  GitProgress.SetContinueButtonTo('Pulled Diff');
  GitProgress.Show;
  Application.ProcessMessages;
  params := Nil;
  AddParam('pull');
  AddParam('--progress');
  AddParam('-v');
  AddParam('--no-rebase');
  If CheckBox1.Checked Then AddParam('--squash');
  If CheckBox2.Checked Then AddParam('--no-ff');
  If CheckBox3.Checked Then AddParam('--no-commit');
  If CheckBox4.Checked Then AddParam('--ff-only');
  // Grau = Vorgabe von Git
  Case CheckBox7.State Of
    cbChecked: AddParam('--tags');
    cbUnchecked: AddParam('--no-tags');
  End;
  Case CheckBox8.State Of
    cbChecked: AddParam('--prune');
    cbUnchecked: AddParam('--no-prune');
  End;
  AddParam(Destination);
  // Ohne Angabe nimmt Git den Upstream und aktualisiert dabei auch alle anderen Remote Branches
  If (Branch <> '') And (Destination + '/' + Branch <> Upstream) Then AddParam(Branch);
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

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  // Options
  GitOptions.LoadOptions(ProjectRoot);
  GitOptions.Showmodal;
End;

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
  LoadLCL;
End;

Procedure TForm1.RadioButton1Click(Sender: TObject);
Begin
  ComboBox1.Enabled := RadioButton1.Checked;
  ComboBox2.Enabled := RadioButton2.Checked;
End;

Procedure TForm1.LoadLCL;
Var
  bi: TBranchInfo;
  i: Integer;
Begin
  caption := ProjectRoot + DefCaption;
  bi := GetBrancheInfo(ProjectRoot);
  Upstream := bi.Upstream;

  ComboBox1.Clear;
  For i := 0 To high(bi.Destinations) Do Begin
    ComboBox1.items.add(bi.Destinations[i]);
  End;
  ComboBox1.ItemIndex := ComboBox1.Items.IndexOf(bi.ActualDestination); // -1, wenn es noch gar kein Remote gibt

  ComboBox2.Clear;
  ComboBox2.Text := '';

  ComboBox3.Clear;
  ComboBox3.Text := '';
  For i := 0 To high(bi.Remotes) Do Begin
    ComboBox3.Items.Add(bi.Remotes[i]);
  End;
  If bi.Upstream <> '' Then Begin
    ComboBox3.Text := bi.Upstream;
  End
  Else Begin
    If ComboBox3.Items.IndexOf(bi.ActualDestination + '/' + bi.ActualLocal) <> -1 Then Begin
      ComboBox3.Text := bi.ActualDestination + '/' + bi.ActualLocal;
    End;
  End;

  RadioButton1Click(Nil);
End;

End.

