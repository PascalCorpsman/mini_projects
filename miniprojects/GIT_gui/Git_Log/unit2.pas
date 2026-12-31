Unit Unit2;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls;

Type

  { TForm2 }

  TForm2 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    ComboBox1: TComboBox;
    ComboBox2: TComboBox;
    ComboBox3: TComboBox;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    GroupBox3: TGroupBox;
    GroupBox4: TGroupBox;
    Label1: TLabel;
    Memo1: TMemo;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    RadioButton3: TRadioButton;
    RadioButton4: TRadioButton;
    Procedure Button3Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure RadioButton4Click(Sender: TObject);
  private
    ProjectRoot: String;

  public
    Procedure Init(aProjectRoot, CommitHash, aMode: String);

  End;

Var
  Form2: TForm2;

Implementation

{$R *.lfm}

Uses ugit_common;

Const
  DefCaption = ' - Create %s - CorpsmanGit';

  { TForm2 }

Procedure TForm2.FormCreate(Sender: TObject);
Begin
  constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
End;

Procedure TForm2.Button3Click(Sender: TObject);
Var
  res: TStringList;
  Base: String;
  ExitCode: Integer;
  Params: Array Of String;

  Procedure AddParam(Const aParam: String);
  Begin
    setlength(Params, high(Params) + 2);
    Params[high(Params)] := aParam;
  End;

Begin
  // Von wo aus soll der Branch / Tag erzeugt werden
  Base := 'HEAD';
  If RadioButton2.Checked Then Base := ComboBox3.Text;
  If RadioButton3.Checked Then Base := ComboBox2.Text;
  If RadioButton4.Checked Then Base := ComboBox1.Text;
  If trim(Base) = '' Then Begin
    showmessage('Error, please select a base.');
    exit;
  End;
  Params := Nil;
  If Label1.caption = 'Branch' Then Begin
    If Not IsValidBranchName(edit1.text) Then Begin
      showmessage('Error branch name must not be empty or is invalid.');
      exit;
    End;
    // Create a Branch
    //git branch <branch-name> <commit-hash>
    AddParam('branch');
    If CheckBox2.Checked Then AddParam('--force');
  End
  Else Begin
    // Create a Tag
    If (trim(edit1.text) = '') Or (Pos('"', Edit1.Text) <> 0) Or (Pos(' ', Edit1.Text) <> 0) Then Begin
      showmessage('Error tag name mus not be empty or is invalid.');
      exit;
    End;
    //git tag <tag-name> <commit-hash>
    AddParam('tag');
    If CheckBox2.Checked Then AddParam('--force');
    If trim(Memo1.Text) <> '' Then Begin
      AddParam('-a');
      AddParam('-m');
      AddParam(trim(Memo1.Text));
    End;
  End;
  AddParam(edit1.text);
  AddParam(trim(Base));
  res := RunCommand(ProjectRoot, 'git', Params, ExitCode);
  If ExitCode <> 0 Then Begin
    ShowMessage(res.text);
    res.free;
    exit;
  End;
  res.free;
  If (Label1.caption = 'Branch') And CheckBox3.Checked Then Begin // Bei Erfolg wechseln wir gleich in den neuen Branch
    res := RunCommand(ProjectRoot, 'git', ['checkout', edit1.text, '--']);
    showmessage(res.text);
    res.free;
  End;
  ModalResult := mrOK;
End;

Procedure TForm2.RadioButton4Click(Sender: TObject);
Begin
  ComboBox3.Enabled := RadioButton2.Checked;
  button2.Enabled := RadioButton2.Checked;

  ComboBox2.Enabled := RadioButton3.Checked;

  ComboBox1.Enabled := RadioButton4.Checked;
  button1.Enabled := RadioButton4.Checked;
End;

Procedure TForm2.Init(aProjectRoot, CommitHash, aMode: String);
Begin
  ProjectRoot := aProjectRoot;
  caption := ProjectRoot + format(DefCaption, [amode]);
  Edit1.text := '';
  Label1.caption := aMode;
  // ComboBox3 steht auf dem gerade ausgecheckten Branch
  RadioButton1.Caption := 'HEAD (' + ComboBox3.Text + ')';
  CheckBox2.Checked := false;
  CheckBox3.Visible := aMode = 'Branch';
  RadioButton4.Checked := true;
  RadioButton4Click(Nil);
  ComboBox1.Text := CommitHash;
  ModalResult := mrNone;
  Memo1.Clear;
End;

End.

