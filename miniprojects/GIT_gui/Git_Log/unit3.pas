Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls;

Type

  { TForm3 }

  TForm3 = Class(TForm)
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
    ComboBox1: TComboBox;
    ComboBox2: TComboBox;
    ComboBox3: TComboBox;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    Label1: TLabel;
    RadioButton2: TRadioButton;
    RadioButton3: TRadioButton;
    RadioButton4: TRadioButton;
    Procedure Button3Click(Sender: TObject);
    Procedure CheckBox1Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure RadioButton2Change(Sender: TObject);
  private
    ProjectRoot: String;

  public
    Procedure Init(aProjectRoot, CommitHash, aMode: String);
  End;

Var
  Form3: TForm3;

Implementation

{$R *.lfm}

Uses
  ugitprogress, ugit_common;

{ TForm3 }

Procedure TForm3.FormCreate(Sender: TObject);
Begin
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
End;

Procedure TForm3.RadioButton2Change(Sender: TObject);
Begin
  ComboBox3.Enabled := RadioButton2.Checked;
  ComboBox2.Enabled := RadioButton3.Checked;
  ComboBox1.Enabled := RadioButton4.Checked;
End;

Procedure TForm3.CheckBox1Click(Sender: TObject);
Begin
  edit1.visible := CheckBox1.Checked;
End;

Procedure TForm3.Button3Click(Sender: TObject);
Var
  params: Array Of String;
  s, Target: String;
  i: Integer;

  Procedure AddParam(Const aParam: String);
  Begin
    setlength(params, high(params) + 2);
    params[high(params)] := aParam;
  End;

Begin
  // OK
  Target := '';
  If RadioButton2.Checked Then Target := trim(ComboBox3.Text);
  If RadioButton3.Checked Then Target := trim(ComboBox2.Text);
  If RadioButton4.Checked Then Target := trim(ComboBox1.Text);
  If Target = '' Then Begin
    showmessage('Error, nothing selected to switch to.');
    exit;
  End;
  If CheckBox1.Checked And (Not IsValidBranchName(Edit1.text)) Then Begin
    showmessage('Error branch name must not be empty or is invalid.');
    exit;
  End;
  GitProgress.InitProgressbar(100);
  GitProgress.Memo1.Clear;
  GitProgress.ModalResult := mrNone;
  GitProgress.SetContinueButtonTo('Update Submodules');
  GitProgress.Show;
  Application.ProcessMessages;
  params := Nil;
  AddParam('checkout');
  If CheckBox2.Checked Then AddParam('--force');
  If CheckBox3.Checked Then AddParam('--merge');
  If CheckBox1.Checked Then Begin
    AddParam('-b');
    AddParam(Edit1.text);
  End;
  AddParam(Target);
  AddParam('--'); // Sonst würde "git checkout sub" die Änderungen im Ordner "sub" verwerfen, wenn es keinen Branch "sub" gibt
  // Preview des Commands
  s := 'git';
  For i := 0 To high(params) Do Begin
    s := s + ' ' + params[i];
  End;
  GitProgress.Memo1.Append(s);
  If GitProgress.RunVisualCommand(ProjectRoot, 'git', params) Then Begin
    ModalResult := mrOK;
  End
  Else Begin
  End;
End;

Procedure TForm3.Init(aProjectRoot, CommitHash, aMode: String);
Begin
  caption := aProjectRoot + ' - Switch/Checkout';
  ProjectRoot := aProjectRoot;

  ComboBox1.Text := '';
  ComboBox2.Text := '';
  ComboBox3.Text := '';
  label1.Caption := '';
  Edit1.Text := '';
  CheckBox1.Checked := false;
  CheckBox2.Checked := false;
  CheckBox3.Checked := false;
  Edit1.Visible := false;

  Case aMode Of
    'Branch': Begin
        RadioButton2.Checked := true;
        ComboBox3.Text := CommitHash;
        // Ein Remote Branch kann nicht direkt ausgecheckt werden (detached HEAD), der User will einen lokalen Branch dazu
        If ComboBox3.Items.IndexOf('remotes/' + CommitHash) <> -1 Then Begin
          CheckBox1.Checked := true;
          Edit1.Text := copy(CommitHash, pos('/', CommitHash) + 1, length(CommitHash));
          Edit1.Visible := true;
        End;
      End;
    'Tag': Begin
        RadioButton3.Checked := true;
        ComboBox2.Text := CommitHash;
      End;
    'Commit': Begin
        RadioButton4.Checked := true;
        label1.Caption := 'Branch_' + copy(CommitHash, 1, 8);
        Edit1.text := 'Branch_' + copy(CommitHash, 1, 8);
        Edit1.Visible := false;
        ComboBox1.Text := CommitHash;
        ComboBox1.Enabled := true;
        CheckBox1.Checked := false;
      End;
  End;
End;

End.

