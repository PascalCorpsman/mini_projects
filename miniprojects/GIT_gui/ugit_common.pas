(******************************************************************************)
(* GIT gui                                                         26.11.2023 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Tortoise GIT like gui for the GIT application                *)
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
(*               0.02 - add functions for sshCommand                          *)
(*               0.03 - fix GetCommitInformations for single files            *)
(*                                                                            *)
(******************************************************************************)
Unit ugit_common;

{$MODE ObjFPC}{$H+}

Interface
(*

https://til.simonwillison.net/jq/git-log-json

https://git-scm.com/docs/pretty-formats

https://stackoverflow.com/questions/4600445/git-log-output-to-xml-json-or-yaml

https://stackoverflow.com/questions/51228892/get-json-from-git-commands-such-as-git-status
*)

Uses
  Classes, SysUtils;

Const
  TextNotVersioned = 'Unknown';
  TextModified = 'Modified';
  TextAdded = 'Added';
  TextDeleted = 'Deleted';
  TextRenamed = 'Renamed';
  TextCopied = 'Copied';
  TextConflicted = 'Conflicted';
  RenameSeparator = ' -> '; // Trenner zwischen altem und neuem Namen, bei umbenannten Dateien

Type

  ECommandNotStarted = Class(Exception);

  TCommitStatus = (
    csNotVersioned,
    csModified,
    csAddedWithModifications,
    csModifiedWithFurtherModifications,
    csAdded,
    csAddedDeleted, // Die Datei wurde hinzugefügt in den Stage bereich, aber im Working Tree gelöscht
    csDeleted,
    csRenamed,
    csCopied,
    csConflicted // Merge Konflikt, der noch gelöst werden muss
    );

  TCommitFileInfo = Record
    FileName: String;
    Status: TCommitStatus;
    LinesAdded: integer;
    LinesRemoved: integer;
  End;

  TBranchSelector = Record
    Local, Remote: String;
  End;

  TCommitInformations = Record
    LogMessage: String;
    BranchSelector: TBranchSelector;
    RepoRoot: String;
    CommitFileInfo: Array Of TCommitFileInfo;
  End;

  TRepoSettings = Record
    UserName: String;
    EMail: String;
    eof: String;
    DiffTool: String;
  End;

  TBranchInfo = Record
    Locals: Array Of String;
    ActualLocal: String; // Leer, wenn gerade kein Branch ausgecheckt ist (detached HEAD)
    Upstream: String; // Der Remote Branch, welcher von ActualLocal getrackt wird, z.B. "origin/main", Leer = keiner
    ActualDestination: String; // Der Remote zu Upstream, wenn es keinen gibt "origin" oder der 1. den es gibt, Leer = keiner
    Remotes: Array Of String;
    Destinations: Array Of String;
  End;

  (*
   * Für den Commit Dialog
   * - Liste aller hinzugefügten / Modifizierten Dateien...
   *)
Function GetCommitInformations(Const aDir, Hash: String): TCommitInformations;

(*
 * Für die Optionen Username, E-mail ....
 *)
Function GetRepoSettings(Const aDir: String; aSource: String): TRepoSettings;
Function GetEffectiveRepoSettings(Const aDir: String): TRepoSettings; // Leitet aus den verfügbaren konfigurationen diejenige ab, welche "effektiv" gillt
Function SetRepoSettings(Const aDir: String; aSource: String; Const aValue: TRepoSettings): String; // Leer = alles gespeichert, sonst Fehlermeldung

Function GetRepoSSHCommand(Const aDir: String): String;
Function GetRepoRemoteURL(Const aDir: String): String;
Procedure SetRepoSSHCommand(Const aDir: String; CMD: String);

(*
 * Listet alle Localen und Remote Branches
 *)
Function GetBrancheInfo(Const aDir: String): TBranchInfo;

(*
 * Leer, wenn aDir nicht Teil eines Git Repo's ist
 * sonst Root des Git Repos
 *)
Function GetRepoRoot(Const aDir: String): String;

(*
 * Fragt den User nach einem Verzeichnis, bis dieses in einem Git Repository liegt
 * Leer, wenn der User abbricht
 *)
Function AskForRepoRoot(aDir: String): String;

(*
 * Helper Routines
 *)
Function StatusToString(Const Value: TCommitStatus): String;

(*
 * Bei umbenannten Dateien steht in FileName "alt -> neu", hier kommt immer der aktuelle Name raus
 *)
Function GetNewFileName(Const aFileName, aStatus: String): String;
Function GetOldFileName(Const aFileName, aStatus: String): String;

(*
 * Alle Dateien die im Stage liegen, bei umbenannten der alte und der neue Name
 *)
Function GetStagedFiles(Const aDir: String): TStringList;

(*
 * Führt direkt einen Befehl in Workdiraus
 *)
Function RunCommand(WorkDir: String; Command: String; Params: Array Of String): TStringlist;
Function RunCommand(WorkDir: String; Command: String; Params: Array Of String; Out ExitCode: Integer): TStringlist;

(*
 * Sucht aCommand in den Verzeichnissen aus PATH und gibt den vollständigen Dateinamen zurück.
 * Wirft eine Exception, wenn es das Programm nicht gibt
 *)
Function FindCommand(Const aCommand: String): String;

Procedure Nop(); // Debugging only

(*
 * Maskiert alle Zeichen, die in einer .gitignore eine Sonderbedeutung haben
 *)
Function EscapeGitIgnore(Const aFileName: String): String;

(*
 * True if name is Valid, otherwise false
 *)
Function IsValidBranchName(aBranchName: String): Boolean;

(*
 * Liest den Git Hash des Head aus ;)
 *)
Function GetActualHeadHash(Const aDir: String): String;

Implementation

Uses UTF8Process, process
  , dialogs
  , math
  , LazUTF8
  ;

Procedure Nop();
Begin

End;

Function FindCommand(Const aCommand: String): String;
Var
  fn: String;
Begin
  result := aCommand;
  If ExtractFilePath(aCommand) <> '' Then exit;
  fn := aCommand;
{$IFDEF Windows}
  If ExtractFileExt(fn) = '' Then fn := fn + '.exe';
{$ENDIF}
  // Immer mit vollem Pfad starten, sonst hängt es vom aktuellen Verzeichnis ab, ob der Start klappt
  result := FileSearch(fn, GetEnvironmentVariableUTF8('PATH'), [sfoStripQuotes]);
  If result = '' Then Raise ECommandNotStarted.Create('Error, could not start "' + aCommand + '": Executable not found.');
End;

Function EscapeGitIgnore(Const aFileName: String): String;
Var
  i: Integer;
Begin
  result := '';
  For i := 1 To length(aFileName) Do Begin
    If (aFileName[i] In ['\', '*', '?', '[', ']']) // Muster
    Or ((i = 1) And (aFileName[i] In ['#', '!'])) // Kommentar / Ausnahme, nur am Zeilenanfang
    Or ((i = length(aFileName)) And (aFileName[i] = ' ')) // Leerzeichen am Ende ignoriert git sonst
      Then result := result + '\';
    result := result + aFileName[i];
  End;
End;

Function IsValidBranchName(aBranchName: String): Boolean;
Var
  i: Integer;
Begin
  result := false;
  If Length(aBranchName) = 0 Then exit;
  If 'HEAD' = aBranchName Then exit;
  If 'FETCH_HEAD' = aBranchName Then exit;
  For i := 1 To length(aBranchName) Do Begin
    If aBranchName[i] In
      [
      #0..' ' // White Spaces and invisible chars
    , '''', '~', '^', ':', '?', '*', '[', ']', '\' // ASCII Delimiters
    , '@', '#', '$', '%', '&', '(', ')', '{', '}', '`', '"', '<', '>', '|', '!', '+', ';', ',', '=' // ASCII Special Characters
    ]
      Then exit;
  End;
  // Punkte sind erlaubt (z.B. "release/1.0"), aber nicht überall
  If (pos('..', aBranchName) <> 0) Or (pos('/.', '/' + aBranchName) <> 0) Then exit;
  If (aBranchName[length(aBranchName)] = '.') Or (aBranchName[1] = '-') Then exit;
  result := True;
End;

Function RunCommand(WorkDir: String; Command: String; Params: Array Of String
  ): TStringlist;
Var
  ExitCode: Integer;
Begin
  result := RunCommand(WorkDir, Command, Params, ExitCode);
End;

Function RunCommand(WorkDir: String; Command: String; Params: Array Of String;
  Out ExitCode: Integer): TStringlist;
Const
  BUF_SIZE = 2048; // Buffer size for reading the output in chunks
Var
  P: TProcessUTF8;
  i: Integer;
  Buffer: Array[0..BUF_SIZE] Of char;
  BytesRead: LongInt;
  t, s, cd: String;
  InBuffer: String;
  index: Integer;
Begin
  Command := FindCommand(Command);
  result := TStringList.Create;
  cd := GetCurrentDir;
  Try
    SetCurrentDir(Workdir);
    p := TProcessUTF8.Create(Nil);
    p.Options := [poUsePipes, poStderrToOutPut, poNoConsole];
    p.Executable := Command;
    For i := 0 To high(Params) Do Begin
      s := Params[i];
{$IFDEF Windows}
      // Parameter mit Anführungszeichen reicht TProcess unverändert durch, z.B. bei Tag Texten oder dem sshCommand
      If pos('"', s) <> 0 Then Begin
        s := StringReplace(s, '\"', '\\"', [rfReplaceAll]);
        s := '"' + StringReplace(s, '"', '\"', [rfReplaceAll]) + '"';
      End;
{$ENDIF}
      p.Parameters.Add(s);
    End;
    Try
      p.execute;
    Except
      On E: Exception Do Begin
        p.free;
        FreeAndNil(result);
        Raise ECommandNotStarted.Create('Error, could not start "' + Command + '": ' + E.Message);
      End;
    End;
    s := '';
    InBuffer := '';
    Buffer[0] := #0; // Compilerwarnung platt machen
    (*
     * Loop until Programm is finished and all buffers are empty
     *)
    While p.Running Or (p.Output.NumBytesAvailable > 0) Do Begin
      While (p.Output.NumBytesAvailable > 0) Do Begin
        BytesRead := p.Output.Read(Buffer, BUF_SIZE);
        setlength(s, BytesRead);
        For i := 1 To BytesRead Do Begin
          s[i] := Buffer[i - 1];
        End;
        InBuffer := InBuffer + s;
        // Zeilenweises Auslesen
        index := pos(#10, InBuffer); // Git nutzt immer #10 als CRT ;)
        While index <> 0 Do Begin
          t := copy(InBuffer, 1, index - 1);
          Result.Append(t);
          delete(InBuffer, 1, index);
          index := pos(#10, InBuffer);
        End;
      End;
      sleep(1); // ka ob das Sinnvoll ist, aber eine While schleife ohne kommt einem irgendwie komisch vor ..
    End;
    If InBuffer <> '' Then Begin
      result.Append(InBuffer);
    End;
    ExitCode := p.ExitCode;
    p.free;
  Finally
    SetCurrentDir(cd);
  End;
End;

Function ExtractBranchSelector(value: String): TBranchSelector;
Begin
  result.Local := '';
  result.Remote := '';
  If pos('##', value) = 0 Then exit;
  If pos('...', value) = 0 Then Begin
    value := trim(copy(value, pos('##', value) + 2, length(value)));
    result.Local := value;
  End
  Else Begin
    value := trim(copy(value, pos('##', value) + 2, length(value)));
    result.Local := copy(value, 1, pos('...', value) - 1);
    result.Remote := copy(value, pos('...', value) + 3, length(value));
  End;
End;

(*
The git status --porcelain command produces a machine-readable output with two-character status codes for each file. The status codes represent the status of each file in the working directory. Here are the possible results:

    Untracked files:
        ??: Untracked file

    Changes in the working directory:
        M: Modified
        AM: Added with modifications
        MM: Modified with further modifications
        A : Added (space indicates a new, previously untracked file)
        D : Deleted
        R : Renamed
        C : Copied

    Changes staged for commit:
        M: Modified
        AM: Added with modifications
        MM: Modified with further modifications
        A : Added
        D : Deleted
        R : Renamed
        C : Copied

    Unmerged paths:
        DD: Both deleted
        AU: Added by us
        UD: Deleted by them
        UA: Added by them
        DU: Deleted by us
        AA: Both added
        UU: Both modified

    Submodules:
        SM: Submodule changed
        S: Submodule added
        U: Submodule untracked
        X: Submodule has uncommitted changes
        -: Submodule is not initialized

Each line of the output represents the status of a file in the working directory. The first character represents the status of the index (staging area), and the second character represents the status of the working directory. If a file is untracked, the index status is a space.

For example:

    M in the first column indicates modifications in the index.
    M in the second column indicates modifications in the working directory.

You might also encounter combinations like AM or MM indicating that a file has been modified and then had additional modifications in the working directory or staging area, respectively.
*)

Function StrToStatus(Value: String): TCommitStatus;
Begin
  value := trim(value);
  Case value Of
    '??': result := csNotVersioned;
    'M': result := csModified;
    'MA', 'AM': result := csAddedWithModifications;
    'MM': result := csModifiedWithFurtherModifications;
    'A': result := csAdded;
    'D': result := csDeleted;
    'R': result := csRenamed;
    'C': result := csCopied;
    'AD': result := csAddedDeleted;
  Else Begin
      If (value <> '') And (value[1] = 'R') Then Begin
        result := csRenamed;
      End
      Else Begin
        // Kombinationen aus Stage und Working Tree, wie z.B. "MD", "CM", "T" (Type changed) oder bei Merge Commits "MMM"
        If (value <> '') And (value[length(value)] = 'D') Then Begin
          result := csDeleted;
        End
        Else Begin
          If (value <> '') And (value[1] In ['A', 'C', 'D', 'M', 'T']) Then Begin
            Case value[1] Of
              'A': result := csAdded;
              'C': result := csCopied;
              'D': result := csDeleted;
            Else
              result := csModified;
            End;
          End
          Else Begin
            Raise exception.create('StrToStatus: Error, unknown value "' + Value + '"');
          End;
        End;
      End;
    End;
  End;
End;

Function StatusToString(Const Value: TCommitStatus): String;
Begin
  Case value Of
    csNotVersioned: result := TextNotVersioned;
    csModified,
      csModifiedWithFurtherModifications
      : result := TextModified;
    csAddedWithModifications,
      csAddedDeleted,
      csAdded: result := TextAdded;
    csDeleted: result := TextDeleted;
    csRenamed: result := TextRenamed;
    csCopied: result := TextCopied;
    csConflicted: result := TextConflicted;
  Else Begin
      result := TextNotVersioned;
    End;
  End;
End;

Function GetNewFileName(Const aFileName, aStatus: String): String;
Var
  p: SizeInt;
Begin
  result := aFileName;
  If (aStatus <> TextRenamed) And (aStatus <> TextCopied) Then exit;
  p := pos(RenameSeparator, aFileName);
  If p <> 0 Then result := copy(aFileName, p + length(RenameSeparator), length(aFileName));
End;

Function GetOldFileName(Const aFileName, aStatus: String): String;
Var
  p: SizeInt;
Begin
  result := aFileName;
  If (aStatus <> TextRenamed) And (aStatus <> TextCopied) Then exit;
  p := pos(RenameSeparator, aFileName);
  If p <> 0 Then result := copy(aFileName, 1, p - 1);
End;

(*
 * Dateinamen mit Leer- oder Sonderzeichen gibt Git wie einen C-String aus: "a\"b.txt"
 *)

Function UnquoteFileName(Const aValue: String): String;
Var
  i: Integer;
Begin
  If (length(aValue) < 2) Or (aValue[1] <> '"') Then exit(aValue);
  result := '';
  i := 2;
  While i < length(aValue) Do Begin
    If (aValue[i] = '\') And (i + 1 < length(aValue)) Then Begin
      inc(i);
      Case aValue[i] Of
        't': result := result + #9;
        'n': result := result + #10;
        'r': result := result + #13;
        '0'..'3': Begin // Oktal, immer 3 Stellen
            result := result + chr(StrToIntDef('&' + copy(aValue, i, 3), 0));
            inc(i, 2);
          End;
      Else
        result := result + aValue[i];
      End;
    End
    Else Begin
      result := result + aValue[i];
    End;
    inc(i);
  End;
End;

Function GetStagedFiles(Const aDir: String): TStringList;
Var
  ExitCode, i: Integer;
Begin
  result := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'diff', '--cached', '--name-only', '--no-renames'], ExitCode);
  If ExitCode <> 0 Then result.Clear;
  For i := 0 To result.Count - 1 Do Begin
    result[i] := UnquoteFileName(result[i]);
  End;
  result.CaseSensitive := true;
End;

Function ExtractCommitFileInfo(value: String; Separator: Char): TCommitFileInfo;
Var
  s, NewName: String;
  p: SizeInt;
Begin
  result.LinesAdded := 0;
  result.LinesRemoved := 0;
  If Separator = #32 Then Begin
    Case copy(value, 1, 2) Of
      'DD', 'AU', 'UD', 'UA', 'DU', 'AA', 'UU': result.Status := csConflicted;
    Else
      result.Status := StrToStatus(copy(value, 1, 2));
    End;
    result.FileName := copy(value, 4, length(value));
  End
  Else Begin
    result.Status := StrToStatus(copy(value, 1, pos(Separator, value) - 1));
    result.FileName := copy(value, pos(Separator, value) + 1, length(value));
  End;
  NewName := '';
  If result.Status In [csRenamed, csCopied] Then Begin
    // Status => alt -> neu, Log => alt #9 neu
    s := RenameSeparator;
    If Separator <> #32 Then s := Separator;
    If pos('"', result.FileName) = 1 Then s := '"' + s;
    p := pos(s, result.FileName);
    If p <> 0 Then Begin
      NewName := copy(result.FileName, p + length(s), length(result.FileName));
      If s[1] = '"' Then inc(p); // Das Anführungszeichen gehört noch zum alten Namen
      result.FileName := copy(result.FileName, 1, p - 1);
    End;
  End;
  result.FileName := UnquoteFileName(result.FileName);
  If NewName <> '' Then Begin
    result.FileName := result.FileName + RenameSeparator + UnquoteFileName(NewName);
  End;
  If trim(result.FileName) = '' Then Begin
    Raise exception.create('ExtractCommitFileInfo: Invalid value:' + value);
  End;
End;

(*
 * Trägt bei allen Dateien die Anzahl der hinzugefügten und gelöschten Zeilen ein, mit nur einem Git Aufruf
 *)

Procedure LoadLineCounts(Const aDir, Hash: String; Var Info: TCommitInformations);
Var
  res, Names: TStringList;
  ExitCode, i, j: Integer;
  sa: TStringArray;
Begin
  If lowercase(trim(hash)) = '0000000000000000000000000000000000000000' Then Begin
    // Vergleich mit HEAD, sonst fehlt alles was schon gestaged ist
    res := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'diff', '--numstat', '--no-renames', 'HEAD'], ExitCode);
    If ExitCode <> 0 Then Begin // Noch kein einziger Commit im Repository
      res.free;
      res := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'diff', '--numstat', '--no-renames', '--cached'], ExitCode);
    End;
  End
  Else Begin
    res := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'show', '--pretty=format:', '--numstat', '--no-renames', Hash], ExitCode);
  End;
  Names := TStringList.Create;
  // Jede Zeile = <hinzugefügt> #9 <gelöscht> #9 <Dateiname>, bei Binärdateien "-" statt der Zahlen
  For i := 0 To res.Count - 1 Do Begin
    sa := res[i].Split(#9);
    If length(sa) = 3 Then Begin
      Names.AddObject(UnquoteFileName(sa[2]), TObject(PtrInt(i)));
    End;
  End;
  Names.CaseSensitive := true;
  Names.Sorted := true;
  For i := 0 To high(Info.CommitFileInfo) Do Begin
    // Umbenennungen wären sonst als "alles neu" gezählt
    If Info.CommitFileInfo[i].Status In [csNotVersioned, csRenamed, csCopied, csConflicted] Then Continue;
    j := Names.IndexOf(Info.CommitFileInfo[i].FileName);
    If j = -1 Then Continue;
    sa := res[PtrInt(Names.Objects[j])].Split(#9);
    Info.CommitFileInfo[i].LinesAdded := StrToIntDef(sa[0], 0);
    Info.CommitFileInfo[i].LinesRemoved := StrToIntDef(sa[1], 0);
  End;
  Names.free;
  res.free;
End;

Function GetCommitInformations(Const aDir, Hash: String): TCommitInformations;
Var
  Res: TStringlist;
  i, cnt: Integer;
  Separator: Char;
Begin
  result.RepoRoot := aDir;
  // 1. Liste der Geänderten Dateien und des Aktuellen Branchs auslesen
  If lowercase(trim(hash)) = '0000000000000000000000000000000000000000' Then Begin
    // Working Tree Changes
    res := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'status', '-sb', '--porcelain']);
    result.BranchSelector.Local := '';
    result.BranchSelector.Remote := '';
    If res.Count > 0 Then Begin
      result.BranchSelector := ExtractBranchSelector(res[0]);
      res.Delete(0);
    End;
    result.LogMessage := ''; // Gibt es ja keine
    Separator := #32;
  End
  Else Begin
    res := RunCommand(aDir, 'git', ['log', '--format=%B', '-n', '1', Hash]);
    result.LogMessage := res.text;
    res.free;
    // Infos zu einem Bestimmten Commit
    res := RunCommand(aDir, 'git', ['-c', 'core.quotepath=false', 'show', '--pretty=format:', '--name-status', Hash]);
    result.BranchSelector.Local := 'todo..';
    result.BranchSelector.Remote := 'todo..';
    Separator := #9;
  End;
  result.CommitFileInfo := Nil;
  setlength(result.CommitFileInfo, Res.Count);
  cnt := 0;
  For i := 0 To Res.Count - 1 Do Begin
    If pos(Separator, Res[i]) = 0 Then Continue; // Leerzeilen
    result.CommitFileInfo[cnt] := ExtractCommitFileInfo(Res[i], Separator);
    inc(cnt);
  End;
  setlength(result.CommitFileInfo, cnt);
  res.free;
  // 2. Die "Diffs" nachladen
  LoadLineCounts(aDir, Hash, result);
End;

Function GetRepoSSHCommand(Const aDir: String): String;
Var
  res: TStringList;
Begin
  res := RunCommand(adir, 'git', ['config', 'core.sshCommand']);
  result := trim(res.text);
  res.free;
End;

Function GetRepoRemoteURL(Const aDir: String): String;
Var
  res: TStringList;
Begin
  res := RunCommand(adir, 'git', ['remote', 'get-url', 'origin']);
  result := trim(res.text);
  res.free;
End;

Procedure SetRepoSSHCommand(Const aDir: String; CMD: String);
Var
  res: TStringList;
Begin
  If trim(CMD) = '' Then Begin
    res := RunCommand(adir, 'git', ['config', '--unset', 'core.sshCommand']);
  End
  Else Begin
    res := RunCommand(adir, 'git', ['config', 'core.sshCommand', CMD]);
  End;
  res.free;
End;

Function GetBrancheInfo(Const aDir: String): TBranchInfo;
Var
  res: TStringList;
  i, ExitCode: Integer;
  s: String;
Begin
  result.Locals := Nil;
  result.Remotes := Nil;
  result.Destinations := Nil;
  result.ActualLocal := '';
  result.Upstream := '';
  result.ActualDestination := '';
  // Die Localen
  res := RunCommand(aDir, 'git', ['branch']);
  setlength(result.Locals, res.Count);
  For i := 0 To res.count - 1 Do Begin
    s := res[i];
    result.Locals[i] := trim(copy(s, 3, length(s)));
    If pos('*', copy(s, 1, 2)) <> 0 Then Begin
      result.ActualLocal := result.Locals[i];
      If pos('(', result.ActualLocal) = 1 Then result.ActualLocal := ''; // (HEAD detached at ...)
    End;
  End;
  res.free;
  // Destinations
  res := RunCommand(aDir, 'git', ['remote']);
  setlength(result.Destinations, res.count);
  For i := 0 To res.Count - 1 Do Begin
    Result.Destinations[i] := trim(res[i]);
  End;
  res.free;

  // Die Remotes
  res := RunCommand(aDir, 'git', ['branch', '-r']);
  For i := 0 To res.Count - 1 Do Begin
    If pos('->', res[i]) <> 0 Then Continue; // origin/HEAD -> origin/main ist kein eigener Branch
    setlength(result.Remotes, high(result.Remotes) + 2);
    result.Remotes[high(result.Remotes)] := trim(res[i]);
  End;
  res.free;

  // Welcher Remote Branch gehört zum aktuellen Branch
  res := RunCommand(aDir, 'git', ['rev-parse', '--abbrev-ref', '--symbolic-full-name', '@{upstream}'], ExitCode);
  If (ExitCode = 0) And (res.Count > 0) Then result.Upstream := trim(res[0]);
  res.free;
  For i := 0 To high(result.Destinations) Do Begin
    If pos(result.Destinations[i] + '/', result.Upstream) = 1 Then result.ActualDestination := result.Destinations[i];
  End;
  If (result.ActualDestination = '') And assigned(result.Destinations) Then Begin
    result.ActualDestination := result.Destinations[0];
    For i := 0 To high(result.Destinations) Do Begin
      If result.Destinations[i] = 'origin' Then result.ActualDestination := 'origin';
    End;
  End;
End;

Function GetActualHeadHash(Const aDir: String): String;
Var
  res: TStringList;
Begin
  res := RunCommand(aDir, 'git', ['rev-parse', 'HEAD']);
  result := '';
  If res.Count > 0 Then Result := res[0];
  res.free;
End;

Function GetRepoRoot(Const aDir: String): String;
Var
  Res: TStringlist;
Begin
  result := '';
  Try
    If FileExists(aDir) And (Not DirectoryExists(aDir)) Then Begin
      // In eine Datei kann nicht gewechselt werden, es würde das Repository des Arbeitsverzeichnisses gefunden
      res := RunCommand(ExtractFilePath(ExpandFileName(aDir)), 'git', ['rev-parse', '--show-toplevel']);
    End
    Else Begin
      res := RunCommand(aDir, 'git', ['rev-parse', '--show-toplevel']);
    End;
  Except
    On E: ECommandNotStarted Do Begin
      // Wird nur beim Programmstart aufgerufen, ohne git geht hier gar nichts
      showmessage(E.Message + LineEnding + LineEnding +
        'Please install git and make sure, that it can be found via PATH.');
      halt(1);
    End;
  End;
  If res.count > 0 Then Begin
    result := res[0];
{$IFDEF Windows}
    result := StringReplace(result, '/', PathDelim, [rfReplaceAll]);
{$ENDIF}
    If DirectoryExists(Result) Then Begin
      result := IncludeTrailingPathDelimiter(Result);
    End
    Else Begin
      result := '';
    End;
  End;
  res.free;
End;

Function AskForRepoRoot(aDir: String): String;
Var
  s: String;
Begin
  result := '';
  Repeat
    If aDir = '' Then
      s := 'Please select the folder of a git repository.'
    Else
      s := '"' + aDir + '" is not a valid git repository, please select another folder.';
    If Not SelectDirectory(s, '', aDir) Then exit;
    result := GetRepoRoot(aDir);
  Until result <> '';
End;

Function GetRepoSettings(Const aDir: String; aSource: String): TRepoSettings;
Var
  Res: TStringlist;
Begin
  aSource := '--' + aSource;
  // Username
  res := RunCommand(adir, 'git', ['config', aSource, 'user.name']);
  result.UserName := trim(res.text);
  res.free;
  // E-Mail
  res := RunCommand(adir, 'git', ['config', aSource, 'user.email']);
  result.EMail := trim(res.text);
  res.free;
  // Difftool
  res := RunCommand(adir, 'git', ['config', aSource, 'diff.tool']);
  result.DiffTool := trim(res.text);
  res.free;
  // LineEndings
  res := RunCommand(adir, 'git', ['config', aSource, 'core.eol']);
  result.eof := trim(res.text);
  res.free;
End;

Function GetEffectiveRepoSettings(Const aDir: String): TRepoSettings;
Var
  aGlobal, aSystem: TRepoSettings;
Begin
  // Loacl führt
  Result := GetRepoSettings(aDir, 'local');
  // Local definiert nicht "ausreichend" -> Erben von global
  If (Result.UserName = '') Or
    (Result.eof = '') Or
    (Result.EMail = '') Or
    (Result.DiffTool = '') Then Begin
    aGlobal := GetRepoSettings(aDir, 'global');
    If Result.UserName = '' Then result.UserName := aGlobal.UserName;
    If Result.eof = '' Then result.eof := aGlobal.eof;
    If Result.EMail = '' Then result.EMail := aGlobal.EMail;
    If Result.DiffTool = '' Then result.DiffTool := aGlobal.DiffTool;
  End;
  // (local und global) definieren nicht "ausreichend" -> Erben von system
  If (Result.UserName = '') Or
    (Result.eof = '') Or
    (Result.EMail = '') Or
    (Result.DiffTool = '') Then Begin
    aSystem := GetRepoSettings(aDir, 'system');
    If Result.UserName = '' Then result.UserName := aSystem.UserName;
    If Result.eof = '' Then result.eof := aSystem.eof;
    If Result.EMail = '' Then result.EMail := aSystem.EMail;
    If Result.DiffTool = '' Then result.DiffTool := aSystem.DiffTool;
  End;
End;

Function SetRepoSettings(Const aDir: String; aSource: String;
  Const aValue: TRepoSettings): String;

  Function SetValue(Const aName, aValue: String): String;
  Var
    Res: TStringlist;
    ExitCode: Integer;
  Begin
    result := '';
    If trim(aValue) = '' Then exit;
    res := RunCommand(adir, 'git', ['config', aSource, aName, trim(aValue)], ExitCode);
    If ExitCode <> 0 Then result := res.Text;
    res.free;
  End;

Begin
  aSource := '--' + aSource;
  result := SetValue('user.name', aValue.UserName);
  result := result + SetValue('user.email', aValue.EMail);
  result := result + SetValue('diff.tool', aValue.DiffTool);
  result := result + SetValue('core.eol', aValue.eof);
End;

End.

