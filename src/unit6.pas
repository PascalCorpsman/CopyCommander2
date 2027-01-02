(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of CopyCommander2                                        *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit6;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, udirsync,
  ucopycommander;

Type

  { TForm6 }

  TForm6 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    Edit1: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Memo1: TMemo;
    SaveDialog1: TSaveDialog;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private
    SourceFiles, DestFiles: TFileList;
    Info: TReportInfos;
    RenameList: TRenameList; // Umbenennungen in Destfiles
    CopyList, // Kopieen von Source nach Dest
    DelList: TFileList; // Löschungen in DestFiles
    fExcludes: TStringArray; // Die Excludes des letzten Scans

    Function CheckFolders(Out Warnings: String): String;
    Procedure RemoveUnsafeRenames;
    Procedure RemoveExistingFromDelList;
    Procedure InvalidateLists; // Verwirft alle Listen, Übernehmen geht erst nach einem neuen Scan wieder
    Procedure SetButtons(aEnabled: Boolean);
  public
    Procedure Init(Source, Target: String);

  End;

Var
  Form6: TForm6;

Implementation

{$R *.lfm}

Uses unit1, LazFileUtils, LazUTF8;

{ TForm6 }

Procedure TForm6.FormCreate(Sender: TObject);
Begin
  caption := 'Sync';
  Edit1.text := '.git;.svn';
End;

Procedure TForm6.Init(Source, Target: String);
Begin
  Label3.Caption := Source;
  Label4.Caption := Target;
  InvalidateLists;
End;

Procedure TForm6.InvalidateLists;
Begin
  Memo1.Clear;

  SourceFiles := Nil;
  DestFiles := Nil;

  RenameList := Nil;
  CopyList := Nil;
  DelList := Nil;

  Button3.Enabled := false;
  Button4.Enabled := false;
End;

(*
 * Excludes werden als Teilstring im gesamten Pfad gesucht. Gehört ein Teil davon zu einem der beiden Wurzelverzeichnisse
 * (z.B. weil der Pfad aus dem Report eingetragen wurde), dann würde nur in der Quelle oder nur im Ziel etwas ausgeschlossen
 * und damit z.B. die Sicherung eines Ordners gelöscht. Dieser Teil muss also weg, aus "C:\Quelle\Ordner" wird "\Ordner".
 *)

Function CutRootOfExclude(Const aExclude, SourceRoot, TargetRoot: String): String;
Var
  i: Integer;
  s: String;
Begin
  result := aExclude;
  i := length(result) - 1;
  While i > 1 Do Begin
    If result[i] = PathDelim Then Begin
      s := copy(result, 1, i);
      If SourceRoot.EndsWith(s) Or TargetRoot.EndsWith(s) Then Begin
        delete(result, 1, i - 1);
        i := length(result); // Der Rest kann immer noch zum anderen Wurzelverzeichnis passen
      End;
    End;
    dec(i);
  End;
End;

(*
 * ScanDirToBuffer folgt auch Links und übergeht Verzeichnisse, die es nicht lesen kann, ohne etwas zu melden. Beides kann
 * dazu führen, dass Dateien gelöscht werden, die gar nicht gelöscht werden dürfen:
 *  - Quelle nicht lesbar -> sieht leer aus -> die Sicherung davon im Ziel würde gelöscht
 *  - Link im Ziel        -> das worauf er zeigt würde gelöscht
 *
 * result   = Alles, was das Synchronisieren verhindert, '' = alles in Ordnung
 * Warnings = Alles, was nicht mit bearbeitet werden kann, aber auch nicht gefährlich ist
 *)

Function TForm6.CheckFolders(Out Warnings: String): String;
Var
  SourceRoot, TargetRoot, Errors, Warn: String;

  Function IsExcluded(Const aPath: String): Boolean;
  Var
    i: Integer;
  Begin
    result := false;
    For i := 0 To high(fExcludes) Do
      If pos(fExcludes[i], aPath) <> 0 Then result := true;
  End;

  Function Exists(Const aPath: String): Boolean;
  Begin
    result := FileExistsUTF8(aPath) Or DirectoryExistsUTF8(aPath);
  End;

  Function CanRead(Const aDir: String): Boolean; // aDir endet mit PathDelim
  Var
    sr: TSearchRec;
    res: LongInt;
  Begin
    res := FindFirstUTF8(aDir + '*', faScan, sr);
    // Ein leeres Laufwerk hat unter Windows nicht mal "." und "..", 2 = ERROR_FILE_NOT_FOUND
    result := (res = 0){$IFDEF Windows} Or (res = 2){$ENDIF};
    FindCloseUTF8(sr);
  End;

  (*
   * True, wenn der Link aLink (liegt in Root + aSubDir) auf eines der Verzeichnisse zeigt, über die wir zu ihm gekommen sind
   *)
  Function IsLoop(Const Root, aSubDir, aLink: String): Boolean;
  Var
    dir: String;
  Begin
    result := true;
    dir := Root + aSubDir;
    While length(dir) >= length(Root) Do Begin
      If IsInsideDir(dir, aLink) Then exit;
      dir := ExtractFilePath(ExcludeTrailingPathDelimiter(dir));
    End;
    result := false;
  End;

  Procedure Check(Const Root, aSubDir: String); // aSubDir = '' oder endet mit PathDelim
  Var
    sr: TSearchRec;
    res: LongInt;
    fn: String;
    IsSource, IsDir: Boolean;
  Begin
    IsSource := Root = SourceRoot;
    If Not CanRead(Root + aSubDir) Then Begin
      // Ist der Ordner im Ziel auch nicht lesbar (z.B. "System Volume Information"), dann wird dort auch nichts gelöscht
      If IsSource And CanRead(TargetRoot + aSubDir) Then
        Errors := Errors + LineEnding + 'Unable to read: ' + Root + aSubDir
      Else
        Warn := Warn + LineEnding + 'Unable to read: ' + Root + aSubDir;
      exit;
    End;
    res := FindFirstUTF8(Root + aSubDir + '*', faScan, sr);
    While res = 0 Do Begin
      fn := aSubDir + sr.Name;
      IsDir := ((sr.Attr And faDirectory) <> 0) Or (IsLink(sr) And DirectoryExistsUTF8(Root + fn));
      If (sr.Name <> '.') And (sr.Name <> '..') And (Not IsExcluded(Root + fn)) And
        (Not (IsDir And IsExcluded(Root + fn + PathDelim))) Then Begin
        If IsLink(sr) Then Begin
          If DirectoryExistsUTF8(Root + fn) Then Begin
            If Not CanRead(Root + fn + PathDelim) Then Begin
              // Z.B. "Anwendungsdaten" im Benutzerprofil, darf nicht gelesen werden und führt damit auch nirgends hin
              Check(Root, fn + PathDelim);
            End
            Else If IsLoop(Root, aSubDir, Root + fn) Then Begin
              Errors := Errors + LineEnding + 'Link to a parent folder: ' + Root + fn;
            End
            Else If (Not IsSource) And (IsInsideDir(Root + fn, SourceRoot) Or IsInsideDir(SourceRoot, Root + fn)) Then Begin
              Errors := Errors + LineEnding + 'Link to the source folder: ' + Root + fn;
            End
            Else If (Not IsSource) And (Not DirectoryExistsUTF8(SourceRoot + fn)) Then Begin
              Errors := Errors + LineEnding + 'Link to an other folder: ' + Root + fn;
            End
            Else Begin
              Check(Root, fn + PathDelim);
            End;
          End
          Else If IsSource And (Not FileExistsUTF8(Root + fn)) Then Begin
            // Der Link zeigt ins Leere (z.B. weil das Laufwerk gerade nicht da ist)
            If Exists(TargetRoot + fn) Then
              Errors := Errors + LineEnding + 'Target of link does not exist: ' + Root + fn
            Else
              Warn := Warn + LineEnding + 'Target of link does not exist: ' + Root + fn;
          End;
        End
        Else If IsDir Then Begin
          Check(Root, fn + PathDelim);
        End;
      End;
      res := FindNextUTF8(sr);
    End;
    FindCloseUTF8(sr);
  End;

Begin
  Errors := '';
  Warn := '';
  SourceRoot := IncludeTrailingPathDelimiter(Label3.Caption);
  TargetRoot := IncludeTrailingPathDelimiter(Label4.Caption);
  Check(SourceRoot, '');
  Check(TargetRoot, '');
  Warnings := Warn;
  result := Errors;
End;

(*
 * Ohne md5 Vergleich ist nur bekannt, dass die Dateien gleich groß sind. Eine Datei die es im Ziel schon gibt darf dadurch
 * nicht ersetzt werden, denn mit falschem Inhalt aber richtiger Größe würde sie danach für immer als "in sync" gelten.
 *)

Procedure TForm6.RemoveUnsafeRenames;

  Procedure Add(Var aList: TFileList; Const aFile: String; aSize: Int64);
  Begin
    setlength(aList, length(aList) + 1);
    aList[high(aList)].FileName := aFile;
    aList[high(aList)].FileSize := aSize;
  End;

Var
  i, cnt: Integer;
Begin
  cnt := 0;
  For i := 0 To high(RenameList) Do Begin
    If FileExistsUTF8(IncludeTrailingPathDelimiter(Label4.Caption) + RenameList[i].DestFile) Then Begin
      Add(DelList, RenameList[i].SourceFile, RenameList[i].FileSize);
      Add(CopyList, RenameList[i].DestFile, RenameList[i].FileSize);
    End
    Else Begin
      RenameList[cnt] := RenameList[i];
      inc(cnt);
    End;
  End;
  setlength(RenameList, cnt);
End;

(*
 * GenerateJobLists unterscheidet Groß- / Kleinschreibung, Windows nicht. Aus Foo.txt und foo.txt wird dann "Foo.txt kopieren"
 * und "foo.txt löschen", also ein und die selbe Datei. Was es in der Quelle gibt darf im Ziel nie gelöscht werden.
 *)

Procedure TForm6.RemoveExistingFromDelList;
Var
  i, cnt: Integer;
Begin
  cnt := 0;
  For i := 0 To high(DelList) Do Begin
    If FileExistsUTF8(IncludeTrailingPathDelimiter(Label3.Caption) + DelList[i].FileName) Then Continue;
    DelList[cnt] := DelList[i];
    inc(cnt);
  End;
  setlength(DelList, cnt);
End;

Procedure TForm6.SetButtons(aEnabled: Boolean);
Begin
  Button1.Enabled := aEnabled;
  Button2.Enabled := aEnabled;
  Button3.Enabled := aEnabled;
  Button4.Enabled := aEnabled;
  Button5.Enabled := aEnabled;
  Edit1.Enabled := aEnabled;
  CheckBox2.Enabled := aEnabled;
End;

Procedure TForm6.Button1Click(Sender: TObject);
Begin
  // Exchange Target / Source
  Init(Label4.Caption, Label3.Caption);
End;

Procedure TForm6.Button2Click(Sender: TObject);
Var
  s: String;
  oldN, N: QWord;

  Procedure AppendLog(aText: String);
  Begin
    memo1.Append(aText);
    Application.ProcessMessages;
  End;

  Procedure AppendTimeDelta(aText: String);
  Begin
    n := GetTickCount64;
    If CheckBox1.Checked Then Begin
      AppendLog(aText + ', ' + PrettyTime(n - oldN));
    End;
    oldN := n;
  End;
Var
  Warning, Exclude: String;
  Parts: TStringArray;
  i: Integer;
Begin
  InvalidateLists;
  If Not DirectoryExistsutf8(label3.Caption) Then Begin
    ShowMessage('Error: "' + label3.Caption + '" is not a valid source directory.');
    exit;
  End;
  If Not DirectoryExistsutf8(label4.Caption) Then Begin
    ShowMessage('Error: "' + label4.Caption + '" is not a valid target directory.');
    exit;
  End;
  If IsSameFile(label3.caption, label4.caption) Then Begin
    ShowMessage('Error, source and target are the same directories.');
    exit;
  End;
  If IsInsideDir(label3.caption, label4.caption) Or IsInsideDir(label4.caption, label3.caption) Then Begin
    ShowMessage('Error, one of the directories is located inside the other one.');
    exit;
  End;
  oldN := GetTickCount64;
  AppendLog('Start: ' + FormatDateTime('YYYY.MM.DD, HH:NN:SS', now));
  fExcludes := Nil;
  s := StringReplace(Edit1.Text, '*', '', [rfReplaceAll]);
  Parts := s.Split([';']);
  For i := 0 To high(Parts) Do Begin
    If trim(Parts[i]) = '' Then Continue;
    Exclude := CutRootOfExclude(trim(Parts[i]), label3.Caption, label4.Caption);
    If Exclude <> trim(Parts[i]) Then AppendLog('Exclude "' + trim(Parts[i]) + '" is used as "' + Exclude + '"');
    setlength(fExcludes, length(fExcludes) + 1);
    fExcludes[high(fExcludes)] := Exclude;
  End;
  (*
   * ScanDirToBuffer sucht die Excludes auch im Pfad der beiden Wurzelverzeichnisse. Wäre dort einer enthalten,
   * dann wird auf dieser Seite gar nichts gefunden und z.B. das ganze Ziel gelöscht !
   *)
  For i := 0 To high(fExcludes) Do Begin
    If (pos(fExcludes[i], label3.Caption) <> 0) Or (pos(fExcludes[i], label4.Caption) <> 0) Then Begin
      ShowMessage('Error, the exclude "' + fExcludes[i] + '" is part of the source or target path, this would exclude everything.');
      exit;
    End;
  End;
  SetButtons(false); // AppendLog bearbeitet auch Benutzereingaben
  Try
    s := CheckFolders(Warning);
    If Warning <> '' Then AppendLog('These files / folders are ignored:' + Warning);
    AppendTimeDelta('finished checking folders');
    If s <> '' Then Begin
      AppendLog('Aborted, files would be deleted by mistake:' + s);
      SetButtons(true);
      Button3.Enabled := false;
      Button4.Enabled := false;
      ShowMessage('Error, files would be deleted by mistake. Please solve this first, or add the folders to "Exclude".' + LineEnding + LineEnding + 'See the report for details.');
      exit;
    End;
    // Scan Source and Sort
    ScanDirToBuffer(label3.Caption, fExcludes, SourceFiles);
    AppendTimeDelta('finished scanning source');
    SortFileList(SourceFiles);
    AppendTimeDelta('finished sorting source');
    AppendLog(format('Found %d files in %s', [length(SourceFiles), label3.Caption]));
    // Scan Dest and Sort
    ScanDirToBuffer(label4.Caption, fExcludes, DestFiles);
    AppendTimeDelta('finished scanning target');
    SortFileList(DestFiles);
    AppendTimeDelta('finished sorting target');
    AppendLog(format('Found %d files in %s', [length(DestFiles), label4.Caption]));
    Warning := GenerateJobLists(label3.Caption, label4.Caption, SourceFiles, DestFiles, RenameList, CopyList, DelList, CheckBox2.Checked, false);
    If Not CheckBox2.Checked Then RemoveUnsafeRenames;
    RemoveExistingFromDelList;
    If warning <> '' Then Begin
      showmessage('Warning, file rename heuristic will fail on the following files (this could be avoided, if md5 comparing is enabled): ' + Warning);
    End;
    AppendTimeDelta('finished generating jobs');
    info.CopyInfo := FileSizeToString(FileListToSize(CopyList));
    info.DelInfo := FileSizeToString(FileListToSize(DelList));
    info.RenameInfo := FileSizeToString(RenameFileListToSize(RenameList));
    s := format(
      LineEnding +
      '%d files of size %s can be renamed' + LineEnding +
      '%d files of size %s need to be copied' + LineEnding +
      '%d files of size %s need to be deleted' + LineEnding +
      '%d files are already in sync' + LineEnding
      , [
      length(RenameList), FileSizeToString(RenameFileListToSize(RenameList))
        , length(CopyList), FileSizeToString(FileListToSize(CopyList))
        , length(DelList), FileSizeToString(FileListToSize(DelList))
        , (length(SourceFiles) - (length(CopyList) + length(RenameList)))
        ]);
    AppendLog(s);
  Except
    SetButtons(true);
    InvalidateLists;
    Raise;
  End;
  AppendLog('Finished: ' + FormatDateTime('YYYY.MM.DD, HH:NN:SS', now));
  SetButtons(true);
  If (length(CopyList) = 0) And (length(DelList) = 0) And (length(RenameList) = 0) Then Begin
    showmessage('Both folders are in sync.');
  End;
End;

Procedure TForm6.Button3Click(Sender: TObject);
Begin
  // Export Lists
  If SaveDialog1.Execute Then Begin
    CreateReportFile(SaveDialog1.FileName, label3.Caption, label4.Caption, RenameList, CopyList, DelList, Info);
  End;
End;

Procedure TForm6.Button4Click(Sender: TObject);
Var
  i: Integer;
  Res, OldName, NewName: String;
  j: TJob;
Begin
  // Apply Lists
  If length(DelList) + length(CopyList) + length(RenameList) = 0 Then Begin
    // Dann ist evtl noch das Löschen der Leeren Ordner gewünscht
    If Not CheckBox3.Checked Then Begin
      showmessage('Both folders are in sync, there is nothing to do.');
      exit;
    End;
  End;
  If length(DelList) > 0 Then Begin
    Res := format('%d file(s) will be permanently deleted in' + LineEnding + '%s', [length(DelList), label4.Caption]);
    If length(SourceFiles) = 0 Then Begin
      Res := 'Attention, the source folder is empty !' + LineEnding + LineEnding + Res;
    End;
    If MessageDlg('Sync', Res + LineEnding + LineEnding + 'Do you want to continue?', mtWarning, [mbYes, mbNo], 0, mbNo) <> mrYes Then exit;
  End;
  // 1. Renamings
  For i := 0 To high(RenameList) Do Begin
    OldName := label4.Caption + RenameList[i].SourceFile;
    NewName := label4.Caption + RenameList[i].DestFile;
    // Gibt es NewName schon, dann hat die Datei noch einen veralteten Inhalt und darf ersetzt werden
    If EnsureDirectory(ExtractFileDir(NewName)) And RenameOnSameVolume(OldName, NewName, true) Then Continue;
    // Schreibgeschützt, ein anderes Laufwerk ist im Zielverzeichnis eingehängt .. -> das kann der Workthread besser (inkl. Fehlermeldung)
    j := TJob.Create();
    j.Source := OldName;
    j.Dest := NewName;
    j.JobType := jtMoveFile;
    j.Answer := jaReplace;
    form1.AddToJobQueue(j);
  End;
  // 2. Deletions -- Das muss vorher gemacht werden
  //    1. Dass auch genug platz frei wird zum Kopieren
  //    2. Weil es sein kann, dass ein "abgebrochener Kopiervorgang" Reste übrig gelassen hat die bereinigt werden müssen.
  For i := 0 To high(DelList) Do Begin
    j := TJob.Create();
    j.Source := label4.Caption + DelList[i].FileName;
    j.Dest := '';
    j.JobType := jtDelFile;
    form1.AddToJobQueue(j);
  End;
  // 3. Copy Jobs
  For i := 0 To high(CopyList) Do Begin
    j := TJob.Create();
    j.Source := label3.Caption + CopyList[i].FileName;
    j.Dest := label4.Caption + CopyList[i].FileName;
    j.JobType := jtCopyFile;
    j.Answer := jaReplace; // Die Zieldatei gibt es ggf. schon, sonst kommen mitten drin lauter Rückfragen
    form1.AddToJobQueue(j);
  End;
  If CheckBox3.Checked Then Begin
    j := TJob.Create();
    j.Source := label4.Caption;
    j.Dest := '';
    j.JobType := jtDelEmptyFolders;
    j.Excludes := String.Join(';', fExcludes); // Sonst wird z.B. ein .git Ordner im Ziel beschädigt
    form1.AddToJobQueue(j);
  End;
  ModalResult := mrOK;
End;

Procedure TForm6.Button6Click(Sender: TObject);
Begin
  showmessage(
    'With the sync tool you can easily create any jobs to' + LineEnding +
    'hard sync target folder to source folder.' + LineEnding + LineEnding +
    'This means, that all files in target folder that are not existing' + LineEnding +
    'in source are automatically deleted.' + LineEnding +
    'Renamed / moved files are recognized and handled accordingly.' + LineEnding +
    'When finished, both folders contain the same content.'
    );
End;

Procedure TForm6.Edit1Change(Sender: TObject);
Begin
  // Die Listen passen nicht mehr zu den Einstellungen
  InvalidateLists;
End;

End.

