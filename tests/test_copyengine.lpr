(******************************************************************************)
(*                                                                            *)
(* This file is part of CopyCommander2                                        *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(* Description : Konsolentest fuer ucopycommander.pas (ohne LCL)              *)
(*               Legt alles unterhalb des Temp Verzeichnisses an.             *)
(*               Exitcode = Anzahl der fehlgeschlagenen Tests                 *)
(*                                                                            *)
(******************************************************************************)
Program test_copyengine;

{$MODE objfpc}{$H+}
{$IFDEF Windows}
{$APPTYPE CONSOLE}
{$ENDIF}

Uses
{$IFDEF UNIX}
  cthreads, baseunix,
{$ENDIF}
{$IFDEF WINDOWS}
  windows,
{$ENDIF}
  Classes, SysUtils, process, FileUtil, LazFileUtils, ucopycommander;

Const
  Timeout = 10000; // ms, die ein einzelner Test maximal dauern darf

Type

  { TTester }

  TTester = Class
  public
    Worker: TWorkThread;
    Root: String;
    Errors, Questions: integer;
    ErrorText: String;
    PauseOnStart: Boolean; // Haelt die Engine an, sobald der erste Job startet
    PauseOnFile: String; // Haelt die Engine an, sobald ein Job mit diesem Dateinamen startet
    Started, Finished: integer;
    SubJobs: Array Of TJob;
    LastStatistic: TTransfereStatistic;
    Constructor Create(aName: String; aMoveByRename: Boolean = true);
    Destructor Destroy; override;
    Procedure OnStart(Sender: TObject; Job: TJob);
    Procedure OnStartFile(Sender: TObject; Job: TJob);
    Procedure OnFinish(Sender: TObject; Job: TJob);
    Procedure OnSubJobs(Sender: TObject; Const Job: TJob; Const aSubJobs: TJobArray);
    Procedure OnStatistic(Sender: TObject; Statistic: TTransfereStatistic);
    Function Add(aType: TJobType; aSource, aDest: String): TJob;
    Function Wait: Boolean; // False = Timeout
    Procedure WaitForStart;
    Procedure WriteF(aName, aContent: String);
    Function ReadF(aName: String): String;
    Function Has(aName: String): Boolean;
  End;

Var
  Failed: integer = 0;
  Passed: integer = 0;

Procedure Check(aOk: Boolean; aText: String);
Begin
  If aOk Then Begin
    inc(Passed);
    writeln('  ok    ', aText);
  End
  Else Begin
    inc(Failed);
    writeln('  FAIL  ', aText);
  End;
End;

Function P(aPath: String): String;
Begin
  result := StringReplace(aPath, '/', PathDelim, [rfReplaceAll]);
End;

(*
 * Legt einen Link auf ein Verzeichnis an (Windows: Junction, braucht keine Adminrechte)
 *)

Function MakeDirLink(aLink, aTarget: String): Boolean;
{$IFDEF Windows}
Var
  s: String;
{$ENDIF}
Begin
{$IFDEF Windows}
  result := RunCommand('cmd.exe', ['/c', 'mklink', '/J', aLink, aTarget], s, [poNoConsole]);
{$ELSE}
  result := fpSymlink(PChar(aTarget), PChar(aLink)) = 0;
{$ENDIF}
End;

{ TTester }

Constructor TTester.Create(aName: String; aMoveByRename: Boolean);
Begin
  Inherited Create;
  If aMoveByRename Then Begin
    writeln(aName);
  End
  Else Begin
    writeln(aName, ' (other drive)');
  End;
  Root := IncludeTrailingPathDelimiter(GetTempDir(false)) + 'cc2test_' + IntToStr(GetProcessID) + '_' + IntToStr(GetTickCount64) + PathDelim;
  ForceDirectories(Root);
  Worker := TWorkThread.Create(true);
  Worker.FreeOnTerminate := false;
  Worker.OnStartJob := @OnStart;
  Worker.OnFinishJob := @OnFinish;
  Worker.OnAddSubJobs := @OnSubJobs;
  Worker.OnByteTransfereStatistic := @OnStatistic;
  Worker.MoveByRename := aMoveByRename;
  Worker.Start;
End;

Destructor TTester.Destroy;
Begin
  Worker.OnStartJob := Nil;
  Worker.OnFinishJob := Nil;
  Worker.CancelAllJobs;
  Worker.Free;
  DeleteDirectory(Root, false);
  Inherited Destroy;
End;

Procedure TTester.OnStart(Sender: TObject; Job: TJob);
Begin
  inc(Started);
  If PauseOnStart Then Worker.JobPause := true;
  If (PauseOnFile <> '') And (ExtractFileName(Job.Source) = PauseOnFile) Then Worker.JobPause := true;
End;

Procedure TTester.OnStartFile(Sender: TObject; Job: TJob);
Begin
  // Den Verzeichnisjob selbst ignorieren
  If Job.JobType <> jtMoveFile Then exit;
  inc(Started);
  Worker.JobPause := true;
End;

Procedure TTester.OnFinish(Sender: TObject; Job: TJob);
Begin
  inc(Finished);
End;

Procedure TTester.OnSubJobs(Sender: TObject; Const Job: TJob; Const aSubJobs: TJobArray);
Var
  i: integer;
Begin
  setlength(SubJobs, length(aSubJobs));
  For i := 0 To high(aSubJobs) Do
    SubJobs[i] := aSubJobs[i];
End;

Procedure TTester.OnStatistic(Sender: TObject; Statistic: TTransfereStatistic);
Begin
  LastStatistic := Statistic;
End;

Function TTester.Add(aType: TJobType; aSource, aDest: String): TJob;
Begin
  result := TJob.Create;
  result.JobType := aType;
  result.Source := Root + P(aSource);
  If aDest <> '' Then result.Dest := Root + P(aDest);
  Worker.AddJob(result);
End;

Function TTester.Wait: Boolean;
Var
  t: QWord;
  idle: integer;
  ej: TErrorJob;
Begin
  t := GetTickCount64;
  idle := 0;
  While (idle < 20) And (GetTickCount64 - t < Timeout) Do Begin
    CheckSynchronize(1);
    If Worker.Busy Then Begin
      idle := 0;
    End
    Else Begin
      inc(idle);
      sleep(1);
    End;
    While Worker.HasErrorJobs Do Begin
      ej := Worker.PopErrorJob();
      inc(Errors);
      ErrorText := ErrorText + ej.ErrorMessage + ' ';
      ej.Job.Free;
    End;
    While Worker.HasQuestions Do Begin
      Worker.PopQuestion().Free; // "Skip"
      inc(Questions);
    End;
  End;
  result := idle >= 20;
  Check(result, 'finished in time');
End;

Procedure TTester.WaitForStart;
Var
  t: QWord;
Begin
  t := GetTickCount64;
  While (Started = 0) And (GetTickCount64 - t < Timeout) Do
    CheckSynchronize(1);
End;

Procedure TTester.WriteF(aName, aContent: String);
Var
  f: TFileStream;
Begin
  aName := Root + P(aName);
  ForceDirectories(ExtractFileDir(aName));
  f := TFileStream.Create(aName, fmCreate);
  If aContent <> '' Then f.WriteBuffer(aContent[1], length(aContent));
  f.Free;
End;

Function TTester.ReadF(aName: String): String;
Var
  f: TFileStream;
Begin
  result := '<missing>';
  aName := Root + P(aName);
  If Not FileExists(aName) Then exit;
  f := TFileStream.Create(aName, fmOpenRead Or fmShareDenyNone);
  result := '';
  setlength(result, f.Size);
  If f.Size > 0 Then f.ReadBuffer(result[1], f.Size);
  f.Free;
End;

Function TTester.Has(aName: String): Boolean;
Begin
  result := FileExists(Root + P(aName)) Or DirectoryExists(Root + P(aName));
End;

(******************************************************************************)

Procedure TestCopyAndMoveDir(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('copy / move directory', ByRename);
  t.WriteF('src/a.txt', 'aaa');
  t.WriteF('src/sub/b.txt', 'bbbb');
  ForceDirectories(t.Root + P('src/empty'));
  ForceDirectories(t.Root + P('cpy'));
  ForceDirectories(t.Root + P('mov'));
  t.Add(jtCopyDir, 'src', 'cpy/');
  t.Wait;
  Check((t.ReadF('cpy/src/a.txt') = 'aaa') And (t.ReadF('cpy/src/sub/b.txt') = 'bbbb') And t.Has('cpy/src/empty'), 'copied completely');
  t.Add(jtMoveDir, 'src', 'mov/');
  t.Wait;
  Check((t.ReadF('mov/src/a.txt') = 'aaa') And (t.ReadF('mov/src/sub/b.txt') = 'bbbb') And t.Has('mov/src/empty'), 'moved completely');
  Check(Not t.Has('src'), 'source is gone after move');
  Check(t.Errors = 0, 'no errors ' + t.ErrorText);
  t.Free;
End;

Procedure TestMoveDirMerge(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('move directory into an already existing one', ByRename);
  t.WriteF('src/same.txt', 'same');
  t.WriteF('src/new.txt', 'new');
  t.WriteF('src/sub/b.txt', 'bbbb');
  t.WriteF('dst/src/same.txt', 'same');
  t.WriteF('dst/src/old.txt', 'old');
  t.Add(jtMoveDir, 'src', 'dst/');
  t.Wait;
  Check((t.ReadF('dst/src/same.txt') = 'same') And (t.ReadF('dst/src/new.txt') = 'new') And (t.ReadF('dst/src/old.txt') = 'old') And (t.ReadF('dst/src/sub/b.txt') = 'bbbb'), 'merged');
  Check(Not t.Has('src'), 'source is gone');
  Check(t.Errors + t.Questions = 0, 'no errors, no questions ' + t.ErrorText);
  t.Free;
End;

Procedure TestMoveDirOntoItself(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('move directory, both views show the same directory', ByRename);
  t.WriteF('data/foo/a.txt', 'aaa');
  t.WriteF('data/foo/sub/b.txt', 'bbbb');
  t.Add(jtMoveDir, 'data/foo', 'data/');
  t.Wait;
  Check((t.ReadF('data/foo/a.txt') = 'aaa') And (t.ReadF('data/foo/sub/b.txt') = 'bbbb'), 'files are still there');
  t.Free;
End;

Procedure TestMoveFileOntoItself;
Var
  t: TTester;
Begin
  t := TTester.Create('move file, both views show the same directory');
  t.WriteF('data/a.txt', 'aaa');
  t.Add(jtMoveFile, 'data/a.txt', 'data/a.txt');
  t.Wait;
  Check(t.ReadF('data/a.txt') = 'aaa', 'file is still there');
  t.Free;
End;

Procedure TestCopyDirIntoItself;
Var
  t: TTester;
Begin
  t := TTester.Create('copy / move directory into its own subdirectory');
  t.WriteF('a/file.txt', 'aaa');
  ForceDirectories(t.Root + P('a/b'));
  t.Add(jtCopyDir, 'a', 'a/b/');
  t.Add(jtMoveDir, 'a', 'a/b/');
  t.Wait;
  Check(t.ReadF('a/file.txt') = 'aaa', 'source is untouched');
  Check(Not t.Has('a/b/a/b/a'), 'no endless recursion');
  Check(t.Errors = 2, 'is reported as error');
  t.Free;
End;

(*
 * Haelt die Engine an, waehrend sie mitten in einer Datei ist und bricht dann ab
 *)

Procedure TestCancelInsideFile(aType: TJobType; CancelAll: Boolean);
Const
  Size = 100000000;
Var
  t: TTester;
  j: TJob;
  start: QWord;
  s: String;
Begin
  If CancelAll Then Begin
    s := 'cancel all';
  End
  Else Begin
    s := 'cancel job';
  End;
  t := TTester.Create(s + ' while inside of a file, jobtype ' + inttostr(ord(aType)), false);
  t.WriteF('src/big.bin', StringOfChar('x', Size));
  t.WriteF('src/z.txt', 'z');
  ForceDirectories(t.Root + P('dst'));
  If aType In [jtCopyDir, jtMoveDir] Then Begin
    j := t.Add(aType, 'src', '');
    j.Dest := t.Root + P('dst/');
  End
  Else Begin
    j := t.Add(aType, 'src/big.bin', 'dst/src/big.bin');
  End;
  start := GetTickCount64;
  While (Not t.Has('dst/src/big.bin')) And (GetTickCount64 - start < Timeout) Do
    CheckSynchronize(0);
  t.Worker.JobPause := true;
  sleep(50);
  Check(FileSize(t.Root + P('dst/src/big.bin')) < Size, 'stopped inside of the file');
  If CancelAll Then Begin
    t.Worker.CancelAllJobs;
  End
  Else Begin
    t.Worker.CancelJob(j);
  End;
  t.Wait;
  Check(FileSize(t.Root + P('src/big.bin')) = Size, 'source is complete');
  Check(t.Has('src/z.txt'), 'other source file is untouched');
  Check(Not t.Has('dst/src/big.bin'), 'no incomplete file is left');
  Check(t.Errors = 0, 'no errors ' + t.ErrorText);
  t.Free;
End;

(*
 * Ein einzelner Subjob wird abgebrochen, der Rest muss weiter laufen
 *)

Procedure TestCancelSubJob;
Var
  t: TTester;
  i: integer;
  start: QWord;
  left, canceled: String;
Begin
  left := '';
  t := TTester.Create('move directory, one file is removed from the queue', false);
  For i := 0 To 9 Do
    t.WriteF('src/' + inttostr(i) + '.txt', inttostr(i));
  ForceDirectories(t.Root + P('dst'));
  t.Worker.OnStartJob := @t.OnStartFile;
  t.Add(jtMoveDir, 'src', 'dst/');
  start := GetTickCount64;
  While (t.Started = 0) And (GetTickCount64 - start < Timeout) Do
    CheckSynchronize(1);
  // Die Engine steht jetzt vor der 1. Datei
  canceled := ExtractFileName(t.SubJobs[5].Source);
  t.Worker.CancelJob(t.SubJobs[5]);
  t.Worker.OnStartJob := Nil;
  t.Worker.JobPause := false;
  t.Wait;
  For i := 0 To 9 Do Begin
    If t.Has('src/' + inttostr(i) + '.txt') Then left := left + inttostr(i) + '.txt';
  End;
  Check(left = canceled, 'only the canceled file is left: ' + left);
  Check(t.Has('src'), 'source folder with the canceled file is still there');
  Check(t.Errors = 0, 'no errors ' + t.ErrorText);
  t.Free;
End;

(*
 * "Fuer alle" muss auch dann noch gelten, wenn die Warteschlange zwischendurch leer laeuft
 *)

Procedure TestReplaceAll;
Var
  t: TTester;
  i, asked: integer;
  start: QWord;
  j: TJob;
  AllResult: TJobAnswers;
Begin
  t := TTester.Create('answer questions with "apply to all"', false);
  For i := 0 To 4 Do Begin
    t.WriteF('src/' + inttostr(i) + '.txt', 'new content');
    t.WriteF('dst/src/' + inttostr(i) + '.txt', 'old');
  End;
  t.Add(jtMoveDir, 'src', 'dst/');
  start := GetTickCount64;
  While t.Worker.Busy And (GetTickCount64 - start < Timeout) Do
    CheckSynchronize(1);
  asked := 0;
  While (t.Worker.Busy Or t.Worker.HasQuestions) And (GetTickCount64 - start < Timeout) Do Begin
    CheckSynchronize(1);
    If t.Worker.HasQuestions Then Begin
      AllResult := t.Worker.AllResult; // Muss vor PopQuestion ausgelesen werden, siehe TForm1.HandleQuestions
      j := t.Worker.PopQuestion();
      If AllResult = jaNotChoosen Then Begin
        inc(asked);
        j.ToAll := true;
        j.Answer := jaReplace;
      End
      Else Begin
        j.Answer := AllResult;
      End;
      t.Worker.AddJob(j);
      // Der Engine Zeit geben leer zu laufen
      For i := 1 To 20 Do Begin
        CheckSynchronize(1);
        sleep(1);
      End;
    End;
  End;
  Check(asked = 1, 'asked only once (' + inttostr(asked) + ')');
  Check((t.ReadF('dst/src/0.txt') = 'new content') And (t.ReadF('dst/src/4.txt') = 'new content'), 'all files are replaced');
  Check(Not t.Has('src'), 'source folder is gone after the last answer');
  t.Free;
End;

(*
 * Eine leere Datei, eine uebersprungene, eine kopierte: am Ende muss die Statistik aufgehen
 *)

Procedure TestStatistic;
Var
  t: TTester;
  start: QWord;
Begin
  t := TTester.Create('statistic');
  t.WriteF('src/a.bin', StringOfChar('x', 1000));
  t.WriteF('src/same.bin', StringOfChar('x', 500));
  t.WriteF('dst/src/same.bin', StringOfChar('x', 500));
  t.WriteF('src/empty.bin', '');
  t.WriteF('wait.bin', StringOfChar('x', 300));
  t.Worker.JobPause := true;
  t.Add(jtCopyDir, 'src', 'dst/');
  t.Add(jtCopyFile, 'wait.bin', 'dst/wait.bin');
  start := GetTickCount64;
  While GetTickCount64 - start < 1200 Do
    CheckSynchronize(1);
  Check((t.LastStatistic.TotalJobBytes = 1800) And (t.LastStatistic.BytesToCopyToFinishJobs = 1800), 'waiting jobs are measured');
  t.PauseOnStart := true;
  t.Started := 0;
  t.Worker.JobPause := false;
  t.WaitForStart;
  start := GetTickCount64;
  t.PauseOnStart := false;
  t.PauseOnFile := 'wait.bin';
  t.Worker.JobPause := false;
  While GetTickCount64 - start < 1200 Do
    CheckSynchronize(1);
  Check((t.LastStatistic.TotalJobBytes = 1800) And (t.LastStatistic.BytesCopiedInJobs = 1500) And (t.LastStatistic.BytesToCopyToFinishJobs = 300), 'finished directory is counted completely');
  t.Worker.JobPause := false;
  t.Wait;
  t.Free;
End;

Procedure TestMoveDirWithQuestion(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('move directory, one file exists in target and is skipped', ByRename);
  t.WriteF('src/a.txt', 'new content');
  t.WriteF('src/b.txt', 'b');
  t.WriteF('dst/src/a.txt', 'old');
  t.Add(jtMoveDir, 'src', 'dst/');
  t.Wait;
  Check(t.Questions = 1, 'user is asked once');
  Check(t.ReadF('src/a.txt') = 'new content', 'skipped file is still in source');
  Check(t.ReadF('dst/src/a.txt') = 'old', 'target file is untouched');
  Check((t.ReadF('dst/src/b.txt') = 'b') And (Not t.Has('src/b.txt')), 'the other file is moved');
  t.Free;
End;

Procedure TestSameSizeOtherContent(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('target has same size but other content', ByRename);
  t.WriteF('src/a.txt', 'version 2');
  t.WriteF('dst/a.txt', 'version 1');
  // Ohne das hier könnten beide Dateien den exakt gleichen Zeitstempel haben
  FileSetDate(t.Root + P('dst/a.txt'), DateTimeToFileDate(EncodeDate(2020, 5, 17)));
  t.Add(jtCopyFile, 'src/a.txt', 'dst/a.txt');
  t.Wait;
  Check(t.Questions = 1, 'copy: user is asked');
  t.Questions := 0;
  t.WriteF('mv/a.txt', 'version 2');
  t.WriteF('dst/mv/a.txt', 'version 1');
  t.Add(jtMoveDir, 'mv', 'dst/');
  t.Wait;
  Check((t.ReadF('mv/a.txt') = 'version 2') Or (t.ReadF('dst/mv/a.txt') = 'version 2'), 'move: new content still exists somewhere');
  t.Free;
End;

Procedure TestSkipAllKeepsAnswer;
Var
  t: TTester;
  j: TJob;
Begin
  t := TTester.Create('"skip all" does not overrule jobs that already have an answer');
  t.WriteF('src/a.txt', 'new a');
  t.WriteF('src/b.txt', 'new b');
  t.WriteF('dst/a.txt', 'old');
  t.WriteF('dst/b.txt', 'old');
  t.Worker.JobPause := true;
  j := TJob.Create;
  j.JobType := jtCopyFile;
  j.Source := t.Root + P('src/a.txt');
  j.Dest := t.Root + P('dst/a.txt');
  j.Answer := jaSkip;
  j.ToAll := true;
  t.Worker.AddJob(j);
  j := TJob.Create;
  j.JobType := jtCopyFile;
  j.Source := t.Root + P('src/b.txt');
  j.Dest := t.Root + P('dst/b.txt');
  j.Answer := jaReplace; // So kommen die Jobs aus dem Diff und Sync Dialog
  t.Worker.AddJob(j);
  t.Worker.JobPause := false;
  t.Wait;
  Check(t.ReadF('dst/a.txt') = 'old', 'skipped file is untouched');
  Check(t.ReadF('dst/b.txt') = 'new b', 'file with answer "replace" is replaced');
  t.Free;
End;

Procedure TestReplaceKeepsTargetOnReadError;
Var
  t: TTester;
  j: TJob;
{$IFDEF Windows}
  lock: TFileStream;
{$ENDIF}
Begin
  t := TTester.Create('replace, but source is not readable');
  t.WriteF('src/a.txt', 'new content');
  t.WriteF('dst/a.txt', 'old');
{$IFDEF Windows}
  lock := TFileStream.Create(t.Root + P('src/a.txt'), fmOpenReadWrite Or fmShareExclusive);
{$ELSE}
  fpChmod(t.Root + 'src/a.txt', 0);
{$ENDIF}
  j := TJob.Create;
  j.JobType := jtMoveFile;
  j.Source := t.Root + P('src/a.txt');
  j.Dest := t.Root + P('dst/a.txt');
  j.Answer := jaReplace;
  t.Worker.AddJob(j);
  t.Wait;
{$IFDEF Windows}
  lock.free;
  Check(t.Errors = 1, 'is reported: ' + t.ErrorText);
  Check(t.ReadF('dst/a.txt') = 'old', 'old target file is still there');
{$ELSE}
  // Unter Linux darf man eine nicht lesbare Datei durchaus verschieben
  fpChmod(t.Root + 'src/a.txt', &644);
  fpChmod(t.Root + 'dst/a.txt', &644);
  Check((t.ReadF('dst/a.txt') = 'old') Or (t.ReadF('dst/a.txt') = 'new content'), 'target file is still there');
{$ENDIF}
  t.Free;
End;

Procedure TestSharedRead;
Var
  t: TTester;
  other: TFileStream;
Begin
  t := TTester.Create('source is opened for writing by an other program');
  t.WriteF('src/log.txt', 'line 1');
  ForceDirectories(t.Root + P('dst'));
  other := TFileStream.Create(t.Root + P('src/log.txt'), fmOpenReadWrite Or fmShareDenyNone);
  t.Add(jtCopyFile, 'src/log.txt', 'dst/log.txt');
  t.Wait;
  other.free;
  Check(t.ReadF('dst/log.txt') = 'line 1', 'is copied ' + t.ErrorText);
  t.Free;
End;

Procedure TestDirLinks(ByRename: Boolean);
Var
  t: TTester;
Begin
  t := TTester.Create('directory links', ByRename);
  t.WriteF('precious/keep.txt', 'keep me');
  t.WriteF('work/a.txt', 'aaa');
  If Not MakeDirLink(t.Root + P('work/link'), t.Root + 'precious') Then Begin
    writeln('  skip  could not create link');
    t.free;
    exit;
  End;
  t.WriteF('work2/a.txt', 'aaa');
  MakeDirLink(t.Root + P('work2/link'), t.Root + 'precious');
  MakeDirLink(t.Root + 'directlink', t.Root + 'precious');
  ForceDirectories(t.Root + P('dst/work2')); // erzwingt das "Einzelweise" verschieben
  t.Add(jtDelDir, 'work', '');
  t.Wait;
  Check(t.ReadF('precious/keep.txt') = 'keep me', 'delete: content behind the link survives');
  Check(Not t.Has('work'), 'delete: directory with link is gone');
  t.WriteF('precious/keep.txt', 'keep me');
  t.Add(jtDelDir, 'directlink', '');
  t.Wait;
  Check(t.ReadF('precious/keep.txt') = 'keep me', 'delete link itself: content survives');
  Check(Not DirectoryExists(t.Root + 'directlink'), 'delete link itself: link is gone');
  t.WriteF('precious/keep.txt', 'keep me');
  t.Add(jtMoveDir, 'work2', 'dst/');
  t.Wait;
  Check(t.ReadF('precious/keep.txt') = 'keep me', 'move: content behind the link survives');
  t.Free;
End;

Procedure TestDelEmptyFolders;
Var
  t: TTester;
Begin
  t := TTester.Create('delete empty subfolders');
  ForceDirectories(t.Root + P('dir/e1/e2'));
  ForceDirectories(t.Root + P('dir/e3'));
  t.Add(jtDelEmptyFolders, 'dir/', '');
  t.Wait;
  Check(t.Has('dir') And (Not t.Has('dir/e1')) And (Not t.Has('dir/e3')), 'subfolders are gone, the folder itself stays');
  Check(t.Errors = 0, 'no errors ' + t.ErrorText);
  t.WriteF('dir2/full/a.txt', 'a');
  ForceDirectories(t.Root + P('dir2/full/e1'));
  ForceDirectories(t.Root + P('dir2/e2'));
  t.Add(jtDelEmptyFolders, 'dir2/', '');
  t.Wait;
  Check(t.Has('dir2/full/a.txt') And (Not t.Has('dir2/full/e1')) And (Not t.Has('dir2/e2')), 'folders with files stay');
  t.Free;
End;

Procedure TestTimestamp;
Var
  t: TTester;
  d: LongInt;
{$IFDEF UNIX}
  st: TStat;
{$ENDIF}
Begin
  t := TTester.Create('file attributes');
  t.WriteF('src/a.sh', 'aaa');
  ForceDirectories(t.Root + P('dst'));
  d := DateTimeToFileDate(EncodeDate(2020, 5, 17) + EncodeTime(12, 30, 10, 0));
  FileSetDate(t.Root + P('src/a.sh'), d);
{$IFDEF UNIX}
  fpChmod(t.Root + 'src/a.sh', &755);
{$ENDIF}
  t.Add(jtCopyFile, 'src/a.sh', 'dst/a.sh');
  t.Wait;
  Check(FileAge(t.Root + P('dst/a.sh')) = d, 'copy has the date of the source');
{$IFDEF UNIX}
  fpStat(t.Root + 'dst/a.sh', st);
  Check(st.st_mode And &777 = &755, 'copy is still executable');
{$ENDIF}
  t.Free;
End;

(*
 * Bricht beim Ersetzen einer Datei mitten drin ab
 *)

Procedure TestCancelReplace;
Var
  t: TTester;
  j: TJob;
  start: QWord;
  sr: TSearchRec;
  cnt: integer;
Begin
  t := TTester.Create('cancel while a file is replaced', false);
  t.WriteF('src/big.bin', StringOfChar('x', 100000000));
  t.WriteF('dst/big.bin', 'old version');
  j := TJob.Create;
  j.JobType := jtCopyFile;
  j.Source := t.Root + P('src/big.bin');
  j.Dest := t.Root + P('dst/big.bin');
  j.Answer := jaReplace;
  t.Worker.AddJob(j);
  start := GetTickCount64;
  // Warten bis das Kopieren los geht, dann gibt es im Zielordner 2 Dateien
  Repeat
    CheckSynchronize(0);
    cnt := 0;
    If FindFirst(t.Root + P('dst/*'), faAnyFile And Not faDirectory, sr) = 0 Then
      Repeat
        inc(cnt);
      Until FindNext(sr) <> 0;
    FindClose(sr);
  Until (cnt = 2) Or (GetTickCount64 - start > Timeout);
  t.Worker.JobPause := true;
  t.Worker.CancelJob(j);
  t.Wait;
  Check(t.ReadF('dst/big.bin') = 'old version', 'old target is untouched');
  Check(FindFirst(t.Root + P('dst/*.tmp'), faAnyFile, sr) <> 0, 'no temporary file is left');
  FindClose(sr);
  t.Free;
End;

(*
 * Schreibgeschützte Verzeichnisse und Dateien (Windows vergibt das Attribut z.B. an Ordner mit eigenem Icon)
 *)

Procedure TestReadOnly;
Var
  t: TTester;
  j: TJob;
Begin
  t := TTester.Create('read only files and directories', false);
  t.WriteF('del/a.txt', 'aaa');
  t.WriteF('mov/sub/a.txt', 'aaa');
  t.WriteF('src/b.txt', 'new content');
  t.WriteF('dst/b.txt', 'old');
  ForceDirectories(t.Root + P('empty/e1'));
{$IFDEF Windows}
  FileSetAttr(t.Root + 'del', faReadOnly);
  FileSetAttr(t.Root + P('mov/sub'), faReadOnly);
  FileSetAttr(t.Root + P('empty/e1'), faReadOnly);
  FileSetAttr(t.Root + P('dst/b.txt'), faReadOnly);
{$ELSE}
  fpChmod(t.Root + 'dst/b.txt', &444);
{$ENDIF}
  t.Add(jtDelDir, 'del', '');
  t.Add(jtMoveDir, 'mov', 'dst/');
  t.Add(jtDelEmptyFolders, 'empty/', '');
  j := TJob.Create;
  j.JobType := jtCopyFile;
  j.Source := t.Root + P('src/b.txt');
  j.Dest := t.Root + P('dst/b.txt');
  j.Answer := jaReplace;
  t.Worker.AddJob(j);
  t.Wait;
  Check(Not t.Has('del'), 'deleted');
  Check((Not t.Has('mov')) And (t.ReadF('dst/mov/sub/a.txt') = 'aaa'), 'moved');
  Check(Not t.Has('empty/e1'), 'empty folder is deleted');
  Check(t.ReadF('dst/b.txt') = 'new content', 'read only target is replaced');
  Check(t.Errors = 0, 'no errors ' + t.ErrorText);
  t.Free;
End;

(*
 * Bei einem Fehler "wiederholen" darf eine alte "für alle" Antwort nicht für andere Jobs gelten
 *)

Procedure TestRetryIsNotToAll;
Var
  t: TTester;
  j: TJob;
Begin
  t := TTester.Create('retry of a job that was answered with "for all"');
  j := TJob.Create;
  j.JobType := jtCopyFile;
  j.Source := t.Root + P('src/a.txt');
  j.Dest := t.Root + P('dst/a.txt');
  j.Answer := jaReplace;
  j.ToAll := true;
  t.Worker.JobPause := true;
  t.Worker.AddJob(j);
  Check(t.Worker.AllResult = jaReplace, 'answer is valid for all');
  Check((Not j.ToAll) And (j.Answer = jaReplace), 'but only once');
  t.Worker.JobPause := false;
  t.Wait;
  t.Free;
End;

(*
 * "Wiederholen" eines übersprungenen Links muss im richtigen Verzeichnis landen
 *)

Procedure TestRetryLink;
Var
  t: TTester;
  ej: TErrorJob;
  start: QWord;
Begin
  t := TTester.Create('retry of a skipped link', false);
  t.WriteF('other/keep.txt', 'keep');
  t.WriteF('src/aaa/bbb/x.txt', 'x');
  ForceDirectories(t.Root + P('dst'));
  MakeDirLink(t.Root + P('src/zlink'), t.Root + 'other');
  t.Add(jtCopyDir, 'src', 'dst/');
  start := GetTickCount64;
  While (Not t.Worker.HasErrorJobs) And (GetTickCount64 - start < Timeout) Do
    CheckSynchronize(1);
  ej := t.Worker.PopErrorJob;
  Check(assigned(ej.Job), 'link is reported');
  If assigned(ej.Job) Then t.Worker.AddJob(ej.Job);
  t.Wait;
  Check(t.ReadF('dst/src/zlink/keep.txt') = 'keep', 'retry copies to the right folder');
  Check(t.ReadF('other/keep.txt') = 'keep', 'original is untouched');
  t.Free;
End;

(*
 * Eine Exception in einem der Eventhandler darf den Thread nicht beenden
 *)

Type
  THandler = Class
    Procedure OnFinish(Sender: TObject; Job: TJob);
  End;

Procedure THandler.OnFinish(Sender: TObject; Job: TJob);
Begin
  Raise Exception.Create('from handler');
End;

Procedure TestHandlerException;
Var
  t: TTester;
  h: THandler;
Begin
  t := TTester.Create('exception inside of a event handler');
  h := THandler.Create;
  t.Worker.OnFinishJob := @h.OnFinish;
  t.WriteF('src/a.txt', 'a');
  t.WriteF('src/b.txt', 'b');
  t.Add(jtCopyFile, 'src/a.txt', 'dst/a.txt');
  t.Add(jtCopyFile, 'src/b.txt', 'dst/b.txt');
  t.Wait;
  Check(t.ReadF('dst/b.txt') = 'b', 'next job is still done');
  Check(t.Errors = 2, 'is reported: ' + t.ErrorText);
  t.Free;
  h.Free;
End;

(*
 * Zwischen Einreihen und Ausführen wurde aus der Datei ein Verzeichnis
 *)

Procedure TestDelFileIsDir;
Var
  t: TTester;
Begin
  t := TTester.Create('delete file, but it is a directory by now');
  t.WriteF('x/a.txt', 'a');
  t.Add(jtDelFile, 'x', '');
  t.Wait;
  Check(t.ReadF('x/a.txt') = 'a', 'directory is still there');
  Check(t.Errors = 1, 'is reported: ' + t.ErrorText);
  t.Free;
End;

(*
 * Pfade vergleichen, auch über Links hinweg
 *)

Procedure TestIsInsideDir;
Var
  t: TTester;
  old: String;
Begin
  t := TTester.Create('IsInsideDir / IsSameFile');
  ForceDirectories(t.Root + P('t/sub/deep'));
  ForceDirectories(t.Root + P('t2'));
  MakeDirLink(t.Root + 'link', t.Root + P('t/sub'));
  Check(IsInsideDir(t.Root + P('t/sub'), t.Root + 't'), 'subdirectory');
  Check(IsInsideDir(t.Root + P('t/not/existing/'), t.Root + P('t/')), 'not existing subdirectory');
  Check(IsInsideDir(t.Root + 't', t.Root + 't'), 'the directory itself');
  Check(Not IsInsideDir(t.Root + 't2', t.Root + 't'), 'same beginning of the name');
  Check(Not IsInsideDir(t.Root + 't', t.Root + P('t/sub')), 'parent directory');
  Check(IsInsideDir(t.Root + 'link', t.Root + 't'), 'by a link');
  Check(IsInsideDir(t.Root + P('link/deep'), t.Root + 't'), 'subdirectory of a link');
  Check(IsInsideDir(t.Root + P('t/sub/deep'), t.Root + 'link'), 'link is the parent');
  MakeDirLink(t.Root + 'link2', t.Root + 'link');
  MakeDirLink(t.Root + 'link3', t.Root + P('link2/deep'));
  Check(IsInsideDir(t.Root + 'link3', t.Root + 't'), 'link to a link');
  Check(Not IsInsideDir(t.Root + 'link3', t.Root + 't2'), 'link to a link, other directory');
  old := GetCurrentDir;
  SetCurrentDir(t.Root + 't2');
  Check(Not IsInsideDir(t.Root + 't', t.Root + 't2'), 'actual directory of the application, 1');
  Check(Not IsSameFile(ExtractFileDrive(t.Root) + PathDelim, t.Root + 't2'), 'actual directory of the application, 2');
  Check(IsInsideDir(t.Root + 't2', ExtractFileDrive(t.Root) + PathDelim), 'root directory is parent of everything');
  SetCurrentDir(old);
{$IFDEF Windows}
  RemoveDir(t.Root + 'link3');
  RemoveDir(t.Root + 'link2');
  RemoveDir(t.Root + 'link');
{$ENDIF}
  t.Free;
End;

{$IFDEF UNIX}
(*
 * Lesen aus einer Pipe würde für immer warten
 *)

Procedure TestFifo;
Var
  t: TTester;
Begin
  t := TTester.Create('named pipe');
  fpMkFifo(t.Root + 'pipe', &644);
  t.WriteF('src/a.txt', 'a');
  fpSymlink(PChar(t.Root + 'pipe'), PChar(t.Root + 'src/plink'));
  ForceDirectories(t.Root + 'dst');
  t.Add(jtCopyFile, 'pipe', 'dst/pipe');
  t.Add(jtCopyDir, 'src', 'dst/');
  If t.Wait Then Begin
    Check(t.ReadF('dst/src/a.txt') = 'a', 'other files are copied');
    Check(t.Errors = 2, 'is reported: ' + t.ErrorText);
    t.Free;
  End;
End;

(*
 * Ein Link im Ziel, der ins Leere zeigt wird ersetzt, und nicht das worauf er zeigt neu angelegt
 *)

Procedure TestDanglingTarget;
Var
  t: TTester;
Begin
  t := TTester.Create('target is a dangling link');
  t.WriteF('src/a.txt', 'a');
  ForceDirectories(t.Root + 'dst');
  fpSymlink(PChar(t.Root + 'nowhere.txt'), PChar(t.Root + 'dst/a.txt'));
  t.Add(jtCopyFile, 'src/a.txt', 'dst/a.txt');
  t.Wait;
  Check(t.ReadF('dst/a.txt') = 'a', 'copied');
  Check(Not t.Has('nowhere.txt'), 'nothing is created outside of the target');
  t.Free;
End;

Function FileSec(aName: String; aNanoSec: cint): Boolean;
Var
  s: String;
Begin
  result := RunCommand('/usr/bin/touch', ['-d', '2026-01-02 03:04:05.' + inttostr(aNanoSec), aName], s, []);
End;

Procedure TestSameSecond;
Var
  t: TTester;
Begin
  t := TTester.Create('source is changed again within the same second');
  t.WriteF('src/a.txt', 'version 1');
  FileSec(t.Root + 'src/a.txt', 1);
  ForceDirectories(t.Root + 'dst');
  t.Add(jtCopyFile, 'src/a.txt', 'dst/a.txt');
  t.Wait;
  t.WriteF('src/a.txt', 'version 2');
  FileSec(t.Root + 'src/a.txt', 9);
  t.Add(jtCopyFile, 'src/a.txt', 'dst/a.txt');
  t.Wait;
  Check(t.Questions = 1, 'change is detected');
  t.Free;
End;
{$ENDIF}

(*
 * Setzt die Änderungszeit einer Datei auf eine Ortszeit
 *)

{$IFDEF WINDOWS}
Function TzSpecificLocalTimeToSystemTime(Zone: Pointer; Local, Utc: LPSYSTEMTIME): WINBOOL; stdcall; external 'kernel32';
{$ENDIF}

Procedure SetLocalTime(Const aFile: String; Const aTime: TDateTime);
{$IFDEF WINDOWS}
Var
  local, utc: TSystemTime;
  ft: TFileTime;
  h: THandle;
Begin
  DateTimeToSystemTime(aTime, local);
  TzSpecificLocalTimeToSystemTime(Nil, @local, @utc);
  SystemTimeToFileTime(utc, ft);
  h := FileOpen(aFile, fmOpenReadWrite);
  windows.SetFileTime(h, Nil, Nil, @ft);
  FileClose(h);
End;
{$ELSE}
Var
  s: String;
Begin
  RunCommand('touch', ['-t', FormatDateTime('YYYYMMDDHHNN.SS', aTime), aFile], s);
End;
{$ENDIF}

Procedure TestSummerTime;
Var
  t: TTester;
  Summer, Winter: TDateTime;
Begin
  t := TTester.Create('file times in summer and winter');
  t.WriteF('s.txt', 's');
  t.WriteF('w.txt', 'w');
  Summer := EncodeDate(2026, 7, 1) + EncodeTime(12, 30, 10, 0);
  Winter := EncodeDate(2026, 1, 15) + EncodeTime(12, 30, 10, 0);
  SetLocalTime(t.Root + 's.txt', Summer);
  SetLocalTime(t.Root + 'w.txt', Winter);
  Check(abs(GetFileDate(t.Root + 's.txt') - Summer) < 0.1 / SecsPerDay, 'summer');
  Check(abs(GetFileDate(t.Root + 'w.txt') - Winter) < 0.1 / SecsPerDay, 'winter');
  Check(GetFileDate(t.Root + 'x.txt') = 0, 'missing file');
  t.Free;
End;

Procedure TestCancelJob;
Var
  t: TTester;
  j: TJob;
Begin
  t := TTester.Create('remove a waiting job from the queue');
  t.WriteF('src/1.txt', '1');
  t.WriteF('src/2.txt', '2');
  t.WriteF('src/3.txt', '3');
  ForceDirectories(t.Root + P('dst'));
  t.PauseOnStart := true;
  t.Add(jtMoveFile, 'src/1.txt', 'dst/1.txt');
  j := t.Add(jtMoveFile, 'src/2.txt', 'dst/2.txt');
  t.Add(jtMoveFile, 'src/3.txt', 'dst/3.txt');
  t.WaitForStart;
  t.PauseOnStart := false;
  t.Worker.CancelJob(j);
  t.Worker.JobPause := false;
  t.Wait;
  Check((t.ReadF('dst/1.txt') = '1') And (t.ReadF('dst/3.txt') = '3'), 'the other jobs are done');
  Check(t.Has('src/2.txt') And (Not t.Has('dst/2.txt')), 'canceled job is not done');
  Check(t.Finished = 3, 'every job is reported exactly once as finished');
  t.Free;
End;

{$IFDEF UNIX}
(*
 * Eine zu kurze Antwort von write (Quota, volle Platte) ist kein Erfolg. Aufruf ueber eine Shell mit
 * begrenzter Dateigroesse, siehe Hauptprogramm.
 *)

Procedure TestShortWrite;
Var
  t: TTester;
Begin
  t := TTester.Create('filesystem accepts only a part of the last block (ulimit -f 9)');
  t.WriteF('src/a.bin', StringOfChar('x', 9000)); // Passt
  ForceDirectories(t.Root + P('dst'));
  // Auf 10000 Byte bringen, ohne selbst am Limit zu scheitern -> geht nur vor dem Limit, deswegen kommt die Datei von aussen
  t.Add(jtCopyFile, '../cc2_10000.bin', 'dst/a.bin');
  t.Wait;
  Check(t.Errors = 1, 'is reported: ' + t.ErrorText);
  Check(Not t.Has('dst/a.bin'), 'no incomplete file is left');
  t.Free;
End;

Procedure RunShortWrite;
Var
  f: TFileStream;
  s, fn: String;
  p: TProcess;
Begin
  fn := IncludeTrailingPathDelimiter(GetTempDir(false)) + 'cc2_10000.bin';
  s := StringOfChar('y', 10000);
  f := TFileStream.Create(fn, fmCreate);
  f.WriteBuffer(s[1], length(s));
  f.free;
  p := TProcess.Create(Nil);
  p.Executable := '/bin/bash';
  p.Parameters.Add('-c');
  p.Parameters.Add('trap "" XFSZ; ulimit -f 9; exec "$0" shortwrite');
  p.Parameters.Add(ParamStr(0));
  p.Options := [poWaitOnExit];
  p.Execute;
  If p.ExitStatus <> 0 Then inc(Failed);
  p.free;
  SysUtils.DeleteFile(fn);
End;
{$ENDIF}

Begin
{$IFDEF UNIX}
  If ParamStr(1) = 'shortwrite' Then Begin
    TestShortWrite;
    halt(Failed);
  End;
{$ENDIF}
  TestCopyAndMoveDir(true);
  TestCopyAndMoveDir(false);
  TestMoveDirMerge(true);
  TestMoveDirMerge(false);
  TestMoveDirOntoItself(true);
  TestMoveDirOntoItself(false);
  TestMoveFileOntoItself;
  TestCopyDirIntoItself;
  TestCancelInsideFile(jtCopyFile, true);
  TestCancelInsideFile(jtMoveFile, true);
  TestCancelInsideFile(jtMoveFile, false);
  TestCancelInsideFile(jtMoveDir, true);
  TestCancelInsideFile(jtMoveDir, false);
  TestCancelSubJob;
  TestReplaceAll;
  TestStatistic;
  TestMoveDirWithQuestion(true);
  TestMoveDirWithQuestion(false);
  TestSameSizeOtherContent(true);
  TestSameSizeOtherContent(false);
  TestSkipAllKeepsAnswer;
  TestReplaceKeepsTargetOnReadError;
  TestSharedRead;
  TestDirLinks(true);
  TestDirLinks(false);
  TestDelEmptyFolders;
  TestTimestamp;
  TestSummerTime;
  TestCancelJob;
  TestCancelReplace;
  TestReadOnly;
  TestRetryIsNotToAll;
  TestRetryLink;
  TestHandlerException;
  TestDelFileIsDir;
  TestIsInsideDir;
{$IFDEF UNIX}
  TestFifo;
  TestDanglingTarget;
  TestSameSecond;
  RunShortWrite;
{$ENDIF}
  writeln;
  writeln(Passed, ' ok, ', Failed, ' failed');
  halt(Failed);
End.
