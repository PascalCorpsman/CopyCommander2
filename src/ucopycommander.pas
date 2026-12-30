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
Unit ucopycommander;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, ufifo;

Const
  (*
   * Messung (Windows 11, NVMe, 512MB Datei, Mittelwert aus 3 Läufen):
   *    4 KB ->  346 MB / s
   *   16 KB ->  710 MB / s
   *   64 KB -> 1245 MB / s
   *  256 KB -> 1412 MB / s
   *    1 MB -> 1398 MB / s
   *)
  FileCopyBufferSize = 256 * 1024;

{$WARN SYMBOL_PLATFORM OFF}
  (*
   * faSymLink sorgt unter Linux dafür, dass FindFirst die Links selbst und nicht deren Ziel liefert.
   *)
  faScan = faAnyFile Or faSymLink;

Type


  TJobType = (
    jtCopyDir,
    jtCopyFile,
    jtMoveDir,
    jtMoveFile,
    jtDelFile,
    jtDelDir,
    jtDelEmptyFolders,
    jtRemoveDir // Nur Intern, Abschluss von jtMoveDir: Löscht Source nur dann, wenn es wirklich leer ist
    );

  TJobAnswers = (
    jaNotChoosen, // Der User hat sich noch nicht entschieden
    jaReplace, // Die Zieldatei soll mit der Quelldatei überschrieben werden
    jaSkip // Das Kopieren dieser einen Datei soll Abgrbrochen werden
    );

  { TJob }

  TJob = Class // Das müsste natürlich eigentlich gar keine Klasse sein, aber es muss leider von TObject abgeleitet sein ..
  public
    Source: String;
    Dest: String;
    JobType: TJobType;
    UseTrash: Boolean; // Nur für jtDelFile, jtDelDir: True = in den Papierkorb, False = endgültig löschen
    // Es folgen die Antwortmöglichkeiten die ein User eingegeben haben kann
    ToAll: Boolean;
    Answer: TJobAnswers;
    (*
     * Ab hier interne Verwaltung durch TWorkThread
     *)
    Canceled: Boolean; // Der User will den Job nicht mehr, der WorkThread räumt ihn dann selbst ab
    Reported: Boolean; // True, wenn OnFinishJob für diesen Job bereits aufgerufen wurde (nur im Kontext des Mainthread benutzen)
    Size: Int64; // Anzahl der Bytes, die für diesen Job kopiert werden müssen, -1 = noch nicht ermittelt
    Counted: Boolean; // True, wenn Size in der Statistik enthalten ist
    Excludes: String; // Nur für jtDelEmptyFolders: Teilstrings mit ";" getrennt, Verzeichnisse die einen davon enthalten bleiben unberührt
    MoveRoot: String; // Nur für jtMoveFile: Das Verzeichnis, dass via jtMoveDir verschoben wird und zu dem diese Datei gehört
    Constructor Create();
  End;

  TJobArray = Array Of TJob;

  TTransfereStatistic = Record
    TransferedBytesInLast1000ms: UInt64; // Anzahl Bytes welche in den letzten 1000ms übertragen wurden.
    JobsToDo: integer; // Anzahl noch Aussstehender Jobs
    SubJobsTodo: integer; // Anzahl der noch zu bearbeitenden SubJobs
    BytesToCopyToFinishJobs: UInt64; // Anzahl der "Bytes" die kopiert werden müssen um alle offenen Jobs Ab zu arbeiten \
    BytesCopiedInJobs: UInt64; // Anzahl Bytes, welche gesammt kopiert wurden                                             > Sobald alle Jobs abgearbeitet wurden, gehen diese Zähler wieder auf 0
    TotalJobBytes: uint64; // Gesammt Anzahl an Bytes welche zur Abarbeitung der Jobs kopiert werden müssen              /
  End;

  TOnJobEvent = Procedure(Sender: TObject; Job: TJob) Of Object;
  TOnFileCopyProgress = Procedure(Sender: TObject; Const Job: TJob; Percent: Byte) Of Object;
  TOnByteTransfereStatistic = Procedure(Sender: TObject; Statistic: TTransfereStatistic) Of Object;
  TOnAddSubJobs = Procedure(Sender: TObject; Const Job: TJob; Const SubJobs: TJobArray) Of Object;

  TErrorJob = Record
    Job: TJob;
    ErrorMessage: String;
  End;

  TJobFifo = specialize TFifo < TJob > ;
  TErrorJobFifo = specialize TFifo < TErrorJob > ;

  TJobResult = (
    jrOK, // Erledigt, vom User übersprungen oder Abgebrochen
    jrError, // Fehlgeschlagen, Details stehen in fJobError
    jrQuestion // Der User muss erst gefragt werden
    );

  { TWorkThread }

  TWorkThread = Class(TThread)
  private
    fBusy: integer; // 0 = nichts mehr zu tun, > 0 Wir arbeiten noch irgendwas..
    fAJob: TJob; // Der Job der Im Moment Abgearbeitet wird.
    fRootJob: TJob; // Der Job aus FInJobFifo zu dem fAJob gehört (bei Verzeichnissen ist fAJob ein Subjob)
    fJobProgress: Byte; // Fortschritt in Prozent füf den Aktuellen Job
    fStatistic: TTransfereStatistic;
    fStatisticTimeStamp: QWord; // Zeitstempel an dem das letzte Mal "aufgenommen" wurde
    fBytesTotal, fBytesDone: Int64; // Basis der Statistik, werden nur im WorkThread benutzt
    fNewJobs: Boolean; // True, wenn es Jobs gibt die noch nicht in fBytesTotal enthalten sind
    fUnmeasuredJob: TJob; // Siehe CountJob
    fCopyBuffer: Array Of Byte;

    FCancelallJobs: Boolean; // Wenn True, dann wird einfach alles abgebrochen
    FInJobFifo: TJobFifo; // Alle noch ab zu arbeitenden Jobs
    fSubJubFifo: TJobFifo; // Jobs wie Copy / Move / Del Ordner benötigen Subjobs, die Variable wird nur in DoJob benötigt, so muss sie nicht ständig erzeugt und wieder frei gegeben werden..
    FErrorJobFifo: TErrorJobFifo; // Alle Jobs die einen Fehler hatten, und deren Fehlermeldung
    FQuestionJobFifo: TJobFifo; // Alle Jobs welche
    fAllResult: TJobAnswers; // Wenn ein Nutzer eine "für" alle antwort gemacht hat gillt die immer so lange bis alle Jobs abgearbeitet sind.

    fLCLSubJobArray: TJobArray; // Zum Synchronized aufruf mit LCLOnAddSubJobs
    fLCLErrorJob: TErrorJob; // Zum Synchronized aufruf mit LCLAddErrorJob

    fJobError: String; // Details warum ein Job fehlgeschlagen ist

    Function IsCanceled: Boolean; // True, wenn der Aktuelle Job nicht weiter bearbeitet werden soll
    Function WaitWhilePaused: Boolean; // Wartet so lange Pause ist, False = es wurde Abgebrochen

    Function FileCopy(Const Source, Dest: String): Boolean; // Die Funktion, welche das Tatsächliche Datei kopieren macht
    Function DeleteIdenticalSource(Const Source, Dest: String): Boolean;
    Function FilesAreEqual(Const FileA, FileB: String; TrustTimestamp: Boolean): Boolean;
    Function DeleteTree(Const aPath: String): Boolean; // Löscht eine Datei, einen Link oder ein Verzeichnis samt Inhalt, folgt dabei niemals Links
    Function getHasErrorJobs: Boolean;
    Function GetHasQuestions: Boolean;
    Function getPendingJobs: Integer;

    Procedure Init(); // Ersatz für Create
    Procedure TearDown(); // Ersatz für Destroy

    Function DoJob(): Boolean; // Führt fAJob aus und meldet das Ergebnis, False = der Job darf nicht freigegeben werden
    Function ProcessJob(): TJobResult; // Die Eigentliche Arbeit von DoJob
    Function ProcessFileJob(): TJobResult; // jtCopyFile, jtMoveFile
    Function ProcessDirJob(): TJobResult; // jtCopyDir, jtMoveDir
    Procedure ReportError(Const Job: TJob; Const Msg: String); // Für zusätzliche Fehler, die nicht fAJob selbst betreffen

    Function CountJob(Const Dummy, Job: TJob): Boolean; // Callback für MeasureNewJobs
    Procedure MeasureNewJobs; // Ermittelt die noch fehlenden Größen aller Jobs in der Warteschlange
    Function MeasureDir(Const aDir: String): Int64; // Wie GetDirSize, aber abbrechbar
    Procedure FreeWaitingJob; // Entfernt den vordersten Job ohne ihn aus zu führen

    Procedure CheckForOnFileTransfereStatistic; // Generiert den VCL Aufrufe für die Statistiken

    Function CompareJobs(Const a, b: TJob): Boolean; // Vergleich 2 Jobs, true Wenn Gleich
    (*
     * Alle Folgenden Proceduren werden via Synchronize aufgerufen.
     *)
    Procedure LCLOnByteTransfereStatistic;
    Procedure LCLOnStartJob();
    Procedure LCLOnFinishJob();
    Procedure LCLOnErrorJob();
    Procedure LCLOnQuestionJob();
    Procedure LCLAddErrorJob();
    Procedure LCLOnAddSubJobs();
    Procedure HandlerException(e: Exception);
    Procedure ReportFinished(Const Job: TJob); // Ruft OnFinishJob genau ein mal je Job auf
  public
    OnByteTransfereStatistic: TOnByteTransfereStatistic; // Wird alle 1000ms aufgerufen und gibt an, wie viel Bytes seit her übertragen wurden.
    OnStartJob: TOnJobEvent;
    OnFileCopyProgress: TOnFileCopyProgress;
    OnFinishJob: TOnJobEvent;
    OnAddSubJobs: TOnAddSubJobs; // Wird aufgerufen, wenn ein Job job so komplex ist dass er in Unterjobs zerlegt wurde
    JobPause: Boolean; // Wenn True, wird das Aktuelle Kopieren Paussiert, Achtung, das darf nicht "PAUSE" heißen sonst verhällt sich der Thread sehr strange.
    MoveByRename: Boolean; // Default True: Innerhalb eines Laufwerks wird durch Umbenennen verschoben, False = immer Kopieren + Löschen

    Property AllResult: TJobAnswers read fAllResult; // Die Antwort auf alle Fragen
    Property HasErrorJobs: Boolean read getHasErrorJobs;
    Property HasQuestions: Boolean read GetHasQuestions;
    Property PendingJobs: Integer read getPendingJobs;

    Constructor Create(CreateSuspended: Boolean);
    Destructor Destroy; override;

    Procedure Execute; override;

    (*
     * Alle folgenden Routinen dürfen nur aus dem Mainthread heraus aufgerufen werden
     *)
    Procedure AddJob(Const Job: TJob);
    Function ExistJob(Const Job: TJob): Boolean;

    Function Busy: Boolean; // True, wenn der Worker noch irgendwas zu tun hat...

    Procedure CancelAllJobs();

    Function PopErrorJob(): TErrorJob;

    Procedure CancelJob(Job: TJob); // Bricht den Job ab bzw. nimmt ihn aus der Warteschlange, Job ist danach nicht mehr gültig !

    Function TopQuestion(): TJob;
    Function PopQuestion(): TJob;
  End;

  (*
   * Ermittelt die Dateigröße einer gegebenen Datei, Fehler = 0
   *)
Function GetFileSize(Filename: String): Int64;
Function GetDirSize(Directory: String): Int64;

(*
 * True, wenn sr (gesucht mit faScan) ein Link (Symlink, Junction) ist. In Links auf Verzeichnisse darf niemals
 * abgestiegen werden, sonst wird z.B. beim Löschen der Inhalt eines ganz anderen Verzeichnisses gelöscht !
 *)
Function IsLink(Const sr: TSearchRec): Boolean;

(*
 * Zeitpunkt der letzten Änderung in Ortszeit. sr.TimeStamp und FileAge rechnen immer mit der gerade gültigen
 * Zeitverschiebung und liegen deswegen bei Dateien aus der anderen Jahreshälfte (Sommer- / Winterzeit) um 1h daneben.
 * GetFileDate: Fehler = 0
 *)
Function FileTimeOf(Const sr: TSearchRec): TDateTime;
Function GetFileDate(Const Filename: String): TDateTime;

(*
 * True, wenn beide Namen auf die selbe Datei / das selbe Verzeichnis zeigen (auch über Links, subst, Netzlaufwerke ..)
 *)
Function IsSameFile(Const FileA, FileB: String): Boolean;

(*
 * True, wenn aPath das Verzeichnis aDir ist, oder darin liegt (auch über Links, subst ..). aPath muss (noch) nicht existieren
 *)
Function IsInsideDir(aPath: String; Const aDir: String): Boolean;

(*
 * Stellt sicher, dass aDir existiert. Im Unterschied zu ForceDirectoriesUTF8 wird zuerst nach aDir selbst und erst
 * dann nach den höheren Verzeichnissen gesehen. Die sind nicht immer lesbar und auf Netzlaufwerken ist das schneller.
 *)
Function EnsureDirectory(Const aDir: String): Boolean;

(*
 * Verschiebt eine Datei / Verzeichnis innerhalb eines Laufwerks, ohne die Daten an zu fassen.
 * False = geht nicht (z.B. anderes Laufwerk), es wurde dann nichts verändert.
 *)
Function RenameOnSameVolume(Const Source, Dest: String; Replace: Boolean): Boolean;

(*
 * True, wenn Dateien unterhalb von aPath in den Papierkorb verschoben werden können
 *)
Function TrashAvailable(Const aPath: String): Boolean;

(*
 * Verschiebt eine Datei oder ein Verzeichnis in den Papierkorb
 *)
Function MoveToTrash(Const aPath: String; Out ErrorMsg: String): Boolean;

(*
 * Wandelt eine Dateigröße in Bytes um in einen "pretty" Printed String
 *)
Function FileSizeToString(Value: Int64): String;

(*
 * wandelt eine Zeit um in "pretty" Printed String
 *)
Function PrettyTime(Time_in_ms: UInt64): String;

(*
 * Wandelt einen Jop in einen Einzeiligen String um
 *)
Function JobToString(Const Job: TJob): String;

(*
 * Freier Platz in Byte, -1 = konnte nicht ermittelt werden
 *)
Function GetFreeDiskSpaceOf(afolder: String): int64;

Function GetAllAvailableDrives(): TStringList;

(*
 * Listet alle Leeren Unterverzeichnisse von aDir auf (von "innen" nach "außen"), aDir selbst ist nicht enthalten.
 * Verzeichnisse, deren Pfad einen der Excludes enthält gelten als nicht leer.
 *)
Function GetEmptySubDirs(aDir: String; Const Excludes: TStringArray): TStringList;

Implementation

Uses
  FileUtil, LazFileUtils, LazUTF8, math, process
{$IFDEF Windows}
  , windows, shellapi, activex
{$ENDIF}
{$IFDEF Unix}
  , baseunix, unix
{$ENDIF}
  ;

Procedure Nop();
Begin

End;

Function IsLink(Const sr: TSearchRec): Boolean;
{$IFDEF Windows}
Const
  TAG_MOUNT_POINT = $A0000003;
  TAG_SYMLINK = $A000000C;
{$ENDIF}
Begin
  result := (sr.Attr And faSymLink) <> 0;
{$IFDEF Windows}
  // Unter Windows haben z.B. auch OneDrive Dateien dieses Attribut -> genauer hin sehen
  result := result And ((sr.FindData.dwReserved0 = TAG_MOUNT_POINT) Or (sr.FindData.dwReserved0 = TAG_SYMLINK));
{$ENDIF}
End;

{$IFDEF Unix}
Type
{$PACKRECORDS C}
  TLibcTime = Record // struct tm
    tm_sec, tm_min, tm_hour, tm_mday, tm_mon, tm_year, tm_wday, tm_yday, tm_isdst: cint;
    tm_gmtoff: clong;
    tm_zone: PChar;
  End;
{$PACKRECORDS DEFAULT}

Function localtime_r(Time: ptime_t; Local: Pointer): Pointer; cdecl; external 'c';
{$ENDIF}

Function FileTimeOf(Const sr: TSearchRec): TDateTime;
{$IFDEF Windows}
Var
  utc, local: TSystemTime;
Begin
  If FileTimeToSystemTime(sr.FindData.ftLastWriteTime, utc) And
    SystemTimeToTzSpecificLocalTime(Nil, @utc, @local) Then Begin
    local.wMilliseconds := 0;
    result := SystemTimeToDateTime(local);
  End
  Else
    result := sr.TimeStamp;
End;
{$ELSE}
Var
  utc: time_t;
  t: TLibcTime;
  d, c: TDateTime;
Begin
  utc := sr.Time;
  If assigned(localtime_r(@utc, @t)) And
    TryEncodeDate(t.tm_year + 1900, t.tm_mon + 1, t.tm_mday, d) And
    TryEncodeTime(t.tm_hour, t.tm_min, min(t.tm_sec, 59), 0, c) Then
    result := d + c
  Else
    result := sr.TimeStamp;
End;
{$ENDIF}

Function GetFileDate(Const Filename: String): TDateTime;
Var
  sr: TSearchRec;
Begin
  result := 0;
  If FindFirstUTF8(Filename, faAnyFile, sr) = 0 Then Begin
    result := FileTimeOf(sr);
    FindCloseUTF8(sr);
  End;
End;

Function IsDotDir(Const sr: TSearchRec): Boolean;
Begin
  result := (sr.Name = '.') Or (sr.Name = '..');
End;

Function OSErrorText: String;
Begin
  result := SysErrorMessageUTF8(GetLastOSError);
End;

(*
 * Wie DeleteFileUTF8, unter Windows wird aber ein ggf. vorhandener Schreibschutz (z.B. in .git Ordnern) entfernt
 *)

Function DeleteFileForced(Const Filename: String): Boolean;
{$IFDEF Windows}
Var
  attr: LongInt;
{$ENDIF}
Begin
  result := DeleteFileUTF8(Filename);
{$IFDEF Windows}
  If Not result Then Begin
    attr := FileGetAttrUTF8(Filename);
    If (attr <> -1) And ((attr And faReadOnly) <> 0) And (FileSetAttrUTF8(Filename, attr And Not faReadOnly) = 0) Then Begin
      result := DeleteFileUTF8(Filename);
      If Not result Then FileSetAttrUTF8(Filename, attr);
    End;
  End;
{$ENDIF}
End;

(*
 * Wie RemoveDirUTF8, unter Windows wird aber ein ggf. vorhandener Schreibschutz (z.B. Ordner mit eigenem Icon) entfernt
 *)

Function RemoveDirForced(Const aDir: String): Boolean;
{$IFDEF Windows}
Var
  attr: LongInt;
  d: String;
{$ENDIF}
Begin
  result := RemoveDirUTF8(aDir);
{$IFDEF Windows}
  If Not result Then Begin
    d := ExcludeTrailingPathDelimiter(aDir);
    attr := FileGetAttrUTF8(d);
    If (attr <> -1) And ((attr And faReadOnly) <> 0) And (FileSetAttrUTF8(d, attr And Not faReadOnly) = 0) Then Begin
      result := RemoveDirUTF8(d);
      If Not result Then FileSetAttrUTF8(d, attr);
    End;
  End;
{$ENDIF}
End;

(*
 * True, wenn aDir gelesen werden kann und leer ist
 *)

Function IsEmptyDir(Const aDir: String): Boolean;
Var
  sr: TSearchRec;
Begin
  result := FindFirstUTF8(IncludeTrailingPathDelimiter(aDir) + '*', faScan, sr) = 0;
  If result Then Begin
    Repeat
      result := IsDotDir(sr);
    Until (Not result) Or (FindNextUTF8(sr) <> 0);
  End;
  FindCloseUTF8(sr);
End;

(*
 * Ein noch nicht benutzter Dateiname im selben Verzeichnis wie aFile (absichtlich kurz, da Dateinamen maximal 255 Zeichen haben dürfen)
 *)

Function TempNameFor(Const aFile: String): String;
Var
  i: QWord;
Begin
  i := GetTickCount64;
  Repeat
    result := ExtractFilePath(aFile) + '~cc' + IntToHex(i And $FFFF, 4) + '.tmp';
    inc(i);
  Until Not (FileExistsUTF8(result) Or DirectoryExistsUTF8(result));
End;

Function RenameOnSameVolume(Const Source, Dest: String; Replace: Boolean): Boolean;
Begin
{$IFDEF Windows}
  // RenameFile würde auch auf andere Laufwerke verschieben, aber ohne Fortschritt und nicht Abbrechbar
  result := MoveFileExW(PWideChar(UTF8ToUTF16(Source)), PWideChar(UTF8ToUTF16(Dest)), specialize IfThen < DWORD > (Replace, MOVEFILE_REPLACE_EXISTING, 0));
{$ELSE}
{$IFDEF Unix}
  result := false;
  If (Not Replace) And (FileExistsUTF8(Dest) Or DirectoryExistsUTF8(Dest)) Then exit;
  result := fpRename(Source, Dest) = 0;
{$ELSE}
  result := false;
{$ENDIF}
{$ENDIF}
End;

(*
 * Ersetzt Dest durch die fertige Datei NewFile, bei False ist Dest unverändert.
 *)

Function ReplaceDestFile(Const NewFile, Dest: String): Boolean;
{$IFDEF Windows}
Var
  attr: LongInt;
  i: Integer;
{$ENDIF}
Begin
  result := RenameOnSameVolume(NewFile, Dest, true);
{$IFDEF Windows}
  If result Then exit;
  // Schreibgeschützte Dateien lassen sich nicht ersetzen
  attr := FileGetAttrUTF8(Dest);
  If (attr <> -1) And ((attr And faReadOnly) <> 0) Then FileSetAttrUTF8(Dest, attr And Not faReadOnly);
  // Ein Virenscanner kann die neue Datei noch kurz geöffnet haben
  For i := 1 To 10 Do Begin
    result := RenameOnSameVolume(NewFile, Dest, true);
    If result Then exit;
    sleep(50);
  End;
  If (attr <> -1) And ((attr And faReadOnly) <> 0) Then FileSetAttrUTF8(Dest, attr);
{$ENDIF}
End;

Function IsSameFile(Const FileA, FileB: String): Boolean;
{$IFDEF Windows}
  Function GetID(Const aName: String; Out Info: BY_HANDLE_FILE_INFORMATION): Boolean;
  Var
    h: THandle;
  Begin
    result := false;
    FillChar(Info, sizeof(Info), 0);
    // FILE_FLAG_BACKUP_SEMANTICS wird benötigt um auch Verzeichnisse öffnen zu können
    h := CreateFileW(PWideChar(UTF8ToUTF16(aName)), 0, FILE_SHARE_READ Or FILE_SHARE_WRITE Or FILE_SHARE_DELETE, Nil, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
    If h = INVALID_HANDLE_VALUE Then exit;
    result := GetFileInformationByHandle(h, Info);
    CloseHandle(h);
  End;
Var
  a, b: BY_HANDLE_FILE_INFORMATION;
{$ENDIF}
{$IFDEF Unix}
Var
  a, b: TStat;
{$ENDIF}
Begin
  // Erst Expand, denn aus "C:\" würde sonst "C:" und das ist das Aktuelle Verzeichnis auf C
  result := CompareFilenames(ExcludeTrailingPathDelimiter(ExpandFileNameUTF8(FileA)), ExcludeTrailingPathDelimiter(ExpandFileNameUTF8(FileB))) = 0;
  If result Then exit;
{$IFDEF Windows}
  result := GetID(FileA, a) And GetID(FileB, b) And
    ((a.nFileIndexHigh <> 0) Or (a.nFileIndexLow <> 0)) And // Manche Netzlaufwerke liefern hier keine Werte
  (a.dwVolumeSerialNumber = b.dwVolumeSerialNumber) And
    (a.nFileIndexHigh = b.nFileIndexHigh) And (a.nFileIndexLow = b.nFileIndexLow);
{$ENDIF}
{$IFDEF Unix}
  result := (fpStat(FileA, a) = 0) And (fpStat(FileB, b) = 0) And (a.st_dev = b.st_dev) And (a.st_ino = b.st_ino);
{$ENDIF}
End;

(*
 * Löst alle Links, subst Laufwerke .. in aPath auf. Der Teil des Pfades, den es (noch) nicht gibt bleibt erhalten
 *)

{$IFDEF Unix}
Function libc_realpath(path, resolved: PChar): PChar; cdecl; external 'c' name 'realpath';
{$ENDIF}

Function RealPath(aPath: String): String;
{$IFDEF Windows}
Type
  TGetFinalPathName = Function(hFile: THandle; lpszFilePath: PWideChar; cchFilePath, dwFlags: DWORD): DWORD; stdcall;
Var
  GetFinalPathName: TGetFinalPathName;
  h: THandle;
  buf: UnicodeString;
  len: DWORD;
{$ENDIF}
{$IFDEF Unix}
Var
  buf: Array[0..4096] Of Char; // PATH_MAX
{$ENDIF}
Var
  parent, rest: String;
Begin
  aPath := ExpandFileNameUTF8(aPath);
  parent := ExcludeTrailingPathDelimiter(aPath);
  If (parent <> '') And (parent[length(parent)] <> ':') Then aPath := parent; // "C:\" und "/" müssen so bleiben
  rest := '';
  While Not (DirectoryExistsUTF8(aPath) Or FileExistsUTF8(aPath)) Do Begin
    parent := ExtractFileDir(aPath);
    If (parent = '') Or (length(parent) >= length(aPath)) Then break;
    rest := PathDelim + ExtractFileName(aPath) + rest;
    aPath := parent;
  End;
{$IFDEF Windows}
  Pointer(GetFinalPathName) := GetProcAddress(GetModuleHandle('kernel32.dll'), 'GetFinalPathNameByHandleW'); // Gibt es erst ab Vista
  If assigned(GetFinalPathName) Then Begin
    h := CreateFileW(PWideChar(UTF8ToUTF16(aPath)), 0, FILE_SHARE_READ Or FILE_SHARE_WRITE Or FILE_SHARE_DELETE, Nil, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
    If h <> INVALID_HANDLE_VALUE Then Begin
      buf := '';
      setlength(buf, 32768);
      len := GetFinalPathName(h, PWideChar(buf), length(buf), 0);
      CloseHandle(h);
      If (len > 0) And (len < length(buf)) Then Begin
        setlength(buf, len);
        aPath := UTF16ToUTF8(buf);
        If pos('\\?\UNC\', aPath) = 1 Then
          aPath := '\\' + copy(aPath, 9, length(aPath))
        Else If pos('\\?\', aPath) = 1 Then
          aPath := copy(aPath, 5, length(aPath));
      End;
    End;
  End;
{$ELSE}
  // GetPhysicalFilename löst Links, die selbst wieder über einen Link führen, nicht komplett auf
  If assigned(libc_realpath(PChar(aPath), @buf[0])) Then aPath := buf;
{$ENDIF}
  result := aPath;
  If rest <> '' Then result := ExcludeTrailingPathDelimiter(aPath) + rest;
End;

Function IsInsideDir(aPath: String; Const aDir: String): Boolean;
Var
  parent, dir: String;
Begin
  result := true;
  // Beide müssen aufgelöst werden, sonst liefern die höheren Verzeichnisse eines Links nicht die in denen er wirklich liegt
  aPath := RealPath(aPath);
  dir := RealPath(aDir);
  While Not IsSameFile(aPath, dir) Do Begin
    parent := ExtractFileDir(aPath);
    If (parent = '') Or (length(parent) >= length(aPath)) Then Begin
      result := false;
      exit;
    End;
    aPath := parent;
  End;
End;

Function EnsureDirectory(Const aDir: String): Boolean;
Var
  Dir, Parent: String;
Begin
  result := DirectoryExistsUTF8(aDir);
  If result Then exit;
  Dir := ExcludeTrailingPathDelimiter(aDir);
  Parent := ExtractFileDir(Dir);
  If (Parent = '') Or (length(Parent) >= length(Dir)) Then exit;
  If Not EnsureDirectory(Parent) Then exit;
  // Ein anderes Programm könnte in der Zwischenzeit schneller gewesen sein
  result := CreateDirUTF8(Dir) Or DirectoryExistsUTF8(Dir);
End;

Function TrashAvailable(Const aPath: String): Boolean;
{$IFDEF Windows}
Var
  Drive: String;
{$ENDIF}
Begin
{$IFDEF Windows}
  // USB-Sticks und Netzlaufwerke haben keinen Papierkorb
  Drive := ExtractFileDrive(ExpandFileNameUTF8(aPath));
  result := (length(Drive) = 2) And (GetDriveType(PChar(Drive + '\')) = DRIVE_FIXED);
{$ELSE}
  result := FindDefaultExecutablePath('gio') <> '';
{$ENDIF}
End;

Function MoveToTrash(Const aPath: String; Out ErrorMsg: String): Boolean;
{$IFDEF Windows}
Var
  op: TSHFILEOPSTRUCTW;
  from: UnicodeString;
  res: LongInt;
Begin
  FillChar(op, sizeof(op), 0);
  from := UTF8ToUTF16(ExcludeTrailingPathDelimiter(aPath)) + #0; // Die Liste muss mit 2 0-en enden, die 2. kommt vom String selbst
  op.wFunc := FO_DELETE;
  op.pFrom := PWideChar(from);
  // FOF_WANTNUKEWARNING = Rückfrage durch Windows, falls es doch nicht in den Papierkorb geht (z.B. weil zu groß)
  op.fFlags := FOF_ALLOWUNDO Or FOF_NOCONFIRMATION Or FOF_SILENT Or FOF_NOERRORUI Or FOF_WANTNUKEWARNING;
  CoInitialize(Nil);
  Try
    res := SHFileOperationW(@op);
  Finally
    CoUninitialize;
  End;
  result := (res = 0) And (Not op.fAnyOperationsAborted);
  ErrorMsg := '';
  If Not result Then ErrorMsg := 'Unable to move to recycle bin (code ' + inttostr(res) + ')';
End;
{$ELSE}
Var
  s: String;
Begin
  result := RunCommand(FindDefaultExecutablePath('gio'), ['trash', '--', ExcludeTrailingPathDelimiter(aPath)], s, [poStderrToOutPut]);
  ErrorMsg := '';
  If Not result Then ErrorMsg := 'Unable to move to recycle bin: ' + trim(s);
End;
{$ENDIF}

Function GetFileSize(Filename: String): Int64;
Var
  sr: TSearchRec;
Begin
  result := 0;
  // Alle Verzeichnisse
  If FindFirstutf8(Filename, faAnyFile, SR) = 0 Then Begin
    result := sr.Size;
  End;
  FindCloseutf8(SR);
End;

Function GetDirSize(Directory: String): Int64;
Var
  sr: TSearchRec;
Begin
  result := 0;
  If FindFirstutf8(IncludeTrailingPathDelimiter(Directory) + '*', faScan, SR) = 0 Then Begin
    Repeat
      If (SR.Attr And FaDirectory = FaDirectory) Then Begin
        If Not (IsDotDir(sr) Or IsLink(sr)) Then Begin
          result := result + GetDirSize(IncludeTrailingPathDelimiter(Directory) + sr.Name);
        End;
      End
      Else Begin
        result := result + sr.Size;
      End;
    Until FindNextutf8(SR) <> 0;
  End;
  FindCloseutf8(SR);
End;

Function GetFreeDiskSpaceOf(afolder: String): int64;
{$IFDEF Windows}
Var
  FreeAvailable, Total: ULARGE_INTEGER;
{$ENDIF}
{$IFDEF Unix}
Var
  fs: TStatFS;
{$ENDIF}
Begin
  (*
   * Wird vom Mainthread und vom WorkThread benutzt, deswegen darf hier nicht das Aktuelle Verzeichnis
   * der Anwendung umgeschaltet werden.
   *)
  result := -1;
{$IFDEF Windows}
  If GetDiskFreeSpaceExW(PWideChar(UTF8ToUTF16(IncludeTrailingPathDelimiter(afolder))), @FreeAvailable, @Total, Nil) Then
    result := FreeAvailable.QuadPart;
{$ENDIF}
{$IFDEF Unix}
  If fpStatFS(PChar(afolder), @fs) = 0 Then
    result := int64(fs.bavail) * int64(fs.bsize);
{$ENDIF}
End;

(*
 * Inspired by: https://wiki.lazarus.freepascal.org/Windows_Programming_Tips#Listing_all_available_drives
 *)

Function GetAllAvailableDrives: TStringList;
{$IFDEF Windows}
Var
  OldMode: Word;
  Drive: Char;
  DriveLetter: String;
{$ENDIF}
Begin
  result := TStringList.Create;
{$IFDEF Windows}
  // Empty Floppy or Zip drives can generate a Windows error.
  // We disable system errors during the listing.
  // Note that another way to skip these errors would be to use DEVICE_IO_CONTROL.
  OldMode := SetErrorMode(SEM_FAILCRITICALERRORS);
  Try
    // Search all drive letters
    For Drive := 'A' To 'Z' Do Begin
      DriveLetter := Drive + ':\';
      If GetDriveType(PChar(DriveLetter)) <> DRIVE_NO_ROOT_DIR Then Begin
        result.add(DriveLetter);
      End;
    End;
  Finally
    // Restores previous Windows error mode.
    SetErrorMode(OldMode);
  End;
{$ENDIF}
End;

Function GetEmptySubDirs(aDir: String; Const Excludes: TStringArray): TStringList;
Var
  aList: TStringList;

  (*
   * True, wenn subDir (auch über Unterordner) irgend etwas anderes als Verzeichnisse enthält
   *)
  Function HasFiles(subDir: String; IsRoot: Boolean): Boolean;
  Var
    info: TSearchRec;
    i: Integer;
  Begin
    For i := 0 To high(Excludes) Do Begin
      If (Excludes[i] <> '') And (pos(Excludes[i], subDir) <> 0) Then Begin
        result := true;
        exit;
      End;
    End;
    subDir := IncludeTrailingPathDelimiter(subDir);
    // Kann ein Ordner nicht gelesen werden, dann gilt er sicherheitshalber als "nicht leer"
    result := FindFirstUTF8(subDir + '*', faScan, info) <> 0;
    If Not result Then Begin
      Repeat
        If IsDotDir(info) Then Continue;
        If ((faDirectory And info.Attr) = 0) Or IsLink(info) Then Begin
          result := true;
        End
        Else Begin
          // Auch wenn schon Dateien gefunden wurden, müssen alle Unterordner untersucht werden
          If HasFiles(subDir + info.Name, false) Then result := true;
        End;
      Until FindNextUTF8(info) <> 0;
    End;
    FindCloseUTF8(info);
    // Unser Ordner hat nur Leere Unterordner, oder ist komplett leer -> also wird er ebenfalls als "Leer" markiert.
    If (Not result) And (Not IsRoot) Then aList.Add(subDir);
  End;

Begin
  aList := Tstringlist.create;
  HasFiles(aDir, true);
  result := aList;
End;

//Function GetFileModifiedTime(Filename: String): Longint;
//Var
//  f: File;
//  b: Boolean;
//  //  DT: DateTime;
//Begin
//  If FileExistsUTF8(Filename) Then Begin
//    b := true;
//    Try
//      result := 0; // Beruhigt den Compiler
//      assignfile(f, utf8tosys(FileName));
//      reset(f);
//      GetFTime(f, result);
//      closefile(f);
//      b := false;
//    Except
//      result := 0;
//    End;
//    If b Then
//      Raise Exception.create('Error can not open the file : ' + Filename);
//  End
//  Else Begin
//    Raise Exception.create('Error could not Open : ' + Filename);
//  End;
//  // Damit man sich die Ermittelten Daten auch ansehen kann
//  //  UnPackTime(Result, DT);
//  //  showmessage(
//  //    opendialog1.FileName + #13#10 +
//  //    inttostr(dt.Day) + '.' +
//  //    inttostr(dt.Month) + '.' +
//  //    inttostr(dt.Year) + ' ' +
//  //    inttostr(dt.Hour) + ':' +
//  //    inttostr(dt.Min) + '.' +
//  //    inttostr(dt.Sec));
//End;

Function FileSizeToString(Value: Int64): String; // ACHTUNG: bei Änderungen "SortListviewFromTo" berücksichtigen !
Var
  s: char;
  r: Int64;
Begin
  s := ' ';
  r := 0;
  If value >= 1000 Then Begin
    s := 'K';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'M';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'G';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'T';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If value >= 1000 Then Begin
    s := 'P';
    r := value Mod 1000;
    value := value Div 1000;
  End;
  If (r Div 100) <> 0 Then Begin
    value := value * 10 + round(r / 100);
    result := format('%0.1f%sB', [value / 10, s]);
  End
  Else
    result := inttostr(value) + s + 'B'
End;

(*
 * Formatiert TimeInmS als möglich hübsche Zeiteinheit
 *
 * 0ms bis x Tage [ Jahre werden nicht unterstützt da sonst schaltjahre und ettliches mehr berücksichtigt werden müssen
 * 0 => 0ms
 * 500 => 500ms
 * 1000 => 1s
 * 1500 => 1,5s
 * 65000 => 1:05min
 * 80000 => 1:20min
 * 3541000 => 59:01min
 * 3600000 => 1h
 * 3660000 => 1:01h
 * 86400000 => 1d
 * 129600000 => 1d 12h
 * 30762000000 => 356d 1h
 *)

Function PrettyTime(Time_in_ms: UInt64): String;
Var
  hs, digits, sts, sep, s: String;
  st, i: integer;
  b: Boolean;
Begin
  s := 'ms';
  hs := '';
  sep := DefaultFormatSettings.DecimalSeparator;
  st := 0;
  b := false;
  digits := '3';
  // [0 .. 60[ s
  If Time_in_ms >= 1000 Then Begin
    st := Time_in_ms Mod 1000;
    Time_in_ms := Time_in_ms Div 1000;
    s := 's';
    b := true;
  End;
  // [1 .. 60[ min
  If (Time_in_ms >= 60) And b Then Begin
    st := Time_in_ms Mod 60;
    Time_in_ms := Time_in_ms Div 60;
    s := 'min';
    sep := DefaultFormatSettings.TimeSeparator;
    digits := '2';
  End
  Else
    b := false;
  // [1 .. 24[ h
  If (Time_in_ms >= 60) And b Then Begin
    st := Time_in_ms Mod 60;
    Time_in_ms := Time_in_ms Div 60;
    s := 'h';
  End
  Else
    b := false;
  // [1 ..  d
  If (Time_in_ms >= 24) And b Then Begin
    st := Time_in_ms Mod 24;
    Time_in_ms := Time_in_ms Div 24;
    hs := 'd';
    If st <> 0 Then s := 'h';
    sep := ' ';
    digits := '1';
  End
  Else
    b := false;
  // Ausgabe mit oder ohne Nachkomma
  If st <> 0 Then Begin
    sts := format('%0.' + digits + 'd', [st]);
    If (s = 's') Then Begin // Bei Sekunden die endenden 0-en löschen
      For i := length(sts) Downto 1 Do Begin
        If sts[i] = '0' Then Begin
          delete(sts, i, 1);
        End
        Else Begin
          break;
        End;
      End;
    End;
    result := inttostr(Time_in_ms) + hs + sep + sts + s;
  End
  Else Begin
    result := inttostr(Time_in_ms) + s;
  End;
End;

Function JobToString(Const Job: TJob): String;
Begin
  result := 'Error';
  Case Job.JobType Of
    jtCopyDir, jtCopyFile: result := 'Copy: ';
    jtMoveDir, jtMoveFile: result := 'Move: ';
    jtDelDir, jtDelFile: result := specialize IfThen < String > (Job.UseTrash, 'Recycle: ', 'Delete: ');
    jtDelEmptyFolders: result := 'Delete empty subfolders: ';
    jtRemoveDir: result := 'Remove folder: ';
  End;
  result := result + job.Source;
  If Not (Job.JobType In [jtDelDir, jtDelFile, jtDelEmptyFolders, jtRemoveDir]) Then Begin
    result := result + ' -> ' + job.Dest;
  End;
End;

{$IFDEF Unix}
{$IFDEF Linux}
Function utimensat(dirfd: cint; path: PChar; times: Ptimespec; flags: cint): cint; cdecl; external 'c';
{$ENDIF}

(*
 * Überträgt den Zeitstempel aus st auf aFile
 *)

Procedure CopyFileTime(Const st: TStat; Const aFile: String);
Var
  ut: TUTimBuf;
{$IFDEF Linux}
Const
  AT_FDCWD = -100;
Var
  ts: Array[0..1] Of timespec;
{$ENDIF}
Begin
{$IFDEF Linux}
  // fpUTime kann nur ganze Sekunden
  ts[0].tv_sec := st.st_atime;
  ts[0].tv_nsec := st.st_atime_nsec;
  ts[1].tv_sec := st.st_mtime;
  ts[1].tv_nsec := st.st_mtime_nsec;
  If utimensat(AT_FDCWD, PChar(aFile), @ts[0], 0) = 0 Then exit;
{$ENDIF}
  ut.actime := st.st_atime;
  ut.modtime := st.st_mtime;
  fpUTime(aFile, @ut);
End;
{$ENDIF}

{ TJob }

Constructor TJob.Create;
Begin
  UseTrash := false;
  ToAll := false;
  Answer := jaNotChoosen;
  Canceled := false;
  Reported := false;
  Size := 0;
  Counted := false;
  MoveRoot := '';
  Excludes := '';
End;

{ TWorkThread }

Constructor TWorkThread.Create(CreateSuspended: Boolean);
Begin
  // Alles was der Mainthread benutzen darf muss existieren bevor der Thread das 1. mal läuft
  Init();
  Inherited Create(CreateSuspended);
End;

Destructor TWorkThread.Destroy;
Begin
  Inherited Destroy; // Wartet auf das Ende des Threads
  TearDown();
End;

Function TWorkThread.IsCanceled: Boolean;
Begin
  result := FCancelallJobs Or Terminated Or
    (assigned(fAJob) And fAJob.Canceled) Or
    (assigned(fRootJob) And fRootJob.Canceled);
End;

Function TWorkThread.WaitWhilePaused: Boolean;
Begin
  While JobPause And (Not IsCanceled) Do Begin
    CheckForOnFileTransfereStatistic();
    Sleep(1); // Sonst erzeugen wir nur Unnötig Last es geht ja ums "Still" Sein.
  End;
  result := Not IsCanceled;
End;

(*
 * Kopiert Source nach Dest, eine ggf. vorhandene Zieldatei wird ersetzt, ob das erlaubt ist klärt der Aufrufer !
 * Nur bei True existiert eine vollständige Kopie, bei False (Fehler, Abbruch) gibt es keine halbfertige Zieldatei
 * und eine alte Zieldatei ist noch da (einzige Ausnahme: der Platz reicht nicht für beide).
 *)

Function TWorkThread.FileCopy(Const Source, Dest: String): Boolean;
Var
  SourceFile, DestFile: THandle;
  FileSize, RemainingFileSize, FreeDiskSpace: Int64;
  BufferSize: Integer;
  Target: String; // Hier hin wird tatsächlich geschrieben
  Created, ok: Boolean;
{$IFDEF Windows}
  ft: TFILETIME;
{$ENDIF}
{$IFDEF Unix}
  st: TStat;
{$ENDIF}
Begin
  Result := False;
  fJobProgress := 0;
  // Andere Programme dürfen die Datei auch noch geöffnet haben
  SourceFile := FileOpenUTF8(Source, fmOpenRead Or fmShareDenyNone);
  If SourceFile = feInvalidHandle Then Begin
    fJobError := 'Unable to read source file: ' + OSErrorText;
    exit;
  End;
  DestFile := feInvalidHandle;
  Created := false;
  Target := Dest;
  Try
    (*
     * We need to cast the 0 to force the compiler to use the 64-Bit version, otherwise
     * the filesize is wrong for files larger then (2^31)-1 Bytes
     *)
    FileSize := FileSeek(SourceFile, int64(0), fsFromEnd);
    If (FileSize < 0) Or (FileSeek(SourceFile, int64(0), fsFromBeginning) <> 0) Then Begin
      fJobError := 'Unable to read source file: ' + OSErrorText;
      exit;
    End;
    // Prüfen ob die Datei auf dem Ziellaufwerk überhaupt noch genug Platz hat
    FreeDiskSpace := GetFreeDiskSpaceOf(ExtractFilePath(Dest));
    If FreeDiskSpace < 0 Then FreeDiskSpace := high(int64); // Unbekannt
    If FileExistsUTF8(Dest) Or FileIsSymlink(Dest) Then Begin
      If FreeDiskSpace >= FileSize Then Begin
        // Die alte Datei wird erst ersetzt, wenn die neue vollständig ist
        Target := TempNameFor(Dest);
      End
      Else Begin
        If FreeDiskSpace + GetFileSize(Dest) < FileSize Then Begin
          fJobError := 'Not enough diskspace at destination available';
          exit;
        End;
        // Für beide reicht der Platz nicht, dann muss die alte vorher weg
        If Not DeleteFileForced(Dest) Then Begin
          fJobError := 'Could not delete dest file: ' + OSErrorText;
          exit;
        End;
      End;
    End
    Else Begin
      If FreeDiskSpace < FileSize Then Begin
        fJobError := 'Not enough diskspace at destination available';
        exit;
      End;
    End;
{$IFDEF Unix}
    // Zugriffsrechte der Quelle übernehmen, sonst sind z.B. Scripte nicht mehr ausführbar
    fpFStat(SourceFile, st);
    DestFile := FileCreateUTF8(Target, st.st_mode And &777);
{$ELSE}
    DestFile := FileCreateUTF8(Target);
{$ENDIF}
    If DestFile = feInvalidHandle Then Begin
      fJobError := 'Unable to create destination file: ' + OSErrorText;
      exit;
    End;
    Created := true;
    RemainingFileSize := FileSize;
    While RemainingFileSize > 0 Do Begin
      If Not WaitWhilePaused() Then exit;
      (* Das Eigentliche Kopieren *)
      BufferSize := FileRead(SourceFile, fCopyBuffer[0], min(FileCopyBufferSize, RemainingFileSize));
      If BufferSize <= 0 Then Begin
        // Die Quelldatei konnte nicht gelesen werden
        fJobError := 'Sourcefile read error: ' + OSErrorText;
        exit;
      End;
      // Es wurde weniger geschrieben als gewünscht -> Das ist auch ein Fehler (z.B. Platte voll, Quota)
      If FileWrite(DestFile, fCopyBuffer[0], BufferSize) <> BufferSize Then Begin
        fJobError := 'Destfile write error: ' + OSErrorText;
        exit;
      End;
      // Und noch die Statistik Nach ziehen
      RemainingFileSize := RemainingFileSize - BufferSize;
      fStatistic.TransferedBytesInLast1000ms := fStatistic.TransferedBytesInLast1000ms + BufferSize;
      fBytesDone := fBytesDone + BufferSize;
      fJobProgress := 100 - ((100 * RemainingFileSize) Div FileSize);
      CheckForOnFileTransfereStatistic();
    End;
    // Die Kopie bekommt den Zeitstempel der Quelle, das darf auch schief gehen (kann nicht jedes Dateisystem)
{$IFDEF Windows}
    If GetFileTime(SourceFile, Nil, Nil, @ft) Then SetFileTime(DestFile, Nil, Nil, @ft);
{$ENDIF}
    // Netzlaufwerke melden manche Schreibfehler erst beim Schließen
{$IFDEF Unix}
    ok := fpClose(DestFile) = 0;
{$ELSE}
{$IFDEF Windows}
    ok := CloseHandle(DestFile);
{$ELSE}
    ok := true;
    FileClose(DestFile);
{$ENDIF}
{$ENDIF}
    DestFile := feInvalidHandle;
    If Not ok Then Begin
      fJobError := 'Destfile write error: ' + OSErrorText;
      exit;
    End;
{$IFDEF Unix}
    CopyFileTime(st, Target);
{$ENDIF}
    If Target <> Dest Then Begin
      If Not ReplaceDestFile(Target, Dest) Then Begin
        fJobError := 'Could not replace dest file: ' + OSErrorText;
        exit;
      End;
    End;
    Result := True;
  Finally
    FileClose(SourceFile);
    If DestFile <> feInvalidHandle Then FileClose(DestFile);
    If Created And (Not Result) Then DeleteFileUTF8(Target);
  End;
End;

(*
 * Löscht beim Verschieben die Quelldatei, wenn es im Ziel schon eine identische Datei gibt.
 *
 * Ist ein Verzeichnis über zwei Wege erreichbar (z.B. sshfs und lokal), dann erkennt IsSameFile nicht immer, dass Source
 * und Dest ein und die selbe Datei sind, Löschen wäre dann fatal. Deswegen wird sie erst umbenannt: Ist Dest danach
 * nicht mehr da, dann war es die selbe Datei.
 *)

Function TWorkThread.DeleteIdenticalSource(Const Source, Dest: String): Boolean;
Var
  tmp: String;
  h: THandle;
Begin
  result := false;
  tmp := TempNameFor(Source);
  If Not RenameOnSameVolume(Source, tmp, false) Then Begin
    fJobError := 'Unable to delete source file: ' + OSErrorText;
    exit;
  End;
  h := FileOpenUTF8(Dest, fmOpenRead Or fmShareDenyNone); // Öffnen, da FileExists veraltete Informationen liefern könnte
  If h = feInvalidHandle Then Begin
    fJobError := 'Source and destination are the same file.';
  End
  Else Begin
    FileClose(h);
    result := DeleteFileForced(tmp);
    If Not result Then fJobError := 'Unable to delete source file: ' + OSErrorText;
  End;
  If Not result Then RenameOnSameVolume(tmp, Source, false);
End;

(*
 * TrustTimestamp = True: gleiche Größe und exakt gleicher Zeitstempel reicht aus, sonst wird der Inhalt verglichen
 *)

Function TWorkThread.FilesAreEqual(Const FileA, FileB: String;
  TrustTimestamp: Boolean): Boolean;

  Function SameTimestamp: Boolean;
{$IFDEF Windows}
  Var
    a, b: TWin32FileAttributeData;
{$ENDIF}
{$IFDEF Linux}
  Var
    a, b: TStat;
{$ENDIF}
  Begin
    result := false;
{$IFDEF Windows}
    result := GetFileAttributesExW(PWideChar(UTF8ToUTF16(FileA)), GetFileExInfoStandard, @a) And
      GetFileAttributesExW(PWideChar(UTF8ToUTF16(FileB)), GetFileExInfoStandard, @b) And
      (CompareFileTime(@a.ftLastWriteTime, @b.ftLastWriteTime) = 0);
{$ENDIF}
{$IFDEF Linux}
    // NTFS speichert nur auf 100ns genau
    result := (fpStat(FileA, a) = 0) And (fpStat(FileB, b) = 0) And (a.st_mtime = b.st_mtime) And
      (a.st_mtime_nsec Div 100 = b.st_mtime_nsec Div 100);
{$ENDIF}
  End;

Var
  a, b: THandle;
  half, ca, cb: integer;
Begin
  result := false;
  If GetFileSize(FileA) <> GetFileSize(FileB) Then exit;
  If TrustTimestamp And SameTimestamp() Then Begin
    result := true;
    exit;
  End;
  a := FileOpenUTF8(FileA, fmOpenRead Or fmShareDenyNone);
  b := FileOpenUTF8(FileB, fmOpenRead Or fmShareDenyNone);
  If (a <> feInvalidHandle) And (b <> feInvalidHandle) Then Begin
    half := FileCopyBufferSize Div 2;
    Repeat
      If Not WaitWhilePaused() Then break;
      ca := FileRead(a, fCopyBuffer[0], half);
      cb := FileRead(b, fCopyBuffer[half], half);
      If (ca <> cb) Or (ca < 0) Then break;
      result := ca = 0; // Beide sind gleichzeitig zu Ende
      If result Then break;
      CheckForOnFileTransfereStatistic();
    Until Not CompareMem(@fCopyBuffer[0], @fCopyBuffer[half], ca);
  End;
  If a <> feInvalidHandle Then FileClose(a);
  If b <> feInvalidHandle Then FileClose(b);
End;

Function TWorkThread.DeleteTree(Const aPath: String): Boolean;

  Function DelFolder(aFolder: String): Boolean;
  Var
    sr: TSearchRec;
    fn: String;
  Begin
    result := true;
    aFolder := IncludeTrailingPathDelimiter(aFolder);
    If FindFirstutf8(aFolder + '*', faScan, SR) = 0 Then Begin
      Repeat
        If IsDotDir(sr) Then Continue;
        If IsCanceled Then Begin
          result := false;
          break;
        End;
        fn := aFolder + sr.Name;
        If (SR.Attr And FaDirectory = FaDirectory) And (Not IsLink(sr)) Then Begin
          result := DelFolder(fn);
        End
        Else Begin
{$IFDEF Windows}
          If (SR.Attr And FaDirectory = FaDirectory) Then
            result := RemoveDirForced(fn) // Löscht nur den Link, nicht das worauf er zeigt
          Else
{$ENDIF}
            result := DeleteFileForced(fn);
          If Not result Then fJobError := 'Unable to delete "' + fn + '": ' + OSErrorText;
        End;
      Until (Not result) Or (FindNextutf8(SR) <> 0);
    End;
    FindCloseutf8(SR);
    If result Then Begin
      result := RemoveDirForced(aFolder);
      If Not result Then fJobError := 'Unable to delete folder "' + aFolder + '": ' + OSErrorText;
    End;
  End;

Var
  p: String;
Begin
  p := ExcludeTrailingPathDelimiter(aPath);
  If DirectoryExistsUTF8(p) And (Not FileIsSymlink(p)) Then Begin
    result := DelFolder(p);
    exit;
  End;
{$IFDEF Windows}
  If DirectoryExistsUTF8(p) Then
    result := RemoveDirForced(p) // Link auf ein Verzeichnis
  Else
{$ENDIF}
    result := DeleteFileForced(p);
  If Not result Then fJobError := 'Unable to delete: ' + OSErrorText;
End;

Function TWorkThread.getHasErrorJobs: Boolean;
Begin
  result := Not FErrorJobFifo.isempty;
End;

Function TWorkThread.GetHasQuestions: Boolean;
Begin
  result := Not FQuestionJobFifo.isempty;
End;

Function TWorkThread.getPendingJobs: Integer;
Begin
  result := FInJobFifo.Count + fSubJubFifo.Count;
End;

Procedure TWorkThread.Init;
Begin
  fBusy := 0;
  fLCLSubJobArray := Nil;
  fAllResult := jaNotChoosen;
  FCancelallJobs := false;
  JobPause := false;
  MoveByRename := true;
  fAJob := Nil;
  fRootJob := Nil;
  fJobProgress := 0;
  fNewJobs := false;
  setlength(fCopyBuffer, FileCopyBufferSize);
  FInJobFifo := TJobFifo.create;
  fSubJubFifo := TJobFifo.create;
  FQuestionJobFifo := TJobFifo.create;
  FErrorJobFifo := TErrorJobFifo.create;
  fStatisticTimeStamp := GetTickCount64;
  fStatistic.JobsToDo := 0;
  fStatistic.SubJobsTodo := 0;
  fStatistic.TransferedBytesInLast1000ms := 0;
  fStatistic.BytesToCopyToFinishJobs := 0;
  fStatistic.BytesCopiedInJobs := 0;
  fStatistic.TotalJobBytes := 0;
  fBytesTotal := 0;
  fBytesDone := 0;
End;

Procedure TWorkThread.TearDown;
Var
  ej: TErrorJob;
  j: TJob;
Begin
  setlength(fLCLSubJobArray, 0); // der Inhalt wird nicht freigegeben, da er von anderen Stellen her schon Kontrolliert wird !!

  While Not FErrorJobFifo.isempty Do Begin
    ej := FErrorJobFifo.Pop;
    ej.Job.Free;
  End;
  FErrorJobFifo.free;
  FErrorJobFifo := Nil;

  While Not FQuestionJobFifo.isempty Do Begin
    j := FQuestionJobFifo.Pop;
    J.Free;
  End;
  FQuestionJobFifo.free;
  FQuestionJobFifo := Nil;

  While Not FInJobFifo.isempty Do Begin
    j := FInJobFifo.Pop;
    J.Free;
  End;
  FInJobFifo.free;
  FInJobFifo := Nil;

  While Not fSubJubFifo.isempty Do Begin
    j := fSubJubFifo.Pop;
    J.Free;
  End;
  fSubJubFifo.free;
  fSubJubFifo := Nil;
End;

Function TWorkThread.ProcessFileJob: TJobResult;
Var
  Source, Dest, folder: String;
{$IFDEF Unix}
  st: TStat;
{$ENDIF}
Begin
  result := jrError;
  Source := fAJob.Source;
  Dest := fAJob.Dest;
  // Gibt es die Quelle überhaupt noch ?
  If Not FileExistsUTF8(Source) Then Begin
    fJobError := 'Source file does not exist anymore.';
    exit;
  End;
{$IFDEF Unix}
  // Pipes, Sockets, Devices (auch über einen Link): Hier würde das Lesen für immer hängen bleiben.
  If (fpStat(Source, st) = 0) And (Not fpS_ISREG(st.st_mode)) Then Begin
    fJobError := 'Skipped, not a regular file';
    exit;
  End;
  If (fpStat(Dest, st) = 0) And (Not fpS_ISREG(st.st_mode)) And (Not fpS_ISDIR(st.st_mode)) Then Begin
    fJobError := 'Destination already exists, but is not a regular file.';
    exit;
  End;
{$ENDIF}
  If IsSameFile(Source, Dest) Then Begin
    fJobError := 'Source and destination are the same file.';
    exit;
  End;
  // Ziel Verzeichnis erstellen
  If Not EnsureDirectory(ExtractFileDir(Dest)) Then Begin
    fJobError := 'Unable to create destination folder.';
    exit;
  End;
  If DirectoryExistsUTF8(Dest) Then Begin
    fJobError := 'Destination already exists, but is a folder.';
    exit;
  End;
  If FileExistsUTF8(Dest) Then Begin
    // Soll die Quelle danach gelöscht werden, dann wird sicherheitshalber immer der Inhalt verglichen
    If FilesAreEqual(Source, Dest, fAJob.JobType = jtCopyFile) Then Begin
      // 1. Die Zieldatei ist Identisch zur Quelldatei -> es muss nichts kopiert werden
      If fAJob.JobType = jtMoveFile Then Begin
        If Not DeleteIdenticalSource(Source, Dest) Then exit;
      End;
      result := jrOK;
      exit;
    End;
    If IsCanceled Then exit;
    // 2. Die Zieldatei ist Unterschiedlich -> Auf die Rückfrage Fifo und Einfach weiter machen
    // Jobs aus dem Diff / Sync Dialog bringen ihre Antwort schon mit
    If (fAJob.Answer = jaNotChoosen) And (fAllResult <> jaNotChoosen) Then Begin
      fAJob.Answer := fAllResult;
    End;
    Case fAJob.Answer Of
      jaNotChoosen: Begin
          result := jrQuestion;
          exit;
        End;
      jaSkip: Begin
          result := jrOK;
          exit;
        End;
      jaReplace: Begin
          // Die alte Datei wird erst dann ersetzt, wenn die neue vollständig ist, siehe FileCopy
        End;
    End;
  End;
  If (fAJob.JobType = jtMoveFile) And MoveByRename And RenameOnSameVolume(Source, Dest, true) Then Begin
    result := jrOK;
  End
  Else Begin
    // Die Quelle darf nur dann gelöscht werden, wenn wirklich alles Kopiert wurde
    If Not FileCopy(Source, Dest) Then exit;
    If fAJob.JobType = jtMoveFile Then Begin
      If Not DeleteFileForced(Source) Then Begin
        fJobError := 'File was copied, but unable to delete source file: ' + OSErrorText;
        exit;
      End;
    End;
    result := jrOK;
  End;
  // Die Datei wurde erst nach einer Rückfrage verschoben, das Quellverzeichnis konnte also noch nicht gelöscht werden.
  If (fAJob.MoveRoot <> '') And (fAJob = fRootJob) Then Begin
    folder := ExtractFileDir(Source);
    While (length(folder) >= length(fAJob.MoveRoot)) And RemoveDirForced(folder) Do Begin
      folder := ExtractFileDir(folder);
    End;
  End;
End;

Function TWorkThread.ProcessDirJob: TJobResult;
Var
  SourceDir, DestDir: String;
  IsMove: Boolean;
  Jobs: TJobArray;
  JobCount: integer;
  DestDirs: TStringList;

  Procedure AddSubJob(aType: TJobType; Const aSource, aDest: String; aSize: int64);
  Var
    job: TJob;
  Begin
    job := TJob.Create;
    job.JobType := aType;
    job.Source := aSource;
    job.Dest := aDest;
    job.Size := aSize;
    job.Counted := true;
    If IsMove Then job.MoveRoot := SourceDir;
    If JobCount > high(Jobs) Then setlength(Jobs, max(1024, length(Jobs) * 2));
    Jobs[JobCount] := job;
    inc(JobCount);
  End;

  // aDest = das Verzeichnis, in das aSource hinein kopiert werden sollte
  Procedure AddError(Const aSource, aDest, Msg: String);
  Var
    job: TJob;
  Begin
    job := TJob.Create;
    job.JobType := fAJob.JobType;
    job.Source := aSource;
    job.Dest := IncludeTrailingPathDelimiter(aDest);
    ReportError(job, Msg);
  End;

  Procedure ScanFolder(Const aSource, aDest: String);
  Var
    sr: TSearchRec;
    fn: String;
    aSize: Int64;
  Begin
    DestDirs.Add(aDest);
    If FindFirstutf8(IncludeTrailingPathDelimiter(aSource) + '*', faScan, SR) <> 0 Then Begin
      // Selbst ein leeres Verzeichnis enthält "." und ".."
      AddError(aSource, ExtractFileDir(ExcludeTrailingPathDelimiter(aDest)), 'Unable to read directory');
    End
    Else Begin
      Repeat
        If IsDotDir(sr) Then Continue;
        fn := IncludeTrailingPathDelimiter(aSource) + sr.Name;
        If (SR.Attr And FaDirectory = FaDirectory) Then Begin
          If IsLink(sr) Then Begin
            // Kein Abstieg in Links, sonst drohen Endlosschleifen und beim Verschieben würden fremde Dateien gelöscht.
            AddError(fn, aDest, 'Skipped, link to an other directory');
          End
          Else Begin
            ScanFolder(fn, IncludeTrailingPathDelimiter(aDest) + sr.Name);
          End;
        End
        Else Begin
{$IFDEF Unix}
          If (sr.Attr And faSysFile) <> 0 Then Begin
            // Pipes, Sockets, Devices: Hier würde das Lesen für immer hängen bleiben.
            AddError(fn, aDest, 'Skipped, not a regular file');
            Continue;
          End;
{$ENDIF}
          aSize := sr.Size;
          If IsLink(sr) Then aSize := GetFileSize(fn);
          If IsMove Then Begin
            AddSubJob(jtMoveFile, fn, IncludeTrailingPathDelimiter(aDest) + sr.Name, aSize);
          End
          Else Begin
            AddSubJob(jtCopyFile, fn, IncludeTrailingPathDelimiter(aDest) + sr.Name, aSize);
          End;
        End;
      Until (FindNextutf8(SR) <> 0) Or IsCanceled;
    End;
    FindCloseutf8(SR);
    // Wurde alles aus dem Verzeichnis heraus verschoben, dann kann es weg (aber nur wenn es dann wirklich leer ist !)
    If IsMove Then AddSubJob(jtRemoveDir, aSource, '', 0);
  End;

Var
  MainJob: TJob;
  i: Integer;
  Sum: int64;
Begin
  result := jrError;
  IsMove := fAJob.JobType = jtMoveDir;
  SourceDir := ExcludeTrailingPathDelimiter(fAJob.Source);
  DestDir := IncludeTrailingPathDelimiter(fAJob.Dest) + extractfilename(SourceDir);
  If Not DirectoryExistsUTF8(SourceDir) Then Begin
    fJobError := 'Source directory does not exist anymore.';
    exit;
  End;
  If IsSameFile(IncludeTrailingPathDelimiter(SourceDir), DestDir) Then Begin
    fJobError := 'Source and destination are the same directory.';
    exit;
  End;
  If IsInsideDir(DestDir, IncludeTrailingPathDelimiter(SourceDir)) Then Begin
    fJobError := 'Destination is inside of the source directory.';
    exit;
  End;
  // Verschieben im gleichen Laufwerk geht ohne die Dateien einzeln an zu fassen
  If IsMove And MoveByRename And (Not DirectoryExistsUTF8(DestDir)) And (Not FileExistsUTF8(DestDir)) Then Begin
    If EnsureDirectory(fAJob.Dest) And RenameOnSameVolume(SourceDir, DestDir, false) Then Begin
      result := jrOK;
      exit;
    End;
  End;
  If IsMove And FileIsSymlink(SourceDir) Then Begin
    fJobError := 'Unable to move a link to an other drive.';
    exit;
  End;
  // Ziel Ordner Erstellen
  If Not EnsureDirectory(DestDir) Then Begin
    fJobError := 'Unable to create dest dir.';
    exit;
  End;
  (*
   * Erst wird die Liste aller Dateien erstellt und danach die Verzeichnisse, so kann es niemals
   * passieren, dass gerade eben erstellte Verzeichnisse mit in der Liste landen.
   *)
  Jobs := Nil;
  JobCount := 0;
  DestDirs := TStringList.Create;
  Try
    ScanFolder(SourceDir, DestDir);
    // Die Verzeichnisse müssen extra erstellt werden, da auch leere mit kopiert werden sollen
    For i := 0 To DestDirs.Count - 1 Do Begin
      If IsCanceled Then break;
      If Not EnsureDirectory(DestDirs[i]) Then ReportError(Nil, 'Unable to create destination folder: ' + DestDirs[i]);
    End;
  Finally
    DestDirs.Free;
  End;
  setlength(Jobs, JobCount);
  // Ab jetzt zählen nur noch die Subjobs für die Statistik
  Sum := 0;
  For i := 0 To high(Jobs) Do Begin
    Sum := Sum + Jobs[i].Size;
    fSubJubFifo.Push(Jobs[i]);
  End;
  fBytesTotal := fBytesTotal + Sum - max(0, fAJob.Size);
  fAJob.Size := 0;
  If assigned(Jobs) And assigned(OnAddSubJobs) Then Begin
    fLCLSubJobArray := Jobs;
    Synchronize(@LCLOnAddSubJobs);
    fLCLSubJobArray := Nil;
  End;
  (* Nun heist es Job für Job ab arbeiten *)
  MainJob := fAJob; // Retten des Aufrufenden Jobs
  While Not fSubJubFifo.isempty Do Begin
    If FCancelallJobs Or Terminated Or MainJob.Canceled Then Begin
      // Mit dem Hauptjob verschwinden auch alle Subjobs aus der Anzeige, erst danach dürfen sie freigegeben werden
      fAJob := MainJob;
      Synchronize(@LCLOnFinishJob);
      While Not fSubJubFifo.isempty Do
        fSubJubFifo.Pop.Free;
      break;
    End;
    fAJob := fSubJubFifo.top;
    If DoJob() Then Begin
      fSubJubFifo.pop.Free;
    End
    Else Begin
      fSubJubFifo.pop;
    End;
  End;
  fAJob := MainJob;
  result := jrOK;
End;

Function TWorkThread.ProcessJob: TJobResult;
Var
  sl: TStringList;
  i: Integer;
  job: TJob;
Begin
  result := jrError;
  fJobError := '';
  Case fAJob.JobType Of
    jtCopyFile, jtMoveFile: result := ProcessFileJob();
    jtCopyDir, jtMoveDir: result := ProcessDirJob();
    jtDelFile, jtDelDir: Begin
        // Wir Versuchen was zu löschen was es schon gar nicht mehr gibt -> alles palletti
        If Not (FileExistsUTF8(fAJob.Source) Or DirectoryExistsUTF8(fAJob.Source) Or FileIsSymlink(ExcludeTrailingPathDelimiter(fAJob.Source))) Then Begin
          result := jrOK;
          exit;
        End;
        // In der Zwischenzeit könnte es statt der Datei ein Verzeichnis mit dem selben Namen geben
        If (fAJob.JobType = jtDelFile) And DirectoryExistsUTF8(fAJob.Source) And (Not FileIsSymlink(fAJob.Source)) Then Begin
          fJobError := 'Not deleted, this is a folder now.';
          exit;
        End;
        If fAJob.UseTrash Then Begin
          If MoveToTrash(fAJob.Source, fJobError) Then result := jrOK;
        End
        Else Begin
          If DeleteTree(fAJob.Source) Then result := jrOK;
        End;
      End;
    jtDelEmptyFolders: Begin
        sl := GetEmptySubDirs(fAJob.Source, fAJob.Excludes.Split([';']));
        // GetEmptySubDirs liefert zum Glück die Verzeichnisse von "innen" nach "außen" sortiert
        // Also können wir direct anfangen die Verzeichnisse zu löschen ;)
        For i := 0 To sl.Count - 1 Do Begin
          If IsCanceled Then break;
          If Not RemoveDirForced(sl[i]) Then Begin
            // Jeder Fehler braucht einen eigenen Job, da die Fehlerliste diesen später frei gibt
            job := TJob.Create;
            job.JobType := jtRemoveDir;
            job.Source := sl[i];
            ReportError(job, 'Unable to delete folder: ' + OSErrorText);
          End;
        End;
        sl.free;
        result := jrOK;
      End;
    jtRemoveDir: Begin
        // Ist das Verzeichnis nicht leer, dann wurde der Grund schon gemeldet (Fehler, Rückfrage) oder vom User gewünscht (Skip)
        result := jrOK;
        If Not RemoveDirForced(fAJob.Source) Then Begin
          fJobError := 'Unable to delete folder: ' + OSErrorText;
          If IsEmptyDir(fAJob.Source) Then result := jrError;
        End;
      End;
  End;
End;

(*
 * FaJob ist Absichtlich kein Übergabeparameter, denn so kann er in all den Synchronize Routinen direkt mit genutzt werden.
 *)

Function TWorkThread.DoJob: Boolean;
Var
  BytesBefore: int64;
  res: TJobResult;
Begin
  result := false;
  If Not assigned(fAJob) Then exit;
  inc(fBusy);
  MeasureNewJobs();
  BytesBefore := fBytesDone;
  res := jrOK;
  If IsCanceled Then Begin
    // Der Job wurde nie gestartet -> auch nicht in der Statistik berücksichtigen.
    If fAJob.Counted Then fBytesTotal := fBytesTotal - max(0, fAJob.Size);
  End
  Else Begin
    If Assigned(OnStartJob) Then Begin
      Synchronize(@LCLOnStartJob);
    End;
    If WaitWhilePaused() Then Begin
      Try
        res := ProcessJob();
      Except
        // Eine Exception darf niemals den Thread beenden, sonst geht gar nichts mehr
        On e: Exception Do Begin
          fJobError := e.Message;
          res := jrError;
        End;
      End;
    End;
    // Egal ob Kopiert, Umbenannt, Übersprungen oder Abgebrochen, der Job ist in der Statistik damit erledigt
    If fAJob.Size > 0 Then fBytesDone := BytesBefore + fAJob.Size;
    If (res <> jrOK) And IsCanceled Then res := jrOK;
  End;
  (*
   * Beim Abcanceln der Jobs rufen wir den FinishJob dennoch auf, damit die LCL die Chance hat diesen aus ihren Listen zu streichen..
   *
   * Fehler und Fragen werden dabei im Kontext des Mainthread in ihre Fifo eingetragen, danach gehört der Job
   * dem Mainthread und darf hier nicht mehr angefasst werden.
   *)
  Case res Of
    jrOK: Begin
        Synchronize(@LCLOnFinishJob);
        result := true;
      End;
    jrError: Synchronize(@LCLOnErrorJob);
    jrQuestion: Synchronize(@LCLOnQuestionJob);
  End;
  dec(fbusy);
End;

Procedure TWorkThread.ReportError(Const Job: TJob; Const Msg: String);
Begin
  fLCLErrorJob.Job := Job;
  If Not assigned(Job) Then Begin
    fLCLErrorJob.Job := TJob.Create;
    fLCLErrorJob.Job.JobType := fAJob.JobType;
    fLCLErrorJob.Job.Source := fAJob.Source;
    fLCLErrorJob.Job.Dest := fAJob.Dest;
  End;
  fLCLErrorJob.ErrorMessage := Msg;
  Synchronize(@LCLAddErrorJob);
End;

(*
 * ContainsElement ist die einzige Möglichkeit Threadsicher durch die Fifo zu iterieren
 *)

Function TWorkThread.CountJob(Const Dummy, Job: TJob): Boolean;
Begin
  result := false;
  If Job.Counted Or Job.Canceled Then exit;
  If Job.Size >= 0 Then Begin
    fBytesTotal := fBytesTotal + Job.Size;
    Job.Counted := true;
  End
  Else Begin
    If Not assigned(fUnmeasuredJob) Then fUnmeasuredJob := Job;
  End;
End;

Procedure TWorkThread.MeasureNewJobs;
Var
  aSize: Int64;
Begin
  If Not fNewJobs Then exit;
  fNewJobs := false; // Muss vor dem Durchlauf passieren, sonst geht ein gleichzeitiges AddJob verloren
  Repeat
    fUnmeasuredJob := Nil;
    FInJobFifo.ContainsElement(Nil, @CountJob);
    If assigned(fUnmeasuredJob) Then Begin
      aSize := MeasureDir(fUnmeasuredJob.Source);
      fUnmeasuredJob.Size := aSize;
    End;
  Until (Not assigned(fUnmeasuredJob)) Or FCancelallJobs Or Terminated;
End;

Function TWorkThread.MeasureDir(Const aDir: String): Int64;
Var
  sr: TSearchRec;
Begin
  result := 0;
  If FindFirstutf8(IncludeTrailingPathDelimiter(aDir) + '*', faScan, SR) = 0 Then Begin
    Repeat
      If (SR.Attr And FaDirectory = FaDirectory) Then Begin
        If Not (IsDotDir(sr) Or IsLink(sr)) Then Begin
          result := result + MeasureDir(IncludeTrailingPathDelimiter(aDir) + sr.Name);
        End;
      End
      Else Begin
        result := result + sr.Size;
      End;
    Until (FindNextutf8(SR) <> 0) Or FCancelallJobs Or Terminated;
  End;
  FindCloseutf8(SR);
End;

Procedure TWorkThread.CheckForOnFileTransfereStatistic;
Var
  t: QWord;
Begin
  t := GetTickCount64;
  If fStatisticTimeStamp + 1000 <= t Then Begin
    fStatisticTimeStamp := t;
    If Assigned(OnByteTransfereStatistic) Then Begin
      fStatistic.JobsToDo := FInJobFifo.Count;
      fStatistic.SubJobsTodo := fSubJubFifo.Count;
      fStatistic.TotalJobBytes := max(0, fBytesTotal);
      fStatistic.BytesCopiedInJobs := max(0, min(fBytesDone, fBytesTotal));
      fStatistic.BytesToCopyToFinishJobs := fStatistic.TotalJobBytes - fStatistic.BytesCopiedInJobs;
      Synchronize(@LCLOnByteTransfereStatistic);
    End;
    fStatistic.TransferedBytesInLast1000ms := 0;
  End;
End;

Function TWorkThread.CompareJobs(Const a, b: TJob): Boolean;
Begin
  result :=
    (a <> b) And // Ein Job mit einer Rückfrage kann noch in der Queue sein, während der User schon antwortet
    (Not b.Canceled) And
    (a.Source = b.Source) And (a.Dest = b.Dest) // Quelle und Ziel sind Gleich
  // TODO: Rein, oder draußen lassen ?
  //    and (a.JobType = b.JobType)
  ;
End;

(*
 * Synchronize würde eine Exception aus den Eventhandlern der LCL in den WorkThread weiter reichen und diesen damit beenden.
 *)

Procedure TWorkThread.HandlerException(e: Exception);
Var
  ej: TErrorJob;
Begin
  ej.Job := TJob.Create;
  ej.Job.JobType := jtRemoveDir; // Es gibt nichts zu wiederholen
  ej.ErrorMessage := 'Internal error: ' + e.Message;
  FErrorJobFifo.Push(ej);
End;

Procedure TWorkThread.LCLOnByteTransfereStatistic;
Begin
  Try
    If Assigned(OnByteTransfereStatistic) Then Begin
      OnByteTransfereStatistic(self, fStatistic);
    End;
    If assigned(OnFileCopyProgress) And assigned(fAJob) Then Begin
      OnFileCopyProgress(self, fAJob, fJobProgress);
    End;
  Except
    On e: Exception Do HandlerException(e);
  End;
End;

Procedure TWorkThread.LCLOnStartJob;
Begin
  Try
    If Assigned(OnStartJob) Then Begin
      OnStartJob(self, fAJob);
    End;
  Except
    On e: Exception Do HandlerException(e);
  End;
End;

Procedure TWorkThread.ReportFinished(Const Job: TJob);
Begin
  If Job.Reported Then exit;
  Job.Reported := true;
  Try
    If Assigned(OnFinishJob) Then Begin
      OnFinishJob(self, Job);
    End;
  Except
    On e: Exception Do HandlerException(e);
  End;
End;

Procedure TWorkThread.LCLOnFinishJob;
Begin
  ReportFinished(fAJob);
End;

(*
 * Wird ein Job an die Errorlog übergeben, dann zählt er auch als Abgearbeitet.
 *)

Procedure TWorkThread.LCLOnErrorJob;
Var
  ej: TErrorJob;
Begin
  ReportFinished(fAJob);
  ej.Job := fAJob;
  ej.ErrorMessage := fJobError;
  FErrorJobFifo.Push(ej);
End;

Procedure TWorkThread.LCLOnQuestionJob;
Begin
  ReportFinished(fAJob);
  FQuestionJobFifo.Push(fAJob);
End;

Procedure TWorkThread.LCLAddErrorJob;
Begin
  FErrorJobFifo.Push(fLCLErrorJob);
End;

Procedure TWorkThread.LCLOnAddSubJobs;
Begin
  Try
    If assigned(OnAddSubJobs) Then Begin
      OnAddSubJobs(self, fAJob, fLCLSubJobArray);
    End;
  Except
    On e: Exception Do HandlerException(e);
  End;
End;

Procedure TWorkThread.FreeWaitingJob;
Begin
  fAJob := FInJobFifo.Top;
  If fAJob.Counted Then fBytesTotal := fBytesTotal - max(0, fAJob.Size);
  Synchronize(@LCLOnFinishJob); // Macht nichts, falls der Job schon abgemeldet ist
  FInJobFifo.Pop;
  fAJob.Free;
  fAJob := Nil;
End;

Procedure TWorkThread.Execute;
Begin
  While Not Terminated Do Begin
    If FCancelallJobs Then Begin
      While Not (FInJobFifo.isempty) Do Begin
        FreeWaitingJob;
      End;
      FCancelallJobs := false;
    End;
    // Vom User abgebrochene Jobs auch dann weg räumen, wenn gerade Pause ist
    While (Not FInJobFifo.isempty) And (FInJobFifo.Top.Canceled) Do Begin
      FreeWaitingJob;
    End;
    If (FInJobFifo.isempty) Or (JobPause) Then Begin
      // Wir haben grad nix zu tun oder sollen nichts neues mehr Starten
      fAJob := Nil;
      fJobProgress := 0;
      MeasureNewJobs();
      // Wenn Alle Jobs Abgearbeitet sind auf jeden Fall die Statistik Resetten
      If FInJobFifo.isempty Then Begin
        // Sind noch Fragen offen, dann muss die Antwort "für alle" erhalten bleiben
        If FQuestionJobFifo.isempty Then fAllResult := jaNotChoosen;
        fBytesTotal := 0;
        fBytesDone := 0;
      End;
      sleep(1);
    End
    Else Begin
      (*
       * Der Job wird erst aus der JobFifo genommen, wenn er abgearbeitet wurde (und zwar Vollständig)
       *)
      fAJob := FInJobFifo.Top;
      fRootJob := fAJob;
      If DoJob() Then Begin
        fAJob := Nil;
        fRootJob := Nil;
        FInJobFifo.Pop.free;
      End
      Else Begin
        // Runter muss der Job auf jeden Fall, nur darf er hier nicht freigegeben werden.
        fAJob := Nil;
        fRootJob := Nil;
        FInJobFifo.Pop;
      End;
    End;
    CheckForOnFileTransfereStatistic();
  End;
End;

Procedure TWorkThread.AddJob(Const Job: TJob);
Begin
  // Wurde ein Job mit für alle beantworten zurück in die Queue gegeben dann müssen wir das hier auch übernehmen
  // das erst bei der Bearbeitung zu machen ist zu spät, dass muss sofort gemacht werden !
  If Job.ToAll And (Job.Answer <> jaNotChoosen) Then Begin
    fAllResult := Job.Answer;
  End;
  Job.ToAll := false; // Schlägt der Job fehl und wird später wiederholt, dann darf das nicht noch mal für alle gelten
  Job.Canceled := false;
  Job.Reported := false;
  Job.Counted := false;
  Case job.JobType Of
    jtCopyFile, jtMoveFile: Job.Size := GetFileSize(Job.Source);
    jtCopyDir, jtMoveDir: Job.Size := -1; // Das kann dauern, deswegen macht das der WorkThread
  Else
    Job.Size := 0;
  End;
  FInJobFifo.Push(job);
  fNewJobs := true;
End;

Function TWorkThread.ExistJob(Const Job: TJob): Boolean;
Begin
  result := FInJobFifo.ContainsElement(job, @CompareJobs);
End;

Function TWorkThread.Busy: Boolean;
Begin
  result := (getPendingJobs() <> 0) Or (fBusy > 0);
End;

Procedure TWorkThread.CancelAllJobs;
Begin
  FCancelallJobs := true;
  // Auch die noch offenen Fragen haben sich damit erledigt
  While Not FQuestionJobFifo.isempty Do
    FQuestionJobFifo.Pop.Free;
End;

Function TWorkThread.PopErrorJob: TErrorJob;
Begin
  If FErrorJobFifo.isempty Then Begin
    Result.Job := Nil;
    Result.ErrorMessage := 'Errorfifo empty.';
  End
  Else Begin
    result := FErrorJobFifo.Pop;
  End;
End;

Procedure TWorkThread.CancelJob(Job: TJob);
Begin
  (*
   * Die Fifos gehören dem WorkThread, würde hier etwas entfernt könnte dieser gerade den falschen Job frei geben.
   * Deswegen wird der Job nur markiert und aus der Anzeige entfernt.
   *)
  Job.Canceled := true;
  // Den Job der gerade Bearbeitet wird meldet der WorkThread selbst ab, sobald er ihn auch wirklich beendet hat.
  If (Job <> fAJob) And (Job <> fRootJob) Then ReportFinished(Job);
End;

Function TWorkThread.TopQuestion: TJob;
Begin
  If FQuestionJobFifo.isempty Then Begin
    result := Nil;
  End
  Else Begin
    result := FQuestionJobFifo.Top;
  End;
End;

Function TWorkThread.PopQuestion: TJob;
Begin
  If FQuestionJobFifo.isempty Then Begin
    result := Nil;
  End
  Else Begin
    result := FQuestionJobFifo.Pop;
  End;
End;

End.

