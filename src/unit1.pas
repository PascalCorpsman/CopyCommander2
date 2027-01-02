(******************************************************************************)
(* CopyCommander2                                                  15.02.2022 *)
(*                                                                            *)
(* Version     : 0.18                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : qued copy Application                                        *)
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
(* Known Issues:                                                              *)
(*    - die "ins" taste funktioniert unter Linux nicht (zumindest nicht wie   *)
(*      erwartet), Shift Pfeil runter geht aber.                              *)
(*                                                                            *)
(* History     :                                                              *)
(*  (15.02.2022) 0.01 = Initialversion                                        *)
(*  (17.02.2022) 0.02 = Auswerten Paramstr beim Start (besseres               *)
(*                      Fehlerhandling)                                       *)
(*                      Windows: show Drive Letters as top Level              *)
(*                      Fix: ListViewSelectItemIndex                          *)
(*                      Fix: Linux: F7 dialog was doubled if entered via      *)
(*                           keyboard.                                        *)
(*  (18.02.2022) 0.03 = Fix: Anchors of Progress Label                        *)
(*                      Refactor file ext icons ( Pull request by H. Elsner)  *)
(*  (21.02.2022) 0.04 = Shortcut buttons seperated for left and right panels  *)
(*                      (Pull request by H. Elsner)                           *)
(*                      Added menu item to copy shortcut button to the other  *)
(*                        panel ( Pull request by H. Elsner)                  *)
(*                      Added menu item to move shortcut button to the other  *)
(*                        panel ( Pull request by H. Elsner)                  *)
(*                      Added double click to pathname-edits to create        *)
(*                        shortcuts ( Pull request by H. Elsner)              *)
(*                      Added menu Open in file manager ( Pull request by H.  *)
(*                        Elsner)                                             *)
(*                      Added app icon ( Pull request by H. Elsner)           *)
(*  (22.02.2022) 0.05 = Fix: Roll back OnActivate procedure                   *)
(*                      Fix: Open file manager was incorrectly called in LINUX*)
(*                        environmat                                          *)
(*                      Fix showing bug for files with no "name"              *)
(*  (12.03.2022) 0.06 = Fix: Diff Dialog did not find hidden files            *)
(*                      Fix: Filesize of Files larger than 2^32-Bit was wrong *)
(*                        detected -> Error on file finish                    *)
(*                      Feature Request - blue and green arrows in sync dialog*)
(*  (10.04.2022) 0.07 = Fix: Progress was not correct (filesize to copy did   *)
(*                        not decrease during progress)                       *)
(*                      Fix: Crash, when GetHasQuestions was called before    *)
(*                        init                                                *)
(*                      Add Overall Progressbar                               *)
(*  (11.04.2022) 0.08 = Fix: Progress Calculation was complete garbage,       *)
(*                        rewrite calculations                                *)
(*                      Enable Rename Feature in Submenu                      *)
(*                      Add some video extensions to list                     *)
(*  (15.09.2022) 0.09 = Edit Eingabefelder gegen ComboBox getauscht,          *)
(*                      es werden die letzten 10 [maxDirs=10] gemerkt und in  *)
(*                        einer Drop-Down-Liste angeboten,                    *)
(*                      Die Liste kann via contextmenü gelöscht werden        *)
(*               0.10 = TODO im STRG+S Dialog implementiert                   *)
(*               0.11 = FIX: Combobox text was not updated, when history was  *)
(*                           full -> result in empty directory view           *)
(*                      CTRL + R = Reload directory                           *)
(*                      CTRL + Tab = switch left / right view                 *)
(*                      Diff dialog can export diff as .csv                   *)
(*               0.12 = FIX: comming up the directory structure was broken    *)
(*                      ADD: swap size / ext for folders                      *)
(*                      FIX: some gui glitches                                *)
(*                      FIX: if filediff had exact 5 files, diff view was not *)
(*                           refreshed.                                       *)
(*                      ADD: del target file in diff dialog if source file is *)
(*                           not existing.                                    *)
(*                      ADD: improve UI on reloading directories              *)
(*               0.13 = ADD: implement sort for EXT and size                  *)
(*                      FIX: column width glicht during resize                *)
(*  (06.07.2025) 0.14 = Add: Sync Folder                                      *)
(*               0.15 = ADD: Warnung wenn file compare heuristik scheitern    *)
(*                           könnte                                           *)
(*                      FIX: Filesize info was "incorrect"                    *)
(*                      ADD: detect double jobs during editing                *)
(*                      FIX: tab did not work to switch sides                 *)
(*  (07.12.2025) 0.16 = ADD: more detailed sync export                        *)
(*                      ADD: searchstring by typing                           *)
(*                      ADD: FolderCount Buffering, to speedup navigation     *)
(*                      ADD: improove keyboard usability                      *)
(*                      ADD: exclude in sync                                  *)
(*                      FIX: preserve selection and focus when reloading dir  *)
(*                      ADD: REST Server                                      *)
(*                      FIX: did not refresh folder if subfolder was deleted  *)
(*                      FIX: copying empty subfolders did not work            *)
(*                      FIX: crash, when a file in folder is deleted while a  *)
(*                           file is renamed that is "later" in that folder   *)
(*                      ADD: File associations                                *)
(*                      FIX: Gui Glitch form1.caption was poluted with debug  *)
(*                           infos                                            *)
(*               0.17 = ADD: settings for "show hidden files"                 *)
(*                      ADD: Feature, shutdown when finished                  *)
(*                      ADD: switch from iB calculation to B calculation      *)
(*  (30.12.2026) 0.18 = FIX: data loss, moving a folder into itself / one of  *)
(*                           its subfolders, or while both views show the     *)
(*                           same folder, deleted it                          *)
(*                      FIX: data loss, write errors (e.g. disk full) or a    *)
(*                           cancel during move deleted the source file       *)
(*                      FIX: data loss, moving a folder also deleted the      *)
(*                           skipped files                                    *)
(*                      FIX: data loss, delete / move of a folder deleted     *)
(*                           the content behind symlinks and junctions        *)
(*                      FIX: "delete empty folders" deleted the folder        *)
(*                           itself and crashed the worker thread             *)
(*                      FIX: files with same size but other content were not  *)
(*                           copied without any message                       *)
(*                      FIX: canceled copies left incomplete files            *)
(*                      FIX: statistic after cancel / skip                    *)
(*                      FIX: Ctrl+A, Ctrl+R and open folder in diff viewer    *)
(*                      FIX: a replaced file is kept until its new version    *)
(*                           is completely written                            *)
(*                      FIX: sync used old lists after changing the folders   *)
(*                      FIX: sync deleted wrong files, when folders in the    *)
(*                           source are not readable, or the target           *)
(*                           contains links                                   *)
(*                      FIX: sync, excludes with spaces and complete paths    *)
(*                      FIX: holding F5, F6 or F8 created jobs repeatedly     *)
(*                      FIX: file times of the other half of the year were    *)
(*                           shown 1h wrong (summer / winter time)            *)
(*                      FIX: rename could overwrite an existing file          *)
(*                      ADD: preserve file timestamps                         *)
(*                      ADD: ask before delete, use recycle bin               *)
(*                      ADD: button bar, F1 help, highlight active view       *)
(*                      ADD: column for date, sort indicator, keep sorting    *)
(*                      ADD: progress and cancel in main window               *)
(*                      ADD: show size and date in replace dialog and diff    *)
(*                           viewer                                           *)
(*                      ADD: retry in error dialog                            *)
(*                      ADD: tests for the copy engine                        *)
(*                                                                            *)
(******************************************************************************)
(*  Silk icon set 1.3 used                                                    *)
(*  ----------------------                                                    *)
(*  Mark James                                                                *)
(*   https://peacocksoftware.com/silk                                         *)
(******************************************************************************)
(*  This work is licensed under a                                             *)
(*  Creative Commons Attribution 2.5 License.                                 *)
(*  [ http://creativecommons.org/licenses/by/2.5/ ]                           *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  PairSplitter, ComCtrls, Menus, IniFiles, ucopycommander, Types, lclintf,
  Buttons, lNetComponents, LazUTF8, LCLType;

Const
  Version = '0.18';

  // Identifiers used for INI file (Settings)
  iniGeneral = 'General';
  iniShowHidden = 'Show_Hidden';
  iniConfirmDelete = 'ConfirmDelete';
  iniUseTrash = 'UseRecycleBin';
  iniEnterOpens = 'EnterOpensFile';
  iniAutoShowJobs = 'AutoShowJobWindow';

Type

  TJobSubType = (jsCopy, jsMove, jsDel);

  TFileItem = Record
    Name: String; // Dateiname mit Endung, ohne Pfad
    SortKey: String; // Name in Kleinbuchstaben, zum Sortieren und Suchen
    Ext: String; // Ohne Punkt
    Size: Int64; // Bei Verzeichnissen die Anzahl der enthaltenen Elemente
    Time: TDateTime; // Letzte Änderung
    IsDir: Boolean;
    Selected: Boolean; // Nur zum Merken der Auswahl während eines Reloads, siehe StoreSelection
  End;

  TFileItems = Array Of TFileItem;

  TView = Record
    (* Daten welche sich andauernd Ändern *)
    aDirectory: String; // das Gerade Geladene Verzeichnis (unabhängig davon was im Editfeld steht) immer mit pathdelim, '' = Liste der Laufwerke
    Files: TFileItems; // Der Inhalt von aDirectory in der angezeigten Reihenfolge, TListItem.Data = Index + 1
    Loaded: Boolean; // False, solange noch nie ein Verzeichnis geladen wurde
    ReadError: Boolean; // True, wenn aDirectory nicht gelesen werden konnte (z.B. fehlende Rechte)
    FreeSpace: Int64; // Freier Platz auf dem Laufwerk, -1 = unbekannt
    SortColumn: integer; // ColumnName .. ColumnDate
    SortDescending: Boolean;
    FocusedName: String; // Siehe StoreSelection
    FocusedIndex: Integer; // Siehe StoreSelection
    Dirty: Boolean; // True, wenn sich der Inhalt durch einen Job geändert hat
    NextRefresh: QWord; // Frühester Zeitpunkt für das nächste automatische neu Laden
    StatusDirty: Boolean; // True, wenn die StatusBar aktualisiert werden muss
    (* Daten welche 1 mal initialisiert werden*)
    ListView: TListView;
    ComboBox: TComboBox;
    StatusBar: TStatusBar;
    SearchEdit: Tedit; // Der Benutzer gibt einfach Was ein, dann wird die entsprechende Zeile "Selektiert", ESC Löscht den String wieder
    ActiveBar: TPanel; // Farbiger Balken, der zeigt welche Ansicht gerade Aktiv ist
  End;

  PView = ^TView;

  TShortCutButton = Record
    Button: TButton;
    Link: String;
    Side: String;
  End;

  { TForm1 }

  TForm1 = Class(TForm)
    AppIcons: TImageList;
    ApplicationProperties1: TApplicationProperties;
    btnCopy: TSpeedButton;
    btnDelete: TSpeedButton;
    btnDiff: TSpeedButton;
    btnHelp: TSpeedButton;
    btnJobCancel: TButton;
    btnJobDetails: TButton;
    btnJobPause: TButton;
    btnJobs: TSpeedButton;
    btnMkDir: TSpeedButton;
    btnMove: TSpeedButton;
    btnRename: TSpeedButton;
    btnSettings: TSpeedButton;
    btnSync: TSpeedButton;
    cbDirLeft: TComboBox;
    cbDirRight: TComboBox;
    Edit1: TEdit;
    Edit2: TEdit;
    ImageList1: TImageList;
    lblJobInfo: TLabel;
    lblJobSpeed: TLabel;
    ListView1: TListView;
    ListView2: TListView;
    LTCPComponent1: TLTCPComponent;
    MenuItem1: TMenuItem;
    MenuItem18: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem24: TMenuItem;
    MenuItem25: TMenuItem;
    MenuItem26: TMenuItem;
    MenuItem27: TMenuItem;
    MenuItem28: TMenuItem;
    MenuItem29: TMenuItem;
    MenuItem30: TMenuItem;
    mnFileManagerR: TMenuItem;
    mnFilemanagerL: TMenuItem;
    mnMoveShortcut: TMenuItem;
    mnCreateShortcutL: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem17: TMenuItem;
    mnCreateShortcutR: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    mnCopyBtn: TMenuItem;
    mnDeleteShortcut: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    PairSplitter1: TPairSplitter;
    PairSplitterSide1: TPairSplitterSide;
    PairSplitterSide2: TPairSplitterSide;
    Panel1: TPanel;
    Panel2: TPanel;
    pbJobs: TProgressBar;
    pnlActiveLeft: TPanel;
    pnlActiveRight: TPanel;
    pnlJobs: TPanel;
    pnlKeys: TPanel;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    PopupMenu3: TPopupMenu;
    PopupMenu4: TPopupMenu;
    PopupMenu5: TPopupMenu;
    btnDirLeft: TSpeedButton;
    btnDirRight: TSpeedButton;
    SelectDirectoryDialog1: TSelectDirectoryDialog;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    StatusBar1: TStatusBar;
    StatusBar2: TStatusBar;
    tmUpdate: TTimer;
    Procedure ApplicationProperties1Idle(Sender: TObject; Var Done: Boolean);
    Procedure btnCopyClick(Sender: TObject);
    Procedure btnDirLeftClick(Sender: TObject);
    Procedure btnDirRightClick(Sender: TObject);
    Procedure btnJobCancelClick(Sender: TObject);
    Procedure btnJobPauseClick(Sender: TObject);
    Procedure cbDirLeftDblClick(Sender: TObject);
    Procedure cbDirLeftKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
      );
    Procedure cbDirLeftKeyPress(Sender: TObject; Var Key: char);
    Procedure cbDirLeftSelect(Sender: TObject);
    Procedure cbDirRightDblClick(Sender: TObject);
    Procedure cbDirRightKeyPress(Sender: TObject; Var Key: char);
    Procedure cbDirRightSelect(Sender: TObject);
    Procedure FormActivate(Sender: TObject);
    Procedure FormClose(Sender: TObject; Var CloseAction: TCloseAction);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure ListView1ColumnClick(Sender: TObject; Column: TListColumn);
    Procedure ListView1Enter(Sender: TObject);
    Procedure ListViewRealKeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure ListViewRealKeyUp(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure ListView1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure ListView1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure ListView1Resize(Sender: TObject);
    Procedure ListView1SelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    Procedure ListView1UTF8KeyPress(Sender: TObject; Var UTF8Key: TUTF8Char);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem14Click(Sender: TObject);
    Procedure MenuItem15Click(Sender: TObject);
    Procedure MenuItem16Click(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem18Click(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem23Click(Sender: TObject);
    Procedure MenuItem24Click(Sender: TObject);
    Procedure MenuItem25Click(Sender: TObject);
    Procedure MenuItem27Click(Sender: TObject);
    Procedure MenuItem28Click(Sender: TObject);
    Procedure MenuItem29Click(Sender: TObject);
    Procedure mnCreateShortcutRClick(Sender: TObject);
    Procedure MenuItem19Click(Sender: TObject);
    Procedure mnCreateShortcutLClick(Sender: TObject);
    Procedure mnCopyBtnClick(Sender: TObject);
    Procedure mnDeleteShortcutClick(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
    Procedure mnFilemanagerLClick(Sender: TObject);
    Procedure mnFileManagerRClick(Sender: TObject);
    Procedure mnMoveShortcutClick(Sender: TObject);
    Procedure PairSplitter1Resize(Sender: TObject);
    Procedure Panel1Resize(Sender: TObject);
    Procedure Panel2Resize(Sender: TObject);
    Procedure tmUpdateTimer(Sender: TObject);
  private
    fShortCutButtons: Array Of TShortCutButton;
    finiFile: TIniFile;
    fButtonPopupTag: Integer;
    startup: boolean; // 1 mal True, dann false (zum listview.setfocus ...)
    fJobFifo: TJobFifo; // zum Asynchronen füllen von Job aufträgen, sonst kann es LCL Index Fehler geben
    fElementCounts: TStringList; // Puffert die Anzahl der Einträge je Verzeichnis (in Objects), so dass das Navigieren auf einem Remote device "schneller" geht ;)
    fActiveView: PView; // Die Ansicht in der der User gerade arbeitet
    fInIdle: Boolean; // True, solange ApplicationProperties1Idle läuft
    fBusySince: QWord; // Zeitpunkt ab dem der WorkThread was zu tun hat, 0 = nichts zu tun
    fHeldKey: Word; // Taste, die der User gerade gedrückt hält, siehe ListViewRealKeyDown
    fHeldKeyTime: QWord;
    fInJobQueue: Boolean; // True, während HandleJobQueue läuft
    fCheckShutdown: Boolean; // True, wenn nach dem Ende aller Jobs geprüft werden muss, ob der PC aus gehen soll
    fSplitRatio: Double; // Anteil der Linken Ansicht an der Gesamtbreite
    fSplitWidth, fSplitPosition: Integer; // Siehe UpdateSplitRatio
    fColumnWidth: Array[0..3] Of Integer; // Breite der Spalten beider Listviews, siehe AdjustColumns

    Procedure InitView(Var View: TView; Const Section: String);
    Function ViewOf(Sender: TObject): PView;
    Function OtherView(View: PView): PView;
    Procedure SetActiveView(View: PView);
    Function FileIndexOf(Const Item: TListItem): Integer;
    Function GetSelectedFiles(Const View: TView): TFileItems;
    Procedure SelectFile(Const View: TView; Const aName: String);
    Procedure ResetSelection(Const View: TView);
    Procedure StoreSelection(Var View: TView);
    Procedure SortFiles(Var View: TView);
    Procedure ShowFiles(Var View: TView);
    Procedure AdjustColumns(Const Listview: TListView);
    Procedure UpdateStatusBar(Var View: TView);
    Procedure UpdateSplitRatio;

    Procedure DirChanged(aDir: String);
    Procedure DirRemoved(aDir: String);
    Procedure RefreshView(Var View: TView);

    Procedure QueueSelection(View: PView; JobType: TJobSubType);
    Procedure DeleteSelection(View: PView; Permanent: Boolean);
    Procedure MakeDir(View: PView);
    Procedure RenameSelection(View: PView);
    Procedure EnterSelection(View: PView; ForceOpen: Boolean);
    Procedure OpenFile(Const FileName: String);
    Procedure GoUp(View: PView);
    Procedure SearchFor(View: PView; aText: String);
    Procedure ReloadBothViews;
    Procedure ShowKeyboardHelp;
    Procedure HelpKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);

    Procedure DiffViewer();
    Procedure CreateAndAddJob(Const aFile: TFileItem; JobType: TJobSubType; SourceDir,
      DestDir: String; UseTrash: Boolean = false); //Fügt non LCL Blocking in die JobQueue ein, zum Übernehmen muss HandleJobQueue aufgerufen werden !
    Procedure OnByteTransfereStatistic(Sender: TObject; Statistic: TTransfereStatistic);
    Procedure OnStartJob(Sender: TObject; Job: TJob);
    Procedure OnFinishJob(Sender: TObject; Job: TJob);
    Procedure OnFileCopyProgress(Sender: TObject; Const Job: TJob; Percent: Byte);
    Procedure OnAddSubJobs(Sender: TObject; Const Job: TJob; Const SubJobs: TJobArray);
    Procedure LoadShortCutButtons;
    Procedure OnButtonClick(Sender: TObject);
    Procedure OnButtonContextPopup(Sender: TObject; MousePos: TPoint;
      Var Handled: Boolean);
    Procedure CreateShortcut(Const View: TView; Const Side: String); // Create shortcut button on left or right panel
    Procedure CopyShortcut;
    Procedure DeleteShortcut;
    Procedure HandleQuestions();
    Procedure CheckForShutdown();
    Procedure CloseModalForms;
    Procedure HandleJobQueue(); // Übernimmt alle Jobs die via AddToJobQueue eingetragen wurden ;)
    Procedure ShutDownOS;
  public
    fWorkThread: TWorkThread; // Bäh wieder Private machen !
    fLeftView, fRightView: TView; // Bäh wieder Private machen !
    fShutdownbyRestRequest: Boolean;
    Procedure LoadDir(Dir: String; Var View: TView; ForceElementBufferRefresh: Boolean = false);
    Function UseTrashFor(Const aPath: String): Boolean;
    Procedure AddToJobQueue(Const Job: TJob); //Fügt non LCL Blocking in die JobQueue ein
    Function AllJobsDone: Boolean; // True, wenn es weder Jobs noch offene Fragen gibt
    Function PendingJobs: Integer;

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses LazFileUtils, FileUtil, math, process, UTF8Process, Grids
  , urestapi
  , unit2 // Progress Dialog
  , Unit3 // Diff Dialog
  , unit4 // Errorlog
  , Unit5 // Abfrage Skip, Replace ...
  , Unit6 // Sync Folder Dialog
  , Unit7 // Settings
  // , unit8 // File ext association editor
  , Unit9 // Shutdown counter
  ;

Const
  ImageIndexFolder = 0;
  ImageIndexBack = 1;
{$IFDEF Windows}
  ImageIndexHDD = 2; // C:\, ...
{$ENDIF}
  ImageIndexUnknownFile = 3;

  DefCaption = 'Copycommander2 ver. ' + Version;

  // Identifiers used for INI file
  iniLeft = 'Left';
  iniRight = 'Right';
  iniBtn = 'Btn';
  iniSync = 'Sync';

  iniLastDir = 'LastDir';
  iniListDir = 'ListDir';
  iniShortcutButtonCount = 'ShortcutButtonCount';
  iniAppHeight = 'AppHeight';
  iniAppWidth = 'AppWidth';
  iniAppMaximized = 'AppMaximized';
  iniSplitRatio = 'SplitRatio';
  iniSortColumn = 'SortColumn';
  iniSortDescending = 'SortDescending';
  iniCaption = 'Caption';
  iniLink = 'Link';
  iniPosition = 'Position';

  iniExclude = 'Exclude';

  extra = '.'; // Extension-Rahmen: Der Rahmen um die Extension muss im Array unten verwendet werden
  {Diese Liste kann leicht erweitert werden. Man muss allerdings selber
   darauf achten, dass die Indizes stimmen - hier von 4..20}
  extlist: Array[4..20] Of String = (
    '.txt.log.csv.', {4}
    '.avi.mov.mp4.m4v.mpg.mkv.webm.wmv.mpeg.ts.dv.', {5}
    '.bmp.tiff.tif.',
    '.dll.so.',
    '..exe.com.',
    '.hlp.',
    '.ini.cfg.conf.', {10}
    '.jpg.jpeg.png.gif.',
    '.rar.zip.tar.gz.7z.',
    '.mp3.ogg.wav.wv.flac.ape.m4a.shn.',
    '.sh.bat.cmd.',
    '.lfm.dfm.', {15}
    '.pas.lpr.dpr.',
    '.htm.html.',
    '.pdf.odt.', {18 Documents}
    '.xml.',
    '.css.' {20}
    );

  maxDirs = 10; // Maximale Anzahl Pfade in der ComboBox

  // Spalten der Listviews
  ColumnName = 0;
  ColumnExt = 1;
  ColumnSize = 2;
  ColumnDate = 3;

Procedure Nop();
Begin

End;

(*
 * Fügt Directory in die Dropdownliste hinzu (wenn noch nicht enthalten)
 * und kürzt ggf die Anzahl der Einträge auf maxCount Einträge herunter
 *)

Procedure UpdateComboboxHistory(cb: TComboBox; Const Directory: String; maxCount: integer);
Var
  tmp: String;
  i: Integer;
Begin
  tmp := cb.Text;
  // Das zuletzt benutzte Verzeichnis steht immer ganz oben
  i := cb.Items.IndexOf(Directory);
  If i <> 0 Then Begin
    If i > 0 Then cb.Items.Delete(i);
    cb.Items.Insert(0, Directory);
  End;
  // ggf Anzahl in Liste begrenzen
  While cb.Items.Count > MaxCount Do
    cb.Items.Delete(cb.Items.Count - 1);
  If cb.Text <> tmp Then cb.Text := tmp;
End;

(*
 * Ermittelt den ImageIndex zu einer Gegebenen Dateiendung (Heuristisch)
 *)

Function FileTypeToIndex(ext: String): Integer;
Var
  i: integer;
Begin
  result := ImageIndexUnknownFile; // Alle unbekannten File types bekommen diese Grafik.
  ext := lowercase(ext);
  For i := low(extlist) To high(extlist) Do Begin
    If pos(extra + ext + extra, extlist[i]) > 0 Then Begin
      result := i;
      break;
    End;
  End;
End;

(*
 * Das Verzeichnis über aDir, '' = es gibt kein höheres
 *)

Function ParentDir(aDir: String): String;
Begin
  aDir := ExcludeTrailingPathDelimiter(aDir);
  If length(ExtractFileDrive(aDir)) = length(aDir) Then Begin
    result := '';
  End
  Else Begin
    result := IncludeTrailingPathDelimiter(ExtractFileDir(aDir));
  End;
End;

(*
 * Wählt nur den Index aIndex an (alles andere ab, aber kein Fokus)
 *)

Procedure ListViewSelectItemIndex(Const Listview: TListView; aIndex: integer);
Var
  Idx: Integer;
Begin
  If (aIndex < 0) Or (aindex >= Listview.Items.Count) Then exit;
  If Listview.Items[aIndex].Selected Then exit; // Der Eintrag ist schon angewählt ..
  Listview.BeginUpdate;
  Listview.ClearSelection;

  // So hinscrollen, dass man das man den aIndex überhaupt sehen kann
  Listview.Items[aIndex].MakeVisible(False);

  // Der Versuch den ausgewählten Eintrag ungefähr "mittig" in der Listview an zu zeigen
  If assigned(Listview.TopItem) Then Begin
    Idx := Listview.TopItem.Index + (Listview.VisibleRowCount Div 2);
    If aIndex <> Idx Then
      Idx := aIndex + (aIndex - Idx);
    If (Idx < 0) Then
      Idx := 0;
    If (Idx >= Listview.Items.Count) Then
      Idx := Listview.Items.Count - 1;
    Listview.Items[Idx].MakeVisible(False);
  End;

  // Der Versuch den Eintrag auch so zu selektiern dass dieser
  // 1. Blau hinterlegt ist
  // 2. Wenn der User die Pfeiltasten verwendet von diesem auch weiter "navigiert" wird
  Listview.Items[aIndex].Selected := true; // Das macht den Eintrag "blau"
  // Den Eintrag tatsächlich auch Anwählen
  Listview.ItemIndex := aIndex;
  Listview.Selected := Listview.Items[aIndex];
  Listview.ItemFocused := Listview.Items[aIndex];
  Listview.EndUpdate;
End;

(*
 * True, wenn es aName schon gibt, auch wenn es "nur" ein Link ist, der ins Leere zeigt
 *)

Function EntryExists(Const aName: String): Boolean;
Begin
  result := FileExistsUTF8(aName) Or DirectoryExistsUTF8(aName) Or FileIsSymlink(aName);
End;

(*
 * True, wenn OldName und NewName der selbe Eintrag sind, der User will also nur die Groß- / Kleinschreibung ändern
 *)

Function OnlyCaseChanged(Const OldName, NewName: String): Boolean;
Begin
  result := (UTF8CompareText(OldName, NewName) = 0) And IsSameFile(OldName, NewName);
{$IFNDEF Windows}
  // IsSameFile folgt Links, ein Link und sein Ziel sind aber zwei verschiedene Einträge.
  result := result And (Not FileIsSymlink(OldName)) And (Not FileIsSymlink(NewName));
{$ENDIF}
End;

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  (*
   * Historie : Siehe ganz oben
   *)
  Caption := DefCaption;
  (*
   * Mindest Anforderungen:
   *  - Alle "Todo's" erledigt
   * Noch Offen:
   *             -Kontext menü "show Size" -> Für Verzeichnisse
   *)
  finiFile := TIniFile.Create(GetAppConfigFileUTF8(false));
  Width := finiFile.ReadInteger(iniGeneral, iniAppWidth, Width);
  Height := finiFile.ReadInteger(iniGeneral, iniAppHeight, Height);
  If finiFile.ReadBool(iniGeneral, iniAppMaximized, false) Then WindowState := wsMaximized;
  fSplitRatio := finiFile.ReadInteger(iniGeneral, iniSplitRatio, 500) / 1000;
  If (fSplitRatio < 0.1) Or (fSplitRatio > 0.9) Then fSplitRatio := 0.5;
  fShortCutButtons := Nil;
  LoadShortCutButtons;

  PairSplitter1.Align := alClient;
  Panel1.Caption := '';
  Panel2.Caption := '';

  fColumnWidth[ColumnName] := 0; // Ergibt sich aus dem restlichen Platz
  fColumnWidth[ColumnExt] := max(Canvas.TextWidth('<DRIVE>') + 12, ListView1.Columns[ColumnExt].MinWidth);
  fColumnWidth[ColumnSize] := max(Canvas.TextWidth('999.9GB') + 24, ListView1.Columns[ColumnSize].MinWidth);
  fColumnWidth[ColumnDate] := max(Canvas.TextWidth('2000-00-00 00:00') + 20, ListView1.Columns[ColumnDate].MinWidth);

  fLeftView.ListView := ListView1;
  fLeftView.ComboBox := cbDirLeft;
  fLeftView.StatusBar := StatusBar1;
  fLeftView.SearchEdit := edit1;
  fLeftView.ActiveBar := pnlActiveLeft;
  InitView(fLeftView, iniLeft);

  fRightView.ListView := ListView2;
  fRightView.ComboBox := cbDirRight;
  fRightView.StatusBar := StatusBar2;
  fRightView.SearchEdit := edit2;
  fRightView.ActiveBar := pnlActiveRight;
  InitView(fRightView, iniRight);
  SetActiveView(@fLeftView);

  startup := true;
  fJobFifo := TJobFifo.create;
  fElementCounts := TStringList.Create;
  fElementCounts.CaseSensitive := true;
  fElementCounts.Sorted := true;
  fShutdownbyRestRequest := false;

  fWorkThread := TWorkThread.create(true);
  fWorkThread.FreeOnTerminate := false;
  fWorkThread.OnByteTransfereStatistic := @OnByteTransfereStatistic;
  fWorkThread.OnStartJob := @OnStartJob;
  fWorkThread.OnFinishJob := @OnFinishJob;
  fWorkThread.OnFileCopyProgress := @OnFileCopyProgress;
  fWorkThread.OnAddSubJobs := @OnAddSubJobs;
  fWorkThread.Start;

  CheckAndMaybeEnableRestAPI;
End;

Procedure TForm1.InitView(Var View: TView; Const Section: String);
Begin
  View.aDirectory := '';
  View.Files := Nil;
  View.Loaded := false;
  View.SortColumn := EnsureRange(finiFile.ReadInteger(Section, iniSortColumn, ColumnName), ColumnName, ColumnDate);
  View.SortDescending := finiFile.ReadBool(Section, iniSortDescending, false);
  View.SearchEdit.text := '';
  View.SearchEdit.Visible := false;
  View.Dirty := false;
  View.NextRefresh := 0;
  View.StatusDirty := false;
End;

Procedure TForm1.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Var
  Workthread_reference: TWorkThread;
Begin
  FreeRestAPI;
  tmUpdate.Enabled := false;
  Workthread_reference := fWorkThread;
  fWorkThread := Nil; // Das sorgt dafür, dass der On Idle Handler nichts mehr macht ;)
  // Der User Braucht auch nicht mehr sehen dass wir die Löschen
  Workthread_reference.OnByteTransfereStatistic := Nil;
  Workthread_reference.OnStartJob := Nil;
  Workthread_reference.OnFinishJob := Nil;
  Workthread_reference.OnFileCopyProgress := Nil;
  Workthread_reference.OnAddSubJobs := Nil;
  Workthread_reference.CancelAllJobs();
  (*
   * Free wartet auf das Ende des Threads und arbeitet dabei seine Synchronize Aufrufe ab. Eine eigene
   * Warteschleife ohne CheckSynchronize würde sich hier mit dem Thread gegenseitig blockieren.
   *)
  Workthread_reference.free;
  Workthread_reference := Nil;
  While Not fJobFifo.isempty Do Begin
    fJobFifo.Pop.Free;
  End;
  fJobFifo.free;
  fJobFifo := Nil;

  finiFile.WriteString(iniLeft, iniLastDir, fLeftView.aDirectory);
  finiFile.WriteString(iniRight, iniLastDir, fRightView.aDirectory);
  finiFile.WriteString(iniLeft, iniListDir, cbDirLeft.Items.CommaText);
  finiFile.WriteString(iniRight, iniListDir, cbDirRight.Items.CommaText);
  finiFile.WriteInteger(iniLeft, iniSortColumn, fLeftView.SortColumn);
  finiFile.WriteBool(iniLeft, iniSortDescending, fLeftView.SortDescending);
  finiFile.WriteInteger(iniRight, iniSortColumn, fRightView.SortColumn);
  finiFile.WriteBool(iniRight, iniSortDescending, fRightView.SortDescending);

  finiFile.WriteBool(iniGeneral, iniAppMaximized, WindowState = wsMaximized);
  If WindowState = wsNormal Then Begin
    finiFile.WriteInteger(iniGeneral, iniAppWidth, Width);
    finiFile.WriteInteger(iniGeneral, iniAppHeight, Height);
  End;
  finiFile.WriteInteger(iniGeneral, iniSplitRatio, round(fSplitRatio * 1000));
  finiFile.Free;
  finiFile := Nil;
  fElementCounts.Free;
  fElementCounts := Nil;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If fShutdownbyRestRequest Then exit; // Hier wurde schon geprüft ob abgebrochen werden darf
  If fWorkThread.Busy Or fWorkThread.HasQuestions Then Begin
    If ID_NO = Application.MessageBox(pchar('File / Dir copying not yet finished.' + LineEnding + 'Are you sure you want to close? This will cancel all your jobs.'), 'Warning', MB_YESNO Or MB_ICONWARNING) Then Begin
      CanClose := false;
    End;
  End;
End;

Procedure TForm1.ApplicationProperties1Idle(Sender: TObject; Var Done: Boolean);
Const
  CloseTimer: QWord = 0;
  CloseTimeout = 250; // Das Verzögert das automatische beenden, in der Hoffnung, dass die ggf. noch Ausstehende Antwort auf jeden Fall raus geht.
Begin
  If fShutdownbyRestRequest Then CloseModalForms;
  If fInIdle Then Begin
    // Idle wird auch aufgerufen, während einer der Dialoge von hier drin offen ist, neue Jobs sollen dann trotzdem starten
    If assigned(fWorkThread) Then HandleJobQueue();
    exit;
  End;
  fInIdle := true;
  Try
    If assigned(fWorkThread) Then Begin
      While fWorkThread.HasErrorJobs Do Begin
        form4.AddErrorJob(fWorkThread.PopErrorJob());
      End;
      HandleQuestions();
      HandleJobQueue();
      CheckForShutdown();
      UpdateSplitRatio();
      If fLeftView.StatusDirty Then UpdateStatusBar(fLeftView);
      If fRightView.StatusDirty Then UpdateStatusBar(fRightView);
    End;
  Finally
    fInIdle := false;
  End;
  If fShutdownbyRestRequest And (Application.ModalLevel = 0) Then Begin
    // TODO: Prüfen ob gerade noch was gesendet wird (kann die LTPComponente dass ?)
    If CloseTimer = 0 Then Begin
      CloseTimer := GetTickCount64;
    End
    Else Begin
      If GetTickCount64 > CloseTimer + CloseTimeout Then Begin
        close;
      End;
    End;
  End;
  sleep(1);
End;

(*
 * Beendet alle offenen Dialoge, denn das Hauptformular darf nicht geschlossen werden so lange ein Dialog noch auf seine Daten zugreift
 *)

Procedure TForm1.CloseModalForms;
Var
  i: Integer;
Begin
  For i := 0 To Screen.CustomFormCount - 1 Do Begin
    If fsModal In Screen.CustomForms[i].FormState Then Screen.CustomForms[i].ModalResult := mrCancel;
  End;
End;

(*
 * Klärt mit dem User alle Dateien, die es im Ziel schon gibt
 *)

Procedure TForm1.HandleQuestions;
Var
  j: TJob;
  AllResult: TJobAnswers;
Begin
  While assigned(fWorkThread) And fWorkThread.HasQuestions Do Begin
    (*
     * Wenn der User eine Antwort gibt, aber in der Queue sind schon mehrere Anfragen drin
     * klopft die App die hier alle ab und das läst sich nur verhindern wenn wir hier noch mal
     * explizit fragen ob es nicht doch schon ne Antwort gibt :-)
     *)
    // Ist die letzte Frage entnommen, dann setzt der WorkThread die Antwort zurück -> erst auslesen, dann entnehmen
    AllResult := fWorkThread.AllResult;
    If AllResult <> jaNotChoosen Then Begin
      j := fWorkThread.PopQuestion();
      j.Answer := AllResult;
      AddToJobQueue(j);
    End
    Else Begin
      form5.InitWith(fWorkThread.TopQuestion());
      form5.ShowModal;
      If form5.CancelAll Or fShutdownbyRestRequest Then Begin
        // Das beinhaltet auch alle noch offenen Fragen
        fWorkThread.CancelAllJobs();
        exit;
      End;
      j := fWorkThread.PopQuestion();
      j.ToAll := Form5.CheckBox1.Checked;
      j.Answer := form5.Answer;
      If (j.Answer = jaSkip) And (Not j.ToAll) Then Begin
        j.free;
      End
      Else Begin
        AddToJobQueue(j);
      End;
      HandleJobQueue(); // Eine Antwort "für alle" muss vor der nächsten Frage bekannt sein.
    End;
  End;
End;

Function TForm1.PendingJobs: Integer;
Begin
  result := fWorkThread.PendingJobs + fJobFifo.Count; // Frisch eingereihte Jobs kennt der WorkThread noch nicht
End;

Function TForm1.AllJobsDone: Boolean;
Begin
  // Erst wenn wirklich alles erledigt ist, dazu gehören auch noch nicht beantwortete Fragen.
  result := Not (fWorkThread.Busy Or fWorkThread.HasQuestions Or (Not fJobFifo.isempty));
End;

Procedure TForm1.CheckForShutdown;
Begin
  If Not fCheckShutdown Then exit;
  If Not AllJobsDone Then exit;
  fCheckShutdown := false;
  If form2.CheckBox2.Checked Then ShutDownOS;
End;

Procedure TForm1.tmUpdateTimer(Sender: TObject);
Var
  aBusy: Boolean;
Begin
  If Not assigned(fWorkThread) Then exit;
  aBusy := fWorkThread.Busy;
  If aBusy Then Begin
    If fBusySince = 0 Then fBusySince := GetTickCount64;
    // Ganz kurze Jobs sollen die Ansicht nicht flackern lassen
    If (Not pnlJobs.Visible) And (GetTickCount64 - fBusySince > 500) Then Begin
      pnlJobs.Visible := true;
      pnlJobs.Top := 0; // Über die Funktionstasten
    End;
    btnJobPause.Caption := specialize IfThen < String > (fWorkThread.JobPause, 'Continue', 'Pause');
  End
  Else Begin
    If fBusySince <> 0 Then Begin
      // Alles Ab gearbeitet
      fBusySince := 0;
      pnlJobs.Visible := false;
      pbJobs.Position := 0;
      lblJobInfo.Caption := '';
      Caption := DefCaption;
      If Not form2.CheckBox1.Checked Then form2.Hide;
    End;
  End;
  RefreshView(fLeftView);
  RefreshView(fRightView);
End;

(*
 * Lädt eine Ansicht neu, wenn sich deren Verzeichnis durch einen Job verändert hat
 *)

Procedure TForm1.RefreshView(Var View: TView);
Var
  t: QWord;
Begin
  t := GetTickCount64;
  If (Not View.Dirty) Or (t < View.NextRefresh) Then exit;
  LoadDir(View.aDirectory, View);
  // Dauert das Laden lange, dann wird entsprechend seltener aktualisiert
  t := GetTickCount64 - t;
  View.NextRefresh := GetTickCount64 + max(500, t * 10);
End;

(*
 * Merkt sich, dass sich der Inhalt von aDir verändert hat
 *)

Procedure TForm1.DirChanged(aDir: String);
Var
  i: integer;
Begin
  aDir := IncludeTrailingPathDelimiter(aDir);
  i := fElementCounts.IndexOf(aDir);
  If i <> -1 Then fElementCounts.Delete(i);
  If CompareFilenames(aDir, fLeftView.aDirectory) = 0 Then fLeftView.Dirty := true;
  If CompareFilenames(aDir, fRightView.aDirectory) = 0 Then fRightView.Dirty := true;
End;

(*
 * Merkt sich, dass aDir verschoben oder gelöscht wurde
 *)

Procedure TForm1.DirRemoved(aDir: String);

  Procedure Check(Var View: TView);
  Begin
    If CompareFilenames(copy(View.aDirectory, 1, length(aDir)), aDir) = 0 Then View.Dirty := true;
  End;

Begin
  aDir := IncludeTrailingPathDelimiter(aDir);
  Check(fLeftView);
  Check(fRightView);
  DirChanged(ExtractFileDir(ExcludeTrailingPathDelimiter(aDir)));
End;

Procedure TForm1.SetActiveView(View: PView);
Begin
  fActiveView := View;
  pnlActiveLeft.Color := specialize IfThen < TColor > (View = @fLeftView, clHighlight, clBtnFace);
  pnlActiveRight.Color := specialize IfThen < TColor > (View = @fRightView, clHighlight, clBtnFace);
  btnCopy.ImageIndex := specialize IfThen < integer > (View = @fLeftView, 6, 3);
End;

Procedure TForm1.ListView1Enter(Sender: TObject);
Begin
  SetActiveView(ViewOf(Sender));
  // Angewählt sein kann immer nur in der Aktiven Ansicht etwas
  OtherView(fActiveView)^.ListView.ClearSelection;
End;

Procedure TForm1.ListView1SelectItem(Sender: TObject; Item: TListItem;
  Selected: Boolean);
Begin
  ViewOf(Sender)^.StatusDirty := true;
End;

Function TForm1.ViewOf(Sender: TObject): PView;
Begin
  If Sender = ListView2 Then Begin
    result := @fRightView;
  End
  Else Begin
    result := @fLeftView;
  End;
End;

Function TForm1.OtherView(View: PView): PView;
Begin
  If View = @fLeftView Then Begin
    result := @fRightView;
  End
  Else Begin
    result := @fLeftView;
  End;
End;

(*
 * Alle Buttons der unteren Leiste machen das selbe wie die Taste deren Code im Tag steht (Negativ = mit STRG)
 *)

Procedure TForm1.btnCopyClick(Sender: TObject);
Var
  key: word;
  Shift: TShiftState;
Begin
  key := abs(TComponent(Sender).Tag);
  Shift := GetKeyShiftState * [ssShift];
  If TComponent(Sender).Tag < 0 Then Shift := [ssCtrl];
  fActiveView^.ListView.SetFocus;
  ListView1KeyDown(fActiveView^.ListView, key, Shift);
End;

Procedure TForm1.btnJobPauseClick(Sender: TObject);
Begin
  form2.Button3.Click;
  tmUpdateTimer(Nil);
End;

Procedure TForm1.btnJobCancelClick(Sender: TObject);
Begin
  form2.Button2.Click;
End;

Procedure TForm1.btnDirLeftClick(Sender: TObject);
Begin
  SelectDirectoryDialog1.Title := '';
  SelectDirectoryDialog1.InitialDir := fLeftView.aDirectory;
  If SelectDirectoryDialog1.Execute Then Begin
    LoadDir(SelectDirectoryDialog1.FileName, fLeftView);
  End;
End;

Procedure TForm1.btnDirRightClick(Sender: TObject);
Begin
  SelectDirectoryDialog1.Title := '';
  SelectDirectoryDialog1.InitialDir := fRightView.aDirectory;
  If SelectDirectoryDialog1.Execute Then Begin
    LoadDir(SelectDirectoryDialog1.FileName, fRightView);
  End;
End;

Procedure TForm1.cbDirLeftDblClick(Sender: TObject);
Begin
  CreateShortcut(fLeftView, iniLeft);
End;

Procedure TForm1.cbDirLeftKeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Var
  View: PView;
Begin
  // STRG + S = Diff Viewer
  If (ssCtrl In shift) And (key = ord('S')) Then Begin
    DiffViewer();
    exit;
  End;
  View := @fLeftView;
  If Sender = cbDirRight Then View := @fRightView;
  If (key = VK_DOWN) And (Not (ssAlt In Shift)) Then Begin // ALT + Runter klappt die Liste auf
    View^.ListView.SetFocus;
  End;
  If key = VK_ESCAPE Then Begin // Eingabe verwerfen
    View^.ComboBox.Text := View^.aDirectory;
    View^.ListView.SetFocus;
  End;
End;

Procedure TForm1.cbDirLeftKeyPress(Sender: TObject; Var Key: char);
Begin
  If Key = #13 Then Begin
    key := #0;
    LoadDir(cbDirLeft.text, fLeftView);
  End;
End;

Procedure TForm1.cbDirLeftSelect(Sender: TObject);
Begin
  LoadDir(cbDirLeft.text, fLeftView);
End;

Procedure TForm1.cbDirRightDblClick(Sender: TObject);
Begin
  CreateShortcut(fRightView, iniRight);
End;

Procedure TForm1.cbDirRightKeyPress(Sender: TObject; Var Key: char);
Begin
  If Key = #13 Then Begin
    key := #0;
    LoadDir(cbDirRight.Text, fRightView);
  End;
End;

Procedure TForm1.cbDirRightSelect(Sender: TObject);
Begin
  LoadDir(cbDirRight.Text, fRightView);
End;

Procedure TForm1.FormActivate(Sender: TObject);

  (*
   * Ermittelt das Start Verzeichnis entweder aus den Params oder der Ini
   * Index = der wievielte Parameter der nicht mit "-" startet
   *)
  Function GetStartDir(Const Section: String; Index: integer): String;
  Var
    i: Integer;
    s: String;
  Begin
    For i := 1 To ParamCount Do Begin
      s := ParamStr(i);
      If (s = '') Or (s[1] = '-') Then Continue;
      dec(Index);
      If (Index = 0) And DirectoryExistsUTF8(s) Then Begin
        result := s;
        exit;
      End;
    End;
    result := finiFile.ReadString(Section, iniLastDir, '');
    If (result = '') Or (Not DirectoryExistsUTF8(result)) Then result := GetUserDir;
  End;

Begin
  // Laden der Letzten Verzeichnisse
  If startup Then Begin
    startup := false; // do it only once
    // Laden der Drop-Down-Listen
    cbDirLeft.Items.AddCommaText(finiFile.ReadString(iniLeft, iniListDir, ''));
    cbDirRight.Items.AddCommaText(finiFile.ReadString(iniRight, iniListDir, ''));
    // Eigentliches Laden der Verzeichnis ansichten
    LoadDir(GetStartDir(iniLeft, 1), fLeftView);
    LoadDir(GetStartDir(iniRight, 2), fRightView);
    ListView1.SetFocus;
    ListView2.ClearSelection;
  End;
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Var
  t: TControl;
  aView: PView;
  job: TJob;
  i: Integer;
Begin
  // Auf welche Listview wurde gedropt ?
  t := FindControlAtPosition(Mouse.CursorPos, true);
  If (t <> ListView1) And (t <> ListView2) Then exit;
  aView := ViewOf(t);
  If high(Filenames) = 0 Then Begin
    // Wenn es nur eine File ist, dann schalten wir um,
    LoadDir(ExtractFilePath(ExcludeTrailingPathDelimiter(Filenames[0])), aView^);
    SelectFile(aView^, ExtractFileName(ExcludeTrailingPathDelimiter(Filenames[0])));
  End
  Else Begin
    If aView^.aDirectory = '' Then exit; // In die Liste der Laufwerke kann man nichts kopieren
    // Wenn es mehrere Files sind, dann kopieren wir sie in den entsprechenden Ordner.
    For i := 0 To high(filenames) Do Begin
      job := TJob.Create;
      job.Dest := aView^.aDirectory;
      job.Source := filenames[i];
      If DirectoryExistsutf8(filenames[i]) Then Begin
        job.JobType := jtCopyDir;
      End
      Else Begin
        job.JobType := jtCopyFile;
        job.Dest := job.Dest + ExtractFileName(job.Source);
      End;
      AddToJobQueue(job);
    End;
  End;
End;

Procedure TForm1.ListView1ColumnClick(Sender: TObject; Column: TListColumn);
Var
  View: PView;
Begin
  // Sortieren, ein 2. Klick auf die selbe Spalte dreht die Reihenfolge um
  View := ViewOf(Sender);
  If View^.SortColumn = Column.Index Then Begin
    View^.SortDescending := Not View^.SortDescending;
  End
  Else Begin
    View^.SortColumn := Column.Index;
    // Bei Größe und Datum interessieren meistens zuerst die Größten / Neuesten
    View^.SortDescending := Column.Index In [ColumnSize, ColumnDate];
  End;
  StoreSelection(View^);
  SortFiles(View^);
  ShowFiles(View^);
End;

(*
 * Gibt alle Angewählten Dateien / Ordner zurück (ohne "[..]").
 *)

Function TForm1.GetSelectedFiles(Const View: TView): TFileItems;
Var
  i, j: Integer;
Begin
  result := Nil;
  For i := 0 To View.ListView.Items.Count - 1 Do Begin
    If View.ListView.Items[i].Selected Then Begin
      j := FileIndexOf(View.ListView.Items[i]);
      If j <> -1 Then Begin
        setlength(result, high(result) + 2);
        result[high(result)] := View.Files[j];
      End;
    End;
  End;
End;

(*
 * Wählt nach einer Aktion nur noch den Eintrag an auf dem der User steht
 *)

Procedure TForm1.ResetSelection(Const View: TView);
Begin
  View.ListView.ClearSelection;
  If assigned(View.ListView.ItemFocused) Then View.ListView.ItemFocused.Selected := true;
End;

(*
 * F5, F6 = Kopieren / Verschieben in die andere Ansicht
 *)

Procedure TForm1.QueueSelection(View: PView; JobType: TJobSubType);
Var
  Files: TFileItems;
  Target: PView;
  i: Integer;
Begin
  Target := OtherView(View);
  If View^.aDirectory = '' Then exit; // Laufwerke kann man nicht kopieren
  Files := GetSelectedFiles(View^);
  If Not assigned(Files) Then exit;
  If Target^.aDirectory = '' Then Begin
    ShowMessage('Please open the target directory in the other view first.');
    exit;
  End;
  If IsSameFile(View^.aDirectory, Target^.aDirectory) Then Begin
    ShowMessage('Both views show the same directory, please open the target directory in the other view first.');
    exit;
  End;
  For i := 0 To high(Files) Do Begin
    CreateAndAddJob(Files[i], JobType, View^.aDirectory, Target^.aDirectory);
  End;
  ResetSelection(View^);
End;

(*
 * True, wenn Dateien unterhalb von aPath beim Löschen in den Papierkorb sollen
 *)

Function TForm1.UseTrashFor(Const aPath: String): Boolean;
Begin
  result := finiFile.ReadBool(iniGeneral, iniUseTrash, true) And TrashAvailable(aPath);
End;

(*
 * F8, Entf = Löschen
 *)

Procedure TForm1.DeleteSelection(View: PView; Permanent: Boolean);
Var
  Files: TFileItems;
  i, FileCount, DirCount: integer;
  UseTrash: Boolean;
  aDir, What, Msg: String;
  DefButton: TMsgDlgBtn;
Begin
  If View^.aDirectory = '' Then exit; // Laufwerke kann man nicht löschen
  // Beides muss vor der Rückfrage passieren, währenddessen kann die Ansicht durch einen Job in ein anderes Verzeichnis wechseln !
  Files := GetSelectedFiles(View^);
  aDir := View^.aDirectory;
  If Not assigned(Files) Then exit;
  UseTrash := (Not Permanent) And UseTrashFor(aDir);
  If finiFile.ReadBool(iniGeneral, iniConfirmDelete, true) Then Begin
    DirCount := 0;
    For i := 0 To high(Files) Do
      If Files[i].IsDir Then inc(DirCount);
    FileCount := length(Files) - DirCount;
    If length(Files) = 1 Then Begin
      What := specialize IfThen < String > (Files[0].IsDir, 'the folder "', 'the file "') + Files[0].Name + '"';
      If Files[0].IsDir Then What := What + ' and everything in it';
    End
    Else Begin
      What := '';
      If FileCount > 0 Then What := format('%d file(s)', [FileCount]);
      If DirCount > 0 Then Begin
        If What <> '' Then What := What + ' and ';
        What := What + format('%d folder(s) with everything in it', [DirCount]);
      End;
    End;
    If UseTrash Then Begin
      Msg := 'Move ' + What + ' to the recycle bin?';
      DefButton := mbYes;
    End
    Else Begin
      Msg := 'Permanently delete ' + What + '?' + LineEnding + LineEnding + 'This can not be undone.';
      DefButton := mbNo;
    End;
    i := MessageDlg('Delete', Msg + LineEnding + LineEnding + 'Directory: ' + aDir, mtConfirmation, [mbYes, mbNo], 0, DefButton);
    fHeldKey := 0; // Das KeyUp hat der Dialog bekommen
    View^.ListView.SetFocus;
    If i <> mrYes Then exit;
  End;
  For i := 0 To high(Files) Do Begin
    CreateAndAddJob(Files[i], jsDel, aDir, '', UseTrash);
  End;
End;

(*
 * F7 = Neues Verzeichnis
 *)

Procedure TForm1.MakeDir(View: PView);
Var
  aDir, s: String;
Begin
  If View^.aDirectory = '' Then exit;
  aDir := View^.aDirectory; // Während der Eingabe kann sich die Ansicht ändern
  s := 'New Folder';
  // InputBox würde auch beim Abbrechen den Vorgabewert zurück geben
  If Not InputQuery('New folder', 'Please enter folder name', s) Then exit;
  View^.ListView.SetFocus;
  s := trim(s);
  If s = '' Then exit;
  If EntryExists(aDir + s) Then Begin
    showmessage('"' + s + '" already exists.');
  End
  Else Begin
    If Not EnsureDirectory(aDir + s) Then Begin
      showmessage('Error, unable to create: ' + s);
      exit;
    End;
    DirChanged(aDir);
    LoadDir(View^.aDirectory, View^);
    // Wenn Beide seiten das gleiche anzeigen, dann sollte die Andere Ansicht natürlich auch neu geladen werden ..
    RefreshView(OtherView(View)^);
  End;
  SelectFile(View^, s);
End;

(*
 * F2 = Umbenennen
 *)

Procedure TForm1.RenameSelection(View: PView);
Var
  Files: TFileItems;
  i: Integer;
  aDir, OldName, NewName, LastRenamed: String;
Begin
  If View^.aDirectory = '' Then exit; // Laufwerke kann man nicht umbenennen
  // Die Dialoge verbrauchen "Zeit" in der sich die Listview z.B. durch einen Job ändern kann -> alles nötige vorher merken
  Files := GetSelectedFiles(View^);
  aDir := View^.aDirectory;
  LastRenamed := '';
  For i := 0 To high(Files) Do Begin
    OldName := Files[i].Name;
    NewName := OldName;
    If Not InputQuery('Rename', 'Please enter new name for: ' + OldName, NewName) Then break;
    If (NewName = OldName) Or (NewName = '') Then Continue;
    If (pos('/', NewName) <> 0) Or (pos(PathDelim, NewName) <> 0) Then Begin
      ShowMessage('Error, invalid name: ' + NewName);
      Continue;
    End;
    // Unter Linux würde eine existierende Datei einfach überschrieben
    If EntryExists(aDir + NewName) And (Not OnlyCaseChanged(aDir + OldName, aDir + NewName)) Then Begin
      ShowMessage('Error, "' + NewName + '" already exists.');
      Continue;
    End;
    If RenameFileUTF8(aDir + OldName, aDir + NewName) Then Begin
      LastRenamed := NewName;
    End
    Else Begin
      ShowMessage('Error, unable to rename "' + OldName + '" to "' + NewName + '".');
    End;
  End;
  View^.ListView.SetFocus; // Da ein anderer Dialog aufgegangen ist muss das Listview wieder den Fokus bekommen
  // Es wurde etwas umbenannt ->  Die Verzeichnisse müssen neu geladen werden
  If LastRenamed <> '' Then Begin
    DirChanged(aDir);
    LoadDir(View^.aDirectory, View^);
    SelectFile(View^, LastRenamed);
    RefreshView(OtherView(View)^);
  End;
End;

(*
 * Öffnet eine Datei mit dem in den Settings definierten Programm, gibt es keins mit dem Standard Programm des Betriebssystems
 *)

Procedure TForm1.OpenFile(Const FileName: String);

  Function RunAssociation(Index: integer): Boolean;
  Var
    p: TProcessUTF8;
    i: Integer;
  Begin
    result := false;
    p := TProcessUTF8.Create(Nil);
    Try
      p.Executable := finifile.ReadString('FileAssociations', 'cmd' + inttostr(Index), '');
      // Erst zerlegen und dann den Dateinamen einsetzen, sonst zerfällt ein Name mit Leerzeichen in mehrere Parameter
      p.Parameters.AddDelimitedtext(finiFile.ReadString('FileAssociations', 'Params' + inttostr(Index), ''), ' ', false);
      For i := 0 To p.Parameters.Count - 1 Do Begin
        p.Parameters[i] := StringReplace(p.Parameters[i], '%f', FileName, [rfReplaceAll]);
      End;
      p.Options := [poNoConsole];
      Try
        p.Execute;
        result := true;
      Except
        On e: Exception Do
          ShowMessage('Error, unable to start "' + p.Executable + '": ' + e.Message);
      End;
    Finally
      p.free;
    End;
  End;

Var
  i, j: Integer;
  Ext: String;
  Exts: TStringArray;
Begin
  Ext := lowercase(ExtractFileExt(FileName));
  If Ext <> '' Then Begin
    For i := 0 To fIniFile.ReadInteger('FileAssociations', 'Count', 0) - 1 Do Begin
      // Suchen der Passenden Anwendung
      Exts := lowercase(finifile.ReadString('FileAssociations', 'ext' + inttostr(i), '')).Split([';']);
      For j := 0 To high(Exts) Do Begin
        // Erlaubt sind "txt", ".txt" und "*.txt"
        If '.' + trim(Exts[j]).TrimLeft(['*', '.']) = Ext Then Begin
          RunAssociation(i);
          exit;
        End;
      End;
    End;
  End;
  If Not OpenDocument(FileName) Then Begin
    showmessage('Error, found no association for: ' + FileName);
  End;
End;

(*
 * Einen Ordner nach oben
 *)

Procedure TForm1.GoUp(View: PView);
Var
  aDir, OldName: String;
Begin
  If View^.aDirectory = '' Then exit; // Weiter hoch geht es nicht
  aDir := ParentDir(View^.aDirectory);
{$IFNDEF Windows}
  If aDir = '' Then exit;
{$ENDIF}
  OldName := ExtractFileName(ExcludeTrailingPathDelimiter(View^.aDirectory));
  If aDir = '' Then OldName := View^.aDirectory; // Von c:\ aus geht es in die Liste der Laufwerke
  LoadDir(aDir, View^);
  SelectFile(View^, OldName);
  View^.ListView.SetFocus;
End;

(*
 * Return, Doppelklick
 *)

Procedure TForm1.EnterSelection(View: PView; ForceOpen: Boolean);
Var
  item: TListItem;
  i: Integer;
Begin
  // Sind mehrere Einträge angewählt, dann gilt der auf dem der User gerade steht
  item := View^.ListView.ItemFocused;
  If (Not assigned(item)) Or (Not item.Selected) Then item := View^.ListView.Selected;
  If Not assigned(item) Then exit;
  View^.SearchEdit.Text := '';
  View^.SearchEdit.Visible := false;
  i := FileIndexOf(item);
  If i = -1 Then Begin // [..]
    GoUp(View);
    exit;
  End;
  If View^.Files[i].IsDir Then Begin
    LoadDir(View^.aDirectory + View^.Files[i].Name, View^);
    View^.ListView.SetFocus;
    exit;
  End;
  If ForceOpen Or finiFile.ReadBool(iniGeneral, iniEnterOpens, false) Then Begin
    OpenFile(View^.aDirectory + View^.Files[i].Name);
  End
  Else Begin
    // Eine oder mehrere Dateien müssen auf die Kopierliste.
    QueueSelection(View, jsCopy);
  End;
End;

(*
 * Springt zum 1. Eintrag der mit dem Suchtext beginnt, gibt es keinen, dann zum 1. der ihn enthält
 *)

Procedure TForm1.SearchFor(View: PView; aText: String);
Var
  i, p, Best: Integer;
Begin
  View^.SearchEdit.Text := aText;
  View^.SearchEdit.Visible := aText <> '';
  If aText = '' Then exit;
  aText := UTF8LowerCase(aText);
  Best := -1;
  For i := 0 To high(View^.Files) Do Begin
    p := pos(aText, View^.Files[i].SortKey);
    If (p = 1) Or ((p > 1) And (Best = -1)) Then Best := i;
    If p = 1 Then break;
  End;
  If Best <> -1 Then SelectFile(View^, View^.Files[Best].Name);
End;

Procedure TForm1.ListView1UTF8KeyPress(Sender: TObject; Var UTF8Key: TUTF8Char);
Var
  View: PView;
Begin
  View := ViewOf(Sender);
  // Steuerzeichen (z.B. STRG + A) und ein Leerzeichen am Anfang gehören nicht zur Suche
  If (UTF8Key = '') Or (UTF8Key[1] < ' ') Or (UTF8Key = #127) Then exit;
  If (UTF8Key = ' ') And (View^.SearchEdit.Text = '') Then exit;
  SearchFor(View, View^.SearchEdit.Text + UTF8Key);
  UTF8Key := '';
End;

(*
 * Hält der User z.B. Entf gedrückt, dann wiederholt das Betriebssystem die Taste. Da nach dem Löschen / Verschieben der
 * Nachbar angewählt wird, würde sich das sonst Datei für Datei durch das ganze Verzeichnis arbeiten.
 *)

Procedure TForm1.ListViewRealKeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Const
  // ms, falls ein KeyUp verloren geht. Bis zur 1. Wiederholung vergeht unter Windows maximal 1s
  RepeatTimeout = 1500;
Var
  t: QWord;
  IsRepeat: Boolean;
Begin
  If (key = VK_F5) Or (key = VK_F6) Or (key = VK_F8) Or (key = VK_DELETE) Then Begin
    t := GetTickCount64;
    IsRepeat := (key = fHeldKey) And (t - fHeldKeyTime < RepeatTimeout);
    fHeldKey := key;
    fHeldKeyTime := t;
    If IsRepeat Then Begin
      key := 0;
      exit;
    End;
  End;
  ListView1KeyDown(Sender, key, Shift);
End;

Procedure TForm1.ListViewRealKeyUp(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If key = fHeldKey Then fHeldKey := 0;
End;

(*
 * Alle Aktionen, wird auch von den Buttons und Menüs aufgerufen
 *)

Procedure TForm1.ListView1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Var
  i, j: Integer;
  s: String;
  aListview, oListview: TListView;
  aView, oView: PView; // !! Achtung, hier muss mit den Pointern gearbeitet werden, sonst kann LoadDir die View nicht beschreiben !
  ShowHidden: Boolean;
Begin
  (*
   * Liste aller Aufrufe bei denen Es Egal ist aus welcher Listbox heraus sie aufgerufen werden
   *)
  If key = VK_F1 Then Begin
    key := 0;
    ShowKeyboardHelp;
    exit;
  End;
  // STRG + S = Diff Viewer
  If (ssCtrl In shift) And (key = ord('S')) Then Begin
    DiffViewer();
    exit;
  End;
  If (ssCtrl In shift) And (key = ord('L')) Then Begin
    MenuItem25Click(Nil);
    exit;
  End;
  // Swap Left Right
  If (ssCtrl In shift) And (key = VK_TAB) Then Begin
    key := 0; // Sonst wechselt GTK zusätzlich den Fokus
    s := fLeftView.aDirectory;
    //  Links mit Rechts neu Laden
    LoadDir(fRightView.aDirectory, fLeftView);
    // Rechts mit Links neu Laden
    LoadDir(s, fRightView);
    exit;
  End;
  // Toggle Show Hidden Files
  If (ssCtrl In Shift) And (key = VK_H) Then Begin
    ShowHidden := fInifile.ReadBool(iniGeneral, iniShowHidden, false);
    fInifile.WriteBool(iniGeneral, iniShowHidden, Not ShowHidden);
    ReloadBothViews;
    exit;
  End;
  (*
   * Initialisieren aller Pointer damit es den OnKeyDown Code nur 1 mal gibt.
   *)
  aView := ViewOf(Sender);
  oView := OtherView(aView);
  aListview := aView^.ListView;
  oListview := oView^.ListView;
  (*
   * Liste aller Command die nicht unbedingt ein Angewähltes Element benötigen
   *)
  // Wechsel in die Andere Ansicht
  If key = VK_TAB Then Begin
    aListview.ClearSelection;
    aview^.SearchEdit.Text := '';
    aview^.SearchEdit.Visible := false;
    oListview.SetFocus;
    SetActiveView(oView);
    If assigned(oListview.ItemFocused) Then Begin
      oListview.ItemFocused.Selected := true;
    End
    Else Begin
      // Wir wählen eins in der "Nähe" aus, oder wenn der Itemindex auch kaputt ist, eben das 1.
      ListViewSelectItemIndex(oListview, max(0, min(oListview.ItemIndex, oListview.Items.Count - 1)));
    End;
    key := 0;
    exit;
  End;
  // STRG + A = Alles Markieren
  If (ssCtrl In shift) And (key = ord('A')) Then Begin
    aListview.BeginUpdate;
    For i := 0 To aListview.Items.Count - 1 Do Begin
      aListview.Items[i].Selected := FileIndexOf(aListview.Items[i]) <> -1; // Alles außer "[..]"
    End;
    aListview.EndUpdate;
    exit;
  End;
  // STRG + R = Verzeichnis neu Laden
  If (ssCtrl In shift) And (key = ord('R')) Then Begin
    LoadDir(aView^.aDirectory, aView^, true);
    exit;
  End;
  // Selektieren via Einfügen
  If key = VK_INSERT Then Begin
    For i := 0 To aListview.Items.Count - 1 Do Begin
      If lisFocused In aListview.Items[i].GetStates Then Begin
        // TODO: Unter Linux geht das nicht :(, dafür geht SHIFT + Pfeil nach unten
        j := min(i + 1, aListview.Items.Count - 1);
        aListview.Items[j].Selected := true;
        aListview.Items[j].MakeVisible(False);
        aListview.ItemFocused := aListview.Items[j];
        aListview.Items[i].Selected := true;
        break;
      End;
    End;
    exit;
  End;
  If key = VK_BACK Then Begin
    key := 0;
    If aView^.SearchEdit.Visible Then Begin
      s := aView^.SearchEdit.Text;
      UTF8Delete(s, UTF8Length(s), 1);
      SearchFor(aView, s);
    End
    Else Begin
      GoUp(aView);
    End;
    exit;
  End;
  If key = VK_ESCAPE Then Begin
    SearchFor(aView, '');
    exit;
  End;
  (*
   * Alle folgenden Tasten öffnen Dialoge, löscht man den Key nicht, dann kommt unter Linux der Dialog doppelt,
   * da scheint wohl was mit der Key weiterleitung im Argen zu sein.
   *)
  i := key;
  If i In [VK_F2, VK_F5..VK_F8, VK_DELETE] Then SearchFor(aView, ''); // Die Suche ist damit beendet
  Case i Of
    VK_F7: Begin // F7 = Make dir
        key := 0;
        MakeDir(aView);
      End;
    VK_F2: Begin // F2 = Rename
        key := 0;
        RenameSelection(aView);
      End;
    VK_F5: Begin // F5 = Copy
        key := 0;
        QueueSelection(aView, jsCopy);
      End;
    VK_F6: Begin // F6 = Move
        key := 0;
        QueueSelection(aView, jsMove);
      End;
    VK_F8, VK_DELETE: Begin // F8 = Delete, mit SHIFT am Papierkorb vorbei
        key := 0;
        DeleteSelection(aView, ssShift In Shift);
      End;
    VK_RETURN: Begin // Return = Navigation, SHIFT + Return = "open" file
        key := 0;
        EnterSelection(aView, ssShift In Shift);
      End;
  End;
End;

Procedure TForm1.ListView1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  key: word;
  View: PView;
  item: TListItem;
Begin
  View := ViewOf(Sender);
  If fActiveView <> View Then Begin
    (*
     * Unter Linux, wird sonst nicht angezeigt, wenn der User auf die andere
     * Listview "clickt"
     * Und unter Windows wird sonst nicht das searchEdit zurückgesetzt..
     *)
    key := VK_TAB;
    ListView1KeyDown(OtherView(View)^.ListView, key, []);
  End
  Else Begin
    SearchFor(View, '');
  End;
  // Das Kontextmenü gilt für den Eintrag auf den geklickt wurde, außer er gehört schon zu einer Auswahl
  item := View^.ListView.GetItemAt(X, Y);
  If (Button = mbRight) And assigned(item) And (Not item.Selected) Then Begin
    View^.ListView.ClearSelection;
    item.Selected := true;
    View^.ListView.ItemFocused := item;
  End;
  // Ein Doppelklick ins "leere" darf nichts auslösen
  If (Button = mbLeft) And (ssDouble In Shift) And assigned(item) Then Begin
    key := VK_RETURN;
    ListView1KeyDown(sender, key, Shift * [ssShift]);
  End;
End;

Procedure TForm1.MenuItem1Click(Sender: TObject);
Var
  key: word;
Begin
  // Rename Left
  key := VK_F2;
  ListView1KeyDown(ListView1, key, []);
End;

Procedure TForm1.MenuItem18Click(Sender: TObject);
Var
  key: word;
Begin
  // Rename Right
  key := VK_F2;
  ListView1KeyDown(ListView2, key, []);
End;

(*
 * F1 = Übersicht über alle Tasten
 *)

Procedure TForm1.ShowKeyboardHelp;
Const
  Keys: Array[0..20, 0..1] Of String = (
    ('Tab', 'Switch to the other view'),
    ('Return / double click', 'Open folder, copy file to the other view (see settings)'),
    ('Shift + Return', 'Open file'),
    ('Backspace', 'One folder up'),
    ('A..Z, 0..9, ..', 'Search in the actual view, Esc = cancel search'),
    ('Insert, Shift + Down', 'Select file and go to next'),
    ('Ctrl + A', 'Select all'),
    ('F2', 'Rename'),
    ('F5', 'Copy to the other view'),
    ('F6', 'Move to the other view'),
    ('F7', 'New folder'),
    ('F8, Del', 'Delete (recycle bin, if available)'),
    ('Shift + F8, Shift + Del', 'Delete permanently'),
    ('Ctrl + H', 'Show / hide hidden files'),
    ('Ctrl + L', 'Sync folders'),
    ('Ctrl + R', 'Reload view'),
    ('Ctrl + S', 'Diff viewer'),
    ('Ctrl + Tab', 'Swap left and right view'),
    ('Double click on path', 'Create shortcut button for this folder'),
    ('Drop one file', 'Go to the folder of this file'),
    ('Drop more files', 'Copy these files into the view')
    );
Var
  f: TForm;
  g: TStringGrid;
  i: Integer;
Begin
  f := TForm.CreateNew(Nil);
  Try
    f.Caption := 'Keyboard and mouse';
    f.Position := poMainFormCenter;
    f.BorderIcons := [biSystemMenu];
    f.KeyPreview := true;
    f.OnKeyDown := @HelpKeyDown;
    g := TStringGrid.Create(f);
    g.Parent := f;
    g.Align := alClient;
    g.FixedCols := 0;
    g.FixedRows := 0;
    g.ColCount := 2;
    g.RowCount := length(Keys);
    g.Options := [goRowSelect, goHorzLine];
    g.ScrollBars := ssAutoBoth;
    For i := 0 To high(Keys) Do Begin
      g.Cells[0, i] := Keys[i, 0];
      g.Cells[1, i] := Keys[i, 1];
    End;
    g.AutoSizeColumns;
    f.ClientWidth := g.ColWidths[0] + g.ColWidths[1] + g.DefaultRowHeight;
    f.ClientHeight := g.DefaultRowHeight * g.RowCount + 8;
    f.ShowModal;
  Finally
    f.free;
  End;
End;

Procedure TForm1.HelpKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
Begin
  If key In [VK_ESCAPE, VK_RETURN, VK_F1] Then TForm(Sender).Close;
End;

Procedure TForm1.ReloadBothViews;
Begin
  LoadDir(fLeftView.aDirectory, fLeftView, true);
  LoadDir(fRightView.aDirectory, fRightView, true);
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Var
  key: word;
Begin
  // Swap Left Right
  key := VK_TAB;
  ListView1KeyDown(Nil, key, [ssCtrl]);
End;

Procedure TForm1.MenuItem14Click(Sender: TObject);
Var
  key: word;
Begin
  // Move Left -> Right
  key := VK_F6;
  ListView1KeyDown(ListView1, key, []);
End;

Procedure TForm1.MenuItem15Click(Sender: TObject);
Var
  key: word;
Begin
  // Make Dir Left
  key := VK_F7;
  ListView1KeyDown(ListView1, key, []);
End;

Procedure TForm1.MenuItem16Click(Sender: TObject);
Var
  key: word;
Begin
  // Move Right -> Left
  key := VK_F6;
  ListView1KeyDown(ListView2, key, []);
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Var
  key: word;
Begin
  // Make Dir Right
  key := VK_F7;
  ListView1KeyDown(ListView2, key, []);
End;

Procedure TForm1.MenuItem23Click(Sender: TObject);
Begin
  cbDirLeft.Items.Clear;
End;

Procedure TForm1.MenuItem24Click(Sender: TObject);
Begin
  cbDirRight.Items.Clear;
End;

Procedure TForm1.MenuItem25Click(Sender: TObject);
Begin
  // Sync
  form6.init(fLeftView.aDirectory, fRightView.aDirectory);
  form6.Edit1.Text := finiFile.ReadString(iniSync, iniExclude, form6.Edit1.Text);

  form6.ShowModal;
  If form6.ModalResult = mrOK Then Begin
    finiFile.WriteString(iniSync, iniExclude, form6.Edit1.Text);
  End;
End;

Procedure TForm1.MenuItem27Click(Sender: TObject);
Begin
  // Settings
  Form7.LoadFrom(finiFile);
  If form7.Showmodal = mrOK Then Begin
    Form7.SaveTo(finiFile);
    ReloadBothViews;
  End;
End;

Procedure TForm1.MenuItem28Click(Sender: TObject);
Var
  key: word;
Begin
  // Open Left
  key := VK_RETURN;
  ListView1KeyDown(ListView1, key, [ssshift]);
End;

Procedure TForm1.MenuItem29Click(Sender: TObject);
Var
  key: word;
Begin
  // Open Right
  key := VK_RETURN;
  ListView1KeyDown(ListView2, key, [ssshift]);
End;

Procedure TForm1.mnCreateShortcutLClick(Sender: TObject);
Begin
  CreateShortcut(fLeftView, iniLeft);
End;

Procedure TForm1.CreateShortcut(Const View: TView; Const Side: String);
Var
  cnt: Integer;
  aDir, LinkName: String;
Begin
  // Add Actual folder as Shortcut Button
  If View.aDirectory = '' Then exit;
  aDir := View.aDirectory; // Während der Eingabe kann sich die Ansicht ändern
  LinkName := ExtractFileName(ExcludeTrailingPathDelimiter(aDir));
  If Not InputQuery('Question', 'Please enter a label for: ' + aDir, LinkName) Then exit;
  If LinkName = '' Then Begin
    Showmessage('Invalid label.');
    exit;
  End;
  cnt := finiFile.ReadInteger(iniGeneral, iniShortcutButtonCount, 0);
  finiFile.WriteInteger(iniGeneral, iniShortcutButtonCount, cnt + 1);
  finiFile.WriteString(iniBtn, iniCaption + inttostr(cnt), LinkName);
  finiFile.WriteString(iniBtn, iniLink + inttostr(cnt), aDir);
  finiFile.WriteString(iniBtn, iniPosition + inttostr(cnt), Side);
  LoadShortCutButtons();
End;

{2022-02-20 Added: Copy shortcut button to the other side [h-elsner]}

Procedure TForm1.mnCopyBtnClick(Sender: TObject);
Begin
  CopyShortcut;
End;

Procedure TForm1.CopyShortcut;
Var
  cnt: Integer;
  psn: String;

Begin
  // Copy shortcut button to the other side
  cnt := finiFile.ReadInteger(iniGeneral, iniShortcutButtonCount, 0);
  finiFile.WriteInteger(iniGeneral, iniShortcutButtonCount, cnt + 1);
  psn := finiFile.ReadString(iniBtn, iniPosition + IntToStr(fButtonPopupTag), iniLeft);
  If psn = iniRight Then Begin
    finiFile.WriteString(iniBtn, iniPosition + IntToStr(cnt), iniLeft); // to the other side
  End
  Else Begin
    finiFile.WriteString(iniBtn, iniPosition + IntToStr(cnt), iniRight);
  End;
  finiFile.WriteString(iniBtn, iniCaption + inttostr(cnt), finiFile.ReadString(iniBtn, iniCaption + IntToStr(fButtonPopupTag), psn));
  finiFile.WriteString(iniBtn, iniLink + inttostr(cnt), finiFile.ReadString(iniBtn, iniLink + IntToStr(fButtonPopupTag), cbDirLeft.Text));
  LoadShortCutButtons();
End;

Procedure TForm1.mnCreateShortcutRClick(Sender: TObject);
Begin
  CreateShortcut(fRightView, iniRight);
End;

Procedure TForm1.MenuItem19Click(Sender: TObject);
Var
  key: word;
Begin
  // Diff Viewer
  key := ord('S');
  ListView1KeyDown(ListView2, key, [ssCtrl]);
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Var
  key: word;
Begin
  // Copy Left -> Right
  key := VK_F5;
  ListView1KeyDown(ListView1, key, []);
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Show Progres Window
  Form2.CheckBox1.Checked := true;
  form2.Show;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Var
  key: word;
Begin
  // Reload Directory
  key := ord('R');
  ListView1KeyDown(ListView1, key, [ssCtrl]);
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Var
  key: word;
Begin
  // Delete Selection Left
  key := VK_F8;
  ListView1KeyDown(ListView1, key, []);
End;

Procedure TForm1.MenuItem7Click(Sender: TObject);
Var
  key: word;
Begin
  // Reload Directory
  key := ord('R');
  ListView1KeyDown(ListView2, key, [ssCtrl]);
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Var
  key: word;
Begin
  // Copy Right -> Left
  key := VK_F5;
  ListView1KeyDown(ListView2, key, []);
End;

Procedure TForm1.MenuItem9Click(Sender: TObject);
Var
  key: word;
Begin
  // Delete Right
  key := VK_F8;
  ListView1KeyDown(ListView2, key, []);
End;

Procedure TForm1.mnFilemanagerLClick(Sender: TObject);
Begin
  If fLeftView.aDirectory <> '' Then OpenDocument(fLeftView.aDirectory);
End;

Procedure TForm1.mnFileManagerRClick(Sender: TObject);
Begin
  If fRightView.aDirectory <> '' Then OpenDocument(fRightView.aDirectory);
End;

Procedure TForm1.mnMoveShortcutClick(Sender: TObject); // Move shortcut button to the other panel
Begin
  CopyShortcut;
  DeleteShortcut;
End;

Procedure TForm1.PairSplitter1Resize(Sender: TObject);
Begin
  PairSplitter1.Position := round(PairSplitter1.Width * fSplitRatio);
  fSplitWidth := PairSplitter1.Width;
  fSplitPosition := PairSplitter1.Position;
End;

(*
 * TPairSplitter meldet nicht, wenn der User den Teiler verschiebt
 *)

Procedure TForm1.UpdateSplitRatio;
Begin
  If (PairSplitter1.Width <> fSplitWidth) Or (PairSplitter1.Position = fSplitPosition) Or (fSplitWidth <= 0) Then exit;
  fSplitPosition := PairSplitter1.Position;
  fSplitRatio := EnsureRange(fSplitPosition / fSplitWidth, 0.1, 0.9);
End;

Procedure TForm1.ListView1Resize(Sender: TObject);
Begin
  AdjustColumns(Sender As TListView);
End;

(*
 * Die Spalte Name bekommt immer den ganzen restlichen Platz, reicht der nicht dann fällt das Datum weg
 *)

Procedure TForm1.AdjustColumns(Const Listview: TListView);
Var
  w: Integer;
Begin
  // Hat sich nichts geändert (z.B. durch einen Scrollbalken), dann bleibt das was der User eingestellt hat
  If Listview.Tag = Listview.ClientWidth Then exit;
  Listview.Tag := Listview.ClientWidth;
  w := Listview.ClientWidth - fColumnWidth[ColumnExt] - fColumnWidth[ColumnSize];
  Listview.Columns[ColumnDate].Visible := w - fColumnWidth[ColumnDate] >= 2 * Listview.Columns[ColumnName].MinWidth;
  If Listview.Columns[ColumnDate].Visible Then w := w - fColumnWidth[ColumnDate];
  Listview.Columns[ColumnExt].Width := fColumnWidth[ColumnExt];
  Listview.Columns[ColumnSize].Width := fColumnWidth[ColumnSize];
  Listview.Columns[ColumnDate].Width := fColumnWidth[ColumnDate];
  // Zuletzt, sonst sind die Spalten kurzzeitig zu breit und es erscheint ein Scrollbalken
  Listview.Columns[ColumnName].Width := max(w - 2, Listview.Columns[ColumnName].MinWidth);
End;

Procedure TForm1.DiffViewer;
Var
  s: String;
  b: Boolean;
Begin
  b := fWorkThread.JobPause;
  If Not b Then Begin
    form2.Button3.Click; // Das Kopieren Pausieren und es auch dem User Zeigen
    Sleep(100); // Dem Thread Zeit lassen sich in der Idle Schleife zu fangen
  End;
  s := form3.LoadDirectories(fLeftView.aDirectory, fRightView.aDirectory);
  If (Not b) And (fWorkThread.JobPause) Then Begin
    form2.Button3.Click; // Das Pause wieder auffheben, falls das der User noch nicht gemacht haben sollte..
  End;
  If s <> '' Then Begin
    ShowMessage(s);
  End
  Else Begin
    form3.ShowModal;
    If Not assigned(fWorkThread) Then exit; // Die Anwendung wurde in der Zwischenzeit beendet
    // Da sich der Inhalt beider Verzeichnisse geändert haben könnte,
    // laden wir diese vorsichtshalber neu
    ReloadBothViews;
  End;
End;

Procedure TForm1.CreateAndAddJob(Const aFile: TFileItem; JobType: TJobSubType;
  SourceDir, DestDir: String; UseTrash: Boolean);
Var
  job: TJob;
Begin
  job := TJob.Create;
  job.Source := IncludeTrailingPathDelimiter(SourceDir) + aFile.Name;
  If DestDir <> '' Then job.Dest := IncludeTrailingPathDelimiter(DestDir);
  job.UseTrash := UseTrash;
  If aFile.IsDir Then Begin
    Case JobType Of
      jsCopy: job.JobType := jtCopyDir;
      jsMove: job.JobType := jtMoveDir;
      jsDel: job.JobType := jtDelDir;
    End;
  End
  Else Begin
    Case JobType Of
      jsCopy: job.JobType := jtCopyFile;
      jsMove: job.JobType := jtMoveFile;
      jsDel: job.JobType := jtDelFile;
    End;
    If DestDir <> '' Then job.Dest := job.Dest + aFile.Name;
  End;
  AddToJobQueue(job);
End;

Procedure TForm1.AddToJobQueue(Const Job: TJob);
Begin
  fJobFifo.Push(job);
End;

Procedure TForm1.HandleJobQueue;
Var
  n: TTreeNode;
  job: TJob;
  Answer: Integer;
Begin
  // Die Rückfrage hier drin bearbeitet auch das OnIdle Event
  If fInJobQueue Or fJobFifo.isempty Then exit;
  Answer := mrNone;
  fInJobQueue := true;
  Try
    While Not fJobFifo.isempty Do Begin
      job := fJobFifo.Pop;
      // Gibt es diesen Job schon in unseren Listen ?
      If fWorkThread.ExistJob(job) Then Begin
        If Not (Answer In [mrYesToAll, mrNoToAll]) Then Begin
          Answer := MessageDlg('Warning', 'Job:' + LineEnding + JobToString(job) + LineEnding + 'already exists in queue. Do you want to add the job anyway?',
            mtConfirmation, [mbYes, mbNo, mbYesToAll, mbNoToAll], 0, mbNo);
        End;
        If Not (Answer In [mrYes, mrYesToAll]) Then Begin
          Job.free;
          Continue;
        End;
      End;
      // Anzeigen in der LCL
      n := form2.TreeView1.Items.Add(Nil, JobToString(job));
      n.Data := job;
      // Aufnehmen in die Arbeiter Klasse ;)
      fWorkThread.AddJob(job);
    End;
  Finally
    fInJobQueue := false;
  End;
  form2.Invalidate;
End;

Procedure TForm1.ShutDownOS;
Var
  p: TProcess;
  ok: Boolean;
Begin
  form9.Start;
  // Dem Benutzer 15s Zeit geben, das ganze ab zu brechen..
  If form9.ShowModal <> mrOK Then exit;
  // In der Zwischenzeit können (z.B. über REST) neue Jobs dazu gekommen sein
  If Not AllJobsDone Then Begin
    fCheckShutdown := true;
    exit;
  End;
  ok := false;
  p := TProcess.Create(Nil);
  Try
    p.Options := [poStderrToOutPut, poWaitOnExit];
{$IFDEF Windows}
    p.Executable := 'C:\Windows\System32\shutdown.exe';
    p.Parameters.add('/s');
    p.Parameters.add('/f');
{$ELSE}
    p.Executable := FindDefaultExecutablePath('systemctl');
    p.Parameters.Add('poweroff');
    If p.Executable = '' Then Begin
      p.Executable := 'shutdown';
      p.Parameters.Clear;
      p.Parameters.Add('-h');
      p.Parameters.Add('now');
    End;
{$ENDIF}
    Try
      p.Execute;
      ok := p.ExitStatus = 0;
    Except
      ok := false;
    End;
  Finally
    p.Free;
  End;
  If ok Then Begin
    Close; // Sauber beenden, damit auch die Einstellungen gespeichert werden
  End
  Else Begin
    ShowMessage('Error, unable to shut down the computer.');
  End;
End;

Procedure TForm1.OnByteTransfereStatistic(Sender: TObject;
  Statistic: TTransfereStatistic);
Begin
  (* Wird alle 1000ms durch den WorkerThread aufgerufen und gibt die Anzahl der Übertragenen Bytes seit dem Letzten mal an  *)
  form2.AddNewData(Statistic);
  If fBusySince <> 0 Then Begin
    pbJobs.Position := form2.ProgressBar2.Position;
    lblJobSpeed.Caption := form2.ShortInfo;
    // So sieht man den Fortschritt auch in der Taskleiste
    Caption := inttostr(form2.ProgressBar2.Position) + '% - ' + DefCaption;
  End;
End;

Procedure TForm1.OnStartJob(Sender: TObject; Job: TJob);
Var
  s: String;
Begin
  (* Wird jedes mal aufgerufen, wenn ein Job gestartet wird *)
  form2.ProgressBar1.Position := 0;
  form2.Label2.Caption := JobToString(job);
  // Für die ganzen Pfade ist hier zu wenig Platz, die stehen im Hint
  lblJobInfo.Hint := JobToString(job);
  s := copy(lblJobInfo.Hint, 1, pos(':', lblJobInfo.Hint)) + ' ' + ExtractFileName(ExcludeTrailingPathDelimiter(Job.Source));
  If Job.Dest <> '' Then s := s + ' -> ' + ExtractFileDir(Job.Dest);
  lblJobInfo.Caption := s;
  fCheckShutdown := true;
  If fBusySince = 0 Then Begin
    // Der 1. Job
    fBusySince := GetTickCount64;
    lblJobSpeed.Caption := '';
    If (Not Form2.Visible) And finiFile.ReadBool(iniGeneral, iniAutoShowJobs, false) Then Form2.Show;
  End;
End;

Procedure TForm1.OnFinishJob(Sender: TObject; Job: TJob);
Var
  i: Integer;
Begin
  (* Wird für jeden Job genau ein mal aufgerufen, egal ob er erfolgreich war, einen Fehler hatte oder abgebrochen wurde *)
  Case Job.JobType Of
    jtCopyFile, jtMoveFile: Begin
        DirChanged(ExtractFileDir(Job.Dest));
        // Wurde die Datei Verschoben muss die Quelle auch Aktualisiert werden
        If Job.JobType = jtMoveFile Then DirChanged(ExtractFileDir(Job.Source));
      End;
    jtCopyDir, jtMoveDir: Begin
        // Bei Verzeichnissen ist Dest das Verzeichnis, in das Source hinein kopiert wird
        DirChanged(Job.Dest);
        DirChanged(IncludeTrailingPathDelimiter(Job.Dest) + ExtractFileName(ExcludeTrailingPathDelimiter(Job.Source)));
        If Job.JobType = jtMoveDir Then DirRemoved(Job.Source);
      End;
    jtDelFile: DirChanged(ExtractFileDir(Job.Source));
    jtDelDir, jtRemoveDir: DirRemoved(Job.Source);
    jtDelEmptyFolders: Begin
        fElementCounts.Clear; // Das kann beliebig viele Verzeichnisse betreffen
        DirRemoved(Job.Source);
      End;
  End;
  // Den Job aus der Jobliste austragen
  For i := 0 To Form2.TreeView1.Items.Count - 1 Do Begin
    If TJob(Form2.TreeView1.items[i].Data) = job Then Begin
      Form2.TreeView1.items[i].Delete;
      Form2.Invalidate;
      break;
    End;
  End;
  form2.Label2.Caption := '-';
  form2.ProgressBar1.Position := 0;
End;

Procedure TForm1.OnFileCopyProgress(Sender: TObject; Const Job: TJob;
  Percent: Byte);
Begin
  form2.ProgressBar1.Position := Percent;
End;

Procedure TForm1.OnAddSubJobs(Sender: TObject; Const Job: TJob;
  Const SubJobs: TJobArray);
Var
  i, j: Integer;
  n: TTreeNode;
Begin
  // 1. Suchen des Haupt Jobs
  For i := 0 To Form2.TreeView1.Items.Count - 1 Do Begin
    If TJob(Form2.TreeView1.Items[i].Data) = Job Then Begin
      For j := 0 To high(SubJobs) Do Begin
        n := Form2.TreeView1.Items.AddChild(Form2.TreeView1.Items[i], JobToString(SubJobs[j]));
        n.Data := SubJobs[j];
      End;
      Form2.Invalidate;
      break;
    End;
  End;
End;

{2022-02-20 Überarbeitete Version; Shortcut Buttons nur links oder rechts [h-elsner]}

Procedure TForm1.LoadShortCutButtons;
Var
  cnt, i: Integer;

Begin
  For i := 0 To high(fShortCutButtons) Do Begin // Delete all buttons
    fShortCutButtons[i].Button.Free;
  End;
  cnt := finiFile.ReadInteger(iniGeneral, iniShortcutButtonCount, 0);
  setlength(fShortCutButtons, cnt);
  For i := 0 To high(fShortCutButtons) Do Begin // Create shortcut buttons
    fShortCutButtons[i].Side := finiFile.ReadString(iniBtn, iniPosition + inttostr(i), iniLeft);
    If fShortCutButtons[i].Side = iniRight Then Begin // To right panel
      fShortCutButtons[i].Button := TButton.Create(Panel2);
      fShortCutButtons[i].Button.Parent := Panel2;
    End
    Else Begin // To left panel
      fShortCutButtons[i].Button := TButton.Create(Panel1);
      fShortCutButtons[i].Button.Parent := Panel1;
    End;
    fShortCutButtons[i].Button.Name := 'ShortcutBtn' + inttostr(i);
    fShortCutButtons[i].Button.Caption := finiFile.ReadString(iniBtn, iniCaption + inttostr(i), '');
    fShortCutButtons[i].Button.Tag := i;
    fShortCutButtons[i].Button.top := 7;
    fShortCutButtons[i].Button.left := 7 + i * fShortCutButtons[0].button.width;
    fShortCutButtons[i].Button.OnClick := @OnButtonClick;
    fShortCutButtons[i].Button.PopupMenu := PopupMenu5;
    fShortCutButtons[i].Button.OnContextPopup := @OnButtonContextPopup;
    fShortCutButtons[i].Link := finiFile.ReadString(iniBtn, iniLink + inttostr(i), '');
    fShortCutButtons[i].Button.Hint := fShortCutButtons[i].Link;
  End;
  Panel1Resize(Panel1);
  Panel2Resize(Panel2);
End;

{2022-02-20 Überarbeitete Version; Shortcut Buttons nur links oder rechts [h-elsner]}

Procedure TForm1.Panel1Resize(Sender: TObject); // left panel
Var
  w, n, i, p: Integer;
Begin
  If high(fShortCutButtons) = -1 Then exit;
  n := 0;
  For i := 0 To high(fShortCutButtons) Do Begin
    If fShortCutButtons[i].Side = iniLeft Then
      inc(n); // Number buttons on panel
  End;
  If n > 0 Then Begin
    w := (Panel1.width - 14) Div n;
    p := 0;
    For i := 0 To high(fShortCutButtons) Do Begin
      If fShortCutButtons[i].Side = iniLeft Then Begin
        fShortCutButtons[i].Button.width := w;
        fShortCutButtons[i].Button.left := 7 + p * w;
        inc(p); // Count buttons left
      End;
    End;
  End;
End;

{2022-02-20 Überarbeitete Version; Shortcut Buttons nur links oder rechts [h-elsner]}

Procedure TForm1.Panel2Resize(Sender: TObject); // right panel
Var
  w, n, i, p: Integer;
Begin
  If high(fShortCutButtons) = -1 Then exit;
  n := 0;
  For i := 0 To high(fShortCutButtons) Do Begin
    If fShortCutButtons[i].Side = iniRight Then
      inc(n); // Number buttons on panel
  End;
  If n > 0 Then Begin
    w := (Panel2.width - 14) Div n;
    p := 0;
    For i := 0 To high(fShortCutButtons) Do Begin
      If fShortCutButtons[i].Side = iniRight Then Begin
        fShortCutButtons[i].Button.width := w;
        fShortCutButtons[i].Button.left := 7 + p * w;
        inc(p); // Count buttons right
      End;
    End;
  End;
End;

{2022-02-20 Überarbeitete Version; Shortcut Buttons nur links oder rechts [h-elsner]}

Procedure TForm1.OnButtonClick(Sender: TObject);
Begin
  If fShortCutButtons[TButton(sender).Tag].Side = iniRight Then Begin
    LoadDir(fShortCutButtons[TButton(sender).Tag].Link, fRightView);
    fRightView.ListView.SetFocus;
  End
  Else Begin // left side is default
    LoadDir(fShortCutButtons[TButton(sender).Tag].Link, fLeftView);
    fLeftView.ListView.SetFocus;
  End;
End;

Procedure TForm1.OnButtonContextPopup(Sender: TObject; MousePos: TPoint;
  Var Handled: Boolean);
Begin
  fButtonPopupTag := TButton(sender).Tag;
End;

{2022-02-20 Überarbeitete Version; Shortcut Buttons nur links oder rechts [h-elsner]}

Procedure TForm1.mnDeleteShortcutClick(Sender: TObject);
Begin
  DeleteShortcut;
End;

Procedure TForm1.DeleteShortcut;
Var
  cnt, i: Integer;
Begin
  // Delete Shortcutbutton Entry
  cnt := finiFile.ReadInteger('General', 'ShortcutButtonCount', 0);
  For i := fButtonPopupTag To cnt - 1 Do Begin // Set new button number above the button to be deleted
    finiFile.WriteString(iniBtn, iniLink + inttostr(i), finiFile.ReadString(iniBtn, iniLink + inttostr(i + 1), ''));
    finiFile.WriteString(iniBtn, iniCaption + inttostr(i), finiFile.ReadString(iniBtn, iniCaption + inttostr(i + 1), ''));
    finiFile.WriteString(iniBtn, iniPosition + inttostr(i), finiFile.ReadString(iniBtn, iniPosition + inttostr(i + 1), ''));
  End;
  finiFile.DeleteKey(iniBtn, iniLink + inttostr(cnt - 1));
  finiFile.DeleteKey(iniBtn, iniCaption + inttostr(cnt - 1));
  finiFile.DeleteKey(iniBtn, iniPosition + inttostr(cnt - 1));
  finiFile.WriteInteger(iniGeneral, iniShortcutButtonCount, cnt - 1);

  LoadShortCutButtons();
End;

(*
 * Index in View.Files zu einem Eintrag der Listview, -1 = "[..]"
 *)

Function TForm1.FileIndexOf(Const Item: TListItem): Integer;
Begin
  result := integer(PtrUInt(Item.Data)) - 1;
End;

Procedure TForm1.SelectFile(Const View: TView; Const aName: String);
Var
  i, j: Integer;
Begin
  For i := 0 To View.ListView.Items.Count - 1 Do Begin
    j := FileIndexOf(View.ListView.Items[i]);
    If (j <> -1) And (CompareFilenames(View.Files[j].Name, aName) = 0) Then Begin
      ListViewSelectItemIndex(View.ListView, i);
      exit;
    End;
  End;
End;

(*
 * Merkt sich welche Einträge gerade Angewählt sind, damit ShowFiles das wieder herstellen kann.
 *)

Procedure TForm1.StoreSelection(Var View: TView);
Var
  i, j: Integer;
Begin
  View.FocusedName := '';
  View.FocusedIndex := 0;
  For i := 0 To View.ListView.Items.Count - 1 Do Begin
    j := FileIndexOf(View.ListView.Items[i]);
    If j <> -1 Then View.Files[j].Selected := View.ListView.Items[i].Selected;
  End;
  // TODO: Unter Linux Geht das nicht, da via SHIFT Pfeiltasten das Itemfocused nicht verschoben wird :(
  If assigned(View.ListView.ItemFocused) Then Begin
    View.FocusedIndex := View.ListView.ItemFocused.Index;
    j := FileIndexOf(View.ListView.ItemFocused);
    If j <> -1 Then View.FocusedName := View.Files[j].Name;
  End;
End;

(*
 * Sortiert View.Files entsprechend der gewählten Spalte, Verzeichnisse stehen immer oben.
 *)

Procedure TForm1.SortFiles(Var View: TView);

  Function Comp(Const a, b: TFileItem): Integer;
  Begin
    If a.IsDir <> b.IsDir Then Begin
      result := specialize IfThen < integer > (a.IsDir, -1, 1);
      exit;
    End;
    result := 0;
    Case View.SortColumn Of
      ColumnExt: result := CompareStr(lowercase(a.Ext), lowercase(b.Ext));
      ColumnSize: result := CompareValue(a.Size, b.Size);
      ColumnDate: result := CompareValue(a.Time, b.Time);
    End;
    If result = 0 Then result := CompareStr(a.SortKey, b.SortKey);
    If result = 0 Then result := CompareStr(a.Name, b.Name);
    If View.SortDescending Then result := -result;
  End;

  Procedure Quick(Li, Re: integer);
  Var
    l, r: Integer;
    p, h: TFileItem;
  Begin
    If Li < Re Then Begin
      p := View.Files[(li + re) Div 2]; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While Comp(View.Files[l], p) < 0 Do
          inc(l);
        While Comp(View.Files[r], p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := View.Files[l];
          View.Files[l] := View.Files[r];
          View.Files[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

Var
  i: Integer;
Begin
  Quick(0, high(View.Files));
  For i := ColumnName To ColumnDate Do Begin
    If i <> View.SortColumn Then Begin
      View.ListView.Columns[i].SortIndicator := siNone;
    End
    Else Begin
      View.ListView.Columns[i].SortIndicator := specialize IfThen < TSortIndicator > (View.SortDescending, siDescending, siAscending);
    End;
  End;
End;

(*
 * Zeigt View.Files an, und stellt die mittels StoreSelection gemerkte Auswahl wieder her.
 *
 * Bereits vorhandene Zeilen werden wieder verwendet, dadurch flackert nichts und die Scrollposition bleibt erhalten.
 *)

Procedure TForm1.ShowFiles(Var View: TView);
Var
  Row: integer;

  Procedure SetRow(Const aCaption, aExt, aSize, aDate: String; Image, Index: Integer; Selected: Boolean);
  Var
    item: TListItem;
    Texts: Array[0..2] Of String;
    i: Integer;
  Begin
    If Row < View.ListView.Items.Count Then Begin
      item := View.ListView.Items[Row];
    End
    Else Begin
      item := View.ListView.Items.Add;
    End;
    inc(Row);
    Texts[0] := aExt;
    Texts[1] := aSize;
    Texts[2] := aDate;
    If item.Caption <> aCaption Then item.Caption := aCaption;
    For i := 0 To high(Texts) Do Begin
      If i >= item.SubItems.Count Then Begin
        item.SubItems.Add(Texts[i]);
      End
      Else Begin
        If item.SubItems[i] <> Texts[i] Then item.SubItems[i] := Texts[i];
      End;
    End;
    If item.ImageIndex <> Image Then item.ImageIndex := Image;
    item.Data := Pointer(PtrUInt(Index + 1));
    If item.Selected <> Selected Then item.Selected := Selected;
  End;

Var
  i, FocusRow: Integer;
  s, aCaption, aExt: String;
Begin
  View.ListView.BeginUpdate;
  Try
    Row := 0;
    FocusRow := -1;
    // Verzeichniss zurück
    If View.aDirectory <> '' Then Begin
      SetRow('[..]', '<DIR>', '', '', ImageIndexBack, -1, false);
      If View.FocusedName = '' Then FocusRow := 0;
    End;
    For i := 0 To high(View.Files) Do Begin
      If View.Files[i].Name = View.FocusedName Then FocusRow := Row;
      s := '';
      If View.Files[i].Time > 0 Then s := FormatDateTime('YYYY-MM-DD HH:NN', View.Files[i].Time);
      If View.aDirectory = '' Then Begin
{$IFDEF Windows}
        SetRow(View.Files[i].Name, '<DRIVE>', '', '', ImageIndexHDD, i, View.Files[i].Selected);
{$ENDIF}
      End
      Else Begin
        If View.Files[i].IsDir Then Begin
          SetRow(View.Files[i].Name, '<DIR>', format('(%d)', [View.Files[i].Size]), s, ImageIndexFolder, i, View.Files[i].Selected);
        End
        Else Begin
          aExt := View.Files[i].Ext;
          aCaption := View.Files[i].Name;
          If aExt <> '' Then aCaption := copy(aCaption, 1, length(aCaption) - length(aExt) - 1);
          SetRow(aCaption, aExt, FileSizeToString(View.Files[i].Size), s,
            specialize IfThen < integer > (aCaption[1] = '.', ImageIndexUnknownFile, FileTypeToIndex(aExt)),
            i, View.Files[i].Selected);
        End;
      End;
    End;
    While View.ListView.Items.Count > Row Do Begin
      View.ListView.Items.Delete(View.ListView.Items.Count - 1);
    End;
    // Den Eintrag gibt es nicht mehr (z.B. gelöscht) -> auf dem Nachbarn weiter machen
    If FocusRow = -1 Then FocusRow := min(View.FocusedIndex, Row - 1);
  Finally
    View.ListView.EndUpdate;
  End;
  AdjustColumns(View.ListView);
  If (FocusRow >= 0) And (@View = fActiveView) Then Begin
    If View.ListView.SelCount = 0 Then Begin
      ListViewSelectItemIndex(View.ListView, FocusRow);
    End
    Else Begin
      View.ListView.ItemFocused := View.ListView.Items[FocusRow];
    End;
  End;
  View.StatusDirty := true;
End;

(*
 * Ein paar User Infos ausgeben.
 *)

Procedure TForm1.UpdateStatusBar(Var View: TView);
Var
  i, j, FileCount, DirectoryCount, SelFiles, SelDirectories: Integer;
  TotalFileSize, SelFileSize: Int64;
  s: String;
Begin
  View.StatusDirty := false;
  FileCount := 0;
  DirectoryCount := 0;
  TotalFileSize := 0;
  For i := 0 To high(View.Files) Do Begin
    If View.Files[i].IsDir Then Begin
      inc(DirectoryCount);
    End
    Else Begin
      inc(FileCount);
      TotalFileSize := TotalFileSize + View.Files[i].Size;
    End;
  End;
  If View.aDirectory = '' Then Begin
    View.StatusBar.Panels[0].Text := inttostr(DirectoryCount) + ' Drives';
    exit;
  End;
  If View.ReadError Then Begin
    View.StatusBar.Panels[0].Text := 'Error, unable to read this directory';
    exit;
  End;
  SelFiles := 0;
  SelDirectories := 0;
  SelFileSize := 0;
  For i := 0 To View.ListView.Items.Count - 1 Do Begin
    If View.ListView.Items[i].Selected Then Begin
      j := FileIndexOf(View.ListView.Items[i]);
      If j = -1 Then Continue;
      If View.Files[j].IsDir Then Begin
        inc(SelDirectories);
      End
      Else Begin
        inc(SelFiles);
        SelFileSize := SelFileSize + View.Files[j].Size;
      End;
    End;
  End;
  s := inttostr(DirectoryCount) + ' Folders, ' + inttostr(FileCount) + ' Files (' + FileSizeToString(TotalFileSize) + ')';
  If View.FreeSpace >= 0 Then s := s + ', Free disk space: ' + FileSizeToString(View.FreeSpace);
  // Ein einzelner angewählter Eintrag ist nur der Cursor
  If SelFiles + SelDirectories > 1 Then Begin
    s := format('Selected: %d Folders, %d Files (%s) of ', [SelDirectories, SelFiles, FileSizeToString(SelFileSize)]) + s;
  End;
  View.StatusBar.Panels[0].Text := s;
End;

Procedure TForm1.LoadDir(Dir: String; Var View: TView;
  ForceElementBufferRefresh: Boolean);

(*
 * Gibt die Anzahl an Elementen (Dateien / Ordner) in einem Verzeichnis zurück
 *)
  Function GetElementcount(Folder: String): integer;
  Var
    sr: TSearchRec;
    i: Integer;
  Begin
    Folder := IncludeTrailingPathDelimiter(Folder);
    // Schon bekannt ?
    i := fElementCounts.IndexOf(Folder);
    If i <> -1 Then Begin
      If Not ForceElementBufferRefresh Then Begin
        result := integer(PtrUInt(fElementCounts.Objects[i]));
        exit;
      End;
      fElementCounts.Delete(i);
    End;
    result := 0;
    If FindFirstutf8(Folder + '*', faAnyFile, SR) = 0 Then Begin
      Repeat
        If (sr.Name <> '.') And (sr.Name <> '..') Then inc(result);
      Until FindNextutf8(SR) <> 0;
    End;
    FindCloseutf8(SR);
    fElementCounts.AddObject(Folder, TObject(PtrUInt(result)));
  End;

Var
  sr: TSearchRec;
  cnt, i, Error: integer;
  sl: TStringList;
  ShowHidden, IsReload: Boolean;
Begin
{$IFNDEF Windows}
  If Dir = '' Then Dir := PathDelim; // Nur Windows hat Laufwerke
{$ENDIF}
  If Dir <> '' Then Dir := IncludeTrailingPathDelimiter(ExpandFileNameUTF8(IncludeTrailingPathDelimiter(Dir)));
  IsReload := View.Loaded And (CompareFilenames(Dir, View.aDirectory) = 0);
  If (Dir <> '') And (Not DirectoryExistsUTF8(Dir)) Then Begin
    If Not IsReload Then Begin
      showmessage('Warning: "' + dir + '" does not exist.');
      If Not View.ComboBox.Focused Then View.ComboBox.Text := View.aDirectory;
      exit; // Die Ansicht bleibt wo sie ist
    End;
    // Das Angezeigte Verzeichnis gibt es nicht mehr -> das nächst höhere anzeigen
    While (Dir <> '') And (Not DirectoryExistsUTF8(Dir)) Do Begin
      Dir := ParentDir(Dir);
    End;
    IsReload := false;
  End;
  View.Dirty := false;
  View.Loaded := true;
  sl := TStringList.Create; // Im Falle eines "Reload" -> Die Namen aller Angewählten Einträge
  sl.UseLocale := false;
  sl.CaseSensitive := true;
  sl.Sorted := true;
  If IsReload Then Begin
    StoreSelection(View);
    For i := 0 To high(View.Files) Do
      If View.Files[i].Selected Then sl.Add(View.Files[i].Name);
  End
  Else Begin
    View.FocusedName := '';
    View.FocusedIndex := 0;
    View.SearchEdit.Text := '';
    View.SearchEdit.Visible := false;
  End;
  View.aDirectory := Dir;
  View.Files := Nil;
  View.ReadError := false;
  View.FreeSpace := -1;
  // Wer gerade was eintippt, soll dabei nicht durch einen Reload gestört werden
  If (Not IsReload) Or (Not View.ComboBox.Focused) Then View.ComboBox.Text := Dir;
  cnt := 0;
  setlength(View.Files, 64);
  If Dir <> '' Then Begin
    ShowHidden := fInifile.ReadBool(iniGeneral, iniShowHidden, false);
    UpdateComboboxHistory(View.ComboBox, Dir, maxDirs);
    Error := FindFirstutf8(dir + '*', faAnyFile, SR);
    If Error = 0 Then Begin
      Repeat
        If (sr.Name = '.') Or (sr.Name = '..') Or (sr.Name = '') Then Continue;
        If (Not ShowHidden) And ((sr.Name[1] = '.'){$IFDEF Windows} Or ((sr.Attr And faHidden) <> 0){$ENDIF}) Then Continue;
        If cnt > high(View.Files) Then setlength(View.Files, length(View.Files) * 2);
        View.Files[cnt].Name := sr.Name;
        View.Files[cnt].SortKey := UTF8LowerCase(sr.Name);
        View.Files[cnt].Ext := '';
        View.Files[cnt].IsDir := (SR.Attr And FaDirectory) = FaDirectory;
        View.Files[cnt].Time := FileTimeOf(sr);
        If View.Files[cnt].IsDir Then Begin
          View.Files[cnt].Size := GetElementcount(dir + sr.Name);
        End
        Else Begin
          View.Files[cnt].Size := sr.Size;
          // Dateien wie .gitignore haben einen Namen, und keine Endung
          If sr.Name[1] <> '.' Then View.Files[cnt].Ext := copy(ExtractFileExt(sr.Name), 2, length(sr.Name));
        End;
        View.Files[cnt].Selected := IsReload And (sl.IndexOf(sr.Name) <> -1);
        inc(cnt);
      Until FindNextutf8(SR) <> 0;
    End
    Else Begin
      // Außer im Wurzelverzeichnis gibt es immer mindestens . und ..
      View.ReadError := {$IFDEF Windows}(Error <> 2) And (Error <> 18){$ELSE}true{$ENDIF};
    End;
    FindCloseutf8(SR);
    View.FreeSpace := GetFreeDiskSpaceOf(Dir);
  End;
{$IFDEF Windows}
  If Dir = '' Then Begin
    // Der User will die Verzeichnissliste haben
    sl.Free;
    sl := GetAllAvailableDrives();
    cnt := sl.Count;
    setlength(View.Files, max(cnt, 1));
    For i := 0 To sl.Count - 1 Do Begin
      View.Files[i].Name := sl[i];
      View.Files[i].SortKey := UTF8LowerCase(sl[i]);
      View.Files[i].Ext := '';
      View.Files[i].Size := 0;
      View.Files[i].Time := 0;
      View.Files[i].IsDir := true;
      View.Files[i].Selected := false;
    End;
  End;
{$ENDIF}
  sl.free;
  setlength(View.Files, cnt);
  SortFiles(View);
  ShowFiles(View);
  // Eine Zeile die gerade noch im sichtbaren Bereich war, kann in einem anderen Verzeichnis ganz wo anders liegen
  If (Not IsReload) And (@View <> fActiveView) And (View.ListView.Items.Count > 0) Then View.ListView.Items[0].MakeVisible(false);
End;

End.

