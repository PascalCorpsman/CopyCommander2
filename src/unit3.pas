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
Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ComCtrls, StdCtrls,
  Menus, Grids, Types;

Type

  tStringgridData = Record
    Left, Right: String; // '' = Die Datei gibt es auf dieser Seite nicht
    LeftInfo, RightInfo: String; // Größe und Datum
    Direction: integer;
  End;

  { TForm3 }

  TForm3 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    Separator1: TMenuItem;
    StatusBar1: TStatusBar;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormResize(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem7Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
    Procedure StringGrid1DrawCell(Sender: TObject; aCol, aRow: Integer;
      aRect: TRect; aState: TGridDrawState);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure StringGrid1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
  private
    fLeftRootDirectory, fRightRootDirectory: String;
    fStringgridData: Array Of tStringgridData;
    Procedure UpdatePanelInfo;
    Procedure FillGrid;

    Procedure IterThroughAllSelected(aDirection: String);
    Procedure DelSelected(LeftSide: Boolean);
    Procedure OpenFolder(LeftSide: Boolean);
  public
    Function LoadDirectories(LeftDir, RightDir: String): String;
  End;

Var
  Form3: TForm3;

Implementation

{$R *.lfm}

Uses LazFileUtils, LazUTF8, ucopycommander, Unit1, lclintf, LCLType, math;

Const
  IndexDoNothing = 7;
  IndexLeftToRight = 6;
  IndexRightToLeft = 3;
  ImageIndexDelLeft = 16;
  ImageIndexDelRight = 17;

  // Spalten von StringGrid1
  ColLeft = 0;
  ColLeftInfo = 1;
  ColDirection = 2;
  ColRightInfo = 3;
  ColRight = 4;

Type
  TccFile = Record
    FileName: String;
    Key: String; // Zum Sortieren und Vergleichen, unter Windows ist die Groß / Kleinschreibung egal
    FileTime: TDateTime;
    FileSize: int64;
  End;

  PccFile = ^TccFile;

  TccFileList = Array Of TccFile;

  TFilecontainer = Record
    Files: TccFileList;
    FilesPtr: Integer; // Anzahl der Gültigen Einträge in Files
  End;


Procedure Scan(Var FileContainer: TFilecontainer; Const ScanRoot: String; adirectory: String);

  Procedure ProceedFind(Filename: String; Const SR: TSearchRec);
  Begin
    delete(Filename, 1, length(ScanRoot));
    FileContainer.Files[FileContainer.FilesPtr].FileName := Filename;
{$IFDEF Windows}
    FileContainer.Files[FileContainer.FilesPtr].Key := UTF8LowerCase(Filename);
{$ELSE}
    FileContainer.Files[FileContainer.FilesPtr].Key := Filename;
{$ENDIF}
    FileContainer.Files[FileContainer.FilesPtr].FileTime := FileTimeOf(SR);
    FileContainer.Files[FileContainer.FilesPtr].FileSize := SR.Size;
    If IsLink(SR) Then FileContainer.Files[FileContainer.FilesPtr].FileSize := GetFileSize(ScanRoot + Filename);
    FileContainer.FilesPtr := FileContainer.FilesPtr + 1;
    If FileContainer.FilesPtr > high(FileContainer.Files) Then Begin
      setlength(FileContainer.Files, length(FileContainer.Files) + 1024);
    End;
  End;

Var
  SR: TSearchRec;
Begin
  adirectory := IncludeTrailingPathDelimiter(adirectory);
  If (FindFirstUTF8(aDirectory + '*', faScan, SR) = 0) Then Begin
    Repeat
      If (SR.Name = '.') Or (SR.Name = '..') Then Continue;
      If SR.Attr And FaDirectory <> FaDirectory Then Begin
        ProceedFind(aDirectory + SR.Name, SR);
      End
      Else Begin
        // Rekursiver Abstieg, aber nicht in Links auf andere Verzeichnisse (die Kopiert der WorkThread auch nicht)
        If Not IsLink(SR) Then Scan(FileContainer, ScanRoot, aDirectory + SR.Name);
      End;
    Until (FindNextUTF8(SR) <> 0);
  End;
  FindCloseUTF8(SR);
End;

Procedure Quick(Var arr: TccFileList; li, re: integer);
Var
  l, r: integer;
  h: TccFile;
  p: String;
Begin
  If Li < Re Then Begin
    p := arr[(li + re) Div 2].Key; // Auslesen des Pivo Elementes
    l := Li;
    r := re;
    While l < r Do Begin
      While CompareStr(arr[l].Key, p) < 0 Do
        inc(l);
      While CompareStr(arr[r].Key, p) > 0 Do
        dec(r);
      If L <= R Then Begin
        h := arr[l];
        arr[l] := arr[r];
        arr[r] := h;
        inc(l);
        dec(r);
      End;
    End;
    quick(arr, li, r);
    quick(arr, l, re);
  End;
End;

{ TForm3 }

Procedure TForm3.FormCreate(Sender: TObject);
Begin
  Caption := 'Diff viewer';
End;

Procedure TForm3.Button2Click(Sender: TObject);
Begin
  // Close
  Close;
End;

Procedure TForm3.Button1Click(Sender: TObject);
Var
  i, DelCount: integer;
  job: TJob;
  LeftToRight: Boolean;
Begin
  // Wie viele Dateien werden gelöscht, weil es sie auf der anderen Seite nicht gibt ?
  DelCount := 0;
  For i := 0 To high(fStringgridData) Do Begin
    Case StringGrid1.Cells[ColDirection, i + 1] Of
      chr(IndexLeftToRight + ord('0')): If fStringgridData[i].Left = '' Then inc(DelCount);
      chr(IndexRightToLeft + ord('0')): If fStringgridData[i].Right = '' Then inc(DelCount);
    End;
  End;
  If DelCount > 0 Then Begin
    If MessageDlg('Diff viewer', format('%d file(s) will be deleted, because they do not exist on the other side.', [DelCount]) + LineEnding + LineEnding + 'Do you want to continue?',
      mtWarning, [mbYes, mbNo], 0, mbNo) <> mrYes Then exit;
  End;
  // OK -> Generieren der Jobs und Los gehts ;)
  For i := 0 To high(fStringgridData) Do Begin
    Case StringGrid1.Cells[ColDirection, i + 1] Of
      chr(IndexLeftToRight + ord('0')): LeftToRight := true;
      chr(IndexRightToLeft + ord('0')): LeftToRight := false;
    Else
      Continue;
    End;
    job := TJob.Create;
    If LeftToRight Then Begin
      job.Source := fLeftRootDirectory + fStringgridData[i].Left;
      job.Dest := fRightRootDirectory + fStringgridData[i].Right;
      // Gibt es die Datei auf beiden Seiten, dann behält die Zieldatei ihren Namen
      If fStringgridData[i].Right = '' Then job.Dest := fRightRootDirectory + fStringgridData[i].Left;
    End
    Else Begin
      job.Source := fRightRootDirectory + fStringgridData[i].Right;
      job.Dest := fLeftRootDirectory + fStringgridData[i].Left;
      If fStringgridData[i].Left = '' Then job.Dest := fLeftRootDirectory + fStringgridData[i].Right;
    End;
    (*
     * Die Entscheidung fällt anhand der Liste und nicht danach, ob die Datei gerade erreichbar ist. Sonst würde
     * z.B. ein abgebrochenes Netzlaufwerk dazu führen, dass die andere Seite gelöscht wird.
     *)
    If (LeftToRight And (fStringgridData[i].Left = '')) Or
      ((Not LeftToRight) And (fStringgridData[i].Right = '')) Then Begin
      // Der User will dass die Zieldatei gelöscht wird, weil die Quelldatei nicht existiert
      job.JobType := jtDelFile;
      job.Source := job.Dest;
      job.Dest := '';
      job.UseTrash := form1.UseTrashFor(job.Source);
    End
    Else Begin
      job.JobType := jtCopyFile;
      job.Answer := jaReplace; // Der User hat explizit gewünscht hier zu überschreiben -> nicht noch mal fragen
    End;
    form1.AddToJobQueue(job);
  End;
  close;
End;

Procedure TForm3.FormResize(Sender: TObject);
Var
  w: Integer;
Begin
  StringGrid1.Columns[ColLeftInfo].Width := Canvas.TextWidth('999.9GB, 2000-00-00 00:00') + 12;
  StringGrid1.Columns[ColRightInfo].Width := StringGrid1.Columns[ColLeftInfo].Width;
  StringGrid1.Columns[ColDirection].Width := 24;
  w := (StringGrid1.ClientWidth - 24 - 2 * StringGrid1.Columns[ColLeftInfo].Width - 24 {Scrollbar}) Div 2;
  StringGrid1.Columns[ColLeft].Width := max(100, w);
  StringGrid1.Columns[ColRight].Width := max(100, w);
End;

Procedure TForm3.FormShow(Sender: TObject);
Begin
  FormResize(Nil);
  FillGrid;
End;

Procedure TForm3.FillGrid;
Var
  i: Integer;
Begin
  StringGrid1.BeginUpdate;
  StringGrid1.ClearSelections; // Die alte Auswahl gehört zu ganz anderen Dateien
  StringGrid1.RowCount := length(fStringgridData) + 1;
  For i := 0 To high(fStringgridData) Do Begin
    StringGrid1.cells[ColLeft, i + 1] := fStringgridData[i].Left;
    StringGrid1.cells[ColLeftInfo, i + 1] := fStringgridData[i].LeftInfo;
    StringGrid1.cells[ColDirection, i + 1] := inttostr(fStringgridData[i].Direction);
    StringGrid1.cells[ColRightInfo, i + 1] := fStringgridData[i].RightInfo;
    StringGrid1.cells[ColRight, i + 1] := fStringgridData[i].Right;
  End;
  StringGrid1.EndUpdate(true);
  If StringGrid1.RowCount > 1 Then StringGrid1.Row := 1;
  UpdatePanelInfo;
End;

Procedure TForm3.MenuItem10Click(Sender: TObject);
Var
  i: integer;
Begin
  // Den Diff als .csv Speichern
  If SaveDialog1.Execute Then Begin
    // Indexe in "hübsch" umschreiben
    For i := 1 To StringGrid1.RowCount - 1 Do Begin
      Case StringGrid1.Cells[ColDirection, i] Of
        chr(IndexDoNothing + ord('0')): Begin
            StringGrid1.Cells[ColDirection, i] := 'ignore';
          End;
        chr(IndexLeftToRight + ord('0')): Begin
            StringGrid1.Cells[ColDirection, i] := '-->';
          End;
        chr(IndexRightToLeft + ord('0')): Begin
            StringGrid1.Cells[ColDirection, i] := '<--';
          End;
      End;
    End;
    Try
      StringGrid1.SaveToCSVFile(SaveDialog1.FileName, ';', true, true);
    Except
      On e: Exception Do
        ShowMessage('Error, unable to save: ' + e.Message);
    End;
    For i := 1 To StringGrid1.RowCount - 1 Do Begin
      Case StringGrid1.Cells[ColDirection, i] Of
        'ignore': Begin
            StringGrid1.Cells[ColDirection, i] := chr(IndexDoNothing + ord('0'));
          End;
        '-->': Begin
            StringGrid1.Cells[ColDirection, i] := chr(IndexLeftToRight + ord('0'));
          End;
        '<--': Begin
            StringGrid1.Cells[ColDirection, i] := chr(IndexRightToLeft + ord('0'));
          End;
      End;
    End;
  End;
End;

Procedure TForm3.MenuItem11Click(Sender: TObject);
Var
  i: Integer;
  s: String;
Begin
  // Reload
  i := StringGrid1.Selection.Top;
  s := LoadDirectories(fLeftRootDirectory, fRightRootDirectory);
  FillGrid;
  If StringGrid1.RowCount > 1 Then Begin
    i := EnsureRange(i, 1, StringGrid1.RowCount - 1);
    StringGrid1.Row := i;
    StringGrid1.Selection := rect(0, i, StringGrid1.ColCount - 1, i);
  End;
  If s <> '' Then ShowMessage(s);
End;

Procedure TForm3.StringGrid1DrawCell(Sender: TObject; aCol, aRow: Integer;
  aRect: TRect; aState: TGridDrawState);
Var
  Image: Integer;
Begin
  If (aCol = ColDirection) And (arow <> 0) And (aRow <= length(fStringgridData)) Then Begin
    StringGrid1.Canvas.Rectangle(aRect.Left - 1, aRect.Top - 1, aRect.Right, aRect.Bottom);
    Image := StrToIntDef(StringGrid1.Cells[aCol, aRow], IndexDoNothing);
    // Gibt es die Quelle nicht, dann wird das Ziel gelöscht
    If (Image = IndexLeftToRight) And (fStringgridData[aRow - 1].Left = '') Then Image := ImageIndexDelRight;
    If (Image = IndexRightToLeft) And (fStringgridData[aRow - 1].Right = '') Then Image := ImageIndexDelLeft;
    form1.AppIcons.Draw(StringGrid1.Canvas, arect.Left + 2, aRect.Top + 2, Image);
  End;
End;

Procedure TForm3.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Var
  r: TRect;
Begin
  // STRG + A = Alles Markieren
  If (ssCtrl In shift) And (key = ord('A')) Then Begin
    If StringGrid1.RowCount < 2 Then exit;
    r.top := 1; // Ohne die Überschrift
    r.Left := 0;
    r.Right := StringGrid1.ColCount - 1;
    r.Bottom := StringGrid1.RowCount - 1;
    StringGrid1.Selection := r;
    exit;
  End;
  // Reload
  If (ssCtrl In Shift) And (key = ord('R')) Then Begin
    MenuItem11Click(Nil);
    exit;
  End;
  If (ssCtrl In Shift) Or (ssAlt In Shift) Then exit;
  If key = ord('N') Then Begin
    IterThroughAllSelected(IntToStr(IndexDoNothing));
  End;
  If key = ord('R') Then Begin
    IterThroughAllSelected(IntToStr(IndexLeftToRight));
  End;
  If key = ord('L') Then Begin
    IterThroughAllSelected(IntToStr(IndexRightToLeft));
  End;
  If key = VK_ESCAPE Then Begin
    close;
    exit;
  End;
  UpdatePanelInfo;
End;

Procedure TForm3.StringGrid1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  c, r, i: Integer;
Begin
  // Das Kontextmenü gilt für die Zeile auf die geklickt wurde, außer sie gehört schon zu einer Auswahl
  If Button <> mbRight Then exit;
  StringGrid1.MouseToCell(X, Y, c, r);
  If (r < 1) Or (r >= StringGrid1.RowCount) Then exit;
  For i := 0 To StringGrid1.SelectedRangeCount - 1 Do Begin
    If (r >= StringGrid1.SelectedRange[i].Top) And (r <= StringGrid1.SelectedRange[i].Bottom) Then exit;
  End;
  StringGrid1.ClearSelections;
  StringGrid1.Row := r;
End;

Procedure TForm3.MenuItem1Click(Sender: TObject);
Var
  key: Word;
Begin
  // Copy ->
  key := Ord('R');
  StringGrid1KeyDown(Nil, key, []);
End;

Procedure TForm3.MenuItem2Click(Sender: TObject);
Var
  key: Word;
Begin
  // Copy <-
  key := Ord('L');
  StringGrid1KeyDown(Nil, key, []);
End;

Procedure TForm3.MenuItem3Click(Sender: TObject);
Var
  key: Word;
Begin
  // Do Nothing
  key := Ord('N');
  StringGrid1KeyDown(Nil, key, []);
End;

Procedure TForm3.MenuItem4Click(Sender: TObject);
Begin
  // Del Left
  DelSelected(true);
End;

Procedure TForm3.MenuItem5Click(Sender: TObject);
Begin
  // Del Right
  DelSelected(false);
End;

(*
 * Löscht alle Angewählten Dateien auf einer der beiden Seiten
 *)

Procedure TForm3.DelSelected(LeftSide: Boolean);
Var
  Rows: Array Of Boolean; // Die Bereiche können sich überlappen
  i, j, k, cnt: Integer;
  sel: TGridRect;
  fn, What, Msg, Errors: String;
  UseTrash, ok: Boolean;
Begin
  // 1. Welche Dateien sind betroffen
  Rows := Nil;
  setlength(Rows, length(fStringgridData));
  For i := 0 To high(Rows) Do
    Rows[i] := false;
  cnt := 0;
  What := '';
  For i := 0 To StringGrid1.SelectedRangeCount - 1 Do Begin
    sel := StringGrid1.SelectedRange[i];
    For j := max(1, sel.Top) To min(sel.Bottom, length(Rows)) Do Begin
      fn := fStringgridData[j - 1].Right;
      If LeftSide Then fn := fStringgridData[j - 1].Left;
      If (fn <> '') And (Not Rows[j - 1]) Then Begin
        Rows[j - 1] := true;
        inc(cnt);
        What := '"' + fn + '"';
      End;
    End;
  End;
  If cnt = 0 Then exit;
  // 2. Rückfrage
  If cnt > 1 Then What := format('%d files', [cnt]);
  Msg := fRightRootDirectory;
  If LeftSide Then Msg := fLeftRootDirectory;
  UseTrash := form1.UseTrashFor(Msg);
  If UseTrash Then Begin
    Msg := 'Move ' + What + ' to the recycle bin?' + LineEnding + LineEnding + 'Directory: ' + Msg;
  End
  Else Begin
    Msg := 'Permanently delete ' + What + '?' + LineEnding + LineEnding + 'Directory: ' + Msg;
  End;
  If MessageDlg('Delete', Msg, mtConfirmation, [mbYes, mbNo], 0, mbNo) <> mrYes Then exit;
  // 3. Löschen, von unten nach oben, da dabei auch Zeilen verschwinden können
  Errors := '';
  For j := high(Rows) Downto 0 Do Begin
    If Not Rows[j] Then Continue;
    fn := fRightRootDirectory + fStringgridData[j].Right;
    If LeftSide Then fn := fLeftRootDirectory + fStringgridData[j].Left;
    If UseTrash Then Begin
      ok := MoveToTrash(fn, Msg);
    End
    Else Begin
      ok := DeleteFileUTF8(fn);
    End;
    If Not ok Then Begin
      Errors := Errors + LineEnding + fn;
      Continue;
    End;
    fStringgridData[j].Direction := StrToIntDef(StringGrid1.Cells[ColDirection, j + 1], IndexDoNothing);
    If LeftSide Then Begin
      fStringgridData[j].Left := '';
      fStringgridData[j].LeftInfo := '';
      fStringgridData[j].Direction := IndexRightToLeft;
    End
    Else Begin
      fStringgridData[j].Right := '';
      fStringgridData[j].RightInfo := '';
      fStringgridData[j].Direction := IndexLeftToRight;
    End;
    If (fStringgridData[j].Left = '') And (fStringgridData[j].Right = '') Then Begin
      // Die Datei gibt es auf keiner Seite mehr -> Die Zeile kann Weg
      StringGrid1.DeleteRow(j + 1);
      For k := j To high(fStringgridData) - 1 Do Begin
        fStringgridData[k] := fStringgridData[k + 1];
      End;
      setlength(fStringgridData, high(fStringgridData));
    End
    Else Begin
      // Die Datei gibt es auf der anderen Seite noch -> die Zeile bleibt da
      StringGrid1.Cells[ColLeft, j + 1] := fStringgridData[j].Left;
      StringGrid1.Cells[ColLeftInfo, j + 1] := fStringgridData[j].LeftInfo;
      StringGrid1.Cells[ColDirection, j + 1] := inttostr(fStringgridData[j].Direction);
      StringGrid1.Cells[ColRightInfo, j + 1] := fStringgridData[j].RightInfo;
      StringGrid1.Cells[ColRight, j + 1] := fStringgridData[j].Right;
    End;
  End;
  StringGrid1.ClearSelections;
  UpdatePanelInfo;
  If Errors <> '' Then ShowMessage('Error, unable to delete:' + Errors);
End;

Procedure TForm3.MenuItem7Click(Sender: TObject);
Begin
  // Openleft Folder
  OpenFolder(true);
End;

Procedure TForm3.MenuItem9Click(Sender: TObject);
Begin
  // Open Right Folder
  OpenFolder(false);
End;

Procedure TForm3.OpenFolder(LeftSide: Boolean);
Var
  i: Integer;
  folder, filename: String;
Begin
  i := StringGrid1.Selection.Top - 1; // Zeile 0 ist die Überschrift
  If (i < 0) Or (i > high(fStringgridData)) Then exit;
  If LeftSide Then Begin
    folder := fLeftRootDirectory;
    filename := fStringgridData[i].Left;
  End
  Else Begin
    folder := fRightRootDirectory;
    filename := fStringgridData[i].Right;
  End;
  // Gibt es die Datei auf dieser Seite nicht, dann den Ordner in dem sie liegen würde
  If filename = '' Then filename := fStringgridData[i].Left + fStringgridData[i].Right;
  If DirectoryExistsUTF8(ExtractFileDir(folder + filename)) Then folder := ExtractFileDir(folder + filename);
  OpenDocument(folder);
End;

Procedure TForm3.UpdatePanelInfo;
Var
  i: integer;
  ltor, rtol, dels: integer;
Begin
  ltor := 0;
  rtol := 0;
  dels := 0;
  For i := 0 To min(high(fStringgridData), StringGrid1.RowCount - 2) Do Begin
    Case StringGrid1.Cells[ColDirection, i + 1] Of
      chr(IndexRightToLeft + ord('0')): If fStringgridData[i].Right = '' Then inc(dels)
        Else inc(rtol);
      chr(IndexLeftToRight + ord('0')): If fStringgridData[i].Left = '' Then inc(dels)
        Else inc(ltor);
    End;
  End;
  StatusBar1.Panels[0].Text := format('%d files ->, %d files <-, %d files to delete', [ltor, rtol, dels]);
End;

Procedure TForm3.IterThroughAllSelected(aDirection: String);
Var
  j, i: Integer;
  sel: TGridRect;
Begin
  For i := 0 To StringGrid1.SelectedRangeCount - 1 Do Begin
    sel := StringGrid1.SelectedRange[i];
    For j := max(1, sel.Top) To min(sel.Bottom, StringGrid1.RowCount - 1) Do Begin
      StringGrid1.Cells[ColDirection, j] := aDirection;
    End;
  End;
End;

Function TForm3.LoadDirectories(LeftDir, RightDir: String): String;
Var
  StringGridRowCount: Integer;

  Function FileInfo(Const aFile: TccFile): String;
  Begin
    result := FileSizeToString(aFile.FileSize);
    If aFile.FileTime > 0 Then result := result + ', ' + FormatDateTime('YYYY-MM-DD HH:NN', aFile.FileTime);
  End;

  Procedure Add(aLeft, ARight: PccFile; aDir: Integer);
  Begin
    fStringgridData[StringGridRowCount].Left := '';
    fStringgridData[StringGridRowCount].LeftInfo := '';
    fStringgridData[StringGridRowCount].Right := '';
    fStringgridData[StringGridRowCount].RightInfo := '';
    If assigned(aLeft) Then Begin
      fStringgridData[StringGridRowCount].Left := aLeft^.FileName;
      fStringgridData[StringGridRowCount].LeftInfo := FileInfo(aLeft^);
    End;
    If assigned(ARight) Then Begin
      fStringgridData[StringGridRowCount].Right := ARight^.FileName;
      fStringgridData[StringGridRowCount].RightInfo := FileInfo(ARight^);
    End;
    fStringgridData[StringGridRowCount].Direction := aDir;
    inc(StringGridRowCount);
    If StringGridRowCount >= high(fStringgridData) Then Begin
      SetLength(fStringgridData, length(fStringgridData) + 1024);
    End;
  End;

Var
  LeftFiles, RightFiles: TFilecontainer;
  i, j: integer;
  UseLeft: Boolean;
Begin
  (*
   * Der Unten stehende Code ansich ist eigentlich recht schnell,
   * das Problem ist aber, dass wenn man in die Listview richtig viele Elemente rein
   * lädt, dann dauert das Showmodal ewig zum Anzeigen :-\
   *)
  result := '';
  If (LeftDir = '') Or (RightDir = '') Then Begin
    result := 'Error, please open a directory on both sides.';
    exit;
  End;
  If IsSameFile(LeftDir, RightDir) Then Begin
    result := 'Error, same path on both sides.';
    exit;
  End;
  If Not DirectoryExistsUTF8(LeftDir) Then Begin
    result := 'Error, left directory does not exist.';
    exit;
  End;
  If Not DirectoryExistsUTF8(RightDir) Then Begin
    result := 'Error, right directory does not exist.';
    exit;
  End;
  If IsInsideDir(LeftDir, RightDir) Or IsInsideDir(RightDir, LeftDir) Then Begin
    result := 'Error, one of the directories is located inside the other one.';
    exit;
  End;
  StringGridRowCount := 0;
  SetLength(fStringgridData, 1024);
  StringGrid1.Columns[ColLeft].Title.Caption := ExcludeTrailingPathDelimiter(LeftDir);
  StringGrid1.Columns[ColRight].Title.Caption := ExcludeTrailingPathDelimiter(RightDir);
  LeftDir := IncludeTrailingPathDelimiter(LeftDir);
  RightDir := IncludeTrailingPathDelimiter(RightDir);
  fLeftRootDirectory := LeftDir;
  fRightRootDirectory := RightDir;
  // Zusammen suchen der Dateien
  LeftFiles.Files := Nil;
  SetLength(LeftFiles.Files, 1024);
  LeftFiles.FilesPtr := 0;
  scan(LeftFiles, fLeftRootDirectory, fLeftRootDirectory);
  setlength(LeftFiles.Files, LeftFiles.FilesPtr);
  RightFiles.Files := Nil;
  SetLength(RightFiles.Files, 1024);
  RightFiles.FilesPtr := 0;
  scan(RightFiles, fRightRootDirectory, fRightRootDirectory);
  setlength(RightFiles.Files, RightFiles.FilesPtr);
  // Scan findet zwar alles aber "unordentlich" ohne Sortierung geht das nicht..
  Quick(LeftFiles.Files, 0, high(LeftFiles.Files));
  Quick(RightFiles.Files, 0, high(RightFiles.Files));
  // Nun da wir alles haben kann Verglichen werden
  i := 0;
  j := 0;
  While (i <= high(LeftFiles.Files)) And (j <= high(RightFiles.Files)) Do Begin
    If LeftFiles.Files[i].Key = RightFiles.Files[j].Key Then Begin
      If LeftFiles.Files[i].FileSize <> RightFiles.Files[j].FileSize Then Begin
        // Die Datei existiert auf beiden Seiten hat aber unterschiedliche "Größen"
        // Die Bevorzugte Kopierrichtung ist Neuer überlebt (FAT speichert nur auf 2s genau), bei gleichem Datum Größer überlebt.
        If abs(LeftFiles.Files[i].FileTime - RightFiles.Files[j].FileTime) > 2.5 / SecsPerDay Then Begin
          UseLeft := LeftFiles.Files[i].FileTime > RightFiles.Files[j].FileTime;
        End
        Else Begin
          UseLeft := LeftFiles.Files[i].FileSize > RightFiles.Files[j].FileSize;
        End;
        If UseLeft Then Begin
          Add(@LeftFiles.Files[i], @RightFiles.Files[j], IndexLeftToRight);
        End
        Else Begin
          Add(@LeftFiles.Files[i], @RightFiles.Files[j], IndexRightToLeft);
        End;
      End;
      inc(i);
      inc(j);
    End
    Else Begin
      // Das Alpha Numerisch "Kleinere" wird behandelt und weiter gezählt
      If CompareStr(LeftFiles.Files[i].Key, RightFiles.Files[j].Key) < 0 Then Begin
        Add(@LeftFiles.Files[i], Nil, IndexLeftToRight);
        inc(i);
      End
      Else Begin
        Add(Nil, @RightFiles.Files[j], IndexRightToLeft);
        inc(j);
      End;
    End;
  End;
  // Liste der neu Hinzu gekommen Dateien
  While i <= High(LeftFiles.Files) Do Begin
    Add(@LeftFiles.Files[i], Nil, IndexLeftToRight);
    inc(i);
  End;
  // Liste der Gelöschten Dateien
  While j <= High(RightFiles.Files) Do Begin
    Add(Nil, @RightFiles.Files[j], IndexRightToLeft);
    inc(j);
  End;
  SetLength(fStringgridData, StringGridRowCount);
  SetLength(RightFiles.Files, 0);
  SetLength(LeftFiles.Files, 0);
  If StringGridRowCount = 0 Then Begin
    result := 'Folders are equal.';
  End;
End;

End.

