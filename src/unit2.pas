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
Unit Unit2;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  ComCtrls, TAGraph, TASeries, ucopycommander;

Type

  { TForm2 }

  TForm2 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Chart1: TChart;
    Chart1LineSeries1: TLineSeries;
    Chart1LineSeries2: TLineSeries;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Panel1: TPanel;
    Panel2: TPanel;
    ProgressBar1: TProgressBar;
    ProgressBar2: TProgressBar;
    Splitter1: TSplitter;
    StatusBar1: TStatusBar;
    TreeView1: TTreeView;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Chart1AxisList0MarkToText(Var AText: String; AMark: Double);
    Procedure Chart1AxisList1MarkToText(Var AText: String; AMark: Double);
    Procedure FormClose(Sender: TObject; Var CloseAction: TCloseAction);
    Procedure FormCreate(Sender: TObject);
  private
    fTPBufferSum: QWord;
    fTPBuffer: Array[0..9] Of QWord;
    fTPBuffer_ptr: integer;
    fTPBufferCount: integer; // Anzahl der gültigen Werte in fTPBuffer
    Procedure ClearTPBuffer;
  public
    ShortInfo: String; // Zusammenfassung von AddNewData für das Hauptfenster
    Procedure AddNewData(Const Statistic: TTransfereStatistic);
  End;

Var
  Form2: TForm2;

Implementation

{$R *.lfm}

Uses unit1, math;

{ TForm2 }

Procedure TForm2.FormCreate(Sender: TObject);
Begin
  ProgressBar1.Position := 0;
  Label2.caption := '';
  label4.caption := '';
  Panel1.Caption := '';
  Panel2.Caption := '';
  TreeView1.Align := alClient;
  caption := 'Job Progress';
  ShortInfo := '';
  Chart1LineSeries1.SeriesColor := clGreen;
  Chart1LineSeries2.SeriesColor := $00C000;
  ClearTPBuffer;
  Splitter1.MinSize := Panel1.Height;
End;

Procedure TForm2.ClearTPBuffer;
Var
  i: Integer;
Begin
  For i := 0 To high(fTPBuffer) Do Begin
    fTPBuffer[i] := 0;
  End;
  fTPBuffer_ptr := 0;
  fTPBufferSum := 0;
  fTPBufferCount := 0;
End;

Procedure TForm2.AddNewData(Const Statistic: TTransfereStatistic);
Var
  TimeInmS, AvgPerS: Int64;
  totalpercent: UInt64;
Begin
  Chart1LineSeries1.Add(Statistic.TransferedBytesInLast1000ms);

  // Tiefpass über die letzten 10s, die Zeit in der nichts zu tun war zählt nicht mit. Sonst ist die Restzeit am Anfang viel zu groß
  If Statistic.TotalJobBytes = 0 Then ClearTPBuffer;
  fTPBufferCount := min(fTPBufferCount + 1, length(fTPBuffer));
  fTPBufferSum := fTPBufferSum + Statistic.TransferedBytesInLast1000ms - fTPBuffer[fTPBuffer_ptr];
  fTPBuffer[fTPBuffer_ptr] := Statistic.TransferedBytesInLast1000ms;
  fTPBuffer_ptr := (fTPBuffer_ptr + 9) Mod length(fTPBuffer);
  Chart1LineSeries2.Add(fTPBufferSum / fTPBufferCount);
  AvgPerS := fTPBufferSum Div fTPBufferCount;
  TimeInmS := 0;
  If AvgPerS <> 0 Then Begin
    TimeInmS := 1000; // Force Calculations to be done in uint64
    TimeInmS := (Statistic.BytesToCopyToFinishJobs * TimeInmS) Div AvgPerS;
  End;
  TimeInmS := TimeInmS - (TimeInmS Mod 1000); // die ms 0en das macht so eigentlich keinen Sinn.
  Label4.Caption := 'Average: ' + FileSizeToString(AvgPerS) + '/s, current: ' + FileSizeToString(Statistic.TransferedBytesInLast1000ms) + '/s';
  label5.caption := 'Progress: ' + FileSizeToString(Statistic.BytesToCopyToFinishJobs) + ' to copy, will take approx.: ' + PrettyTime(TimeInmS);
  // max 100 Datenpunkte
  If Chart1Lineseries1.Count > 100 Then Begin
    Chart1Lineseries1.Delete(0);
    Chart1Lineseries2.Delete(0);
  End;
  If Statistic.TotalJobBytes <> 0 Then Begin
    totalpercent := 100; // Force Calculations to be done in uint64
    totalpercent := (Statistic.BytesCopiedInJobs * totalpercent) Div Statistic.TotalJobBytes;
    ProgressBar2.Position := totalpercent;
  End
  Else Begin
    ProgressBar2.Position := 0;
  End;
  StatusBar1.Panels[0].Text := format('Pending jobs (subjobs): %d (%d)', [Statistic.JobsToDo, Statistic.SubJobsTodo]);
  ShortInfo := format('%d job(s), %s left', [Statistic.JobsToDo + Statistic.SubJobsTodo, FileSizeToString(Statistic.BytesToCopyToFinishJobs)]);
  If AvgPerS <> 0 Then ShortInfo := ShortInfo + ', ' + FileSizeToString(AvgPerS) + '/s, ' + PrettyTime(TimeInmS);
End;

Procedure TForm2.Button3Click(Sender: TObject);
Begin
  form1.fWorkThread.JobPause := Not form1.fWorkThread.JobPause;
  If form1.fWorkThread.JobPause Then Begin
    Button3.Caption := 'Continue';
  End
  Else Begin
    Button3.Caption := 'Pause';
  End;
End;

Procedure TForm2.Button2Click(Sender: TObject);
Begin
  form1.fWorkThread.CancelAllJobs;
  ProgressBar1.Position := 0;
End;

Procedure TForm2.Button1Click(Sender: TObject);
Var
  Jobs: Array Of TJob;
  i, j: Integer;
Begin
  // Delete Job
  // CancelJob entfernt die Einträge aus dem Treeview, deswegen erst alle einsammeln
  Jobs := Nil;
  For i := 0 To TreeView1.Items.Count - 1 Do Begin
    If TreeView1.Items[i].Selected Or TreeView1.Items[i].MultiSelected Then Begin
      setlength(Jobs, high(Jobs) + 2);
      Jobs[high(Jobs)] := TJob(TreeView1.Items[i].Data);
    End;
  End;
  For i := 0 To high(Jobs) Do Begin
    // Mit einem Verzeichnis verschwinden auch dessen Unterjobs -> Nur was noch in der Liste steht ist noch gültig
    For j := 0 To TreeView1.Items.Count - 1 Do Begin
      If TJob(TreeView1.Items[j].Data) = Jobs[i] Then Begin
        form1.fWorkThread.CancelJob(Jobs[i]);
        break;
      End;
    End;
  End;
End;

Procedure TForm2.Chart1AxisList0MarkToText(Var AText: String; AMark: Double);
Begin
  AText := FileSizeToString(trunc(AMark));
End;

Procedure TForm2.Chart1AxisList1MarkToText(Var AText: String; AMark: Double);
Var
  x: integer;
Begin
  // TODO: evtl könnte man hier die "Komma" werte die ganz am Anfang entstehen noch auf '' setzen
  x := Chart1LineSeries1.count - trunc(aMark - Chart1LineSeries1.XValue[0]);
  atext := inttostr(-x);
End;

Procedure TForm2.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Begin
  Form2.CheckBox1.Checked := false;
End;

End.

