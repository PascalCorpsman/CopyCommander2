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
Unit Unit5;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ucopycommander;

Type

  { TForm5 }

  TForm5 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    CheckBox1: TCheckBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private

  public
    Answer: TJobAnswers; // Wird der Dialog einfach geschlossen, dann ist das jaSkip
    CancelAll: Boolean; // True, der User will alle Jobs abbrechen
    Procedure InitWith(Const Job: TJob);
  End;

Var
  Form5: TForm5;

Implementation

{$R *.lfm}

Uses LazFileUtils, FileCtrl;

{ TForm5 }

Procedure TForm5.FormCreate(Sender: TObject);
Begin
  caption := 'Question';
End;

Procedure TForm5.InitWith(Const Job: TJob);

  Function FileInfo(Size, OtherSize: Int64; Age, OtherAge: TDateTime): String;
  Begin
    result := FileSizeToString(Size);
    If Size > OtherSize Then result := result + ' (larger)';
    If Age > 0 Then Begin
      result := result + ', ' + FormatDateTime('YYYY-MM-DD HH:NN:SS', Age);
      If (OtherAge > 0) And (Age > OtherAge) Then result := result + ' (newer)';
    End;
  End;

Var
  SourceSize, DestSize: Int64;
  SourceAge, DestAge: TDateTime;
Begin
  ModalResult := mrNone;
  CheckBox1.Checked := false;
  Answer := jaSkip;
  CancelAll := false;
  ActiveControl := Button2;
  SourceSize := GetFileSize(Job.Source);
  DestSize := GetFileSize(Job.Dest);
  SourceAge := GetFileDate(Job.Source);
  DestAge := GetFileDate(Job.Dest);
  Label1.Caption := '"' + ExtractFileName(Job.Dest) + '" already exists in the target folder.';
  Label2.Caption := 'Replace: ' + MinimizeName(Job.Dest, Label2.Canvas, ClientWidth - 100);
  Label2.Hint := Job.Dest;
  Label3.Caption := FileInfo(DestSize, SourceSize, DestAge, SourceAge);
  Label4.Caption := 'With: ' + MinimizeName(Job.Source, Label4.Canvas, ClientWidth - 100);
  Label4.Hint := Job.Source;
  Label5.Caption := FileInfo(SourceSize, DestSize, SourceAge, DestAge);
End;

Procedure TForm5.Button1Click(Sender: TObject);
Begin
  // replace
  answer := jaReplace;
  close;
End;

Procedure TForm5.Button2Click(Sender: TObject);
Begin
  // Skip File
  answer := jaSkip;
  close;
End;

Procedure TForm5.Button3Click(Sender: TObject);
Begin
  // Cancel all
  CancelAll := true;
  close;
End;

End.

