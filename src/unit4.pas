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
Unit Unit4;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Menus,
  ucopycommander;

Type

  { TForm4 }

  TForm4 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    ListBox1: TListBox;
    MenuItem1: TMenuItem;
    PopupMenu1: TPopupMenu;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
  private
    Procedure Clear;
    Procedure Retry(All: Boolean);
  public
    Procedure AddErrorJob(EJ: TErrorJob);

  End;

Var
  Form4: TForm4;

Implementation

{$R *.lfm}

Uses Unit1, math;

{ TForm4 }

Procedure TForm4.Button1Click(Sender: TObject);
Begin
  Clear;
  Close;
End;

Procedure TForm4.FormCreate(Sender: TObject);
Begin
  caption := 'Errorlog';
End;

Procedure TForm4.FormDestroy(Sender: TObject);
Begin
  Clear;
End;

Procedure TForm4.Button2Click(Sender: TObject);
Begin
  Retry(true);
  Close;
End;

Procedure TForm4.MenuItem1Click(Sender: TObject);
Begin
  Retry(false);
End;

(*
 * Trägt alle bzw. nur die Angewählten Jobs noch mal in die Warteschlange ein
 *)

Procedure TForm4.Retry(All: Boolean);
Var
  i: Integer;
Begin
  i := 0;
  While i < ListBox1.Items.Count Do Begin
    If All Or ListBox1.Selected[i] Then Begin
      form1.AddToJobQueue(TJob(ListBox1.Items.Objects[i]));
      ListBox1.Items.Delete(i);
    End
    Else Begin
      inc(i);
    End;
  End;
End;

Procedure TForm4.Clear;
Var
  i: Integer;
Begin
  // Alle Fehler Jobs Frei geben
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    ListBox1.Items.Objects[i].Free;
  End;
  ListBox1.Clear;
End;

Procedure TForm4.AddErrorJob(EJ: TErrorJob);
Begin
  ListBox1.AddItem(ej.ErrorMessage.TrimRight(['.']) + ': ' + ej.Job.Source, ej.Job);
  // Lange Pfade soll man auch bis zum Ende lesen können
  ListBox1.ScrollWidth := max(ListBox1.ScrollWidth, Canvas.TextWidth(ListBox1.Items[ListBox1.Items.Count - 1]) + 16);
  If Visible Then Begin
    BringToFront;
  End
  Else Begin
    Show;
  End;
End;

End.

