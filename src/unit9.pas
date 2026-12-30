Unit Unit9;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  ExtCtrls;

Type

  { TForm9 }

  TForm9 = Class(TForm)
    Button1: TButton;
    Label1: TLabel;
    ProgressBar1: TProgressBar;
    Timer1: TTimer;
    Procedure Button1Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    Procedure UpdateInfo;
  public
    Procedure Start;
    Procedure Stop;
  End;

Var
  Form9: TForm9;

Implementation

{$R *.lfm}

{ TForm9 }

Procedure TForm9.FormCreate(Sender: TObject);
Begin
  caption := 'Shutdown';
End;

Procedure TForm9.Button1Click(Sender: TObject);
Begin
  Stop;
End;

Procedure TForm9.UpdateInfo;
Begin
  Label1.Caption := format('All jobs are finished, the computer will shut down in %d seconds.', [ProgressBar1.Max - ProgressBar1.Position]);
End;

Procedure TForm9.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  // Schließen über das X ist auch ein Abbruch
  Timer1.Enabled := false;
End;

Procedure TForm9.Timer1Timer(Sender: TObject);
Begin
  ProgressBar1.Position := ProgressBar1.Position + 1;
  UpdateInfo;
  If ProgressBar1.Position = ProgressBar1.Max Then Begin
    Timer1.Enabled := false;
    ModalResult := mrOK;
  End;
End;

Procedure TForm9.Start;
Begin
  ProgressBar1.Max := 15;
  ProgressBar1.Position := 0;
  UpdateInfo;
  Timer1.Interval := 1000;
  Timer1.Enabled := true;
End;

Procedure TForm9.Stop;
Begin
  Timer1.Enabled := false;
  ModalResult := mrCancel;
End;

End.

