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
Unit urestapi;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils;

(*
 * Prüft die ParamStr und startet ggf die Rest-API
 *)
Procedure CheckAndMaybeEnableRestAPI;

(*
 * Gibt die Rest-API wieder frei (onClose)
 *)
Procedure FreeRestAPI;

Implementation

Uses Dialogs, LazFileUtils, unit1
  , lCommon
  , urest
  , uJSON
  , ucopycommander
  ;

Type

  (*
   * TRestServer benötigt für alle seine Callbacks Classen Methoden, also hier die Dummy Klasse die das bereit stellt ;)
   *)

  { TRestAPIDummy }

  TRestAPIDummy = Class
  private
    fServer: TRestServer;
    Function TextNode(aName, aText: String): TJSONObj;
    (*
     * Alle Get Methoden
     *)
    Function GetStatus(Sender: TObject; Const aPath: String; Const HTTPHeader: tstrings): TJSONobj;
    Function GetViewList(Sender: TObject; Const aPath: String; Const HTTPHeader: tstrings): TJSONobj;
    (*
     * Alle Post Methoden
     *)
    Function Setdir(Sender: TObject; Const aPath: String; Const aContent: TJSONObj): TPostResult;
    Function Shutdown(Sender: TObject; Const aPath: String; Const aContent: TJSONObj): TPostResult;
    Function Job(Sender: TObject; Const aPath: String; Const aContent: TJSONObj): TPostResult;
  public
    Constructor Create; virtual;
    Destructor Destroy; override;
    Function InitRestAPI(Port: Integer; Const BindAddress: String; ZombieMode: Boolean): Boolean;
  End;

Var
  RestAPIDummy: TRestAPIDummy = Nil;

Procedure CheckAndMaybeEnableRestAPI;
Const
  RestBindOption = '-restbind=';
Var
  i: Integer;
  EnableRest: Boolean;
  EnableZombieMode: Boolean;
  RestPort: Integer;
  RestBindAddress: String;
Begin
  RestPort := 8080;
  RestBindAddress := '127.0.0.1';
  EnableRest := false;
  EnableZombieMode := false;
  For i := 1 To ParamCount Do Begin
    If lowercase(ParamStr(i)) = '-enablerest' Then EnableRest := true;
    If lowercase(ParamStr(i)) = '-restzombiemode' Then EnableZombieMode := true;
    If pos('-restport=', lowercase(ParamStr(i))) = 1 Then Begin
      RestPort := strtointdef(copy(ParamStr(i), pos('=', ParamStr(i)) + 1, length(ParamStr(i))), 8080);
    End;
    If lowercase(ParamStr(i)) = '-restbind' Then
      RestBindAddress := ''
    Else If pos(RestBindOption, lowercase(ParamStr(i))) = 1 Then
      RestBindAddress := Trim(Copy(ParamStr(i), Length(RestBindOption) + 1, MaxInt));
  End;
  If EnableRest Then Begin
    // lNet may otherwise turn an unresolvable address into a wildcard bind.
    If NetAddrToStr(StrToNetAddr(RestBindAddress)) <> RestBindAddress Then Begin
      ShowMessage('Error: -restbind requires an IPv4 address. The REST API was not started.');
      Exit;
    End;
    RestAPIDummy := TRestAPIDummy.create;
    If Not RestAPIDummy.InitRestAPI(RestPort, RestBindAddress, EnableZombieMode) Then Begin
      FreeRestAPI;
      ShowMessage(Format('Error: Unable to start the REST API on %s (port %d).', [RestBindAddress, RestPort]));
    End;
  End;
End;

Procedure FreeRestAPI;
Begin
  If assigned(RestAPIDummy) Then RestAPIDummy.free;
  RestAPIDummy := Nil;
End;

{ TRestAPIDummy }

Constructor TRestAPIDummy.Create;
Begin
  Inherited Create;
  fServer := TRestServer.Create(form1.LTCPComponent1);
End;

Destructor TRestAPIDummy.Destroy;
Begin
  fServer.free;
  fServer := Nil;
End;

Function TRestAPIDummy.InitRestAPI(Port: Integer; Const BindAddress: String; ZombieMode: Boolean): Boolean;
Begin
  fServer.RegisterGetHandler('/api/status', @GetStatus);
  fServer.RegisterGetHandler('/api/view/list', @GetViewList);
  fServer.RegisterPostHandler('/api/job', @Job);
  fServer.RegisterPostHandler('/api/shutdown', @Shutdown);

  If ZombieMode Then Begin
    fServer.RegisterPostHandler('/api/zombie/setdir', @Setdir);
  End;
  Result := fServer.Listen(Port, BindAddress);
End;

Function TRestAPIDummy.TextNode(aName, aText: String): TJSONObj;
Begin
  result := TJSONNode.Create;
  TJSONNode(result).AddObj(TJSONValue.Create(aName, atext, true));
End;

Function TRestAPIDummy.GetStatus(Sender: TObject; Const aPath: String;
  Const HTTPHeader: tstrings): TJSONobj;
Var
  jn: TJSONNode;
  iqc: integer;
  busy: Boolean;
Begin
  iqc := form1.PendingJobs;
  busy := Not form1.AllJobsDone;
  jn := TJSONNode.Create;
  jn.AddObj(TJSONValue.Create('State', specialize ifthen < String > (Busy, '1', '0'), false));
  jn.AddObj(TJSONValue.Create('JobQueueCount', inttostr(iqc), false));
  jn.AddObj(TJSONValue.Create('LeftDir', form1.fLeftView.aDirectory, true));
  jn.AddObj(TJSONValue.Create('RightDir', form1.fRightView.aDirectory, true));
  result := jn;
End;

Function TRestAPIDummy.GetViewList(Sender: TObject; Const aPath: String;
  Const HTTPHeader: tstrings): TJSONobj;
Var
  files, folders: TJSONArray;
  jn: TJSONNode;
  params: TUriParameters;
  view, s: String;
  aView: TView;
  i: Integer;
Begin
  // Parameter Auswerten
  view := 'left';
  params := Nil;
  s := HTTPHeader[0];
  If pos('?', s) <> 0 Then Begin
    s := copy(s, pos('?', s) + 1, length(s));
    If pos(' ', s) <> 0 Then Begin
      s := copy(s, 1, pos(' ', s) - 1);
    End;
    params := ParseQueryParams(s);
    If (high(params) >= 0) And (lowercase(params[0].Name) = 'view') Then
      view := params[0].Value;
  End;
  view := lowercase(view);
  Case view Of
    'left': Begin
        aView := Form1.fLeftView;
      End;
    'right': Begin
        aView := Form1.fRightView;
      End;
  Else Begin
      // Fehler
      result := TextNode('msg', 'Error: invalid view');
      exit;
    End;
  End;
  jn := TJSONNode.Create;
  jn.AddObj(TJSONValue.Create('dir', aView.aDirectory, true));
  files := TJSONArray.Create;
  folders := TJSONArray.Create;
  jn.AddObj(TJSONNodeObj.Create('folders', folders));
  jn.AddObj(TJSONNodeObj.Create('files', files));
  result := jn;
  For i := 0 To high(aView.Files) Do Begin
    If aView.Files[i].IsDir Then Begin
      folders.AddObj(TJSONTerminal.Create(aView.Files[i].Name));
    End
    Else Begin
      files.AddObj(TJSONTerminal.Create(aView.Files[i].Name));
    End;
  End;
End;

Function TRestAPIDummy.Setdir(Sender: TObject; Const aPath: String;
  Const aContent: TJSONObj): TPostResult;
Var
  jv, jd: TJSONValue;
  view, dir: String;
Begin
  result.HTTPCode := 422;
  result.Content := Nil;
  Try
    view := 'left';
    jv := aContent.FindPath('view') As TJSONValue;
    If assigned(jv) Then Begin
      view := trim(jv.Value);
    End;
    jd := aContent.FindPath('dir') As TJSONValue;
    If Not assigned(jd) Then Raise exception.create('dir not set.');
    dir := jd.Value;
    If Not DirectoryExists(dir) Then Raise exception.create('dir does not exist.');
    Case lowercase(view) Of
      'left': form1.LoadDir(dir, form1.fLeftView);
      'right': form1.LoadDir(dir, form1.fRightView);
    Else Begin
        Raise exception.create('Error: invalid view');
      End;
    End;
    result.HTTPCode := 204;
    // Kein Content notwendig ;)
  Except
    On av: Exception Do Begin
      result.Content := TextNode('msg', av.Message);
    End;
  End;
End;

Function TRestAPIDummy.Shutdown(Sender: TObject; Const aPath: String;
  Const aContent: TJSONObj): TPostResult;
Var
  jv: TJSONValue;
  SkipJobs: Boolean;
Begin
  SkipJobs := false;
  result.HTTPCode := 400;
  result.Content := Nil;
  If assigned(aContent) Then Begin
    Try
      jv := aContent.FindPath('skipJobs') As TJSONValue;
      If assigned(jv) Then Begin
        SkipJobs := lowercase(trim(jv.Value)) = 'true';
      End;
    Except
      // Ohne Content löst der Server eine Exception aus und beantwortet danach gar nichts mehr
      result.Content := TextNode('msg', 'Error: invalid value for skipJobs');
      exit;
    End;
  End;
  If (Not SkipJobs) And (Not form1.AllJobsDone) Then Begin
    result.HTTPCode := 403;
    result.Content := TextNode('status', 'pending jobs, no permission to skip jobs.');
    exit;
  End
  Else Begin
    result.HTTPCode := 200;
    result.Content := TextNode('status', 'ok');
  End;
  // Set Flag "Shutdown"
  Form1.fShutdownbyRestRequest := true;
End;

Function TRestAPIDummy.Job(Sender: TObject; Const aPath: String;
  Const aContent: TJSONObj): TPostResult;

  Function GetValue(Const aName: String): String;
  Var
    jo: TJSONObj;
  Begin
    jo := Nil;
    If assigned(aContent) Then jo := aContent.FindPath(aName);
    If Not (jo Is TJSONValue) Then Raise Exception.Create('Error: "' + aName + '" is missing.');
    result := TJSONValue(jo).Value;
  End;

Var
  TargetFolder, Operation, Source, Target: String;
  IsFile: Boolean;
  j: TJob;
Begin
  result.HTTPCode := 422;
  result.Content := Nil; // Das löst wenn nicht gesetzt im server eine AV aus, da 422 einen Content bedingt !
  Try
    Operation := lowercase(GetValue('operation'));
    Source := GetValue('source');
    isFile := FileExistsUTF8(Source);
    If Not IsFile Then Begin
      If Not DirectoryExistsUTF8(Source) Then Begin
        Raise Exception.Create('Error: "' + Source + '" does not exist.');
      End;
    End;
    Target := '';
    TargetFolder := '';
    If (Operation = 'copy') Or
      (Operation = 'move') Then Begin
      Target := GetValue('target');
      If isFile Then Begin
        // Laut Doku ist target immer ein Verzeichnis, ein Dateiname geht aber auch.
        If (Target <> '') And (DirectoryExistsUTF8(Target) Or (Target[length(Target)] In AllowDirectorySeparators)) Then Begin
          Target := IncludeTrailingPathDelimiter(Target) + ExtractFileName(Source);
        End;
        TargetFolder := ExtractFilePath(Target);
      End
      Else Begin
        TargetFolder := Target;
      End;
      // Primitivster Versuch zu prüfen ob der Job scheitern wird..
      If Not EnsureDirectory(TargetFolder) Then Begin
        result.Content := TextNode('msg', 'Error: unable to create target path.');
        exit;
      End;
    End;
    j := TJob.Create();
    If IsFile Then Begin
      Case Operation Of
        'copy': j.JobType := jtCopyFile;
        'move': j.JobType := jtMoveFile;
        'delete': j.JobType := jtDelFile;
      Else Begin
          j.free;
          result.HTTPCode := 400;
          result.Content := TextNode('msg', 'Error: invalid operation');
          exit;
        End;
      End;
    End
    Else Begin
      // Die Jobs verlangen dass Verzeichnisse immer mit dem Pathdelim enden !
      source := IncludeTrailingPathDelimiter(source);
      If Target <> '' Then Target := IncludeTrailingPathDelimiter(Target);
      Case Operation Of
        'copy': j.JobType := jtCopyDir;
        'move': j.JobType := jtMoveDir;
        'delete': j.JobType := jtDelDir;
        'delete_empty_subfolders': j.JobType := jtDelEmptyFolders;
      Else Begin
          j.free;
          result.HTTPCode := 400;
          result.Content := TextNode('msg', 'Error: invalid operation');
          exit;
        End;
      End;
    End;
    j.Source := Source;
    j.Dest := Target;
    form1.AddToJobQueue(j);
    result.HTTPCode := 201;
    result.Content := TextNode('status', 'queued');
  Except
    On av: Exception Do Begin
      result.HTTPCode := 400;
      result.Content := TextNode('msg', av.Message);
    End;
  End;
End;

End.

