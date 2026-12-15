unit CentralUserManagement;

{$mode ObjFPC}

interface

uses
  BasicUserManagement, ControlSecurityManager, fpjson, jsonparser, StrUtils,
  Classes, fphttpclient, SysUtils, Forms, fpopenssl, ssockets, sslsockets, opensslsockets;

type
  TCheckUserChanges = function(out ChangeData:UTF8String):Integer of object;
  TRemoteUserChanged = procedure(aUID:integer; aUserName:String; AuthData: TJSONObject) of object;

  TSyncRec = record
    UID:Integer;
    UserName:String;
    AuthData:TJSONObject;
  end;
  PSyncRec = ^TSyncRec;

  { TAbortableHTTPClient }

  //TFPHTTPClient.Terminate so' liga uma flag, nao desbloqueia um recv() em
  //andamento (long-poll do userchanged). Abort derruba o socket para que o
  //Post retorne na hora.
  //TFPHTTPClient.Terminate only sets a flag, it doesn't unblock a pending
  //recv() (userchanged long-poll). Abort shuts the socket down so Post
  //returns right away.
  TAbortableHTTPClient = class(TFPHTTPClient)
  private
    FSocketCS: TRTLCriticalSection;
    FNewHandler,
    FHandler: TSocketHandler;
    procedure HandlerCreated(Sender: TObject; AHandler: TSocketHandler);
  protected
    procedure ConnectToServer(const AHost: AnsiString; APort: Integer;
      UseSSL: Boolean=False); override;
    procedure DisconnectFromServer; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Abort;
  end;

  TCheckUserChangeThread = class(TThread)
  private
    FCheckUserChanged: TCheckUserChanges;
    FOnUserChanged: TRemoteUserChanged;
  protected
    procedure Execute; override;
  public
    constructor Create(CreateSuspended: Boolean; const StackSize: SizeUInt=
  DefaultStackSize);
    property OnUserChanged:TRemoteUserChanged read FOnUserChanged write FOnUserChanged;
    property CheckUserChanged:TCheckUserChanges read FCheckUserChanged write FCheckUserChanged;
  end;

  { TCentralUserManagement }

  TCentralUserManagement = class(TBasicUserManagement)
  private
    FAuthServer: String;
    FAuthServerPort: Word;
    FRaiseExceptOnConnFailure: Boolean;
    FUseCachedAuthorizations: Boolean;
    FUseCentralUserAsLocalUser: Boolean;
    FWait,
    FUseSSL: Boolean;
    FCacheUpdateCount:Integer;
    FCheckUserChangedThread:TCheckUserChangeThread;
    FLastError: UTF8String;
    FPollClientCS: TRTLCriticalSection;
    FPollClient: TAbortableHTTPClient;
    FPollAborted: Boolean;
    procedure AbortPollClient;
    procedure StopCheckUserChangedThread;
    function CheckServerUserChanged(out ChangeData: UTF8String): Integer;
    function GetCacheUptCount: Integer;
    function PostMethod(aAPIEndpoint: String; aJsonData: TJSONData;
      var ReturnData: UTF8String): Boolean;
    function PostMethodInt(aAPIEndpoint: String; aJsonData: TJSONData;
      var ReturnData: UTF8String; aIsPollRequest: Boolean = false): Integer;
    function ExtractServerErrorText(const JsonBody: UTF8String): UTF8String;
    procedure RemoteUserChanged(aUID:integer; aUserName:String; AuthData: TJSONObject);
    procedure RemoteUserChangedRemotely(Data: PtrInt);
    procedure setAuthServer(AValue: String);
    procedure SetAuthServerPort(AValue: Word);
    procedure SetUseCentralUserAsLocalUser(AValue: Boolean);
    procedure UpdateControlSecureState(Data: PtrInt);

  protected
    FCachedAuthorizations:TJSONObject;
    FRegisteredSC: TStringList;
    FUseCentralUserAsLocalUserLoading: Boolean;
    FValidatedSC: TStringList;
    FRegisteredSCLastQuery: QWord;
    function GetLoggedUser: Boolean; override;
    function CheckUserAndPassword(User, Pass:UTF8String; out UserID:Integer; LoginAction:Boolean):Boolean; override;
    function CanAccess(sc: UTF8String; aUID: Integer): Boolean; override; overload;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function  GetRegisteredAccessCodes: TStringList; override;
    procedure Manage; override;
    procedure Logout; override;

    //Security codes management
    procedure ValidateSecurityCode(sc:UTF8String); override;
    procedure RegisterSecurityCode(sc: UTF8String); override;
    function SecurityCodeExists(sc: UTF8String): Boolean; override;

    function  CanAccess(sc:UTF8String):Boolean; override;
    function  UserLoginCanAccess(aUserLogin, sc:UTF8String):Boolean; override;

  published
    property UID;
    property ChipCardReader;
    property CurrentUserName;
    property CurrentUserLogin;
    property LoggedSince;

    property LoginRetries;
    property LoginFrozenTime;

    property SuccessfulLogin;
    property FailureLogin;
    property UserChanged;
  published
    property RaiseExceptOnConnFailure:Boolean read FRaiseExceptOnConnFailure write FRaiseExceptOnConnFailure;
    property AuthServer:String read FAuthServer write setAuthServer;
    property AuthServerPort:Word read FAuthServerPort Write SetAuthServerPort;                                    
    property UseCachedAuthorizations:Boolean read FUseCachedAuthorizations write FUseCachedAuthorizations;
    property UseCentralUserAsLocalUser:Boolean read FUseCentralUserAsLocalUser write SetUseCentralUserAsLocalUser;
    property UseSSL:Boolean read FUseSSL write FUseSSL;
    property CachedUpdateCount:Integer read GetCacheUptCount;
  end;

const
  _User = 'user';
  _Password = 'password';
  _checkuserpwd = 'checkuserpwd';
  _enumsecuritycodes = 'enumsecuritycodes';
  _ManagementNotAvailable = 'User management not available, check the user management on the server!';
  _ManagementValidateSC = 'User can not access Security Code';
  _ManagementValidateRSC = 'Security Code is not found';
  _CannotConnectOnSecServer = 'Conneciton to security server failed';
  _SecurityServerRejectedSC = 'Security server has been rejected this security code';
  _SecurityServerCannotRegisterSC = 'Security server cannot register this security code';
  _uidcanaccess = 'uidcanaccess';
  _securitycode = 'securitycode';
  _uid = 'uid';
  _login = 'login';
  _registersecuritycode = 'registersecuritycode';
  _validadesecuritycode = 'validadesecuritycode';
  _FUseCentralUserAsLocalUser = 'UseCentralUserAsLocalUser';
  _authorizations = 'authorizations';
  _userchanged = 'userchanged';
  _username = 'username';
  _userlogincanaccess = 'userlogincanaccess';
  _permission = 'permission';
  _granted = 'granted';

implementation

uses DateUtils, Dialogs, hsstrings, sockets{$IFDEF WINDOWS}, Windows{$ENDIF};

{$IFDEF WINDOWS}
function CancelIoEx(hFile: THandle; lpOverlapped: Pointer): BOOL; stdcall;
  external 'kernel32.dll' name 'CancelIoEx';
{$ENDIF}

{ TAbortableHTTPClient }

constructor TAbortableHTTPClient.Create(AOwner: TComponent);
begin
  InitCriticalSection(FSocketCS);
  inherited Create(AOwner);
  AfterSocketHandlerCreate:=@HandlerCreated;
end;

procedure TAbortableHTTPClient.HandlerCreated(Sender: TObject;
  AHandler: TSocketHandler);
begin
  FNewHandler:=AHandler;
end;

procedure TAbortableHTTPClient.ConnectToServer(const AHost: AnsiString;
  APort: Integer; UseSSL: Boolean);
begin
  FNewHandler:=nil;
  inherited ConnectToServer(AHost, APort, UseSSL);
  //so' publica o handler depois do connect: se o connect falhar o
  //TFPHTTPClient libera o socket sem passar pelo DisconnectFromServer.
  //only publish the handler after connect: if connect fails TFPHTTPClient
  //frees the socket without going through DisconnectFromServer.
  EnterCriticalSection(FSocketCS);
  try
    FHandler:=FNewHandler;
  finally
    LeaveCriticalSection(FSocketCS);
  end;
end;

destructor TAbortableHTTPClient.Destroy;
begin
  inherited Destroy;
  DoneCriticalSection(FSocketCS);
end;

procedure TAbortableHTTPClient.DisconnectFromServer;
begin
  EnterCriticalSection(FSocketCS);
  try
    FHandler:=nil;
    inherited DisconnectFromServer;
  finally
    LeaveCriticalSection(FSocketCS);
  end;
end;

procedure TAbortableHTTPClient.Abort;
begin
  Terminate;
  EnterCriticalSection(FSocketCS);
  try
    if Assigned(FHandler) and Assigned(FHandler.Socket) then begin
      fpshutdown(FHandler.Socket.Handle, SHUT_RDWR);
      //no Windows o shutdown nao acorda um recv() bloqueado em outra thread
      //(no Linux acorda); o CancelIoEx cancela a leitura pendente.
      //on Windows shutdown doesn't wake a recv() blocked in another thread
      //(on Linux it does); CancelIoEx cancels the pending read.
      {$IFDEF WINDOWS}
      CancelIoEx(THandle(FHandler.Socket.Handle), nil);
      {$ENDIF}
    end;
  finally
    LeaveCriticalSection(FSocketCS);
  end;
end;

{ TCheckUserChangeThread }

procedure TCheckUserChangeThread.Execute;
var
  aux: Integer;
  JsonData:UTF8String;
  UserData: TJSONData;
  jAux:TJSONObject;
  jNumber:TJSONNumber;
  jStr:TJSONString;

  procedure DoUserChange(aUID2:Integer; aUsername:string; aData2:TJSONObject);
  begin
    if (not Terminated) and (aux=200) and Assigned(FOnUserChanged) then
      FOnUserChanged(aUID2, aUsername, aData2);
  end;

begin
  while not Terminated do begin
    try
      if Assigned(FCheckUserChanged) then begin
        aux:=FCheckUserChanged(JsonData);
        if aux=0 then begin
          Sleep(100);
          continue;
        end;
        try
          UserData:=GetJSON(JsonData);
          try
            if (UserData is TJSONObject) and  TJSONObject(UserData).Find(_authorizations, jAux) and TJSONObject(UserData).Find(_uid, jNumber) and TJSONObject(UserData).Find(_username, jStr)  then begin
              DoUserChange(jNumber.AsInteger, jStr.AsString, jAux.Clone as TJSONObject);
            end else begin
              DoUserChange(-1, '', nil);
            end;
          finally
            FreeAndNil(UserData);
          end;
        except
          DoUserChange(-1, '', nil);
        end;
      end;
    except
    end;
  end;
end;

constructor TCheckUserChangeThread.Create(CreateSuspended: Boolean;
  const StackSize: SizeUInt);
begin
  inherited Create(CreateSuspended, StackSize);
end;

{ TCentralUserManagement }

function TCentralUserManagement.PostMethod(aAPIEndpoint: String;
  aJsonData: TJSONData; var ReturnData: UTF8String): Boolean;
begin
  exit(PostMethodInt(aAPIEndpoint,aJsonData,ReturnData)=200);
end;

function TCentralUserManagement.CheckServerUserChanged(out ChangeData:UTF8String):Integer;
var
  jobj: TJSONObject;
  aux: UTF8String;
begin
  jobj:=TJSONObject.Create;
  try
    jobj.Add('wait',FWait); //fist cycle dont have to wait.
    Result:=PostMethodInt(_userchanged, jobj, ChangeData, true);
    FWait:=Result=200;
  finally
    FreeAndNil(jobj);
  end;
end;

function TCentralUserManagement.GetCacheUptCount: Integer;
begin
  Exit(FCacheUpdateCount);
end;

function TCentralUserManagement.PostMethodInt(aAPIEndpoint: String;
  aJsonData: TJSONData; var ReturnData: UTF8String; aIsPollRequest: Boolean
  ): Integer;
var
  wc: TAbortableHTTPClient;
  ms, sl: TStringStream;
begin
  FLastError:='';
  //sem Owner: com Self como Owner o destrutor do componente liberava o
  //cliente enquanto a thread de userchanged ainda estava dentro do Post.
  //no Owner: with Self as Owner the component destructor freed the client
  //while the userchanged thread was still inside Post.
  wc:=TAbortableHTTPClient.Create(nil);
  if aIsPollRequest then begin
    wc.ConnectTimeout:=5000;
    EnterCriticalSection(FPollClientCS);
    try
      if FPollAborted then begin
        FreeAndNil(wc);
        exit(0);
      end;
      FPollClient:=wc;
    finally
      LeaveCriticalSection(FPollClientCS);
    end;
  end;
  try
    ms:=TStringStream.Create(aJsonData.AsJSON);
    try
      ms.Position:=0;
      wc.RequestBody:=ms;
      sl:=TStringStream.Create;
      try
        try
          wc.Post(ifthen(FUseSSL,'https','http')+'://'+FAuthServer+':'+FAuthServerPort.ToString+'/'+aAPIEndpoint, sl);
        except
          on E:Exception do
            FLastError:=E.Message;
        end;
        sl.Position:=0;
        ReturnData:=sl.DataString;
        //Clipboard.AsText:=ReturnData
      finally
        FreeAndNil(sl)
      end;
      Exit(wc.ResponseStatusCode);
    finally
      FreeAndNil(ms);
    end;
  finally
    if aIsPollRequest then begin
      EnterCriticalSection(FPollClientCS);
      try
        FPollClient:=nil;
      finally
        LeaveCriticalSection(FPollClientCS);
      end;
    end;
    FreeAndNil(wc);
  end;
end;

procedure TCentralUserManagement.AbortPollClient;
begin
  EnterCriticalSection(FPollClientCS);
  try
    FPollAborted:=true;
    if Assigned(FPollClient) then
      FPollClient.Abort;
  finally
    LeaveCriticalSection(FPollClientCS);
  end;
end;

procedure TCentralUserManagement.StopCheckUserChangedThread;
begin
  if not Assigned(FCheckUserChangedThread) then exit;
  FCheckUserChangedThread.Terminate;
  AbortPollClient;
  //espera a thread sair: ela chama metodos deste objeto (CheckServerUserChanged,
  //RemoteUserChanged), entao nao pode sobreviver ao destrutor.
  //wait for the thread to exit: it calls methods of this object
  //(CheckServerUserChanged, RemoteUserChanged), so it must not outlive the
  //destructor.
  FCheckUserChangedThread.WaitFor;
  FreeAndNil(FCheckUserChangedThread);
end;

function TCentralUserManagement.ExtractServerErrorText(const JsonBody: UTF8String): UTF8String;
var
  Data: TJSONData;
  ErrField: TJSONString;
begin
  Result:='';
  if Trim(JsonBody)='' then
    exit;
  try
    Data:=GetJSON(JsonBody);
  except
    exit;
  end;
  try
    if (Data is TJSONObject) and TJSONObject(Data).Find('error', ErrField) then
      Result:=ErrField.AsString;
  finally
    FreeAndNil(Data);
  end;
end;

procedure TCentralUserManagement.RemoteUserChanged(aUID: integer;
  aUserName: String; AuthData: TJSONObject);
var
  aux: PSyncRec;
begin
  new(aux);
  aux^.UserName := aUserName;
  aux^.UID      := aUID;
  aux^.AuthData := AuthData;
  if Application.Flags*[AppDoNotCallAsyncQueue]=[] then begin
    Application.QueueAsyncCall(@RemoteUserChangedRemotely, PtrInt(aux));
  end;
end;

procedure TCentralUserManagement.RemoteUserChangedRemotely(Data: PtrInt);
var
  aux:PSyncRec;
  Sender: TObject;
  updateCtrls: Boolean = false;
begin
  //Sender:=TObject(Data);
  aux:=PSyncRec(data);
  try
    if (data<>0) and Assigned(aux^.AuthData) and (aux^.AuthData is TJSONObject) then begin
      if Assigned(FCachedAuthorizations) then
        FreeAndNil(FCachedAuthorizations);

      FCachedAuthorizations:=aux^.AuthData;
      updateCtrls := FUID<>aux^.UID;
      FUID:=aux^.UID;
      FCurrentUserLogin:=aux^.UserName;
      FCurrentUserName :=aux^.UserName;
      inc(FCacheUpdateCount);
    //end else begin
    //  FCachedAuthorizations.Clear;
    end;
  finally
    if Assigned(aux) then
      Dispose(aux);
  end;

  //ver THMIAnimation.RefreshAnimation (hmianimation.pas) para o padrao
  //deste guard - so' protege a chamada abaixo (nao a funcao inteira) pra
  //nao pular o Dispose(aux) acima em caso de encerramento do app.
  //see THMIAnimation.RefreshAnimation (hmianimation.pas) for the pattern
  //behind this guard - it only protects the call below (not the whole
  //function) so it doesn't skip the Dispose(aux) above on app shutdown.
  if updateCtrls and not (FSimulateAppShutdown or Application.Terminated or (AppDoNotCallAsyncQueue in Application.Flags)) then
    GetControlSecurityManager.UpdateControls;

end;

procedure TCentralUserManagement.setAuthServer(AValue: String);
begin
  if FAuthServer=AValue then Exit;
  FAuthServer:=AValue;
  Logout;
end;

procedure TCentralUserManagement.SetAuthServerPort(AValue: Word);
begin
  if FAuthServerPort=AValue then Exit;
  FAuthServerPort:=AValue;
  Logout;
end;

procedure TCentralUserManagement.SetUseCentralUserAsLocalUser(AValue: Boolean);
begin
  if FUseCentralUserAsLocalUser=AValue then Exit;
  if [csReading,csLoading]*ComponentState<>[] then begin
    FUseCentralUserAsLocalUserLoading:=AValue;
    exit;
  end;
  FUseCentralUserAsLocalUser:=AValue;
  GetControlSecurityManager.UpdateControls;
  if AValue then begin
    FWait:=false;
    FPollAborted:=false;
    FCheckUserChangedThread := TCheckUserChangeThread.Create(true);
    FCheckUserChangedThread.CheckUserChanged:=@CheckServerUserChanged;
    FCheckUserChangedThread.OnUserChanged:=@RemoteUserChanged;
    FCheckUserChangedThread.Start;
  end else
    StopCheckUserChangedThread;
end;

procedure TCentralUserManagement.UpdateControlSecureState(Data: PtrInt);
begin
  //ver THMIAnimation.RefreshAnimation (hmianimation.pas) para o padrao
  //deste guard: uma chamada enfileirada via Application.QueueAsyncCall que
  //so' e' atendida durante o encerramento do app pode achar o singleton de
  //ControlSecurityManager ja' finalizado (mesmo padrao de ordem de
  //finalizacao de unit).
  //see THMIAnimation.RefreshAnimation (hmianimation.pas) for the pattern
  //behind this guard: a call queued via Application.QueueAsyncCall that
  //only gets handled during app shutdown may find the
  //ControlSecurityManager singleton already finalized (same unit
  //finalization-order pattern).
  if FSimulateAppShutdown or Application.Terminated or (AppDoNotCallAsyncQueue in Application.Flags) then exit;

  GetControlSecurityManager.UpdateControls;
end;

function TCentralUserManagement.GetLoggedUser: Boolean;
begin
  Result:=FUID<>-1;
end;

function TCentralUserManagement.CheckUserAndPassword(User, Pass: UTF8String;
  out UserID: Integer; LoginAction: Boolean): Boolean;
var
  jobj: TJSONObject;
  UserInfo: UTF8String;
  UserData: TJSONData;
  aUID:TJSONNumber;
  httpStatus: Integer;
  ServerErr: UTF8String;
begin
  FLastLoginError:='';
  jobj:=TJSONObject.Create;
  try
    jobj.Add(_User, User);
    jobj.Add(_Password, Pass);
    httpStatus:=PostMethodInt(_checkuserpwd, jobj, UserInfo);
    case httpStatus of
      200: begin
        try
          UserData:=GetJSON(UserInfo);
        except
          FLastLoginError:=SLoginInvalidServerResponse;
          exit(false);
        end;
        try
          if LoginAction and Assigned(FCachedAuthorizations) then
            FreeAndNil(FCachedAuthorizations);

          if (UserData is TJSONObject) and TJSONObject(UserData).Find(_uid,aUID) then begin
            UserID:=aUID.AsInteger;
            if LoginAction and TJSONObject(UserData).Find(_authorizations,FCachedAuthorizations) then
              FCachedAuthorizations:=TJSONObject(FCachedAuthorizations.Clone);
            exit(True);
          end else begin
            FLastLoginError:=SLoginInvalidServerResponse;
            exit(false);
          end;
        finally
          if Assigned(UserData) then
            FreeAndNil(UserData);
        end;
      end;
      401: begin
        FLastLoginError:=SInvalidUserOrPassword;
        exit(false);
      end;
      0: begin
        FLastLoginError:=Format(SLoginServerUnreachable, [IfThen(FLastError<>'', FLastError, _CannotConnectOnSecServer)]);
        exit(false);
      end;
      else begin
        ServerErr:=ExtractServerErrorText(UserInfo);
        if ServerErr='' then
          ServerErr:='HTTP '+IntToStr(httpStatus);
        FLastLoginError:=Format(SLoginServerError, [ServerErr]);
        exit(false);
      end;
    end;
  finally
    FreeAndNil(jobj);
  end;
end;

function TCentralUserManagement.CanAccess(sc: UTF8String; aUID: Integer
  ): Boolean;
var
  jobj, jAux: TJSONObject;
  aux: UTF8String;
  CentralData: TJSONData;
  jUID:TJSONNumber;
  jLogin:TJSONString;
  aBoolVar:TJSONBoolean;
begin
  if (aUID<0) and (FUID<0) then
    exit(false);

  if (FUID>0) and (aUID=FUID) and FUseCachedAuthorizations and Assigned(FCachedAuthorizations) then begin
    Result:=FCachedAuthorizations.Find(sc, aBoolVar) or FCachedAuthorizations.Find(Utf8ToAnsi(sc), aBoolVar); //TODO Check
    exit;
  end;

  jobj:=TJSONObject.Create;
  try
    jobj.Add(_uid, aUID);
    jobj.Add(_securitycode, sc);
    jobj.Add(_FUseCentralUserAsLocalUser, FUseCentralUserAsLocalUser);
    Result:=PostMethod(_uidcanaccess, jobj, aux);
    if FUseCentralUserAsLocalUser then begin
      try
        CentralData:=GetJSON(aux);
      except
        exit;
      end;

      try
        if (CentralData is TJSONObject) then begin
          if TJSONObject(CentralData).Find(_uid,jUID) then begin
            if FUID<>jUID.AsInteger then begin
              if TJSONObject(CentralData).Find(_authorizations, jAux) then begin
                if Assigned(FCachedAuthorizations) then
                  FreeAndNil(FCachedAuthorizations);
                FCachedAuthorizations:=TJSONObject(jAux.Clone);
              end;

              //delay a Control security refresh
              if Application.Flags*[AppDoNotCallAsyncQueue]=[] then
                Application.QueueAsyncCall(@UpdateControlSecureState,0);
            end;
            Result:=FCachedAuthorizations.Find(sc, aBoolVar);
            FUID:=jUID.AsInteger;
          end;

          if TJSONObject(CentralData).Find(_login,jLogin) then begin
            FCurrentUserLogin:=jLogin.AsString;
          end;

          exit;
        end;
      finally
        CentralData.Free;
      end;
    end;
  finally
    FreeAndNil(jobj);
  end;
end;

procedure TCentralUserManagement.Loaded;
begin
  inherited Loaded;
  SetUseCentralUserAsLocalUser(FUseCentralUserAsLocalUserLoading);
end;

constructor TCentralUserManagement.Create(AOwner: TComponent);
begin
  InitCriticalSection(FPollClientCS);
  inherited Create(AOwner);
  FWait:=false;
  FRaiseExceptOnConnFailure:=false;
  FCachedAuthorizations:=TJSONObject.Create;
  FValidatedSC:=TStringList.Create;
end;

destructor TCentralUserManagement.Destroy;
begin
  StopCheckUserChangedThread;
  if Assigned(Application) then
    Application.RemoveAllHandlersOfObject(Self);
  if Assigned(FValidatedSC) then
    FreeAndNil(FValidatedSC);
  //os outros dois ficavam para tras: o FCachedAuthorizations e' criado a cada
  //Logout e clonado a cada login, e o FRegisteredSC e' a lista de codigos que
  //o servidor conhece, criada pelo SecurityCodeExists. No caminho normal -
  //abrir a tela, logar, fechar a tela - sempre sobrava um de cada.
  //the other two were left behind: FCachedAuthorizations is created on every
  //Logout and cloned on every login, and FRegisteredSC is the list of codes the
  //server knows, built by SecurityCodeExists. On the ordinary path - open the
  //screen, log in, close the screen - one of each was left every time.
  if Assigned(FCachedAuthorizations) then
    FreeAndNil(FCachedAuthorizations);
  if Assigned(FRegisteredSC) then
    FreeAndNil(FRegisteredSC);
  inherited Destroy;
  DoneCriticalSection(FPollClientCS);
end;

function TCentralUserManagement.GetRegisteredAccessCodes: TStringList;
var
  SecurityCodeList: UTF8String;
  SecCodeJArr: TJSONData;
  jobj: TJSONObject;
  i: Integer;
  aux: TJSONParser;
begin
  Result:=TStringList.Create;
  jobj:=TJSONObject.Create;
  try
    if PostMethod(_enumsecuritycodes, jobj, SecurityCodeList) then begin
      try
        aux:=TJSONParser.Create(SecurityCodeList);
        try
          SecCodeJArr:=aux.Parse;
        finally
          FreeAndNil(aux);
        end;
      except
        exit;
      end;

      try
        if (SecCodeJArr is TJSONArray) then begin

          for i:=0 to SecCodeJArr.Count-1 do
            Result.Add(SecCodeJArr.Items[i].AsString);
        end else
          exit;
      finally
        if Assigned(SecCodeJArr) then
          FreeAndNil(SecCodeJArr);
      end;
    end else
      exit;
  finally
    FreeAndNil(jobj);
  end;
end;

procedure TCentralUserManagement.Manage;
begin
  raise Exception.Create(_ManagementNotAvailable);
end;

procedure TCentralUserManagement.Logout;
begin
  if Assigned(FCachedAuthorizations) then
    FreeAndNil(FCachedAuthorizations);

  FCachedAuthorizations:=TJSONObject.Create;

  inherited Logout;
end;

procedure TCentralUserManagement.ValidateSecurityCode(sc: UTF8String);
var
  jobj: TJSONObject;
  aux: UTF8String;
begin
  if Assigned(FValidatedSC) and (FValidatedSC.IndexOf(sc)>=0) then exit;

  jobj:=TJSONObject.Create;
  try
    jobj.Add(_securitycode, sc);
    case PostMethodInt(_validadesecuritycode, jobj, aux) of
      0: if FRaiseExceptOnConnFailure then
        raise Exception.Create(_CannotConnectOnSecServer);
      200: FValidatedSC.Add(sc);
      404: ;
      405:
        raise Exception.Create(_SecurityServerRejectedSC);
      else begin

      end;
    end;
  finally
    FreeAndNil(jobj);
  end;
end;

procedure TCentralUserManagement.RegisterSecurityCode(sc: UTF8String);
var
  jobj: TJSONObject;
  aux: UTF8String;
begin
  if SecurityCodeExists(sc) then
    exit;
  jobj:=TJSONObject.Create;
  try
    jobj.Add(_securitycode, sc);
    case PostMethodInt(_registersecuritycode, jobj, aux) of
      0:
        if FRaiseExceptOnConnFailure then
          raise Exception.Create(_CannotConnectOnSecServer);
      200: ;
      404: ;
      405:
        raise Exception.Create(_SecurityServerCannotRegisterSC);
      else begin

      end;
    end;
  finally
    FreeAndNil(jobj);
  end;
end;

function TCentralUserManagement.SecurityCodeExists(sc: UTF8String): Boolean;
var
  c:LongInt;
begin
  if (GetTickCount64 - FRegisteredSCLastQuery)>300000 then begin
    if Assigned(FRegisteredSC) then
      FreeAndNil(FRegisteredSC);
    FRegisteredSC:=GetRegisteredAccessCodes;
    FRegisteredSCLastQuery:=GetTickCount64;
  end;

  Result:=Assigned(FRegisteredSC) and (FRegisteredSC.IndexOf(sc)>=0);
end;

function TCentralUserManagement.CanAccess(sc: UTF8String): Boolean;
begin
  Result:=CanAccess(sc,FUID);
end;

//pergunta ao servidor se o usuario (pelo login) tem a permissao sc, sem
//logar ninguem e sem mexer no cache do usuario logado. O servidor responde
//200 com {"user":..,"permission":..,"granted":bool} - usuario inexistente
//vem com granted=false -, 400 para pedido mal formado e 500 se o WinCC nao
//responde. So' um 200 com granted=true libera.
//asks the server whether the user (by login) holds the code sc, logging
//nobody in and leaving the logged user's cache alone. The server answers 200
//with {"user":..,"permission":..,"granted":bool} - an unknown user comes
//back with granted=false -, 400 for a malformed request and 500 when WinCC
//does not answer. Only a 200 with granted=true allows.
function TCentralUserManagement.UserLoginCanAccess(aUserLogin, sc: UTF8String
  ): Boolean;
var
  jobj: TJSONObject;
  aux: UTF8String;
  Answer: TJSONData;
  jGranted: TJSONBoolean;
begin
  Result:=false;
  if (Trim(aUserLogin)='') or (Trim(sc)='') then
    exit;

  jobj:=TJSONObject.Create;
  try
    jobj.Add(_User, aUserLogin);
    jobj.Add(_permission, sc);
    case PostMethodInt(_userlogincanaccess, jobj, aux) of
      0: begin
        if FRaiseExceptOnConnFailure then
          raise Exception.Create(_CannotConnectOnSecServer);
        exit;
      end;
      200: ;
      else
        exit;
    end;
  finally
    FreeAndNil(jobj);
  end;

  try
    Answer:=GetJSON(aux);
  except
    exit;
  end;
  try
    Result:=(Answer is TJSONObject) and
            TJSONObject(Answer).Find(_granted, jGranted) and
            jGranted.AsBoolean;
  finally
    FreeAndNil(Answer);
  end;
end;

end.
