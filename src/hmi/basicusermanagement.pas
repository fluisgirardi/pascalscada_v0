unit BasicUserManagement;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, ExtCtrls, Dialogs, Controls, Forms, StdCtrls, Graphics,
  usrmgnt_login, ChipCardReader;

type
  TVKType = (vktNone, vktAlphaNumeric, vktNumeric);

  TUserChangedEvent = procedure(Sender:TObject; const OldUsername, NewUserName:UTF8String) of object;

  { TBasicUserManagement }

  TBasicUserManagement = class(TComponent)
  private
    FChipCardReader: TChipCardReader;
    procedure CheckIfCardHasBeenRemoved(Sender: TObject);
    procedure ChipCardReaderProc(Data: PtrInt);
    procedure SetChipCardReader(AValue: TChipCardReader);
    procedure WarningCanBeClosed(Sender: TObject; var CanClose: Boolean);
  protected
{}  FLoggedUser:Boolean;
{}  FCurrentUserName,
{}  FCurrentUserLogin:UTF8String;
    FUID:Integer;
    FLoginSource:UTF8String;
{}  FLoggedSince:TDateTime;
{}  FInactiveTimeOut:Cardinal;
{}  FLoginRetries:Cardinal;
    FFrozenTime:Cardinal;
    FVirtualKeyboardType:TVKType;

    FSuccessfulLogin:TNotifyEvent;
    FFailureLogin:TNotifyEvent;
    FUserChanged:TUserChangedEvent;
    FLastLoginError:UTF8String;

    FRegisteredSecurityCodes:TStringList;

    frmLoginDlg:TpsHMIfrmUserAuthentication;

    //: @exclude
    FSimulateAppShutdown: Boolean;

    function  GetLoginTime:TDateTime;
    procedure SetInactiveTimeOut({%H-}t:Cardinal);
    procedure UnfreezeLogin(Sender:TObject);
    function  GetUID: Integer;
  protected
    procedure DoUserChanged; virtual;

    procedure DoSuccessfulLogin; virtual;
    procedure DoFailureLogin; virtual;

    function CheckUserAndPassword({%H-}User, {%H-}Pass:UTF8String; out {%H-}UserID:Integer; {%H-}LoginAction:Boolean):Boolean; virtual;
    function CheckUserChipCard(aChipCardCode:UTF8String; var userlogin:UTF8String; var {%H-}UserID:Integer; {%H-}LoginAction:Boolean):Boolean; virtual;
    //: Validates a login without password for LoginTrusted. Base: always false (nobody gets in).
    function CheckTrustedUser(const {%H-}aUserLogin:UTF8String; {%H-}aUID:Integer; const {%H-}aSource:UTF8String):Boolean; virtual;

    function GetLoggedUser:Boolean; virtual;
    function GetCurrentUserName:UTF8String; virtual;
    function GetCurrentUserLogin:UTF8String; virtual;

    //read only properties.
    property LoggedSince:TDateTime read GetLoginTime;

    //read-write properties.
    //property VirtualKeyboardType:TVKType read FVirtualKeyboardType write FVirtualKeyboardType;
    property InactiveTimeout:Cardinal read FInactiveTimeOut write SetInactiveTimeOut;
    property LoginRetries:Cardinal read FLoginRetries write FLoginRetries;
    property LoginFrozenTime:Cardinal read  FFrozenTime write FFrozenTime;

    property SuccessfulLogin:TNotifyEvent read FSuccessfulLogin write FSuccessfulLogin;
    property FailureLogin:TNotifyEvent read FFailureLogin write FFailureLogin;
    property UserChanged:TUserChangedEvent read FUserChanged write FUserChanged;
    function CanAccess({%H-}sc:UTF8String; {%H-}aUID:Integer):Boolean; virtual; overload;
    property ChipCardReader:TChipCardReader read FChipCardReader write SetChipCardReader;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure WaitForEmptyChipCard; virtual;
    procedure StartDelayedChipCardRead;
    procedure StopDelayedChipCardRead;
    //: @exclude
    property SimulateAppShutdown: Boolean read FSimulateAppShutdown write FSimulateAppShutdown;
  public
    constructor Create(AOwner:TComponent); override;
    destructor  Destroy; override;
    function    Login:Boolean; virtual; overload;
    function    Login(Userlogin, userpassword: UTF8String; var UID: Integer):Boolean; virtual;
    {:
      Logs in a user that somebody else already authenticated, without a
      password: e.g. the user of a LazWebDesktop session, whose identity
      came over the keyed IPC (WDSession.IdentityVerified). The trust is in
      the caller: call it only with an identity that was really verified,
      never with values read from the environment, a tag, a file or the
      command line.

      aSource names where the identity came from ('webdesktop'). It goes to
      the security log in place of "password" ("login: ana (webdesktop)"),
      to CheckTrustedUser (OnCheckTrustedUser) so the application can accept
      only the sources it expects, and to LoginSource while the user stays
      logged in.

      Refused (false, FailureLogin, a warning in the log) with an empty login
      or source, a negative UID, control characters in the login or the
      source, while
      the login dialog is open, or when CheckTrustedUser says no - the base
      class always says no, so nothing logs in without a password unless the
      user management implements it.
    }
    function    LoginTrusted(const aUserLogin:UTF8String; aUID:Integer; const aSource:UTF8String):Boolean; virtual;
    procedure   Logout; virtual;
    procedure   Manage; virtual;

    //Security codes management
    procedure   ValidateSecurityCode({%H-}sc:UTF8String); virtual;
    function    SecurityCodeExists({%H-}sc:UTF8String):Boolean; virtual;
    procedure   RegisterSecurityCode({%H-}sc:UTF8String); virtual;
    procedure   UnregisterSecurityCode({%H-}sc:UTF8String); virtual;

    function    CanAccess({%H-}sc:UTF8String):Boolean; virtual;
    //: Tells whether the user identified by its login (not by UID) holds the security code sc. Does not log anybody in. Base: always false.
    function    UserLoginCanAccess({%H-}aUserLogin, {%H-}sc:UTF8String):Boolean; virtual;
    function    GetRegisteredAccessCodes:TStringList; virtual;

    function    CheckIfUserIsAllowed({%H-}sc: UTF8String; RequireUserLogin: Boolean; var userlogin: UTF8String; const UserHint:UTF8String): Boolean; virtual;

    //read only properties.
    property UID:Integer read GetUID;
    property UserLogged:Boolean read GetLoggedUser;
    property CurrentUserName:UTF8String read GetCurrentUserName;
    property CurrentUserLogin:UTF8String read GetCurrentUserLogin;
    //: How the current user logged in: 'password', 'chip card' or the source given to LoginTrusted; '' when nobody is logged in.
    property LoginSource:UTF8String read FLoginSource;

    //: Message returned by the server describing why the last login/CheckUserAndPassword call failed, when available.
    property LastLoginError:UTF8String read FLastLoginError;
  end;

const
  mrOKChipCard = mrLast + 1;

implementation

uses ControlSecurityManager, hsstrings, pscadalog;

//: lcSecurity messages. Never the password: only the login and what happened.
procedure LogSecurity(Sender:TObject; Level:TpSCADALogLevel; const Msg:String);
begin
  if PSLogWants(lcSecurity, Level) then
    PSLog(Sender, lcSecurity, Level, Msg);
end;

function HowName(res:Integer):String;
begin
  if res=mrOKChipCard then Result := 'chip card' else Result := 'password';
end;

constructor TBasicUserManagement.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);

  if GetControlSecurityManager.UserManagement=nil then
    GetControlSecurityManager.UserManagement:=Self
  else
    raise Exception.Create(SUserManagementIsSet);

  FLoggedUser:=false;
  FCurrentUserName:='';
  FCurrentUserLogin:='';
  FUID:=-1;
  FLoggedSince:=Now;

  FRegisteredSecurityCodes:=TStringList.Create;
end;

destructor  TBasicUserManagement.Destroy;
begin
  Application.RemoveAllHandlersOfObject(Self);
  if GetControlSecurityManager.UserManagement=Self then
    GetControlSecurityManager.UserManagement:=nil;

  if FRegisteredSecurityCodes<>nil then
    FRegisteredSecurityCodes.Destroy;
  inherited Destroy;
end;

function    TBasicUserManagement.Login:Boolean;
var
  frozenTimer:TTimer;
  retries:LongInt;
  aborted, loggedin:Boolean;
  aUserIDCC, PreferredWidth, PreferredHeight, res, aUserIDDlg: Integer;
  aUserLogin: UTF8String;
begin
  if Assigned(frmLoginDlg) then begin
    frmLoginDlg.ShowOnTop;
    exit;
  end;

  frozenTimer:=TTimer.Create(nil);
  frozenTimer.Enabled:=false;
  frozenTimer.Interval:=LoginFrozenTime;
  frozenTimer.Tag:=1; //login
  frozenTimer.OnTimer:=@UnfreezeLogin;

  retries:=0;
  aborted:=false;
  loggedin:=False;
  Result:=false;

  frmLoginDlg:=TpsHMIfrmUserAuthentication.Create(nil);
  try
    frmLoginDlg.edtusername.Text:='';
    frmLoginDlg.FocusControl:=fcUserName;

    frmLoginDlg.AutoSize:=true;
    frmLoginDlg.HandleNeeded;
    frmLoginDlg.GetPreferredSize(PreferredWidth,PreferredHeight);

    while (not loggedin) and (not aborted) do begin
      frmLoginDlg.edtPassword.Text:='';
      try
        if Assigned(FChipCardReader) then begin
          if not FChipCardReader.ChipCardReady then
            FChipCardReader.InitializeChipCard;
          if FChipCardReader.ChipCardReady then begin
            WaitForEmptyChipCard;
            StartDelayedChipCardRead;
          end;
        end;

        res:=frmLoginDlg.ShowModal;
        if res in [mrOK, mrOKChipCard] then begin
          if ((res=mrOk)         and CheckUserAndPassword(frmLoginDlg.edtusername.Text, frmLoginDlg.edtPassword.Text, aUserIDDlg, true)) or
             ((res=mrOKChipCard) and CheckUserChipCard(frmLoginDlg.ChipCardCode, aUserLogin, aUserIDCC, true)) then begin
            FLoggedUser:=true;
            loggedin:=true;

            if res=mrOK then begin
              FUID:=aUserIDDlg;
              FCurrentUserLogin:=frmLoginDlg.edtusername.Text
            end else begin
              FUID:=aUserIDCC;
              FCurrentUserLogin:=aUserLogin;
            end;

            FLoggedSince:=Now;
            FLoginSource:=HowName(res);
            Result:=true;
            LogSecurity(Self, llInfo, Format('login: %s (%s)', [FCurrentUserLogin, FLoginSource]));
            GetControlSecurityManager.UpdateControls;
            DoSuccessfulLogin;
            DoUserChanged;
          end else begin
            if res=mrOK then
              LogSecurity(Self, llWarning, Format('login failed: %s (password)', [frmLoginDlg.edtusername.Text]))
            else
              LogSecurity(Self, llWarning, 'login failed (chip card)');
            DoFailureLogin;
            if Trim(FLastLoginError)<>'' then
              MessageDlg(SLoginErrorTitle, FLastLoginError, mtError, [mbOK], 0);
            inc(retries);
            if (FLoginRetries>0) and (retries>=FLoginRetries) then begin
              LogSecurity(Self, llWarning, Format('login blocked for %d ms after %d failures', [LoginFrozenTime, retries]));
              frmLoginDlg.DisableEntry;
              frozenTimer.Enabled:=true;
              frmLoginDlg.ShowModal;
              retries:=0;
            end;
          end;
        end else
          aborted:=true;

        frmLoginDlg.FocusControl:=fcPassword;
      finally
        if Assigned(FChipCardReader) then begin
          if FChipCardReader.ChipCardReady then begin
            StopDelayedChipCardRead;
            FChipCardReader.FinishChipCard;
          end;
        end;
      end;
    end;
  finally
    FreeAndNil(frmLoginDlg);
    FreeAndNil(frozenTimer);
  end;
end;

function TBasicUserManagement.Login(Userlogin, userpassword: UTF8String; var UID: Integer): Boolean;
begin
  Result:=CheckUserAndPassword(Userlogin, userpassword, UID, true);
  if Result then begin
    FLoggedUser:=true;
    FUID:=UID;
    FCurrentUserLogin:=Userlogin;
    FLoggedSince:=Now;
    FLoginSource:=HowName(mrOK);
    Result:=true;
    LogSecurity(Self, llInfo, Format('login: %s (password)', [Userlogin]));
    GetControlSecurityManager.UpdateControls;
    DoSuccessfulLogin;
    DoUserChanged;
  end else begin
    LogSecurity(Self, llWarning, Format('login failed: %s (password)', [Userlogin]));
    DoFailureLogin;
  end;
end;

function TBasicUserManagement.LoginTrusted(const aUserLogin: UTF8String;
  aUID: Integer; const aSource: UTF8String): Boolean;

  //login and source go into the log line: no line breaks or other control
  //characters that could forge another entry
  function Printable(const aText:UTF8String):Boolean;
  var
    i:Integer;
  begin
    Result:=Trim(aText)<>'';
    if Result then
      for i:=1 to Length(aText) do
        if aText[i]<#32 then
          exit(false);
  end;

  function Shown(const aText:UTF8String):UTF8String;
  begin
    if Printable(aText) then Result:=aText else Result:='?';
  end;

var
  ok:Boolean;
begin
  Result:=false;
  ok:=Printable(aUserLogin) and (aUID>=0) and Printable(aSource) and (frmLoginDlg=nil);
  if ok then
    try
      ok:=CheckTrustedUser(aUserLogin, aUID, aSource);
    except
      ok:=false;
    end;

  if ok then begin
    FLoggedUser:=true;
    FUID:=aUID;
    FCurrentUserLogin:=aUserLogin;
    FLoggedSince:=Now;
    FLoginSource:=aSource;
    Result:=true;
    LogSecurity(Self, llInfo, Format('login: %s (%s)', [aUserLogin, aSource]));
    GetControlSecurityManager.UpdateControls;
    DoSuccessfulLogin;
    DoUserChanged;
  end else begin
    LogSecurity(Self, llWarning, Format('login failed: %s (%s)', [Shown(aUserLogin), Shown(aSource)]));
    DoFailureLogin;
  end;
end;

procedure   TBasicUserManagement.Logout;
var
  AUserChanged:Boolean;
begin
  AUserChanged := FLoggedUser or (FUID>=0);
  if AUserChanged then
    LogSecurity(Self, llInfo, 'logout: '+GetCurrentUserLogin);
  FLoggedUser:=false;
  FCurrentUserName:='';
  FCurrentUserLogin:='';
  FUID:=-1;
  FLoginSource:='';
  FLoggedSince:=Now;
  GetControlSecurityManager.UpdateControls;
  if AUserChanged then
    DoUserChanged;
end;

procedure   TBasicUserManagement.Manage;
begin
  //has nothing to do here!
end;

procedure TBasicUserManagement.ValidateSecurityCode(sc: UTF8String);
begin
  //raise a exception if the security code is invalid.
end;

function TBasicUserManagement.SecurityCodeExists(sc: UTF8String): Boolean;
begin
  Result:=FRegisteredSecurityCodes.IndexOf(sc)>=0;
end;

procedure TBasicUserManagement.RegisterSecurityCode(sc: UTF8String);
begin
  if Not SecurityCodeExists(sc) then
    FRegisteredSecurityCodes.Add(sc);
end;

procedure TBasicUserManagement.UnregisterSecurityCode(sc: UTF8String);
begin
  if SecurityCodeExists(sc) then
    FRegisteredSecurityCodes.Delete(FRegisteredSecurityCodes.IndexOf(sc));
end;

function TBasicUserManagement.CanAccess(sc: UTF8String): Boolean;
begin
  Result:=false;
end;

function TBasicUserManagement.UserLoginCanAccess(aUserLogin, sc: UTF8String
  ): Boolean;
begin
  Result:=false;
end;

function    TBasicUserManagement.GetRegisteredAccessCodes:TStringList;
begin
  Result:=TStringList.Create;
  Result.Assign(FRegisteredSecurityCodes);
end;

function TBasicUserManagement.CheckIfUserIsAllowed(sc: UTF8String;
  RequireUserLogin: Boolean; var userlogin: UTF8String;
  const UserHint: UTF8String): Boolean;
var
  frozenTimer:TTimer;
  aUserID, PreferredWidth, PreferredHeight, res:Integer;
  aUserLogin: UTF8String;

begin
  Result:=false;

  //se o usuário logado tem permissão, evita
  //abrir o dialog que irá solicitar a permissão
  //de outro usuário.
  if UserLogged and CanAccess(sc) and (RequireUserLogin=false) then begin
    userlogin:=GetCurrentUserLogin;
    Result:=true;
    LogSecurity(Self, llDebug, Format('access to "%s" granted to %s (logged in)', [sc, userlogin]));
    exit;
  end;

  //se existe um dialogo de permissão especial aberto
  //chama ele...
  if Assigned(frmLoginDlg) then begin
    frmLoginDlg.ShowOnTop;
    exit;
  end;

  frozenTimer:=TTimer.Create(nil);
  frozenTimer.Enabled:=false;
  frozenTimer.Interval:=LoginFrozenTime;
  frozenTimer.Tag:=2; //Check
  frozenTimer.OnTimer:=@UnfreezeLogin;

  Result:=false;

  frmLoginDlg:=TpsHMIfrmUserAuthentication.Create(nil);
  try
    frmLoginDlg.FormStyle:=fsSystemStayOnTop;

    frmLoginDlg.Caption:=SLoginRequired;
    if trim(sc)<>'' then begin
      frmLoginDlg.lblRequiredPerm.BorderSpacing.Around:=3;
      frmLoginDlg.lblRequiredPerm.Caption:=format(SRequiredPerm,[sc]);
    end;
    if trim(UserHint)<>'' then begin
      frmLoginDlg.lblHint.BorderSpacing.Around:=3;
      frmLoginDlg.lblHint.BorderSpacing.Top:=8;
      frmLoginDlg.lblHint.Caption:=UserHint;
    end;

    frmLoginDlg.FocusControl:=fcUserName;
    frmLoginDlg.edtusername.Text:='';
    frmLoginDlg.edtPassword.Text:='';

    frmLoginDlg.AutoSize:=true;
    frmLoginDlg.HandleNeeded;
    frmLoginDlg.GetPreferredSize(PreferredWidth,PreferredHeight);

    try
      if Assigned(FChipCardReader) then begin
        if not FChipCardReader.ChipCardReady then
          FChipCardReader.InitializeChipCard;
        if FChipCardReader.ChipCardReady then begin
          WaitForEmptyChipCard;
          StartDelayedChipCardRead;
        end;
      end;

      res := frmLoginDlg.ShowModal;
      if res in [mrOk, mrOKChipCard] then begin
        if ((res=mrOk)         and CheckUserAndPassword(frmLoginDlg.edtusername.Text, frmLoginDlg.edtPassword.Text, aUserID, false)) or
           ((res=mrOKChipCard) and CheckUserChipCard(frmLoginDlg.ChipCardCode, aUserLogin, aUserID, false)) then begin
          if CanAccess(sc,aUserID) then begin
            Result:=true;

            if res=mrOK then
              userlogin:=frmLoginDlg.edtusername.Text
            else
              userlogin:=aUserLogin;

            LogSecurity(Self, llInfo, Format('access to "%s" granted to %s (%s)', [sc, userlogin, HowName(res)]));
          end else begin
            Result:=false;
            if res=mrOK then
              LogSecurity(Self, llWarning, Format('access to "%s" denied to %s', [sc, frmLoginDlg.edtusername.Text]))
            else
              LogSecurity(Self, llWarning, Format('access to "%s" denied to %s', [sc, aUserLogin]));
          end;
        end else begin
          if res=mrOK then
            LogSecurity(Self, llWarning, Format('access to "%s" denied: login failed for %s', [sc, frmLoginDlg.edtusername.Text]))
          else
            LogSecurity(Self, llWarning, Format('access to "%s" denied: chip card not accepted', [sc]));
        end;
      end else
        LogSecurity(Self, llDebug, Format('access to "%s" cancelled', [sc]));

    finally
      if Assigned(FChipCardReader) then begin
        if FChipCardReader.ChipCardReady then begin
          StopDelayedChipCardRead;
          FChipCardReader.FinishChipCard;
        end;
      end;
    end;
  finally
    FreeAndNil(frmLoginDlg);
    FreeAndNil(frozenTimer);
  end;
end;

function TBasicUserManagement.GetUID: Integer;
begin
  Result:=FUID;
end;

procedure TBasicUserManagement.SetChipCardReader(AValue: TChipCardReader);
begin
  if FChipCardReader=AValue then Exit;

  if Assigned(FChipCardReader) then
    FChipCardReader.RemoveFreeNotification(Self);

  if Assigned(AValue) then
    AValue.FreeNotification(Self);

  FChipCardReader:=AValue;
end;

procedure TBasicUserManagement.CheckIfCardHasBeenRemoved(Sender: TObject);
begin
  if assigned(FChipCardReader) and (Sender is TTimer) and (TTimer(sender).Owner is TForm) then begin
    if FChipCardReader.IsEmptyChipCard then begin
      TForm(TTimer(sender).Owner).ModalResult:=mrOK;
      TTimer(sender).Enabled:=false;
    end;
  end;
end;

procedure TBasicUserManagement.ChipCardReaderProc(Data: PtrInt);
begin
  //ver THMIAnimation.RefreshAnimation (hmianimation.pas) para o padrao
  //deste guard: uma chamada enfileirada via Application.QueueAsyncCall pode
  //so' ser atendida durante o encerramento do app.
  //see THMIAnimation.RefreshAnimation (hmianimation.pas) for the pattern
  //behind this guard: a call queued via Application.QueueAsyncCall may only
  //get handled during app shutdown.
  if FSimulateAppShutdown or Application.Terminated or (AppDoNotCallAsyncQueue in Application.Flags) then exit;

  if assigned(FChipCardReader) and Assigned(frmLoginDlg) then begin
    if FChipCardReader.ChipCardRead(frmLoginDlg.ChipCardCode) then begin
      frmLoginDlg.ModalResult:=mrOKChipCard;
    end else
      StartDelayedChipCardRead;
  end;
end;

procedure TBasicUserManagement.WarningCanBeClosed(Sender: TObject;
  var CanClose: Boolean);
begin
  if Assigned(FChipCardReader) then
    canClose:=FChipCardReader.IsEmptyChipCard
  else
    CanClose:=true;
end;

function    TBasicUserManagement.GetLoginTime:TDateTime;
begin
  if FLoggedUser then
    Result:=FLoggedSince
  else
    Result:=Now;
end;

procedure   TBasicUserManagement.SetInactiveTimeOut(t:Cardinal);
begin
  //
end;

function TBasicUserManagement.CheckUserAndPassword(User, Pass: UTF8String; out
  UserID: Integer; LoginAction: Boolean): Boolean;
begin
  Result:=false;
end;

function TBasicUserManagement.CheckUserChipCard(aChipCardCode: UTF8String;
  var userlogin: UTF8String; var UserID: Integer; LoginAction: Boolean
  ): Boolean;
begin
  Result:=false;
end;

function TBasicUserManagement.CheckTrustedUser(const aUserLogin: UTF8String;
  aUID: Integer; const aSource: UTF8String): Boolean;
begin
  Result:=false;
end;

function TBasicUserManagement.GetLoggedUser:Boolean;
begin
  Result:=FLoggedUser;
end;

function TBasicUserManagement.GetCurrentUserName: UTF8String;
begin
  Result:=FCurrentUserName;
end;

function TBasicUserManagement.GetCurrentUserLogin: UTF8String;
begin
  Result:=FCurrentUserLogin;
end;

function TBasicUserManagement.CanAccess(sc: UTF8String; aUID: Integer): Boolean;
begin
  Result:=false;
end;

procedure TBasicUserManagement.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation=opRemove) and (AComponent=FChipCardReader) then
    FChipCardReader:=nil;
end;

procedure TBasicUserManagement.WaitForEmptyChipCard;
var
  frm: TForm;
  lbl: TLabel;
  tmr: TTimer;
begin
  if Assigned(FChipCardReader) then begin
    frm:=TForm.CreateNew(Self);
    try
      frm.SetBounds(0,0,320,240);
      frm.Position:=poScreenCenter;
      frm.BorderStyle:=bsNone;
      lbl:=TLabel.Create(frm);
      lbl.Align:=alClient;
      lbl.WordWrap:=true;
      lbl.Alignment:=taCenter;
      lbl.Layout:=tlCenter;
      lbl.font.Style:=[fsBold];
      lbl.font.Height:=16;
      lbl.Caption:=SRemoveChipCard;
      lbl.Parent:=frm;
      tmr:=TTimer.Create(frm);
      tmr.Interval:=100;
      tmr.OnTimer:=@CheckIfCardHasBeenRemoved;
      frm.OnCloseQuery:=@WarningCanBeClosed;
      repeat
        if not FChipCardReader.IsEmptyChipCard then
          frm.ShowModal;
      until FChipCardReader.IsEmptyChipCard;
    finally
      FreeAndNil(frm);
    end;
  end;
end;

procedure TBasicUserManagement.StartDelayedChipCardRead;
begin
  if assigned(FChipCardReader) and ((Application.Flags*[AppDoNotCallAsyncQueue])=[]) then begin
    Application.QueueAsyncCall(@ChipCardReaderProc,0);
  end;
end;

procedure TBasicUserManagement.StopDelayedChipCardRead;
begin
  Application.RemoveAsyncCalls(Self);
end;

procedure TBasicUserManagement.DoSuccessfulLogin;
begin
  if Assigned(FSuccessfulLogin) then
    FSuccessfulLogin(Self);
end;

procedure TBasicUserManagement.DoFailureLogin;
begin
  if Assigned(FFailureLogin) then
    FFailureLogin(Self);
end;

procedure TBasicUserManagement.UnfreezeLogin(Sender:TObject);
begin
  if sender is TTimer then begin
    TTimer(sender).Enabled:=false;
    case TTimer(sender).Tag of
      1,2: if Assigned(frmLoginDlg) then begin
           frmLoginDlg.Close;
           frmLoginDlg.EnableEntry;
         end;
    end;
  end;
end;

procedure TBasicUserManagement.DoUserChanged;
begin
  if Assigned(FUserChanged) then
    try
      FUserChanged(Self, FCurrentUserLogin, GetCurrentUserLogin);
    finally
    end;
end;

end.
 
